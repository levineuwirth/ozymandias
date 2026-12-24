"""Printing: what the site's pages put on paper, in Chromium and Firefox.

A browser prints without background graphics unless asked: every
background goes, and text set in the page's ground color on a block of
ink goes with it. The music shelf's spines printed white on white (audit
2026-12-08, A08). Here each page is laid out for print and every piece of
visible text is read against white paper, backgrounds left out as the
printer leaves them: none may be all but invisible.

    RUN_BROWSER_TESTS=1 python -m unittest tests.test_browser_print -v
"""

from __future__ import annotations

import tempfile
import unittest
from pathlib import Path

from tests._browser import BROWSERS, check_site, enforcing_csp, require_playwright, requires_browser, site_server
from tests.target import any_page, kind_route

# Pages whose printing has gone wrong, or that set text on ink.
KINDS = ("music-index", "composition", "essay", "library", "build")

# Lighter than this against white is text no one reads off the paper. The
# faintest on purpose is the footer map's context, the tags outside the
# page's region dimmed to opacity 0.2 (tag-map.css), at 1.5; the spines
# printed at 1.0.
LEAST = 1.4

# Each element with text of its own, visible, whose ink (its color, at its
# alpha and the opacity of it and its ancestors, over white) is all but
# white. A canvas reads any color the browser can write.
INK = r"""
(least) => {
    const canvas = document.createElement('canvas');
    canvas.width = canvas.height = 1;
    const ctx = canvas.getContext('2d', { willReadFrequently: true });
    function rgba(color) {
        ctx.clearRect(0, 0, 1, 1);
        ctx.fillStyle = '#000';
        ctx.fillStyle = color;
        ctx.fillRect(0, 0, 1, 1);
        const d = ctx.getImageData(0, 0, 1, 1).data;
        return [d[0], d[1], d[2], d[3] / 255];
    }
    function lum(c) {
        const ch = v => { v /= 255; return v <= 0.04045 ? v / 12.92 : ((v + 0.055) / 1.055) ** 2.4; };
        return 0.2126 * ch(c[0]) + 0.7152 * ch(c[1]) + 0.0722 * ch(c[2]);
    }
    const faint = [];
    for (const el of document.body.querySelectorAll('*')) {
        if (![...el.childNodes].some(n => n.nodeType === 3 && n.textContent.trim())) continue;
        const cs = getComputedStyle(el);
        if (cs.visibility !== 'visible') continue;
        const r = el.getBoundingClientRect();
        if (r.width <= 1 || r.height <= 1) continue;
        let alpha = 1;
        for (let a = el; a; a = a.parentElement) alpha *= parseFloat(getComputedStyle(a).opacity);
        const [cr, cg, cb, ca] = rgba(cs.color);
        const k = ca * alpha;
        const ink = [cr * k + 255 * (1 - k), cg * k + 255 * (1 - k), cb * k + 255 * (1 - k)];
        const contrast = 1.05 / (lum(ink) + 0.05);
        if (contrast < least) {
            faint.push(el.tagName.toLowerCase() + '.' + [...el.classList].slice(0, 2).join('.')
                       + ' "' + el.textContent.trim().slice(0, 30) + '" ' + contrast.toFixed(2));
        }
    }
    return faint;
}
"""


@requires_browser
class Paper(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        check_site()
        require_playwright()
        from playwright.sync_api import sync_playwright
        tmp = Path(cls.enterClassContext(tempfile.TemporaryDirectory(prefix="browser-print-")))
        cls.base = cls.enterClassContext(site_server(tmp, enforcing_csp()))
        playwright = cls.enterClassContext(sync_playwright())
        cls.browsers = {}
        for name in BROWSERS:
            cls.browsers[name] = getattr(playwright, name).launch()
            cls.addClassCleanup(cls.browsers[name].close)

    def test_no_text_prints_white_on_white(self) -> None:
        paths = {kind: kind_route(kind) for kind in KINDS}
        # The home page stands its portals on a shelf, spines of ink as the
        # catalogue's are (audit 2026-12-24, C1-2).
        paths["home"] = "/"
        for browser in BROWSERS:
            for theme in ("light", "dark"):
                context = self.browsers[browser].new_context(viewport={"width": 800, "height": 1100})
                self.addCleanup(context.close)
                context.add_init_script(f"localStorage.setItem('theme', '{theme}');")
                page = context.new_page()
                page.emulate_media(media="print")
                for kind, path in paths.items():
                    if path is None:
                        continue
                    with self.subTest(browser=browser, theme=theme, page=kind):
                        page.goto(self.base + path, wait_until="load")
                        self.assertEqual(page.evaluate(INK, LEAST), [])

    def test_a_closed_disclosure_prints_open(self) -> None:
        """Paper has no toggle: what a closed <details> holds is printed.

        A folded annotation is put into a page's body, as
        Filters.Annotations writes one. On screen its body is not shown;
        laid out for print it is, and its sign is not drawn."""
        fold = """
        () => {
            const d = document.createElement('details');
            d.className = 'annotation-fold';
            d.innerHTML = '<summary><span class="annotation-fold-label">Note</span></summary>'
                + '<div class="annotation-fold-body"><p id="folded-away">Folded away.</p></div>';
            document.getElementById('markdownBody').append(d);
        }"""
        seen = """
        () => ({
            shown: document.getElementById('folded-away').checkVisibility(),
            sign: getComputedStyle(document.querySelector('.annotation-fold > summary'), '::after').display,
        })"""
        for browser in BROWSERS:
            with self.subTest(browser=browser):
                context = self.browsers[browser].new_context(viewport={"width": 800, "height": 1100})
                self.addCleanup(context.close)
                page = context.new_page()
                page.goto(self.base + any_page(), wait_until="load")
                page.evaluate(fold)
                screen = page.evaluate(seen)
                self.assertFalse(screen["shown"], "closed, it is not shown on screen")
                self.assertNotEqual(screen["sign"], "none")
                page.emulate_media(media="print")
                paper = page.evaluate(seen)
                self.assertTrue(paper["shown"], "closed, it was left off the paper")
                self.assertEqual(paper["sign"], "none")


if __name__ == "__main__":
    unittest.main()
