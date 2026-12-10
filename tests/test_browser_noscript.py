"""Without scripts, in Chromium and Firefox: the site has no forms, so
every button is a script's, and without scripting none may show as a
control that does nothing when pressed (audit 2026-12-08, A09).

    RUN_BROWSER_TESTS=1 python -m unittest tests.test_browser_noscript -v
"""

from __future__ import annotations

import tempfile
import unittest
from pathlib import Path

from tests._browser import BROWSERS, check_site, enforcing_csp, require_playwright, requires_browser, site_server
from tests.target import kind_route

KINDS = ("essay", "page", "search", "music-index", "score-reader", "photo-index")

SHOWN = r"""() => [...document.querySelectorAll('button')].filter(b => {
    const r = b.getBoundingClientRect(), c = getComputedStyle(b);
    return r.width > 0 && r.height > 0 && c.visibility === 'visible';
}).map(b => (b.className || b.tagName) + ' ' + (b.getAttribute('aria-label') || b.textContent).trim().slice(0, 30))"""


@requires_browser
class NoScripts(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        check_site()
        require_playwright()
        from playwright.sync_api import sync_playwright
        tmp = Path(cls.enterClassContext(tempfile.TemporaryDirectory(prefix="browser-noscript-")))
        cls.base = cls.enterClassContext(site_server(tmp, enforcing_csp()))
        playwright = cls.enterClassContext(sync_playwright())
        cls.browsers = {}
        for name in BROWSERS:
            cls.browsers[name] = getattr(playwright, name).launch()
            cls.addClassCleanup(cls.browsers[name].close)

    def test_no_button_shows_without_scripts(self) -> None:
        for browser in BROWSERS:
            context = self.browsers[browser].new_context(java_script_enabled=False)
            self.addCleanup(context.close)
            page = context.new_page()
            for kind in KINDS:
                path = kind_route(kind)
                if path is None:
                    continue
                with self.subTest(browser=browser, page=kind):
                    page.goto(self.base + path, wait_until="load")
                    self.assertEqual(page.evaluate(SHOWN), [])


if __name__ == "__main__":
    unittest.main()
