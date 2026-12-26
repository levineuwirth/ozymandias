"""Without scripts, in Chromium and Firefox: the site has no forms, so
every button is a script's, and without scripting none may show as a
control that does nothing when pressed (audit 2026-12-08, A09).

    RUN_BROWSER_TESTS=1 python -m unittest tests.test_browser_noscript -v
"""

from __future__ import annotations

import unittest

from tests._browser import BrowserCase, BROWSERS, requires_browser
from tests.target import kind_route

KINDS = ("essay", "page", "search", "music-index", "score-reader", "photo-index")

SHOWN = r"""() => [...document.querySelectorAll('button')].filter(b => {
    const r = b.getBoundingClientRect(), c = getComputedStyle(b);
    return r.width > 0 && r.height > 0 && c.visibility === 'visible';
}).map(b => (b.className || b.tagName) + ' ' + (b.getAttribute('aria-label') || b.textContent).trim().slice(0, 30))"""


@requires_browser
class NoScripts(BrowserCase):
    def test_no_button_shows_without_scripts(self) -> None:
        for browser in BROWSERS:
            context = self.new_context(browser, java_script_enabled=False)
            page = self.new_page(context)
            for kind in KINDS:
                path = kind_route(kind)
                if path is None:
                    continue
                with self.subTest(browser=browser, page=kind):
                    page.goto(self.base + path, wait_until="load")
                    self.assertEqual(page.evaluate(SHOWN), [])


if __name__ == "__main__":
    unittest.main()
