"""A chart with expressions draws under the site's enforcing CSP, in
Chromium and Firefox (audit 2026-12-08, J03).

Vega compiles expressions with new Function unless it is given an
interpreter, and script-src without 'unsafe-eval' refuses that: the chart
drew nothing, with an eval violation. viz.js passes vega-interpreter,
vendored beside Vega by tools/download-libraries.sh vega; without those
files (they are downloaded, not committed) the test is skipped.

    RUN_BROWSER_TESTS=1 .venv/bin/python -m unittest tests.test_browser_vega_csp -v
"""
from __future__ import annotations

import mimetypes
import unittest
from urllib.parse import urlsplit

from tests._browser import BROWSERS, enforcing_csp, require_playwright, requires_browser
from tests._helpers import engine_path

# https: the policy upgrades insecure requests, and Firefox applies that
# to a page served over http as well.
ORIGIN = "https://vega.test"
VEGA = ("vega.min.js", "vega-interpreter.min.js", "vega-lite.min.js", "vega-embed.min.js")
# A calculate transform, a filter and a tooltip: three expressions.
SPEC = """{"data": {"values": [{"x": 1, "y": 2}, {"x": 2, "y": 5}, {"x": 3, "y": 3}]},
  "transform": [{"calculate": "datum.y * 2 + 1", "as": "z"}, {"filter": "datum.x > 1"}],
  "mark": {"type": "bar", "tooltip": {"expr": "datum"}},
  "encoding": {"x": {"field": "x", "type": "ordinal"}, "y": {"field": "z", "type": "quantitative"}}}"""
PAGE = ("""<!doctype html><html lang="en"><head><meta charset="utf-8">"""
        + "".join(f'<script src="/vega/{name}" defer></script>' for name in VEGA)
        + """<script src="/js/viz.js" defer></script></head><body>
<div class="vega-container"><script type="application/json" class="vega-spec">""" + SPEC
        + "</script></div></body></html>")


@requires_browser
@unittest.skipUnless(all(engine_path("static/vega/" + n).is_file() for n in VEGA),
                     "Vega not downloaded (tools/download-libraries.sh vega)")
class VegaUnderCsp(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        require_playwright()
        from playwright.sync_api import sync_playwright
        playwright = cls.enterClassContext(sync_playwright())
        cls.browsers = {}
        for name in BROWSERS:
            cls.browsers[name] = getattr(playwright, name).launch()
            cls.addClassCleanup(cls.browsers[name].close)
        cls.csp = enforcing_csp()

    def open_page(self, browser):
        context = self.browsers[browser].new_context()
        self.addCleanup(context.close)

        def answer(route):
            url = urlsplit(route.request.url)
            if url.netloc != "vega.test":
                route.abort()
            elif url.path == "/":
                route.fulfill(content_type="text/html", body=PAGE,
                              headers={"Content-Security-Policy": self.csp})
            else:
                path = engine_path("static/" + url.path.lstrip("/"))
                if path.is_file():
                    route.fulfill(content_type=mimetypes.guess_type(path.name)[0] or "text/plain",
                                  body=path.read_bytes())
                else:
                    route.abort()

        context.route("**/*", answer)
        page = context.new_page()
        page.add_init_script("""window.violations = [];
            document.addEventListener('securitypolicyviolation',
                e => window.violations.push(e.violatedDirective + ' ' + e.blockedURI));""")
        page.goto(ORIGIN, wait_until="load")
        return page

    def test_a_chart_with_expressions_draws(self):
        for browser in BROWSERS:
            with self.subTest(browser=browser):
                page = self.open_page(browser)
                page.wait_for_selector(".vega-container .mark-rect path", state="attached", timeout=10000)
                # x > 1 keeps two of the three bars.
                self.assertEqual(page.locator(".vega-container .mark-rect path").count(), 2)
                self.assertEqual(page.evaluate("window.violations"), [])


if __name__ == "__main__":
    unittest.main()
