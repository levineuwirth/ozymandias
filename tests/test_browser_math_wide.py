"""An inline formula wider than its line scrolls, and only such a one, in
Chromium and Firefox (audit 2026-12-08, X3). Current source files, no
site build: math.js marks it .math-wide, typography.css makes that a
scroller, and the page stays as wide as the window.

    RUN_BROWSER_TESTS=1 .venv/bin/python -m unittest tests.test_browser_math_wide -v
"""
from __future__ import annotations

import mimetypes
import unittest
from urllib.parse import urlsplit

from tests._browser import BrowserCase, BROWSERS, requires_browser
from tests._helpers import engine_path

ORIGIN = "http://math.test"


def formula(n: int) -> str:
    terms = "<mo>+</mo>".join(f"<msub><mi>x</mi><mn>{i}</mn></msub>" for i in range(1, n + 1))
    return f'<span class="math inline"><math display="inline"><mrow>{terms}</mrow></math></span>'


# A formula with a word in it, as texmath writes \operatorname{logistic}:
# a word the prose's hyphenation could break.
WORDED = ('<span class="math inline"><math display="inline"><mrow><msub><mi>p</mi><mrow><mi>m</mi><mi>i</mi></mrow>'
          '</msub><mo>=</mo><mrow><mi>logistic</mi><mo>&#x2061;</mo></mrow><mo stretchy="false" form="prefix">(</mo>'
          '<msub><mi>θ</mi><mi>m</mi></msub><mo>−</mo><msub><mi>b</mi><mi>i</mi></msub>'
          '<mo stretchy="false" form="postfix">)</mo></mrow></math></span>')

PAGE = f"""<!doctype html><html lang="en"><head><meta charset="utf-8">
<link rel="stylesheet" href="/css/typography.css">
<style>body {{ margin: 0; }} #markdownBody {{ padding: 0 12px; }}</style>
<script src="/js/math.js" defer></script></head><body><main id="markdownBody">
<p id="long">A sum: {formula(40)}, then more words.</p>
<p id="short">A pair: {formula(2)} in a sentence.</p>
<div hidden><p id="hidden">{formula(40)}</p></div>
<p id="worded" style="hyphens: auto">Responses with {WORDED}, a narrower structure.</p>
</main></body></html>"""


@requires_browser
class WideInlineMath(BrowserCase):
    SITE = False   # its pages are its own

    def open_page(self, browser, width):
        context = self.new_context(browser, viewport={"width": width, "height": 700})

        def answer(route):
            url = urlsplit(route.request.url)
            if url.netloc != "math.test":
                route.abort()
            elif url.path == "/":
                route.fulfill(content_type="text/html", body=PAGE)
            else:
                path = engine_path("static/" + url.path.lstrip("/"))
                if path.is_file():
                    route.fulfill(content_type=mimetypes.guess_type(path.name)[0] or "text/plain",
                                  body=path.read_bytes())
                else:
                    route.abort()

        context.route("**/*", answer)
        page = self.new_page(context)
        page.goto(ORIGIN, wait_until="load")
        page.wait_for_function("window.ozyMath")
        return page

    def test_only_a_formula_wider_than_its_line_scrolls(self):
        for browser in BROWSERS:
            with self.subTest(browser=browser):
                page = self.open_page(browser, 360)
                long = page.locator("#long .math")
                self.expect_marked(long)
                self.assertTrue(long.evaluate("e => e.scrollWidth > e.clientWidth"))
                self.assertLessEqual(page.evaluate("document.documentElement.scrollWidth"), 360)
                for other in ("#short .math", "#hidden .math"):
                    self.assertFalse(page.locator(other).evaluate(
                        "e => e.classList.contains('math-wide') || e.hasAttribute('tabindex')"), other)
                # Room enough again, and it is an inline formula like any other.
                page.set_viewport_size({"width": 4000, "height": 700})
                page.wait_for_function("!document.querySelector('#long .math').classList.contains('math-wide')")
                self.assertIsNone(long.get_attribute("tabindex"))

    def test_a_formula_s_box_is_as_wide_as_the_formula(self):
        # Chromium gave a formula with a word in it a box the width of its
        # line where the prose hyphenates, and drew the rest outside: 45px
        # of p_mi = logistic(θ_m − b_i) on a phone at the largest text
        # size. math.js, which measures the box, took it to fit, and the
        # page scrolled sideways (test_browser_page_map, Natural Order).
        for browser in BROWSERS:
            with self.subTest(browser=browser):
                page = self.open_page(browser, 1200)
                worded = page.locator("#worded .math")
                self.assertFalse(worded.evaluate("e => e.classList.contains('math-wide')"), "it fits")
                natural = worded.locator("math").evaluate("m => m.getBoundingClientRect().width")
                self.assertGreater(natural, 100)
                # A line a little narrower than the formula (the page's
                # padding is 24px): too narrow for it, and wide enough for
                # it with "logistic" broken, which is the box Chromium gave.
                narrow = int(natural) - 10 + 24
                page.set_viewport_size({"width": narrow, "height": 700})
                page.wait_for_function("document.querySelector('#worded .math').classList.contains('math-wide')",
                                       timeout=5000)
                self.expect_marked(worded)
                box, held = worded.locator("math").evaluate(
                    "m => [m.getBoundingClientRect().width, m.scrollWidth]")
                self.assertGreaterEqual(box + 1, held, "the formula's box is narrower than the formula")
                self.assertAlmostEqual(box, natural, delta=3, msg="the formula is its own width on any line")
                self.assertLessEqual(page.evaluate("document.documentElement.scrollWidth"), narrow)

    def expect_marked(self, el):
        self.assertTrue(el.evaluate("e => e.classList.contains('math-wide')"))
        self.assertEqual(el.get_attribute("tabindex"), "0")
        self.assertEqual(el.get_attribute("role"), "group")
        self.assertEqual(el.get_attribute("aria-label"), "Formula, scrolls sideways")


if __name__ == "__main__":
    unittest.main()
