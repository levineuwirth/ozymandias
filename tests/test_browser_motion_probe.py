"""The reduced-motion sweep's probe (tools/browser/motion_run.py) counts
motion and nothing else, in Chromium and Firefox. Its own page, no site
build.

Reduced motion leaves every element a 0.01 ms transition (nav.css), and
such a transition is `running` for the frame in which a style changed.
The probe listed every running animation, so on a busy machine, where a
late style change shared a frame with the sample, a page that moved
nothing failed "script animations" with four `CSSTransition 0.01`
(2026-12-27; it passed when run again). Checked here without the load: a
style changed in the very task that asks.

    RUN_BROWSER_TESTS=1 .venv/bin/python -m unittest tests.test_browser_motion_probe -v
"""
from __future__ import annotations

import ast
import unittest
from urllib.parse import urlsplit

from tests._browser import BrowserCase, BROWSERS, requires_browser
from tests._helpers import engine_path

ORIGIN = "http://motion.test"
PAGE = """<!doctype html><html lang="en"><head><meta charset="utf-8">
<link rel="stylesheet" href="/css/nav.css">
<style>.box { width: 40px; height: 40px; background: #555; transition: opacity 0.3s; }</style></head>
<body><div class="box" id="a"></div><div class="box" id="b"></div></body></html>"""


def probe() -> str:
    """The probe as the sweep runs it: the script's own text, since the
    script sweeps a site when it is imported."""
    tree = ast.parse(engine_path("tools/browser/motion_run.py").read_text(encoding="utf-8"))
    for node in tree.body:
        if isinstance(node, ast.Assign) and getattr(node.targets[0], "id", None) == "PROBE":
            return ast.literal_eval(node.value)
    raise AssertionError("motion_run.py has no PROBE")


# Change what transitions, have the change take effect, and ask at once.
CHANGE_AND_ASK = """(() => {
  for (const el of document.querySelectorAll('.box')) { getComputedStyle(el).opacity; el.style.opacity = '0.4'; getComputedStyle(el).opacity; }
  return (%s)();
})()"""
ANIMATE_AND_ASK = """(() => {
  document.getElementById('a').animate([{opacity: 0}, {opacity: 1}], %s);
  return (%s)();
})()"""


@requires_browser
class MotionProbe(BrowserCase):
    SITE = False   # its page is its own

    def open_page(self, browser: str, reduced: bool):
        context = self.new_context(browser, viewport={"width": 600, "height": 400},
                                   reduced_motion="reduce" if reduced else "no-preference")

        def answer(route):
            url = urlsplit(route.request.url)
            if url.netloc != "motion.test":
                route.abort()
            elif url.path == "/":
                route.fulfill(content_type="text/html", body=PAGE)
            elif url.path == "/css/nav.css":
                route.fulfill(content_type="text/css", body=engine_path("static/css/nav.css").read_bytes())
            else:
                route.abort()

        context.route("**/*", answer)
        page = self.new_page(context)
        page.goto(ORIGIN, wait_until="load")
        return page

    def test_the_transitions_reduced_motion_leaves_are_not_script_animations(self):
        for browser in BROWSERS:
            with self.subTest(browser=browser):
                page = self.open_page(browser, reduced=True)
                # The page is as the site's are: a transition of 0.01 ms.
                self.assertAlmostEqual(page.evaluate(
                    "parseFloat(getComputedStyle(document.getElementById('a')).transitionDuration)"), 0.00001)
                # And one is running when the probe asks, which is the case in question.
                self.assertEqual(page.evaluate("""(() => {
                    for (const el of document.querySelectorAll('.box')) { getComputedStyle(el).opacity; el.style.opacity = '0.7'; getComputedStyle(el).opacity; }
                    return document.getAnimations().filter(a => a.playState === 'running').length; })()"""), 2)
                found = page.evaluate(CHANGE_AND_ASK % probe())
                self.assertEqual(found["webAnims"], [])
                self.assertEqual((found["anim"], found["nTrans"]), ([], 0))

    def test_a_transition_that_moves_is_still_found_and_named(self):
        for browser in BROWSERS:
            with self.subTest(browser=browser):
                page = self.open_page(browser, reduced=False)
                found = page.evaluate(CHANGE_AND_ASK % probe())
                self.assertEqual(len(found["webAnims"]), 2, found)
                self.assertRegex(found["webAnims"][0], r"^CSSTransition 300 on DIV\.box$")
                self.assertEqual(found["nTrans"], 2)

    def test_a_script_s_animation_is_found_under_reduced_motion(self):
        # The stylesheet's rule does not reach element.animate: this is
        # what the check is for. One that repeats for ever counts however
        # short its turn.
        for browser in BROWSERS:
            for timing, shown in (("{duration: 5000}", "5000"), ("{duration: 0.5, iterations: Infinity}", "0.5")):
                with self.subTest(browser=browser, timing=timing):
                    page = self.open_page(browser, reduced=True)
                    found = page.evaluate(ANIMATE_AND_ASK % (timing, probe()))
                    self.assertEqual(found["webAnims"], [f"Animation {shown} on DIV.box"])


if __name__ == "__main__":
    unittest.main()
