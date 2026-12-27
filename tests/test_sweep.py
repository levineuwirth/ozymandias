"""The harness's sweeps walk a site's pages through one loop.

tools/browser/lib.py's `sweep` launches the browser, opens each pass's
context, visits each page and writes the records. Seven scripts (axe, CSP,
keyboard, motion, no-JS, overflow, perf) each had the loop written out, and
the copies had drifted: a page that failed was recorded as `error`, `err` or
`goto_err`, so each test looked for its own script's word, and perf_run.py
caught nothing, so one page that would not load ended its run and with it
every test of the module that ran it. Two of them held one site's content:
the motion sweep tried the slideshow on the page *named* photo-series, and
the CSP sweep searched for words of one site's essays (audit 2026-12-24,
T-8).

The loop is tried here on a browser of this module's making, so the module
needs none; tests/test_browser_*.py run the scripts on real ones.
"""

from __future__ import annotations

import contextlib
import json
import os
import re
import sys
import tempfile
import types
import unittest
from pathlib import Path
from unittest import mock

from tests._helpers import ENGINE, load_tool

HARNESS = ENGINE / "tools/browser"
SWEEPS = ("axe_run.py", "csp_run.py", "kbd_run.py", "motion_run.py", "nojs_run.py",
          "overflow_run.py", "perf_run.py")
ROUTES = """\
pages:
  home: /
  about: /about.html
  essay: /essays/one.html
  gone: /gone
motion: [home, essay]
"""


class Browser:
    """What lib.sweep asks of Playwright, kept as a list of what was asked."""

    def __init__(self, log: list, launch: dict):
        self.log = log
        log.append(("launch", launch))

    def new_context(self, **options):
        return Context(self.log, options)

    def close(self):
        self.log.append(("browser closed",))


class Context:
    def __init__(self, log: list, options: dict):
        self.log, self.options = log, options
        log.append(("context", options))

    def add_init_script(self, script):
        self.log.append(("script", script))

    def new_page(self):
        return self              # a page is told apart by its context here

    def close(self):
        self.log.append(("context closed", self.options))


class Sweep(unittest.TestCase):
    def setUp(self) -> None:
        tmp = tempfile.TemporaryDirectory(prefix="sweep-")
        self.addCleanup(tmp.cleanup)
        self.site, self.out = Path(tmp.name) / "site", Path(tmp.name) / "out"
        (self.site / "tests").mkdir(parents=True)
        (self.site / "tests/routes.yaml").write_text(ROUTES)
        self.log: list = []

        @contextlib.contextmanager
        def sync_playwright():
            launcher = types.SimpleNamespace(launch=lambda **options: Browser(self.log, options))
            yield types.SimpleNamespace(chromium=launcher, firefox=launcher)

        api = types.ModuleType("playwright.sync_api")
        api.sync_playwright = sync_playwright
        patches = [mock.patch.dict(os.environ, {"SITE_ROOT": str(self.site), "BROWSER_OUT": str(self.out)}),
                   mock.patch.dict(sys.modules, {"playwright": types.ModuleType("playwright"),
                                                 "playwright.sync_api": api})]
        for patch in patches:
            patch.start()
            self.addCleanup(patch.stop)
        path = list(sys.path)
        self.addCleanup(sys.path.__setitem__, slice(None), path)
        self.lib = load_tool("browser/lib.py", "harness_lib_under_test")

    def report(self, name: str) -> dict:
        return json.loads((self.out / name).read_text())

    def asked(self, what: str) -> list:
        return [entry[1:] for entry in self.log if entry[0] == what]

    def test_the_pages_are_the_site_s_in_its_order_as_a_run_narrows_them(self):
        chosen = self.lib.chosen
        self.assertEqual([name for name, _ in chosen()], ["home", "about", "essay", "gone"])
        self.assertEqual(chosen(["essay", "home"]), [("home", "/"), ("essay", "/essays/one.html")],
                         "a list's pages, in the site's order")
        self.assertEqual([name for name, _ in chosen(skip=["gone"], only={"gone", "about"})], ["about"])
        self.assertEqual([name for name, _ in chosen(["home", "essay"], only={"essay", "about"})], ["essay"])
        self.assertEqual(chosen([]), [], "a list that names no page is no page, not every page")

    def test_a_record_goes_by_its_page_and_its_pass(self):
        lib = self.lib
        lib.sweep("chromium", "plain.json", lib.chosen(["home", "essay"]),
                  lambda page, name, path, label: {"path": path, "label": label})
        self.assertEqual(self.report("plain.json"),
                         {"home": {"path": "/", "label": None},
                          "essay": {"path": "/essays/one.html", "label": None}})
        lib.sweep("firefox", "wide.json", lib.chosen(["home"]),
                  lambda page, name, path, label: [label],
                  [lib.Variant("320"), lib.Variant("1440x900|dark")])
        self.assertEqual(self.report("wide.json"), {"home|320": ["320"], "home|1440x900|dark": ["1440x900|dark"]})

    def test_a_page_that_fails_costs_its_own_record_and_no_other(self):
        seen = []

        def visit(page, name, path, label):
            seen.append(name)
            if name == "about":
                raise TimeoutError("Timeout 30000ms exceeded " + "x" * 400)
            return {"ok": True}

        for fresh in (False, True):
            with self.subTest(fresh=fresh), contextlib.redirect_stdout(None):
                seen.clear()
                self.lib.sweep("chromium", "failed.json", self.lib.chosen(), visit, fresh=fresh)
                report = self.report("failed.json")
                self.assertEqual(seen, ["home", "about", "essay", "gone"], "the sweep went on")
                self.assertEqual(sorted(report["about"]), ["error"])
                self.assertTrue(report["about"]["error"].startswith("Timeout 30000ms exceeded"))
                self.assertLessEqual(len(report["about"]["error"]), 300)
                self.assertEqual([name for name, rec in report.items() if rec == {"ok": True}],
                                 ["home", "essay", "gone"])

    def test_a_pass_has_one_context_and_a_fresh_sweep_one_to_each_page(self):
        lib = self.lib
        guarded = []
        passes = [lib.Variant("a", {"viewport": 1}, ("first", "second")), lib.Variant("b", {"viewport": 2})]

        def visit(page, name, path, label):
            if name == "about":
                raise RuntimeError("no")
            return page.options

        with contextlib.redirect_stdout(None):
            lib.sweep("chromium", "shared.json", lib.chosen(), visit, passes,
                      launch={"args": ["--quiet"]}, guard=guarded.append)
        self.assertEqual(self.asked("launch"), [({"args": ["--quiet"]},)])
        self.assertEqual(self.asked("context"), [({"viewport": 1},), ({"viewport": 2},)])
        self.assertEqual(self.asked("script"), [("first",), ("second",)], "the first pass's scripts, and no other's")
        self.assertEqual([ctx.options for ctx in guarded], [{"viewport": 1}, {"viewport": 2}])
        self.assertEqual(self.report("shared.json")["gone|b"], {"viewport": 2})
        self.assertEqual(self.log[-1], ("browser closed",))

        self.log.clear()
        guarded.clear()
        with contextlib.redirect_stdout(None):
            lib.sweep("chromium", "fresh.json", lib.chosen(), visit, passes[:1], fresh=True, guard=guarded.append)
        self.assertEqual(len(self.asked("context")), 4, "a context to each page")
        self.assertEqual(len(self.asked("context closed")), 4, "each closed, the failed page's too")
        self.assertEqual(len(guarded), 4)
        self.assertEqual(self.asked("script"), [("first",), ("second",)] * 4)

    def test_a_context_is_kept_from_the_network_unless_the_sweep_says(self):
        lib = self.lib
        routed = []
        with mock.patch.object(Context, "route", lambda self, pattern, handler: routed.append(pattern), create=True), \
                mock.patch.dict(os.environ, {"BROWSER_OFFLINE": "1"}):
            lib.sweep("chromium", "offline.json", lib.chosen(["home"]), lambda *a: {})
            self.assertEqual(len(routed), 1, "lib.offline, by default")
            lib.sweep("chromium", "open.json", lib.chosen(["home"]), lambda *a: {}, guard=None)
            self.assertEqual(len(routed), 1, "none where the sweep is meant to meet the network")


class OneLoop(unittest.TestCase):
    """The scripts hold what each looks at on a page; lib.py walks."""

    def source(self, script: str) -> str:
        return (HARNESS / script).read_text(encoding="utf-8")

    def test_no_sweep_launches_a_browser_or_opens_a_context_of_its_own(self):
        for script in SWEEPS:
            with self.subTest(script=script):
                text = self.source(script)
                self.assertRegex(text, r"(?m)^sweep\(", "it runs through lib.sweep")
                for own in ("sync_playwright", ".launch(", "new_context(", "for name, path in ROUTES", "dump("):
                    self.assertNotIn(own, text)

    def test_a_failed_page_has_one_name_in_every_report(self):
        for script in SWEEPS:
            with self.subTest(script=script):
                text = self.source(script)
                keys = set(re.findall(r"""\b(?:rec|res)(?:\[[^\]]*\])?\['(\w*err\w*)'\]""", text))
                keys |= set(re.findall(r"""\{'(\w*err\w*)':""", text))
                # The CSP sweep's record also lists what the page itself
                # reported, and what its probes could not do.
                self.assertLessEqual(keys, {"error", "pageerrors", "jserrs", "reserrs", "features_err"})
        tests = "".join((ENGINE / "tests" / f"test_browser_{m}.py").read_text(encoding="utf-8")
                        for m in ("a11y", "csp", "layout"))
        self.assertEqual(re.findall(r"""assertNotIn\("(err|goto_err)\"""", tests), [])
        self.assertGreaterEqual(len(re.findall(r"""assertNotIn\("error\"""", tests)), 4)

    def test_no_sweep_knows_a_page_by_a_name_or_a_site_by_its_words(self):
        for script in SWEEPS:
            with self.subTest(script=script):
                text = self.source(script)
                # A page's name is each site's own: a script asks the route
                # list which page it is (a role, a probe, a list).
                self.assertEqual(re.findall(r"""(?<![\w.])name (?:==|in) \(?['"]""", text), [])
        # What the search probe types is routes.yaml's `queries`.
        probe = self.source("csp_run.py").split("def search_probe(page):")[1].split("\ndef ")[0]
        typed = re.findall(r"\.fill\((.*)\)", probe)
        self.assertEqual(len(typed), 2)
        for argument in typed:
            self.assertRegex(argument, r"QUERIES\['(keyword|semantic)'\]$")


if __name__ == "__main__":
    unittest.main()
