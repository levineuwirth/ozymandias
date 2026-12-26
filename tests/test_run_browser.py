"""tests/run_browser.py, and the cleanup in tests/_browser.py it relies on,
with fake modules in a scratch root and a fake harness script.

Checked: module names are taken once each, however spelled; the memory
floor holds with nothing running (the runner waits, then stops and names
what it did not run); a stopped runner (SIGTERM or SIGINT) stops its
modules, killing one that ignores SIGTERM after the grace period, and a
child that ignores it under a module that does not (the group is killed,
not only its leader); a module stopped during setUpClass, where unittest
runs no class cleanup, still stops the harness scripts it started in
sessions of their own, a stubborn child of theirs included; and the whole
chain, runner to module to harness script to its stubborn child, stops
from the runner (the module's cleanup must end before the runner's grace
does, or the runner kills the module with the child still there).

And of the modules it runs: each takes its browsers, its pages and the
watch for script errors from tests/_browser.BrowserCase (OneSetup).
"""

from __future__ import annotations

import hashlib
import importlib.util
import json
import os
import re
import shutil
import signal
import subprocess
import sys
import tempfile
import time
import unittest
from pathlib import Path

from tests._helpers import ENGINE, SITE_ROOT, engine_path

RUNNER = engine_path("tests/run_browser.py")
# The directory holding the tests package, for scripts that import it.
PACKAGE_ROOT = RUNNER.parent.parent

# A process in its parent's group that ignores SIGTERM, records its pid in
# argv[1] and waits.
STUBBORN_CHILD = (
    "import os, pathlib, signal, sys, time; signal.signal(signal.SIGTERM, signal.SIG_IGN); "
    "pathlib.Path(sys.argv[1]).write_text(str(os.getpid())); time.sleep(120)")

# A browser-test module that records its pid, then waits (in setUpClass, as
# the real ones do their work) until it is stopped; it may ignore SIGTERM,
# or leave a child that does.
FAKE_MODULE = """
import os, pathlib, signal, subprocess, sys, time, unittest
class Fake(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if os.environ.get("FAKE_STUBBORN"):
            signal.signal(signal.SIGTERM, signal.SIG_IGN)
        if os.environ.get("FAKE_CHILD_MARK"):
            subprocess.Popen([sys.executable, "-c", os.environ["STUBBORN_CHILD"], os.environ["FAKE_CHILD_MARK"]])
        pathlib.Path(os.environ["FAKE_MARK"]).write_text(str(os.getpid()))
        time.sleep(120)
    def test_nothing(self):
        pass
"""

# A harness script that records its pid and sleeps; it may leave a child
# that ignores SIGTERM, in its own group.
SLEEPER = """
import os, pathlib, subprocess, sys, time
if os.environ.get("SLEEPER_CHILD_MARK"):
    subprocess.Popen([sys.executable, "-c", os.environ["STUBBORN_CHILD"], os.environ["SLEEPER_CHILD_MARK"]])
pathlib.Path(os.environ["SLEEPER_MARK"]).write_text(str(os.getpid()))
time.sleep(120)
"""

# A module whose setUpClass starts SLEEPER through the real run_harness;
# DRIVER runs it as a script.
HARNESS_MODULE = """
import pathlib, sys, unittest
sys.path.insert(0, {root!r})
from tests._browser import run_harness
class Driver(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        run_harness(cls, "http://127.0.0.1:9", pathlib.Path({out!r}), [[{sleeper!r}, "x"]], seconds=120)
    def test_nothing(self):
        pass
"""
DRIVER = HARNESS_MODULE + """unittest.main(argv=["driver"])
"""


def alive(pid: int) -> bool:
    """Running, and not a zombie waiting to be reaped."""
    try:
        state = Path(f"/proc/{pid}/stat").read_text().rsplit(")", 1)[1].split()[0]
    except (OSError, IndexError):
        return False
    return state != "Z"


def wait_until(predicate, seconds: float) -> bool:
    deadline = time.monotonic() + seconds
    while time.monotonic() < deadline:
        if predicate():
            return True
        time.sleep(0.1)
    return predicate()


def kill(pid: int) -> None:
    """Cleanup: a process a failing test left behind."""
    try:
        os.kill(pid, signal.SIGKILL)
    except ProcessLookupError:
        pass


def read_pid(mark: Path, seconds: float = 20) -> int:
    if not wait_until(lambda: mark.exists() and mark.read_text().strip(), seconds):
        raise AssertionError(f"{mark.name} never written")
    return int(mark.read_text())


class RunBrowser(unittest.TestCase):
    def setUp(self) -> None:
        tmp = tempfile.TemporaryDirectory(prefix="run-browser-")
        self.addCleanup(tmp.cleanup)
        self.tmp = Path(tmp.name)
        (self.tmp / "tests").mkdir()
        (self.tmp / "tests" / "test_browser_fake.py").write_text(FAKE_MODULE)
        self.mark = self.tmp / "fake.pid"

    def runner(self, *args: str, **env: str) -> subprocess.Popen:
        proc = subprocess.Popen([sys.executable, str(RUNNER), *args],
                                env={**os.environ, "BROWSER_TESTS_ROOT": str(self.tmp), "SITE_ROOT": str(self.tmp),
                                     "FAKE_MARK": str(self.mark), "BROWSER_MIN_FREE_GB": "0",
                                     "STUBBORN_CHILD": STUBBORN_CHILD, **env},
                                stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True)
        self.addCleanup(lambda: proc.poll() is None and proc.kill())
        return proc

    def test_names_once_each(self) -> None:
        spec = importlib.util.spec_from_file_location("run_browser", RUNNER)
        runner = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(runner)
        self.assertEqual(runner.modules(["nav", "test_browser_nav", "toc", "nav"]),
                         ["test_browser_nav", "test_browser_toc"])
        with self.assertRaises(SystemExit):
            runner.modules(["no_such_module"])

    def test_a_site_s_own_modules_are_run_too(self) -> None:
        # Only the engine's were found, and the site's were never run
        # (audit 2026-12-08, T02). A site module imports the engine's
        # helpers, as the real ones do.
        site = self.tmp / "site"
        (site / "tests").mkdir(parents=True)
        (self.tmp / "tests" / "__init__.py").write_text("")
        (self.tmp / "tests" / "_shared.py").write_text("WORD = 'engine'\n")
        (self.tmp / "tests" / "test_browser_fake.py").unlink()
        (site / "tests" / "test_browser_own.py").write_text(
            "import os, pathlib, unittest\nfrom tests._shared import WORD\n"
            "class Own(unittest.TestCase):\n    def test_it(self):\n"
            "        pathlib.Path(os.environ['FAKE_MARK']).write_text(WORD + ' ' + os.getcwd())\n")
        proc = self.runner(SITE_ROOT=str(site))
        out, _ = proc.communicate(timeout=60)
        self.assertEqual(proc.returncode, 0, out)
        self.assertEqual(self.mark.read_text(), f"engine {site}")
        (site / "tests" / "test_browser_fake.py").write_text("")
        (self.tmp / "tests" / "test_browser_fake.py").write_text("")
        proc = self.runner("fake", SITE_ROOT=str(site))
        out, _ = proc.communicate(timeout=60)
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("both the engine's and the site's", out)

    def test_the_memory_floor_holds_with_nothing_running(self) -> None:
        proc = self.runner(BROWSER_MIN_FREE_GB="1e9", BROWSER_MEM_WAIT="1")
        out, _ = proc.communicate(timeout=30)
        self.assertEqual(proc.returncode, 1, out)
        self.assertIn("not run: test_browser_fake", out)
        self.assertFalse(self.mark.exists(), "a module started below the memory floor")

    def test_a_stopped_runner_stops_its_modules(self) -> None:
        child_mark = self.tmp / "child.pid"
        for sig in (signal.SIGTERM, signal.SIGINT):
            for case in ("cooperative", "ignores SIGTERM", "its child ignores SIGTERM"):
                with self.subTest(signal=sig.name, module=case):
                    self.mark.unlink(missing_ok=True)
                    child_mark.unlink(missing_ok=True)
                    env = {"BROWSER_STOP_GRACE": "2"}
                    if case == "ignores SIGTERM":
                        env["FAKE_STUBBORN"] = "1"
                    if case == "its child ignores SIGTERM":
                        env["FAKE_CHILD_MARK"] = str(child_mark)
                    proc = self.runner(**env)
                    pids = [read_pid(self.mark)]
                    if "FAKE_CHILD_MARK" in env:
                        pids.append(read_pid(child_mark))
                    for pid in pids:
                        self.addCleanup(kill, pid)
                    proc.send_signal(sig)
                    out, _ = proc.communicate(timeout=20)
                    self.assertEqual(proc.returncode, 128 + sig, out)
                    for pid in pids:
                        self.assertTrue(wait_until(lambda: not alive(pid), 10),
                                        f"{pid} outlived the runner")

    def test_harness_scripts_stop_with_their_module(self) -> None:
        # Stopped during setUpClass: unittest runs no class cleanup there.
        sleeper = self.tmp / "sleeper.py"
        sleeper.write_text(SLEEPER)
        driver = self.tmp / "driver.py"
        driver.write_text(DRIVER.format(root=str(PACKAGE_ROOT), out=str(self.tmp / "out"), sleeper=str(sleeper)))
        for sig in (signal.SIGTERM, signal.SIGINT):
            for stubborn_child in (False, True):
                with self.subTest(signal=sig.name, child_ignores_sigterm=stubborn_child):
                    mark = self.tmp / f"sleeper-{sig.name}-{stubborn_child}.pid"
                    child = self.tmp / f"child-{sig.name}-{stubborn_child}.pid"
                    env = {**os.environ, "SLEEPER_MARK": str(mark), "BROWSER_HARNESS_GRACE": "2",
                           "STUBBORN_CHILD": STUBBORN_CHILD}
                    if stubborn_child:
                        env["SLEEPER_CHILD_MARK"] = str(child)
                    proc = subprocess.Popen([sys.executable, str(driver)], env=env,
                                            stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
                    self.addCleanup(lambda p=proc: p.poll() is None and p.kill())
                    pids = [read_pid(mark)] + ([read_pid(child)] if stubborn_child else [])
                    for pid in pids:
                        self.addCleanup(kill, pid)
                    proc.send_signal(sig)
                    proc.wait(timeout=30)
                    for pid in pids:
                        self.assertTrue(wait_until(lambda: not alive(pid), 15),
                                        f"{pid} outlived its module")

    def test_a_stopped_runner_stops_the_whole_chain(self) -> None:
        sleeper = self.tmp / "sleeper.py"
        sleeper.write_text(SLEEPER)
        (self.tmp / "tests" / "test_browser_chain.py").write_text(
            HARNESS_MODULE.format(root=str(PACKAGE_ROOT), out=str(self.tmp / "out"), sleeper=str(sleeper)))
        for sig in (signal.SIGTERM, signal.SIGINT):
            with self.subTest(signal=sig.name):
                mark = self.tmp / f"sleeper-{sig.name}.pid"
                child = self.tmp / f"child-{sig.name}.pid"
                proc = self.runner("chain", BROWSER_STOP_GRACE="3", SLEEPER_MARK=str(mark),
                                   SLEEPER_CHILD_MARK=str(child))
                pids = [read_pid(mark), read_pid(child)]
                for pid in pids:
                    self.addCleanup(kill, pid)
                proc.send_signal(sig)
                out, _ = proc.communicate(timeout=20)
                self.assertEqual(proc.returncode, 128 + sig, out)
                for pid in pids:
                    self.assertTrue(wait_until(lambda: not alive(pid), 10), f"{pid} outlived the runner")



# What a browser module may still do for itself, and why (audit 2026-12-24,
# T-1): `module: {what: reason}`. Everything else goes through BrowserCase.
OWN_SETUP = {
    "test_browser_keyword.py": {
        ".new_page(": "choose_term asks Pagefind for a term in the class's setup, where no test is running",
    },
    "test_browser_score.py": {
        ".new_context(": "the audio probe runs in the class's setup, where no test is running",
        ".new_page(": "the same probe",
    },
}
BY_HAND = {
    "sync_playwright": re.compile(r"\bsync_playwright\b"),
    ".launch(": re.compile(r"(?<!\bcls)(?<!\bself)\.launch\("),
    ".new_context(": re.compile(r"(?<!\bself)\.new_context\("),
    ".new_page(": re.compile(r"(?<!\bself)\.new_page\("),
    '"pageerror"': re.compile(r"""["']pageerror["']"""),
}


class OneSetup(unittest.TestCase):
    """The browser modules start Playwright, launch their browsers, open
    their pages and watch them for script errors through
    tests/_browser.BrowserCase. Forty of them pasted the class setup, and
    eleven of those copies had lost the watch (audit 2026-12-24, T-1)."""

    def modules(self):
        found = sorted(ENGINE.glob("tests/test_browser_*.py"))
        if SITE_ROOT.resolve() != ENGINE.resolve():
            found += sorted(SITE_ROOT.glob("tests/test_browser_*.py"))
        self.assertGreater(len(found), 40)
        return found

    def test_no_module_sets_a_browser_up_by_hand(self) -> None:
        used = set()
        for module in self.modules():
            text = module.read_text(encoding="utf-8")
            allowed = OWN_SETUP.get(module.name, {})
            for what, pattern in BY_HAND.items():
                with self.subTest(module=module.name, what=what):
                    lines = [n for n, line in enumerate(text.splitlines(), 1) if pattern.search(line)]
                    if what in allowed:
                        used.add((module.name, what))
                        self.assertTrue(lines, f"{module.name} no longer has {what}: drop it from OWN_SETUP")
                    else:
                        self.assertEqual(lines, [], f"{module.name} has {what} of its own: BrowserCase has it "
                                                    "(new_context, new_page, launch), or OWN_SETUP says why not")
        listed = {(name, what) for name, whats in OWN_SETUP.items() for what in whats}
        self.assertEqual(listed - used, set(), "OWN_SETUP names a module that is gone")

    def test_the_patterns_find_what_they_are_for(self) -> None:
        by_hand = {
            "sync_playwright": "        playwright = cls.enterClassContext(sync_playwright())",
            ".launch(": "            cls.browsers[name] = getattr(playwright, name).launch()",
            ".new_context(": "        context = self.browsers[browser].new_context(viewport=size)",
            ".new_page(": "        page = context.new_page()",
            '"pageerror"': '        page.on("pageerror", lambda e: errors.append(str(e)))',
        }
        through_the_base = ("        cls.launch(RESISTING, 'firefox')", "        self.launch('scrollbars', 'chromium')",
                            "        context = self.new_context(browser, viewport=size)",
                            "        page = self.new_page(context)", "        page = self.new_page(self.new_context(name))")
        for what, pattern in BY_HAND.items():
            with self.subTest(what=what):
                self.assertRegex(by_hand[what], pattern)
                for line in through_the_base:
                    self.assertNotRegex(line, pattern)


class BrowserImports(unittest.TestCase):
    """Fresh interpreters catch imports hidden by an already loaded sitelib:
    the harness takes sitelib from the engine's tools/ above it, and axe-core
    from beside its pin there."""

    def check(self, script: str) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tools = Path(tmp) / "checkout/engine/tools"
            harness = pins = tools / "browser"
            harness.mkdir(parents=True)
            # sitelib, and front_matter, which routes reads pages with.
            for name in ("sitelib", "front_matter"):
                shutil.copy2(engine_path(f"tools/{name}.py"), tools / f"{name}.py")
            for name in (script, "routes"):
                shutil.copy2(engine_path(f"tools/browser/{name}.py"), harness / f"{name}.py")
            payload = b"// already verified axe fixture\n"
            (pins / "axe.min.js").write_bytes(payload)
            (pins / "axe-version").write_text(
                f"test-version {hashlib.sha256(payload).hexdigest()}\n")
            # SITE_ROOT and cwd are deliberately outside the code checkout.
            # A site-local module must never supply engine helpers.
            site = Path(tmp) / "site"
            (site / "tools").mkdir(parents=True)
            (site / "tools/sitelib.py").write_text("raise AssertionError('site helper imported')")
            (site / "tests").mkdir()
            (site / "tests/routes.yaml").write_text("pages: {home: /}\n")
            env = {**os.environ, "SITE_ROOT": str(site), "BROWSER_OUT": str(site / "out")}
            probe = (
                "import json, runpy, sys; "
                "m = runpy.run_path(sys.argv[1]); "
                "print(json.dumps([m['sitelib'].__file__, "
                "str(m.get('AXE', m.get('TARGET')))])); "
                + ("sys.exit(m['main']())" if script == "fetch_axe" else "")
            )
            done = subprocess.run(
                [sys.executable, "-I", "-B", "-c", probe, str(harness / f"{script}.py")],
                cwd=site, env=env, capture_output=True, text=True, timeout=10)
            self.assertEqual(done.returncode, 0, done.stderr)
            self.assertEqual(json.loads(done.stdout),
                             [str(tools / "sitelib.py"), str(pins / "axe.min.js")])
            self.assertEqual((pins / "axe.min.js").read_bytes(), payload)

    def test_lib_imports_the_engine_s_helpers(self) -> None:
        self.check("lib")

    def test_fetch_axe_imports_the_engine_s_helpers(self) -> None:
        self.check("fetch_axe")


if __name__ == "__main__":
    unittest.main()
