"""What drives a browser over a built site serves it one way.

tools/browser/served.py holds what the browser tests (tests/_browser.py)
and the preservation record (tools/browser/preserve.py) each had a copy of:
the policy the site's nginx enforces, serve.py started and answering, and
the day no season dresses. The copies had drifted: given a
security-headers.conf with no policy line, or with two, the tests stopped
and the record was taken under no policy at all, without a word; only the
tests checked that the server answered (audit 2026-12-24, T-7).
"""

from __future__ import annotations

import datetime
import re
import tempfile
import unittest
import urllib.request
from pathlib import Path

from tests._helpers import ENGINE, load_tool

served = load_tool("browser/served.py", "served_under_test")
preserve = load_tool("browser/preserve.py", "preserve_served")

POLICY = "default-src 'self'; img-src 'self' data:"
LINE = f'add_header Content-Security-Policy "{POLICY}" always;\n'
OTHER = 'add_header X-Content-Type-Options "nosniff" always;\n'


class Policy(unittest.TestCase):
    def setUp(self) -> None:
        tmp = tempfile.TemporaryDirectory(prefix="served-policy-")
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)
        (self.root / "nginx").mkdir()
        self.conf = self.root / "nginx/security-headers.conf"

    def test_the_one_policy_line_is_the_policy(self):
        for text in (LINE, OTHER + LINE, OTHER + "# " + LINE):
            with self.subTest(text=text):
                self.conf.write_text(text)
                self.assertEqual(served.enforcing_policy(self.conf), POLICY)
                self.assertEqual(preserve.enforcing_policy(self.root), POLICY)

    def test_none_or_two_stop_whoever_asks(self):
        for text, count in ((OTHER, 0), (LINE + "# " + LINE, 2),
                            (LINE.replace(" always", ""), 0)):
            with self.subTest(text=text):
                self.conf.write_text(text)
                with self.assertRaisesRegex(ValueError, f"expected one .* found {count}"):
                    served.enforcing_policy(self.conf)
                # The record is not taken under no policy instead.
                with self.assertRaisesRegex(SystemExit, f"preserve: expected one .* found {count}"):
                    preserve.enforcing_policy(self.root)

    def test_a_site_that_keeps_no_policy_is_recorded_under_none(self):
        self.assertEqual(preserve.enforcing_policy(self.root), "")


class Server(unittest.TestCase):
    def setUp(self) -> None:
        tmp = tempfile.TemporaryDirectory(prefix="served-server-")
        self.addCleanup(tmp.cleanup)
        self.work = Path(tmp.name)
        self.site = self.work / "site"
        self.site.mkdir()

    def test_it_answers_under_the_policy_and_stops_afterwards(self):
        (self.site / "index.html").write_text("<!doctype html><title>Home</title>")
        with served.server(self.site, self.work, POLICY) as base:
            with urllib.request.urlopen(base + "/", timeout=10) as home:
                self.assertEqual(home.headers["Content-Security-Policy"].split("; report-uri")[0], POLICY)
        with self.assertRaises(OSError):
            urllib.request.urlopen(base + "/", timeout=5)
        with served.server(self.site, self.work) as base:
            with urllib.request.urlopen(base + "/", timeout=10) as home:
                # serve.py's framing header alone, as with --mode none.
                self.assertNotIn("default-src", home.headers["Content-Security-Policy"])

    def test_a_server_with_no_home_page_is_not_handed_over(self):
        with self.assertRaisesRegex(RuntimeError, "answered / with 404"):
            with served.server(self.site, self.work):
                self.fail("yielded a server whose / is not there")

    def test_one_that_does_not_start_says_why(self):
        with self.assertRaisesRegex(RuntimeError, "did not start"):
            with served.server(self.site, self.work, options=["--no-such-option"]):
                self.fail("yielded a server that never started")

    def test_the_record_stops_as_the_tests_do(self):
        with self.assertRaisesRegex(SystemExit, "preserve: serve.py answered / with 404"):
            with preserve.serve(self.work, self.site, self.work):
                self.fail("recorded from a server whose / is not there")


class OffSeason(unittest.TestCase):
    WINTER = {"id": "winter", "from": "12-01", "to": "01-10"}
    SPRING = {"id": "spring", "from": "01-11", "to": "01-12"}

    def test_a_window_holds_its_ends_and_runs_through_the_new_year(self):
        day = datetime.date
        for season, inside, outside in (
                (self.WINTER, [day(2026, 12, 1), day(2026, 12, 31), day(2027, 1, 1), day(2027, 1, 10)],
                 [day(2026, 11, 30), day(2027, 1, 11), day(2026, 6, 1)]),
                (self.SPRING, [day(2026, 1, 11), day(2026, 1, 12)], [day(2026, 1, 10), day(2026, 1, 13)])):
            for d in inside:
                self.assertTrue(served.in_window(season, d), (season["id"], d))
            for d in outside:
                self.assertFalse(served.in_window(season, d), (season["id"], d))

    def test_the_day_is_the_year_s_first_outside_every_window(self):
        self.assertEqual(served.off_season_day([], 2026), datetime.date(2026, 1, 1))
        self.assertEqual(served.off_season_day([self.WINTER, self.SPRING], 2027), datetime.date(2027, 1, 13))

    def test_seasons_that_cover_the_year_are_refused(self):
        with self.assertRaisesRegex(ValueError, "no day of 2026"):
            served.off_season_day([{"id": "always", "from": "01-01", "to": "12-31"}], 2026)


class OneHome(unittest.TestCase):
    """Nothing else under tools/ or tests/ reads the policy line, starts
    serve.py and reads its port, or spells the window rule."""

    WRITTEN_ONCE = {
        "the policy line's pattern": r"add_header Content-Security-Policy \"\(",
        "serve.py's port line": r"on 127\\\.0\\\.0\\\.1:\(\\d\+\)",
        "the season window rule": r"md >= \w+ or md <= \w+",
    }

    def test_each_is_written_in_served_py_alone(self):
        sources = [p for d in ("tools", "tests") for p in (ENGINE / d).rglob("*.py")
                   if p != Path(__file__).resolve()]
        self.assertGreater(len(sources), 100)
        for what, pattern in self.WRITTEN_ONCE.items():
            found = sorted(p.relative_to(ENGINE).as_posix() for p in sources
                           if re.search(pattern, p.read_text(encoding="utf-8")))
            self.assertEqual(found, ["tools/browser/served.py"], what)


if __name__ == "__main__":
    unittest.main()
