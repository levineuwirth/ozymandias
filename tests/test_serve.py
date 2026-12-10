"""tools/browser/serve.py, the browser tests' stand-in for nginx: what it
serves and refuses (audit 2026-12-08, T14).
Run with: ``python3 -m unittest tests.test_serve``."""
from __future__ import annotations

import http.client
import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

from tests._helpers import engine_path


class Serve(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        top = Path(tmp.name)
        self.root = top / "site"
        self.root.mkdir()
        (self.root / "a.txt").write_bytes(b"0123456789")
        # A sibling whose name begins with the root's: /…/site-old.
        (top / "site-old").mkdir()
        (top / "site-old" / "secret.txt").write_text("secret")
        (self.root / "leak.txt").symlink_to(top / "site-old" / "secret.txt")
        self.proc = subprocess.Popen(
            [sys.executable, engine_path("tools/browser/serve.py"), "--root", str(self.root),
             "--port", "0", "--csp", "default-src 'self'", "--log", str(top / "log")],
            stdout=subprocess.PIPE, text=True)
        self.addCleanup(self.proc.stdout.close)
        self.addCleanup(self.proc.wait, 10)
        self.addCleanup(self.proc.kill)
        line = self.proc.stdout.readline()
        self.port = int(line.split("127.0.0.1:")[1].split()[0])

    def get(self, path, **headers):
        c = http.client.HTTPConnection("127.0.0.1", self.port, timeout=10)
        self.addCleanup(c.close)
        c.request("GET", path, headers=headers)
        r = c.getresponse()
        return r, r.read()

    def test_a_file_beside_the_root_is_not_served(self):
        r, body = self.get("/leak.txt")
        self.assertEqual(r.status, 404)
        self.assertNotIn(b"secret", body)

    def test_a_site_without_a_404_page_still_answers_404(self):
        r, _ = self.get("/missing")
        self.assertEqual(r.status, 404)

    def test_ranges(self):
        cases = {"bytes=2-4": (206, b"234"), "bytes=-3": (206, b"789"),
                 "bytes=7-": (206, b"789"), "bytes=-": (200, b"0123456789")}
        for rng, (status, body) in cases.items():
            with self.subTest(range=rng):
                r, got = self.get("/a.txt", Range=rng)
                self.assertEqual((r.status, got), (status, body))

    def test_no_interest_cohort(self):
        # X17: FLoC is gone, and browsers warn of an unknown feature.
        r, _ = self.get("/a.txt")
        self.assertNotIn("interest-cohort", r.getheader("Permissions-Policy"))


if __name__ == "__main__":
    unittest.main()
