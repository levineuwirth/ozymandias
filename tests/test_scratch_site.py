"""A test's scratch site is written and built through one set of helpers.

tests/_helpers.py's `page`, `run_site`, `commit_all` and `CWEBP` were each
pasted into the modules that build a small site: `page` seven times, the
generator's `subprocess.run` with its environment and timeout in each, and
with it a comment on why a small build runs with one worker, in five. The
copy in test_route_check.py lacked the one worker. Eight callers wrote
site.yaml again with what `write_site_config` had just written (audit
2026-12-24, T-4).
"""

from __future__ import annotations

import ast
import re
import tempfile
import unittest
from pathlib import Path
from unittest.mock import patch

from tests import _helpers
from tests._helpers import ENGINE, page, run_site, stub_bin

TESTS = ENGINE / "tests"
# The generator's stand-in: its arguments, its worker count, its
# environment's SITE_ENV, and what it was given to read.
SITE = """#!/bin/sh
printf '%s|%s|%s|' "$*" "$SITE_THREADS" "$SITE_ENV"
cat
"""


class Helpers(unittest.TestCase):
    def setUp(self) -> None:
        tmp = tempfile.TemporaryDirectory(prefix="scratch-site-")
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)
        binary = stub_bin(self.root / "bin", ["site"], SITE) / "site"
        self.enterContext(patch.object(_helpers, "site_binary", return_value=binary))

    def test_a_page_is_its_front_matter_and_its_body(self):
        page(self.root / "content/essays/a.md", "title: A\ndate: 2026-01-01")
        page(self.root / "content/essays/b.md", "title: B", "Text.")
        self.assertEqual((self.root / "content/essays/a.md").read_text(),
                         "---\ntitle: A\ndate: 2026-01-01\n---\n\nBody.\n")
        self.assertEqual((self.root / "content/essays/b.md").read_text(), "---\ntitle: B\n---\n\nText.\n")

    def test_the_generator_runs_with_one_worker_unless_told(self):
        with patch.dict("os.environ", {"SITE_THREADS": "8", "SITE_ENV": "production"}):
            self.assertEqual(run_site(self.root, "build", "--dry-run").stdout, "build --dry-run|1||")
            self.assertEqual(run_site(self.root, "rebuild", SITE_ENV="build", SITE_THREADS="2").stdout,
                             "rebuild|2|build|")
        self.assertEqual(run_site(self.root, "slugify", input="A title\n").stdout, "slugify|1||A title\n")


class OneHome(unittest.TestCase):
    """No test module keeps a copy of what the helpers hold."""

    def modules(self) -> dict[str, str]:
        found = {p.name: p.read_text(encoding="utf-8") for p in sorted(TESTS.glob("*.py"))
                 if p.name not in ("_helpers.py", Path(__file__).name)}
        self.assertGreater(len(found), 100)
        return found

    def test_no_module_writes_page_the_commit_or_the_cwebp_stand_in_again(self):
        helpers = ast.parse((TESTS / "_helpers.py").read_text(encoding="utf-8"))
        ours = {ast.dump(ast.Module(n.body, [])) for n in helpers.body
                if isinstance(n, ast.FunctionDef) and n.name in ("page", "commit_all")}
        self.assertEqual(len(ours), 2)
        for name, text in self.modules().items():
            copies = [n.name for n in ast.walk(ast.parse(text))
                      if isinstance(n, ast.FunctionDef) and ast.dump(ast.Module(n.body, [])) in ours]
            self.assertEqual(copies, [], name)
            self.assertFalse('while [ "$1" != "-o" ]; do image=$1; shift; done' in text, name)
            self.assertFalse('"commit.gpgsign=false", "-c", "core.hooksPath=/dev/null"' in text, name)

    def test_no_module_runs_the_generator_with_a_worker_count_of_its_own(self):
        # A watch (Popen) and a `make build` cannot go through run_site, and
        # still say one worker; test_site_threads is about the setting.
        call = re.compile(r"subprocess\.run\(\[str\((?:cls\.|self\.)?(?:site_binary\(\)|binary)\)[^\]]*\](?:[^()]|\([^()]*\))*\)")
        for name, text in self.modules().items():
            if name == "test_site_threads.py":
                continue
            workers = [c.group(0)[:80] for c in call.finditer(text) if "SITE_THREADS" in c.group(0)]
            self.assertEqual(workers, [], name)

    def test_no_module_writes_again_the_config_just_written(self):
        twice = re.compile(r"(?:(\w+) = )?write_site_config\((?:[^()]|\((?:[^()]|\([^()]*\))*\))*\)\)?\n"
                           r"\s*\(\w+(?:\.\w+)? / \"site\.yaml\"\)\.write_text\(json\.dumps\((?:\1|write_site_config)")
        nested = 'write_text(json.dumps(write_site_config('
        for name, text in self.modules().items():
            self.assertFalse(twice.search(text) or nested in text, name)


if __name__ == "__main__":
    unittest.main()
