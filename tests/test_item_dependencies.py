"""Each of an item's dependencies is kept once (build/ItemDependencies.hs).

Hakyll keeps a dependency as often as a compiler tells it, and matches each
pattern kept against every item on the next build. That a page is still
rebuilt when what it depends on changes is test_derived_pairing's.
"""

from __future__ import annotations

import subprocess
import tempfile
import unittest
from collections import Counter
from pathlib import Path

from tests import fixture_variants
from tests._helpers import ENGINE, script_env, site_binary


class ItemDependencies(unittest.TestCase):
    def test_a_build_keeps_each_dependency_of_an_item_once(self):
        with tempfile.TemporaryDirectory(prefix="item-dependencies-") as tmp:
            site = Path(tmp) / "site"
            build = next(b for b in fixture_variants.builds() if b.name == "minimal")
            fixture_variants.copy_site(build, site, ENGINE)
            env = script_env(SITE_ENV="production", SITE_ROOT=str(site), SITE_THREADS="1")

            def run(command: str) -> str:
                done = subprocess.run([str(site_binary()), command], cwd=site, env=env,
                                      capture_output=True, text=True, timeout=600)
                self.assertEqual(done.returncode, 0, done.stdout[-3000:] + done.stderr[-3000:])
                return done.stdout

            self.assertEqual(run("list-dependencies"), "", "nothing is kept before the first build")
            run("footer-data")
            run("build")
            kept = run("list-dependencies").splitlines()
        # The photograph's page still depends on what is paired in its directory.
        self.assertTrue([line for line in kept if line.startswith("content/photography/")
                         and "data/pairings/states/" in line], "no photograph depends on its pairings")
        repeated = {line: n for line, n in Counter(kept).items() if n > 1}
        self.assertEqual(repeated, {})


if __name__ == "__main__":
    unittest.main()
