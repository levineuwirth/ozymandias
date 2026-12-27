"""Each of an item's dependencies is kept once (build/ItemDependencies.hs).

Hakyll keeps a dependency as often as a compiler tells it, and matches each
pattern kept against every item on the next build. That a page is still
rebuilt when what it depends on changes is test_derived_pairing's.
"""

from __future__ import annotations

import tempfile
import unittest
from collections import Counter
from pathlib import Path

from tests import fixture_variants
from tests._helpers import ENGINE, requires_cabal, run_site


@requires_cabal
class ItemDependencies(unittest.TestCase):
    def test_a_build_keeps_each_dependency_of_an_item_once(self):
        with tempfile.TemporaryDirectory(prefix="item-dependencies-") as tmp:
            site = Path(tmp) / "site"
            build = next(b for b in fixture_variants.builds() if b.name == "minimal")
            fixture_variants.copy_site(build, site, ENGINE)

            def run(command: str) -> str:
                done = run_site(site, command, timeout=600, SITE_ENV="production", SITE_ROOT=str(site))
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
