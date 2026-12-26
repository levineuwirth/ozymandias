"""A page has one address (Utils.canonicalUrlPath).

A route that is its directory's index is served at the directory:
essays/foo/index.html is /essays/foo/. Only a whole final component is
dropped, so photography/subject-index.html keeps its name. The rule was
written again in the gallery, the map, the vita's languages, the footer
key and transclusion, and three of the copies tested the bare suffix,
which cut that page to /photography/subject- (audit 2026-12-24, H2-3,
H1-11). They call the one function now, or keep its rule (the footer
key, which also drops .html; transclusion, which also takes bare slugs),
and `site page-address` prints all three for this table.

    python -m unittest tests.test_page_address -v
"""

from __future__ import annotations

import re
import subprocess
import unittest

from tests._helpers import engine_path, requires_cabal, script_env, site_binary

# (a route or an address, the page's address, its footer key, where a
# transclusion written with it points)
CASES = (
    ("essays/foo/index.html", "/essays/foo/", "/essays/foo/", "/essays/foo/"),
    ("/essays/foo/index.html", "/essays/foo/", "/essays/foo/", "/essays/foo/"),
    ("/essays/foo/", "/essays/foo/", "/essays/foo/", "/essays/foo/"),
    ("index.html", "/", "/", "/"),
    ("about.html", "/about.html", "/about", "/about.html"),
    ("essays/flat.html", "/essays/flat.html", "/essays/flat", "/essays/flat.html"),
    ("photography/subject-index.html", "/photography/subject-index.html", "/photography/subject-index",
     "/photography/subject-index.html"),
    ("/photography/subject-index.html", "/photography/subject-index.html", "/photography/subject-index",
     "/photography/subject-index.html"),
    ("reindex.html", "/reindex.html", "/reindex", "/reindex.html"),
)


class PageAddress(unittest.TestCase):
    @requires_cabal
    def test_the_address_the_key_and_the_transclusion_agree(self) -> None:
        done = subprocess.run([str(site_binary()), "page-address"], input="".join(c[0] + "\n" for c in CASES),
                              env=script_env(), capture_output=True, text=True, timeout=120)
        self.assertEqual(done.returncode, 0, done.stderr)
        rows = [tuple(line.split("\t")) for line in done.stdout.splitlines()]
        self.assertEqual(len(rows), len(CASES))
        for (given, *expected), row in zip(CASES, rows):
            with self.subTest(given=given):
                self.assertEqual(row, tuple(expected))

    def test_no_other_module_tests_for_a_bare_index_html(self) -> None:
        # The bug the copies had: a suffix test without the slash before it.
        bare = re.compile(r'"index\.html"\s*`(?:T\.)?isSuffixOf`|stripSuffix\s+"index\.html"')
        found = [f"{hs.relative_to(engine_path('build'))}:{n}"
                 for hs in sorted(engine_path("build").rglob("*.hs"))
                 for n, line in enumerate(hs.read_text(encoding="utf-8").splitlines(), 1)
                 if bare.search(line) and not line.lstrip().startswith("--")]
        self.assertEqual(found, [])


if __name__ == "__main__":
    unittest.main()
