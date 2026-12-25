"""One slug rule, in the generator and in the tools.

A wikilink's address is its title's slug (build/Utils.hs, titleSlug), and
the importers name a page's file by its title's (tools/sitelib.py,
slugify). They were two rules, each tested alone: "Rilke's Elegies" was
rilke-s-elegies to one and rilkes-elegies to the other, "foo–bar" foo-bar
and foobar, and "A - B" a---b and a-b (audit 2026-12-24, X-4). The rule is
one now: lowercase; an apostrophe dropped; every other run of what is
neither a letter nor a digit one hyphen. Both are held to the table below,
the generator's through `site slugify`.

    python -m unittest tests.test_slugs -v
"""

from __future__ import annotations

import subprocess
import unittest

from tests._helpers import load_tool, requires_cabal, site_binary

CASES = {
    "Page Title": "page-title",
    "About This Site": "about-this-site",
    "My Essay (2024)": "my-essay-2024",
    # A possessive keeps its word, whichever apostrophe is typed.
    "Rilke's Elegies": "rilkes-elegies",
    "Rilke\u2019s Elegies": "rilkes-elegies",
    "\u2018Tis the Season": "tis-the-season",
    # Any other mark breaks the word, once.
    "foo\u2013bar": "foo-bar",
    "Time \u2014 and Tide": "time-and-tide",
    "A - B": "a-b",
    "foo--bar": "foo-bar",
    "3.5 mm Film": "3-5-mm-film",
    "C++ Notes": "c-notes",
    "snake_case name": "snake-case-name",
    "Rilke's  Duino_Elegies \u2014 I": "rilkes-duino-elegies-i",
    "one/two\\three": "one-two-three",
    # Nothing dangles at either end.
    "end.": "end",
    "  (An aside)  ": "an-aside",
    "-leading and trailing-": "leading-and-trailing",
    # Letters and digits of any script are kept, lowered one for one.
    "\u00dcber uns": "\u00fcber-uns",
    "\u00c9tudes, Op. 10": "\u00e9tudes-op-10",
    "\u0130stanbul": "istanbul",
    "\u65e5\u672c\u8a9e title": "\u65e5\u672c\u8a9e-title",
    # Nothing to make a slug of.
    "": "",
    "\u2014": "",
    "'": "",
}


class Slugs(unittest.TestCase):
    def test_the_tools_rule(self):
        slugify = load_tool("sitelib.py").slugify
        for title, slug in CASES.items():
            with self.subTest(title=title):
                self.assertEqual(slugify(title), slug)

    @requires_cabal
    def test_the_generator_s_rule_is_the_same(self):
        titles = list(CASES)
        done = subprocess.run([str(site_binary()), "slugify"], input="\n".join(titles) + "\n",
                              capture_output=True, text=True, timeout=120)
        self.assertEqual(done.returncode, 0, done.stderr)
        got = done.stdout.split("\n")[:len(titles)]
        for title, slug in zip(titles, got):
            with self.subTest(title=title):
                self.assertEqual(slug, CASES[title])


if __name__ == "__main__":
    unittest.main()
