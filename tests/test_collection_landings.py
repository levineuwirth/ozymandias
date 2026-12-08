"""A collection's landing: content/{blog,poetry,fiction}/<collection>/index.md.

One build of a small scratch site with a collection in each section:

  · the landing is a page of its own (templates/collection.html): a main
    region the skip link goes to, its title, its own prose, and the
    collection's entries under it, the newest first;
  · an entry that is a draft is not listed, and neither is an entry of
    another collection or of the section itself;
  · a collection with no entry says so;
  · a poetry or fiction collection whose landing says `sequence: true`
    (build/Sequences.hs) lists its entries by `number:`, without dates;
    each entry links to its set and to the entries on either side; and
    the section's index lists the set once, as its landing. A draft
    landing makes no sequence.

The gate at the end of `make build` (tools/check-site.py) meets a blog
collection's landing in tests/test_blog_images.py.

    python -m unittest tests.test_collection_landings -v
"""

from __future__ import annotations

import re
import subprocess
import tempfile
import unittest
from pathlib import Path

from tests._helpers import engine_path, requires_cabal, script_env, site_binary, write_site_config

SECTIONS = ("blog", "poetry", "fiction")
# The sections whose entries can make a sequence.
READING = ("poetry", "fiction")


def page(path: Path, front: str, body: str = "Body.") -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(f"---\n{front}\n---\n\n{body}\n", encoding="utf-8")


@requires_cabal
class CollectionLandings(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        tmp = tempfile.TemporaryDirectory(prefix="collection-landings-")
        cls.addClassCleanup(tmp.cleanup)
        cls.root = root = Path(tmp.name)
        (root / "engine").symlink_to(engine_path(""))
        page(root / "content/index.md", "title: Home\nhome: true", "Home.")
        for section in SECTIONS:
            at = root / "content" / section
            page(at / "alone.md", "title: Alone\ndate: 2026-01-09")
            page(at / "trip/index.md", "title: The trip\nabstract: Three days out.", "Why we went.")
            page(at / "trip/day-one.md", "title: Day one\ndate: 2026-01-03\nabstract: Setting out.")
            page(at / "trip/day-two.md", "title: Day two\ndate: 2026-01-04")
            page(at / "trip/day-three.md", "title: Day three\ndate: 2026-01-05\ndraft: true")
            page(at / "other/index.md", "title: Other")
            page(at / "other/elsewhere.md", "title: Elsewhere\ndate: 2026-01-07")
            page(at / "empty/index.md", "title: Empty")
        for section in READING:
            at = root / "content" / section
            # Numbered against the order of their dates, and one without a
            # number, which comes last; a draft part is not a part.
            page(at / "cycle/index.md", "title: The cycle\ndate: 2026-01-02\nsequence: true")
            page(at / "cycle/c.md", "title: Third\ndate: 2026-01-01\nnumber: 3")
            page(at / "cycle/a.md", "title: First\ndate: 2026-01-06\nnumber: 1")
            page(at / "cycle/b.md", "title: Second\ndate: 2026-01-08\nnumber: '2'")
            page(at / "cycle/coda.md", "title: Coda\ndate: 2026-01-02")
            page(at / "cycle/d.md", "title: Fourth\ndate: 2026-01-02\nnumber: 4\ndraft: true")
            page(at / "unfinished/index.md", "title: Unfinished\nsequence: true\ndraft: true")
            page(at / "unfinished/one.md", "title: One\ndate: 2026-01-08\nnumber: 1")
        write_site_config(root)
        # One worker: with several, a build of a site this small has failed
        # in Hakyll's metadata cache before any page was compiled.
        done = subprocess.run([str(site_binary()), "rebuild"], cwd=root,
                              env=script_env(SITE_ENV="build", SITE_THREADS="1"),
                              capture_output=True, text=True, timeout=300)
        assert done.returncode == 0, done.stdout[-3000:] + done.stderr[-3000:]

    def read(self, path: str) -> str:
        return (self.root / "_site" / path).read_text(encoding="utf-8")

    def test_a_landing_is_a_page_that_lists_its_collection_s_entries(self):
        for section in SECTIONS:
            with self.subTest(section=section):
                landing = self.read(f"{section}/trip/index.html")
                main = re.search(r'<main id="markdownBody"[^>]*>(.*?)</main>', landing, re.S)
                self.assertIsNotNone(main, "no main region for the skip link")
                body = main.group(1)
                self.assertIn('<h1 class="page-title">The trip</h1>', body)
                self.assertIn("Three days out.", body)
                self.assertIn("Why we went.", body)
                # Its own published entries, the newest first, each at its
                # address (written from the landing's own).
                self.assertEqual(re.findall(r'<a href="([^"]*)">([^<]*)</a>', body.split("collection-contents", 1)[1]),
                                 [(f"../../{section}/trip/day-two.html", "Day two"),
                                  (f"../../{section}/trip/day-one.html", "Day one")])
                self.assertRegex(body, r'<time class="essay-list-date" datetime="2026-01-04">')
                self.assertIn("Setting out.", body)
                self.assertNotIn("Nothing has been added", body)

    def test_a_collection_with_no_entry_says_so(self):
        for section in SECTIONS:
            with self.subTest(section=section):
                landing = self.read(f"{section}/empty/index.html")
                self.assertIn('<main id="markdownBody"', landing)
                self.assertIn("Nothing has been added to this collection yet.", landing)
                self.assertNotIn("essay-list-item", landing)


    def links(self, html: str) -> list[tuple[str, str]]:
        return re.findall(r'<a href="([^"]*)"[^>]*>([^<]*)</a>', html)

    def test_a_sequence_s_landing_lists_its_parts_by_number_without_dates(self):
        for section in READING:
            with self.subTest(section=section):
                landing = self.read(f"{section}/cycle/index.html")
                contents = landing.split("collection-contents", 1)[1].split("</section>", 1)[0]
                self.assertEqual(self.links(contents),
                                 [(f"../../{section}/cycle/a.html", "First"),
                                  (f"../../{section}/cycle/b.html", "Second"),
                                  (f"../../{section}/cycle/c.html", "Third"),
                                  (f"../../{section}/cycle/coda.html", "Coda")])
                self.assertNotIn("essay-list-date", contents)

    def test_a_part_links_to_its_set_and_its_neighbours(self):
        def nav(name):
            page = self.read(f"{section}/cycle/{name}.html")
            self.assertIn('<p class="reading-sequence">from <a href="../../'
                          f'{section}/cycle/">The cycle</a></p>', page)
            found = re.search(r'<nav class="sequence-nav"[^>]*>(.*?)</nav>', page, re.S)
            self.assertIsNotNone(found, f"{name} has no sequence navigation")
            return [(cls, href) for cls, href in
                    re.findall(r'<a class="sequence-nav-([a-z]+)" href="([^"]*)"', found.group(1))]
        for section in READING:
            with self.subTest(section=section):
                at = f"../../{section}/cycle/"
                self.assertEqual(nav("a"), [("whole", at), ("next", at + "b.html")])
                self.assertEqual(nav("b"), [("prev", at + "a.html"), ("whole", at), ("next", at + "c.html")])
                self.assertEqual(nav("coda"), [("prev", at + "c.html"), ("whole", at)])
                self.assertIn('rel="next"', self.read(f"{section}/cycle/a.html"))

    def test_the_section_index_lists_a_sequence_once_as_its_landing(self):
        for section in READING:
            with self.subTest(section=section):
                index = re.search(r'<main id="markdownBody"[^>]*>(.*?)</main>',
                                  self.read(f"{section}/index.html"), re.S).group(1)
                # Newest first, the set at its landing's date; the parts of a
                # draft landing's set are loose pieces.
                self.assertEqual([title for _, title in self.links(index)],
                                 ["Alone", "One", "Elsewhere", "Day two", "Day one", "The cycle"])
                self.assertIn(f'href="../{section}/cycle/"', index)

    def test_a_draft_landing_makes_no_sequence(self):
        for section in READING:
            with self.subTest(section=section):
                page = self.read(f"{section}/unfinished/one.html")
                self.assertNotIn("sequence-nav", page)
                self.assertNotIn("reading-sequence", page)

    def test_a_page_outside_a_sequence_has_no_sequence_navigation(self):
        for section in READING:
            for name in ("alone.html", "trip/day-one.html"):
                with self.subTest(section=section, page=name):
                    page = self.read(f"{section}/{name}")
                    self.assertNotIn('class="sequence-nav"', page)
                    self.assertNotIn('class="reading-sequence"', page)


if __name__ == "__main__":
    unittest.main()
