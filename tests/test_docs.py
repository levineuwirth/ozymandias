"""The engine's documents name files the engine has, and its code cites
documents it ships.

docs/photography.md, docs/marks.md and docs/archive.md are the design
records of three features. They were written when the engine and the site
it was built for were one repository, and stayed at that site's root after
the split: about thirty comments in the engine said "see MARKS.md §4.3" of
a file no other site had, and the records named some sixty engine files as
though they were the site's, eight of them in neither tree (audit
2026-12-24, X-6). They are here now, each headed by how to read it.

A record keeps its plan's own words, so a few of the files it names were
never built or have since gone; each is listed below with what the record
says became of it. Any other path under the engine's directories is one
the engine has.
"""

from __future__ import annotations

import re
import subprocess
import unittest

from tests._helpers import ENGINE

DOCS = sorted((ENGINE / "docs").glob("*.md"))
# A path a document gives under one of the engine's directories, and a
# partial named as the templates name it.
PATH = re.compile(r"(?<![\w/.<>-])((?:build|tools|templates|static|tests)/[\w./-]*\w/?)")
PARTIAL = re.compile(r"(?<![\w/.-])(partials/[\w-]+\.html)")
# Downloaded by `make build` or a tool, and ignored by Git (site.gitignore).
DOWNLOADED = ("static/pdfjs/", "static/leaflet/", "static/models/")
# A site's own files, under its static/ and not the engine's.
A_SITE_S = ("static/papers/", "static/initials/", "tests/routes.yaml", "tests/identity-policy.yaml",
            "tests/identity-allowances.yaml", "tools/fonts.yaml", "tools/font-sources.json")
# Named by a plan, and not in the engine: what the record says of each.
NOT_BUILT = {
    "tools/build-map-data.py": "the map's data is written by build/Photography.hs",
    "build/Filters/Mark.hs": "built as build/Marks.hs, context fields in place of a filter",
    "templates/partials/metadata.html": "split into metadata-header.html and metadata-tail.html",
    "static/css/marks.css": "now static/css/modules/marks.css",
    "static/css/archive.css": "now static/css/modules/archive.css",
    "static/css/gallery.css": "now static/css/modules/exhibits.css",
    "templates/partials/photo-meta.html": "in templates/photography.html itself",
    "templates/partials/photo-palette.html": "in templates/photography.html itself",
    "templates/partials/archive-card.html": "archive-index.html writes its list itself",
}


def tracked() -> set[str]:
    listed = subprocess.run(["git", "-C", str(ENGINE), "ls-files", "--cached", "--others", "--exclude-standard"],
                            capture_output=True, text=True, check=True).stdout.splitlines()
    return set(listed)


def named(text: str) -> set[str]:
    """The engine paths a document gives, without a sentence's last stop;
    a pattern (tests/test_*.py) is not one file's path."""
    found = {m[1].rstrip(".") for m in PATH.finditer(text) if text[m.end():m.end() + 1] != "*"}
    return found | {"templates/" + m for m in PARTIAL.findall(text)}


class Documents(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.files = tracked()
        cls.directories = {f.rsplit("/", i)[0] + "/" for f in cls.files for i in range(1, f.count("/") + 1)}

    def has(self, path: str) -> bool:
        return (path in self.files or path.rstrip("/") + "/" in self.directories
                or any(path.startswith(prefix) for prefix in DOWNLOADED + A_SITE_S))

    def test_a_path_a_document_names_is_one_the_engine_has(self):
        self.assertGreaterEqual(len(DOCS), 4)
        every = set()
        for doc in DOCS:
            with self.subTest(document=doc.name):
                paths = named(doc.read_text(encoding="utf-8"))
                every |= paths
                self.assertEqual(sorted(p for p in paths if not self.has(p) and p not in NOT_BUILT), [],
                                 "named, and not in the engine: correct the document, or say in "
                                 "NOT_BUILT what it says became of the file")
        self.assertGreater(len(every), 60, "the pattern finds the documents' paths")

    def test_the_list_of_what_was_not_built_is_current(self):
        text = "".join(doc.read_text(encoding="utf-8") for doc in DOCS)
        paths = named(text)
        for path in NOT_BUILT:
            with self.subTest(path=path):
                self.assertIn(path, paths, "no document names it any more: drop it from NOT_BUILT")
                self.assertFalse(self.has(path), "the engine has it: drop it from NOT_BUILT")

    def test_a_document_the_engine_cites_is_one_it_ships(self):
        # The records' old names, and any docs/ file: cited from the code,
        # the tools, the templates, the styles or another document.
        shipped = {f"docs/{doc.name}" for doc in DOCS}
        cited: dict[str, list[str]] = {}
        for rel in sorted(self.files):
            if rel.startswith(("static/pdfjs/", "static/fonts/", "tests/test_docs.py")):
                continue
            path = ENGINE / rel
            if not path.is_file() or path.stat().st_size > 2_000_000:
                continue
            try:
                text = path.read_text(encoding="utf-8")
            except UnicodeDecodeError:
                continue
            for name in re.findall(r"(?<![\w/.-])(docs/[\w-]+\.md|(?:PHOTOGRAPHY|MARKS|ARCHIVE)\.md)", text):
                cited.setdefault(name, []).append(rel)
        self.assertGreater(len(cited.get("docs/marks.md", [])), 5, "the code cites the marks' specification")
        missing = {name: where[:4] for name, where in cited.items() if name not in shipped}
        # The marks' record names itself as it was once called.
        if set(cited.get("MARKS.md", [])) <= {"docs/marks.md"}:
            missing.pop("MARKS.md", None)
        self.assertEqual(missing, {})

    def test_each_record_says_how_to_read_it(self):
        for name in ("photography", "marks", "archive"):
            with self.subTest(record=name):
                head = (ENGINE / f"docs/{name}.md").read_text(encoding="utf-8")[:2500]
                self.assertIn("**A design record.**", head)
                self.assertIn("are history", head)
                self.assertIn("*As built*", head)


if __name__ == "__main__":
    unittest.main()
