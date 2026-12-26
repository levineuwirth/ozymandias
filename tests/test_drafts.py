"""`draft: true` withholds a page in production builds (build/Drafts.hs,
audit C06). ``site list-unpublished`` prints exactly what the provider will
ignore; it runs here over a temporary content tree."""

from __future__ import annotations

import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path
from tests._helpers import (load_tool, requires_cabal, script_env, site_binary, write_photo_site_config,
                            write_site_config)


DRAFT = "---\ntitle: T\ndraft: true\n---\nBody.\n"
LIVE = "---\ntitle: T\n---\nBody.\n"


@requires_cabal
class UnpublishedTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.binary = site_binary()

    def setUp(self):
        self.root = Path(tempfile.mkdtemp(prefix="drafts-"))
        self.addCleanup(shutil.rmtree, self.root)

    def write(self, rel: str, text: str = "x") -> None:
        p = self.root / rel
        p.parent.mkdir(parents=True, exist_ok=True)
        p.write_text(text, encoding="utf-8")

    def unpublished(self) -> list[str]:
        done = subprocess.run([str(self.binary), "list-unpublished"], cwd=self.root,
                              capture_output=True, text=True, timeout=60)
        self.assertEqual(done.returncode, 0, done.stderr)
        return done.stdout.splitlines()

    def test_a_flagged_page_of_any_kind_is_withheld(self):
        for rel in ("content/essays/flat.md", "content/poetry/poem.md", "content/fiction/story.md",
                    "content/blog/post.md", "content/about-me.md", "content/notes/page.md"):
            self.write(rel, DRAFT)
        self.write("content/essays/live.md", LIVE)
        self.assertEqual(self.unpublished(), sorted([
            "file content/about-me.md", "file content/blog/post.md", "file content/essays/flat.md",
            "file content/fiction/story.md", "file content/notes/page.md", "file content/poetry/poem.md"]))

    def test_a_directory_entry_withholds_its_directory(self):
        self.write("content/essays/dir-essay/index.md", DRAFT)
        self.write("content/music/symphony/index.md", DRAFT)
        self.write("content/photography/series/index.md", DRAFT)
        self.assertEqual(self.unpublished(), [
            "dir content/essays/dir-essay", "dir content/music/symphony", "dir content/photography/series",
            "file content/essays/dir-essay/index.md", "file content/music/symphony/index.md",
            "file content/photography/series/index.md"])

    def test_a_collection_landing_withholds_only_itself(self):
        self.write("content/poetry/selected/index.md", DRAFT)
        self.write("content/poetry/selected/poem.md", LIVE)
        self.assertEqual(self.unpublished(), ["file content/poetry/selected/index.md"])

    def test_a_flat_photograph_withholds_its_images(self):
        self.write("content/photography/harbor.md",
                   "---\ntitle: Harbor\nphoto: IMG_0042.jpg\ndraft: true\n---\n")
        self.assertEqual(self.unpublished(), [
            "file content/photography/harbor.md",
            "stem content/photography/IMG_0042.", "stem content/photography/harbor."])

    def test_a_standalone_directory_page_withholds_its_scores(self):
        # Its scores/ is published beside it, by its own rule (H11).
        self.write("content/me/index.md", DRAFT)
        self.write("content/me/scores/motif.svg")
        self.assertEqual(self.unpublished(), ["dir content/me/scores", "file content/me/index.md"])

    def test_a_directory_s_scores_go_when_every_page_there_is_a_draft(self):
        # Pages of one directory share its scores/. Only index.md was
        # looked for: a draft under another name left its scores published,
        # and index.md's draft took a published neighbor's (audit
        # 2026-12-24, H1-5).
        self.write("content/works/sonata.md", DRAFT)
        self.write("content/works/scores/motif.svg")
        self.assertEqual(self.unpublished(), ["dir content/works/scores", "file content/works/sonata.md"])
        self.write("content/works/index.md", DRAFT)
        self.assertEqual(self.unpublished(), ["dir content/works/scores", "file content/works/index.md",
                                              "file content/works/sonata.md"])
        self.write("content/works/trio.md", LIVE)
        self.assertEqual(self.unpublished(), ["file content/works/index.md", "file content/works/sonata.md"])
        # A directory with no scores/ has none to withhold.
        self.write("content/notes/one.md", DRAFT)
        self.assertNotIn("dir content/notes/scores", self.unpublished())

    def test_a_draft_s_scores_are_not_copied_for_a_neighbor_without_any(self):
        # The directory is not withheld, for the published page's sake; the
        # fragments are still the draft's alone, and no rule copies them.
        def routed(standalone: list[dict]) -> set[str]:
            # Scores are the music switch's, which routes its section.
            base = write_site_config(self.root)
            write_site_config(self.root, standalone=standalone, switches={"music": True},
                              sections=base["sections"] + [{"dir": "music", "kind": "Composition", "dingbat": None}])
            done = subprocess.run([str(self.binary), "list-routes"], cwd=self.root, env=script_env(),
                                  capture_output=True, text=True, timeout=120)
            self.assertEqual(done.returncode, 0, done.stderr)
            return {line.split("\t")[1] for line in done.stdout.splitlines()}

        def page(name: str, scores: bool) -> dict:
            return {"source": f"content/works/{name}.md", "route": f"works/{name}.html", "template": "essay.html",
                    "context": "essay", "scores": scores}

        (self.root / "data").mkdir()
        self.write("content/works/sonata.md", DRAFT)
        self.write("content/works/notes.md", LIVE)
        self.write("content/works/scores/motif.svg", "<svg xmlns='http://www.w3.org/2000/svg'/>")
        fragment = "content/works/scores/motif.svg"
        sources = routed([page("sonata", True), page("notes", False)])
        self.assertIn("content/works/notes.md", sources)
        self.assertNotIn("content/works/sonata.md", sources)
        self.assertNotIn(fragment, sources)
        # A published page with scores has them, a draft beside it or not.
        self.assertIn(fragment, routed([page("sonata", True), page("notes", True)]))

    def test_a_flat_photographs_stem_takes_no_page(self):
        # A draft whose photo: shares a published photograph's name took
        # its page with its images (H11): the stem is images' only.
        self.write("content/photography/draft.md",
                   "---\ntitle: Draft\ndate: 2026-01-01\nphoto: harbor.jpg\ndraft: true\n---\n")
        self.write("content/photography/harbor.md", "---\ntitle: Harbor\ndate: 2026-01-02\nphoto: other.jpg\n---\n")
        for name in ("harbor.jpg", "other.jpg"):
            self.write(f"content/photography/{name}")
        (self.root / "data").mkdir()
        write_photo_site_config(self.root)
        done = subprocess.run([str(self.binary), "list-routes"], cwd=self.root, env=script_env(),
                              capture_output=True, text=True, timeout=120)
        self.assertEqual(done.returncode, 0, done.stderr)
        sources = {line.split("\t")[1] for line in done.stdout.splitlines()}
        self.assertIn("content/photography/harbor.md", sources)
        self.assertNotIn("content/photography/harbor.jpg", sources)
        self.assertNotIn("content/photography/draft.md", sources)
        at = self.root.resolve() / "content/photography"
        withheld = load_tool("unpublished.py").withheld
        boundary = {"file": [], "dir": [], "stem": [f"{at}/harbor."]}
        self.assertTrue(withheld(at / "harbor.jpg", boundary))
        self.assertFalse(withheld(at / "harbor.md", boundary))

    def test_a_flat_photograph_withholds_nothing_in_another_directory(self):
        # A draft's stem is a file name's beginning, in the draft's own
        # directory. A series beside it whose directory begins the same way
        # is another entry: it and its frames are published.
        self.write("content/photography/harbor.md",
                   "---\ntitle: Harbor\ndate: 2026-01-01\nphoto: IMG_0042.jpg\ndraft: true\n---\n")
        for name in ("harbor.jpg", "harbor.w480.jpg", "IMG_0042.jpg"):
            self.write(f"content/photography/{name}")
        self.write("content/photography/harbor.2024/index.md", "---\ntitle: Harbor, 2024\ndate: 2026-01-02\n---\n")
        self.write("content/photography/harbor.2024/dock.md",
                   "---\ntitle: Dock\ndate: 2026-01-03\nphoto: dock.jpg\nseries: harbor.2024\n---\n")
        self.write("content/photography/harbor.2024/dock.jpg")
        (self.root / "data").mkdir()
        write_photo_site_config(self.root)
        done = subprocess.run([str(self.binary), "list-routes"], cwd=self.root, env=script_env(),
                              capture_output=True, text=True, timeout=120)
        self.assertEqual(done.returncode, 0, done.stderr)
        sources = {line.split("\t")[1] for line in done.stdout.splitlines()}
        self.assertEqual({s for s in sources if s.startswith("content/photography/")}, {"content/photography/harbor.2024/index.md", "content/photography/harbor.2024/dock.md",
                                 "content/photography/harbor.2024/dock.jpg"})

    def test_the_python_reader_keeps_a_stem_to_its_directory(self):
        # tools/unpublished.py reads the same lines the same way.
        at = self.root.resolve() / "content/photography"
        boundary = {"file": [], "dir": [], "stem": [f"{at}/harbor."]}
        withheld = load_tool("unpublished.py").withheld
        self.assertTrue(withheld(at / "harbor.jpg", boundary))
        self.assertTrue(withheld(at / "harbor.w480.webp", boundary))
        self.assertFalse(withheld(at / "harbor.2024/dock.jpg", boundary))
        self.assertFalse(withheld(at / "harbors.jpg", boundary))

    def test_truthy_spellings_and_non_flags(self):
        self.write("content/a.md", "---\ndraft: yes\n---\n")
        self.write("content/b.md", "---\ndraft: \"true\"\n---\n")
        self.write("content/c.md", "---\ndraft: false\n---\n")
        self.write("content/d.md", "---\ntitle: D\n---\ndraft: true\n")          # body, not front matter
        self.write("content/e.md", "---\nstatus: Draft\n---\n")                  # the epistemic status
        self.write("content/f.md", "---\ndraft: true\n")                         # unterminated: not front matter
        self.write("content/drafts/essays/g.md", DRAFT)                        # drafts/ is never published anyway
        self.assertEqual(self.unpublished(), ["file content/a.md", "file content/b.md"])

    def test_fences_hakyll_reads_and_a_near_miss(self):
        # Hakyll takes a fence of four dashes closed by four; the scanner
        # read only three and published this draft until 2026-10-04.
        self.write("content/a.md", "----\ndraft: true\n----\n")
        # Hakyll takes no front matter here (trailing space on the fence)
        # and would render the YAML as the body; the draft is withheld.
        self.write("content/b.md", "--- \ndraft: true\n---\n")
        self.write("content/c.md", "----\ndraft: true\n---\n")             # unclosed to both
        self.write("content/d.md", "---\ndraft: off\n---\n")
        self.assertEqual(self.unpublished(), ["file content/a.md", "file content/b.md"])

    def test_all_documented_true_values_are_withheld(self):
        for index, flag in enumerate(('true', 'yes', 'on', '1', '"1"', '" t r u e "')):
            self.write(f"content/true{index}.md", f"---\ndraft: {flag}\n---\n")
        self.assertEqual(self.unpublished(), [f"file content/true{i}.md" for i in range(6)])


if __name__ == "__main__":
    unittest.main()
