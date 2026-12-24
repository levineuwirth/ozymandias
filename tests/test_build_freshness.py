#!/usr/bin/env python3
"""Tests for tools/build-freshness.sh — the clean-or-incremental decision.

Each test builds a throwaway Git repository in a temp directory with the
same shape the script expects (build/*.hs, the cabal files, content/,
data/, archive/), copies the script into it, and runs it there with
CLEAN_CMD pointing at a marker file instead of `cabal run site -- clean`.
The real checkout is never touched and no site is ever built.

The behaviour under test is B07: a route can disappear without any file
being deleted. Drop the only `tags: [x]` entry naming a tag and /x/ stays
in _site, where `rsync --delete` keeps it because it still exists locally.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

from tests._helpers import engine_path, script_env, site_binary

SCRIPT = engine_path("tools/build-freshness.sh")

PAGE = """---
title: An Essay
date: 2026-01-01
tags: [graph-theory, systems]
author: Example Author
status: draft
---

Body text. A line here reading `status: shipped` inside prose must not be
mistaken for frontmatter.
"""


def have(binary: str) -> bool:
    return shutil.which(binary) is not None


@unittest.skipUnless(have("git") and have("bash"), "needs git and bash")
class BuildFreshnessTestCase(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.binary = site_binary()

    def setUp(self) -> None:
        self._tmp = tempfile.TemporaryDirectory(prefix="freshness-test-")
        self.addCleanup(self._tmp.cleanup)
        self.root = Path(self._tmp.name) / "repo"
        self.root.mkdir()
        self._init_repo()

    # -- fixture -----------------------------------------------------------

    def git(self, *args: str) -> str:
        return subprocess.run(
            ["git", *args],
            cwd=self.root,
            check=True,
            capture_output=True,
            text=True,
        ).stdout

    def write(self, rel: str, text: str) -> Path:
        path = self.root / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text, encoding="utf-8")
        return path

    def _init_repo(self) -> None:
        self.git("init", "-q", "-b", "main")
        self.git("config", "user.email", "test@example.invalid")
        self.git("config", "user.name", "Freshness Test")

        # The inputs rules_hash() digests.
        self.write("site.yaml", "title: Example\n")
        self.write("build/Site.hs", "main = pure ()\n")
        self.write("ozymandias.cabal", "name: site\n")
        self.write("switches.yaml", "archive: {default: false}\n")
        self.write("cabal.project", "packages: .\n")
        self.write("cabal.project.freeze", "constraints: base\n")

        self.write("content/essays/one.md", PAGE)
        self.write("data/now.yaml", "status: current\ntags:\n  - now\n")
        self.write("archive/manifest.yaml", "entries: []\n")
        self.write("archive/old-piece/index.txt", "captured text\n")
        self.write("static/style.css", "body{}\n")

        tools = self.root / "tools"
        tools.mkdir(exist_ok=True)
        shutil.copy2(SCRIPT, tools / SCRIPT.name)
        shutil.copy2(engine_path("tools/site-paths.sh"), tools / "site-paths.sh")
        shutil.copy2(engine_path("tools/unpublished.py"), tools / "unpublished.py")
        shutil.copy2(engine_path("tools/sitelib.py"), tools / "sitelib.py")
        shutil.copy2(engine_path("tools/build-provenance.py"), tools / "build-provenance.py")

        self.git("add", "-A")
        self.git("commit", "-q", "-m", "initial")

        # Seed the state the script reads, as a successful build would.
        self.run_script("stamp")
        # A full rebuild is now on record, so the 7-day clock does not fire.
        (self.root / "data" / "last-full-rebuild.txt").write_text(
            str(int(__import__("time").time())), encoding="utf-8"
        )
        (self.root / "_cache").mkdir(exist_ok=True)

    def run_script(self, arg: str, tools: str = "tools") -> subprocess.CompletedProcess:
        env = script_env(CLEAN_CMD=f"touch {self.root}/CLEANED", STATE_DIR="data",
                         CACHE_DIR="_cache", SITE_BINARY=str(self.binary))
        if arg == "stamp":
            subprocess.run(["python3", str(self.root / tools / "build-provenance.py"), "begin"],
                           cwd=self.root, env=env, check=True, capture_output=True)
        return subprocess.run(
            ["bash", str(self.root / tools / SCRIPT.name), arg],
            cwd=self.root,
            capture_output=True,
            text=True,
            env=env,
        )

    def cleaned(self) -> bool:
        return (self.root / "CLEANED").exists()

    def check(self, tools: str = "tools") -> str:
        result = self.run_script("check", tools)
        self.assertEqual(result.returncode, 0, result.stderr)
        return result.stderr

    # -- baseline ----------------------------------------------------------

    def test_site_config_change_forces_clean_without_a_commit(self):
        self.write("site.yaml", "title: Changed\n")
        self.check()
        self.assertTrue(self.cleaned())

    def test_unchanged_tree_builds_incrementally(self):
        self.assertIn("incremental build OK", self.check())
        self.assertFalse(self.cleaned())

    def test_prose_edit_does_not_force_a_clean(self):
        self.write(
            "content/essays/one.md",
            PAGE.replace("Body text.", "Body text, revised."),
        )
        self.assertIn("incremental build OK", self.check())
        self.assertFalse(self.cleaned())

    # -- B07: metadata removal through modification ------------------------

    def test_removing_a_tag_forces_a_clean(self):
        self.write(
            "content/essays/one.md",
            PAGE.replace("tags: [graph-theory, systems]", "tags: [systems]"),
        )
        out = self.check()
        self.assertIn("route metadata changed", out)
        self.assertIn("content/essays/one.md", out)
        self.assertTrue(self.cleaned())

    def test_editing_an_existing_tag_list_forces_a_clean(self):
        # Adding to an existing `tags:` line is still a *change* to a line
        # that previously existed, and the script cannot tell "added
        # proofs" from "renamed systems to proofs" without parsing YAML.
        # It cleans, which is the safe direction.
        self.write(
            "content/essays/one.md",
            PAGE.replace(
                "tags: [graph-theory, systems]",
                "tags: [graph-theory, systems, proofs]",
            ),
        )
        out = self.check()
        self.assertIn("route metadata changed", out)
        self.assertTrue(self.cleaned())

    def test_changing_status_forces_a_clean(self):
        self.write(
            "content/essays/one.md", PAGE.replace("status: draft", "status: stable")
        )
        self.assertIn("route metadata changed", self.check())
        self.assertTrue(self.cleaned())

    def test_removing_an_author_forces_a_clean(self):
        self.write(
            "content/essays/one.md", PAGE.replace("author: Example Author\n", "")
        )
        self.assertIn("route metadata changed", self.check())
        self.assertTrue(self.cleaned())

    def test_block_sequence_tag_removal_is_seen(self):
        block = PAGE.replace(
            "tags: [graph-theory, systems]",
            "tags:\n  - graph-theory\n  - systems",
        )
        self.write("content/essays/one.md", block)
        self.git("add", "-A")
        self.git("commit", "-q", "-m", "block tags")
        self.run_script("stamp")
        self.write(
            "content/essays/one.md", block.replace("\n  - systems", "")
        )
        self.assertIn("route metadata changed", self.check())
        self.assertTrue(self.cleaned())

    def test_an_unindented_sequence_tag_removal_is_seen(self):
        """`tags:` then `- music` at column 0, as PyYAML writes it and the
        importers leave it: the scan kept only the key's line, so the two
        lists read alike (audit 2026-12-24, P2-1)."""
        block = PAGE.replace(
            "tags: [graph-theory, systems]",
            "tags:\n- graph-theory\n- systems",
        )
        self.write("content/essays/one.md", block)
        self.git("add", "-A")
        self.git("commit", "-q", "-m", "unindented tags")
        self.run_script("stamp")
        self.write("content/essays/one.md", block.replace("\n- systems", ""))
        self.assertIn("route metadata changed", self.check())
        self.assertTrue(self.cleaned())

    def test_a_sequence_ends_at_the_next_key(self):
        # A field that makes no route, after an unindented list: editing it
        # is not a change to the list.
        block = PAGE.replace(
            "tags: [graph-theory, systems]",
            "tags:\n- graph-theory\nsubtitle: one\nsources:\n- a",
        )
        self.write("content/essays/one.md", block)
        self.git("add", "-A")
        self.git("commit", "-q", "-m", "unindented tags, then another list")
        self.run_script("stamp")
        self.write("content/essays/one.md", block.replace("sources:\n- a", "sources:\n- b"))
        self.assertNotIn("route metadata changed", self.check())
        self.assertFalse(self.cleaned())

    def test_removing_what_routes_a_score_reader_or_a_keyword_page_forces_a_clean(self):
        # /music/<slug>/score/ exists only where score-dir or score-pages is
        # set, /bibliography/<keyword>/ only where a keyword is (P2-2, X-8).
        for field in ("score-dir: scores/", "score-pages: 12", "keywords: [lattices]"):
            with self.subTest(field=field):
                with_field = PAGE.replace("status: draft", f"status: draft\n{field}")
                self.assertIn(field, with_field)
                self.write("content/essays/one.md", with_field)
                self.git("add", "-A")
                self.git("commit", "-q", "-m", f"with {field}")
                self.run_script("stamp")
                self.write("content/essays/one.md", PAGE)
                (self.root / "CLEANED").unlink(missing_ok=True)
                self.assertIn("route metadata changed", self.check())
                self.assertTrue(self.cleaned())
                self.git("add", "-A")
                self.git("commit", "-q", "-m", "without")
                self.run_script("stamp")

    def test_flagging_a_page_without_route_metadata_as_draft_forces_a_clean(self):
        # A page that generates no routes of its own still has its own: a
        # new `draft: true` withholds it, and only a clean removes the
        # output Hakyll stops producing (audit C06).
        self.write("content/plain.md", "---\ntitle: Plain\n---\nText.\n")
        self.git("add", "-A")
        self.git("commit", "-q", "-m", "plain page")
        self.run_script("stamp")
        self.write("content/plain.md", "---\ntitle: Plain\ndraft: true\n---\nText.\n")
        self.assertIn("draft flag changed", self.check())
        self.assertTrue(self.cleaned())

    def test_a_draft_word_in_the_body_is_not_a_flag(self):
        self.write("content/essays/one.md", PAGE + "\ndraft: true\n")
        self.assertNotIn("draft flag changed", self.check())

    def test_yaml_draft_spellings_remove_already_published_outputs(self):
        self.write("content/plain.md", "---\ntitle: Plain\n---\nText.\n")
        self.git("add", "-A")
        self.git("commit", "-q", "-m", "plain page")
        self.run_script("stamp")
        for flag in ('"draft": true', 'draft:\n  true', 'draft: >-\n  true'):
            with self.subTest(flag=flag):
                self.write("content/plain.md", f"---\ntitle: Plain\n{flag}\n---\nText.\n")
                self.assertIn("draft flag changed", self.check())

    def test_untracked_directory_draft_removes_previously_published_assets(self):
        self.write("content/essays/wip/figure.svg", "<svg/>")
        self.git("add", "-A")
        self.git("commit", "-q", "-m", "figure")
        self.run_script("stamp")
        self.write("content/essays/wip/index.md", "---\ndraft: true\n---\n")
        self.assertIn("draft flag changed", self.check())

    def test_draft_boundary_uses_the_last_built_worktree(self):
        self.write("content/plain.md", "---\ndraft: true\n---\n")
        self.git("add", "-A")
        self.git("commit", "-q", "-m", "draft page")
        self.write("content/plain.md", "---\ndraft: false\n---\n")
        self.run_script("stamp")  # SKIP_SNAPSHOT build published this worktree.
        self.write("content/plain.md", "---\ndraft: true\n---\n")
        self.assertIn("draft flag changed", self.check())

    def test_data_yaml_metadata_change_is_seen(self):
        self.write("data/now.yaml", "status: paused\ntags:\n  - now\n")
        self.assertIn("route metadata changed", self.check())
        self.assertTrue(self.cleaned())

    def test_body_text_resembling_frontmatter_is_ignored(self):
        # The document body mentions `status: shipped`; only the block
        # between the leading `---` markers is metadata.
        self.write(
            "content/essays/one.md",
            PAGE.replace("status: shipped", "status: archived"),
        )
        self.assertIn("incremental build OK", self.check())
        self.assertFalse(self.cleaned())

    def test_a_brand_new_page_does_not_force_a_clean(self):
        self.write("content/essays/two.md", PAGE)
        self.assertIn("incremental build OK", self.check())
        self.assertFalse(self.cleaned())

    def test_committed_metadata_change_since_last_build_is_seen(self):
        self.write(
            "content/essays/one.md",
            PAGE.replace("tags: [graph-theory, systems]", "tags: [systems]"),
        )
        self.git("add", "-A")
        self.git("commit", "-q", "-m", "drop a tag")
        self.assertIn("route metadata changed", self.check())
        self.assertTrue(self.cleaned())

    # -- B07: the archive/ pathspec ----------------------------------------

    def test_archive_deletion_forces_a_clean(self):
        shutil.rmtree(self.root / "archive" / "old-piece")
        out = self.check()
        self.assertIn("uncommitted deletions", out)
        self.assertTrue(self.cleaned())

    def test_committed_archive_deletion_forces_a_clean(self):
        shutil.rmtree(self.root / "archive" / "old-piece")
        self.git("add", "-A")
        self.git("commit", "-q", "-m", "archive-gc")
        out = self.check()
        self.assertIn("deleted/renamed since last build", out)
        self.assertTrue(self.cleaned())

    # -- pre-existing triggers still work ----------------------------------

    def test_rules_change_forces_a_clean(self):
        self.write("build/Site.hs", "main = print 1\n")
        self.assertIn("build rules changed", self.check())
        self.assertTrue(self.cleaned())

    def test_a_switch_registry_change_forces_a_clean(self):
        # The registry's defaults decide, with site.yaml, which rules exist.
        self.write("switches.yaml", "archive: {default: true}\n")
        self.assertIn("build rules changed", self.check())
        self.assertTrue(self.cleaned())

    def test_the_build_records_the_engine_it_was_built_from(self):
        # Its commit, and whether it held uncommitted changes (ENGINE_DEV=1),
        # for the deploy to check; a tree without engine/ records none.
        record = self.root / "data" / "last-build-engine.txt"
        self.assertFalse(record.exists())
        self.write("engine/marker", "committed\n")
        self.git("add", "engine")
        self.git("commit", "-q", "-m", "an engine")
        self.run_script("stamp")
        self.assertEqual(record.read_text(), self.git("rev-parse", "HEAD"))
        self.write("engine/marker", "edited\n")
        self.run_script("stamp")
        self.assertEqual(record.read_text().splitlines()[1:], ["dirty"])

    def test_rules_moved_under_engine_are_the_same_rules(self):
        # A6 moves the generator and the tools under engine/: the rules are
        # the same until one changes there, and the script works on the site
        # it is run from, wherever it sits.
        (self.root / "engine").mkdir()
        cabal = next(self.root.glob("*.cabal")).name
        for name in ("build", cabal, "switches.yaml", "tools", "cabal.project.freeze"):
            self.git("mv", name, f"engine/{name}")
        # The freeze is the engine's from A10a; the site links to it.
        (self.root / "cabal.project.freeze").symlink_to("engine/cabal.project.freeze")
        self.git("add", "cabal.project.freeze")
        self.git("commit", "-q", "-m", "move the engine")
        self.assertIn("incremental build OK", self.check("engine/tools"))
        self.assertFalse(self.cleaned())
        self.write("engine/build/Site.hs", "main = print 1\n")
        self.assertIn("build rules changed", self.check("engine/tools"))
        self.assertTrue(self.cleaned())
        # Built since: the engine's dependency set is a rule too.
        self.run_script("stamp", "engine/tools")
        self.assertIn("incremental build OK", self.check("engine/tools"))
        self.write("engine/cabal.project.freeze", "constraints: base ==4.18.2.1\n")
        self.assertIn("build rules changed", self.check("engine/tools"))

    def test_a_deleted_source_preview_file_forces_a_clean(self):
        # Published under /source/, its copy outlived it (audit 2026-12-08, D02).
        self.write("site.yaml", "title: Example\nsource-preview:\n  - tools/**.py\n")
        self.write("tools/helper.py", "print(1)\n")
        self.git("add", "-A")
        self.git("commit", "-q", "-m", "a previewed tool")
        self.run_script("stamp")
        self.assertIn("incremental build OK", self.check())
        self.git("rm", "-q", "tools/helper.py")
        self.git("commit", "-q", "-m", "the tool goes")
        self.assertIn("content deleted/renamed", self.check())
        self.assertTrue(self.cleaned())

    def python_in_venv(self, *flags: str) -> None:
        """The site's .venv/bin/python3: this Python, with FLAGS."""
        import sys
        venv = self.root / ".venv/bin"
        venv.mkdir(parents=True)
        (venv / "python3").write_text(f'#!/bin/sh\nexec {sys.executable} {" ".join(flags)} "$@"\n')
        (venv / "python3").chmod(0o755)
        (self.root / ".gitignore").write_text(".venv/\n")
        self.git("add", ".gitignore")
        self.git("commit", "-q", "-m", "ignore the venv")

    def test_the_preview_globs_are_read_with_the_site_s_venv(self):
        # A bare python3 without PyYAML stopped the check (review of
        # audit 2026-12-08, D02); the venv's has it.
        self.python_in_venv()
        self.test_a_deleted_source_preview_file_forces_a_clean()

    def test_without_pyyaml_the_check_goes_on_and_says_so(self):
        self.python_in_venv("-S")      # no site-packages, so no yaml
        self.write("site.yaml", "title: Example\nsource-preview:\n  - tools/**.py\n")
        self.git("add", "-A")
        self.git("commit", "-q", "-m", "previews")
        self.run_script("stamp")
        out = self.check()
        self.assertIn("no PyYAML", out)
        self.assertIn("incremental build OK", out)

    def test_a_deletion_in_a_separate_engine_repository_forces_a_clean(self):
        # The engine as it is checked out beside a site, linked as engine:
        # the site's diff does not look through the link (audit 2026-12-08, D02).
        separate = self.root.parent / "engine-repository"
        separate.mkdir()
        cabal = next(self.root.glob("*.cabal")).name
        for name in ("build", cabal, "switches.yaml", "tools", "cabal.project.freeze"):
            self.git("rm", "-r", "-q", "--cached", name)
            shutil.move(str(self.root / name), str(separate / name))
        (separate / "static/images").mkdir(parents=True)
        (separate / "static/images/old-icon.png").write_bytes(b"png")
        engine_git = ["git", "-C", str(separate), "-c", "user.email=e@example.invalid", "-c", "user.name=E",
                      "-c", "commit.gpgsign=false"]
        for args in (["init", "-q", "-b", "main"], ["add", "-A"], ["commit", "-q", "-m", "engine"]):
            subprocess.run(engine_git + args, check=True, capture_output=True)
        (self.root / "engine").symlink_to(separate)
        (self.root / "cabal.project.freeze").symlink_to("engine/cabal.project.freeze")
        self.write(".gitignore", "engine\n")
        self.git("add", "-A")
        self.git("commit", "-q", "-m", "the engine beside the site")
        self.run_script("stamp", "engine/tools")
        os.unlink(self.root / "CLEANED") if (self.root / "CLEANED").exists() else None
        self.assertIn("incremental build OK", self.check("engine/tools"))
        # Uncommitted, then committed.
        (separate / "static/images/old-icon.png").unlink()
        self.assertIn("engine static files deleted", self.check("engine/tools"))
        self.assertTrue(self.cleaned())
        os.unlink(self.root / "CLEANED")
        subprocess.run(engine_git + ["commit", "-q", "-am", "the icon goes"], check=True, capture_output=True)
        self.assertIn("engine static files deleted", self.check("engine/tools"))
        self.assertTrue(self.cleaned())
        # Built since: nothing left to see.
        os.unlink(self.root / "CLEANED")
        self.run_script("stamp", "engine/tools")
        self.assertIn("incremental build OK", self.check("engine/tools"))

    def test_an_override_added_or_removed_forces_a_clean(self):
        # Which file wins is settled as the rules are evaluated
        # (build/EngineFiles.hs), so an override changes the rules.
        self.write("engine/templates/page.html", "engine\n")
        self.write("engine/static/css/base.css", "body{}\n")
        self.git("add", "-A")
        self.git("commit", "-q", "-m", "engine defaults")
        self.assertIn("build rules changed", self.check())
        self.run_script("stamp")
        os.unlink(self.root / "CLEANED")
        self.write("templates/page.html", "site\n")
        self.assertIn("build rules changed", self.check())
        self.assertTrue(self.cleaned())
        self.run_script("stamp")
        os.unlink(self.root / "CLEANED")
        self.write("templates/page.html", "site, edited\n")
        self.assertIn("incremental build OK", self.check())
        os.unlink(self.root / "templates" / "page.html")
        self.assertIn("build rules changed", self.check())
        self.assertTrue(self.cleaned())

    def test_the_engine_tests_and_demonstration_site_are_not_overrides(self):
        for rel in ("tests/test_a.py", "fixture-site/site.yaml", "dist-newstyle/cache/plan.json"):
            self.write(rel, "site\n")
            self.write(f"engine/{rel}", "engine\n")
        self.assertIn("incremental build OK", self.check())
        self.assertFalse(self.cleaned())

    def test_an_engine_static_deletion_forces_a_clean(self):
        self.write("engine/static/js/a.js", "1\n")
        self.git("add", "-A")
        self.git("commit", "-q", "-m", "engine script")
        os.unlink(self.root / "engine" / "static" / "js" / "a.js")
        self.assertIn("uncommitted deletions", self.check())
        self.assertTrue(self.cleaned())

    def test_content_deletion_forces_a_clean(self):
        os.unlink(self.root / "content" / "essays" / "one.md")
        self.assertIn("uncommitted deletions", self.check())
        self.assertTrue(self.cleaned())


if __name__ == "__main__":
    unittest.main()
