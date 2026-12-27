#!/usr/bin/env python3
"""Every name the site refuses to publish is also ignored by git.

`make build` commits content/ wholesale and `make deploy` pushes it, so a
private file the build would never serve (build/Site.hs `neverPublish`,
tools/check-site.py PRIVATE_FILE_GLOBS) still reached the public mirror if
.gitignore missed it (audit D03). Both lists are read from their sources,
so a rule added to either without a matching ignore rule fails here. So
does a site whose rules miss something the engine writes in its tree
(site.gitignore).

Run with: ``python3 -m unittest tests.test_gitignore``.
"""

from __future__ import annotations

import os
from pathlib import Path
import re
import shutil
import subprocess
import tempfile
import unittest
from tests._helpers import ENGINE, SITE_ROOT, engine_path, load_tool, requires_cabal, site_binary
SAMPLE_DIR = "content/essays/sample"


def _check_site():
    return load_tool("check-site.py")


def never_publish() -> dict[str, list[str]]:
    """The suffixes, prefixes, infixes and exact names in build/Site.hs
    `neverPublish`."""
    src = engine_path("build/Site.hs").read_text(encoding="utf-8")
    lists = {}
    for name in ("suffixes", "prefixes", "infixes", "exactNames"):
        m = re.search(rf"^\s*{name}\s*=\s*(.*?)\]", src, re.MULTILINE | re.DOTALL)
        assert m, f"neverPublish {name} not found in build/Site.hs"
        body = re.sub(r"--[^\n]*", "", m.group(1))
        lists[name] = re.findall(r'"([^"]*)"', body)
    return lists


def build_samples() -> list[tuple[str, str]]:
    """(rule, sample file name) for every `neverPublish` rule."""
    np = never_publish()
    out = [(f"suffix {s}", "sample.md~" if s == "~" else f"sample{s}") for s in np["suffixes"]]
    out += [(f"prefix {p}", f"{p}sample") for p in np["prefixes"]]
    out += [(f"infix {i}", f"sample{i}sample") for i in np["infixes"]]
    out += [(f"name {n}", n) for n in np["exactNames"]]
    return out


def gate_samples() -> list[tuple[str, str]]:
    """(rule, sample file name) for every check-site glob."""
    return [(f"check-site {g}", g.replace("*", "sample")) for g in _check_site().PRIVATE_FILE_GLOBS]


def samples() -> list[tuple[str, str]]:
    """(rule, sample file name) for every rule."""
    return build_samples() + gate_samples()


@unittest.skipUnless(shutil.which("git"), "git not on PATH")
class PrivateNamesAreIgnored(unittest.TestCase):
    def test_lists_were_read(self):
        np = never_publish()
        self.assertIn(".local.md", np["suffixes"])
        self.assertIn("credentials", np["prefixes"])
        self.assertIn(".draft.", np["infixes"])
        self.assertIn(".netrc", np["exactNames"])

    def test_every_private_name_is_ignored(self):
        names = samples()
        paths = [f"{SAMPLE_DIR}/{name}" for _, name in names]
        # --no-index: judge the rules alone, as the content/ snapshot's
        # `git add` would, whether or not a file exists or is tracked.
        done = subprocess.run(
            ["git", "check-ignore", "--no-index", "--stdin"],
            cwd=SITE_ROOT, input="\n".join(paths) + "\n", capture_output=True, text=True,
        )
        ignored = set(done.stdout.split())
        missing = [f"{rule} ({name})" for (rule, name), path in zip(names, paths)
                   if path not in ignored]
        self.assertEqual(missing, [], "add a .gitignore rule for each")

    def test_the_artifact_gate_knows_every_name_the_build_refuses(self):
        # check-site is the last gate before publishing; a name the build's
        # boundary refuses but check-site does not know would ship from any
        # path that bypasses that boundary. The lists had drifted: nine
        # names (id_rsa*, .netrc, *.swo, ...) were missing from check-site.
        import fnmatch
        globs = _check_site().PRIVATE_FILE_GLOBS
        missing = [f"{rule} ({name})" for rule, name in build_samples()
                   if not any(fnmatch.fnmatch(name, g) for g in globs)]
        self.assertEqual(missing, [], "add each to PRIVATE_FILE_GLOBS in tools/check-site.py")

    @requires_cabal
    def test_the_build_refuses_every_name_the_artifact_gate_does(self):
        # The other direction, asked of the build itself (`site
        # private-paths`, Site.refusedPath): checklist.md, *.local.html and
        # *.draft.* were known only to check-site until 2026-10-04, so the
        # build rendered such a file and the gate then failed the deploy.
        names = [name for _, name in gate_samples()]
        paths = ([f"{SAMPLE_DIR}/{n}" for n in names]
                 + [f"{SAMPLE_DIR}/{n}/index.md" for n in names])
        done = subprocess.run([str(site_binary()), "private-paths"], cwd=SITE_ROOT,
                              input="\n".join(paths) + "\n", capture_output=True,
                              text=True, check=True)
        self.assertEqual(sorted(set(paths) - set(done.stdout.splitlines())), [],
                         "add each to neverPublish in build/Site.hs")

    def test_ordinary_content_is_not_ignored(self):
        for name in ("index.md", "figure.svg", "data.csv", "notes.md"):
            done = subprocess.run(
                ["git", "check-ignore", "--no-index", "-q", f"{SAMPLE_DIR}/{name}"], cwd=SITE_ROOT
            )
            self.assertEqual(done.returncode, 1, f"{name} would be ignored")


def written_patterns() -> list[str]:
    """The patterns of the engine's site.gitignore: what it writes in a
    site's tree."""
    return [line.strip() for line in (ENGINE / "site.gitignore").read_text(encoding="utf-8").splitlines()
            if line.strip() and not line.startswith("#")]


def written_sample(pattern: str) -> str:
    """A path `pattern` ignores: a directory's is a file in it."""
    path = pattern.lstrip("/").replace("**/", "a/b/").replace("*", "sample")
    return path + "a" if path.endswith("/") else path


@unittest.skipUnless(shutil.which("git"), "git not on PATH")
class WhatTheEngineWritesIsIgnored(unittest.TestCase):
    """Each site kept by hand the list of what the engine writes in it, from
    another site's file and the engine's guide; a name the engine gained
    (data/.tag-map-pieces.json, 2026-12-09) dirtied the tree of a site that
    had not heard, and `make deploy` refuses a dirty tree (audit 2026-12-24,
    X-10). The engine's site.gitignore is the list, and a site's rules cover
    it."""

    def ignored(self, rules: Path, paths: list[str]) -> set[str]:
        """Those of `paths` that `rules` (an ignore file) ignores as a
        repository's own .gitignore, judged in an empty repository: in the
        site's tree a path under a link (its engine, a worktree's .venv)
        stops git before it reads a rule."""
        env = dict(os.environ, GIT_CONFIG_GLOBAL=os.devnull, GIT_CONFIG_NOSYSTEM="1")
        with tempfile.TemporaryDirectory() as tmp:
            subprocess.run(["git", "init", "-q"], cwd=tmp, env=env, check=True)
            shutil.copy(rules, Path(tmp) / ".gitignore")
            done = subprocess.run(["git", "check-ignore", "--no-index", "--stdin"], cwd=tmp, env=env,
                                  input="\n".join(paths) + "\n", capture_output=True, text=True)
        self.assertIn(done.returncode, (0, 1), done.stderr)
        return set(done.stdout.split())

    def test_the_list_is_read_and_its_samples_are_its_own(self):
        patterns = written_patterns()
        self.assertIn("/data/footer/", patterns)
        self.assertIn("/_site/", patterns)
        self.assertGreater(len(patterns), 40)
        samples = [written_sample(p) for p in patterns]
        self.assertEqual(len(set(samples)), len(samples))
        # Under the list alone each sample is ignored, and a site's own
        # files are not.
        kept = ["content/essays/a.md", "data/bibliography.bib", "static/images/plate.png", "site.yaml"]
        self.assertEqual(self.ignored(ENGINE / "site.gitignore", samples + kept), set(samples))

    def test_the_site_ignores_everything_the_engine_writes_in_it(self):
        patterns = written_patterns()
        samples = [written_sample(p) for p in patterns]
        ignored = self.ignored(SITE_ROOT / ".gitignore", samples)
        missing = [p for p, s in zip(patterns, samples) if s not in ignored]
        self.assertEqual(missing, [], "copy each from engine/site.gitignore into the site's .gitignore")


class TheEngineIgnoresWhatItWrites(unittest.TestCase):
    """engine/.gitignore holds wherever the engine is checked out. In a
    repository of its own (A10) the site's rules no longer apply, and the
    identity check, which scans what Git sees there, would read the engine's
    bytecode and downloads."""

    WRITTEN = ["tools/__pycache__/sitelib.cpython-314.pyc", "tests/__pycache__/test_a.cpython-314.pyc",
               ".venv/bin/python", "dist-newstyle/cache/plan.json", ".ruff_cache/0.1/x",
               "static/pdfjs/web/viewer.html", "static/leaflet/leaflet.js",
               "static/models/all-MiniLM-L6-v2/config.json", "tools/browser/axe.min.js",
               "static/favicon-96x96.webp", "static/images/photo.jpg.dims.yaml",
               # What a stopped image tool leaves (tools/derived_images.py):
               # a site's build refuses an engine with uncommitted files,
               # and would never reach the run that clears these.
               "static/images/.convert-k3v9x2ab/companion.tmp",
               "static/images/.previous-image-0123456789abcdef-k3v9x2ab.tmp/displaced.tmp",
               "static/images/.previous-image-0123456789abcdef-k3v9x2ab.tmp/name.tmp",
               "static/images/.previous-image-0123456789abcdef-k3v9x2ab.tmp/probe.tmp",
               "fixture-site/content/photography/.thumb-k3v9x2ab/jpeg.tmp",
               "data/.derived-images.json.4242.tmp"]
    # A file kept for its author, which Git must go on showing.
    SEEN = ["static/images/.previous-image-0123456789abcdef-k3v9x2ab"]

    def test_in_a_repository_of_its_own(self):
        # The engine's files (what Git sees in engine/), then what it writes,
        # in a fresh repository: Git must see exactly the first and ignore
        # exactly the second, whatever the user's own Git configuration says.
        env = dict(os.environ, GIT_CONFIG_GLOBAL=os.devnull, GIT_CONFIG_NOSYSTEM="1")
        tracked = [p for p in subprocess.check_output(
            ["git", "ls-files", "-z", "--cached", "--others", "--exclude-standard"], cwd=ENGINE)
            .decode().split("\0") if p and (ENGINE / p).is_file()]
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            for rel in tracked + self.WRITTEN + self.SEEN:
                (root / rel).parent.mkdir(parents=True, exist_ok=True)
                source = ENGINE / rel
                (root / rel).write_bytes(source.read_bytes() if Path(rel).name == ".gitignore" else b"")
            subprocess.run(["git", "init", "-q"], cwd=root, env=env, check=True)

            def listed(*args: str) -> list[str]:
                out = subprocess.check_output(["git", "ls-files", "-z", "--others", "--exclude-standard", *args],
                                              cwd=root, env=env)
                return sorted(p for p in out.decode().split("\0") if p)

            self.assertEqual(listed(), sorted(tracked + self.SEEN))
            self.assertEqual(listed("--ignored"), sorted(self.WRITTEN))


if __name__ == "__main__":
    unittest.main()
