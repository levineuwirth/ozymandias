"""The tools and tests pass pyflakes, and the shell scripts shellcheck.

The audit of 2026-12-24 counted 202 messages from ruff's pyflakes and
bugbear rules in the engine and a shell script with no shebang in the
site, and found that nothing ran either tool: each audit had counted them
by hand. Held here, for the engine and for the site the suite runs in:

  · ruff, with the rules pyproject.toml names ([tool.ruff.lint]: pyflakes
    and syntax errors; no rule about how a line looks), over tools/ and
    tests/, and a site's yaml-source/;
  · shellcheck -x at warning severity, over every tracked file that is a
    shell script by its name or its first line. Its notes (style, and
    info) are not held.

ruff is run from PATH, else through uv (`uv tool run ruff`), which every
workflow that runs tests/ci.py already has; shellcheck is on a stock
runner.

    python -m unittest tests.test_lint -v
"""

from __future__ import annotations

import re
import shutil
import subprocess
import unittest
from pathlib import Path

from tests._helpers import ENGINE, SITE_ROOT

PYTHON_TREES = ("tools", "tests", "yaml-source")
SHELL = re.compile(rb"^#!\s*\S*?(?:/env\s+)?(?:ba|da|k)?sh\b")


def roots() -> list[Path]:
    """The engine, and the site when it is another tree (a site's `make
    test` and its workflow; the engine's own run against its fixture)."""
    engine, site = ENGINE.resolve(), SITE_ROOT.resolve()
    return [engine] if site == engine else [engine, site]


def tracked(root: Path) -> list[Path]:
    """The files Git tracks under `root`, or every file under its tools/
    where it is not a repository (a copy of the fixture site)."""
    done = subprocess.run(["git", "-C", str(root), "ls-files", "-z"], capture_output=True)
    top = subprocess.run(["git", "-C", str(root), "rev-parse", "--show-toplevel"],
                         capture_output=True, text=True)
    if done.returncode == 0 and top.returncode == 0 and Path(top.stdout.strip()).resolve() == root:
        return [root / name.decode() for name in done.stdout.split(b"\0") if name]
    return sorted(p for p in (root / "tools").rglob("*") if p.is_file()) if (root / "tools").is_dir() else []


def shell_scripts(root: Path) -> list[Path]:
    found = []
    for path in tracked(root):
        if not path.is_file() or path.is_symlink():
            continue
        if path.suffix == ".sh":
            found.append(path)
            continue
        if path.suffix:
            continue
        with path.open("rb") as handle:
            if SHELL.match(handle.readline(200)):
                found.append(path)
    return found


def ruff() -> list[str] | None:
    if shutil.which("ruff"):
        return ["ruff"]
    if shutil.which("uv"):
        return ["uv", "tool", "run", "ruff"]
    return None


class Lint(unittest.TestCase):
    @unittest.skipUnless(ruff(), "neither ruff nor uv on PATH")
    def test_python_passes_pyflakes(self):
        for root in roots():
            trees = [tree for tree in PYTHON_TREES if (root / tree).is_dir()]
            if not trees:
                continue
            with self.subTest(root=root.name):
                # --no-cache: no .ruff_cache left in a tree the identity
                # inventory reads. The engine's rules for a site's files too.
                done = subprocess.run(
                    [*ruff(), "check", "--config", str(ENGINE / "pyproject.toml"), "--no-cache",
                     "--output-format", "concise", *trees],
                    cwd=root, capture_output=True, text=True, timeout=300)
                # Which ruff: the one on PATH here and the one CI fetches
                # are not always one version, and a newer one sees more.
                version = subprocess.run([*ruff(), "--version"], capture_output=True, text=True, timeout=300)
                self.assertEqual(done.returncode, 0,
                                 f"{version.stdout.strip()}:\n" + done.stdout[-4000:] + done.stderr[-2000:])

    @unittest.skipUnless(shutil.which("shellcheck"), "shellcheck not on PATH")
    def test_shell_scripts_pass_shellcheck(self):
        for root in roots():
            scripts = shell_scripts(root)
            if not scripts:
                continue
            with self.subTest(root=root.name, scripts=len(scripts)):
                done = subprocess.run(
                    ["shellcheck", "-x", "--severity=warning", "--format=gcc",
                     *[str(p.relative_to(root)) for p in scripts]],
                    cwd=root, capture_output=True, text=True, timeout=300)
                self.assertEqual(done.returncode, 0, done.stdout[-4000:] + done.stderr[-2000:])

    def test_the_engine_has_scripts_to_check(self):
        """The selection finds the scripts: a rule that matched none would
        pass everything."""
        names = {p.relative_to(ENGINE.resolve()).as_posix() for p in shell_scripts(ENGINE.resolve())}
        for expected in ("tools/build-freshness.sh", "tools/compress-assets.sh", "tools/add-popup-source.sh"):
            self.assertIn(expected, names)
        self.assertGreaterEqual(len(names), 20)


if __name__ == "__main__":
    unittest.main()
