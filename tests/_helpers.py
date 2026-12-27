"""What the test modules share: a tool loaded by path, the generator built
once per run, a clean environment for the scripts under test, stub
executables, and a script stopped mid-run.

Imported as `from tests._helpers import ...`, which works both under
`make test` (unittest discovery) and for one module run on its own.
"""

from __future__ import annotations

import importlib.util
import os
import re
import shutil
import signal
import subprocess
import sys
import time
import unittest
from collections.abc import Iterable
from functools import lru_cache
from pathlib import Path
from types import ModuleType

# The site under test: $SITE_ROOT, else the working directory, from which
# `make test` runs. The engine is the one these tests belong to: ENGINE
# holds tests/, beside the engine's other files (tools, templates, static
# assets, build/), as tools/sitelib.py has it.
SITE_ROOT = Path(os.environ.get("SITE_ROOT") or os.getcwd()).resolve()
ENGINE = Path(__file__).resolve().parents[1]


def engine_path(rel: str | Path) -> Path:
    """An engine file or directory by its path in the engine."""
    return ENGINE / rel


_SHEET = re.compile(r'''href="[./]*assets/([0-9a-f]+)/css/([a-z0-9-]+)\.css"''')


def loads_stylesheet(built: Path, page: str, path: str) -> bool:
    """Whether a page of the built site `built` (a _site/) loads the engine
    stylesheet `path` (css/NAME.css): by a tag of its own, or by a bundle it
    links whose served text holds the file's, as the build serves each file
    alone beside its bundles."""
    if re.search(rf'''href="[./]*(?:assets/[0-9a-f]+/)?{re.escape(path)}"''', page):
        return True
    for version, sheet in set(_SHEET.findall(page)):
        alone, bundle = built / "assets" / version / path, built / "assets" / version / "css" / f"{sheet}.css"
        if alone.is_file() and bundle.is_file() and bundle != alone:
            text = alone.read_text(encoding="utf-8")
            if text and text in bundle.read_text(encoding="utf-8"):
                return True
    return False


def copy_engine_tree(rel: str, dest: Path, **copytree) -> Path:
    """Copy the directory `rel` (templates, tools) as a build sees it to
    `dest`: the engine's, then the site's over it, as the build's aliases
    let a site file win."""
    for source in dict.fromkeys((engine_path(rel), SITE_ROOT / rel)):
        if source.is_dir():
            shutil.copytree(source, dest, dirs_exist_ok=True, **copytree)
    return dest


def load_tool(filename: str, name: str | None = None, *, register: bool = False,
              site: bool = False) -> ModuleType:
    """tools/<filename> as a module: the engine's, or with `site` the site's
    own. The tools' names have hyphens, so they cannot be imported by name.
    `register` puts the module in sys.modules before running it, which a
    dataclass defined in the tool needs."""
    name = name or Path(filename).stem.replace("-", "_")
    spec = importlib.util.spec_from_file_location(name, (SITE_ROOT if site else ENGINE) / "tools" / filename)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    if register:
        sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


def srcset_urls(value: str) -> list[str]:
    """The URLs of a srcset attribute's value as written, read (character
    references decoded) and parsed as the HTML standard parses it: a URL
    runs to whitespace, less the commas it ends with, and its descriptors
    run to a comma outside parentheses. A comma inside a URL is the URL's.
    https://html.spec.whatwg.org/multipage/images.html#parsing-a-srcset-attribute"""
    import html
    value, urls, i, space = html.unescape(value), [], 0, " \t\n\f\r"
    while True:
        while i < len(value) and (value[i] in space or value[i] == ","):
            i += 1
        if i == len(value):
            return urls
        j = i
        while j < len(value) and value[j] not in space:
            j += 1
        url, i = value[i:j], j
        urls.append(url.rstrip(","))
        if url.endswith(","):
            continue
        parens = False
        while i < len(value) and (value[i] != "," or parens):
            parens = {"(": True, ")": False}.get(value[i], parens)
            i += 1


requires_cabal = unittest.skipUnless(shutil.which("cabal"), "cabal not on PATH")

# Where cabal runs: the site's project, which builds its engine with the
# engine's dependency set. An engine checked out on its own has no project
# (cabal would make one up, with no freeze and its default compiler); one
# inside a site finds that site's project above it.
CABAL_PROJECT = SITE_ROOT if (SITE_ROOT / "cabal.project").is_file() else ENGINE


@lru_cache(maxsize=1)
def site_binary() -> Path:
    """The generator, rebuilt first if any source changed; once per run,
    not once per test class. Built by the site's project, which holds the
    engine's dependency set (an engine checked out on its own has none),
    or found from the engine inside one (CABAL_PROJECT)."""
    done = subprocess.run(["cabal", "build", "-v0", "exe:site"], cwd=CABAL_PROJECT,
                          capture_output=True, text=True)
    if done.returncode:
        raise AssertionError(f"`cabal build -v0 exe:site` failed:\n{done.stderr[-2000:]}")
    found = subprocess.run(["cabal", "list-bin", "-v0", "exe:site"], cwd=CABAL_PROJECT,
                           capture_output=True, text=True, check=True)
    return Path(found.stdout.strip())


# Variables that `make deploy`, a locked build or a developer's shell can
# export, and that change what the scripts and tools under test do: the
# deploy's DEPLOY_* overrides made the deploy guard's refusal tests fail
# inside the very deploy they were meant to allow (40190c8).
_LEAKY_PREFIXES = ("DEPLOY_", "BORG_", "SIGNING_", "SQ_SIGNING_")
_LEAKY_NAMES = ("SITE_LOCK_HELD", "LOCK_TIMEOUT", "REQUIRE_WEBP", "SITE_ENV",
                "SITE_BINARY", "SITE_ROOT")


def script_env(path: Path | str | None = None, **overrides: str) -> dict[str, str]:
    """This process's environment without those variables, with `path`
    (a stub directory) put first on PATH, and `overrides` on top."""
    env = {k: v for k, v in os.environ.items()
           if not k.startswith(_LEAKY_PREFIXES) and k not in _LEAKY_NAMES}
    if path is not None:
        env["PATH"] = f"{path}{os.pathsep}{env.get('PATH', '')}"
    env.update(overrides)
    return env


def run_site(root: Path, *args: str, timeout: float = 240, input: str | None = None,
             **env: str) -> subprocess.CompletedProcess[str]:
    """The generator run in `root` (a scratch site) with `args`, its output
    captured, under script_env with `env` on top; it reads `input`, or
    nothing. One worker, unless `env` says otherwise: with several, a build
    of a site this small has failed in Hakyll's metadata cache before any
    page was compiled."""
    reads = {"input": input} if input is not None else {"stdin": subprocess.DEVNULL}
    return subprocess.run([str(site_binary()), *args], cwd=root, **reads,
                          env=script_env(**{"SITE_THREADS": "1", **env}),
                          capture_output=True, text=True, timeout=timeout)


def page(path: Path, front: str, body: str = "Body.") -> None:
    """A Markdown source at `path`: `front` as its front matter, then `body`."""
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(f"---\n{front}\n---\n\n{body}\n", encoding="utf-8")


def commit_all(where: Path, message: str = "the fixture site") -> None:
    """`where` made a repository holding one commit of everything in it. The
    commit ignores the user's signing and hooks, which could fail it."""
    git = ["git", "-c", "user.email=fixture@example.org", "-c", "user.name=Fixture",
           "-c", "commit.gpgsign=false", "-c", "core.hooksPath=/dev/null"]
    for args in (["init", "-q"], ["add", "-A"], ["commit", "-qm", message]):
        subprocess.run(git + args, cwd=where, check=True, capture_output=True)


# cwebp <options> <image> -o <companion>: a stand-in that writes what a
# conversion depends on, the image's name and what it holds. The image is
# the argument before -o.
CWEBP = """#!/bin/sh
while [ "$1" != "-o" ]; do image=$1; shift; done
{ printf '%s:' "$(basename "$image")"; cat "$image"; } > "$2"
"""


def stub_bin(directory: Path, names: Iterable[str], script: str) -> Path:
    """Write `script` as an executable under each of `names` in
    `directory`, for a test to put in front of the real commands."""
    directory.mkdir(parents=True, exist_ok=True)
    for name in names:
        path = directory / name
        path.write_text(script)
        path.chmod(0o755)
    return directory


def interrupt_when(args: list[str], env: dict[str, str], marker: Path,
                   timeout: float = 10) -> bool:
    """Run `args` in its own process group, wait for `marker` to appear,
    then SIGTERM the whole group, as a killed service or a reboot would
    stop it. True if the marker appeared before `timeout`."""
    with subprocess.Popen(args, env=env, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                          text=True, start_new_session=True) as process:
        try:
            deadline = time.monotonic() + timeout
            while not marker.exists() and time.monotonic() < deadline:
                time.sleep(0.02)
            return marker.exists()
        finally:
            os.killpg(process.pid, signal.SIGTERM)
            process.communicate(timeout=5)


PHOTOGRAPHY_SECTION = {"dir": "photography", "kind": "Photo", "dingbat": None}


def record_derived(root: Path, made: dict[str, str], producer: str = "convert-images") -> None:
    """Enter fixture files in a tree's ownership record
    (tools/derived_images.py), as the tool that makes such files would
    have: each output (a WebP companion, a photograph's variant) with the
    image it stands for, and the bytes of both as they are now. The
    generator shows an image with a companion only on such an entry, and
    while the image is still the one the entry was made of."""
    import hashlib
    import json

    def digest(rel: str) -> str:
        return "sha256:" + hashlib.sha256((root / rel).read_bytes()).hexdigest()

    path = root / "data/derived-images.json"
    document = json.loads(path.read_text(encoding="utf-8")) if path.is_file() else {"version": 1, "outputs": {}}
    for output, source in made.items():
        document["outputs"][output] = {
            "producer": producer, "source": source,
            "digest": digest(output), "source-digest": digest(source)}
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(json.dumps(document), encoding="utf-8")


def write_photo_site_config(root: Path, **overrides) -> dict:
    """`write_site_config` for a scratch site with photographs: their switch
    on, and the section it owns listed."""
    base = write_site_config(root)
    return write_site_config(root, sections=base["sections"] + [PHOTOGRAPHY_SECTION],
                             switches={"photography": True, "maps": True}, **overrides)


def write_site_config(root: Path, **overrides) -> dict:
    """Explicit neutral identity for scratch builds that evaluate Site.rules."""
    import json

    config = {
        "title": "Example Site", "author": "Example Author",
        "author-sort": "Author, Example", "email": "author@example.org",
        "contact-email": "contact@example.org", "url": "https://example.org",
        "host": "example.org", "source-repo": "https://git.example.org/author/site",
        "source-branch": "main", "forge-host": "git.example.org",
        "content-license": "CC-BY-NC-SA-4.0", "code-license": "MIT", "feeds": [],
        "signing-fingerprint": "", "signing-tool": "gpg", "font-preloads": [], "math-font-preloads": [], "epistemic-about": "", "epistemic-about-label": "About", "epistemic-figure": "radar", "popup-providers": [], "seasons": [], "reader-settings": [], "scripts": [],
        "source-preview": [], "engine-repo": "",
        "manifest": {"name": "Example Site", "short-name": "Example",
                     "description": "An example site.", "theme-color": "#16140f",
                     "background-color": "#16140f"},
        # The sections the engine routes with its default switches; music's
        # and photography's are their switches'.
        "sections": [{"dir": d, "kind": k, "dingbat": None} for d, k in (
            ("essays", "Essay"), ("blog", "Post"), ("poetry", "Poem"), ("fiction", "Fiction"))],
        "standalone": [],
        "portals": [{"name": "Notes", "tag": "notes"}],
        "nav-primary": [{"label": "Home", "href": "/"}],
        "library": {"shelf-cap": 4, "shelf-max": 5, "description": "Every shelf.",
                    "see-also": []},
    }
    config.update(overrides)
    # JSON is also YAML; no Python YAML defaults or schema reader.
    (root / "site.yaml").write_text(json.dumps(config), encoding="utf-8")
    # The generator resolves the site's switches over the engine's registry,
    # which it reads at engine/switches.yaml as a site has it.
    registry = root / "engine" / "switches.yaml"
    if not registry.exists():
        registry.parent.mkdir(exist_ok=True)
        registry.symlink_to(engine_path("switches.yaml"))
    return config
