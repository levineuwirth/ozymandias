#!/usr/bin/env python3
"""The tests the GitHub workflow runs (.github/workflows/tests.yml).

A stock runner has Python, Node, git, gpg and rsync, but not the Haskell
generator, a built _site, or the media and search tools. The modules below
need none of those, and here none of their tests may skip: a skip means the
runner lacked something, and a badge that goes green by skipping says
nothing. The full suite is `make test` and `make test-clean` on the
author's machine, and every deploy runs it.

Every module that runs whole without the generator, a built _site or the
media tools belongs here or in the site's list: a probe of fresh checkouts
on 2026-12-09 found 21 left out, ten of them the engine's (audit
2026-12-08, T07), and they were added.

Chosen 2026-10-06 from `make test-clean`'s run: the modules with no skips
there that use neither the generator nor ImageMagick, exiftool, Pagefind,
brotli or Docker. The engine's are listed below; the site lists its own
modules, and suites elsewhere (each discovered as `<dir>/tests` from
`<dir>/`), in its tests/ci.yaml. A module runs here only once listed, and
one that is in neither list must name what it needs that a runner lacks
(`left_out`, below): a test fails for a module that does neither.

What the engine's need from outside Python, all of which a test skips
without: node, sha256sum, gpg and gpgconf, rsync and flock, and a non-root
user, all on a stock runner; and sq built with the OpenSSL backend, for
test_build_time's sq signing cases, which is not (a distribution's sq has
the Nettle backend, with no post-quantum algorithms): the workflow builds
it, as the engine's own .github/workflows/tests.yml does, and a site's
must too. A site's workflow also installs what its own modules need
beyond these. The first run showed why such a list matters: a test checked for
borg with `which('borg')`, a spelling the selection's scan did not look
for.

A skip the site explains (tests/target.py) is accepted: "switch off:
<name>" when its site.yaml turns that switch off, and its having no web
fonts when it has no tools/fonts.yaml.

    python3 engine/tests/ci.py
"""

from __future__ import annotations

import os
import re
import sys
import unittest
from pathlib import Path

import yaml

# The repository the suite runs in: $SITE_ROOT, else the working directory,
# as for `make test` (tests/_helpers.py); and the engine these tests are in.
SITE_ROOT = Path(os.environ.get("SITE_ROOT") or os.getcwd()).resolve()
ENGINE = Path(__file__).resolve().parents[1]

MODULES = [
    "test_add_popup_source", "test_annotations", "test_archive_fetch", "test_archive_probe",
    "test_asset_versions", "test_audit_viz", "test_build_inputs", "test_build_provenance", "test_build_time",
    "test_check_site", "test_css_layers", "test_css_tokens", "test_deploy_guard", "test_docs",
    "test_dynamic_assets", "test_embed_extract", "test_engine_license", "test_extract_exif",
    "test_font_sources", "test_fonts", "test_front_matter", "test_js_dates", "test_js_srcset",
    "test_lint", "test_mtg_previews", "test_nginx_cache",
    "test_override_review", "test_photo_tools", "test_pin_check", "test_popup_providers",
    "test_preserve", "test_profile_build", "test_prune_site", "test_run_browser",
    "test_score_reader", "test_scratch_site", "test_serve", "test_served", "test_sitediff", "test_sitelib",
    "test_sweep",
    "test_switches", "test_target",
    "test_test_clean", "test_thumbnails", "test_viz_lifecycle", "test_wikilink_routes",
    "test_with_lock",
]
SITE_CI = "tests/ci.yaml"

# What a stock runner lacks, as a test module names it: the generator (by
# its binary, or run through tests/_helpers.py's run_site), a built _site,
# a browser, the media and search tools, and the rehearsals that run only
# when asked (RUN_ANUBIS_TESTS and the like).
RUNNER_LACKS = re.compile(
    r"requires_cabal|requires_browser|site_binary|run_site|RUN_[A-Z]+_TESTS|(?<![A-Za-z0-9_])_site\b"
    r"|\b(?:cabal|magick|exiftool|pagefind|brotli|docker|cwebp)\b")


def left_out(tests: Path, listed: list[str]) -> list[str]:
    """The modules of `tests` that are in no list and name nothing a runner
    lacks: each belongs in the list. A module ran here only once listed,
    and nothing said when one was not: 21 were found left out on
    2026-12-09, four more on 2026-12-24 (audit T-2), and the day this was
    written, one of its author's. tests/test_target.py holds both
    repositories to it."""
    return [path.stem for path in sorted(tests.glob("test_*.py"))
            if path.stem not in listed and not RUNNER_LACKS.search(path.read_text(encoding="utf-8"))]


def site_ci(root: Path) -> dict[str, list[str]]:
    """The site's own modules and suites, from its tests/ci.yaml; a site
    without one has none."""
    path = root / SITE_CI
    document = (yaml.safe_load(path.read_text(encoding="utf-8")) if path.is_file() else None) or {}
    listed = {key: document.get(key) or [] for key in ("modules", "suites")}
    if set(document) - set(listed) or not all(
            isinstance(v, list) and all(isinstance(e, str) and e for e in v) for v in listed.values()):
        raise ValueError(f"{SITE_CI}: only lists of names under modules and suites")
    return listed


def suite_problems(root: Path, suites: list[str]) -> list[str]:
    """Why the listed suites cannot run here, checked before anything runs.
    They run in this one process, each discovering its tests/ as top-level
    modules, so two may not share a module's name."""
    problems, seen = [], {}
    for suite in suites:
        tests = root / suite / "tests"
        if not tests.is_dir():
            problems.append(f"{SITE_CI} names {suite}/, which has no tests/")
            continue
        for module in sorted(p.stem for p in tests.glob("*.py")):
            if module in seen:
                problems.append(f"{suite}/tests/{module}.py has the name of {seen[module]}/tests/{module}.py")
            seen.setdefault(module, suite)
    return problems


def unexpected_skips(skipped: list, settings: dict | None = None) -> list:
    """Every skip but those the site (or `settings`) explains."""
    from tests.target import explained
    return [(test, reason) for test, reason in skipped if not explained(reason, settings)]


def run(suite: unittest.TestSuite) -> unittest.TestResult:
    return unittest.TextTestRunner(verbosity=2).run(suite)


def main() -> int:
    # `tests` is one namespace package over the site's tests/ and the
    # engine's, as `make test` has it (the Makefile's test target).
    sys.path[:0] = [str(SITE_ROOT), str(ENGINE)]
    os.chdir(SITE_ROOT)
    site = site_ci(SITE_ROOT)
    if problems := suite_problems(SITE_ROOT, site["suites"]):
        for problem in problems:
            print(f"ci: {problem}", file=sys.stderr)
        return 1
    results = [run(unittest.defaultTestLoader.loadTestsFromNames(
        [f"tests.{m}" for m in MODULES + site["modules"]]))]
    # As `make test` runs them: from the directory, discovering tests/.
    for suite in site["suites"]:
        os.chdir(SITE_ROOT / suite)
        results.append(run(unittest.defaultTestLoader.discover("tests")))
        os.chdir(SITE_ROOT)
    skipped = unexpected_skips([s for r in results for s in r.skipped])
    if skipped:
        print(f"\nci: {len(skipped)} test(s) skipped; every test here must run:", file=sys.stderr)
        for test, reason in skipped:
            print(f"  {test.id()}: {reason}", file=sys.stderr)
        return 1
    return 0 if all(r.wasSuccessful() for r in results) else 1


if __name__ == "__main__":
    sys.exit(main())
