"""The site the engine's tests run against: where it is, how it is
configured, and which of the engine's files its build reads.

Imported as `from tests.target import ...`; not named site.py, which would
stand in for the standard library's `site` wherever unittest puts this
directory on the path.

A test of a feature a site may turn off says so with `requires_switch`: it
skips with the reason "switch off: <name>". engine/tests/ci.py fails on any
skip but those the site explains (`explained`): a switch it turns off, or
web fonts it has none of.

Switches are read from site.yaml here, not from the generator: they are
plain booleans, and ci.py runs where there is no generator (the GitHub
workflow). engine/tests/test_config.py checks the reading against the
generator's. The switch registry, a data file both read, supplies the engine's
defaults.
"""

from __future__ import annotations

import functools
import json
import subprocess
import unittest
from pathlib import Path

import yaml

from tests._helpers import SITE_ROOT, engine_path, load_tool, site_binary

sitelib = load_tool("sitelib.py")

SITE = SITE_ROOT / "_site"
CONTENT = SITE_ROOT / "content"
SITE_YAML = SITE_ROOT / "site.yaml"
FONTS = SITE_ROOT / "tools" / "fonts.yaml"
# What the browser tests compare against, and the policy they serve the site
# under, as its server does.
BASELINES = SITE_ROOT / "tests" / "browser-baseline"
CSP_CONF = SITE_ROOT / "nginx" / "security-headers.conf"
# Defects in the site's content that a test leaves out until they are fixed.
KNOWN_DEFECTS = SITE_ROOT / "tests" / "known-defects.yaml"
SWITCH_OFF = "switch off: "
NO_FONTS = "the site has no tools/fonts.yaml"


@functools.cache
def config() -> dict:
    """The site's site.yaml as the generator reads and checks it."""
    return json.loads(subprocess.check_output([str(site_binary()), "config"], cwd=SITE_ROOT, text=True))


def site_yaml() -> dict:
    """The site's site.yaml as written, for the plain values a test needs
    where there is no generator (CI): its switches, its font preloads."""
    return yaml.safe_load(SITE_YAML.read_text(encoding="utf-8")) or {}


def switches(settings: dict | None = None) -> dict:
    """The site's switches (or those of `settings`, a site.yaml's contents),
    over the engine's registry, as the generator resolves them
    (tools/sitelib.py; test_config holds the two to each other)."""
    return sitelib.switches(site_yaml() if settings is None else settings)


def switch_on(name: str, settings: dict | None = None) -> bool:
    """Whether the site (or `settings`) has switch `name` on; a name the
    registry lacks raises KeyError."""
    resolved = switches(settings)
    if name not in resolved:
        raise KeyError(f"no switch {name} in {sitelib.REGISTRY}")
    return resolved[name]


def explained(reason: str, settings: dict | None = None) -> bool:
    """Whether the site explains a test's skip: a switch it turns off (one
    the registry has), or web fonts it has none of."""
    if reason.startswith(SWITCH_OFF):
        try:
            return not switch_on(reason.removeprefix(SWITCH_OFF), settings)
        except KeyError:
            return False
    return reason == NO_FONTS and not FONTS.is_file()


def requires_switch(name: str):
    """A test method or class that runs only when the site turns `name` on,
    and otherwise skips with a reason ci.py can check against the config."""
    def decorate(test):
        if isinstance(test, type):
            return unittest.skipUnless(switch_on(name), SWITCH_OFF + name)(test)

        @functools.wraps(test)
        def run(self, *args, **kwargs):
            if not switch_on(name):
                self.skipTest(SWITCH_OFF + name)
            return test(self, *args, **kwargs)
        return run
    return decorate


def known_defects(kind: str) -> list[dict]:
    """The site's known defects of one kind (tests/known-defects.yaml), or
    none for a site without the file."""
    if not KNOWN_DEFECTS.is_file():
        return []
    return (yaml.safe_load(KNOWN_DEFECTS.read_text(encoding="utf-8")) or {}).get(kind) or []


def engine_file(rel: str) -> Path:
    """The file the build reads for `rel`: the site's own when it overrides
    the engine's, else the engine's (build/EngineFiles.hs)."""
    own = SITE_ROOT / rel
    return own if own.is_file() else engine_path(rel)


@functools.cache
def routes():
    """The site's pages for the browser tests and the harness (its
    tests/routes.yaml, engine/tools/browser/routes.py)."""
    return load_tool("browser/routes.py", "site_routes").Routes(SITE_ROOT)


def kind_route(kind: str) -> str | None:
    """The path of the page routes.yaml names for a kind of page (its
    `kinds`), or None where the site has no page of that kind."""
    site = routes()
    name = site.kinds.get(kind)
    return None if name is None else site.path(name)


def optional_route(role: str) -> str | None:
    """The path of the site's page for `role`, or None where routes.yaml
    says the site has none (the role is null). A role it does not name is
    a mistake: KeyError."""
    try:
        return routes().role(role)
    except LookupError as error:
        if type(error).__name__ == "NoSuchPage":
            return None
        raise


def any_page(role: str = "essay") -> str:
    """A page to try what every page has (the menu, the settings panel, a
    season's dressing) on: the site's page for `role` where it has one, so a
    site with essays keeps what it was tried on, and its home page
    otherwise."""
    return optional_route(role) or "/"


def route(role: str) -> str:
    """The path of the site's page for `role` (routes.yaml's roles). Where
    routes.yaml says the site has none (the role is null), the test that
    asks is skipped: ask in the test that needs the page, not as a module
    loads, or every test of the module goes with it."""
    try:
        return routes().role(role)
    except LookupError as error:
        if type(error).__name__ == "NoSuchPage":
            raise unittest.SkipTest(str(error)) from None
        raise


def built(path: str) -> Path:
    """The file the built site serves for a page's URL path: a directory's
    index.html, or the file itself."""
    rel = path.lstrip("/")
    return SITE / rel / "index.html" if path.endswith("/") else SITE / rel


def fonts() -> dict | None:
    """The site's web fonts (tools/fonts.yaml, for engine/tools/subset-fonts.py),
    or None for a site without any."""
    return yaml.safe_load(FONTS.read_text(encoding="utf-8")) if FONTS.is_file() else None
