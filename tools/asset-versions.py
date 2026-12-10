#!/usr/bin/env python3
"""The versions of a site's first-party JS and CSS (/assets/<hash>/, written by
the generator: EngineFiles.staticRules), across builds and deploys.

A page names the version it was built with, and a reader may hold that page
long after the next deploy: in a cache, or in a tab left open, whose scripts
go on loading more of their own version on demand. So a deploy must leave
earlier versions on the server, which rsync --delete would remove.

    asset-versions.py current [SITE]    the version SITE (_site) was built with
    asset-versions.py prune [SITE]      remove the others from SITE
    asset-versions.py retained [SITE]   what else to keep on the server, a path each
    asset-versions.py filter [SITE]     the same, as rsync filter rules
    asset-versions.py attempt [SITE]    a deploy of SITE's version is starting
    asset-versions.py deployed [SITE]   it finished: SITE's version is live today

data/deployed-assets.json holds the version live on the server, the versions
attempted since, and the day each earlier one was replaced. An earlier version
is kept for KEEP_DAYS from that day, however long it was live, and then goes at
a deploy, at most EXPIRE_PER_DEPLOY of them at once, the oldest first: four
versions replaced on one day are a thousand files, which the deploy's limit on
deletions (DEPLOY_MAX_DELETE, tools/deploy-guard.sh) refuses, all at once
(audit 2026-12-08, O04). The rest wait for the next deploy. The paths assets
lived at before they were versioned (LEGACY), which tabs open across the first
such deploy still load from, are kept the same way from that deploy.

Only a deploy that finishes moves any of this. One that fails may leave pages of
its version on the server beside pages of the live one, or none at all, and the
live one goes on being served for as long as it takes to deploy again. So until
a deploy finishes, the live version and every attempted one stay and no clock
runs; when one does, all their clocks start that day, since any of them may have
served a page until then. A deploy notes its attempt before the transfer: if it
stops in between, or between the transfer and the note that it finished, a
version is kept for longer than it needed, and nothing is lost.

The ledger is local, as a deploy is: lost, the server's earlier versions go at
the next deploy, and tabs that old lose their on-demand loads.
"""

from __future__ import annotations

import argparse
import datetime as dt
import json
import os
import re
import shutil
import sys
from pathlib import Path

KEEP_DAYS = 90
EXPIRE_PER_DEPLOY = 2
LEGACY = ("js", "css")
LEDGER = Path("data/deployed-assets.json")
META = re.compile(r'<meta name="ozy:assets" content="/assets/([0-9a-f]+)">')


def current(site: Path) -> str:
    """The version SITE's home page names."""
    found = META.search((site / "index.html").read_text(encoding="utf-8"))
    if not found:
        raise SystemExit(f"asset-versions: {site}/index.html names no version")
    return found.group(1)


def prune(site: Path) -> list[str]:
    """Remove from SITE what a build no longer publishes: the generator never
    deletes an output, and the deploy decides what stays on the server."""
    keep = current(site)
    assets = site / "assets"
    # A site with no assets yet has nothing to prune; a file among the
    # versions (a stray, a sidecar) is pruned as one (audit 2026-12-08, T13).
    gone = [p for p in sorted(assets.iterdir()) if p.name != keep] if assets.is_dir() else []
    gone += [site / name for name in LEGACY if (site / name).exists() or (site / name).is_symlink()]
    for path in gone:
        if path.is_dir() and not path.is_symlink():
            shutil.rmtree(path)
        else:
            path.unlink()
    return [str(path.relative_to(site)) for path in gone]


def load(ledger: Path) -> dict:
    if not ledger.is_file():
        return {"live": None, "attempted": [], "replaced": {}, "legacy": None}
    return json.loads(ledger.read_text(encoding="utf-8"))


def save(ledger: Path, state: dict) -> None:
    # Whole or not at all: the ledger says what the server keeps, and a
    # deploy interrupted mid-write left it truncated (audit 2026-12-08, X10).
    ledger.parent.mkdir(parents=True, exist_ok=True)
    part = ledger.with_name(ledger.name + ".part")
    try:
        with part.open("w", encoding="utf-8") as out:
            out.write(json.dumps(state, indent=1, sort_keys=True) + "\n")
            out.flush()
            os.fsync(out.fileno())
        os.replace(part, ledger)
    except BaseException:
        part.unlink(missing_ok=True)
        raise


def fresh(day: str, today: dt.date) -> bool:
    return (today - dt.date.fromisoformat(day)).days <= KEEP_DAYS


def expired(state: dict, today: dt.date) -> tuple[list[str], list[str]]:
    """The replaced versions past KEEP_DAYS: those this deploy removes, the
    oldest EXPIRE_PER_DEPLOY, and those it keeps for a later one. One live or
    attempted again is not among them: it stays, and its clock starts anew."""
    current = {state["live"], *state["attempted"]}
    old = sorted((day, version) for version, day in state["replaced"].items()
                 if not fresh(day, today) and version not in current)
    versions = [version for _, version in old]
    return versions[:EXPIRE_PER_DEPLOY], versions[EXPIRE_PER_DEPLOY:]


def retained(ledger: Path, today: dt.date, building: str) -> list[str]:
    """Paths on the server to keep beyond the version `building`. Until a deploy
    has finished, the legacy paths are still in use."""
    state = load(ledger)
    versions = {version for version, day in state["replaced"].items() if fresh(day, today)}
    versions.update(expired(state, today)[1])
    versions.update(state["attempted"])
    if state["live"]:
        versions.add(state["live"])
    paths = [f"assets/{version}" for version in sorted(versions - {building})]
    if state["legacy"] is None or fresh(state["legacy"], today):
        paths += list(LEGACY)
    return paths


def attempt(ledger: Path, site: Path) -> None:
    """A deploy of SITE's version is starting. It moves nothing yet."""
    state = load(ledger)
    now = current(site)
    if now != state["live"] and now not in state["attempted"]:
        state["attempted"] = sorted([*state["attempted"], now])
    save(ledger, state)


def deployed(ledger: Path, site: Path, today: dt.date) -> None:
    """SITE's version is live as of today, which is the day everything else that
    was or might have been live was replaced. What no longer stays leaves the
    ledger."""
    state = load(ledger)
    now = current(site)
    day = today.isoformat()
    gone = set(expired(state, today)[0])
    for version in {state["live"], *state["attempted"]} - {now, None}:
        state["replaced"][version] = day
    state["replaced"] = {v: d for v, d in state["replaced"].items() if v != now and v not in gone}
    state["attempted"] = []
    state["live"] = now
    state["legacy"] = state["legacy"] or day
    save(ledger, state)


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("command", choices=("current", "prune", "attempt", "deployed", "retained", "filter"))
    parser.add_argument("site", nargs="?", type=Path, default=Path("_site"))
    parser.add_argument("--ledger", type=Path, default=LEDGER)
    parser.add_argument("--today", type=dt.date.fromisoformat, default=dt.date.today())
    args = parser.parse_args()
    if args.command == "current":
        print(current(args.site))
    elif args.command == "prune":
        for path in prune(args.site):
            print(f"asset-versions: removed {path} from {args.site}")
    elif args.command == "attempt":
        attempt(args.ledger, args.site)
    elif args.command == "deployed":
        deployed(args.ledger, args.site, args.today)
    else:
        for path in retained(args.ledger, args.today, current(args.site)):
            print(path if args.command == "retained" else f"P /{path}/***")
    return 0


if __name__ == "__main__":
    sys.exit(main())
