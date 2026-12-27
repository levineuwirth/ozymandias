"""A built site served as its server serves it, for whatever drives a
browser over it: the browser tests (tests/_browser.py) and the preservation
record (preserve.py). What both need, once:

  enforcing_policy   the Content-Security-Policy the site's nginx enforces;
  server             serve.py started on a free port, and answering;
  off_season_day     a day no season of the site's dresses.

Standard library only, and nothing done on import (lib.py makes its output
directories), so a tool and a test can each import it.
"""

from __future__ import annotations

import datetime
import re
import subprocess
import sys
import urllib.error
import urllib.request
from collections.abc import Iterable, Iterator, Sequence
from contextlib import contextmanager
from pathlib import Path

HERE = Path(__file__).resolve().parent

# The policy line of nginx/security-headers.conf. Before the policy's
# promotion (2026-10-09) it was a commented candidate; either is read.
POLICY_LINE = re.compile(r'^(?:#\s+)?add_header Content-Security-Policy "([^"]+)" always;$', re.M)


def enforcing_policy(conf: Path) -> str:
    """The policy `conf` (a site's nginx/security-headers.conf) enforces.
    There is exactly one, or this raises ValueError: a page served under
    the wrong policy, or under none, has nothing to say about the site's.
    A site with no such file has no policy, which is its caller's to say."""
    found = POLICY_LINE.findall(conf.read_text(encoding="utf-8"))
    if len(found) != 1:
        raise ValueError(f"expected one enforcing Content-Security-Policy line in {conf}, "
                         f"found {len(found)}")
    return found[0]


@contextmanager
def server(root: Path, workdir: Path, policy: str = "", log: str = "serve.jsonl",
           options: Sequence[str] = ()) -> Iterator[str]:
    """serve.py over `root` on a free port, with `policy` enforcing (no
    policy at all when empty) and `options` (its other arguments); yields
    its base URL once / answers 200, and stops it afterwards. Its log is
    workdir/`log`, its stderr workdir/serve.stderr. RuntimeError when it
    does not start or does not answer: a server that is down leaves every
    page with nothing to report, which reads as clean (README.md)."""
    args = [sys.executable, str(HERE / "serve.py"), "--root", str(root), "--port", "0",
            "--csp", policy, "--mode", "enforce" if policy else "none",
            "--log", str(workdir / log), *options]
    errors = workdir / "serve.stderr"
    with open(errors, "w") as stderr, \
         subprocess.Popen(args, stdout=subprocess.PIPE, stderr=stderr, text=True) as process:
        try:
            line = process.stdout.readline()
            port = re.search(r" on 127\.0\.0\.1:(\d+) ", line)
            if not port:
                raise RuntimeError(f"serve.py did not start: {line!r}\n"
                                   f"{errors.read_text(errors='replace')[-2000:]}")
            base = f"http://127.0.0.1:{port.group(1)}"
            try:
                with urllib.request.urlopen(base + "/", timeout=10) as home:
                    status = home.status
            except urllib.error.HTTPError as e:
                status = e.code
                e.close()
            except urllib.error.URLError as e:
                raise RuntimeError(f"serve.py on {base} does not answer: {e}") from e
            if status != 200:
                raise RuntimeError(f"serve.py answered / with {status}")
            yield base
        finally:
            process.terminate()
            process.wait(timeout=10)


def in_window(season: dict, day: datetime.date) -> bool:
    """Whether `day` is in `season`'s window (one of site.yaml's seasons),
    as theme.js reads it: month-day, inclusive, through the new year when
    it starts later than it ends."""
    start, end = (int(season[edge].replace("-", "")) for edge in ("from", "to"))
    md = day.month * 100 + day.day
    return start <= md <= end if start <= end else md >= start or md <= end


def off_season_day(seasons: Iterable[dict], year: int) -> datetime.date:
    """The first day of `year` in no season's window. ValueError when the
    seasons leave none."""
    seasons = list(seasons)
    day = datetime.date(year, 1, 1)
    while any(in_window(s, day) for s in seasons):
        day += datetime.timedelta(days=1)
        if day.year != year:
            raise ValueError(f"the site's seasons leave no day of {year} undressed")
    return day
