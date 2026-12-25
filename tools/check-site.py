#!/usr/bin/env python3
"""check-site.py — post-build artifact gate for a finished ``_site/``.

Why this exists
---------------
``cabal run site -- build`` exits 0 on outcomes that must never reach the
VPS.  Three of them are confirmed defects rather than hypotheticals:

  * **S01** — the Hakyll provider is not Git's ignore policy, so a
    ``*.local.md`` note, a stray ``*.key``, or the local planning
    ``checklist.md`` can be published even though Git refuses to commit it.
  * **B03** — ``Filters.Viz`` and ``Filters.Score`` deliberately turn a
    rendering failure into page *content* (a ``viz-error`` div, a
    ``score-fragment--error`` figure), and ``Filters.FigureRefs`` renders an
    unresolved cross-reference as ``Figure ?``.  All three ship silently.
  * **B08** — a ``SITE_ENV=dev`` value inherited from the environment makes
    the build emit draft routes; deleting ``_site/drafts`` afterwards does
    not remove the links to it that other pages already grew.

This script inspects the *output*, not the exit status of the process that
made it.  It is stdlib-only and reads nothing outside the site directory, so
it can run against an isolated build, a release staging directory, or the
working ``_site``.

Usage
-----
    tools/check-site.py [SITE_DIR] [options]

    --allow-missing-404   downgrade a missing 404.html to a warning
                          (needed until the 404 route lands; see F12)
    --require-webp        fail on any JPEG/PNG missing its WebP companion,
                          or shown on a page without the one it has
    --warn-only           report everything but exit 0 — diagnostic use
                          only, never for a build that will be deployed
    --max-report N        cap the number of detail lines per check
    --quiet               print only the summary and any failures

Exit status is 1 when any error-level check fired, 0 otherwise.  Warnings
never fail the build; they are printed so a human notices the drift.
"""

from __future__ import annotations

import argparse
import datetime as dt
import fnmatch
import glob
import html
import importlib.util
import json
import os
import re
import sys
from urllib.parse import unquote, urljoin, urlsplit
from xml.etree import ElementTree

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import sitelib  # noqa: E402

# ---------------------------------------------------------------------------
# What must never be published (S01)
# ---------------------------------------------------------------------------

# Matched against the file's basename, after stripping any transport sidecar
# suffix, so a compressed or signed copy of a private file is caught too.
PRIVATE_FILE_GLOBS = (
    "*.local.md",
    "*.local.html",
    "*.draft.*",
    "*.key",
    "*.pem",
    "*.p12",
    "*.pfx",
    ".env*",
    "*.env",
    "*~",
    "*.swp",
    "*.swo",
    "*.pyc",
    "*.pyo",
    "*.tmp",
    "*.part",
    "*.partial",
    "*.log",
    ".DS_Store",
    ".netrc",
    ".npmrc",
    ".pypirc",
    "credentials*",
    "id_rsa*",
    "id_dsa*",
    "id_ecdsa*",
    "id_ed25519*",
    "checklist.md",
    # A repository's notes to its agents, its local build notes and an
    # interrupted write's debris (notes.tmp.md, index.tmp.npz): the
    # source tree's, never the site's (audit 2026-12-08, T09).
    "AGENTS.md",
    "CLAUDE.md",
    "IGNORE.txt",
    "*.tmp.*",
)

PRIVATE_DIR_NAMES = frozenset({"__pycache__", ".git", ".venv"})

# compress-assets.sh and sign-site.sh write these alongside every artifact.
SIDECAR_SUFFIXES = (".gz", ".br", ".sig")

# ---------------------------------------------------------------------------
# Subtrees excluded from *page-content* checks
# ---------------------------------------------------------------------------
#
# These are not first-party pages, and scanning them produces only false
# positives:
#
#   source/    the published source mirror — HTML there is Hakyll *templates*
#              ($body$ placeholders, no resolvable image paths) and prose
#              files that legitimately contain the strings we grep for.
#   pdfjs/     Mozilla's vendored viewer.
#   pagefind/  generated search fragments.
#   archive/**/snapshot.html  monolith captures of third-party pages.
#
# The publication check (S01) deliberately does NOT skip these: the whole
# point of that check is that source/checklist.md is published.
CONTENT_SCAN_SKIP_PREFIXES = ("source/", "pdfjs/", "pagefind/")


def skip_for_content_scan(rel: str) -> bool:
    if rel.startswith(CONTENT_SCAN_SKIP_PREFIXES):
        return True
    if rel.startswith("archive/") and os.path.basename(rel) == "snapshot.html":
        return True
    return False


# ---------------------------------------------------------------------------
# Markers of a failed render that still exited 0 (B03)
# ---------------------------------------------------------------------------
#
# Exact strings from build/Filters/Viz.hs:errorBlock,
# build/Filters/Score.hs:errorBlock, and build/Filters/FigureRefs.hs:labelFor.
RENDER_FAILURE_MARKERS = (
    ('class="viz-error"', "figure/visualization script failed"),
    ("score-fragment--error", "score fragment missing or unreadable"),
    ("Figure ?</a>", "unresolved figure cross-reference"),
)

# A citation that reached the page as its source syntax, [@key]: rendered
# without citeproc, as backlink excerpts once were (audit H04). Citeproc's
# own spans hold the rendered label, never "[@".
RAW_CITATION_RE = re.compile(r'class="citation"[^>]*>\[@')

# B08 — a link into the draft tree, wherever it survived the drafts purge.
DRAFT_HREF_RE = re.compile(r"""(?:href|src)=["'](?:[^"']*/)?drafts/""")

IMG_TAG_RE = re.compile(r"<(img|source)\b([^>]*)>", re.IGNORECASE)
ATTR_SRC_RE = re.compile(r"""\bsrc\s*=\s*["']([^"']*)["']""", re.IGNORECASE)
ATTR_SRCSET_RE = re.compile(r"""\bsrcset\s*=\s*["']([^"']*)["']""", re.IGNORECASE)
ID_ATTR_RE = re.compile(r"""\bid\s*=\s*["']([^"']+)["']""")

# ---------------------------------------------------------------------------
# Links and anchors
# ---------------------------------------------------------------------------
#
# image-targets covers <img> and <source>; these cover everything else a page
# loads or a reader follows. A local URL resolves the way the site's nginx server's
# try_files does ($uri, the directory's index.html, $uri.html), and a fragment on an HTML target
# must name an id, or an <a name>, on that page.
#
# Neither check existed until 2026-10-01, when three links to an essay still
# in content/drafts/ would have deployed as 404s with every gate green. The
# first run found two live defects: citation back-links whose first anchor
# was never emitted, and backlink excerpts whose same-page links named
# anchors only their source page had.
LINK_TAG_RE = re.compile(
    r"<(a|area|link|script|iframe|embed|object|video|audio|track)\b([^>]*)>",
    re.IGNORECASE,
)
# The lookbehind keeps data-href= and friends out: they hold values for
# scripts, not URLs the browser fetches.
LINK_ATTR_RE = re.compile(
    r"""(?<![\w-])(?:href|src|data)\s*=\s*["']([^"']*)["']""", re.IGNORECASE
)
ANCHOR_ID_RE = re.compile(r"""(?<![\w-])id\s*=\s*["']([^"']+)["']""")
ANCHOR_NAME_RE = re.compile(
    r"""<a\b[^>]*?(?<![\w-])name\s*=\s*["']([^"']+)["']""", re.IGNORECASE
)

# img-alt: every <img> a reader's browser parses must carry alt. Markdown
# writes `![](x.png)` with none, and a screen reader then reads the file
# name; `{.decorative}` (build/Filters/Images.hs) writes alt="" instead.
# Comments and script/style bodies are not markup a browser renders, and a
# template comment inside a loop repeats its literal "<img>" once per item.
NON_MARKUP_RE = re.compile(
    r"<!--.*?-->|<(script|style)\b[^>]*>.*?</\1\s*>", re.IGNORECASE | re.DOTALL
)
IMG_ALT_RE = re.compile(r"(?<![\w-])alt(?:\s*=|\s|/?>|$)", re.IGNORECASE)

# For links, anchors and images: a comment's markup is no element, and a
# script's or style's body none either, though the <script src> itself is
# fetched. `<!-- <div id="ghost"> -->` satisfied a link to #ghost (audit
# 2026-12-08, T09).
# One pass, so whichever comes first wins: a '<!--' inside a script does
# not open a comment, nor a '<script>' inside a comment a script.
NON_ELEMENT_RE = re.compile(r"<!--.*?-->|(<(script|style)\b[^>]*>).*?(</\2\s*>)",
                            re.IGNORECASE | re.DOTALL)


def markup_only(text: str) -> str:
    """The text as a browser builds elements from it ('NON_MARKUP_RE'), the
    script and style tags themselves kept."""
    return NON_ELEMENT_RE.sub(lambda m: (m.group(1) or "") + (m.group(3) or ""), text)


# A URL a script fetches from a data attribute: a transclusion's data-src,
# a code reference's snapshot, a PDF link's own file. LINK_ATTR_RE leaves
# data-* out, and these were not checked (T09).
DATA_URL_RE = re.compile(
    r"""<([a-z][a-z0-9-]*)\b[^>]*?(?<![\w-])data-(?:code-|pdf-)?src\s*=\s*["']([^"']*)["']""",
    re.IGNORECASE,
)

# plugin-embeds: no <embed> or <object> in a page. Pandoc writes one for a
# PDF used as an image (`![](x.pdf)`). The site's framing headers blank it
# today, since every PDF carries X-Frame-Options: DENY, and the CSP's
# object-src 'none' blocks it outright once enforced (audit W01/A02).
# Publish such a figure as SVG; embed a whole PDF with {{pdf:…}}, which
# uses the PDF.js viewer in an iframe.
PLUGIN_EMBED_RE = re.compile(r"<(embed|object)\b([^>]*)>", re.IGNORECASE)

# Answered by nginx locations, not by files in _site (nginx/*.conf).
SERVER_ROUTES = ("/proxy/", "/csp-report")

# Every page's footer links its detached signature, which sign-site.sh writes
# only after this gate has passed (deploy: build, validate, then sign). Such a
# link is sound when the file it signs exists.
SIGNATURE_SUFFIX = ".sig"

# Fragments a browser honours with no matching element: an empty one, the
# HTML spec's "top", and text fragments.
IMPLICIT_FRAGMENTS = ("", "top")

# RFC 3339 date-time, which is the Atom `updated` contract.
RFC3339_RE = re.compile(
    r"^\d{4}-\d{2}-\d{2}[Tt]\d{2}:\d{2}:\d{2}(\.\d+)?([Zz]|[+-]\d{2}:\d{2})$"
)

ATOM_NS = "{http://www.w3.org/2005/Atom}"
SITEMAP_NS = "{http://www.sitemaps.org/schemas/sitemap/0.9}"
# tools/embed.py's PARA_DIM: the length of a paragraph's vector.
SEMANTIC_DIM = 384


# ---------------------------------------------------------------------------
# Reporting
# ---------------------------------------------------------------------------


class Report:
    """Accumulates per-check errors and warnings, then prints one summary."""

    def __init__(self, max_report: int, quiet: bool) -> None:
        self.max_report = max_report
        self.quiet = quiet
        self.errors: list[tuple[str, str]] = []
        self.warnings: list[tuple[str, str]] = []
        self.checks_run: list[str] = []

    def check(self, name: str) -> None:
        self.checks_run.append(name)

    def error(self, name: str, detail: str) -> None:
        self.errors.append((name, detail))

    def warn(self, name: str, detail: str) -> None:
        self.warnings.append((name, detail))

    def fail(self, name: str, detail: str, *, as_error: bool) -> None:
        (self.error if as_error else self.warn)(name, detail)

    def _emit(self, label: str, items: list[tuple[str, str]], stream) -> None:
        if not items:
            return
        print(f"\n{label} ({len(items)}):", file=stream)
        by_check: dict[str, list[str]] = {}
        for name, detail in items:
            by_check.setdefault(name, []).append(detail)
        for name, details in by_check.items():
            print(f"  [{name}] {len(details)}", file=stream)
            for detail in details[: self.max_report]:
                print(f"      {detail}", file=stream)
            if len(details) > self.max_report:
                print(
                    f"      … and {len(details) - self.max_report} more",
                    file=stream,
                )

    def summarise(self, site_dir: str) -> int:
        # Flush first: the summary may go to stderr while the header went to
        # stdout, and an unflushed stdout would print after it in a pipeline.
        sys.stdout.flush()
        stream = sys.stderr if self.errors else sys.stdout
        self._emit("ERRORS", self.errors, stream)
        self._emit("WARNINGS", self.warnings, stream)
        print(
            f"\ncheck-site: {len(self.checks_run)} checks over {site_dir} — "
            f"{len(self.errors)} error(s), {len(self.warnings)} warning(s)",
            file=stream,
        )
        if self.errors:
            print(
                "check-site: FAILED — this build must not be signed or deployed",
                file=sys.stderr,
            )
            return 1
        print("check-site: OK", file=stream)
        return 0


# ---------------------------------------------------------------------------
# Walking helpers
# ---------------------------------------------------------------------------


def strip_sidecar(name: str) -> str:
    while name.endswith(SIDECAR_SUFFIXES):
        name = name.rsplit(".", 1)[0]
    return name


def walk_files(site_dir: str):
    """Yield (abs_path, site_relative_path) for every regular file."""
    for dirpath, dirnames, filenames in os.walk(site_dir):
        dirnames.sort()
        for name in sorted(filenames):
            full = os.path.join(dirpath, name)
            yield full, os.path.relpath(full, site_dir)


def read_text(path: str) -> str:
    with open(path, "r", encoding="utf-8", errors="replace") as handle:
        return handle.read()


# ---------------------------------------------------------------------------
# Checks
# ---------------------------------------------------------------------------


def check_private_files(site_dir: str, report: Report) -> None:
    """S01 — nothing private, temporary, or credential-shaped may ship."""
    report.check("private-files")
    for dirpath, dirnames, filenames in os.walk(site_dir):
        for bad in sorted(set(dirnames) & PRIVATE_DIR_NAMES):
            rel = os.path.relpath(os.path.join(dirpath, bad), site_dir)
            report.error("private-files", f"{rel}/ (private directory)")
        dirnames[:] = sorted(d for d in dirnames if d not in PRIVATE_DIR_NAMES)
        for name in sorted(filenames):
            base = strip_sidecar(name)
            for pattern in PRIVATE_FILE_GLOBS:
                if fnmatch.fnmatch(base, pattern) or fnmatch.fnmatch(name, pattern):
                    rel = os.path.relpath(os.path.join(dirpath, name), site_dir)
                    report.error("private-files", f"{rel} (matches {pattern})")
                    break


# Text a site publishes as files, where a path on the builder's machine can
# hide: pages, data, sources, notes, and the members of a ZIP of them.
TEXT_SUFFIXES = (".html", ".htm", ".xhtml", ".md", ".markdown", ".txt", ".json",
                 ".jsonl", ".xml", ".rss", ".atom", ".csv", ".tsv", ".yaml", ".yml",
                 ".toml", ".js", ".mjs", ".css", ".svg", ".tex", ".bib", ".py",
                 ".sh", ".hs", ".ly", ".log", ".ipynb")
# Accounts many machines share. Their homes say nothing about who built the
# site, and vendored bundles built elsewhere name them (a library built on a
# CI runner names /home/runner/).
SHARED_ACCOUNTS = frozenset({"root", "runner"})


def home_needles() -> list[bytes]:
    """The building account's home directory, as published text would spell
    it. Read from the running account, never written down: the engine names
    no one, and a site need not list its author's login anywhere."""
    import getpass
    try:
        login = getpass.getuser()
    except (KeyError, OSError):
        return []
    if not login or login in SHARED_ACCOUNTS:
        return []
    homes = {f"/home/{login}/", f"/Users/{login}/"}
    home = os.path.expanduser("~").rstrip("/")
    if home not in ("", "/root"):
        homes.add(home + "/")
    return sorted(h.encode() for h in homes)


def check_home_paths(site_dir: str, report: Report) -> None:
    """X1 (audit 2026-12-08) — no published file names the home directory of
    the account that built it: a report's command line, a build manifest's
    log path. The detail names the file, not the path, so the check's own
    output repeats no login either."""
    import zipfile
    report.check("home-paths")
    needles = home_needles()
    if not needles:
        return

    def leaks(data: bytes) -> bool:
        return any(n in data for n in needles)

    for full, rel in walk_files(site_dir):
        lower = rel.lower()
        if lower.endswith(TEXT_SUFFIXES):
            with open(full, "rb") as handle:
                if leaks(handle.read()):
                    report.error("home-paths", f"{rel}: names the builder's home directory")
        elif lower.endswith(".zip"):
            try:
                with zipfile.ZipFile(full) as archive:
                    for member in archive.infolist():
                        if member.filename.lower().endswith(TEXT_SUFFIXES) \
                                and leaks(archive.read(member)):
                            report.error("home-paths", f"{rel}: {member.filename} "
                                         "names the builder's home directory")
            except (zipfile.BadZipFile, OSError) as exc:
                report.error("home-paths", f"{rel}: unreadable ZIP ({exc})")


def check_readable(site_dir: str, report: Report) -> None:
    """M-1 (audit 2026-12-24) — a server that does not own the files can
    read each one and enter each directory. A tool that wrote through
    ``tempfile.mkstemp`` left a file 0600; the generator copies a static file
    with its permissions and ``rsync -a`` keeps them, so the file was
    published and answered 403."""
    report.check("readable")
    for dirpath, dirnames, filenames in os.walk(site_dir):
        dirnames.sort()
        for name, needed, what in ([(d, 0o005, "directory others cannot enter") for d in dirnames]
                                   + [(f, 0o004, "file others cannot read") for f in sorted(filenames)]):
            full = os.path.join(dirpath, name)
            try:
                mode = os.stat(full).st_mode
            except OSError:
                continue   # a dangling link: not this check's
            if mode & needed != needed:
                rel = os.path.relpath(full, site_dir)
                report.error("readable", f"{rel}: a {what} (mode {mode & 0o777:03o})")


def check_no_drafts_dir(site_dir: str, report: Report) -> None:
    """B08 — dev drafts must not be present in a production tree."""
    report.check("drafts-dir")
    drafts = os.path.join(site_dir, "drafts")
    if os.path.isdir(drafts):
        count = sum(len(files) for _, _, files in os.walk(drafts))
        report.error("drafts-dir", f"drafts/ exists ({count} files)")


def check_html_corpus(
    site_dir: str,
    html_files: list[tuple[str, str]],
    report: Report,
) -> None:
    """B03 render failures, B08 draft links, duplicate ids, and every local
    image, link and anchor, in one pass."""
    report.check("render-failures")
    report.check("draft-links")
    report.check("duplicate-ids")
    report.check("image-targets")
    report.check("link-targets")
    report.check("link-fragments")
    report.check("img-alt")
    report.check("plugin-embeds")

    anchors = AnchorIndex(site_dir)

    for full, rel in html_files:
        text = read_text(full)
        anchors.add(rel, text)

        for marker, description in RENDER_FAILURE_MARKERS:
            if marker in text:
                report.error("render-failures", f"{rel}: {description}")
        if RAW_CITATION_RE.search(text):
            report.error("render-failures", f"{rel}: a citation shows its source syntax [@…]")

        if DRAFT_HREF_RE.search(text):
            report.error("draft-links", f"{rel}: links into /drafts/")

        seen: dict[str, int] = {}
        for ident in ID_ATTR_RE.findall(text):
            seen[ident] = seen.get(ident, 0) + 1
        dupes = sorted(i for i, n in seen.items() if n > 1)
        if dupes:
            shown = ", ".join(dupes[:5])
            more = "" if len(dupes) <= 5 else f" (+{len(dupes) - 5} more)"
            report.warn("duplicate-ids", f"{rel}: {shown}{more}")

        for missing in missing_image_targets(site_dir, rel, text):
            report.error("image-targets", f"{rel}: missing {missing}")

        check_links(site_dir, rel, text, anchors, report)

        unlabelled = images_without_alt(text)
        if unlabelled:
            more = f" (+{len(unlabelled) - 1} more)" if len(unlabelled) > 1 else ""
            report.error(
                "img-alt",
                f"{rel}: <img src={unlabelled[0]!r}> has no alt{more} — describe "
                f"it, or mark it {{.decorative}} for alt=\"\"",
            )

        embeds = plugin_embeds(text)
        if embeds:
            more = f" (+{len(embeds) - 1} more)" if len(embeds) > 1 else ""
            report.error(
                "plugin-embeds",
                f"{rel}: {embeds[0]}{more} — object-src 'none' blocks it; publish "
                f"a figure as SVG, or embed a PDF with {{{{pdf:…}}}}",
            )


def images_without_alt(text: str) -> list[str]:
    """The src of every rendered <img> that has no alt attribute."""
    markup = NON_MARKUP_RE.sub("", text)
    missing = []
    for _tag, attrs in IMG_TAG_RE.findall(markup):
        if _tag.lower() == "img" and not IMG_ALT_RE.search(attrs):
            src = ATTR_SRC_RE.search(attrs)
            missing.append(src.group(1) if src else "")
    return missing


def plugin_embeds(text: str) -> list[str]:
    """Each rendered <embed>/<object>, as `<tag src>` for the report."""
    markup = NON_MARKUP_RE.sub("", text)
    found = []
    for tag, attrs in PLUGIN_EMBED_RE.findall(markup):
        src = re.search(r"""(?<![\w-])(?:src|data)\s*=\s*["']([^"']*)["']""", attrs)
        found.append(f"<{tag.lower()} {src.group(1) if src else ''}>".replace(" >", ">"))
    return found


class AnchorIndex:
    """The ids and <a name>s of each HTML page, read once and on demand."""

    def __init__(self, site_dir: str) -> None:
        self.site_dir = site_dir
        self._anchors: dict[str, set[str]] = {}

    def add(self, rel: str, text: str) -> None:
        if rel not in self._anchors:
            text = markup_only(text)
            found = ANCHOR_ID_RE.findall(text) + ANCHOR_NAME_RE.findall(text)
            self._anchors[rel] = {html.unescape(a) for a in found}

    def has(self, rel: str, fragment: str) -> bool:
        if rel not in self._anchors:
            self.add(rel, read_text(os.path.join(self.site_dir, rel)))
        return fragment in self._anchors[rel]


def resolve_target(site_dir: str, page_dir: str, path: str) -> str | None:
    """The site-relative file nginx would serve for a local path, or None.

    Mirrors ``try_files $uri $uri/ $uri.html`` in the site's nginx server,
    where a directory without its slash is first redirected to it. A path
    that climbs out of the site resolves to nothing.
    """
    if path.startswith("/"):
        joined = path.lstrip("/")
    else:
        joined = os.path.join(page_dir, path)
    base = os.path.normpath(joined)
    if base == ".":
        base = ""
    if base.startswith(".."):
        return None
    # normpath drops a trailing slash, and with it the difference between
    # /me and /me/: nginx serves me.html for the first and 404s the second,
    # which has no me/index.html. A slash asks for the directory's index
    # only (audit 2026-12-08, X4: a live /me/ link passed this check).
    if path.endswith("/"):
        candidates = (os.path.join(base, "index.html"),)
    else:
        candidates = (base, os.path.join(base, "index.html"), base + ".html")
    for candidate in candidates:
        if candidate and os.path.isfile(os.path.join(site_dir, candidate)):
            return candidate
    return None


def check_links(
    site_dir: str, rel: str, text: str, anchors: AnchorIndex, report: Report
) -> None:
    """Every local href/src/data a page carries resolves, and so does its
    fragment when the target is a page."""
    page_dir = os.path.dirname(rel)
    seen: set[str] = set()
    text = markup_only(text)
    found = [(tag, raw) for tag, attrs in LINK_TAG_RE.findall(text) for raw in LINK_ATTR_RE.findall(attrs)]
    found += DATA_URL_RE.findall(text)
    for tag, raw in found:
        url = html.unescape(raw).strip()
        if url in seen:
            continue
        seen.add(url)
        parts = urlsplit(url)
        if parts.scheme or parts.netloc or url.startswith("//"):
            continue  # external, mailto:, data:, javascript:
        path = unquote(parts.path)
        if path.startswith(SERVER_ROUTES):
            continue

        target = resolve_target(site_dir, page_dir, path) if path else rel
        if target is None and path.endswith(SIGNATURE_SUFFIX):
            signed = path[: -len(SIGNATURE_SUFFIX)]
            if resolve_target(site_dir, page_dir, signed) is not None:
                continue
        if target is None:
            report.error(
                "link-targets", f"{rel}: <{tag.lower()}> {url} resolves to nothing"
            )
            continue

        fragment = unquote(parts.fragment)
        # The PDF.js viewer reads its fragment (#page=3) as its own
        # parameters, not as an element's id.
        if (
            fragment in IMPLICIT_FRAGMENTS
            or fragment.startswith(":~:")
            or not target.endswith(".html")
            or target.startswith("pdfjs/")
        ):
            continue
        if not anchors.has(target, fragment):
            where = "this page" if target == rel else target
            report.error(
                "link-fragments", f"{rel}: {url} — no #{fragment} on {where}"
            )


def missing_image_targets(site_dir: str, rel: str, text: str) -> list[str]:
    """Local <img src>/srcset and <source srcset> targets absent from _site."""
    page_dir = os.path.dirname(rel)
    missing: list[str] = []
    seen: set[str] = set()

    for _tag, attrs in IMG_TAG_RE.findall(markup_only(text)):
        # An attribute's value is text: its character references are read
        # before it is taken as a URL (R&amp;D.png is the file R&D.png).
        candidates: list[str] = []
        src = ATTR_SRC_RE.search(attrs)
        if src:
            candidates.append(html.unescape(src.group(1)))
        srcset = ATTR_SRCSET_RE.search(attrs)
        if srcset:
            for entry in html.unescape(srcset.group(1)).split(","):
                entry = entry.strip()
                if entry:
                    candidates.append(entry.split()[0])

        for raw in candidates:
            url = raw.strip()
            if not url or url in seen:
                continue
            seen.add(url)
            resolved = resolve_local(site_dir, page_dir, url)
            if resolved is None:
                continue
            if not within(site_dir, resolved) or not os.path.exists(resolved):
                missing.append(url)
    return missing


def within(site_dir: str, path: str) -> bool:
    """Whether a resolved path is inside the site, as the web server sees
    it: by the path's own components, which is all a URL's `..` can climb.
    An image found beside the site, not in it, is not published (audit
    2026-12-08, T05)."""
    root = os.path.normpath(site_dir)
    return os.path.commonpath([root, os.path.normpath(path)]) == root


def resolve_local(site_dir: str, page_dir: str, url: str) -> str | None:
    """Map a URL to a path under site_dir, or None when it is not local."""
    if url.startswith(("http://", "https://", "//", "data:", "mailto:", "#")):
        return None
    parts = urlsplit(url)
    if parts.scheme or parts.netloc:
        return None
    path = unquote(parts.path)
    if not path:
        return None
    if path.startswith("/"):
        target = os.path.join(site_dir, path.lstrip("/"))
    else:
        target = os.path.join(site_dir, page_dir, path)
    return os.path.normpath(target)


def site_feeds() -> list[str]:
    """The feeds the site's config lists (`site config`), by their paths
    in the built site."""
    return [feed["path"] for feed in sitelib.site_config()["feeds"]]


def site_url() -> str:
    """The site's address (`site config`), without a trailing slash."""
    return sitelib.site_config()["url"].rstrip("/")


def site_switches() -> dict[str, bool]:
    """The site's switches as the generator resolves them (`site config`)."""
    return sitelib.site_config()["switches"]


def check_feed(site_dir: str, rel: str, report: Report) -> None:
    """F10 — an advertised Atom feed must parse and carry an RFC 3339 date."""
    report.check(f"feed:{rel}")
    path = os.path.join(site_dir, rel)
    if not os.path.exists(path):
        report.error(f"feed:{rel}", "missing")
        return
    try:
        root = ElementTree.parse(path).getroot()
    except ElementTree.ParseError as exc:
        report.error(f"feed:{rel}", f"not well-formed XML: {exc}")
        return

    updates = root.findall(f"{ATOM_NS}updated") + root.findall(
        f".//{ATOM_NS}entry/{ATOM_NS}updated"
    )
    if not updates:
        report.error(f"feed:{rel}", "no <updated> element")
        return
    for element in updates:
        value = (element.text or "").strip()
        if not RFC3339_RE.match(value):
            report.error(f"feed:{rel}", f"<updated> is not RFC 3339: {value!r}")


def check_sitemap(site_dir: str, report: Report) -> None:
    report.check("sitemap")
    path = os.path.join(site_dir, "sitemap.xml")
    if not os.path.exists(path):
        report.error("sitemap", "sitemap.xml missing")
        return
    try:
        root = ElementTree.parse(path).getroot()
    except ElementTree.ParseError as exc:
        report.error("sitemap", f"sitemap.xml is not well-formed: {exc}")
        return
    # Every <loc> is a page of this site that is there: a search engine
    # told of one that is not finds a 404 (audit 2026-12-08, T09).
    base = site_url()
    for loc in root.iter(f"{SITEMAP_NS}loc"):
        url = (loc.text or "").strip()
        if not (url == base or url.startswith(base + "/")):
            report.error("sitemap", f"<loc> {url} is not on {base}")
            continue
        path = unquote(urlsplit(url).path) or "/"
        if resolve_target(site_dir, "", path) is None:
            report.error("sitemap", f"<loc> {url} resolves to nothing")


def check_semantic_index(site_dir: str, report: Report) -> None:
    """T09 — the paragraph vectors and their metadata are read side by side
    (semantic-search.js): a vector per entry, PARA_DIM float16s each. A
    build that wrote one and not the other matched a query to another
    paragraph's excerpt."""
    report.check("semantic-index")
    vectors = os.path.join(site_dir, "data", "semantic-index.bin")
    meta = os.path.join(site_dir, "data", "semantic-meta.json")
    if not (os.path.isfile(vectors) or os.path.isfile(meta)):
        return
    if not (os.path.isfile(vectors) and os.path.isfile(meta)):
        report.error("semantic-index", "data/semantic-index.bin and data/semantic-meta.json are not both there")
        return
    try:
        entries = len(json.loads(read_text(meta)))
    except ValueError as exc:
        report.error("semantic-index", f"data/semantic-meta.json is not JSON: {exc}")
        return
    size = os.path.getsize(vectors)
    if size != entries * SEMANTIC_DIM * 2:
        report.error("semantic-index", f"data/semantic-index.bin holds {size / (SEMANTIC_DIM * 2):g} vectors "
                     f"for {entries} entries in data/semantic-meta.json")


SECURITY_TXT_WARN_DAYS = 60


def check_security_txt(site_dir: str, report: Report) -> None:
    """O14 — a site's .well-known/security.txt (RFC 9116), when it has one,
    names a contact and an Expires still ahead: one that has passed tells a
    reporter not to trust the rest. A failure once it has passed, a warning
    SECURITY_TXT_WARN_DAYS before."""
    report.check("security-txt")
    path = os.path.join(site_dir, ".well-known", "security.txt")
    if not os.path.isfile(path):
        return
    fields: dict[str, list[str]] = {}
    for line in read_text(path).splitlines():
        if line.startswith("#") or ":" not in line:
            continue
        name, value = line.split(":", 1)
        fields.setdefault(name.strip().lower(), []).append(value.strip())
    if not fields.get("contact"):
        report.error("security-txt", ".well-known/security.txt names no Contact")
    expires = fields.get("expires", [])
    if len(expires) != 1:
        report.error("security-txt", f".well-known/security.txt has {len(expires)} Expires fields, not one")
        return
    try:
        when = dt.datetime.fromisoformat(expires[0].replace("Z", "+00:00"))
    except ValueError:
        report.error("security-txt", f".well-known/security.txt: Expires {expires[0]!r} is not an RFC 3339 time")
        return
    if when.tzinfo is None:
        report.error("security-txt", f".well-known/security.txt: Expires {expires[0]!r} has no time zone")
        return
    left = when - dt.datetime.now(dt.timezone.utc)
    if left.total_seconds() <= 0:
        report.error("security-txt", f".well-known/security.txt expired {expires[0]}; renew it")
    elif left.days < SECURITY_TXT_WARN_DAYS:
        report.warn("security-txt", f".well-known/security.txt expires {expires[0]}, in {left.days} days; renew it")


def check_404(site_dir: str, report: Report, *, as_error: bool) -> None:
    """F12 — nginx advertises /404.html; the build must actually emit it."""
    report.check("404-page")
    path = os.path.join(site_dir, "404.html")
    if not os.path.exists(path):
        report.fail(
            "404-page",
            "404.html is missing (nginx's error_page target does not exist)",
            as_error=as_error,
        )
    elif os.path.getsize(path) == 0:
        report.fail("404-page", "404.html is empty", as_error=as_error)


def check_webp(site_dir: str, report: Report, *, as_error: bool) -> None:
    """P02 — the WebP pipeline silently no-ops when cwebp is absent."""
    report.check("webp")
    webps: set[str] = set()
    images: list[str] = []
    for _full, rel in walk_files(site_dir):
        lower = rel.lower()
        if lower.endswith(".webp"):
            webps.add(rel)
        elif lower.endswith((".jpg", ".jpeg", ".png")):
            images.append(rel)
    # Pillow makes photo-variant WebPs even without cwebp. Checking only
    # for zero companions would let those hide unconverted originals.
    # Keep path case: the production filesystem is case-sensitive.
    for rel in sorted(images):
        companion = os.path.splitext(rel)[0] + ".webp"
        if companion not in webps:
            report.fail("webp", f"{rel}: missing .webp companion ({companion}); "
                        "run make convert-images with cwebp installed", as_error=as_error)


PICTURE_RE = re.compile(r"<picture\b.*?</picture>", re.S | re.I)
IMG_SRC_RE = re.compile(r"""<img\b[^>]*?\bsrc=["']([^"']+)["']""", re.I)
WEBP_SOURCE_RE = re.compile(r"""<source\b[^>]*\btype=["']image/webp["']""", re.I)


def check_webp_shown(site_dir: str, html_files: list[tuple[str, str]],
                     report: Report, *, as_error: bool) -> None:
    """M01 (audit 2026-12-08) — a companion on disk is not one a reader
    gets. When the ownership record (data/derived-images.json) lost its
    photography entries, every photograph page went back to full-size
    JPEGs while the WebPs and variants still shipped beside them, and the
    check above, which looks only at the disk, passed. This one looks at
    the pages: a JPEG or PNG whose WebP companion is published must be
    shown inside a <picture> with a WebP <source>. A <picture> alone is
    not enough: the photography templates write one around every image,
    with or without a source in it, and that is the form M01 took."""
    report.check("webp-shown")

    def unpaired(rel: str, html_text: str) -> list[str]:
        found = []
        for src in IMG_SRC_RE.findall(html_text):
            parts = urlsplit(src)
            if parts.scheme or parts.netloc:
                continue
            path = unquote(urlsplit(urljoin("/" + rel.replace(os.sep, "/"), src)).path)
            stem, ext = os.path.splitext(path)
            if ext.lower() in (".jpg", ".jpeg", ".png") \
                    and os.path.isfile(os.path.join(site_dir, (stem + ".webp").lstrip("/"))):
                found.append(src)
        return found

    for full, rel in html_files:
        # As the other scans read a page: an <img> in a comment, or in a
        # script's text, is no image a reader is shown (T09 reached three
        # of the four scans; audit 2026-12-24, P2-5).
        text = NON_MARKUP_RE.sub("", read_text(full))
        missed = []
        for picture in PICTURE_RE.findall(text):
            if not WEBP_SOURCE_RE.search(picture):
                missed += unpaired(rel, picture)
        missed += unpaired(rel, PICTURE_RE.sub("", text))
        if missed:
            report.fail("webp-shown", f"{rel}: {len(missed)} image(s) shown without the "
                        f"WebP companion published beside them (first: {missed[0]}); "
                        "a raw <img> in the source, or an ownership record "
                        "(data/derived-images.json) without its entries: "
                        "make adopt-images", as_error=as_error)


# What a published photograph must not carry: where it was taken, and the
# serial numbers that tie it to one camera and lens. Exif tags (the GPS IFD
# pointer in IFD0; the serials in the Exif sub-IFD) and their XMP names.
EXIF_GPS_IFD, EXIF_SUB_IFD = 0x8825, 0x8769
EXIF_SERIALS = {0xA431: "body serial number", 0xA435: "lens serial number"}
XMP_PRIVATE = re.compile(rb"\b(?:exif:GPS(?:Latitude|Longitude)|\w+:(?:Body|Lens|Internal)?SerialNumber)\b")


def tiff_private(tiff: bytes) -> list[str]:
    """What an Exif (TIFF) block carries of EXIF_GPS_IFD and EXIF_SERIALS."""
    import struct
    found: list[str] = []
    endian = {b"II": "<", b"MM": ">"}.get(tiff[:2])
    if endian is None:
        return found

    def entries(offset: int) -> dict[int, int]:
        (count,) = struct.unpack(endian + "H", tiff[offset:offset + 2])
        tags = {}
        for i in range(count):
            at = offset + 2 + 12 * i
            tag, _, _, value = struct.unpack(endian + "HHII", tiff[at:at + 12])
            tags[tag] = value
        return tags

    (ifd0,) = struct.unpack(endian + "I", tiff[4:8])
    top = entries(ifd0)
    if EXIF_GPS_IFD in top:
        found.append("GPS position")
    if EXIF_SUB_IFD in top:
        sub = entries(top[EXIF_SUB_IFD])
        found += [name for tag, name in EXIF_SERIALS.items() if tag in sub]
    return found


def xmp_private(xmp: bytes) -> list[str]:
    names = {m.group(0) for m in XMP_PRIVATE.finditer(xmp)}
    found = []
    if any(b"GPS" in n for n in names):
        found.append("GPS position (XMP)")
    if any(n.endswith(b"SerialNumber") for n in names):
        found.append("serial number (XMP)")
    return found


def jpeg_private(f) -> list[str]:
    """The APP1 segments before the image data: Exif and XMP. Fill bytes
    (0xFF repeated before a marker) and markers without a length are
    stepped over, as a decoder does: the first fill byte stopped the walk
    and passed what followed (audit 2026-12-08, X8)."""
    import struct
    found: list[str] = []
    f.seek(2)
    while True:
        byte = f.read(1)
        if byte != b"\xff":
            return found
        code = f.read(1)
        while code == b"\xff":
            code = f.read(1)
        if not code or code[0] in (0xDA, 0xD9):
            return found
        if code[0] == 0x01 or 0xD0 <= code[0] <= 0xD7:
            continue
        (length,) = struct.unpack(">H", f.read(2))
        body = f.read(length - 2)
        if code[0] != 0xE1:
            continue
        if body.startswith(b"Exif\0\0"):
            found += tiff_private(body[6:])
        elif body.startswith(b"http://ns.adobe.com/xap/1.0/\0"):
            found += xmp_private(body)


def riff_private(f) -> list[str]:
    """A WebP's EXIF and XMP chunks."""
    import struct
    found: list[str] = []
    f.seek(12)
    while True:
        head = f.read(8)
        if len(head) < 8:
            return found
        kind, (size,) = head[:4], struct.unpack("<I", head[4:])
        if kind in (b"EXIF", b"XMP "):
            body = f.read(size)
            if kind == b"XMP ":
                found += xmp_private(body)
            else:
                found += tiff_private(body[6:] if body.startswith(b"Exif\0\0") else body)
            f.seek(size % 2, 1)
        else:
            f.seek(size + size % 2, 1)


def png_private(f) -> list[str]:
    """A PNG's eXIf chunk, and XMP in an iTXt one, wherever they are before
    IEND: the specification allows both after the image data, which stopped
    the walk until a review of 2026-12-08's X8 found it."""
    import struct
    found: list[str] = []
    f.seek(8)
    while True:
        head = f.read(8)
        if len(head) < 8:
            return found
        (size,), kind = struct.unpack(">I", head[:4]), head[4:]
        if kind == b"IEND":
            return found
        if kind in (b"eXIf", b"iTXt"):
            body = f.read(size)
            if kind == b"eXIf":
                found += tiff_private(body)
            elif body.startswith(b"XML:com.adobe.xmp\0"):
                found += xmp_private(body)
            f.seek(4, 1)
        else:
            f.seek(size + 4, 1)


def photo_private(path: str) -> list[str]:
    """What an image carries of its place and its camera's identity, in
    Exif or XMP, in a JPEG, a WebP or a PNG. Reads the metadata only;
    anything unparseable is treated as carrying nothing rather than guessed
    at."""
    import struct
    try:
        with open(path, "rb") as f:
            magic = f.read(12)
            if magic[:2] == b"\xff\xd8":
                return jpeg_private(f)
            if magic[:4] == b"RIFF" and magic[8:12] == b"WEBP":
                return riff_private(f)
            if magic[:8] == b"\x89PNG\r\n\x1a\n":
                return png_private(f)
            return []
    except (OSError, struct.error, IndexError, ValueError):
        return []


DATA_PAGES_RE = re.compile(r'''data-pages="([^"]*)"''')


def check_cv_pdfs(site_dir: str, report: Report) -> None:
    """C02 — /cv.pdf and /resume.pdf are built by hand from the CV YAML the
    Vita page reads at every build; warn when they are older than it. Only
    for the output of the site being checked ($SITE_ROOT, else the working
    directory): the record is that checkout's."""
    report.check("cv-pdfs")
    if not site_switches()["vita"]:
        return   # no CV page reads the YAML
    root = os.path.realpath(os.environ.get("SITE_ROOT") or os.getcwd())
    if os.path.realpath(site_dir) not in (os.path.join(root, "_site"), os.path.join(root, "_site-dev")):
        return
    tool = os.path.join(root, "tools", "cv-pdfs.py")
    if not os.path.isfile(tool):
        return   # a site without a CV
    spec = importlib.util.spec_from_file_location("cv_pdfs", tool)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    for problem in module.stale():
        report.warn("cv-pdfs", problem)


def check_score_pages(site_dir: str, report: Report) -> None:
    """M02 — a score reader and its published pages agree. A page file the
    reader does not list is left over from an earlier engraving (or a
    movement withheld since); a listed page with no file is a hole."""
    report.check("score-pages")
    # The music section's address is its directory's, which no site may
    # change (Config.hs: only the writing sections take another address).
    music = os.path.join(site_dir, "music")
    # Without the music switch /music/ is no section of the engine's.
    if not site_switches()["music"] or not os.path.isdir(music):
        return
    for slug in sorted(os.listdir(music)):
        reader = os.path.join(music, slug, "score", "index.html")
        scores = os.path.join(music, slug, "scores")
        if not os.path.isfile(reader):
            continue
        m = DATA_PAGES_RE.search(read_text(reader))
        listed = {p.rsplit("/", 1)[-1] for p in m.group(1).split(",") if p} if m else set()
        present = {f for f in os.listdir(scores)
                   if f.startswith("page-") and f.endswith(".svg")} if os.path.isdir(scores) else set()
        for f in sorted(present - listed):
            report.error("score-pages", f"music/{slug}/scores/{f} is published but not in the reader")
        for f in sorted(listed - present):
            report.error("score-pages", f"music/{slug}/score/ lists {f}, which is missing")


def check_photo_gps(site_dir: str, report: Report) -> None:
    """T03 — an image published with the camera's GPS position or serial
    numbers. The importers strip EXIF, but a failed or interrupted import
    used to leave the unstripped copy in content/, which the build publishes
    regardless of git. JPEG, WebP and PNG, Exif and XMP: JPEG's Exif GPS
    alone was looked at until 2026-12-08 (X8)."""
    report.check("photo-gps")
    for full, rel in walk_files(site_dir):
        if rel.lower().endswith((".jpg", ".jpeg", ".webp", ".png")):
            found = photo_private(full)
            if found:
                report.error("photo-gps", f"{rel}: carries {', '.join(dict.fromkeys(found))} — "
                             "strip it (exiftool -all= --icc_profile:all)")


# The files tools/download-model.sh fetches, relative to _site/models/.
SEARCH_MODEL_FILES = tuple(
    f"all-MiniLM-L6-v2/{name}"
    for name in ("config.json", "tokenizer.json", "tokenizer_config.json",
                 "special_tokens_map.json", "onnx/model_quantized.onnx")
)


def check_search_model(site_dir: str, report: Report) -> None:
    """D07 — static/models/ is gitignored, so a checkout without it builds a
    site whose semantic search has no model, and the deploy's rsync --delete
    then removes the model from the server."""
    report.check("search-model")
    if not glob.glob(os.path.join(glob.escape(site_dir), "assets", "*", "js", "semantic-search.js")):
        return
    missing = [f for f in SEARCH_MODEL_FILES
               if not os.path.isfile(os.path.join(site_dir, "models", f))]
    if missing:
        report.error(
            "search-model",
            f"semantic search ships without models/{missing[0]}"
            f"{f' (+{len(missing) - 1} more)' if len(missing) > 1 else ''} — "
            f"run engine/tools/download-model.sh",
        )


# ---------------------------------------------------------------------------
# Entry point
# ---------------------------------------------------------------------------


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(
        prog="check-site.py",
        description="Reject a finished _site that must not be deployed.",
    )
    parser.add_argument("site_dir", nargs="?", default="_site")
    parser.add_argument(
        "--allow-missing-404",
        action="store_true",
        help="downgrade a missing 404.html from an error to a warning",
    )
    parser.add_argument(
        "--require-webp",
        action="store_true",
        help="fail when any JPEG or PNG lacks its .webp companion",
    )
    parser.add_argument(
        "--warn-only",
        action="store_true",
        help="report every finding but exit 0 (diagnostic use only)",
    )
    parser.add_argument("--max-report", type=int, default=15)
    parser.add_argument("--quiet", action="store_true")
    args = parser.parse_args(argv)

    site_dir = os.path.normpath(args.site_dir)
    if not os.path.isdir(site_dir):
        print(f"check-site: {site_dir} is not a directory", file=sys.stderr)
        return 2

    report = Report(max_report=args.max_report, quiet=args.quiet)

    html_files = [
        (full, rel)
        for full, rel in walk_files(site_dir)
        if rel.endswith(".html") and not skip_for_content_scan(rel)
    ]
    if not args.quiet:
        print(
            f"check-site: scanning {site_dir} "
            f"({len(html_files)} first-party HTML pages)"
        )

    check_private_files(site_dir, report)
    check_home_paths(site_dir, report)
    check_readable(site_dir, report)
    check_no_drafts_dir(site_dir, report)
    check_html_corpus(site_dir, html_files, report)
    for rel in site_feeds():
        check_feed(site_dir, rel, report)
    check_sitemap(site_dir, report)
    check_404(site_dir, report, as_error=not args.allow_missing_404)
    check_security_txt(site_dir, report)
    check_webp(site_dir, report, as_error=args.require_webp)
    check_webp_shown(site_dir, html_files, report, as_error=args.require_webp)
    check_cv_pdfs(site_dir, report)
    check_search_model(site_dir, report)
    check_photo_gps(site_dir, report)
    check_score_pages(site_dir, report)
    check_semantic_index(site_dir, report)

    status = report.summarise(site_dir)
    if status and args.warn_only:
        print(
            "\ncheck-site: --warn-only — exiting 0 DESPITE the errors above.\n"
            "            This site is not fit to deploy. Use this flag only to\n"
            "            see the whole picture while fixes are still landing.",
            file=sys.stderr,
        )
        return 0
    return status


if __name__ == "__main__":
    sys.exit(main())
