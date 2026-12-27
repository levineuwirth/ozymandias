"""The Cache-Control a site's nginx sends for a path, read from its
configuration.

serve.py --cache answers with the headers that drive a browser's cache, for
the tests of what a warm cache does across a deploy. It had a table of its
own, copied from one site's nginx/static-assets.conf, and the copy fell
behind: four locations nginx gained in December were not in it, and two it
never had (audit 2026-12-24, X-2). The table is gone. This reads the
locations of the site's server block and chooses among them as nginx does,
so the test server's answer is the configuration's.

What is read: the one `server` block with a `root` among a directory's
*.conf files, its `include`s where the file is in that directory (a
`snippets/x.conf` is the directory's x.conf; anything else, such as
certbot's options, is passed over), and each `location` with the
`add_header`s that apply in it. nginx's rules, as far as they matter here:

- an exact location (=) wins; else the longest prefix, at once if it is
  marked ^~; else the first regular expression in the file's order (~, or
  ~* without regard to case); else that longest prefix. Then the same
  among the locations nested in the one chosen.
- a level that declares any add_header inherits none from the level
  above, so a location that adds its own headers and no Cache-Control
  sends none.
- a header without `always` goes on 200, 201, 204, 206, 301, 302, 303,
  304, 307 and 308 only.
- a request for a directory is answered by its index.html, and it is that
  address a location is chosen for.

Not read: `if` blocks, `map`, variables in a header's value, named
locations, and rewrites that change the address. A site without a server
block here is served under DEFAULT.
"""
from __future__ import annotations

import re
from dataclasses import dataclass, field
from pathlib import Path

# The engine's rules, for a site that keeps no nginx server block here: a
# version's files never change, other assets last an hour, fonts a week,
# and a page is always asked for again.
DEFAULT = r"""
server {
    root /srv/site;
    location ^~ /assets/ { add_header Cache-Control "public, max-age=31536000, immutable"; }
    location ^~ /fonts/  { add_header Cache-Control "public, max-age=604800, must-revalidate"; }
    location ~* \.(?:css|js|mjs|woff2?|svg|webp|png|jpg|jpeg|ico)$ {
        add_header Cache-Control "public, max-age=3600, must-revalidate";
    }
    location / { add_header Cache-Control "no-cache"; }
}
"""

# The statuses a header without `always` goes on (ngx_http_headers_module).
PLAIN_STATUSES = frozenset({200, 201, 204, 206, 301, 302, 303, 304, 307, 308})


@dataclass
class Directive:
    name: str
    args: list[str]
    block: list[Directive] | None = None


@dataclass
class Location:
    modifier: str            # "", "=", "^~", "~" or "~*"
    pattern: str
    cache: tuple[str, bool] | None   # Cache-Control's value, and whether `always`
    nested: list[Location] = field(default_factory=list)
    regex: re.Pattern | None = None


def tokens(text: str, source: str) -> list[str]:
    """nginx's words: bare, or quoted (the quotes kept off, a leading NUL
    marking a quoted word so that "{" is not a brace), and { } ; alone."""
    out, i, n = [], 0, len(text)
    while i < n:
        c = text[i]
        if c.isspace():
            i += 1
        elif c == "#":
            while i < n and text[i] != "\n":
                i += 1
        elif c in "{};":
            out.append(c)
            i += 1
        elif c in "\"'":
            j, word = i + 1, []
            while j < n and text[j] != c:
                if text[j] == "\\" and j + 1 < n and text[j + 1] in "\"'\\":
                    j += 1
                word.append(text[j])
                j += 1
            if j >= n:
                raise ValueError(f"{source}: a quoted word is not closed")
            out.append("\0" + "".join(word))
            i = j + 1
        else:
            j = i
            while j < n and not text[j].isspace() and text[j] not in ";{":
                if text[j] == "$" and j + 1 < n and text[j + 1] == "{":   # ${name}
                    j = text.index("}", j)
                j += 1
            out.append(text[i:j])
            i = j
    return out


def parse(text: str, source: str = "nginx configuration") -> list[Directive]:
    """A configuration's directives, blocks nested."""
    words = tokens(text, source)
    at = 0

    def block(top: bool) -> list[Directive]:
        nonlocal at
        found: list[Directive] = []
        while at < len(words):
            if words[at] == "}":
                if top:
                    raise ValueError(f"{source}: a }} closes nothing")
                at += 1
                return found
            parts = []
            while at < len(words) and words[at] not in ("{", "}", ";"):
                parts.append(words[at].removeprefix("\0"))
                at += 1
            if at >= len(words) or words[at] == "}":
                raise ValueError(f"{source}: {' '.join(parts)!r} ends without ; or {{")
            at += 1
            if not parts:
                if words[at - 1] == "{":
                    raise ValueError(f"{source}: a block with no name")
                continue
            if words[at - 1] == "{":
                found.append(Directive(parts[0], parts[1:], block(False)))
            else:
                found.append(Directive(parts[0], parts[1:]))
        if not top:
            raise ValueError(f"{source}: a block is not closed")
        return found

    return block(True)


def expanded(directives: list[Directive], directory: Path | None) -> list[Directive]:
    """The directives with each `include` of a file in `directory` replaced
    by that file's, in place, at every depth."""
    out: list[Directive] = []
    for d in directives:
        if d.name == "include" and d.args:
            path = directory / Path(d.args[0]).name if directory else None
            in_reach = len(Path(d.args[0]).parts) == 1 or Path(d.args[0]).parts[:-1] == ("snippets",)
            if path and in_reach and path.is_file():
                out += expanded(parse(path.read_text(encoding="utf-8"), str(path)), directory)
        elif d.block is not None:
            out.append(Directive(d.name, d.args, expanded(d.block, directory)))
        else:
            out.append(d)
    return out


def locations(level: list[Directive], inherited: tuple[str, bool] | None) -> list[Location]:
    """A level's locations, in the file's order, each with the Cache-Control
    that applies in it."""
    found = []
    for d in level:
        if d.name != "location" or d.block is None or not d.args or d.args[0].startswith("@"):
            continue
        modifier, pattern = ("", d.args[0]) if len(d.args) == 1 else (d.args[0], d.args[1])
        if modifier not in ("", "=", "^~", "~", "~*"):
            raise ValueError(f"location {' '.join(d.args)}: not a modifier nginx has")
        cache = effective(d.block, inherited)
        regex = re.compile(pattern, re.I if modifier == "~*" else 0) if modifier in ("~", "~*") else None
        found.append(Location(modifier, pattern, cache, locations(d.block, cache), regex))
    return found


def effective(level: list[Directive], inherited: tuple[str, bool] | None) -> tuple[str, bool] | None:
    """The Cache-Control of a level: its own if it adds any header, the
    level above's if it adds none."""
    headers = [d for d in level if d.name == "add_header" and len(d.args) >= 2]
    if not headers:
        return inherited
    own = [d for d in headers if d.args[0].lower() == "cache-control"]
    return (own[-1].args[1], "always" in own[-1].args[2:]) if own else None


def choose(among: list[Location], path: str) -> Location | None:
    """The location nginx answers `path` from."""
    chosen = next((x for x in among if x.modifier == "=" and x.pattern == path), None)
    if chosen is None:
        prefixes = [x for x in among if x.modifier in ("", "^~") and path.startswith(x.pattern)]
        longest = max(prefixes, key=lambda x: len(x.pattern), default=None)
        if longest is not None and longest.modifier == "^~":
            chosen = longest
        else:
            chosen = next((x for x in among if x.regex and x.regex.search(path)), longest)
    if chosen is None:
        return None
    return choose(chosen.nested, path) or chosen


class Rules:
    """A server block's answer for a path."""

    def __init__(self, server: list[Directive], source: str) -> None:
        self.source = source
        self.top = effective(server, None)
        self.locations = locations(server, self.top)

    def cache_control(self, path: str, status: int = 200) -> str | None:
        """The Cache-Control header of a `status` answer for `path`, or
        None if nginx sends none."""
        if path.endswith("/"):
            path += "index.html"
        chosen = choose(self.locations, path)
        cache = chosen.cache if chosen else self.top
        if cache is None or (status not in PLAIN_STATUSES and not cache[1]):
            return None
        return cache[0]


def servers(directives: list[Directive]) -> list[list[Directive]]:
    """Every server block with a root, at any depth (http { server { } })."""
    found = []
    for d in directives:
        if d.block is None:
            continue
        if d.name == "server" and any(x.name == "root" for x in d.block):
            found.append(d.block)
        elif d.name != "server":
            found += servers(d.block)
    return found


def site_rules(directory: Path | None) -> Rules:
    """The rules of the site whose nginx configuration is in `directory`:
    its one server block with a root. With no directory, or none there,
    DEFAULT's."""
    found: list[tuple[str, list[Directive]]] = []
    if directory and directory.is_dir():
        for conf in sorted(directory.glob("*.conf")):
            for server in servers(parse(conf.read_text(encoding="utf-8"), str(conf))):
                found.append((str(conf), server))
    if len(found) > 1:
        raise ValueError(f"{directory} has {len(found)} server blocks with a root "
                         f"({', '.join(sorted({name for name, _ in found}))}): which is the site's?")
    if found:
        return Rules(expanded(found[0][1], directory), found[0][0])
    return Rules(expanded(servers(parse(DEFAULT, "the engine's defaults"))[0], None), "the engine's defaults")
