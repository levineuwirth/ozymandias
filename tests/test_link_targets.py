"""What a link points at, asked once.

Two passes ask whether a link is to a page of this site. Filters.Links
marks a link as the site's own or another host's; Backlinks decides which
links join the graph of pages. Each had a test of its own and the two
disagreed (audit 2026-12-24, H3-3):

    the site's own address, whole     no mark             no backlink
    tool.py, data.csv, notes.txt      the site's own      a page (a key that names none)
    //host/x, tel:, ?view=x           the site's own      not a page
    /a.pdf#page=5                     a PDF               a page

Half the keys of a real site's data/backlinks.json were scripts and tables
of data. Both passes now ask HtmlUrls.linkTarget.

Checked here: the function's answer for each case (through GHCi, as
tests/test_pdf_urls.py reads Utils), and one build of a scratch site whose
page A makes every link: the mark each link has on A's page, and the keys
of data/backlinks.json, which are the pages A links and nothing else.

    python -m unittest tests.test_link_targets -v
"""

from __future__ import annotations

import json
import re
import subprocess
import tempfile
import unittest
from pathlib import Path

from tests._helpers import (CABAL_PROJECT, engine_path, requires_cabal, script_env, site_binary,
                            write_site_config)

HOSTS = ["example.org", "www.example.org"]   # write_site_config's host

# Each case: the link's text on page A, its URL as written, what linkTarget
# says of it, and the key it has in the graph if it is a page of the site's.
# A is content/essays/a/index.md.
CASES = [
    # The page itself.
    ("fragment",        "#atlas",                                     "SamePage", None),
    ("query",           "?view=compact",                              "SamePage", None),
    # Pages of the site, however the link names them.
    ("rooted",          "/essays/b/",                                 'SitePage "/essays/b/"', "/essays/b/"),
    ("relative",        "../c/",                                      'SitePage "../c/"', "/essays/c/"),
    ("with html",       "/essays/d/index.html#top",                   'SitePage "/essays/d/index.html#top"', "/essays/d/"),
    ("flat",            "../f.html?x=1",                              'SitePage "../f.html?x=1"', "/essays/f"),
    ("whole",           "https://example.org/essays/g/#living",       'SitePage "/essays/g/#living"', "/essays/g/"),
    ("whole www",       "HTTPS://WWW.Example.org/essays/h/index.html", 'SitePage "/essays/h/index.html"', "/essays/h/"),
    ("no scheme",       "//example.org/essays/i/",                    'SitePage "/essays/i/"', "/essays/i/"),
    ("with a port",     "https://reader@example.org:8443/essays/j/",  'SitePage "/essays/j/"', "/essays/j/"),
    # Files of the site that are no page.
    ("script",          "tool.py",                                    'SiteFile "tool.py"', None),
    ("table",           "data/table.csv",                             'SiteFile "data/table.csv"', None),
    ("notes",           "/essays/a/notes.txt",                        'SiteFile "/essays/a/notes.txt"', None),
    ("whole file",      "https://example.org/essays/a/tool.py",       'SiteFile "/essays/a/tool.py"', None),
    ("paper",           "/essays/a/paper.pdf#page=5",                 'SiteFile "/essays/a/paper.pdf#page=5"', None),
    # Other hosts: the forge is one, and so is a name that only ends like the site's.
    ("forge",           "https://git.example.org/author/site",        'OtherHost "git.example.org"', None),
    ("lookalike",       "https://example.org.attacker.example/essays/b/", 'OtherHost "example.org.attacker.example"', None),
    ("other no scheme", "//cdn.example.net/essays/b/",                'OtherHost "cdn.example.net"', None),
    ("other in capitals", "http://Example.NET/a.html",                'OtherHost "example.net"', None),
    # No address on the web.
    ("mail",            "mailto:reader@example.org",                  "OtherScheme", None),
    ("telephone",       "tel:+15550100",                              "OtherScheme", None),
    ("ftp",             "ftp://example.org/essays/b/",                "OtherScheme", None),
]
# What linkTarget says of a few more that a page cannot usefully link.
MORE = [
    ("",                         "SamePage"),
    (".",                        'SitePage "."'),
    ("..",                       'SitePage ".."'),
    ("notes",                    'SitePage "notes"'),
    ("/A.HTML",                  'SitePage "/A.HTML"'),
    ("https://example.org",      'SitePage "/"'),
    ("https://example.org?x=1",  'SitePage "/?x=1"'),
    ("/feed.xml",                'SiteFile "/feed.xml"'),
    ("/.well-known/security.txt", 'SiteFile "/.well-known/security.txt"'),
    ("javascript:void(0)",       "OtherScheme"),
]
PAGES = "bcdghij"   # directory pages; f is flat

# The mark Filters.Links gives a link of each kind.
MARK = {"SamePage": None, "SitePage": "link-internal", "SiteFile": "link-internal",
        "OtherHost": "link-external", "OtherScheme": None}


def page(path: Path, title: str, body: str) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(f"---\ntitle: {title}\ndate: 2026-01-01\n---\n\n{body}\n", encoding="utf-8")


@requires_cabal
class LinkTarget(unittest.TestCase):
    def test_each_url_is_what_it_is(self) -> None:
        urls = [url for _, url, _, _ in CASES] + [url for url, _ in MORE]
        want = [kind for _, _, kind, _ in CASES] + [kind for _, kind in MORE]
        commands = [
            ":module *HtmlUrls",
            "import qualified Data.Aeson as Aeson",
            "import qualified Data.ByteString.Lazy.Char8 as LBS",
            f"LBS.putStrLn (Aeson.encode (map (show . linkTarget {json.dumps(HOSTS)}) {json.dumps(urls)}))",
            ":quit",
        ]
        done = subprocess.run(
            ["cabal", "exec", "--", "ghc", "--interactive", "-ignore-dot-ghci", "-v0",
             f"-i{engine_path('build')}", str(engine_path("build/HtmlUrls.hs"))],
            cwd=CABAL_PROJECT, input="\n".join(commands) + "\n", text=True,
            capture_output=True, check=True, timeout=120,
        )
        if "error:" in done.stderr:
            raise AssertionError(done.stderr)
        got = json.loads(done.stdout)
        self.assertEqual(len(got), len(urls))
        for url, kind, answer in zip(urls, want, got):
            with self.subTest(url=url):
                self.assertEqual(answer, kind)


@requires_cabal
class OnePageAndTheGraph(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        tmp = tempfile.TemporaryDirectory(prefix="link-targets-")
        cls.addClassCleanup(tmp.cleanup)
        cls.root = root = Path(tmp.name)
        (root / "engine").symlink_to(engine_path(""))
        essays = root / "content/essays"
        page(root / "content/index.md", "Home", "Home.")
        # One link to a paragraph: a paragraph with no page link in it is
        # in the graph for nothing.
        body = "\n\n".join(f"See [{text}]({url})." for text, url, _, _ in CASES)
        page(essays / "a/index.md", "A", body + "\n\n## Atlas {#atlas}\n\nThe atlas.")
        for name in ("tool.py", "data/table.csv", "notes.txt", "paper.pdf"):
            (essays / "a" / name).parent.mkdir(parents=True, exist_ok=True)
            (essays / "a" / name).write_text("x\n", encoding="utf-8")
        for name in PAGES:
            page(essays / name / "index.md", name.upper(), f"{name.upper()}.")
        page(essays / "f.md", "F", "F.")
        (root / "site.yaml").write_text(json.dumps(write_site_config(root)), encoding="utf-8")
        # One worker: with several, a build of a site this small has failed
        # in Hakyll's metadata cache (tests/test_blog_images.py).
        done = subprocess.run([str(site_binary()), "build"], cwd=root,
                              env=script_env(SITE_ENV="production", SITE_THREADS="1"),
                              capture_output=True, text=True, timeout=240)
        if done.returncode:
            raise AssertionError(f"site build failed:\n{done.stdout[-3000:]}{done.stderr[-3000:]}")
        cls.a = (root / "_site/essays/a/index.html").read_text(encoding="utf-8")
        cls.graph = json.loads((root / "_site/data/backlinks.json").read_text(encoding="utf-8"))

    def anchor(self, text: str) -> str:
        found = re.findall(r"<a\b[^>]*>" + re.escape(text) + r"</a>", self.a)
        self.assertEqual(len(found), 1, f"the link {text!r} on A's page")
        return found[0]

    def test_a_link_s_mark_is_its_kind_s(self) -> None:
        for text, url, kind, _ in CASES:
            with self.subTest(link=text, url=url):
                classes = (re.search(r'class="([^"]*)"', self.anchor(text)) or [None, ""])[1].split()
                marks = [c for c in classes if c in ("link-internal", "link-external", "pdf-link")]
                # A rooted PDF is the PDF pass's, which runs first.
                want = "pdf-link" if text == "paper" else MARK[kind.split()[0]]
                self.assertEqual(marks, [want] if want else [])

    def test_another_host_s_link_has_its_icon_and_opens_apart(self) -> None:
        forge, other = self.anchor("forge"), self.anchor("other no scheme")
        self.assertIn('data-link-icon="forgejo"', forge)
        self.assertIn('data-link-icon="external"', other)
        for anchor in (forge, other):
            self.assertIn('target="_blank"', anchor)
            self.assertIn('rel="noopener noreferrer"', anchor)
        # The site's own address, written whole, opens where a path does.
        self.assertNotIn("target=", self.anchor("whole"))
        self.assertIn('data-link-icon="internal"', self.anchor("whole"))

    def test_the_graph_s_keys_are_the_pages_linked(self) -> None:
        want = sorted(key for _, _, _, key in CASES if key)
        self.assertEqual(sorted(self.graph), want)
        for key in want:
            with self.subTest(key=key):
                self.assertEqual([source["url"] for source in self.graph[key]], ["/essays/a/"])


if __name__ == "__main__":
    unittest.main()
