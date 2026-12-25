#!/usr/bin/env python3
"""Tests for tools/check-site.py — the post-build artifact gate.

Every case builds a tiny synthetic ``_site`` in a temporary directory, so
nothing here reads or writes the real build output.  The baseline fixture is
deliberately *clean*: each test then introduces exactly one defect and
asserts that the gate notices it and nothing else changes verdict.

Run with: ``make test`` (or ``python3 -m unittest tests.test_check_site``).
"""

from __future__ import annotations

import datetime
import io
import os
import tempfile
import unittest
from unittest import mock
from contextlib import redirect_stderr, redirect_stdout
from pathlib import Path
from tests._helpers import load_tool

# check-site.py is a hyphenated script, not an importable module name, so it
# is loaded by path rather than by `import`.

check_site = load_tool("check-site.py")


FEED = """<?xml version="1.0" encoding="utf-8"?>
<feed xmlns="http://www.w3.org/2005/Atom">
  <title>Test</title>
  <id>https://example.org/feed.xml</id>
  <updated>2026-09-05T00:00:00Z</updated>
  <entry>
    <title>One</title>
    <id>https://example.org/one/</id>
    <updated>2026-09-05T00:00:00Z</updated>
  </entry>
</feed>
"""

SITEMAP = """<?xml version="1.0" encoding="UTF-8"?>
<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">
  <url><loc>https://example.org/</loc></url>
</urlset>
"""

PAGE = """<!doctype html>
<html><body>
<main id="content">
<p>Ordinary prose with a <a href="/essays/one/">link</a>.</p>
<img src="/images/a.jpg" alt="a">
</main>
</body></html>
"""


class SiteFixture:
    """A minimal, passing ``_site`` that each test perturbs."""

    def __init__(self, root: Path) -> None:
        self.root = root
        self.write("index.html", PAGE)
        self.write("essays/one/index.html", "<!doctype html><title>One</title>")
        self.write("404.html", "<!doctype html><title>Not found</title>")
        self.write("feed.xml", FEED)
        self.write("music/feed.xml", FEED)
        self.write("sitemap.xml", SITEMAP)
        self.write("images/a.jpg", "jpeg-bytes")
        self.write("images/a.webp", "webp-bytes")

    def write(self, rel: str, text: str) -> Path:
        path = self.root / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text, encoding="utf-8")
        return path


class CheckSiteTestCase(unittest.TestCase):
    def setUp(self) -> None:
        self._tmp = tempfile.TemporaryDirectory(prefix="check-site-test-")
        self.addCleanup(self._tmp.cleanup)
        self.root = Path(self._tmp.name) / "_site"
        self.root.mkdir()
        self.site = SiteFixture(self.root)
        # The feeds the site's config lists, which the gate asks the
        # generator for: the fixture's.
        feeds = mock.patch.object(check_site, "site_feeds", return_value=["feed.xml", "music/feed.xml"])
        feeds.start()
        self.addCleanup(feeds.stop)
        # And its switches: music on, as its music feed says, and vita.
        switches = mock.patch.object(check_site, "site_switches", return_value={"music": True, "vita": True})
        switches.start()
        self.addCleanup(switches.stop)
        url = mock.patch.object(check_site, "site_url", return_value="https://example.org")
        url.start()
        self.addCleanup(url.stop)

    def run_gate(self, *extra: str) -> tuple[int, str]:
        """Run the gate over the fixture, returning (exit code, output)."""
        out, err = io.StringIO(), io.StringIO()
        with redirect_stdout(out), redirect_stderr(err):
            code = check_site.main([str(self.root), *extra])
        return code, out.getvalue() + err.getvalue()

    # -- baseline ----------------------------------------------------------

    def test_clean_site_passes(self):
        code, output = self.run_gate()
        self.assertEqual(code, 0, output)
        self.assertIn("check-site: OK", output)

    def test_missing_directory_is_usage_error(self):
        out, err = io.StringIO(), io.StringIO()
        with redirect_stdout(out), redirect_stderr(err):
            code = check_site.main([str(self.root / "nope")])
        self.assertEqual(code, 2)

    # -- S01: publication boundary ----------------------------------------

    def test_logs_and_interrupted_files_fail_including_transport_sidecars(self):
        for name in ("build.log", "snapshot.partial", "build.log.br", "build.log.gz.sig"):
            with self.subTest(name=name):
                path = self.site.write("essays/one/" + name, "private build output")
                try:
                    code, output = self.run_gate()
                    self.assertEqual(code, 1, output)
                    self.assertIn(name, output)
                finally:
                    path.unlink()

    def test_a_repository_s_own_files_fail(self):
        # T09: notes to agents, scratch files, a repository or environment.
        for rel in ("AGENTS.md", "essays/CLAUDE.md", "IGNORE.txt", "page.tmp.html",
                    ".git/config", ".venv/pyvenv.cfg"):
            with self.subTest(rel=rel):
                path = self.site.write(rel, "private")
                try:
                    code, output = self.run_gate()
                    self.assertEqual(code, 1, output)
                    self.assertIn(rel.split("/")[0] if rel.startswith(".") else rel, output)
                finally:
                    path.unlink()
                    if rel.startswith("."):
                        path.parent.rmdir()

    def test_private_note_fails(self):
        self.site.write("essays/private.local.html", PAGE)
        code, output = self.run_gate()
        self.assertEqual(code, 1)
        self.assertIn("essays/private.local.html", output)

    def test_credential_shaped_file_fails(self):
        self.site.write("deploy.key", "not-a-real-key")
        code, output = self.run_gate()
        self.assertEqual(code, 1)
        self.assertIn("deploy.key", output)

    def test_planning_checklist_fails_even_under_source_mirror(self):
        self.site.write("source/checklist.md", "# local planning notes")
        code, output = self.run_gate()
        self.assertEqual(code, 1)
        self.assertIn("source/checklist.md", output)

    def test_compressed_sidecar_of_private_file_fails(self):
        # compress-assets.sh would make one of these for any published file.
        self.site.write("notes.local.md.gz", "compressed")
        code, output = self.run_gate()
        self.assertEqual(code, 1)
        self.assertIn("notes.local.md.gz", output)

    # -- where a link leads ------------------------------------------------

    def test_a_trailing_slash_asks_for_a_directory(self):
        # /me/ is a 404 when the page is me.html (audit 2026-12-08, X4).
        self.site.write("me.html", "<!doctype html><title>Me</title>")
        self.site.write("essays/x.html", '<a href="/me/">me</a> <a href="../me">me</a>')
        code, output = self.run_gate()
        self.assertEqual(code, 1)
        self.assertIn("/me/", output)
        self.assertNotIn("../me\n", output)

    def test_a_directory_with_its_index_takes_the_slash(self):
        self.site.write("essays/x.html", '<a href="/essays/one/">one</a> <a href="/">home</a>')
        code, output = self.run_gate()
        self.assertEqual(code, 0, output)

    def test_an_image_beside_the_site_is_not_in_it(self):
        # T05: ../ climbing out of _site found a file there and passed.
        (self.root.parent / "secret.png").write_text("png")
        self.addCleanup((self.root.parent / "secret.png").unlink)
        self.site.write("essays/p.html", '<img src="../../secret.png" alt="s">')
        code, output = self.run_gate()
        self.assertEqual(code, 1)
        self.assertIn("../../secret.png", output)

    # -- companions the pages show ---------------------------------------

    def test_a_photo_shown_bare_beside_its_webp_fails_when_webp_is_required(self):
        self.site.write("photos/a.jpg", "jpeg")
        self.site.write("photos/a.webp", "webp")
        self.site.write("photos/index.html", '<img src="a.jpg" alt="a">')
        code, output = self.run_gate("--require-webp")
        self.assertEqual(code, 1)
        self.assertIn("photos/index.html: 1 image(s) shown without", output)
        code, output = self.run_gate()
        self.assertEqual(code, 0, output)
        self.assertIn("photos/index.html", output)

    def test_an_image_in_a_comment_or_a_script_is_not_shown(self):
        # Comments and script text are not markup: the other scans leave
        # them out, and this one read them (audit 2026-12-24, P2-5).
        self.site.write("photos/a.jpg", "jpeg")
        self.site.write("photos/a.webp", "webp")
        self.site.write("photos/index.html",
                        '<!-- was: <img src="a.jpg" alt="a"> -->'
                        '<script>var was = \'<img src="a.jpg" alt="a">\';</script>'
                        '<picture><source srcset="a.webp" type="image/webp"><img src="a.jpg" alt="a"></picture>')
        _, output = self.run_gate("--require-webp")
        self.assertNotIn("photos/index.html", output)
        # And the same image outside them is still seen.
        self.site.write("photos/index.html", '<!-- kept --><img src="a.jpg" alt="a">')
        _, output = self.run_gate("--require-webp")
        self.assertIn("photos/index.html: 1 image(s) shown without", output)

    def test_a_picture_with_no_webp_source_is_still_bare(self):
        # The form M01 took: the photography templates write a <picture>
        # around every image, with no <source> when the record has no pair.
        self.site.write("photos/a.jpg", "jpeg")
        self.site.write("photos/a.webp", "webp")
        self.site.write("photos/index.html",
                        '<picture><img class="frame" src="a.jpg" alt="a"></picture>'
                        '<picture><source srcset="a.w480.jpg" type="image/jpeg">'
                        '<img src="a.jpg" alt="again"></picture>')
        code, output = self.run_gate("--require-webp")
        self.assertEqual(code, 1)
        self.assertIn("photos/index.html: 2 image(s) shown without", output)

    def test_a_photo_in_its_picture_or_without_a_companion_passes(self):
        self.site.write("photos/a.jpg", "jpeg")
        self.site.write("photos/a.webp", "webp")
        self.site.write("photos/b.jpg", "jpeg")
        self.site.write("photos/b.webp", "webp")
        self.site.write("photos/c.png", "png")
        self.site.write("photos/index.html",
                        '<picture><source srcset="a.webp" type="image/webp">'
                        '<img src="a.jpg" alt="a"></picture>'
                        '<picture>\n<source srcset="/photos/b.webp" type="image/webp">\n'
                        '<img src="/photos/b.jpg" alt="b">\n</picture>'
                        '<img src="c.png" alt="c">'
                        '<img src="https://example.org/photos/a.jpg" alt="far">')
        code, output = self.run_gate("--require-webp")
        self.assertNotIn("photos/index.html", output)

    # -- the builder's home directory --------------------------------------

    def run_as(self, login: str, home: str) -> tuple[int, str]:
        with mock.patch("getpass.getuser", return_value=login), \
                mock.patch.dict(os.environ, {"HOME": home}):
            return self.run_gate()

    def test_a_page_naming_the_builders_home_fails_without_repeating_it(self):
        self.site.write("essays/x/REPORT.md",
                        "Run `PY=/home/builder/site/.venv/bin/python`.")
        code, output = self.run_as("builder", "/home/builder")
        self.assertEqual(code, 1)
        self.assertIn("essays/x/REPORT.md", output)
        self.assertNotIn("/home/builder", output)

    def test_a_home_outside_home_is_found_too(self):
        self.site.write("data/manifest.json", '{"logs": "/srv/people/builder/tmp/x"}')
        code, output = self.run_as("builder", "/srv/people/builder")
        self.assertEqual(code, 1)
        self.assertIn("data/manifest.json", output)

    def test_a_zip_member_naming_the_builders_home_fails(self):
        import zipfile
        path = self.root / "essays/x/bundle.zip"
        path.parent.mkdir(parents=True, exist_ok=True)
        with zipfile.ZipFile(path, "w") as archive:
            archive.writestr("bundle/README.txt", "ok")
            archive.writestr("bundle/REPORT.html", "<code>/Users/builder/x</code>")
        code, output = self.run_as("builder", "/Users/builder")
        self.assertEqual(code, 1)
        self.assertIn("essays/x/bundle.zip: bundle/REPORT.html", output)

    def test_other_homes_and_the_login_as_a_word_pass(self):
        self.site.write("source/WRITING.md", "textedit:///home/you/scores/x.ly")
        self.site.write("static/vendor.min.js", 'x("file:///home/runner/work/x")')
        self.site.write("search/tokenizer.json", '{"builder": 6312}')
        code, output = self.run_as("builder", "/home/builder")
        self.assertEqual(code, 0, output)

    def test_a_shared_account_is_not_a_person(self):
        self.site.write("static/vendor.min.js", 'x("file:///home/runner/work/x")')
        code, output = self.run_as("runner", "/home/runner")
        self.assertEqual(code, 0, output)

    def test_a_file_the_server_cannot_read_fails(self):
        path = self.site.write("coffee/map.json", "[]")
        path.chmod(0o600)
        code, output = self.run_gate()
        self.assertEqual(code, 1)
        self.assertIn("coffee/map.json: a file others cannot read (mode 600)", output)
        path.chmod(0o644)
        self.assertEqual(self.run_gate()[0], 0)

    def test_a_directory_the_server_cannot_enter_fails(self):
        self.site.write("coffee/map.json", "[]").parent.chmod(0o700)
        code, output = self.run_gate()
        self.assertEqual(code, 1)
        self.assertIn("coffee: a directory others cannot enter (mode 700)", output)

    def test_pycache_directory_fails(self):
        self.site.write("source/tools/__pycache__/embed.cpython-313.pyc", "x")
        code, output = self.run_gate()
        self.assertEqual(code, 1)
        self.assertIn("__pycache__", output)

    def test_editor_and_temporary_debris_fails(self):
        self.site.write("essays/one.html~", PAGE)
        self.site.write("images/b.webp.part", "partial")
        code, output = self.run_gate()
        self.assertEqual(code, 1)
        self.assertIn("one.html~", output)
        self.assertIn("b.webp.part", output)

    # -- B08: drafts -------------------------------------------------------

    def test_drafts_directory_fails(self):
        self.site.write("drafts/essays/wip.html", PAGE)
        code, output = self.run_gate()
        self.assertEqual(code, 1)
        self.assertIn("drafts/", output)

    def test_draft_href_in_corpus_fails(self):
        self.site.write(
            "essays/index.html",
            '<html><body><a href="/drafts/essays/wip/">WIP</a></body></html>',
        )
        code, output = self.run_gate()
        self.assertEqual(code, 1)
        self.assertIn("links into /drafts/", output)

    def test_draft_string_in_source_mirror_is_ignored(self):
        # The published Makefile copy legitimately mentions _site/drafts.
        self.site.write(
            "source/templates/default.html",
            '<html><body><a href="/drafts/x/">$body$</a></body></html>',
        )
        code, output = self.run_gate()
        self.assertEqual(code, 0, output)

    # -- B03: render failures ---------------------------------------------

    def test_visualization_error_block_fails(self):
        self.site.write(
            "essays/figure.html",
            '<html><body><div class="viz-error"><strong>Visualization '
            "error:</strong> ModuleNotFoundError</div></body></html>",
        )
        code, output = self.run_gate()
        self.assertEqual(code, 1)
        self.assertIn("figure/visualization script failed", output)

    def test_score_error_block_fails(self):
        self.site.write(
            "music/piece.html",
            '<html><body><figure class="score-fragment '
            'score-fragment--error"><div class="score-fragment-error">'
            "Missing score: scores/x.svg</div></figure></body></html>",
        )
        code, output = self.run_gate()
        self.assertEqual(code, 1)
        self.assertIn("score fragment missing", output)

    def test_raw_citation_syntax_fails(self):
        self.site.write("essays/one/index.html",
                        '<!doctype html><title>One</title><p>as in '
                        '<span class="citation" data-cites="k">[@k, Theorem 3.1]</span></p>')
        code, output = self.run_gate()
        self.assertEqual(code, 1)
        self.assertIn("citation shows its source syntax", output)

    def test_unresolved_figure_reference_fails(self):
        self.site.write(
            "essays/refs.html",
            '<html><body><p>See <a href="#fig-typo">Figure ?</a>.</p>'
            "</body></html>",
        )
        code, output = self.run_gate()
        self.assertEqual(code, 1)
        self.assertIn("unresolved figure cross-reference", output)

    def test_resolved_figure_reference_passes(self):
        self.site.write(
            "essays/refs.html",
            '<html><body><figure id="fig-1"></figure>'
            '<p>See <a href="#fig-1">Figure 1</a>.</p></body></html>',
        )
        code, output = self.run_gate()
        self.assertEqual(code, 0, output)

    # -- missing media -----------------------------------------------------

    def test_missing_img_src_fails(self):
        self.site.write(
            "essays/missing.html",
            '<html><body><img src="/images/gone.jpg" alt=""></body></html>',
        )
        code, output = self.run_gate()
        self.assertEqual(code, 1)
        self.assertIn("/images/gone.jpg", output)

    def test_missing_srcset_candidate_fails(self):
        self.site.write(
            "essays/missing.html",
            "<html><body><picture>"
            '<source srcset="/images/a.webp 1x, /images/a-2x.webp 2x" '
            'type="image/webp">'
            '<img src="/images/a.jpg" alt=""></picture></body></html>',
        )
        code, output = self.run_gate()
        self.assertEqual(code, 1)
        self.assertIn("/images/a-2x.webp", output)

    def test_a_character_reference_in_an_image_url_is_the_character(self):
        # R&amp;D.png is the file R&D.png, as a browser asks for it.
        self.site.write("essays/rel/R&D.png", "png")
        self.site.write("essays/rel/R&D.webp", "webp")
        self.site.write(
            "essays/rel/index.html",
            "<html><body><picture>"
            '<source srcset="R&amp;D.webp 1x, R&#38;D.webp 2x" type="image/webp">'
            '<img src="R&amp;D.png" alt=""></picture>'
            '<img src="Q&amp;A.png" alt=""></body></html>',
        )
        code, output = self.run_gate()
        self.assertEqual(code, 1)
        self.assertIn("missing Q&A.png", output)
        self.assertNotIn("R&", output)

    def test_relative_and_remote_image_urls_resolve(self):
        self.site.write("essays/rel/img.png", "png")
        self.site.write(
            "essays/rel/index.html",
            "<html><body>"
            '<img src="img.png" alt="">'
            '<img src="https://example.org/remote.png" alt="">'
            '<img src="data:image/gif;base64,R0lGOD" alt="">'
            "</body></html>",
        )
        code, output = self.run_gate()
        self.assertEqual(code, 0, output)

    def test_percent_encoded_image_path_resolves(self):
        self.site.write("images/a b.jpg", "jpeg")
        self.site.write(
            "essays/enc.html",
            '<html><body><img src="/images/a%20b.jpg" alt=""></body></html>',
        )
        code, output = self.run_gate()
        self.assertEqual(code, 0, output)

    # -- links and anchors -------------------------------------------------

    def link_page(self, body: str, rel: str = "essays/links.html") -> None:
        self.site.write(rel, f"<html><body>{body}</body></html>")

    def test_link_to_a_missing_page_fails(self):
        # The 2026-10-01 near miss: a published page linking to an essay
        # still in drafts.
        self.link_page('<a href="/essays/eighty-witnesses/">companion</a>')
        code, output = self.run_gate()
        self.assertEqual(code, 1)
        self.assertIn("link-targets", output)
        self.assertIn("/essays/eighty-witnesses/", output)

    def test_links_resolve_the_way_nginx_try_files_does(self):
        self.site.write("about.html", "<html></html>")
        self.link_page(
            '<a href="/essays/one/">dir</a>'
            '<a href="/essays/one">dir without slash</a>'
            '<a href="/essays/one/index.html">explicit</a>'
            '<a href="/about">extensionless</a>'
            '<a href="../essays/one/">relative</a>'
            '<a href="/">root</a>'
        )
        code, output = self.run_gate()
        self.assertEqual(code, 0, output)

    def test_missing_stylesheet_and_script_fail(self):
        self.link_page(
            '<link rel="stylesheet" href="/css/gone.css">'
            '<script src="/js/gone.js"></script>'
        )
        code, output = self.run_gate()
        self.assertEqual(code, 1)
        self.assertIn("<link> /css/gone.css", output)
        self.assertIn("<script> /js/gone.js", output)

    def test_external_pseudo_scheme_and_server_routes_are_skipped(self):
        self.link_page(
            '<a href="https://example.org/x">ext</a>'
            '<a href="//cdn.example.org/x.js">protocol-relative</a>'
            '<a href="mailto:a@example.org">mail</a>'
            '<a href="javascript:void(0)">js</a>'
            '<link rel="icon" href="data:image/svg+xml,%3Csvg%3E">'
            '<a href="/proxy/arxiv/abs/2401.00001">proxied</a>'
            '<a href="#">empty fragment</a><a href="#top">top</a>'
        )
        code, output = self.run_gate()
        self.assertEqual(code, 0, output)

    def test_query_entities_and_percent_encoding_resolve(self):
        self.site.write("files/a b.pdf", "pdf")
        self.link_page(
            '<a href="/essays/one/?x=1&amp;y=2">query</a>'
            '<a href="/files/a%20b.pdf">encoded</a>'
        )
        code, output = self.run_gate()
        self.assertEqual(code, 0, output)

    def test_signature_links_pass_before_signing(self):
        # The gate runs before sign-site.sh writes any .sig.
        self.link_page('<a href="./links.html.sig">sig</a>'
                       '<a href="/essays/one/index.html.sig">sig</a>')
        code, output = self.run_gate()
        self.assertEqual(code, 0, output)

    def test_signature_of_a_missing_file_fails(self):
        self.link_page('<a href="/essays/gone.html.sig">sig</a>')
        code, output = self.run_gate()
        self.assertEqual(code, 1)
        self.assertIn("/essays/gone.html.sig", output)

    def test_link_climbing_out_of_the_site_fails(self):
        self.link_page('<a href="../../../etc/passwd">out</a>')
        code, output = self.run_gate()
        self.assertEqual(code, 1)
        self.assertIn("../../../etc/passwd", output)

    def test_data_attributes_are_not_links(self):
        self.link_page('<a href="/essays/one/" data-href="#nothing" '
                       'data-value="/not/a/file">x</a>')
        code, output = self.run_gate()
        self.assertEqual(code, 0, output)

    def test_a_url_a_script_fetches_from_a_data_attribute_must_resolve(self):
        # T09: a transclusion's, a code reference's and a PDF link's file.
        for attr in ("data-src", "data-code-src", "data-pdf-src"):
            with self.subTest(attr=attr):
                self.link_page(f'<div {attr}="/not/a/file">x</div>')
                code, output = self.run_gate()
                self.assertEqual(code, 1, output)
                self.assertIn("/not/a/file resolves to nothing", output)
        self.link_page('<div class="transclude" data-src="/essays/one/#gone">x</div>')
        code, output = self.run_gate()
        self.assertEqual(code, 1, output)
        self.assertIn("no #gone on essays/one/index.html", output)

    def test_markup_in_a_comment_or_a_script_is_no_element(self):
        # T09: an id in a comment answered a link to it, and an image in
        # one was looked for.
        self.link_page('<!-- <div id="ghost"></div> --><a href="#ghost">x</a>')
        code, output = self.run_gate()
        self.assertEqual(code, 1, output)
        self.assertIn("no #ghost on this page", output)
        self.link_page('<script>var s = \'<img src="/no.png" alt="">\';</script>'
                       '<!-- <img src="/nor.png" alt=""> --><a href="/essays/one/">x</a>')
        code, output = self.run_gate()
        self.assertEqual(code, 0, output)
        # A '<!--' in a script opens no comment that hides what follows.
        self.link_page('<script>var s = "<!--";</script><div id="seen"></div><a href="#seen">x</a>'
                       '<!-- --><a href="#gone">y</a>')
        code, output = self.run_gate()
        self.assertEqual(code, 1, output)
        self.assertIn("no #gone on this page", output)
        self.assertNotIn("#seen", output)
        # A script's own src is still fetched.
        self.link_page('<script src="/js/missing.js"></script>')
        code, output = self.run_gate()
        self.assertEqual(code, 1, output)
        self.assertIn("/js/missing.js resolves to nothing", output)

    def test_missing_same_page_fragment_fails(self):
        # The citation defect: a bibliography back-link to the first
        # citation's anchor, which the page never emitted.
        self.link_page(
            '<sup id="cite-back-1-2">[1]</sup>'
            '<a class="ref-num" href="#cite-back-1">↩</a>'
        )
        code, output = self.run_gate()
        self.assertEqual(code, 1)
        self.assertIn("no #cite-back-1 on this page", output)

    def test_missing_fragment_on_another_page_fails(self):
        self.link_page('<a href="/essays/one/#thm-1">Theorem 1</a>')
        code, output = self.run_gate()
        self.assertEqual(code, 1)
        self.assertIn("no #thm-1 on essays/one/index.html", output)

    def test_fragments_match_ids_and_named_anchors(self):
        self.site.write(
            "essays/one/index.html",
            '<html><body><div id="thm-1"></div><a name="legacy"></a>'
            '<span id="caf&#233;"></span></body></html>',
        )
        self.link_page(
            '<a href="/essays/one/#thm-1">id</a>'
            '<a href="/essays/one/#legacy">name</a>'
            '<a href="/essays/one/#caf%C3%A9">encoded</a>'
            '<a href="/essays/one/#:~:text=One">text fragment</a>'
        )
        code, output = self.run_gate()
        self.assertEqual(code, 0, output)

    def test_fragment_on_a_non_html_target_is_not_checked(self):
        self.site.write("papers/p.pdf", "pdf")
        self.link_page('<a href="/papers/p.pdf#page=3">page 3</a>')
        code, output = self.run_gate()
        self.assertEqual(code, 0, output)

    def test_the_pdf_viewer_s_fragment_is_its_own(self):
        # An embed's {{pdf:…#3}} opens the viewer at #page=3, which PDF.js
        # reads; the viewer page has no element by that id.
        self.site.write("pdfjs/web/viewer.html", "<html><body></body></html>")
        self.site.write("papers/p.pdf", "pdf")
        self.link_page('<iframe src="/pdfjs/web/viewer.html?file=/papers/p.pdf#page=3"></iframe>')
        code, output = self.run_gate()
        self.assertEqual(code, 0, output)

    def test_source_mirror_templates_are_not_link_checked(self):
        self.site.write(
            "source/templates/essay.html",
            '<html><body><a href="$url$">$title$</a>'
            '<a href="#cite-back-1">x</a></body></html>',
        )
        code, output = self.run_gate()
        self.assertEqual(code, 0, output)

    # -- alt text ---------------------------------------------------------

    def test_img_without_alt_fails(self):
        # What Pandoc writes for ![](x.png): a screen reader reads the
        # file name.
        self.link_page('<p><img src="/images/a.jpg" loading="lazy" /></p>')
        code, output = self.run_gate()
        self.assertEqual(code, 1)
        self.assertIn("img-alt", output)
        self.assertIn("{.decorative}", output)

    def test_empty_bare_and_described_alt_pass(self):
        self.link_page(
            '<img src="/images/a.jpg" alt="">'
            '<img src="/images/a.jpg" alt decoding="async">'
            '<img src="/images/a.jpg" alt="A described image">'
            '<picture><source srcset="/images/a.webp" type="image/webp">'
            '<img src="/images/a.jpg" alt=""></picture>'
        )
        code, output = self.run_gate()
        self.assertEqual(code, 0, output)

    def test_img_in_a_comment_or_script_is_not_an_image(self):
        # A template comment inside a loop ships its literal "<img>" once
        # per item; a script may build markup in a string.
        self.link_page(
            '<!-- one <img> serves all three grid modes -->'
            '<script>const t = "<img src=x>";</script>'
        )
        code, output = self.run_gate()
        self.assertEqual(code, 0, output)

    # -- plugin embeds ----------------------------------------------------

    def test_pdf_used_as_image_fails(self):
        # What Pandoc writes for ![caption](figures/x.pdf).
        self.site.write("essays/one/figures/x.pdf", "%PDF-1.4")
        self.link_page('<figure><embed src="/essays/one/figures/x.pdf" /></figure>')
        code, output = self.run_gate()
        self.assertEqual(code, 1)
        self.assertIn("plugin-embeds", output)
        self.assertIn("/essays/one/figures/x.pdf", output)

    def test_object_fails(self):
        self.link_page('<object data="/images/a.jpg" type="image/jpeg"></object>')
        code, output = self.run_gate()
        self.assertEqual(code, 1)
        self.assertIn("plugin-embeds", output)

    def test_embed_in_a_comment_or_script_is_not_an_embed(self):
        self.link_page(
            '<!-- no <embed> here -->'
            '<script>const t = "<object data=x>";</script>'
        )
        code, output = self.run_gate()
        self.assertEqual(code, 0, output)

    # -- score pages ------------------------------------------------------

    def score_reader(self, *pages: int) -> None:
        listed = ",".join(f"/music/w/scores/page-{i}.svg" for i in pages)
        self.site.write("music/w/score/index.html", f'<div data-pages="{listed}"></div>')

    def test_published_page_the_reader_does_not_list_fails(self):
        self.score_reader(1, 2)
        for i in (1, 2, 3):
            self.site.write(f"music/w/scores/page-{i}.svg", "<svg/>")
        code, output = self.run_gate()
        self.assertEqual(code, 1)
        self.assertIn("page-3.svg is published but not in the reader", output)

    def test_listed_page_that_is_missing_fails(self):
        self.score_reader(1, 2)
        self.site.write("music/w/scores/page-1.svg", "<svg/>")
        code, output = self.run_gate()
        self.assertEqual(code, 1)
        self.assertIn("lists page-2.svg, which is missing", output)

    def test_reader_and_pages_agree(self):
        self.score_reader(1, 2)
        for i in (1, 2):
            self.site.write(f"music/w/scores/page-{i}.svg", "<svg/>")
        code, output = self.run_gate()
        self.assertEqual(code, 0, output)

    def test_a_site_without_music_passes_and_its_music_directory_is_its_own(self):
        # With the switch off the config has no music feed and /music/ is
        # an ordinary directory: nothing there is a score reader's.
        os.unlink(self.root / "music" / "feed.xml")
        self.score_reader(1, 2)
        self.site.write("music/w/scores/page-3.svg", "<svg/>")
        with mock.patch.object(check_site, "site_feeds", return_value=["feed.xml"]), \
                mock.patch.object(check_site, "site_switches", return_value={"music": False, "vita": True}):
            code, output = self.run_gate()
        self.assertEqual(code, 0, output)

    # -- photo GPS --------------------------------------------------------

    @staticmethod
    def jpeg(*ifd0_tags: int, endian: str = "<") -> bytes:
        """SOI, an APP1 Exif segment whose IFD0 holds the given tags, EOI."""
        import struct
        order = b"II" if endian == "<" else b"MM"
        entries = b"".join(struct.pack(endian + "HHII", t, 4, 1, 0) for t in ifd0_tags)
        tiff = order + struct.pack(endian + "HI", 42, 8) + struct.pack(endian + "H", len(ifd0_tags)) \
            + entries + struct.pack(endian + "I", 0)
        body = b"Exif\0\0" + tiff
        return b"\xff\xd8" + b"\xff\xe1" + struct.pack(">H", len(body) + 2) + body + b"\xff\xd9"

    def write_bytes(self, rel: str, data: bytes) -> None:
        path = self.root / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_bytes(data)

    def test_photo_with_gps_fails(self):
        for endian in ("<", ">"):
            with self.subTest(endian=endian):
                self.write_bytes("photography/s/a.jpg", self.jpeg(0x010F, 0x8825, endian=endian))
                code, output = self.run_gate()
                self.assertEqual(code, 1)
                self.assertIn("photo-gps", output)

    def test_photo_without_gps_passes(self):
        self.write_bytes("photography/s/a.jpg", self.jpeg(0x010F, 0x0112))
        self.write_bytes("photography/s/b.jpg", b"\xff\xd8\xff\xd9")
        code, output = self.run_gate()
        self.assertEqual(code, 0, output)

    @staticmethod
    def tiff(ifd0: dict, sub: dict | None = None) -> bytes:
        """A little-endian Exif block: IFD0's tags, and an Exif sub-IFD's."""
        import struct
        tags = dict(ifd0)
        if sub is not None:
            tags[0x8769] = 8 + 2 + 12 * (len(tags) + 1) + 4
        out = b"II" + struct.pack("<HI", 42, 8) + struct.pack("<H", len(tags))
        out += b"".join(struct.pack("<HHII", t, 4, 1, v) for t, v in sorted(tags.items()))
        out += struct.pack("<I", 0)
        if sub is not None:
            out += struct.pack("<H", len(sub)) + b"".join(
                struct.pack("<HHII", t, 4, 1, v) for t, v in sorted(sub.items())) + struct.pack("<I", 0)
        return out

    def gate_says(self, rel: str, data: bytes) -> str:
        self.write_bytes(rel, data)
        code, output = self.run_gate()
        os.unlink(self.root / rel)
        return output if code else ""

    def test_what_the_gate_finds_in_each_format(self):
        # Fill bytes, WebP, PNG, XMP and serial numbers all went unseen
        # (audit 2026-12-08, X8).
        import struct
        gps_xmp = (b"http://ns.adobe.com/xap/1.0/\0<x:xmpmeta><rdf:Description "
                   b"exif:GPSLatitude=\"55,40.72N\"/></x:xmpmeta>")
        serial = self.tiff({0x010F: 0}, sub={0xA431: 0})
        app1 = lambda body: b"\xff\xe1" + struct.pack(">H", len(body) + 2) + body

        def riff(kind, body):
            chunk = kind + struct.pack("<I", len(body)) + body + b"\0" * (len(body) % 2)
            return b"RIFF" + struct.pack("<I", 4 + len(chunk)) + b"WEBP" + chunk

        def png(*chunks):
            """A PNG of (kind, body) chunks, each with a dummy CRC."""
            return b"\x89PNG\r\n\x1a\n" + b"".join(
                struct.pack(">I", len(body)) + kind + body + b"\0" * 4 for kind, body in chunks)

        cases = {
            "fill bytes": ("a.jpg", b"\xff\xd8\xff\xff" + app1(b"Exif\0\0" + self.tiff({0x8825: 0})),
                           "GPS position"),
            "jpeg xmp": ("a.jpg", b"\xff\xd8" + app1(gps_xmp), "GPS position (XMP)"),
            "jpeg serial": ("a.jpg", b"\xff\xd8" + app1(b"Exif\0\0" + serial), "body serial number"),
            "webp exif": ("a.webp", riff(b"EXIF", self.tiff({0x8825: 0})), "GPS position"),
            "webp xmp": ("a.webp", riff(b"XMP ", b"<rdf:Description aux:SerialNumber='1'/>"),
                         "serial number (XMP)"),
            "png exif": ("a.png", png((b"eXIf", self.tiff({0x8825: 0}))), "GPS position"),
            # After the image data, where the specification allows it.
            "png exif after idat": ("a.png", png((b"IDAT", b"\0" * 9), (b"eXIf", self.tiff({0x8825: 0})),
                                                 (b"IEND", b"")), "GPS position"),
        }
        for name, (rel, data, finding) in cases.items():
            with self.subTest(name):
                self.assertIn(f"carries {finding}", self.gate_says(f"photography/s/{rel}", data))
        for name, (rel, data) in {"a plain webp": ("a.webp", riff(b"VP8 ", b"\0" * 10)),
                                  "an icc profile": ("a.webp", riff(b"ICCP", b"\0" * 20)),
                                  "a plain png": ("a.png", png((b"IHDR", b"\0" * 13), (b"IDAT", b"\0" * 9),
                                                               (b"IEND", b"")))}.items():
            with self.subTest(name):
                self.assertEqual(self.gate_says(f"photography/s/{rel}", data), "")

    # -- search model -----------------------------------------------------

    def test_semantic_search_without_its_model_fails(self):
        self.site.write("assets/abc123/js/semantic-search.js", "// search")
        code, output = self.run_gate()
        self.assertEqual(code, 1)
        self.assertIn("search-model", output)
        self.assertIn("download-model.sh", output)

    def test_semantic_search_with_its_model_passes(self):
        self.site.write("assets/abc123/js/semantic-search.js", "// search")
        for rel in check_site.SEARCH_MODEL_FILES:
            self.site.write(f"models/{rel}", "x")
        code, output = self.run_gate()
        self.assertEqual(code, 0, output)

    # -- feeds and sitemap -------------------------------------------------

    def test_non_rfc3339_feed_updated_fails(self):
        self.site.write("music/feed.xml", FEED.replace(
            "<updated>2026-09-05T00:00:00Z</updated>",
            "<updated>Unknown</updated>",
            1,
        ))
        code, output = self.run_gate()
        self.assertEqual(code, 1)
        self.assertIn("not RFC 3339", output)

    def test_malformed_feed_fails(self):
        self.site.write("feed.xml", "<feed><unclosed>")
        code, output = self.run_gate()
        self.assertEqual(code, 1)
        self.assertIn("not well-formed", output)

    def test_missing_feed_fails(self):
        os.unlink(self.root / "music" / "feed.xml")
        code, output = self.run_gate()
        self.assertEqual(code, 1)
        self.assertIn("feed:music/feed.xml", output)

    def test_the_feeds_checked_are_the_config_s(self):
        # A site with no music feed is not asked for one; a feed the config
        # lists must be there.
        os.unlink(self.root / "music" / "feed.xml")
        with mock.patch.object(check_site, "site_feeds", return_value=["feed.xml"]):
            code, output = self.run_gate()
        self.assertEqual(code, 0, output)
        with mock.patch.object(check_site, "site_feeds", return_value=["feed.xml", "photography/feed.xml"]):
            code, output = self.run_gate()
        self.assertEqual(code, 1)
        self.assertIn("feed:photography/feed.xml", output)

    def test_a_site_without_a_cv_has_no_cv_check(self):
        # check_cv_pdfs asks the site's own tools/cv-pdfs.py; a site
        # without one has nothing to check.
        with mock.patch.dict(os.environ, {"SITE_ROOT": str(self.root.parent)}):
            code, output = self.run_gate()
        self.assertEqual(code, 0, output)

    def test_the_cv_check_follows_the_vita_switch(self):
        # A site's tools/cv-pdfs.py reports stale CV PDFs; without the vita
        # switch no page reads the CV's YAML, and there is nothing to check.
        (self.root.parent / "tools").mkdir()
        (self.root.parent / "tools" / "cv-pdfs.py").write_text(
            "def stale():\n    return ['cv.pdf is older than education.yml']\n")
        with mock.patch.dict(os.environ, {"SITE_ROOT": str(self.root.parent)}):
            code, output = self.run_gate()
            self.assertEqual(code, 0, output)
            self.assertIn("cv.pdf is older than education.yml", output)
            with mock.patch.object(check_site, "site_switches", return_value={"music": True, "vita": False}):
                code, output = self.run_gate()
            self.assertEqual(code, 0, output)
            self.assertNotIn("cv.pdf is older", output)

    def test_a_sitemap_names_only_this_site_s_pages_that_are_there(self):
        # T09.
        for loc, said in (("https://example.org/essays/gone/", "resolves to nothing"),
                          ("https://elsewhere.example/", "is not on https://example.org")):
            with self.subTest(loc=loc):
                self.site.write("sitemap.xml", SITEMAP.replace(
                    "<url><loc>https://example.org/</loc></url>",
                    f"<url><loc>https://example.org/essays/one/</loc></url><url><loc>{loc}</loc></url>"))
                code, output = self.run_gate()
                self.assertEqual(code, 1, output)
                self.assertIn(said, output)
                self.assertNotIn("essays/one/ resolves", output)

    def test_a_security_txt_names_a_contact_and_has_not_expired(self):
        # O14. None at all is fine: not every site has one.
        def security(contact, days):
            when = (datetime.datetime.now(datetime.timezone.utc) + datetime.timedelta(days=days))
            self.site.write(".well-known/security.txt",
                            f"# a comment: colons ignored\n{contact}Expires: {when:%Y-%m-%dT%H:%M:%SZ}\n")
            return self.run_gate()
        code, output = security("Contact: mailto:security@example.org\n", 300)
        self.assertEqual(code, 0, output)
        self.assertNotIn("security.txt", output)
        code, output = security("Contact: mailto:security@example.org\n", 20)
        self.assertEqual(code, 0, output)
        self.assertIn("security.txt expires", output)
        code, output = security("Contact: mailto:security@example.org\n", -1)
        self.assertEqual(code, 1, output)
        self.assertIn("security.txt expired", output)
        code, output = security("", 300)
        self.assertEqual(code, 1, output)
        self.assertIn("names no Contact", output)

    def test_the_semantic_index_has_a_vector_per_entry(self):
        # T09.
        self.site.write("data/semantic-meta.json", '[{"url": "/"}, {"url": "/essays/one/"}]')
        (self.root / "data/semantic-index.bin").write_bytes(b"\0" * (384 * 2 * 2))
        code, output = self.run_gate()
        self.assertEqual(code, 0, output)
        (self.root / "data/semantic-index.bin").write_bytes(b"\0" * (384 * 2 * 3))
        code, output = self.run_gate()
        self.assertEqual(code, 1, output)
        self.assertIn("holds 3 vectors for 2 entries", output)
        (self.root / "data/semantic-meta.json").unlink()
        code, output = self.run_gate()
        self.assertEqual(code, 1, output)
        self.assertIn("not both there", output)

    def test_malformed_sitemap_fails(self):
        self.site.write("sitemap.xml", "<urlset><url>")
        code, output = self.run_gate()
        self.assertEqual(code, 1)
        self.assertIn("sitemap.xml is not well-formed", output)

    def test_offset_timezone_updated_is_accepted(self):
        self.site.write("feed.xml", FEED.replace(
            "2026-09-05T00:00:00Z", "2026-09-05T00:00:00+02:00"
        ))
        code, output = self.run_gate()
        self.assertEqual(code, 0, output)

    # -- 404 ---------------------------------------------------------------

    def test_missing_404_fails_by_default(self):
        os.unlink(self.root / "404.html")
        code, output = self.run_gate()
        self.assertEqual(code, 1)
        self.assertIn("404.html is missing", output)

    def test_missing_404_is_a_warning_with_flag(self):
        os.unlink(self.root / "404.html")
        code, output = self.run_gate("--allow-missing-404")
        self.assertEqual(code, 0, output)
        self.assertIn("WARNINGS", output)
        self.assertIn("404.html is missing", output)

    # -- duplicate ids (warning only) --------------------------------------

    def test_duplicate_ids_warn_but_do_not_fail(self):
        self.site.write(
            "build/index.html",
            '<html><body><div id="content"><main id="content">x</main>'
            "</div></body></html>",
        )
        code, output = self.run_gate()
        self.assertEqual(code, 0, output)
        self.assertIn("duplicate-ids", output)
        self.assertIn("content", output)

    # -- webp --------------------------------------------------------------

    def test_zero_webp_warns_by_default(self):
        os.unlink(self.root / "images" / "a.webp")
        code, output = self.run_gate()
        self.assertEqual(code, 0, output)
        self.assertIn("missing .webp companion", output)

    def test_zero_webp_fails_with_require_webp(self):
        os.unlink(self.root / "images" / "a.webp")
        code, output = self.run_gate("--require-webp")
        self.assertEqual(code, 1)
        self.assertIn("missing .webp companion", output)

    def test_a_webp_that_is_no_jpegs_companion_does_not_count(self):
        # A score thumbnail is WebP but no photograph's companion; counting
        # it hid the missing pipeline (2026-10-03).
        os.unlink(self.root / "images" / "a.webp")
        self.site.write("music/piece/scores/thumb.webp", "webp-bytes")
        code, output = self.run_gate()
        self.assertEqual(code, 0, output)
        self.assertIn("missing .webp companion", output)

    def test_no_jpegs_means_no_webp_complaint(self):
        os.unlink(self.root / "images" / "a.webp")
        os.unlink(self.root / "images" / "a.jpg")
        self.site.write("index.html", "<html><body><p>text</p></body></html>")
        code, output = self.run_gate()
        self.assertEqual(code, 0, output)
        self.assertNotIn("missing .webp companion", output)

    def test_a_converted_thumbnail_does_not_hide_a_missing_full_size_webp(self):
        # Pillow can produce variant WebPs even when cwebp is absent.
        # The production gate must still catch the unconverted originals.
        self.site.write("images/a.w480.jpg", "jpeg-bytes")
        self.site.write("images/a.w480.webp", "webp-bytes")
        os.unlink(self.root / "images" / "a.webp")
        code, output = self.run_gate("--require-webp")
        self.assertEqual(code, 1, output)
        self.assertIn("images/a.jpg", output)

    def test_a_png_without_webp_fails_even_when_all_jpegs_have_companions(self):
        self.site.write("images/figure.png", "png-bytes")
        code, output = self.run_gate("--require-webp")
        self.assertEqual(code, 1, output)
        self.assertIn("images/figure.png", output)

    def test_partial_webp_coverage_only_warns_for_an_ordinary_build(self):
        self.site.write("images/missing.jpg", "jpeg-bytes")
        code, output = self.run_gate()
        self.assertEqual(code, 0, output)
        self.assertIn("images/missing.jpg", output)

    # -- vendored subtrees are not first-party ------------------------------

    def test_vendored_pdfjs_is_not_scanned(self):
        self.site.write(
            "pdfjs/web/viewer.html",
            '<html><body><img src="images/toolbarButton.png" alt="">'
            '<div id="viewer"></div><div id="viewer"></div></body></html>',
        )
        code, output = self.run_gate()
        self.assertEqual(code, 0, output)

    def test_archive_snapshot_is_not_scanned(self):
        self.site.write(
            "archive/x/snapshot.html",
            '<html><body><img src="/gone-upstream.png" alt=""></body></html>',
        )
        code, output = self.run_gate()
        self.assertEqual(code, 0, output)


if __name__ == "__main__":
    unittest.main()
