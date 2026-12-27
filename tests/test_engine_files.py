"""The engine's files inside a site's build (build/EngineFiles.hs).

A site is built from its own directory with the engine at engine/. Each
engine file stands in for the path it has without that prefix, and a site
file at that path overrides it: templates by alias, static files by route,
raw reads through one resolver. These probes run the real rules over a
scratch site.
"""
import os
from pathlib import Path
import re
import shutil
import struct
import subprocess
import tempfile
import unittest

from tests._helpers import (CABAL_PROJECT, ENGINE, SITE_ROOT, engine_path, record_derived, requires_cabal,
                            script_env, site_binary)

PROBE = '''{-# LANGUAGE OverloadedStrings #-}
import Control.Monad (forM_, (>=>))
import EngineFiles
import Compilers (essayCompiler, photographyCompiler)
import Config (configRules)
import Themes (Themes (..))
import Hakyll
import System.Environment (getArgs, lookupEnv)

main :: IO ()
main = getArgs >>= \\args -> case args of
    "resolve" : paths -> mapM_ (resolveFile >=> putStrLn) paths
    "existing" : paths -> mapM_ (existingFile >=> print) paths
    "files" : dirs -> mapM_ (filesIn >=> mapM_ putStrLn) dirs
    "imports" : sheets -> mapM_ (print . hasImport) sheets
    _ -> lookupEnv "PROBE_OFF" >>= \\off -> lookupEnv "PROBE_ENGINE" >>= \\engine ->
         let sources = maybe "probe" id engine in
         discardStaleCache sources "_cache" >> hakyll (preprocess (recordCache sources "_cache") >> do
        twins <- engineTwins
        staticRules twins [] (`notElem` maybe [] words off) (Themes [] "" Nothing)
        templateRules twins
        configRules
        dims <- makePatternDependency (staticImageDimensions .&&. hasNoVersion)
        rulesExtraDependencies [dims] $ match "content/essays/*.md" $ do
            route $ setExtension "html"
            compile essayCompiler
        match "content/photography/*.md" $ do
            route $ setExtension "html"
            compile photographyCompiler
        forM_ ["plain.html", "shadowed.html"] $ \\name ->
            create [fromFilePath name] $ do
                route idRoute
                compile $ makeItem ("" :: String)
                    >>= loadAndApplyTemplate (fromFilePath ("templates/" ++ name)) defaultContext
        create ["stamped.html"] $ do
            route idRoute
            compile $ makeItem ("$assets$" :: String) >>= applyAsTemplate assetsField
        -- A second, versioned rule over the site's static files, as Site.hs
        -- has for the source-preview corpus.
        match "static/**" $ version "source-preview" $ do
            route $ customRoute (("source/" ++) . toFilePath)
            compile copyFileCompiler)
'''


@requires_cabal
class EngineFilesTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        tmp = tempfile.TemporaryDirectory(prefix="engine-files-probe-")
        cls.addClassCleanup(tmp.cleanup)
        build = Path(tmp.name)
        (build / "Probe.hs").write_text(PROBE)
        cls.binary = build / "probe"
        done = subprocess.run(["cabal", "exec", "--", "ghc", "-v0", f"-i{engine_path('build')}",
                               "-outputdir", str(build), str(build / "Probe.hs"),
                               "-o", str(cls.binary)], cwd=CABAL_PROJECT, env=script_env(),
                              capture_output=True, text=True, timeout=180)
        if done.returncode:
            raise AssertionError(done.stderr)

    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="engine-files-")
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)
        # The probe renders a page through each.
        self.write("engine/templates/plain.html", "engine plain")
        self.write("engine/templates/shadowed.html", "engine shadowed")

    def write(self, rel, text, mtime=None):
        path = self.root / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text)
        if mtime is not None:
            os.utime(path, (mtime, mtime))
        return path

    def run_probe(self, *args, **env):
        done = subprocess.run([str(self.binary), *args], cwd=self.root, env=script_env(**env),
                              capture_output=True, text=True, timeout=60)
        self.assertEqual(done.returncode, 0, done.stdout + done.stderr)
        return done.stdout

    def built(self, rel):
        return (self.root / "_site" / rel).read_text()

    def versions(self):
        return {p.name for p in (self.root / "_site/assets").iterdir()}

    def version(self):
        """The version the build's pages name; its files are under it."""
        stamped = self.built("stamped.html")
        self.assertTrue(stamped.startswith("/assets/"), stamped)
        return stamped.removeprefix("/assets/")

    def asset(self, rel):
        return self.built(f"assets/{self.version()}/{rel}")

    def test_engine_templates_answer_to_their_site_names_and_site_templates_win(self):
        self.write("engine/templates/plain.html",
                   '<!-- an editor\'s note -->engine plain, $partial("templates/partials/p.html")$')
        self.write("engine/templates/partials/p.html", "engine partial")
        self.write("templates/shadowed.html", 'site shadowed, $partial("templates/partials/p.html")$')
        self.run_probe("build")
        self.assertEqual(self.built("plain.html"), "engine plain, engine partial")
        self.assertEqual(self.built("shadowed.html"), "site shadowed, engine partial")
        # A site partial reaches the engine's templates that include it.
        self.write("templates/partials/p.html", "site partial")
        self.run_probe("build")
        self.assertEqual(self.built("plain.html"), "engine plain, site partial")
        self.assertEqual(self.built("shadowed.html"), "site shadowed, site partial")

    def test_template_edits_and_new_overrides_rebuild_without_a_clean(self):
        self.run_probe("build")
        stamp = (self.root / "engine/templates/plain.html").stat().st_mtime
        self.write("engine/templates/plain.html", "engine plain, edited", stamp + 2)
        self.run_probe("build")
        self.assertEqual(self.built("plain.html"), "engine plain, edited")
        # An override older than the engine's file still wins: it is a new
        # identifier, so it is out of date whatever its mtime.
        self.write("templates/plain.html", "site plain", stamp - 100)
        self.run_probe("build")
        self.assertEqual(self.built("plain.html"), "site plain")
        # Removing it brings back an alias whose stored body is the site's
        # and whose dependencies have not changed, so it needs the clean
        # build that tools/build-freshness.sh forces when the overrides
        # change (tests/test_build_freshness.py).
        (self.root / "templates/plain.html").unlink()
        self.run_probe("clean")
        self.run_probe("build")
        self.assertEqual(self.built("plain.html"), "engine plain, edited")

    def test_engine_static_files_are_served_as_the_site_s_and_site_files_win(self):
        self.write("engine/static/css/base.css", "a {\n  color: red;\n}\n")
        self.write("engine/static/js/engine.js", "engine();\n")
        self.write("engine/static/js/shared.js", "engine();\n")
        self.write("static/js/shared.js", "site();\n")
        self.write("engine/static/images/a.png.dims.yaml", "width: 1\n")
        self.write("static/css/site.css", "b { color: blue; }\n")
        self.run_probe("build")
        self.assertEqual(self.asset("css/base.css"), "a{color:red}")
        self.assertEqual(self.asset("css/site.css"), "b{color:blue}")
        self.assertEqual(self.asset("js/engine.js"), "engine();\n")
        self.assertEqual(self.asset("js/shared.js"), "site();\n")
        self.assertFalse((self.root / "_site/images/a.png.dims.yaml").exists())
        self.assertFalse((self.root / "_site/engine").exists())
        # First-party JS and CSS are only under their version.
        self.assertFalse((self.root / "_site/js").exists())
        self.assertFalse((self.root / "_site/css").exists())

    def test_css_compression_preserves_layers_and_nested_media(self):
        self.write("engine/static/css/tokens.css", """
            @layer engine, site;
            @layer engine { @media (min-width: 1px) { #content p { color: red; } } }
        """)
        self.write("static/css/theme.css", "@layer site { p { color: blue; } }")
        self.run_probe("build")
        self.assertEqual(self.asset("css/tokens.css"),
                         "@layer engine,site;@layer engine{@media (min-width:1px){#content p{color:red}}}")
        self.assertEqual(self.asset("css/theme.css"), "@layer site{p{color:blue}}")

    def test_a_bundled_stylesheet_may_not_import(self):
        # In a bundle an @import no longer comes first, and browsers drop it
        # with the rules it brings: the build refuses one, naming the file.
        # Text that only names an @import, in a string or a comment, is not
        # one.
        self.write("engine/static/css/tokens.css", "@layer engine, site;")
        self.write("static/css/theme.css", '/* @import */ @layer site { p::after { content: "@import"; } }')
        self.run_probe("build")
        self.assertIn('content:"@import"', self.asset("css/core.css"))
        for spelling in ('@IMPORT url("/css/extra.css") layer(site);',
                         '@\\69mport url("/palette.css") layer(site);'):
            with self.subTest(spelling=spelling):
                self.write("static/css/theme.css", spelling + "\n@layer site { p { color: blue; } }")
                done = subprocess.run([str(self.binary), "build"], cwd=self.root, env=script_env(),
                                      capture_output=True, text=True, timeout=60)
                self.assertNotEqual(done.returncode, 0, done.stdout)
                self.assertIn("static/css/theme.css: @import in a stylesheet bundled into core.css",
                              done.stdout + done.stderr)

    def test_an_import_is_found_as_css_reads_it(self):
        # Each sheet below is one that Chromium and Firefox, given it alone,
        # do or do not import from; a sheet the guard misses is an import a
        # bundle silently drops. An @import is found however its name is
        # spelled, and not in a comment, a string or a url(): so what starts
        # and ends those must be read as CSS reads it.
        imports = [
            '@\\69mport url("/palette.css") layer(site);',       # escapes in the name
            '@\\49 MPORT url(i.css);',
            '@i\\m\\p\\o\\r\\t url(i.css);',
            '@\\000069mport url(i.css);',
            '@\\69\r\nmport url(i.css);',                    # CRLF is one space
            '@\\69\fmport url(i.css);',
            '@layer a\\"b; @import url(i.css); /* " */',      # an escaped quote opens no string
            '@x url(/*); @import url(i.css); /* */',           # nor does /* open a comment in a url()
            "@x url(a'b); @import url(i.css); /* ' */",        # nor a quote
            '@x \\75rl(/*); @import url(i.css); /* */',        # url( spelled with an escape
            '@x <!--url(/*); @import url(i.css); /* */',
            '@x "\\41\n"; @import url(i.css); "',              # an escape takes the line break
            '@x "a\n; @import url(i.css); "',                  # an unclosed string ends at the line
            '@x url( "a)/*"); @import url(i.css); /* */',      # a quoted url() is a function
        ]
        others = [
            '/* @import */', 'p::after { content: "@import"; }', "@x url(@import);",
            "\\@import url(i.css);", "@importx url(i.css);", "@-import url(i.css);",
            "@/**/import url(i.css);",
            '@x #url(/*); @import url(i.css); /* */',          # a hash, not a url(
            '@x 1url(/*); @import url(i.css); /* */',          # a unit, not a url(
        ]
        found = self.run_probe("imports", *imports, *others).split()
        for sheet, answer in zip(imports + others, found):
            with self.subTest(sheet=sheet):
                self.assertEqual(answer, "True" if sheet in imports else "False")
        self.assertEqual(len(found), len(imports) + len(others))

    def test_the_version_follows_the_files_and_every_file_and_page_follow_it(self):
        self.write("engine/static/css/base.css", "a {\n  color: red;\n}\n", mtime=1000)
        self.write("engine/static/js/engine.js", "one();\n", mtime=1000)
        self.write("engine/static/css/seasons/dusk.css", "b {\n  color: blue;\n}\n", mtime=1000)
        self.write("engine/static/images/a.txt", "one", mtime=1000)
        self.run_probe("build")
        first = self.version()
        self.assertEqual(self.versions(), {first})
        self.assertRegex(first, r"^[0-9a-f]{12}$")
        # A file of another kind, and no change at all, leave it.
        self.write("engine/static/images/a.txt", "two", mtime=2000)
        self.run_probe("build")
        self.assertEqual(self.version(), first)
        # An edit moves every file, not only that one, and the page with them;
        # what is left of the old version is untouched here (engine.mk prunes).
        self.write("engine/static/js/engine.js", "two();\n", mtime=3000)
        self.run_probe("build")
        second = self.version()
        self.assertEqual(self.versions(), {first, second})
        self.assertEqual(self.asset("js/engine.js"), "two();\n")
        self.assertEqual(self.asset("css/base.css"), "a{color:red}")
        # Below the top directory a stylesheet is compressed too: modules/
        # holds most of the engine's, and a bundle is made of them as built.
        self.assertEqual(self.asset("css/seasons/dusk.css"), "b{color:blue}")
        self.assertEqual(self.built(f"assets/{first}/js/engine.js"), "one();\n")
        # A site's own file counts, and an override of an engine file.
        self.write("static/css/site.css", "c{}", mtime=4000)
        self.run_probe("build")
        third = self.version()
        self.assertNotIn(third, (first, second))
        self.assertEqual(self.asset("css/site.css"), "c{}")
        self.write("static/js/engine.js", "site();\n", mtime=5000)
        self.run_probe("build")
        fourth = self.version()
        self.assertNotIn(fourth, (first, second, third))
        self.assertEqual(self.asset("js/engine.js"), "site();\n")
        # So does a file's going, and its coming back restores the version.
        (self.root / "static/css/site.css").unlink()
        self.run_probe("build")
        fifth = self.version()
        self.assertNotIn(fifth, (first, second, third, fourth))
        self.assertFalse((self.root / f"_site/assets/{fifth}/css/site.css").exists())
        self.write("static/css/site.css", "c{}", mtime=6000)
        self.run_probe("build")
        self.assertEqual(self.version(), fourth)

    def test_a_build_with_nothing_changed_recompiles_nothing(self):
        # The version's pattern dependency is matched again, on every build,
        # against every identifier the rules claim, versions included: a site
        # file also compiled in a version (the source-preview corpus) put it
        # out of date on every build, and every page with it.
        self.write("engine/static/css/base.css", "a { color: red; }\n")
        self.write("engine/static/js/engine.js", "engine();\n")
        self.write("static/css/site.css", "b { color: blue; }\n")
        self.write("static/js/site.js", "site();\n")
        self.run_probe("build")
        self.assertEqual(self.built("source/static/css/site.css"), "b { color: blue; }\n")
        first = self.version()
        log = self.run_probe("build")
        self.assertNotIn("updated", log)
        # A change still reaches the version, and the pages with it.
        self.write("static/css/site.css", "b { color: green; }\n",
                   (self.root / "static/css/site.css").stat().st_mtime + 2)
        log = self.run_probe("build")
        self.assertIn("updated stamped.html", log)
        self.assertNotEqual(self.version(), first)

    def test_an_engine_file_s_coming_and_going_moves_the_version(self):
        # The engine's half of the version's dependency must match files the
        # engine gains after the build that recorded it: once nothing changed
        # recompiled nothing, a new engine script was published under a new
        # version that no page named, and the prune could remove it.
        self.write("engine/static/css/base.css", "a { color: red; }\n")
        self.write("engine/static/js/engine.js", "engine();\n")
        self.write("static/css/site.css", "b { color: blue; }\n")
        self.run_probe("build")
        first = self.version()
        self.write("engine/static/js/new-file.js", "fresh();\n")
        self.run_probe("build")
        second = self.version()
        self.assertNotEqual(second, first)
        self.assertEqual(self.asset("js/new-file.js"), "fresh();\n")
        self.assertEqual(self.asset("css/base.css"), "a{color:red}")
        self.assertNotIn("updated", self.run_probe("build"))
        # A site file that comes to shadow an engine file, and its going.
        self.write("static/js/new-file.js", "shadow();\n")
        self.run_probe("build")
        third = self.version()
        self.assertNotIn(third, (first, second))
        self.assertEqual(self.asset("js/new-file.js"), "shadow();\n")
        self.assertNotIn("updated", self.run_probe("build"))
        (self.root / "static/js/new-file.js").unlink()
        self.run_probe("build")
        self.assertEqual(self.version(), second)
        self.assertEqual(self.asset("js/new-file.js"), "fresh();\n")
        # And the engine file's going.
        (self.root / "engine/static/js/new-file.js").unlink()
        self.run_probe("build")
        self.assertEqual(self.version(), first)
        self.assertFalse((self.root / f"_site/assets/{first}/js/new-file.js").exists())
        self.assertNotIn("updated", self.run_probe("build"))

    def test_a_version_moved_by_the_plan_alone_publishes_every_file_under_it(self):
        # Hakyll writes an item only when it compiles it, and a new route does
        # not make one out of date. The version also names the bundle plan,
        # which follows the switches (and the engine's code): a version moved
        # by the plan alone, no file changed, published only what happened to
        # recompile under it, and every page named it.
        self.write("engine/static/css/tokens.css", "a { color: red; }\n")
        self.write("engine/static/js/engine.js", "engine();\n")
        self.write("static/css/site.css", "b { color: blue; }\n")
        self.run_probe("build")
        first = self.version()
        self.assertIn("b{color:blue}", self.asset("css/score.css"))
        self.run_probe("build", PROBE_OFF="music")
        second = self.version()
        self.assertNotEqual(second, first)
        for rel in ("css/tokens.css", "css/site.css", "js/engine.js"):
            self.assertTrue((self.root / f"_site/assets/{second}/{rel}").exists(), rel)
        self.assertIn("a{color:red}", self.asset("css/core.css"))
        self.assertIn("b{color:blue}", self.asset("css/core.css"))
        self.assertFalse((self.root / f"_site/assets/{second}/css/score.css").exists())
        self.assertNotIn("updated", self.run_probe("build", PROBE_OFF="music"))
        # And back: the first version, its files written again.
        shutil.rmtree(self.root / f"_site/assets/{first}")
        self.run_probe("build")
        self.assertEqual(self.version(), first)
        self.assertIn("b{color:blue}", self.asset("css/score.css"))
        self.assertEqual(self.asset("js/engine.js"), "engine();\n")

    def test_a_cache_other_engine_sources_wrote_is_rebuilt_from_scratch(self):
        # Hakyll holds a cached item to the dependencies it was compiled
        # with, under the rules of the engine compiling it. After the
        # version's tag arrived, a cache from the engine before it kept its
        # files, and switching music off then gave the pages a version whose
        # files were never written; make watch builds on that cache (review,
        # 2026-11-25). So a cache from other sources compiles everything anew.
        self.write("engine/static/css/tokens.css", "a { color: red; }\n")
        self.write("engine/static/js/engine.js", "engine();\n")
        self.write("static/css/site.css", "b { color: blue; }\n")
        record = self.root / "_cache/engine-sources"
        self.run_probe("build", PROBE_ENGINE="earlier")
        self.assertEqual(record.read_text(), "earlier\n")
        self.assertNotIn("updated", self.run_probe("build", PROBE_ENGINE="earlier"))
        for setup in ("other sources", "no record"):
            with self.subTest(setup=setup):
                if setup == "no record":
                    record.unlink()
                log = self.run_probe("build", PROBE_ENGINE="later")
                for item in ("stamped.html", "plain.html", "css-bundle/core", "engine/static/js/engine.js"):
                    self.assertIn(f"updated {item}\n", log)
                self.assertEqual(record.read_text(), "later\n")
                self.assertNotIn("updated", self.run_probe("build", PROBE_ENGINE="later"))
        # A cache that is gone, as after `site clean`, has nothing to remove.
        shutil.rmtree(self.root / "_cache")
        self.run_probe("build", PROBE_ENGINE="later")
        self.assertEqual(record.read_text(), "later\n")

    def test_template_migration_cleans_then_engine_edits_rebuild(self):
        # Exercise the real freshness decision and alias rules together.
        from tests.test_build_freshness import BuildFreshnessTestCase
        fixture = BuildFreshnessTestCase()
        fixture.binary = site_binary()
        self.addCleanup(fixture.doCleanups)
        fixture.setUp()
        self.root = fixture.root
        # The probe has no need for the helper's dummy essay or minimal config.
        (self.root / "content/essays/one.md").unlink()
        shutil.copy2(SITE_ROOT / "site.yaml", self.root / "site.yaml")
        self.write("templates/plain.html", "before move")
        self.write("templates/shadowed.html", "unchanged")
        fixture.git("add", "content", "site.yaml", "templates")
        fixture.git("commit", "-q", "-m", "probe inputs")
        self.run_probe("build")
        fixture.run_script("stamp")
        (self.root / "engine/templates").mkdir(parents=True)
        (self.root / "templates/plain.html").rename(self.root / "engine/templates/plain.html")
        # Committed, as a migration is: an uncommitted deletion under a
        # source-preview directory (templates/ in the site's site.yaml) asks
        # for a clean build at every check until it is (audit 2026-12-08, D02).
        fixture.git("add", "-A", "templates", "engine/templates")
        fixture.git("commit", "-q", "-m", "templates move to the engine")
        self.assertIn("build rules changed", fixture.check())
        self.assertTrue(fixture.cleaned())
        self.run_probe("clean")
        self.run_probe("build")
        fixture.run_script("stamp")
        (self.root / "CLEANED").unlink()
        self.assertEqual(self.built("plain.html"), "before move")
        stamp = (self.root / "engine/templates/plain.html").stat().st_mtime
        self.write("engine/templates/plain.html", "after engine edit", stamp + 2)
        self.assertIn("incremental build OK", fixture.check())
        self.run_probe("build")
        self.assertEqual(self.built("plain.html"), "after engine edit")

    def image_pages(self):
        shutil.copy2(SITE_ROOT / "site.yaml", self.root / "site.yaml")
        # Its switches resolve over the engine's registry, where a site has it.
        (self.root / "engine").mkdir(exist_ok=True)
        (self.root / "engine/switches.yaml").symlink_to(engine_path("switches.yaml"))
        pages = ("content/essays/image.md", "content/photography/image.md")
        for page in pages:
            self.write(page, "![Standalone](/images/probe.jpg)\n\n"
                       "Inline ![inline](/images/probe.jpg) image.\n\n"
                       "![Local](local.jpg)\n")
            self.write(str(Path(page).parent / "local.jpg.dims.yaml"), "width: 33\nheight: 22\n")
        self.write("static/images/probe.jpg", "image fixture")
        self.write("static/images/probe.webp", "webp fixture")
        # The converter's, by its record: a page shows an image with a
        # companion only on that.
        record_derived(self.root, {"static/images/probe.webp": "static/images/probe.jpg"})
        self.write("static/images/probe.jpg.dims.yaml", "width: 640\nheight: 480\n")
        return [str(Path(page).with_suffix(".html")) for page in pages]

    def test_image_rendering_survives_move_and_site_sidecars_win(self):
        pages = self.image_pages()
        self.run_probe("build")
        before = [self.built(page) for page in pages]
        for html in before:
            self.assertEqual(html.count('<picture>'), 2)
            self.assertEqual(html.count('width="640"'), 2)
            self.assertIn('width="33"', html)
        # The images move into the engine, and their record with them.
        (self.root / "static").rename(self.root / "engine/static")
        (self.root / "data").rename(self.root / "engine/data")
        self.run_probe("clean")
        self.run_probe("build")
        self.assertEqual([self.built(page) for page in pages], before)
        self.write("static/images/probe.jpg.dims.yaml", "width: 320\nheight: 240\n")
        self.run_probe("build")
        for page in pages:
            self.assertEqual(self.built(page).count('width="320"'), 2)
        # Shadowed engine sidecars must not make the dependency pattern
        # disagree with Hakyll's claimed identifiers on every build.
        log = self.run_probe("build")
        for page in pages:
            self.assertNotIn("updated " + str(Path(page).with_suffix(".md")), log)

    def test_engine_sidecar_edits_rebuild_essay_and_photo(self):
        pages = self.image_pages()
        (self.root / "static").rename(self.root / "engine/static")
        (self.root / "data").rename(self.root / "engine/data")
        self.run_probe("build")
        sidecar = self.root / "engine/static/images/probe.jpg.dims.yaml"
        self.write(str(sidecar.relative_to(self.root)), "width: 800\nheight: 600\n",
                   sidecar.stat().st_mtime + 2)
        self.run_probe("build")
        for page in pages:
            self.assertEqual(self.built(page).count('width="800"'), 2)

    def test_a_companion_and_a_sidecar_are_those_of_the_image_that_is_served(self):
        shutil.copy2(SITE_ROOT / "site.yaml", self.root / "site.yaml")
        (self.root / "engine").mkdir(exist_ok=True)
        (self.root / "engine/switches.yaml").symlink_to(engine_path("switches.yaml"))
        self.write("content/essays/image.md", "\n\n".join(
            f"![{name}](/images/{name})"
            for name in ("brand.png", "mark.jpg", "plain.png", "ours.png", "theirs.png", "hand.gif")))
        engine, site = "engine/static/images/", "static/images/"
        # The site's brand.png over the engine's, which alone has a
        # companion and a sidecar: they are the engine's picture's.
        self.write(engine + "brand.png", "engine image")
        self.write(engine + "brand.webp", "engine companion")
        self.write(engine + "brand.png.dims.yaml", "width: 16\nheight: 16\n")
        self.write(site + "brand.png", "site image")
        # The engine's mark.jpg with its companion, and a mark.webp the
        # site serves at the companion's address (left by a mark.png since
        # renamed, say).
        self.write(engine + "mark.jpg", "engine image")
        self.write(engine + "mark.webp", "engine companion")
        self.write(site + "mark.webp", "another image's")
        # An engine image alone, and a site image alone, each with both.
        for tree, name in ((engine, "plain.png"), (site, "ours.png")):
            self.write(tree + name, "image")
            self.write(tree + name.replace(".png", ".webp"), "companion")
            self.write(tree + name + ".dims.yaml", "width: 64\nheight: 48\n")
        # Each tree's record says which companions the converter made
        # there, and from which image.
        record_derived(self.root / "engine", {"static/images/brand.webp": "static/images/brand.png",
                                              "static/images/mark.webp": "static/images/mark.jpg",
                                              "static/images/plain.webp": "static/images/plain.png"})
        record_derived(self.root, {"static/images/ours.webp": "static/images/ours.png"})
        # A WebP that only has an image's name is another picture: one no
        # record names, and one the record names with other bytes (changed
        # since). One its author declared is the image's.
        self.write(site + "theirs.png", "image")
        self.write(site + "theirs.webp", "an author's own picture")
        self.write(site + "hand.gif", "image")
        self.write(site + "hand.webp", "made by hand")
        self.write("data/companions.json", '{"static/images/hand.webp": "static/images/hand.gif"}')
        self.run_probe("build")
        html = self.built("content/essays/image.html")

        def shown(name):
            return re.search(rf'(<picture>(?:(?!</picture>).)*)?<img[^>]*src="/images/{re.escape(name)}"[^>]*>',
                             html, re.S).group(0)

        self.assertNotIn("<picture>", shown("brand.png"))
        self.assertNotIn("width=", shown("brand.png"))
        self.assertNotIn("<picture>", shown("mark.jpg"))
        self.assertNotIn("<picture>", shown("theirs.png"))
        self.assertIn('<source srcset="/images/hand.webp" type="image/webp">', shown("hand.gif"))
        for name in ("plain.png", "ours.png"):
            self.assertIn(f'<source srcset="/images/{name.replace(".png", ".webp")}" type="image/webp">', shown(name))
            self.assertIn('width="64"', shown(name))
        # With a companion and a sidecar of its own, the site's image has both.
        self.write(site + "brand.webp", "site companion")
        self.write(site + "brand.png.dims.yaml", "width: 8\nheight: 8\n")
        record_derived(self.root, {"static/images/brand.webp": "static/images/brand.png"})
        # And the site's own companion, changed by hand since it was made,
        # is no longer the one the record names.
        self.write(site + "ours.webp", "retouched")
        self.run_probe("clean")
        self.run_probe("build")
        html = self.built("content/essays/image.html")
        self.assertIn('<source srcset="/images/brand.webp" type="image/webp">', shown("brand.png"))
        self.assertIn('width="8"', shown("brand.png"))
        self.assertNotIn("<picture>", shown("ours.png"))
        self.assertIn('width="64"', shown("ours.png"))

    def test_raw_reads_take_the_site_file_then_the_engine_s(self):
        self.write("data/both.csl", "site")
        self.write("engine/data/both.csl", "engine")
        self.write("engine/data/engine.csl", "engine")
        self.assertEqual(self.run_probe("resolve", "data/both.csl", "data/engine.csl", "data/none.csl")
                         .splitlines(), ["data/both.csl", "engine/data/engine.csl", "data/none.csl"])
        self.assertEqual(self.run_probe("existing", "data/engine.csl", "data/none.csl").splitlines(),
                         ['Just "engine/data/engine.csl"', "Nothing"])

    def test_a_directory_lists_the_site_s_and_the_engine_s_entries_once(self):
        for rel in ("build/Site.hs", "engine/build/Site.hs", "engine/build/Main.hs",
                    "engine/static/css/base.css"):
            self.write(rel, "")
        self.assertEqual(self.run_probe("files", "build", "static/css", "static/js").splitlines(),
                         ["build/Site.hs", "engine/build/Main.hs", "engine/static/css/base.css"])


@requires_cabal
class ProviderWalkTests(unittest.TestCase):
    def test_the_engine_s_demonstration_site_and_build_directories_are_not_walked(self):
        refused = ["engine/fixture-site/content/a.md", "engine/dist-newstyle/cache/plan.json",
                   "engine/fixture-site/static/x.css"]
        walked = ["engine/templates/page.html", "engine/static/css/base.css",
                  "engine/tests/test_a.py", "content/essays/a.md"]
        done = subprocess.run([str(site_binary()), "private-paths"], cwd=ENGINE,
                              input="\n".join(refused + walked) + "\n",
                              capture_output=True, text=True, check=True)
        self.assertEqual(done.stdout.splitlines(), refused)

    def test_of_dot_names_only_well_known_is_published(self):
        # RFC 8615's directory, for security.txt; a dotfile in it, or any
        # other dot name, is refused as before (audit 2026-12-08, O14).
        refused = ["static/.git/config", "static/.well-known/.env", "static/.hidden/a.txt"]
        walked = ["static/.well-known/security.txt"]
        done = subprocess.run([str(site_binary()), "private-paths"], cwd=ENGINE,
                              input="\n".join(refused + walked) + "\n",
                              capture_output=True, text=True, check=True)
        self.assertEqual(done.stdout.splitlines(), refused)



@requires_cabal
class RefreezeTests(unittest.TestCase):
    def test_a_site_s_freeze_is_the_engine_s(self):
        # cabal reads cabal.project.freeze beside the site's cabal.project;
        # the engine's, through a link, is one dependency set for every site.
        if not (SITE_ROOT / "cabal.project").is_file():
            self.skipTest("the site has no cabal.project")
        freeze = SITE_ROOT / "cabal.project.freeze"
        self.assertTrue(freeze.is_symlink(), "cabal.project.freeze is not a link")
        self.assertEqual(freeze.resolve(), (SITE_ROOT / "engine/cabal.project.freeze").resolve())

    def test_refreeze_writes_the_engine_s_freeze_and_verifies_the_build(self):
        # The engine the script runs from is not the scratch site's.
        own = engine_path("cabal.project.freeze")
        before = own.read_bytes() if own.is_file() else None
        self.addCleanup(lambda: self.assertEqual(own.read_bytes() if own.is_file() else None, before,
                                                 "refreeze wrote the engine it runs from"))
        with tempfile.TemporaryDirectory(prefix="refreeze-engine-") as tmp:
            root = Path(tmp)
            engine = root / "engine"
            engine.mkdir()
            # A real, minimal Cabal package: no network or external libraries.
            # The site's freeze is a link to the engine's, here a stale one
            # that no resolution could satisfy.
            (root / "cabal.project").write_text("packages: engine\nactive-repositories: :none\n")
            (engine / "cabal.project.freeze").write_text("constraints: any.base ==1.0\n")
            (root / "cabal.project.freeze").symlink_to("engine/cabal.project.freeze")
            (engine / "example-engine.cabal").write_text(
                "cabal-version: 3.0\nname: example-engine\nversion: 0.1.0.0\n"
                "build-type: Simple\nexecutable site\n  main-is: Main.hs\n"
                "  build-depends: base\n  default-language: Haskell2010\n")
            (engine / "Main.hs").write_text('main :: IO ()\nmain = putStrLn "built"\n')
            done = subprocess.run(["bash", str(engine_path("tools/refreeze.sh"))],
                                  cwd=root, env=script_env(), capture_output=True,
                                  text=True, timeout=120)
            self.assertEqual(done.returncode, 0, done.stdout + done.stderr)
            self.assertRegex((engine / "cabal.project.freeze").read_text(), r"any\.base ==[1-9]")
            # Nothing left beside the site's project but its link: no scratch
            # project, no backup.
            self.assertEqual(sorted(p.name for p in root.iterdir() if p.is_file()),
                             ["cabal.project", "cabal.project.freeze"])
            self.assertTrue((root / "cabal.project.freeze").is_symlink())
            self.assertEqual(sorted(p.name for p in engine.iterdir() if p.is_file()),
                             ["Main.hs", "cabal.project.freeze", "example-engine.cabal"])
            binary = subprocess.check_output(["cabal", "list-bin", "-v0", "exe:site"],
                                             cwd=root, env=script_env(), text=True).strip()
            self.assertEqual(subprocess.check_output([binary], text=True).strip(), "built")


# A root-relative image the engine's templates, styles or scripts name.
# PDF.js, Leaflet and the search model are downloaded with their own files.
IMAGE_URL = re.compile(r"""(?:["'(]|\$site-url\$)(/[\w./-]+\.(?:svg|png|ico|jpe?g|webp|gif))""")
DOWNLOADED = ("/pdfjs/", "/leaflet/", "/models/")


class EngineDefaultsTests(unittest.TestCase):
    """A site brings its own icons, logo, preview card and ornaments
    (overrides.yaml); the engine has a neutral default for each, so a site
    that brings none still builds."""

    def test_every_image_the_engine_names_is_its_own(self):
        named = set()
        for directory in ("templates", "static/css", "static/js"):
            for path in engine_path(directory).rglob("*"):
                if path.is_file():
                    named.update(url for url in IMAGE_URL.findall(path.read_text(errors="replace"))
                                 if not url.startswith(DOWNLOADED))
        # Brand icons now belong to the site's skin. The engine still
        # names its generic link icons and default identity assets.
        self.assertTrue({"/favicon.svg", "/og-image.png", "/images/link-icons/external.svg",
                         "/images/link-icons/document.svg"}.issubset(named), named)
        static = engine_path("static")
        self.assertEqual(sorted(u for u in named if not (static / u.lstrip("/")).is_file()), [])

    def test_every_link_icon_is_drawn_by_a_rule(self):
        # The icons are the engine's files; the rules that draw the brands'
        # are a site's (the fixture's site.css has the set). Four with no
        # rule anywhere, and no name from the link classifier, sat here
        # until the audit of 2026-12-24 (X-12).
        css = "".join(path.read_text() for root in ("static/css", "fixture-site/static/css")
                      for path in sorted(engine_path(root).rglob("*.css")))
        icons = sorted(path.name for path in engine_path("static/images/link-icons").glob("*.svg"))
        self.assertGreater(len(icons), 20)
        self.assertEqual([name for name in icons if f"/images/link-icons/{name}" not in css], [])

    def test_each_image_is_the_size_the_engine_declares(self):
        head = engine_path("templates/partials/head.html").read_text()
        declared = {}
        for tag in re.findall(r"<link [^>]*>", head):
            href, sizes = re.search(r'href="(/[^"]+\.png)"', tag), re.search(r'sizes="(\d+)x(\d+)"', tag)
            if href and sizes:
                declared[href[1]] = (int(sizes[1]), int(sizes[2]))
        card = re.search(r'property="og:image" content="\$site-url\$(/[^"]+)"', head)[1]
        declared[card] = tuple(int(re.search(rf'property="og:image:{side}" content="(\d+)"', head)[1])
                               for side in ("width", "height"))
        manifest = engine_path("templates/site.webmanifest").read_text()
        for src, width, height in re.findall(r'"src": "([^"]+)",\s*"sizes": "(\d+)x(\d+)"', manifest):
            declared[src] = (int(width), int(height))
        self.assertEqual(len(declared), 5)
        for url, size in declared.items():
            # The engine's default, and the site's own where it has one.
            rel = url.lstrip("/")
            images = [engine_path("static") / rel]
            if (SITE_ROOT / "static" / rel).is_file():
                images.append(SITE_ROOT / "static" / rel)
            for image in dict.fromkeys(images):
                with self.subTest(image=image):
                    header = image.read_bytes()[:24]
                    self.assertEqual(header[:8], b"\x89PNG\r\n\x1a\n")
                    self.assertEqual(struct.unpack(">II", header[16:24]), size)


if __name__ == "__main__":
    unittest.main()
