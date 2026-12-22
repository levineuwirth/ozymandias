"""The real config CLI, its consumers, and Hakyll dependency invalidation."""

import json
import os
import re
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest
from typing import Any
from xml.etree import ElementTree

import yaml

from tests import target
from tests._helpers import (CABAL_PROJECT, ENGINE, SITE_ROOT, engine_path, requires_cabal, script_env, site_binary,
                            write_site_config)


def standalone(source, route, **settings):
    page = {"source": source, "route": route, "template": "page.html", "context": "page",
            "scores": False, "dingbat": None, "flags": []}
    return page | settings


@requires_cabal
class ConfigTests(unittest.TestCase):
    config: dict[str, Any]

    @classmethod
    def setUpClass(cls):
        cls.binary = site_binary()

    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="site-config-")
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)
        self.config = write_site_config(self.root)
        # The engine's themes, light and dark, which seasons dress.
        css = self.root / "engine/static/css"
        css.mkdir(parents=True, exist_ok=True)
        (css / "tokens.css").symlink_to(engine_path("static/css/tokens.css"))
        # The fixture site's ornaments, which sections and pages may name.
        own = self.root / "static/css"
        own.mkdir(parents=True, exist_ok=True)
        (own / "site.css").symlink_to(engine_path("fixture-site/static/css/site.css"))

    def write_config(self):
        (self.root / "site.yaml").write_text(json.dumps(self.config), encoding="utf-8")

    def resolved(self) -> dict:
        """The config as `site config` gives it back: its switches resolved
        over the registry, as tools/sitelib.py resolves them."""
        return dict(self.config, switches=target.switches(self.config))

    def run_site(self, *args):
        return subprocess.run([str(self.binary), *args], cwd=self.root, env=script_env(),
                              capture_output=True, text=True, timeout=120)

    def test_the_switches_tests_read_are_the_generator_s(self):
        # tests/target.py reads the site's switches from site.yaml itself,
        # so that CI, which has no generator, can: they must be what the
        # generator makes of the same file.
        resolved = json.loads(subprocess.check_output([str(self.binary), "config"],
                                                      cwd=SITE_ROOT, env=script_env(), text=True))
        self.assertEqual(target.switches(), resolved.get("switches", {}))

    def test_config_json_uses_this_sites_identity(self):
        done = self.run_site("config")
        self.assertEqual(done.returncode, 0, done.stderr)
        self.assertEqual(json.loads(done.stdout), self.resolved())
        self.assertFalse((self.root / "_cache").exists())
        self.assertFalse((self.root / "data").exists())

    def test_make_values_preserve_literal_metacharacters(self):
        # A make include must not expand dollars, lose text after '#', or
        # consume its terminator when a value ends in a backslash.
        self.config["title"] = "Élodie # $5 $(error expanded) \\"
        self.write_config()
        done = self.run_site("config", "--make")
        self.assertEqual(done.returncode, 0, done.stderr)
        (self.root / "config.mk").write_text(done.stdout)
        (self.root / "Makefile").write_text(
            "include config.mk\n"
            "$(file >title.txt,$(SITE_TITLE))\n"
            "$(file >config.json,$(SITE_CONFIG_JSON))\n"
            "all:;@:\n")
        made = subprocess.run(["make", "--no-print-directory"], cwd=self.root,
                              capture_output=True, text=True)
        self.assertEqual(made.returncode, 0, made.stderr)
        self.assertEqual((self.root / "title.txt").read_text(), self.config["title"] + "\n")
        self.assertEqual(json.loads((self.root / "config.json").read_text()), self.resolved())

    def test_a_switch_is_set_true_or_false_and_must_be_the_registry_s(self):
        for switches, message in (({"no-such-switch": True}, "switches: not in engine/switches.yaml: no-such-switch"),
                                  ({"archive": "yes"}, "switches")):
            with self.subTest(switches=switches):
                self.config["switches"] = switches
                self.write_config()
                done = self.run_site("config")
                self.assertNotEqual(done.returncode, 0)
                self.assertIn(message, done.stderr)
        self.config["switches"] = {"archive": True}
        self.write_config()
        self.assertEqual(json.loads(self.run_site("config").stdout)["switches"]["archive"], True)

    def test_the_tools_read_each_spelling_of_a_switch_as_the_generator_does(self):
        # The generator reads YAML 1.1 booleans (Data.Yaml), PyYAML fewer;
        # tools/sitelib.py must make the same of each, or both refuse it.
        head = yaml.safe_dump(self.config)
        for spelling in ("true", "True", "TRUE", "false", "False", "yes", "Yes", "no", "No",
                         "on", "ON", "off", "Off", "y", "Y", "n", "N", "1", "0", "~", "'true'"):
            with self.subTest(spelling=spelling):
                text = f"{head}switches:\n  archive: {spelling}\n"
                (self.root / "site.yaml").write_text(text, encoding="utf-8")
                done = self.run_site("config")
                generator = json.loads(done.stdout)["switches"]["archive"] if done.returncode == 0 else "refused"
                try:
                    tools = target.switches(yaml.safe_load(text))["archive"]
                except ValueError:
                    tools = "refused"
                self.assertEqual(tools, generator)

    def test_a_switch_on_without_what_it_needs_is_refused(self):
        registry = self.root / "engine" / "switches.yaml"
        registry.unlink()
        entry = "{kind: capability, default: false, about: x"
        registry.write_text(f"a: {entry}}}\nb: {entry}}}\nc: {entry}, needs: [a]}}\n"
                            f"d: {entry}, needs-any: [a, b]}}\n")
        # No switch here owns music's or photography's section, so the site
        # lists them.
        self.config["sections"] = self.config["sections"] + [
            {"dir": "music", "kind": "Composition", "dingbat": None},
            {"dir": "photography", "kind": "Photo", "dingbat": None}]
        for switches, refusal in (({"c": True}, "switches: c needs a"),
                                  ({"d": True}, "switches: d needs one of a, b"),
                                  ({"a": True, "c": True, "d": True}, None),
                                  ({"b": True, "d": True}, None)):
            with self.subTest(switches=switches):
                self.config["switches"] = switches
                self.write_config()
                done = self.run_site("config")
                if refusal is None:
                    self.assertEqual(done.returncode, 0, done.stderr)
                else:
                    self.assertNotEqual(done.returncode, 0)
                    self.assertIn(refusal, done.stderr)

    def test_a_malformed_registry_is_refused(self):
        registry = self.root / "engine" / "switches.yaml"
        registry.unlink()
        for text, message in (("a: {kind: capability, default: false, about: x, needs: [z]}\n",
                               "engine/switches.yaml: no such switch: a needs z"),
                              ("a: {kind: widget, default: false, about: x}\n", "kind"),
                              ("a: {kind: capability, default: false}\n", "about"),
                              ("a: {kind: capability, default: false, about: x, colour: red}\n", "colour"),
                              ("a: {kind: capability, default: false, about: x, section: notes}\n",
                               "a switch's section is one the engine routes, not notes"),
                              ("a: {kind: capability, default: false, about: x, assets: [../site.yaml]}\n",
                               "a switch's assets are paths under static/, not ../site.yaml"),
                              ("a: {kind: capability, default: false, about: x, contexts: [cv]}\n",
                               "a switch's contexts are standalone-page contexts, not cv"),
                              ("a: {kind: capability, default: false, about: x, routes: [new.html]}\n",
                               "a switch's routes are paths on the site, not new.html")):
            with self.subTest(text=text):
                registry.write_text(text)
                done = self.run_site("config")
                self.assertNotEqual(done.returncode, 0)
                self.assertIn(message, done.stderr)

    def test_missing_and_malformed_config_fail(self):
        path = self.root / "site.yaml"
        for text in ("[", "{}", "title: [not, a, string]"):
            with self.subTest(text=text):
                path.write_text(text)
                done = self.run_site("config")
                self.assertNotEqual(done.returncode, 0)
                self.assertIn("site.yaml", done.stderr)
        path.unlink()
        self.assertNotEqual(self.run_site("config").returncode, 0)

    def test_a_switch_owns_its_section(self):
        # music owns /music/ (engine/switches.yaml's `section`): listed with
        # the switch on, as every routed section is; named nowhere without
        # it, nor a standalone page's score fragments.
        music = {"dir": "music", "kind": "Composition", "dingbat": None}
        fed = {"path": "music/feed.xml", "title": "Music", "description": "Works",
               "sections": ["music"], "advertise": True, "limit": 30}
        scored = standalone("content/me/index.md", "me.html", template="essay.html",
                            context="essay", scores=True)
        sections = self.config["sections"]
        for switch, changes, refusal in (
                (False, {}, None),
                (False, {"sections": sections + [music]}, "music (the music switch is off)"),
                (False, {"feeds": [fed]}, "music (the music switch is off)"),
                (False, {"standalone": [scored]}, "standalone scores need the music switch: content/me/index.md"),
                (True, {}, "sections must include the engine's routed sections: music"),
                (True, {"sections": sections + [music], "feeds": [fed], "standalone": [scored]}, None)):
            with self.subTest(music=switch, changes=sorted(changes)):
                self.config = dict(self.config, sections=sections, feeds=[], standalone=[],
                                   switches={"music": switch}) | changes
                self.write_config()
                done = self.run_site("config")
                if refusal is None:
                    self.assertEqual(done.returncode, 0, done.stderr)
                else:
                    self.assertNotEqual(done.returncode, 0)
                    self.assertIn(refusal, done.stderr)

    def test_the_loader_enforces_the_registry_s_dependencies(self):
        # Plan 3.4's, in the real registry.
        for switches, refusal in (({"annotations": True}, "annotations needs selection-toolbar"),
                                  ({"bibliography-index": True}, "bibliography-index needs bibliography"),
                                  ({"search-filters": True}, "search-filters needs one of epistemic, archive"),
                                  ({"semantic-search": True}, "semantic-search needs similar-links"),
                                  ({"signature-link": True}, "signature-link needs signing"),
                                  ({"source-refs": True}, "source-refs needs code")):
            with self.subTest(switches=switches):
                self.config["switches"] = switches
                self.write_config()
                done = self.run_site("config")
                self.assertNotEqual(done.returncode, 0)
                self.assertIn(refusal, done.stderr)

    def test_a_default_ornament_needs_the_dingbats_switch(self):
        essays = [dict(s, dingbat="fleuron") if s["dir"] == "essays" else s for s in self.config["sections"]]
        page = standalone("content/me.md", "me.html", dingbat="memento")
        for switch, changes, refusal in ((False, {"sections": essays}, "needs the dingbats switch: essays"),
                                         (False, {"standalone": [page]}, "needs the dingbats switch: content/me.md"),
                                         (True, {"sections": essays, "standalone": [page]}, None)):
            with self.subTest(dingbats=switch, changes=sorted(changes)):
                (self.root / "site.yaml").write_text(json.dumps(dict(self.config, switches={"dingbats": switch}, **changes)),
                                                     encoding="utf-8")
                done = self.run_site("config")
                if refusal is None:
                    self.assertEqual(done.returncode, 0, done.stderr)
                else:
                    self.assertNotEqual(done.returncode, 0)
                    self.assertIn(refusal, done.stderr)

    def test_photography_owns_its_section(self):
        photos = {"dir": "photography", "kind": "Photo", "dingbat": None}
        fed = {"path": "photos.xml", "title": "Photos", "description": "Pictures",
               "sections": ["photography"], "limit": 5}
        sections = self.config["sections"]
        for switch, changes, refusal in (
                (False, {}, None),
                (False, {"sections": sections + [photos]}, "photography (the photography switch is off)"),
                (False, {"feeds": [fed]}, "photography (the photography switch is off)"),
                (True, {}, "sections must include the engine's routed sections: photography"),
                (True, {"sections": sections + [photos], "feeds": [fed]}, None)):
            with self.subTest(photography=switch, changes=sorted(changes)):
                self.config = dict(self.config, sections=sections, feeds=[], switches={"photography": switch, "maps": switch}) | changes
                self.write_config()
                done = self.run_site("config")
                if refusal is None:
                    self.assertEqual(done.returncode, 0, done.stderr)
                else:
                    self.assertNotEqual(done.returncode, 0)
                    self.assertIn(refusal, done.stderr)

    def test_a_switch_owns_its_standalone_contexts(self):
        # vita owns the vita and projects contexts (engine/switches.yaml).
        page = standalone("content/cv.md", "cv.html", template="vita.html", context="vita")
        for switch, refusal in ((False, "standalone pages need their context's switch: "
                                        "content/cv.md (context vita: the vita switch is off)"),
                                (True, None)):
            with self.subTest(vita=switch):
                self.config = dict(self.config, standalone=[page], switches={"vita": switch})
                self.write_config()
                done = self.run_site("config")
                if refusal is None:
                    self.assertEqual(done.returncode, 0, done.stderr)
                else:
                    self.assertNotEqual(done.returncode, 0)
                    self.assertIn(refusal, done.stderr)

    def test_a_site_may_state_no_source(self):
        # Where its source is, on which forge and under what license: a
        # site whose repository is not public leaves all three out, or
        # gives them empty, and the configuration says so with "".
        stated = self.config.copy()
        unstated = ("source-repo", "forge-host", "code-license")
        for how, config in (("left out", {k: v for k, v in stated.items() if k not in unstated}),
                            ("empty", stated | dict.fromkeys(unstated, ""))):
            with self.subTest(how=how):
                self.config = config
                self.write_config()
                done = self.run_site("config")
                self.assertEqual(done.returncode, 0, done.stderr)
                self.assertEqual(json.loads(done.stdout), dict(self.resolved(), **dict.fromkeys(unstated, "")))
                made = self.run_site("config", "--make")
                self.assertEqual(made.returncode, 0, made.stderr)
                self.assertIn("define SITE_SOURCE_REPO :=\n$(subst ,,)\nendef\n", made.stdout)
        # The rest of the identity is still asked for, and a source that is
        # stated is still held to its form.
        for key in ("title", "email", "contact-email", "content-license"):
            with self.subTest(required=key):
                self.config = {k: v for k, v in stated.items() if k != key}
                self.write_config()
                self.assertNotEqual(self.run_site("config").returncode, 0)
        self.config = stated | {"source-repo": "git.example.org/author/site"}
        self.write_config()
        done = self.run_site("config")
        self.assertNotEqual(done.returncode, 0)
        self.assertIn("source-repo must be an absolute HTTP(S) URL", done.stderr)

    def test_source_refs_need_a_source_repo(self):
        for repo, refusal in (("", "the source-refs switch needs a source-repo"),
                              ("https://git.example.org/author/site", None)):
            with self.subTest(repo=repo):
                self.config = dict(self.config, switches={"code": True, "source-refs": True},
                                   **{"source-repo": repo})
                self.write_config()
                done = self.run_site("config")
                if refusal is None:
                    self.assertEqual(done.returncode, 0, done.stderr)
                else:
                    self.assertNotEqual(done.returncode, 0)
                    self.assertIn(refusal, done.stderr)

    def test_without_a_forge_no_link_is_a_forge_s(self):
        (self.root / "probe.md").write_text(
            "[forge](https://git.example.org/author/other)\n\n"
            "[dotted](https://example.invalid./page)\n")
        self.write_config()
        done = self.run_site("render-fixture", "probe.md")
        self.assertEqual(done.returncode, 0, done.stderr)
        self.assertEqual(done.stdout.count('data-link-icon="forgejo"'), 1)
        del self.config["forge-host"], self.config["source-repo"]
        self.write_config()
        done = self.run_site("render-fixture", "probe.md")
        self.assertEqual(done.returncode, 0, done.stderr)
        self.assertEqual(done.stdout.count('class="link-external"'), 2)
        self.assertNotIn('data-link-icon="forgejo"', done.stdout)

    def test_signing_needs_a_fingerprint(self):
        for fingerprint, refusal in (("", "the signing switch needs a signing-fingerprint"), ("ABC DEF", None)):
            with self.subTest(fingerprint=fingerprint):
                self.config = dict(self.config, switches={"signing": True},
                                   **{"signing-fingerprint": fingerprint})
                self.write_config()
                done = self.run_site("config")
                if refusal is None:
                    self.assertEqual(done.returncode, 0, done.stderr)
                else:
                    self.assertNotEqual(done.returncode, 0)
                    self.assertIn(refusal, done.stderr)

    def test_signing_tool_is_gpg_unless_the_site_says_sq(self):
        del self.config["signing-tool"]
        self.write_config()
        done = self.run_site("config")
        self.assertEqual(done.returncode, 0, done.stderr)
        self.assertEqual(json.loads(done.stdout)["signing-tool"], "gpg")
        for tool, refusal in (("sq", None), ("pgp", "signing-tool must be gpg or sq"),
                              ("", "signing-tool must be gpg or sq")):
            with self.subTest(tool=tool):
                self.config = dict(self.config, **{"signing-tool": tool})
                self.write_config()
                done = self.run_site("config")
                if refusal is None:
                    self.assertEqual(done.returncode, 0, done.stderr)
                    self.assertEqual(json.loads(done.stdout)["signing-tool"], tool)
                else:
                    self.assertNotEqual(done.returncode, 0)
                    self.assertIn(refusal, done.stderr)

    def test_without_tag_pages_no_tag_has_a_route(self):
        # A portal's name is then no directory slug ([[Walks]] links
        # /walks.html), and no tag is paged, though the essay keeps its tag.
        self.config = dict(self.config, portals=[{"name": "Walks", "tag": "walks"}],
                           switches={"tag-pages": False})
        self.write_config()
        (self.root / "data").mkdir()
        page = self.root / "content/essays/example.md"
        page.parent.mkdir(parents=True)
        page.write_text("---\ntitle: Example\ndate: 2026-01-01\ntags: [walks]\n---\nText.\n")
        for command in ("list-tags", "list-routes"):
            done = self.run_site(command)
            self.assertEqual(done.returncode, 0, done.stderr)
            self.assertNotIn("walks", done.stdout, command)
        done = self.run_site("shared-rules")
        self.assertEqual(done.returncode, 0, done.stderr)
        self.assertNotIn("walks", json.loads(done.stdout)["directory-slugs"])
        tagged = subprocess.run([str(self.binary), "expand-tags"], cwd=self.root, env=script_env(),
                                input="essays\nwalks\nessays/field\n", capture_output=True,
                                text=True, timeout=60)
        self.assertEqual((tagged.returncode, tagged.stdout), (0, ""), tagged.stderr)

    def test_without_authors_no_author_has_a_page(self):
        # Nor is /authors/ then reserved from a top-level tag.
        (self.root / "data").mkdir()
        page = self.root / "content/essays/example.md"
        page.parent.mkdir(parents=True)
        page.write_text("---\ntitle: Example\ndate: 2026-01-01\n---\nText.\n")
        for on in (True, False):
            with self.subTest(authors=on):
                self.config = dict(self.config, switches={"authors": on})
                self.write_config()
                done = self.run_site("list-routes")
                self.assertEqual(done.returncode, 0, done.stderr)
                routes = {line.split("\t")[0] for line in done.stdout.splitlines()}
                self.assertEqual("authors/example-author/index.html" in routes, on)
                done = self.run_site("shared-rules")
                self.assertEqual(done.returncode, 0, done.stderr)
                self.assertEqual("authors" in json.loads(done.stdout)["section-owned-tags"], on)

    def test_invalid_settings_are_rejected(self):
        feed = {"path": "feed.xml", "title": "Example", "description": "Posts",
                "sections": ["essays"], "advertise": True, "limit": 30}
        # With music on, so a standalone page may have scores, and each page
        # below is refused for its own fault.
        self.config["switches"] = {"music": True}
        self.config["sections"] = self.config["sections"] + [
            {"dir": "music", "kind": "Composition", "dingbat": None}]
        section = self.config["sections"][0]
        portal = self.config["portals"][0]
        link = self.config["nav-primary"][0]
        page = {"source": "content/me/index.md", "route": "me.html", "template": "essay.html",
                "context": "essay", "scores": True, "dingbat": None, "flags": []}
        season = {"id": "autumn", "label": "Autumn", "base": "dark", "from": "10-01", "to": "10-31",
                  "stylesheet": "/css/seasons/autumn.css", "script": "/js/seasons/autumn.js"}
        ground = {"id": "ground", "label": "Ground", "options": ["grain", "plain"]}
        bad = [
            {"titel": "misspelled"}, {"author": ""}, {"title": "one\ntwo"},
            {"url": "example.org"}, {"url": "https://example.org/"},
            {"host": "example.org/path"}, {"code-license": "../outside"},
            {"font-preloads": ["fonts/a.woff2"]}, {"font-preloads": ["/fonts/a.ttf"]},
            {"font-preloads": ['/fonts/a".woff2']}, {"font-preloads": "/fonts/a.woff2"},
            {"epistemic-about": "colophon.html"}, {"epistemic-about": "/a page.html"},
            {"epistemic-about-label": "one\ntwo"},
            {"epistemic-figure": "compass"}, {"epistemic-figure": ["seal"]},
            {"popup-providers": ["nosuch"]}, {"popup-providers": "wikipedia"},
            {"source-preview": "Makefile"}, {"source-preview": ["/Makefile"]},
            {"source-preview": ["../outside/**"]}, {"source-preview": ["data/../site.yaml"]},
            {"source-preview": ["engine/**"]}, {"source-preview": [""]},
            {"source-preview": ["data/{a,b}.yaml"]}, {"source-preview": ["data/a b.yaml"]},
            {"engine-repo": "git.example.org/author/engine"},
            {"engine-repo": "https://git.example.org/author/engine/"},
            {"font-preloads": ["/fonts/../a.woff2"]},
            {"math-font-preloads": ["fonts/math.woff2"]}, {"math-font-preloads": "/fonts/math.woff2"},
            {"seasons": season}, {"seasons": [season, season]},
            *[{"seasons": [dict(season, **change)]} for change in (
                {"id": "Autumn"}, {"id": "-autumn"}, {"id": ""}, {"id": "dark"}, {"label": ""},
                {"label": "one\ntwo"}, {"base": "neon"}, {"base": None},
                {"from": "10-1"}, {"from": "13-01"}, {"from": "02-30"}, {"to": "00-10"},
                {"to": "1031"}, {"stylesheet": "css/autumn.css"}, {"stylesheet": "/css/autumn.js"},
                {"stylesheet": '/css/a"utumn.css'}, {"stylesheet": "/css/../autumn.css"},
                {"stylesheet": "/autumn.css"}, {"stylesheet": "/images/autumn.css"},
                {"script": "/autumn.js"}, {"script": "/images/autumn.js"},
                {"script": "/js/autumn.css"}, {"script": "js/autumn.js"}, {"script": "/js/a b.js"},
                {"order": 1},
            )],
            *[{"scripts": change} for change in (
                "/js/site.js", ["/js/site.js", "/js/site.js"], ["js/site.js"], ["/site.js"],
                ["/js/site.css"], ["/js/../site.js"], ['/js/s"ite.js'], ["/js/a b.js"], [None],
            )],
            {"reader-settings": ground}, {"reader-settings": [ground, ground]},
            *[{"reader-settings": [dict(ground, **change)]} for change in (
                {"id": "Ground"}, {"id": "-ground"}, {"id": ""}, {"label": ""}, {"label": "one\ntwo"},
                {"options": ["grain"]}, {"options": []}, {"options": "grain plain"},
                {"options": ["grain", "grain"]}, {"options": ["grain", "Plain"]},
                {"options": ["grain", "two words"]}, {"options": ["grain", ""]}, {"default": "grain"},
            )],
            {"manifest": self.config["manifest"] | {"unknown": "value"}},
            {"manifest": self.config["manifest"] | {"name": ""}},
            {"manifest": self.config["manifest"] | {"description": "one\ntwo"}},
            {"signing-fingerprint": "one\ntwo"}, {"signing-tool": "pgp"},
            {"host": "other.example"}, {"host": "www."}, {"host": "www.other.example"},
            {"feeds": [feed, feed]},
            *[{"feeds": [dict(feed, **change)]} for change in (
                {"path": "../feed.xml"}, {"path": "/feed.xml"}, {"limit": 0},
                {"sections": []}, {"sections": ["essays", "essays"]},
                {"sections": ["unknown"]}, {"sections": ["essays", "photography"]},
                {"adveritse": True}, {"advertise": "yes"},
            )],
            {"sections": None}, {"portals": None}, {"nav-primary": None},
            *[{"sections": [dict(section, **change)] + self.config["sections"][1:]} for change in (
                {"dir": "Essays"}, {"dir": "essays/old"}, {"dir": "-essays"}, {"dir": ""},
                {"kind": ""}, {"dingbat": "unknown"}, {"landing": "no"}, {"order": 1},
            )],
            {"sections": [section, section]},
            *[{"portals": [dict(portal, **change)]} for change in (
                {"tag": "notes/sub"}, {"tag": "Notes"}, {"name": ""}, {"order": 1},
            )],
            {"portals": [portal, portal]},
            *[{"nav-primary": [dict(link, **change)]} for change in (
                {"href": "javascript:alert(1)"}, {"href": "//example.net/"}, {"href": "/a b"},
                {"href": "notes.html"}, {"label": ""}, {"title": "x"},
            )],
            *[{"library": self.config["library"] | change} for change in (
                {"shelf-cap": 0}, {"shelf-cap": 6}, {"description": "one\ntwo"},
                {"see-also": [dict(link, href="relative.html")]}, {"shelves": 3},
            )],
            {"standalone": None},
            *[{"standalone": [dict(page, **change)]} for change in (
                {"source": "pages/me.md"}, {"source": "content/a/b/c.md"}, {"source": "content/me.txt"},
                {"source": "content/../me.md"}, {"source": "content/*.md"}, {"source": "content/index.md"},
                {"route": "/me.html"}, {"route": "me"}, {"template": "../essay.html"},
                {"template": "essay.txt"}, {"context": "blog"}, {"scores": True, "source": "content/me.md"},
                {"dingbat": "unknown"}, {"flags": ["Not A Slug"]}, {"order": 1},
            )],
            {"standalone": [page, page]},
            {"standalone": [page, dict(page, source="content/other/index.md")]},
            {"standalone": [dict(page, source="content/essays/me.md", scores=False)]},
            {"standalone": [dict(page, source="content/tag-meta/me.md", scores=False)]},
        ]
        original = self.config.copy()
        for overrides in bad:
            with self.subTest(overrides=overrides):
                self.config = original | overrides
                self.write_config()
                done = self.run_site("config")
                self.assertNotEqual(done.returncode, 0, done.stdout)
                self.assertIn("site.yaml", done.stderr)

    def test_seasons_are_read_and_emitted(self):
        # No seasons: an empty list. A window may run through the new year
        # and include 02-29; a season needs no script.
        self.assertEqual(json.loads(self.run_site("config").stdout)["seasons"], [])
        seasons = [
            {"id": "winter", "label": "Long Night", "base": "light", "from": "12-01", "to": "02-29",
             "stylesheet": "/css/seasons/winter.css", "script": "/js/seasons/winter.js"},
            {"id": "spring-2", "label": "Spring", "base": "cappuccino", "from": "03-20", "to": "03-20",
             "stylesheet": "/css/seasons/spring.css"},
        ]
        # A site's own theme is a base too: theme.css's cappuccino.
        (self.root / "static/css").mkdir(parents=True, exist_ok=True)
        (self.root / "static/css/theme.css").write_text('[data-theme="cappuccino"] { color-scheme: dark; }')
        self.config["seasons"] = seasons
        self.write_config()
        done = self.run_site("config")
        self.assertEqual(done.returncode, 0, done.stderr)
        self.assertEqual(json.loads(done.stdout)["seasons"],
                         [seasons[0], seasons[1] | {"script": None}])

    def test_reader_settings_are_read_and_emitted(self):
        # None: an empty list. Each is a row of Settings, its first option
        # the default.
        self.assertEqual(json.loads(self.run_site("config").stdout)["reader-settings"], [])
        settings = [
            {"id": "ground", "label": "Ground", "options": ["grain", "plain", "lamp"]},
            {"id": "margin-2", "label": "In the margin", "options": ["none", "thread"]},
        ]
        self.config["reader-settings"] = settings
        self.write_config()
        done = self.run_site("config")
        self.assertEqual(done.returncode, 0, done.stderr)
        self.assertEqual(json.loads(done.stdout)["reader-settings"], settings)

    def test_scripts_are_read_and_emitted(self):
        # None: an empty list. Each the site's .js under /js/, loaded on
        # every page.
        self.assertEqual(json.loads(self.run_site("config").stdout)["scripts"], [])
        self.config["scripts"] = ["/js/portfolio.js", "/js/more/map.js"]
        self.write_config()
        done = self.run_site("config")
        self.assertEqual(done.returncode, 0, done.stderr)
        self.assertEqual(json.loads(done.stdout)["scripts"], ["/js/portfolio.js", "/js/more/map.js"])

    def test_a_site_lists_the_sections_of_writing_it_has(self):
        # Any of essays, blog, poetry and fiction, or none: the engine
        # routes the ones listed. A feed carries only what is listed.
        original = self.config["sections"]
        self.assertEqual({s["dir"] for s in original}, {"essays", "blog", "poetry", "fiction"})
        feed = {"path": "feed.xml", "title": "All", "description": "All", "sections": ["essays"],
                "advertise": True, "limit": 30}
        for sections in ([s for s in original if s["dir"] != omitted["dir"]] for omitted in original):
            with self.subTest(listed=[s["dir"] for s in sections]):
                self.config = dict(self.config, sections=sections, feeds=[])
                self.write_config()
                done = self.run_site("config")
                self.assertEqual(done.returncode, 0, done.stderr)
                self.assertEqual(json.loads(done.stdout)["sections"], sections)
        for sections, refusal in (([], "feeds carry a section that sections does not list: essays"),
                                  ([s for s in original if s["dir"] == "essays"], None)):
            with self.subTest(fed="essays", listed=[s["dir"] for s in sections]):
                self.config = dict(self.config, sections=sections, feeds=[feed])
                self.write_config()
                done = self.run_site("config")
                if refusal is None:
                    self.assertEqual(done.returncode, 0, done.stderr)
                else:
                    self.assertNotEqual(done.returncode, 0)
                    self.assertIn(refusal, done.stderr)

    def test_a_section_of_writing_takes_an_address_and_a_title(self):
        original = self.config["sections"]
        blog = next(s for s in original if s["dir"] == "blog")
        others = [s for s in original if s["dir"] != "blog"]
        # Written back as given: neither key where the site gave none, and
        # an address that is the directory's name is no address of its own.
        for given, back in ((blog | {"address": "notebook", "title": "Notebook & Co"},) * 2,
                            (blog | {"address": "blog"}, blog), (blog | {"title": "Notes"},) * 2):
            with self.subTest(given=given):
                self.config = dict(self.config, sections=[given] + others)
                self.write_config()
                done = self.run_site("config")
                self.assertEqual(done.returncode, 0, done.stderr)
                self.assertEqual(json.loads(done.stdout)["sections"], [back] + others)
        music = {"dir": "music", "kind": "Composition", "dingbat": None}
        for sections, switches, refusal in (
                ([blog | {"address": "Notebook"}], {}, "section address must be a lowercase slug"),
                ([blog | {"address": "note/book"}], {}, "section address must be a lowercase slug"),
                ([blog | {"address": ""}], {}, "section address must be a lowercase slug"),
                ([blog | {"title": ""}], {}, "section title must be a nonempty single-line string"),
                # Another section's directory, listed or not, and one address twice.
                ([blog | {"address": "essays"}], {}, "section address is another section's directory: essays"),
                ([blog | {"address": "essays"}] + others, {}, "section addresses must be unique"),
                ([blog | {"address": "writing"}, others[0] | {"address": "writing"}], {},
                 "section addresses must be unique"),
                # Templates and scripts name /music/ and /photography/.
                (original + [music | {"address": "works"}], {"music": True},
                 "the music section's address is the engine's"),
                # The engine's own directories: a dev build's drafts, which
                # `make build` deletes; the generator's data; Pagefind's index.
                ([blog | {"address": "drafts"}], {}, "section address is a directory of the engine's: drafts"),
                ([blog | {"address": "data"}], {}, "section address is a directory of the engine's: data"),
                ([blog | {"address": "pagefind"}], {}, "section address is a directory of the engine's: pagefind"),
                # A page a switch generates, with the switch on.
                ([blog | {"address": "stats"}], {"stats-page": True},
                 "section address is a page the engine generates: stats (the stats-page switch's)"),
                ([blog | {"address": "archive"}], {"archive": True},
                 "section address is a page the engine generates: archive (the archive switch's)")):
            with self.subTest(refusal=refusal, sections=[s["dir"] for s in sections]):
                self.config = dict(self.config, sections=sections, feeds=[], switches=switches)
                self.write_config()
                done = self.run_site("config")
                self.assertNotEqual(done.returncode, 0)
                self.assertIn(refusal, done.stderr)

    def test_a_generated_page_s_address_is_free_with_its_switch_off(self):
        blog = next(s for s in self.config["sections"] if s["dir"] == "blog")
        self.config = dict(self.config, sections=[blog | {"address": "stats"}], feeds=[],
                           switches={"stats-page": False})
        self.write_config()
        done = self.run_site("config")
        self.assertEqual(done.returncode, 0, done.stderr)

    def test_taxonomy_rejects_declarations_the_routes_cannot_honor(self):
        original = self.config["sections"]
        cases = [
            (original + [{"dir": "notes", "kind": "Note"}], "unsupported section directory"),
            # A page beside its directory is a standalone page now.
            (original + [{"dir": "almanac", "kind": "Page"}], "unsupported section directory"),
            ([dict(s, landing=False) if s["dir"] == "essays" else s
              for s in original], "unknown configuration keys"),
        ]
        for sections, error in cases:
            with self.subTest(sections=sections):
                self.config["sections"] = sections
                self.write_config()
                # Refuse at rule construction, before content can be dropped
                # or a wikilink can be directed to a nonexistent landing.
                done = self.run_site("list-routes")
                self.assertNotEqual(done.returncode, 0)
                self.assertIn(error, done.stderr)

    def test_taxonomy_lists_derive_from_sections_and_portals(self):
        self.config["switches"] = {"dingbats": True}
        self.config["sections"] = [dict(s, kind="Custom label", dingbat="trefoil")
                                   for s in reversed(self.config["sections"])]
        self.config["portals"] = [{"name": "Walks", "tag": "walks"}]
        self.config["standalone"] = [
            standalone("content/almanac/index.md", "almanac.html"),
            standalone("content/people/team.md", "people/team/index.html"),
            standalone("content/studio.md", "studio/index.html")]
        self.write_config()
        done = self.run_site("shared-rules")
        self.assertEqual(done.returncode, 0, done.stderr)
        rules = json.loads(done.stdout)
        reserved, owned, slugs = (set(rules[k]) for k in
                                  ("reserved-sections", "section-owned-tags", "directory-slugs"))
        self.assertEqual(rules["reserved-sections"], sorted(reserved))
        # A standalone page's directory is reserved; a route under a
        # directory claims that namespace from the tags.
        self.assertTrue({"essays", "almanac", "people"} <= reserved)
        self.assertIn("essays", owned & slugs)
        self.assertIn("people", owned - slugs)
        # A standalone page routed to a directory index is linked there.
        self.assertTrue({"studio", "people/team"} <= slugs - reserved)
        self.assertIn("studio", owned)
        self.assertNotIn("almanac", owned | slugs)
        self.assertIn("walks", slugs - owned - reserved)
        self.assertFalse({"research", "cv", "me"} & (reserved | owned | slugs))

        tagged = subprocess.run([str(self.binary), "expand-tags"], cwd=self.root, env=script_env(),
                                input="essays\nwalks\nessays/field\n", capture_output=True,
                                text=True, timeout=60)
        self.assertEqual(tagged.returncode, 0, tagged.stderr)
        self.assertEqual(tagged.stdout.split(), ["walks", "essays/field"])
        (self.root / "data").mkdir()
        page = self.root / "content/essays/page.md"
        page.parent.mkdir(parents=True)
        page.write_text("---\ntitle: Page\ndate: 2026-01-01\ntags: [walks]\n---\n"
                        "[[Walks]], [[Essays]], [[Studio]] and [[Almanac]]\n")
        memento = self.root / "content/almanac/index.md"
        memento.parent.mkdir()
        memento.write_text("---\ntitle: Almanac\n---\nBody\n")
        notes = self.root / "content/notes/a.md"
        notes.parent.mkdir()
        notes.write_text("---\ntitle: Note\n---\nBody\n")
        team = self.root / "content/people/team.md"
        team.parent.mkdir()
        team.write_text("---\ntitle: Team\n---\nBody\n")
        (self.root / "content/studio.md").write_text("---\ntitle: Studio\n---\nBody\n")
        links = self.run_site("list-links", "content")
        self.assertEqual(links.returncode, 0, links.stderr)
        self.assertEqual(links.stdout.split(), ["/almanac.html", "/essays/", "/studio/", "/walks/"])
        # Transclusion resolves the same slugs.
        self.config["switches"] = {"dingbats": True, "transclusion": True}
        self.write_config()
        fixture = self.root / "transclusions.md"
        fixture.write_text("---\ntitle: Fixture\n---\n{{studio}}\n\n{{people/team}}\n")
        rendered = self.run_site("render-fixture", str(fixture))
        self.assertEqual(rendered.returncode, 0, rendered.stderr)
        self.assertEqual(re.findall(r'data-src="([^"]*)"', rendered.stdout), ["/studio/", "/people/team/"])
        done = self.run_site("list-routes")
        self.assertEqual(done.returncode, 0, done.stderr)
        routes = {line.split("\t")[0] for line in done.stdout.splitlines()}
        self.assertIn("notes/a.html", routes)  # ordinary collections still compile
        self.assertTrue({"almanac.html", "people/team/index.html", "studio/index.html"} <= routes)
        for url in links.stdout.split():
            self.assertIn(url.lstrip("/") + ("index.html" if url.endswith("/") else ""), routes)

    def test_tools_ask_the_generator_about_the_site_they_work_on(self):
        # Run from elsewhere with SITE_ROOT, a tool reads that site's
        # configuration, not the working directory's: another site's, or
        # none at all.
        self.config["portals"] = [{"name": "Walks", "tag": "walks"}]
        self.write_config()
        page = self.root / "content/essays/a.md"
        page.parent.mkdir(parents=True)
        page.write_text("---\ntitle: A\n---\nSee [code](https://github.com/o/r/blob/main/a.py).\n")
        (self.root / "data").mkdir()
        other, empty = self.root / "other", self.root / "empty"
        empty.mkdir()
        other.mkdir()
        write_site_config(other, portals=[{"name": "Notes", "tag": "notes"}])
        tools = engine_path("tools/sitelib.py").parent
        probe = (f"import json, sys, importlib.util; sys.path.insert(0, {str(tools)!r})\n"
                 "import shared_rules\n"
                 f"spec = importlib.util.spec_from_file_location('code_refs', {str(tools / 'code-refs.py')!r})\n"
                 "code_refs = importlib.util.module_from_spec(spec); spec.loader.exec_module(code_refs)\n"
                 "print(json.dumps([shared_rules.shared_rules()['directory-slugs'],\n"
                 "                  sorted(code_refs.discover_links())]))\n")
        for elsewhere in (other, empty):
            with self.subTest(cwd=elsewhere.name):
                done = subprocess.run([sys.executable, "-c", probe], cwd=elsewhere,
                                      capture_output=True, text=True, timeout=60,
                                      env=script_env(SITE_ROOT=str(self.root),
                                                     SITE_BINARY=str(self.binary)))
                self.assertEqual(done.returncode, 0, done.stderr)
                slugs, links = json.loads(done.stdout)
                self.assertIn("walks", slugs)
                self.assertNotIn("notes", slugs)
                self.assertEqual(links, ["https://github.com/o/r/blob/main/a.py"])

    def test_unclaimed_pages_in_a_standalone_directory_are_refused(self):
        self.config["standalone"] = [standalone("content/people/team.md", "people/team/index.html")]
        self.write_config()
        (self.root / "data").mkdir()
        people = self.root / "content/people"
        people.mkdir(parents=True)
        for name in ("team.md", "other.md"):
            (people / name).write_text("---\ntitle: Page\n---\nBody\n")
        # The directory is reserved from page collections, so other.md would
        # otherwise be compiled by no rule at all.
        done = self.run_site("list-routes")
        self.assertNotEqual(done.returncode, 0)
        self.assertIn("no standalone entry for content/people/other.md", done.stderr)
        (people / "other.md").unlink()
        done = self.run_site("list-routes")
        self.assertEqual(done.returncode, 0, done.stderr)
        self.assertIn("people/team/index.html\tcontent/people/team.md", done.stdout.splitlines())

    def test_url_may_be_the_www_alias_of_host(self):
        self.config["url"] = "https://www.example.org"
        self.write_config()
        done = self.run_site("config")
        self.assertEqual(done.returncode, 0, done.stderr)
        self.assertEqual(json.loads(done.stdout)["url"], "https://www.example.org")

    def test_feed_routes_and_default_author_follow_config(self):
        (self.root / "data").mkdir()
        page = self.root / "content/essays/example.md"
        page.parent.mkdir(parents=True)
        page.write_text("---\ntitle: Example\ndate: 2026-01-01\n---\nText.\n")
        self.config["feeds"] = [
            {"path": "updates.xml", "title": "Updates", "description": "Posts",
             "sections": ["essays"], "limit": 2},
            {"path": "photos.xml", "title": "Photos", "description": "Pictures",
             "sections": ["photography"], "limit": 5},
        ]
        self.config["switches"] = {"photography": True, "maps": True}
        self.config["sections"] = self.config["sections"] + [
            {"dir": "photography", "kind": "Photo", "dingbat": None}]
        self.write_config()
        done = self.run_site("list-routes")
        self.assertEqual(done.returncode, 0, done.stderr)
        routes = {line.split("\t")[0] for line in done.stdout.splitlines()}
        self.assertTrue({"updates.xml", "photos.xml", "authors/example-author/index.html"} <= routes)
        self.assertTrue({"feed.xml", "music/feed.xml", "photography/feed.xml"}.isdisjoint(routes))

    def test_link_filters_use_configured_hosts_and_repository(self):
        # The host may be named bare or with www., and url may use either:
        # links to both forms are the site's own in every combination.
        original = self.config.copy()
        for url, host in (("https://example.org", "example.org"),
                          ("https://www.example.org", "www.example.org"),
                          ("https://example.org", "www.example.org"),
                          ("https://www.example.org", "example.org")):
            with self.subTest(url=url, host=host):
                self.config = original | {"url": url, "host": host}
                self.check_link_filters()

    def check_link_filters(self):
        (self.root / "Makefile").write_text("all:;@:\n")
        (self.root / "engine/tools").mkdir(parents=True, exist_ok=True)
        (self.root / "engine/tools/probe.py").write_text("")
        # The site's own file at an engine file's path, which it doesn't publish.
        (self.root / "tools").mkdir(exist_ok=True)
        (self.root / "tools/own.py").write_text("")
        (self.root / "engine/tools/own.py").write_text("")
        (self.root / "probe.md").write_text(
            "[own](https://example.org/page)\n\n"
            "[www](https://www.example.org/page)\n\n"
            "[lookalike](https://example.org.attacker.invalid/page)\n\n"
            "[forge](https://git.example.org/author/other)\n\n"
            "[source](https://git.example.org/author/site/src/branch/main/Makefile)\n\n"
            "[configured](https://git.example.org/author/site/raw/branch/next/docs/Makefile)\n\n"
            "`Makefile`\n\n"
            "[engine's](https://git.example.org/author/site/src/branch/main/tools/probe.py)\n\n"
            "`tools/probe.py`\n\n"
            "`tools/own.py`\n")
        self.config["source-branch"] = "next/docs"
        self.config["source-preview"] = ["Makefile"]
        self.config["engine-repo"] = "https://git.example.org/author/engine"
        self.config["switches"] = {"code": True, "source-refs": True}
        self.write_config()
        done = self.run_site("render-fixture", "probe.md")
        self.assertEqual(done.returncode, 0, done.stderr)
        self.assertEqual(done.stdout.count('class="link-external"'), 4)
        self.assertIn('data-link-icon="forgejo"', done.stdout)
        self.assertEqual(done.stdout.count('class="source-ref"'), 3)
        self.assertIn('href="https://git.example.org/author/site/src/branch/next/docs/Makefile"', done.stdout)
        # The engine's file, in its repository, both ways, and no popup.
        self.assertEqual(done.stdout.count(
            'href="https://git.example.org/author/engine/src/branch/main/tools/probe.py"'), 2)
        self.assertNotIn('data-source-path="tools/probe.py"', done.stdout)
        # Not the engine's, which differs from what the site has, nor a popup.
        self.assertIn("<code>tools/own.py</code>", done.stdout)
        self.assertNotRegex(done.stdout, r'<a [^>]*><code>tools/own\.py</code></a>')
        # Nothing but the site's own hosts and the probe's links: no filter
        # writes a host of its own.
        self.assertLessEqual(set(re.findall(r'https?://([^/"]+)', done.stdout)),
                             {"example.org", "www.example.org", "example.org.attacker.invalid", "git.example.org"})
        # Without an engine repository, its files are left as written; and
        # what the site doesn't list, it doesn't publish or link.
        self.config["engine-repo"] = ""
        self.config["source-preview"] = []
        self.write_config()
        done = self.run_site("render-fixture", "probe.md")
        self.assertEqual(done.returncode, 0, done.stderr)
        self.assertNotIn("author/engine", done.stdout)
        self.assertNotIn('class="source-ref"', done.stdout)
        self.assertIn('href="https://git.example.org/author/site/src/branch/main/tools/probe.py"', done.stdout)
        self.assertNotRegex(done.stdout, r'<a [^>]*><code>(tools/probe\.py|Makefile)</code></a>')

    def test_author_marked_source_links_need_a_published_file(self):
        (self.root / "notes.md").write_text("# Notes\n")
        (self.root / "engine/tools").mkdir(parents=True, exist_ok=True)
        (self.root / "engine/tools/probe.py").write_text("")
        (self.root / "probe.md").write_text(
            '[own](/notes.md){#own .extra .source-ref data-source-path="notes.md"}\n\n'
            '[engine](/old){.source-ref data-source-path="tools/probe.py"}\n\n'
            '[missing](/missing){.source-ref data-source-path="missing.md"}\n\n'
            '[unqualified](/notes.md){.source-ref}\n')
        self.config["switches"] = {"code": True, "source-refs": True}
        self.config["engine-repo"] = "https://git.example.org/author/engine"
        for published in (["notes.md"], []):
            with self.subTest(published=published):
                self.config["source-preview"] = published
                self.write_config()
                done = self.run_site("render-fixture", "probe.md")
                self.assertEqual(done.returncode, 0, done.stderr)
                self.assertIn('href="/notes.md"', done.stdout)
                self.assertIn('id="own"', done.stdout)
                self.assertRegex(done.stdout, r'class="extra(?: [^"]*)?"')
                self.assertEqual(len(re.findall(r'class="[^"]*\bsource-ref\b', done.stdout)),
                                 int(bool(published)))
                self.assertEqual(done.stdout.count('data-source-path='), int(bool(published)))
                self.assertIn('href="https://git.example.org/author/engine/src/branch/main/tools/probe.py"',
                              done.stdout)

    def test_a_generated_index_is_a_slug_only_with_its_switch(self):
        # Nor does it keep a top-level tag from its page without it.
        indexes = {"archive": "archive", "bibliography": "bibliography-index",
                   "build": "build-page", "stats": "stats-page"}
        for on in (False, True):
            with self.subTest(on=on):
                self.config = dict(self.config, switches={"bibliography": on, **{switch: on for switch in indexes.values()}})
                self.write_config()
                done = self.run_site("shared-rules")
                self.assertEqual(done.returncode, 0, done.stderr)
                rules = json.loads(done.stdout)
                for key in ("directory-slugs", "section-owned-tags"):
                    self.assertEqual(set(indexes) & set(rules[key]), set(indexes) if on else set(), key)

    def test_the_library_needs_its_block_only_with_its_switch(self):
        original = {key: value for key, value in self.config.items() if key != "library"}
        for switch in (False, True):
            with self.subTest(library=switch):
                self.config = dict(original, switches={"library": switch})
                self.write_config()
                done = self.run_site("config")
                if switch:
                    self.assertNotEqual(done.returncode, 0)
                    self.assertIn("the library switch needs a library block", done.stderr)
                else:
                    self.assertEqual(done.returncode, 0, done.stderr)


class FeedRenderingTests(unittest.TestCase):
    def test_every_feed_goes_through_render_site_feed(self):
        # An empty feed is valid, and configured text is escaped, only
        # through Config.renderSiteFeed; a rule calling Hakyll's renderers
        # directly would write <updated>Unknown or unescaped settings.
        build = engine_path("build")
        for path in sorted(build.rglob("*.hs")):
            if path.name == "Config.hs":
                continue
            with self.subTest(path=path.relative_to(build.parent)):
                text = path.read_text(encoding="utf-8")
                self.assertNotRegex(text, r"\brender(Atom|Rss)\b")


PROBE = '''{-# LANGUAGE OverloadedStrings #-}
import Config
import Hakyll
import Utils (stripHtmlComments)
main :: IO ()
main = hakyll $ do
    configRules
    -- The feed's templates, compiled as the build compiles them (EngineFiles.templateRules).
    match "templates/*" $ compile $ do
        item <- getResourceBody
        tpl  <- compileTemplateItem (fmap stripHtmlComments item)
        return (itemSetBody tpl item)
    match "posts/*" $ do
        route $ setExtension "html"
        compile getResourceBody
    let ctx = bodyField "description" <> dateField "updated" "%Y-%m-%dT%H:%M:%SZ" <> defaultContext
    create ["empty.xml"] $ do
        route idRoute
        compile $ do
            (cfg, spec) <- loadFeed "empty.xml"
            renderSiteFeed cfg spec ctx []
    create ["full.xml"] $ do
        route idRoute
        compile $ do
            (cfg, spec) <- loadFeed "full.xml"
            renderSiteFeed cfg spec ctx =<< loadAll "posts/*"
'''

ATOM = "{http://www.w3.org/2005/Atom}"


@requires_cabal
class FeedProbeTests(unittest.TestCase):
    """Config.renderSiteFeed, driven by a small Hakyll program built against
    the real Config module and given the engine's feed templates."""

    @classmethod
    def setUpClass(cls):
        tmp = tempfile.TemporaryDirectory(prefix="config-feed-probe-")
        cls.addClassCleanup(tmp.cleanup)
        build = Path(tmp.name)
        (build / "Probe.hs").write_text(PROBE)
        cls.binary = build / "probe"
        compiled = subprocess.run(
            ["cabal", "exec", "--", "ghc", "-v0", f"-i{engine_path('build')}", "-outputdir", str(build),
             str(build / "Probe.hs"), "-o", str(cls.binary)], cwd=CABAL_PROJECT, env=script_env(),
            capture_output=True, text=True, timeout=180)
        if compiled.returncode:
            raise AssertionError(compiled.stderr)

    def render(self, title: str = "Full", **config) -> dict[str, str]:
        with tempfile.TemporaryDirectory(prefix="config-feed-") as tmp:
            root = Path(tmp)
            feed = {"description": "Posts", "sections": ["essays"], "limit": None}
            write_site_config(root, feeds=[dict(feed, path="empty.xml", title="Empty"),
                                           dict(feed, path="full.xml", title=title)], **config)
            (root / "posts").mkdir()
            (root / "posts/a.md").write_text("---\ntitle: A\ndate: 2026-01-02\n---\nText.\n")
            (root / "templates").mkdir()
            for name in ("atom.xml", "atom-entry.xml"):
                (root / "templates" / name).write_bytes(engine_path(f"templates/{name}").read_bytes())
            done = subprocess.run([str(self.binary), "build"], cwd=root, env=script_env(),
                                  capture_output=True, text=True, timeout=60)
            self.assertEqual(done.returncode, 0, done.stderr)
            return {name: (root / "_site" / name).read_text(encoding="utf-8")
                    for name in ("empty.xml", "full.xml")}

    def test_an_empty_feed_has_a_valid_updated_and_a_populated_one_keeps_its_date(self):
        feeds = self.render()
        updated = re.compile(r"<updated>([^<]*)</updated>")
        self.assertRegex(updated.search(feeds["empty.xml"]).group(1),
                         r"^\d{4}-\d\d-\d\dT\d\d:\d\d:\d\dZ$")
        self.assertNotIn("Unknown", feeds["empty.xml"])
        self.assertEqual(updated.search(feeds["full.xml"]).group(1), "2026-01-02T00:00:00Z")

    def test_configured_text_is_escaped_and_parses_back_to_itself(self):
        title = "Art & photography <in> \"quotes\" and 'apostrophes'"
        author, email = "Alice & Bob <Studio>", "alice&bob@example.org"
        feeds = self.render(title=title, author=author, email=email)
        for name, expected in (("full.xml", title), ("empty.xml", "Empty")):
            with self.subTest(feed=name):
                root = ElementTree.fromstring(feeds[name])
                self.assertEqual(root.findtext(f"{ATOM}title"), expected)
                self.assertEqual(root.findtext(f"{ATOM}author/{ATOM}name"), author)
                self.assertEqual(root.findtext(f"{ATOM}author/{ATOM}email"), email)
                self.assertEqual(root.find(f"{ATOM}link[@rel='self']").get("href"),
                                 f"https://example.org/{name}")


@requires_cabal
class ConfigDependencyTests(unittest.TestCase):
    def test_config_edit_recompiles_a_cached_context_consumer(self):
        # Compile a small Hakyll consumer of the actual Config module. It
        # bypasses build-freshness.sh, proving loadConfig itself tracks YAML.
        with tempfile.TemporaryDirectory(prefix="config-dependency-") as tmp:
            root = Path(tmp)
            write_site_config(root)
            (root / "page.txt").write_text("$site-title$")
            driver = root / "Probe.hs"
            driver.write_text('''{-# LANGUAGE OverloadedStrings #-}
import Config
import Hakyll
main :: IO ()
main = hakyll $ do
    configRules
    match "page.txt" $ do
        route $ setExtension "html"
        compile $ getResourceBody >>= applyAsTemplate (configField "site-title" siteTitle)
''')
            binary = root / "probe"
            compiled = subprocess.run(
                ["cabal", "exec", "--", "ghc", "-v0", f"-i{engine_path('build')}", "-outputdir", str(root),
                 str(driver), "-o", str(binary)], cwd=CABAL_PROJECT, env=script_env(),
                capture_output=True, text=True, timeout=120)
            self.assertEqual(compiled.returncode, 0, compiled.stderr)
            for title in ("Example Site", "Changed Site"):
                if title == "Changed Site":
                    previous = (root / "site.yaml").stat().st_mtime
                    write_site_config(root, title=title)
                    os.utime(root / "site.yaml", (previous + 2, previous + 2))
                done = subprocess.run([str(binary), "build"], cwd=root, env=script_env(),
                                      capture_output=True, text=True, timeout=60)
                self.assertEqual(done.returncode, 0, done.stderr)
                self.assertEqual((root / "_site/page.html").read_text(), title)


if __name__ == "__main__":
    unittest.main()
