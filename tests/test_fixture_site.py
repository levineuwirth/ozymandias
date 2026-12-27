"""The engine's fixture site (engine/fixture-site/): a small site under
another identity, built from a copy committed in a scratch directory (the
build reads Git for dates and /build/), with engine/ linked in, as a site of
the engine's has it.

It is built once per profile (profiles.yaml: full, every switch on; minimal,
the partner's site) and once per variant (tests/fixture_variants.py), each
with its switches written into the copy's site.yaml. Every build must pass
the artifact gate, and every switch's checks (tests/switch_checks.py) run on
every build, as the build has the switch; the coverage test fails unless
each switch is built both ways.

The gate's test needs the engine's downloads (DOWNLOADS), which a fresh
checkout lacks, so `make test-clean` and the GitHub workflow never run it:
only a machine that has them checks that the fixture passes the gate.
"""

import gzip
import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
import unittest.mock
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path
from xml.etree import ElementTree

import yaml
from bs4 import BeautifulSoup

from tests import fixture_variants, switch_checks, target
from tests._helpers import ENGINE, commit_all, engine_path, load_tool, requires_cabal, script_env, site_binary

FIXTURE = engine_path("fixture-site")
REGISTRY = engine_path("switches.yaml")
# The engine's downloads, gitignored: a fresh checkout has none, and the
# gate fails a site without them (the map's Leaflet, search's model).
DOWNLOADS = ("static/pdfjs/web/viewer.html", "static/leaflet/leaflet.js",
             "static/models/all-MiniLM-L6-v2/config.json")
review = load_tool("override-review.py", "override_review")


def registered_switches() -> set[str]:
    return set(yaml.safe_load(REGISTRY.read_text(encoding="utf-8")) or {})


class FixtureFiles(unittest.TestCase):
    def test_its_pages_and_roles_are_checked(self):
        routes = load_tool("browser/routes.py", "fixture_routes").Routes(FIXTURE)
        self.assertTrue(routes.pages)

    def test_its_override_was_reviewed_against_the_engine_file(self):
        self.assertTrue(review.manifest(FIXTURE))
        self.assertTrue(all((FIXTURE / e["site"]).is_file() for e in review.manifest(FIXTURE)))
        self.assertEqual(review.unreviewed(FIXTURE), [])

    @requires_cabal
    def test_its_banner_heading_uses_the_site_identity(self):
        done = review.render(FIXTURE, "templates/partials/banner.html", {"site-title": "Another Site"},
                             str(site_binary()))
        self.assertEqual(done.returncode, 0, done.stderr)
        self.assertIn("<h1>Another Site</h1>", done.stdout)

    @requires_cabal
    def test_its_override_keeps_the_contract(self):
        self.assertEqual(review.hook_problems(FIXTURE, str(site_binary())), [])


class Profiles(unittest.TestCase):
    def test_each_profile_names_every_switch(self):
        for name, profile in fixture_variants.profiles().items():
            with self.subTest(profile=name):
                self.assertEqual(set(profile["switches"]), registered_switches())
                self.assertTrue(all(isinstance(v, bool) for v in profile["switches"].values()))
                self.assertLessEqual(set(profile), {"switches", "without", "config"})

    def test_variants_turn_off_what_needs_what_they_turn_off(self):
        terms = {"a": {}, "b": {"needs": ["a"]}, "c": {"needs-any": ["a", "d"]}, "d": {}}
        self.assertEqual(fixture_variants.settle({"a": False, "b": True, "c": True, "d": False}, terms),
                         {"a": False, "b": False, "c": False, "d": False})
        self.assertEqual(fixture_variants.settle({"a": False, "b": True, "c": True, "d": True}, terms),
                         {"a": False, "b": False, "c": True, "d": True})

    def test_the_builds_are_derived_from_the_registry(self):
        terms = {"a": {}, "b": {"needs": ["a"]}, "c": {"needs-any": ["a", "d"]}, "d": {}}
        profiles = {"full": {"switches": dict.fromkeys(terms, True)},
                    "minimal": {"switches": {"a": True, "b": True, "c": False, "d": False},
                                "without": ["x/"]}}
        with unittest.mock.patch.object(fixture_variants, "registry", return_value=terms), \
                unittest.mock.patch.object(fixture_variants, "profiles", return_value=profiles):
            found = {b.name: (b.switches, b.without) for b in fixture_variants.builds()}
        self.assertEqual(found["minimal-without-a"], ({"a": False, "b": False, "c": False, "d": False}, ("x/",)))
        self.assertEqual(found["minimal-without-b"][0], {"a": True, "b": False, "c": False, "d": False})
        self.assertEqual(found["c-by-a"][0], {"a": True, "b": True, "c": True, "d": False})
        self.assertEqual(found["c-by-d"][0], {"a": False, "b": False, "c": True, "d": True})
        self.assertEqual(set(found), {"full", "minimal", "minimal-without-a", "minimal-without-b",
                                      "c-by-a", "c-by-d"})


class Coverage(unittest.TestCase):
    def test_every_switch_is_built_both_ways_and_checked(self):
        builds = fixture_variants.builds()
        for name in sorted(registered_switches()):
            with self.subTest(switch=name):
                self.assertIn(name, switch_checks.CHECKS, f"{name} has no checks in tests/switch_checks.py")
                self.assertTrue(any(b.switches[name] for b in builds), f"no fixture build has {name} on")
                self.assertTrue(any(not b.switches[name] for b in builds), f"no fixture build has {name} off")
        self.assertLessEqual(set(switch_checks.CHECKS), registered_switches())


def build_site(build: fixture_variants.Build, site: Path, binary: str, signer: dict) -> dict:
    """One build in a copy of its own (`site`): the generator reads its
    switches first; with the archive on, the fetch stage runs as `make
    build` runs it (offline: the fixture's snapshot is committed); then the
    build, the search index, the build-time stamp (`make stamp-build-time`)
    and the gate; then `make sign`, as deploy runs it. The two make stages
    run through the engine's make, which runs each only with its switch on
    (signing with `signer`'s throwaway key). Each stage's result, by name;
    last, what Git then shows of the tree, under the engine's site.gitignore
    alone."""
    fixture_variants.copy_site(build, site, ENGINE)
    (site / "Makefile").write_text("include engine/engine.mk\n")
    shutil.copy(ENGINE / "site.gitignore", site / ".gitignore")
    commit_all(site)
    env = script_env(SITE_ENV="production", SITE_ROOT=str(site), SITE_BINARY=binary)

    def run(*args, timeout=600):
        return subprocess.run(list(args), cwd=site, env=env, capture_output=True, text=True, timeout=timeout)

    runs = {"config": run(binary, "config")}
    if runs["config"].returncode:
        return runs
    if build.switches.get("archive"):
        runs["fetch"] = run(sys.executable, str(engine_path("tools/archive.py")), "fetch")
    # The footer files, as make build's stage 2 writes them; backlinks' from a
    # first pass, which nothing here checks, so only the Related lists have any.
    runs["footer"] = run(binary, "footer-data")
    runs["build"] = run(binary, "build")
    runs["index"] = run(str(engine_path("tools/pagefind-index.sh")), "_site", timeout=300)
    runs["stamp"] = run("make", "--no-print-directory", f"PY={sys.executable}", "stamp-build-time")
    runs["gate"] = run(shutil.which("python3"), str(engine_path("tools/check-site.py")), "_site", timeout=300)
    runs["sign"] = subprocess.run(["make", "--no-print-directory", f"PY={sys.executable}", "sign"], cwd=site,
                                  env=env | signer, capture_output=True, text=True, timeout=300)
    runs["tree"] = run("git", "status", "--porcelain", "--untracked-files=all")
    return runs


def throwaway_key(home: Path) -> dict:
    """An Ed25519 key with no passphrase in a scratch keyring, as the
    environment sign-site.sh signs with (GNUPGHOME, SIGNING_KEY)."""
    home.mkdir(mode=0o700)
    gpg = ["gpg", "--homedir", str(home), "--batch"]
    subprocess.run(gpg + ["--passphrase", "", "--quick-gen-key", "fixture signing", "ed25519", "sign", "never"],
                   check=True, capture_output=True, timeout=60)
    listing = subprocess.run(gpg + ["--list-keys", "--with-colons"], check=True, capture_output=True, text=True)
    key = next(line.split(":")[9] for line in listing.stdout.splitlines() if line.startswith("fpr:"))
    return {"GNUPGHOME": str(home), "SIGNING_KEY": key}


@requires_cabal
class CacheRecord(unittest.TestCase):
    """The cache records the engine sources that wrote it, and a build
    removes one other sources wrote (EngineFiles.staleCache), through the
    site's own executable: a rebuild keeps the record its clean removes, and
    a dry run changes neither the cache nor the record (review, 2026-11-25)."""

    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="fixture-cache-")
        self.addCleanup(tmp.cleanup)
        self.site = Path(tmp.name) / "site"
        minimal = next(b for b in fixture_variants.builds() if b.name == "minimal")
        fixture_variants.copy_site(minimal, self.site, ENGINE)
        commit_all(self.site)
        self.binary = str(site_binary())
        self.env = script_env(SITE_ENV="production", SITE_ROOT=str(self.site), SITE_BINARY=self.binary)
        self.record = self.site / "_cache/engine-sources"
        self.sources = self.site_command("version").stdout.split()[-1]

    def site_command(self, *args):
        done = subprocess.run([self.binary, *args], cwd=self.site, env=self.env,
                              capture_output=True, text=True, timeout=600)
        self.assertEqual(done.returncode, 0, done.stdout + done.stderr)
        return done

    def compiled(self, *args):
        """How many items the command compiled, and what it said on stderr."""
        done = self.site_command(*args)
        return done.stdout.count("  updated "), done.stderr

    def cache_files(self):
        return {p for p in (self.site / "_cache").rglob("*") if p.is_file()}

    def test_a_rebuild_keeps_its_record_and_the_next_build_its_cache(self):
        everything, _ = self.compiled("rebuild")
        self.assertEqual(self.record.read_text(), self.sources + "\n")
        # The telemetry pages compile on every build (Main.writeBuildStamp).
        again, said = self.compiled("build")
        self.assertNotIn("other engine sources", said)
        self.assertLess(again, everything // 10)

    def test_a_dry_run_leaves_a_stale_cache_to_the_next_build(self):
        everything, _ = self.compiled("build")
        self.record.write_text("older\n")
        files = self.cache_files()
        compiled, said = self.compiled("build", "--dry-run")
        self.assertEqual(compiled, 0)
        self.assertIn("the next build compiles everything", said)
        self.assertEqual(self.record.read_text(), "older\n")
        # Hakyll's own dry run drops an entry or two; a removed cache leaves
        # a few dozen of hundreds.
        self.assertGreater(len(self.cache_files() & files), len(files) * 9 // 10)
        compiled, said = self.compiled("build")
        self.assertIn("rebuilding everything", said)
        self.assertEqual(compiled, everything)
        self.assertEqual(self.record.read_text(), self.sources + "\n")


@requires_cabal
class Incremental(unittest.TestCase):
    """What a build after an edit recompiles, on the full profile's site:
    the edit's own pages and the lists that show them, not the pages beside
    them (audit 2026-12-08, H03, H04, H05)."""

    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="fixture-incremental-")
        self.addCleanup(tmp.cleanup)
        self.site = Path(tmp.name) / "site"
        full = next(b for b in fixture_variants.builds() if b.name == "full")
        fixture_variants.copy_site(full, self.site, ENGINE)
        self.binary = str(site_binary())
        self.env = script_env(SITE_ENV="production", SITE_ROOT=str(self.site), SITE_BINARY=self.binary)

    def run_site(self, *args):
        done = subprocess.run([self.binary, *args], cwd=self.site, env=self.env,
                              capture_output=True, text=True, timeout=600)
        self.assertEqual(done.returncode, 0, done.stdout[-3000:] + done.stderr[-3000:])
        return done.stdout

    def make_build(self):
        """The items the build compiled, as make build's three stages run
        (embedding aside): a pass, the footer files, and a second pass."""
        first = self.run_site("build")
        self.run_site("footer-data")
        second = self.run_site("build")
        return {line.split("updated ", 1)[1].strip()
                for line in (first + second).splitlines() if "  updated " in line}

    def edit(self, rel, old, new):
        path = self.site / rel
        text = path.read_text(encoding="utf-8")
        self.assertIn(old, text)
        path.write_text(text.replace(old, new, 1), encoding="utf-8")

    def test_an_edit_recompiles_its_own_page_not_the_pieces_beside_it(self):
        self.make_build()
        on_the_map = (self.site / "_site/essays/long/index.html").read_text(encoding="utf-8")
        self.assertIn('id="on-the-map"', on_the_map)
        # One sentence of one essay, no tag changed: the map is the same.
        self.edit("content/essays/short.md", "\n\n", "\n\nOne sentence more.\n\n")
        updated = self.make_build()
        self.assertIn("content/essays/short.md", updated)
        for other in ("content/essays/long/index.md", "content/essays/capabilities/index.md"):
            self.assertNotIn(other, updated)
        self.assertEqual((self.site / "_site/essays/long/index.html").read_text(encoding="utf-8"), on_the_map)
        # A photograph's caption, which is on no essay's map.
        self.edit("content/photography/lone-frame.md", 'location: "Example Town"', 'location: "Example City"')
        updated = self.make_build()
        self.assertFalse({u for u in updated if u.startswith("content/essays/")}, updated)
        # A tag added does move the map, and the pieces' drawings with it.
        self.edit("content/essays/short.md", "tags: [", "tags: [incremental-probe, ")
        self.make_build()
        self.assertIn("incremental-probe", (self.site / "_site/essays/short.html").read_text(encoding="utf-8"))

    def test_a_withheld_draft_s_figures_recompile_nothing(self):
        draft = self.site / "content/essays/draft-probe"
        (draft / "figures").mkdir(parents=True)
        (draft / "index.md").write_text("---\ntitle: Draft Probe\ndate: 2026-05-01\ndraft: true\n---\n\nBody.\n",
                                        encoding="utf-8")
        (draft / "figures/chart.svg").write_text('<svg xmlns="http://www.w3.org/2000/svg"/>', encoding="utf-8")
        self.make_build()
        updated = self.make_build()
        self.assertFalse({u for u in updated if u.startswith("content/")}, updated)
        self.assertFalse((self.site / "_site/essays/draft-probe").exists())

    def test_a_new_photograph_reaches_its_year(self):
        self.make_build()
        source = (self.site / "content/photography/lone-frame.md").read_text(encoding="utf-8")
        (self.site / "content/photography/probe-frame.md").write_text(
            source.replace("title: Lone Frame", "title: Probe Frame")
                  .replace("captured: 2026-04-24", "captured: 2025-06-15"), encoding="utf-8")
        self.make_build()
        year = (self.site / "_site/photography/by-year/2025/index.html").read_text(encoding="utf-8")
        self.assertIn("Probe Frame", year)
        self.assertIn("/photography/by-year/2025/",
                      (self.site / "_site/photography/by-year/index.html").read_text(encoding="utf-8"))


@requires_cabal
@unittest.skipUnless(shutil.which("pagefind"), "pagefind not on PATH")
@unittest.skipUnless(shutil.which("gpg") and shutil.which("gpgconf"), "gpg not on PATH (the signing switch)")
class FixtureBuilds(unittest.TestCase):
    """Every profile and variant, built at once: they share nothing, and one
    each is a build per switch the minimal profile has on (FIXTURE_JOBS at
    a time, 4 by default)."""

    @classmethod
    def setUpClass(cls):
        tmp = tempfile.TemporaryDirectory(prefix="fixture-site-")
        cls.addClassCleanup(tmp.cleanup)
        cls.builds = fixture_variants.builds()
        cls.sites = {b.name: Path(tmp.name) / b.name for b in cls.builds}
        binary = str(site_binary())
        signer = throwaway_key(Path(tmp.name) / "gnupg")
        cls.addClassCleanup(subprocess.run, ["gpgconf", "--homedir", signer["GNUPGHOME"], "--kill", "all"],
                            capture_output=True)
        with ThreadPoolExecutor(max_workers=int(os.environ.get("FIXTURE_JOBS") or 4)) as pool:
            done = {b.name: pool.submit(build_site, b, cls.sites[b.name], binary, signer) for b in cls.builds}
        cls.runs = {name: future.result() for name, future in done.items()}

    def refused(self, name: str) -> None:
        """Fail a build the generator refused, with its reason."""
        runs = self.runs[name]
        if "build" not in runs:
            self.fail(f"the generator refused its switches: {runs['config'].stderr}")

    def test_the_generator_accepts_each_build_s_switches(self):
        for build in self.builds:
            with self.subTest(build=build.name):
                config = self.runs[build.name]["config"]
                self.assertEqual(config.returncode, 0, config.stderr)

    def test_each_build_builds(self):
        for build in self.builds:
            with self.subTest(build=build.name):
                self.refused(build.name)
                runs = self.runs[build.name]
                for stage in ("fetch", "footer", "build", "index", "stamp", "sign"):
                    if stage in runs:
                        done = runs[stage]
                        self.assertEqual(done.returncode, 0, f"{stage}: {done.stdout[-3000:]}{done.stderr}")
                self.assertNotIn("[ERROR]", runs["build"].stdout)

    def test_a_build_leaves_the_tree_clean_under_the_engine_s_ignore_list(self):
        # What these stages write is in site.gitignore, which a site copies
        # (tests/test_gitignore.py holds each site to it); a file it lacks
        # would dirty every site's tree, and `make deploy` refuses one.
        for build in self.builds:
            with self.subTest(build=build.name):
                self.refused(build.name)
                tree = self.runs[build.name]["tree"]
                self.assertEqual((tree.returncode, tree.stdout), (0, ""), tree.stderr)

    @unittest.skipUnless(all(engine_path(p).is_file() for p in DOWNLOADS),
                         "no engine downloads (make download-pdfjs download-leaflet download-model)")
    def test_the_artifact_gate_passes(self):
        for build in self.builds:
            with self.subTest(build=build.name):
                self.refused(build.name)
                gate = self.runs[build.name]["gate"]
                self.assertEqual(gate.returncode, 0, gate.stdout[-5000:] + gate.stderr)

    def test_each_switch_does_what_it_says_both_ways(self):
        for build in self.builds:
            for name, state in sorted(build.switches.items()):
                with self.subTest(build=build.name, switch=name, on=state):
                    on, off = switch_checks.CHECKS[name]
                    (on if state else off)(self.sites[build.name])

    def test_first_party_assets_are_only_under_this_build_s_version(self):
        for build in self.builds:
            site = self.sites[build.name] / "_site"
            versions = sorted(p.name for p in (site / "assets").iterdir())
            with self.subTest(build=build.name):
                self.assertEqual(len(versions), 1, versions)
                self.assertFalse((site / "js").exists())
                self.assertFalse((site / "css").exists())
                root = f"/assets/{versions[0]}"
                for page in switch_checks.pages(self.sites[build.name]):
                    # Snapshots of other people's pages, and PDF.js's viewer.
                    if page.relative_to(site).parts[0] in ("archive", "pdfjs"):
                        continue
                    html = page.read_text(encoding="utf-8")
                    self.assertIn(f'<meta name="ozy:assets" content="{root}">', html, page)
                    self.assertEqual(re.findall(r'(?:src|href)="[./]*(?:js|css)/[^"]*"', html), [], page)

    def test_a_switch_s_assets_ship_only_with_it(self):
        # A download a fresh checkout lacks (PDF.js) has nothing to ship.
        for build in self.builds:
            site = self.sites[build.name] / "_site"
            for name, spec in sorted(fixture_variants.registry().items()):
                for glob in spec.get("assets") or []:
                    # First-party JS and CSS are published under their version.
                    published = f"assets/*/{glob}" if glob.startswith(("js/", "css/")) else glob
                    with self.subTest(build=build.name, switch=name, asset=glob):
                        if build.switches[name] and list(engine_path("static").glob(glob)):
                            self.assertTrue(list(site.glob(published)), f"{published} was not published")
                        else:
                            self.assertEqual(list(site.glob(published)), [], f"{published} was published")

    def turned_off(self, name: str) -> Path:
        """The full build's copy, its inputs and the data its build left
        (not its _site or cache), built again with switch `name` off and
        the switches that need it settled: what a site that turns a feature
        off has."""
        return self.rebuilt(f"full-{name}-turned-off", lambda config: fixture_variants.switched(
            config, fixture_variants.settle(dict(config["switches"], **{name: False}), fixture_variants.registry())))

    def rebuilt(self, name: str, change, files: dict[str, str | bytes] | None = None) -> Path:
        """The full build's copy, as `turned_off` has it, built again with
        `change` made to its site.yaml's contents, and `files` written."""
        site = self.sites["full"].with_name(name)
        shutil.copytree(self.sites["full"], site, symlinks=True, ignore=shutil.ignore_patterns("_site", "_cache"))
        for rel, data in (files or {}).items():
            (site / rel).parent.mkdir(parents=True, exist_ok=True)
            if isinstance(data, bytes):
                (site / rel).write_bytes(data)
            else:
                (site / rel).write_text(data, encoding="utf-8")
        config = change(yaml.safe_load((site / "site.yaml").read_text(encoding="utf-8")))
        (site / "site.yaml").write_text(json.dumps(config), encoding="utf-8")
        binary = str(site_binary())
        env = script_env(SITE_ENV="production", SITE_ROOT=str(site), SITE_BINARY=binary)
        done = subprocess.run([binary, "build"], cwd=site, env=env, capture_output=True, text=True, timeout=600)
        self.assertEqual(done.returncode, 0, done.stdout[-3000:] + done.stderr)
        self.rebuilt_said = done.stdout + done.stderr
        return site

    def test_an_essay_with_its_own_bibliography_builds_and_publishes_it(self):
        # bibliography: naming a .bib beside the essay. The essay's compiler
        # loads it as a tracked input (as text); it was claimed by the asset
        # rule as a copied file, and a clean build of the essay failed.
        bib = ("@article{probe2026,\n  author = {Example, Author},\n"
               "  title = {A Work Cited Beside Its Essay},\n  journal = {Probe},\n  year = {2026}\n}\n")
        rel = "content/essays/capabilities"
        page = (FIXTURE / rel / "index.md").read_text(encoding="utf-8")
        page = page.replace("---\n", f"---\nbibliography: {rel}/references.bib\n", 1)
        page += "\nAs one work says [@probe2026].\n"
        site = self.rebuilt("colocated-bibliography", lambda c: c,
                            {f"{rel}/references.bib": bib, f"{rel}/index.md": page})
        self.assertEqual((site / "_site/essays/capabilities/references.bib").read_text(encoding="utf-8"), bib)
        # Its entry, in the page's bibliography (the style sets the title in
        # sentence case).
        self.assertIn('<div id="ref-probe2026" class="csl-entry"',
                      (site / "_site/essays/capabilities/index.html").read_text(encoding="utf-8"))

    def test_a_flat_essay_s_own_bibliography_builds_too(self):
        # The same, for content/essays/<name>.md with <name>.bib beside it:
        # the rule's glob needed a directory level, so that .bib was still
        # a copied file, the essay failed, and /bibliography/ never read
        # it (audit 2026-12-24, H1-3).
        bib = ("@article{flat2026,\n  author = {Example, Author},\n"
               "  title = {A Work Cited Beside a Flat Essay},\n  journal = {Probe},\n  year = {2026},\n"
               "  keywords = {Flat Topic}\n}\n")
        page = ("---\ntitle: Flat and cited\ndate: 2026-03-27\ntags: [notes]\n"
                "bibliography: content/essays/flat-cited.bib\n---\n\nAs one work says [@flat2026].\n")
        site = self.rebuilt("flat-bibliography", lambda c: c,
                            {"content/essays/flat-cited.bib": bib, "content/essays/flat-cited.md": page,
                             "content/essays/plate.png.dims.yaml": "width: 10\nheight: 10\n"})
        out = site / "_site"
        self.assertEqual((out / "essays/flat-cited.bib").read_text(encoding="utf-8"), bib)
        self.assertIn('<div id="ref-flat2026" class="csl-entry"',
                      (out / "essays/flat-cited.html").read_text(encoding="utf-8"))
        self.assertTrue((out / "bibliography/flat-topic/index.html").is_file())
        self.assertFalse((out / "essays/plate.png.dims.yaml").exists())

    def test_a_composition_s_keywords_wait_for_the_music_switch(self):
        # A composition with keywords: on a site with music off it has no
        # page, and the keyword pages, which listed it from the disk and
        # then loaded it, stopped the build (audit 2026-12-24, H1-2).
        piece = "content/music/a-piece/index.md"
        page = (FIXTURE / piece).read_text(encoding="utf-8").replace("---\n", "---\nkeywords: [Sounding Topic]\n", 1)
        off = lambda config: fixture_variants.switched(config, fixture_variants.settle(
            dict(config["switches"], music=False), fixture_variants.registry()))
        site = self.rebuilt("music-off-keywords", off, {piece: page})
        self.assertFalse((site / "_site/bibliography/sounding-topic").exists())
        self.assertFalse((site / "_site/music/a-piece/index.html").exists())
        site = self.rebuilt("music-on-keywords", lambda c: c, {piece: page})
        self.assertIn("A Short Piece", (site / "_site/bibliography/sounding-topic/index.html").read_text(encoding="utf-8"))

    def test_bibliography_heading_order_uses_the_same_sort_as_entries(self):
        bib = "data/bibliography.bib"
        essay = "content/essays/capabilities/index.md"
        entries = """
@book{bravo2026,
  editor = {Bravo, Beda},
  title = {An Edited Volume},
  year = {2026}
}
@book{van2026,
  author = {van Vliet, Vera},
  title = {A Book by an Author With a Lowercase Particle},
  year = {2026}
}
@book{zulu2026,
  author = {Zulu, Zara},
  title = {A Book by an Author With an Uppercase Initial},
  year = {2026}
}
"""
        site = self.rebuilt("bibliography-letter-order", lambda c: c, {
            bib: (FIXTURE / bib).read_text(encoding="utf-8") + entries,
            essay: (FIXTURE / essay).read_text(encoding="utf-8")
            + "\nThree more works [@bravo2026; @van2026; @zulu2026].\n",
        })
        index = (site / "_site/bibliography/index.html").read_text(encoding="utf-8")
        headings = re.findall(r'<h2 id="([^"]+)" class="bibliography-letter">', index)
        self.assertEqual(headings, ["A", "B", "D", "G", "V", "Z"])

    def test_a_photograph_is_given_every_field_the_contract_names(self):
        # The fixture's photo card, its override, names in a template element
        # each of the contract's photo fields it was given, and the series'
        # first frame has them all; backlinks come from make build's first
        # pass, which these builds do not run. A field the contract named and
        # the engine never gave would let an override's $if$ on it pass the
        # contract and read false on every site.
        fields = set(review.contract()["contexts"]["photo"])
        card = (FIXTURE / "templates/partials/photo-card.html").read_text(encoding="utf-8")
        probe = re.search(r'<template class="fixture-contract-probe">(.*?)</template>', card).group(1)
        self.assertEqual(set(re.findall(r"\$if\(([\w-]+)\)\$ \1\$endif\$", probe)), fields)
        self.refused("full")
        page = (self.sites["full"] / "_site/photography/fixture-series/index.html").read_text(encoding="utf-8")
        given = [set(p.split()) for p in re.findall(r'<template class="fixture-contract-probe">([^<]*)</template>', page)]
        self.assertEqual(len(given), 3)
        self.assertEqual(fields - max(given, key=len), {"backlinks"})

    def test_the_photograph_data_has_the_keys_the_contract_names(self):
        # contract.yaml's data: photos.json gives each entry the keys it
        # names, the fully described frame every photo key, and map.json
        # its pins' keys; none gives one the contract does not name.
        self.refused("full")
        data = review.contract()["data"]
        site = self.sites["full"] / "_site/photography"
        photos = json.loads((site / "photos.json").read_text(encoding="utf-8"))["photos"]
        declared = data["photography/photos.json"]["keys"]
        series_only = {"frames"} | {k for k in declared if k.startswith("series-")}
        for entry in photos:
            with self.subTest(entry=entry["canonical-url"]):
                self.assertEqual(set(entry) - set(declared), set())
                for name, items in declared.items():
                    if isinstance(items, list) and name in entry:
                        self.assertEqual({k for item in entry[name] for k in item} - set(items), set())
        frame = next(e for e in photos if e["canonical-url"] == "/photography/fixture-series/one/")
        self.assertEqual(set(declared) - series_only - set(frame), set())
        series = next(e for e in photos if e["kind"] == "series")
        self.assertEqual(series["frames"], [e["canonical-url"] for e in photos
                                            if e.get("series") == "fixture-series"])
        self.assertTrue(all("geo" not in e and "lat" not in e for e in photos))
        pins = json.loads((site / "map.json").read_text(encoding="utf-8"))
        self.assertTrue(pins)
        self.assertEqual({k for pin in pins for k in pin} - set(data["photography/map.json"]["keys"]), set())
        # A pin joins its entry by url (canonical-url); a local thumbnail is
        # a file the build published, the flat single's too.
        self.assertEqual({pin["url"] for pin in pins} - {e["canonical-url"] for e in photos}, set())
        self.assertIn("/photography/lone-frame.html", {pin["url"] for pin in pins})
        for pin in pins:
            with self.subTest(thumb=pin.get("thumb")):
                self.assertTrue(pin["thumb"].startswith("/") and not pin["thumb"].startswith("//"))
                self.assertTrue((site.parent / pin["thumb"].lstrip("/")).is_file())

    def test_a_photograph_s_page_is_its_own_whatever_its_name_or_directory(self):
        # A flat photograph whose name ends in "index" and a frame in a
        # directory with no index.md: each pin joins its entry by url, and
        # the route check knows each page by its source, whatever markup a
        # site's template gives it.
        photography = FIXTURE / "content/photography"
        flat = (photography / "lone-frame.md").read_text(encoding="utf-8").replace("Lone Frame", "Subject Index")
        frame = (photography / "fixture-series/two.md").read_text(encoding="utf-8")
        site = self.rebuilt("photo-routes", lambda c: c, {
            "content/photography/subject-index.md": flat,
            "content/photography/portfolio-selection/first.md": frame.replace("series: fixture-series\n", ""),
            "content/photography/portfolio-selection/two.jpg": (photography / "fixture-series/two.jpg").read_bytes()})
        built = site / "_site/photography"
        photos = json.loads((built / "photos.json").read_text(encoding="utf-8"))["photos"]
        pins = json.loads((built / "map.json").read_text(encoding="utf-8"))
        urls = {e["canonical-url"] for e in photos}
        self.assertLessEqual({"/photography/subject-index.html", "/photography/portfolio-selection/first/"}, urls)
        self.assertEqual({pin["url"] for pin in pins} - urls, set())
        self.assertIn("/photography/subject-index.html", {pin["url"] for pin in pins})
        switches = yaml.safe_load((site / "site.yaml").read_text(encoding="utf-8"))["switches"]
        routes = load_tool("browser/routes.py", "fixture_routes").Routes(site)
        for path, file in (("/photography/subject-index.html", "subject-index.html"),
                           ("/photography/portfolio-selection/first/", "portfolio-selection/first/index.html")):
            with self.subTest(path=path):
                html = (built / file).read_text(encoding="utf-8")
                self.assertEqual(routes.kinds_of(path, html, switches), {"photo-single"})
                self.assertEqual(routes.kinds_of(path, '<ul class="item-card-list"></ul>' + html, switches),
                                 {"photo-single"})

    def test_the_site_s_own_scripts_load_on_every_page_after_the_engine_s(self):
        # site.yaml's scripts: under the asset version, published, and after
        # every script of the engine's, deferred, on each page.
        for name in ("full", "minimal"):
            with self.subTest(build=name):
                self.refused(name)
                site = self.sites[name] / "_site"
                version = (site / "index.html").read_text(encoding="utf-8")
                version = re.search(r'<meta name="ozy:assets" content="(/assets/[^"]+)"', version).group(1)
                src = f"{version}/js/fixture-site.js"
                self.assertTrue((site / src.lstrip("/")).is_file())
                # The pages default.html renders (not vendored ones, PDF.js's viewer).
                pages = [p for p in site.rglob("*.html") if 'name="ozy:assets"' in p.read_text(encoding="utf-8")]
                self.assertTrue(pages)
                for page in pages:
                    html = page.read_text(encoding="utf-8")
                    # The build writes them relative to the page: as from the root.
                    scripts = ["/" + re.sub(r"^(?:\.\.?/)+|^/", "", s)
                               for s in re.findall(r'<script[^>]*\bsrc="([^"]+)"', html)]
                    self.assertEqual(scripts.count(src), 1, page)
                    # math.js, which typesets the page, alone comes last of all.
                    engine = [i for i, s in enumerate(scripts)
                              if s.startswith(version) and s not in (src, f"{version}/js/math.js")]
                    self.assertGreater(scripts.index(src), max(engine, default=-1), page)
                    self.assertRegex(html, r'<script src="[./]*' + re.escape(src.lstrip("/")) + '" defer></script>')

    def test_source_preview_wildcards_never_publish_engine_files(self):
        # Neither raw sources nor sectioned Markdown may escape via a
        # wildcard spelling of engine/. The site's own matches still ship.
        page = (FIXTURE / "content/essays/capabilities/index.md").read_text(encoding="utf-8")
        site = self.rebuilt("source-preview-wildcards", lambda c: dict(c, **{
            "source-preview": ["e*/build/**.hs", "e*/tests/golden/**.md", "preview.md", "example.hs"],
        }), {"preview.md": "# Preview\n\nSite prose.\n", "example.hs": "main = pure ()\n",
             "content/essays/capabilities/index.md": page + "\n`engine/build/Config.hs`\n"})
        source = site / "_site/source"
        self.assertEqual(sorted(p.relative_to(source).as_posix()
                                for p in source.rglob("*") if p.is_file()),
                         ["example.hs", "preview.md", "preview.md.sections.json"])
        for page in switch_checks.pages(site):
            self.assertNotIn('data-source-path="engine/', page.read_text(encoding="utf-8"))

    def test_empty_source_preview_passes_the_generic_source_checks(self):
        site = self.rebuilt("source-preview-empty", lambda c: dict(c, **{"source-preview": []}))
        self.assertTrue(yaml.safe_load((site / "site.yaml").read_text())["switches"]["source-refs"])
        switch_checks.source_refs_off(site)
        done = subprocess.run([sys.executable, "-m", "unittest", "tests.test_source_refs"],
                              cwd=site, env=script_env(SITE_ROOT=str(site), PYTHONPATH=str(ENGINE)),
                              capture_output=True, text=True, timeout=60)
        self.assertEqual(done.returncode, 0, done.stdout + done.stderr)
        self.assertIn("Ran 2 tests", done.stderr)

    def test_the_engine_s_notice_ships_with_every_build(self):
        # Each publishes the engine's templates, stylesheets and scripts.
        notice = engine_path("LICENSE").read_bytes()
        for build in self.builds:
            with self.subTest(build=build.name):
                self.refused(build.name)
                self.assertEqual((self.sites[build.name] / "_site/licenses/Ozymandias.txt").read_bytes(), notice)

    def test_a_site_that_turns_the_archive_off_keeps_none_of_it(self):
        # The leftover index (data/archive-index.json, from the full
        # build's fetch) must not mark links to /archive/ pages no longer
        # built.
        self.assertTrue((self.sites["full"] / "data/archive-index.json").is_file())
        switch_checks.archive_off(self.turned_off("archive"))

    def test_the_meta_tags_say_what_site_yaml_does(self):
        for name in ("full", "minimal"):
            self.refused(name)
        config = yaml.safe_load((self.sites["full"] / "site.yaml").read_text(encoding="utf-8"))
        full = (self.sites["full"] / "_site/essays/long/index.html").read_text(encoding="utf-8")
        for tag in (f'<meta name="ozy:author" content="{config["author"]}">',
                    f'<meta name="ozy:author-sort" content="{config["author-sort"]}">',
                    f'<meta name="ozy:host" content="{config["host"]}">',
                    '<meta name="ozy:popup-providers" content="wikipedia doi">'):
            self.assertIn(tag, full)
        # A site that lists none has only its own previews: the engine's default.
        minimal = (self.sites["minimal"] / "_site/essays/long/index.html").read_text(encoding="utf-8")
        self.assertNotIn("ozy:popup-providers", minimal)
        # The switches on, which utils.js reads to load a switch's files on demand.
        for name, page in (("full", full), ("minimal", minimal)):
            with self.subTest(switches=name):
                settings = yaml.safe_load((self.sites[name] / "site.yaml").read_text(encoding="utf-8"))
                on = sorted(k for k, v in target.switches(settings).items() if v)
                found = re.search(r'<meta name="ozy:switches" content="([^"]*)">', page)
                self.assertIsNotNone(found)
                self.assertEqual(sorted(found.group(1).split()), on)

    def test_a_poem_by_someone_else_names_them_and_its_year(self):
        self.refused("full")
        site = self.sites["full"] / "_site/poetry"
        poem = BeautifulSoup((site / "an-old-poem.html").read_text(encoding="utf-8"), "html.parser")
        names = poem.select(".meta-authors .meta-author")
        self.assertEqual([n.get_text() for n in names], ["Ada Lovelace & Lord Byron"])
        self.assertEqual(names[0]["data-cite-year"], "1843")
        # Any other page's dates are its own, and its citation reads its history.
        other = (site / "a-poem.html").read_text(encoding="utf-8")
        self.assertNotIn("data-cite-year", other)

    def test_a_page_under_its_own_license_says_so(self):
        # license: where it is not site.yaml's content-license. The mark at
        # the head, the record at the foot, the card, <head> and the feed.
        by_nc_sa = '<link rel="license" href="https://creativecommons.org/licenses/by-nc-sa/4.0/">'
        site = self.sites["full"] / "_site"
        # The fixture's old poem is in the public domain: nobody's copyright.
        poem = (site / "poetry/an-old-poem.html").read_text(encoding="utf-8")
        self.assertIn('<link rel="license" href="https://creativecommons.org/publicdomain/mark/1.0/">', poem)
        self.assertIn('<meta name="dcterms.rights" content="Public domain.">', poem)
        self.assertNotIn(by_nc_sa, poem)
        self.assertEqual(poem.count('<a href="#rights" class="meta-rights">Public domain</a>'), 1)
        record = re.search(r'id="rights">\s*<h2 class="visually-hidden">Rights</h2>\s*<p>(.*?)</p>', poem, re.S)
        self.assertEqual(record.group(1), '<a href="https://creativecommons.org/publicdomain/mark/1.0/"'
                                          ' rel="license">Public domain</a>.')
        # On a card and in a plain list.
        self.assertIn('<span class="item-card-rights">Public domain</span>',
                      (site / "new.html").read_text(encoding="utf-8"))
        self.assertEqual(re.findall(r'<span class="essay-list-rights">([^<]+)</span>',
                                    (site / "poetry/index.html").read_text(encoding="utf-8")), ["Public domain"])
        # Every other page has the site's, and no mark.
        other = (site / "poetry/a-poem.html").read_text(encoding="utf-8")
        self.assertIn(by_nc_sa, other)
        for mark in ("dcterms", 'id="rights"', "meta-rights"):
            self.assertNotIn(mark, other)
        feed = (site / "feed.xml").read_text(encoding="utf-8")
        self.assertEqual(feed.count("<rights>"), 1)
        entry = next(e for e in feed.split("<entry>") if "an-old-poem" in e)
        self.assertIn("<rights>Public domain.</rights>", entry)

        # All rights reserved: the page's year and credit, no link, a note;
        # a page that restates the site's license is no exception; a name
        # the engine does not know is shown unlinked, and the build says so.
        def with_license(rel: str, *lines: str) -> str:
            text = (FIXTURE / rel).read_text(encoding="utf-8")
            return text.replace("\n---\n", "\n" + "\n".join(lines) + "\n---\n", 1)
        files = {
            "content/essays/capabilities/index.md": with_license(
                "content/essays/capabilities/index.md", 'license: "All rights reserved"',
                'license-note: "This work, with its figures, is not under the site\'s license."'),
            "content/essays/short.md": with_license("content/essays/short.md", "license: cc by-nc-sa 4.0"),
            "content/essays/long/index.md": with_license("content/essays/long/index.md", "license: House Licence 1"),
        }
        site = self.rebuilt("own-license", lambda c: c, files) / "_site"
        essay = (site / switch_checks.CAPABILITIES).read_text(encoding="utf-8")
        notice = "\u00a9 2026 Example Author. All rights reserved."
        self.assertIn(f'<meta name="dcterms.rights" content="{notice}">', essay)
        self.assertNotIn('rel="license"', essay)
        self.assertIn('<a href="#rights" class="meta-rights">All rights reserved</a>', essay)
        record = re.search(r'id="rights">\s*<h2 class="visually-hidden">Rights</h2>\s*<p>(.*?)</p>', essay, re.S)
        self.assertEqual(record.group(1), notice + " This work, with its figures, is not under the site's license.")
        self.assertEqual(sorted(re.findall(r'<span class="item-card-rights">([^<]+)</span>',
                                           (site / "new.html").read_text(encoding="utf-8"))),
                         ["All rights reserved", "House Licence 1", "Public domain"])
        self.assertEqual(sorted(re.findall(r'<span class="essay-list-rights">([^<]+)</span>',
                                           (site / "essays/index.html").read_text(encoding="utf-8"))),
                         ["All rights reserved", "House Licence 1"])
        self.assertIn(f"<rights>{notice}</rights>", (site / "feed.xml").read_text(encoding="utf-8"))
        short = (site / "essays/short.html").read_text(encoding="utf-8")
        self.assertIn(by_nc_sa, short)
        self.assertNotIn('id="rights"', short)
        long = (site / "essays/long/index.html").read_text(encoding="utf-8")
        self.assertIn('<meta name="dcterms.rights" content="\u00a9 2026 Example Author. House Licence 1.">', long)
        self.assertIn('[license] content/essays/long/index.md: "House Licence 1"', self.rebuilt_said)
        for known in ("capabilities", "short.md", "an-old-poem"):
            self.assertNotIn(f"[license] content/essays/{known}", self.rebuilt_said)
            self.assertNotIn(f"[license] content/poetry/{known}", self.rebuilt_said)

    def test_a_feed_entry_carries_no_drawings_and_its_links_reach_the_page(self):
        # O08: a figure's or a score's SVG is a link to it on the page, and
        # a fragment link outside an SVG names the page's place.
        self.refused("full")
        feed = (self.sites["full"] / "_site/feed.xml").read_text(encoding="utf-8")
        entry = next(e for e in feed.split("<entry>") if "/essays/capabilities/" in e)
        self.assertNotIn("<svg", entry)
        self.assertIn("The figure is on the page.", entry)
        self.assertIn("A two-bar motif.", entry)
        self.assertNotRegex(entry, r'href="#')
        self.assertIn('href="https://', entry)

    def test_the_photograph_feed_the_map_and_the_stats(self):
        # X15: the feed's image is the URL the map's pins use, with the
        # page's alt text, escaped. MO1: a pin's thumbnail is its WebP rung.
        # H12: a photograph in a directory of its own is counted; a series'
        # landing is not. O08: a composition without words has a summary.
        files = {
            "content/photography/solo/index.md":
                "---\ntitle: Solo\ndate: 2026-05-06\ntags: [photography]\nphoto: solo.jpg\n"
                "alt: 'A \"quoted\" & ampersanded view'\n---\n",
            "content/photography/solo/solo.jpg": (FIXTURE / "content/photography/lone-frame.jpg").read_bytes(),
            # M07: a score as a portal's cover is marked for inversion.
            "content/tag-meta/notes.md": "---\ncover: /music/a-piece/scores/page-1.svg\n---\n",
            "content/music/b-piece/index.md":
                "---\ntitle: B Piece\ndate: 2026-03-01\nyear: 2026\ntags: [music]\n"
                "instrumentation: string quartet\nduration: ca. 5'\ncompleted: 1 March 2026\n"
                "category: chamber\n---\n",
        }
        def with_music(c):
            c["feeds"][0]["sections"] = [*c["feeds"][0]["sections"], "music"]
            c["feeds"].append({"path": "photography/feed.xml", "title": "Photographs",
                               "description": "New photographs.", "sections": ["photography"]})
            return c
        site = self.rebuilt("photo-feed", with_music, files) / "_site"
        photos = (site / "photography/feed.xml").read_text(encoding="utf-8")
        url = yaml.safe_load((FIXTURE / "site.yaml").read_text(encoding="utf-8"))["url"].rstrip("/")
        self.assertIn(f'<img src="{url}/photography/lone-frame.jpg" alt="Lone Frame">', photos)
        self.assertNotIn("/photography//photography/", photos)
        self.assertIn(f'<img src="{url}/photography/solo/solo.jpg" '
                      'alt="A &quot;quoted&quot; &amp; ampersanded view">', photos)
        self.assertNotIn('alt=""', photos)
        pins = json.loads((site / "photography/map.json").read_text(encoding="utf-8"))
        self.assertIn("/photography/fixture-series/one.w480.webp", [p.get("thumb") for p in pins])
        stats = (site / "stats/index.html").read_text(encoding="utf-8")
        # lone-frame, solo, and the series' three frames.
        self.assertRegex(stats, r"<dt>Photographs</dt><dd>5</dd>")
        self.assertIn('data-cover="/music/a-piece/scores/page-1.svg" data-cover-score>',
                      (site / "index.html").read_text(encoding="utf-8"))
        feed = (site / "feed.xml").read_text(encoding="utf-8")
        entry = next(e for e in feed.split("<entry>") if "/music/b-piece/" in e)
        self.assertIn("<p>For string quartet, ca. 5&#39;, completed 1 March 2026.</p>", entry)

    def test_the_build_page_counts_every_directory_and_says_when(self):
        # H10: build/Filters/ and the scripts' subdirectories are counted.
        # O06: the output table says it was counted mid-build.
        self.refused("full")
        page = (self.sites["full"] / "_site/build/index.html").read_text(encoding="utf-8")
        modules = [p for p in engine_path("build").rglob("*.hs")]
        self.assertTrue(any(p.parent.name == "Filters" for p in modules))
        lines = sum(len(p.read_text(encoding="utf-8").splitlines()) for p in modules)
        self.assertIn(f"{lines:,} lines across {len(modules)} files", page)
        self.assertIn("Counted mid-build", page)

    def test_a_feed_credits_an_entry_s_own_authors(self):
        self.refused("full")
        atom = "{http://www.w3.org/2005/Atom}"
        config = yaml.safe_load((self.sites["full"] / "site.yaml").read_text(encoding="utf-8"))
        feed = ElementTree.parse(self.sites["full"] / "_site/feed.xml").getroot()
        own = {entry.findtext(f"{atom}title"): [a.findtext(f"{atom}name") for a in entry.findall(f"{atom}author")]
               for entry in feed.findall(f"{atom}entry")}
        self.assertEqual(own["An Old Poem"], ["Ada Lovelace & Lord Byron"])
        self.assertEqual(own["Written Together"], ["Ada Lovelace", "Grace Hopper"])
        # The site's author alone: the feed's, which an entry without one has.
        self.assertEqual(own["A Poem"], [])
        self.assertEqual(feed.findtext(f"{atom}author/{atom}name"), config["author"])

    def test_a_site_that_turns_popups_off_lists_no_provider(self):
        switch_checks.popups_off(self.turned_off("popups"))

    def test_a_site_that_turns_code_off_has_neither_highlighting_nor_copy_buttons(self):
        switch_checks.code_off(self.turned_off("code"))

    def test_a_site_that_turns_math_off_keeps_its_tex_as_text(self):
        switch_checks.math_off(self.turned_off("math"))

    def test_a_site_that_turns_viz_off_runs_no_figure_and_loads_no_vega(self):
        # The essay still sets `viz: true`.
        switch_checks.viz_off(self.turned_off("viz"))

    def test_a_site_that_turns_the_pdf_viewer_off_links_to_its_pdfs(self):
        switch_checks.pdf_viewer_off(self.turned_off("pdf-viewer"))

    def test_a_site_that_turns_source_refs_off_links_no_source(self):
        # The essay still has an authored .source-ref link.
        switch_checks.source_refs_off(self.turned_off("source-refs"))

    def test_a_site_that_turns_code_refs_off_tags_no_link(self):
        # Its snapshots and their index are still in code-refs/.
        site = self.turned_off("code-refs")
        self.assertTrue((site / "code-refs/index.json").is_file())
        switch_checks.code_refs_off(site)

    def test_a_site_that_turns_epistemic_off_shows_no_profile(self):
        # The essay still has its status, confidence and the rest.
        switch_checks.epistemic_off(self.turned_off("epistemic"))

    def test_a_site_s_epistemic_figure_stands_at_the_head(self):
        # epistemic-figure: the mark as a seal or a dial at the right, one
        # link to the record at the foot, where the radar and every value are.
        radar = (self.sites["full"] / "_site" / switch_checks.CAPABILITIES).read_text(encoding="utf-8")
        for mark in ("data-standing", 'class="standing ', 'class="ep-record"', "meta-pagelink--standing", "data-mark"):
            self.assertNotIn(mark, radar)
        for figure in ("seal", "dial"):
            with self.subTest(figure=figure):
                site = self.rebuilt(f"figure-{figure}", lambda c: dict(c, **{"epistemic-figure": figure}))
                essay = (site / "_site" / switch_checks.CAPABILITIES).read_text(encoding="utf-8")
                self.assertIn('<div class="essay-frontmatter" data-standing>', essay)
                self.assertIn(f'<a class="standing standing--{figure}" href="#epistemic">', essay)
                self.assertNotIn("frontmatter-mark-slot--left", essay)
                self.assertEqual(essay.count("<figure class=\"frontmatter-mark frontmatter-mark--epistemic"), 1)
                self.assertLess(essay.index('class="ep-record"'), essay.index('class="ep-expanded"'))
                self.assertIn('<dt data-ep-term="peer-status">Peer status</dt>', essay)
                # The record: the figure with its six values in words as its
                # caption; then what it does not draw, the result's shape
                # (only a glyph on it) among them, but not the trust, which
                # it shows and names on hover.
                start = essay.index('class="ep-record"')
                record = essay[start:essay.index("</dl>", essay.index('class="ep-expanded"', start))]
                # The figure is described by its values written out: a
                # reader moving from figure to figure hears them too.
                self.assertIn('<div class="ep-figure" data-ep-term="trust"><figure class="frontmatter-mark '
                              'frontmatter-mark--epistemic" aria-describedby="ep-reading ep-orientation">', record)
                self.assertRegex(record, r'<p class="ep-reading" id="ep-reading"><span data-ep-term="confidence">70% confidence</span> '
                                         r'<span data-ep-term="importance"><span class="ep-dots">[^<]+</span> importance</span> '
                                         r'<span data-ep-term="evidence"><span class="ep-dots">[^<]+</span> evidence</span></p>')
                self.assertIn('<p class="ep-orientation" id="ep-orientation"><span data-ep-term="scope">broad scope</span> '
                              '<span data-ep-term="novelty">moderate novelty</span> '
                              '<span data-ep-term="practicality">low practicality</span></p>', record)
                self.assertRegex(record, r'<div class="ep-lists">\s*<dl class="ep-values">\s*'
                                         r'<dt data-ep-term="status">Status</dt><dd>Working</dd>\s*'
                                         r'<dt data-ep-term="result-shape">Result</dt><dd>mixed</dd>\s*'
                                         r'<dt data-ep-term="peer-status">Peer status</dt><dd>[^<]+</dd>\s*</dl>\s*'
                                         r'<dl class="ep-expanded">')
                for term in ("trust", "confidence", "importance", "evidence", "scope", "novelty", "practicality"):
                    self.assertNotIn(f'<dt data-ep-term="{term}">', record)
                self.assertEqual("seal-legend" in essay, figure == "seal")
                self.assertEqual("dial-disc" in essay, figure == "dial")
                # The page's links keep the record's in words, for where
                # the figure is not shown (focus mode); the authored mark
                # is marked for a link preview to take.
                self.assertNotIn('<a href="#epistemic">Epistemic</a>', essay)
                self.assertEqual(essay.count('<a href="#epistemic" class="meta-pagelink--standing">Epistemic</a>'), 1)
                self.assertEqual(essay.count('<svg data-mark="authored" x="'), 1)
                switch_checks.epistemic_on(site)

    def test_a_site_s_reader_settings_reach_the_page(self):
        # reader-settings: a meta for theme.js and settings.js, and a row of
        # the settings panel with a button for each option, named as a
        # theme is; none declared, neither.
        page = (self.sites["full"] / "_site" / switch_checks.CAPABILITIES).read_text(encoding="utf-8")
        for mark in ("ozy:setting", 'data-action="reader"'):
            self.assertNotIn(mark, page)
        settings = [{"id": "ground", "label": "Ground & grain", "options": ["grain", "plain", "soft-lamp"]},
                    {"id": "margin", "label": "Margin", "options": ["none", "thread"]}]
        site = self.rebuilt("reader-settings", lambda c: dict(c, **{"reader-settings": settings}))
        page = (site / "_site" / switch_checks.CAPABILITIES).read_text(encoding="utf-8")
        self.assertIn('<meta name="ozy:setting" content="ground" data-options="grain plain soft-lamp">', page)
        self.assertIn('<meta name="ozy:setting" content="margin" data-options="none thread">', page)
        self.assertLess(page.index('name="ozy:setting"'), page.index("/js/theme.js"))
        self.assertIn('<div class="settings-label">Ground &amp; grain</div>', page)
        self.assertEqual(re.findall(r'data-action="reader" data-setting="(\S+)" data-option="(\S+)">([^<]+)<', page),
                         [("ground", "grain", "Grain"), ("ground", "plain", "Plain"), ("ground", "soft-lamp", "Soft lamp"),
                          ("margin", "none", "None"), ("margin", "thread", "Thread")])
        self.assertLess(page.index('data-action="text-larger"'), page.index('data-action="reader"'))
        self.assertLess(page.index('data-action="reader"'), page.index('data-action="focus-mode"'))

    def test_a_site_that_turns_marks_off_leaves_the_slot_empty(self):
        # The essay's mark.svg is still beside it.
        switch_checks.marks_off(self.turned_off("marks"))

    def test_each_bundle_is_its_files_in_order(self):
        # What `site css-bundles` plans for each build: every file there,
        # the site's or else the engine's, and the bundle served is them,
        # as each is served alone, one after another.
        for build in self.builds:
            site = self.sites[build.name]
            plan = json.loads(subprocess.run([str(site_binary()), "css-bundles"], cwd=site, env=script_env(),
                                             capture_output=True, text=True, check=True).stdout)
            css = next((site / "_site/assets").iterdir()) / "css"
            for bundle, files in plan.items():
                with self.subTest(build=build.name, bundle=bundle):
                    for file in files:
                        self.assertTrue((site / f"static/css/{file}.css").is_file()
                                        or engine_path(f"static/css/{file}.css").is_file(), file)
                    self.assertEqual((css / f"{bundle}.css").read_text(),
                                     "\n".join((css / f"{file}.css").read_text() for file in files))

    def test_each_script_is_served_with_its_switches_modules(self):
        # What `site script-modules` plans for each build: the script as
        # it is, then each module the switches let in, the site's or else
        # the engine's, and no other module.
        for build in self.builds:
            site = self.sites[build.name]
            plan = json.loads(subprocess.run([str(site_binary()), "script-modules"], cwd=site, env=script_env(),
                                             capture_output=True, text=True, check=True).stdout)
            js = next((site / "_site/assets").iterdir()) / "js"
            for script, modules in plan.items():
                with self.subTest(build=build.name, script=script):
                    served = js / f"{script}.js"
                    if not served.is_file():
                        continue   # the script's own switch is off
                    def source(rel):
                        own = site / f"static/js/{rel}.js"
                        return (own if own.is_file() else engine_path(f"static/js/{rel}.js")).read_text()
                    self.assertEqual(served.read_text(), "\n".join([source(script)] + [source(m) for m in modules]))
                    self.assertFalse((js / script).exists(), "a module is published alone")
            self.assertIn("popups", plan)

    def test_a_page_s_own_stylesheets_are_its_alone(self):
        site = self.sites["minimal"]
        own = switch_checks.text(site, "short-page.html")
        self.assertRegex(own, r'<link rel="stylesheet" href="[./]*assets/[0-9a-f]{12}/css/short-page\.css">')
        for page in ("index.html", "essays/long/index.html"):
            self.assertNotIn("short-page.css", switch_checks.text(site, page))
        # A name that is no stylesheet stops the build.
        broken = self.sites["minimal"].with_name("minimal-missing-stylesheet")
        shutil.copytree(site, broken, symlinks=True, ignore=shutil.ignore_patterns("_site", "_cache"))
        page = broken / "content/short-page.md"
        page.write_text(page.read_text().replace("stylesheets: [short-page]", "stylesheets: [no-such-sheet]"))
        binary = str(site_binary())
        done = subprocess.run([binary, "build"], cwd=broken, capture_output=True, text=True, timeout=600,
                              env=script_env(SITE_ENV="production", SITE_ROOT=str(broken), SITE_BINARY=binary))
        self.assertNotEqual(done.returncode, 0)
        self.assertIn("stylesheets: no static/css/no-such-sheet.css", done.stdout + done.stderr)

    def test_core_styles_do_not_depend_on_optional_marks_or_math(self):
        # The core bundle is its files, the site's or else the engine's, as
        # each is served, in order; the minimal site's modules bundle has no
        # marks or exhibits, and it links no syntax styles.
        site = self.sites["minimal"]
        page = switch_checks.text(site, "essays/long/index.html")
        self.assertIn("/css/core.css", page)
        css = next((site / "_site/assets").iterdir()) / "css"
        core = ("tokens", "theme", "fonts", "reset", "layout", "typography", "nav", "toc", "metadata",
                "aftermatter", "collapse", "search", "callouts", "frontmatter", "images", "stage", "site")
        self.assertEqual((css / "core.css").read_text(),
                         "\n".join((css / f"{sheet}.css").read_text() for sheet in core))
        modules = (css / "modules.css").read_text() if (css / "modules.css").exists() else ""
        for sheet in ("marks", "exhibits"):
            self.assertNotIn((css / f"modules/{sheet}.css").read_text(), modules)
        self.assertNotIn("/css/modules/syntax.css", page)

    def test_a_site_that_turns_photography_off_has_no_frames_in_its_lists(self):
        # content/photography/ is still there, its flat file an ordinary
        # page, and its sidecars and the full build's stats still left.
        site = self.turned_off("photography")
        self.assertTrue((site / "_site/photography/lone-frame.html").is_file(), "the flat file was not built")
        switch_checks.photography_off(site)

    def test_a_site_that_turns_the_bibliography_off_shows_citations_as_written(self):
        # The essay still cites and names its further reading, and the
        # .bib is still there; /bibliography/ goes with it.
        site = self.turned_off("bibliography")
        self.assertTrue((site / "data/bibliography.bib").is_file())
        switch_checks.bibliography_off(site)
        switch_checks.bibliography_index_off(site)

    def test_a_site_that_turns_similar_links_off_lists_none(self):
        # data/similar-links.json and the footer files are still there.
        site = self.turned_off("similar-links")
        self.assertIn('"related":[{', (site / "data/footer/%2Fessays%2Flong%2F.json").read_text(encoding="utf-8"))
        switch_checks.similar_links_off(site)

    def test_a_site_that_turns_dingbats_off_names_no_ornament(self):
        # The essay still sets `dingbat:`.
        switch_checks.dingbats_off(self.turned_off("dingbats"))

    def test_a_site_that_turns_vita_off_renders_no_cv(self):
        # yaml-source/ and content/cv.md are still there.
        switch_checks.vita_off(self.turned_off("vita"))

    def test_the_cv_s_latex_keeps_its_dashes_and_its_links_urls(self):
        # "---" ran after "--" and came out "&ndash;-", and a link's URL went
        # through the substitutions with its text: a "~" in it became
        # "&nbsp;" (audit 2026-12-08, H15).
        data = (FIXTURE / "yaml-source/data/education.yml").read_text(encoding="utf-8")
        degree = r"B.A., Examples---with \href{https://example.org/~a--b}{the~list--two}"
        changed = data.replace("degree: B.A., Examples", f"degree: '{degree}'")
        self.assertNotEqual(changed, data)
        site = self.rebuilt("vita-latex", lambda config: config, {"yaml-source/data/education.yml": changed})
        html = switch_checks.text(site, "cv.html")
        self.assertIn('B.A., Examples&mdash;with <a href="https://example.org/~a--b">the&nbsp;list&ndash;two</a>', html)

    def test_a_non_ascii_page_and_a_spaced_keyword_keep_their_names(self):
        # random-pages.json and epistemic-meta.json unpacked Aeson's bytes, so
        # "café" came out "cafÃ©"; a keyword went into its page's path as
        # written, spaces and capitals (audit 2026-12-08, H16).
        essay = ("---\ntitle: Café Keys\ndate: 2026-03-22\ntags: [notes]\n"
                 "keywords: [Graph Theory]\nstatus: Working\n---\n\nA page with a keyword.\n")
        site = self.rebuilt("utf8-keywords", lambda config: config, {"content/essays/café-keys.md": essay})
        out = site / "_site"
        self.assertIn("/essays/café-keys.html", json.loads((out / "random-pages.json").read_text(encoding="utf-8")))
        self.assertIn("/essays/café-keys.html", json.loads((out / "data/epistemic-meta.json").read_text(encoding="utf-8")))
        self.assertTrue((out / "bibliography/graph-theory/index.html").is_file())
        self.assertFalse((out / "bibliography/Graph Theory").exists())
        self.assertRegex(switch_checks.text(site, "essays/café-keys.html"),
                         r'<a class="meta-keyword" href="(\.\./)*/?bibliography/graph-theory/">Graph Theory</a>')

    def test_a_page_that_opens_with_code_is_described_by_its_first_paragraph(self):
        # The description's search for a <p> stopped at the first <pre>
        # (or <picture>, <path>), and such a page had none (audit
        # 2026-12-08, H18).
        essay = ("---\ntitle: Code First\ndate: 2026-03-23\ntags: [notes]\n---\n\n"
                 "```\nx = 1\n```\n\nThe prose after the code, which the description quotes.\n")
        site = self.rebuilt("code-first", lambda config: config, {"content/essays/code-first.md": essay})
        self.assertIn('<meta name="description" content="The prose after the code, which the description quotes.">',
                      switch_checks.text(site, "essays/code-first.html"))

    def test_a_blank_subtitle_or_abstract_is_no_subtitle_or_abstract(self):
        # subtitle: "" gave an empty <p class="essay-subtitle"> (audit
        # 2026-12-08, C09), and abstract: "" an empty abstract row.
        essay = ('---\ntitle: Blank Fields\nsubtitle: ""\nabstract: "  "\ndate: 2026-03-24\n'
                 'tags: [notes]\n---\n\nThe body, and the only prose here.\n')
        site = self.rebuilt("blank-fields", lambda config: config, {"content/essays/blank-fields.md": essay})
        html = switch_checks.text(site, "essays/blank-fields.html")
        self.assertNotIn('class="essay-subtitle"', html)
        self.assertNotIn("meta-description", html)

    def test_a_poets_page_does_not_give_the_poems_date_as_its_lastmod(self):
        # A reprinted poem's date: is the poem's (1609), and the sitemap gave
        # it as the page's last change; it gives the newest history: date,
        # or none (audit 2026-12-08, X14).
        poem = "---\ntitle: {t}\ndate: 1609-05-20\npoet: A Poet\nlicense: Public domain\ntags: [poetry]\n{h}---\n\nA line.\n"
        site = self.rebuilt("poet-lastmod", lambda config: config, {
            "content/poetry/kept.md": poem.format(t="Kept", h='history:\n  - date: "2026-03-17"\n  - date: "2026-05-01"\n'),
            "content/poetry/bare.md": poem.format(t="Bare", h="")})
        sitemap = (site / "_site/sitemap.xml").read_text(encoding="utf-8")
        rows = dict(re.findall(r"<loc>[^<]*/poetry/(\w+)\.html</loc>\s*(?:<lastmod>([^<]*)</lastmod>)?", sitemap))
        self.assertEqual(rows.get("kept"), "2026-05-01")
        self.assertIn("bare", rows)
        self.assertEqual(rows["bare"], "")
        self.assertNotIn("1609", sitemap)

    def test_an_essays_own_bibliography_is_read_and_a_withheld_drafts_is_not(self):
        # /bibliography/ reads each published essay's .bib beside it (H09);
        # a draft's is listed while the rules run, before its rules are
        # withheld, and a keyword page reads every entry it is given: the
        # draft's keywords had pages (review of H09). A keyword page's
        # name is escaped as the links to it are (H16).
        entry = "@article{{{key},\n  author = {{Example, Author}},\n  title = {{{title}}},\n" \
                "  journal = {{Probe}},\n  year = {{2026}},\n  keywords = {{{kw}}}\n}}\n"
        page = "---\ntitle: {title}\ndate: 2026-03-25\ntags: [notes]\n{extra}---\n\nA body.\n"
        site = self.rebuilt("colocated-bibs", lambda config: config, {
            "content/essays/open/index.md": page.format(title="Open", extra=""),
            "content/essays/open/refs.bib": entry.format(key="open2026", title="Read", kw="Proofs & Refutations"),
            "content/essays/held/index.md": page.format(title="Held", extra="draft: true\n"),
            "content/essays/held/refs.bib": entry.format(key="held2026", title="Withheld", kw="Withheld Topic")})
        out = site / "_site"
        keyword = out / "bibliography/proofs-refutations/index.html"
        self.assertTrue(keyword.is_file())
        html = keyword.read_text(encoding="utf-8")
        self.assertIn("Proofs &amp; Refutations", html)
        self.assertNotIn("Proofs & Refutations", html)
        self.assertFalse((out / "bibliography/withheld-topic").exists())
        for built in (out / "bibliography").rglob("*.html"):
            with self.subTest(page=str(built.relative_to(out))):
                self.assertNotIn("held2026", built.read_text(encoding="utf-8"))

    def test_keywords_one_slug_apart_stop_only_a_site_that_makes_their_pages(self):
        # Two keywords with one address fail the build where the pages are
        # made; with bibliography-index off there are none to collide
        # (review of H16).
        page = "---\ntitle: {t}\ndate: 2026-03-26\ntags: [notes]\nkeywords: [{k}]\n---\n\nA body.\n"
        files = {"content/essays/kw-a.md": page.format(t="A", k="Graph Theory"),
                 "content/essays/kw-b.md": page.format(t="B", k="graph-theory")}
        off = lambda config: fixture_variants.switched(config, fixture_variants.settle(
            dict(config["switches"], **{"bibliography-index": False}), fixture_variants.registry()))
        self.rebuilt("slug-collision-off", off, files)   # builds
        with self.assertRaises(AssertionError) as failed:
            self.rebuilt("slug-collision-on", lambda config: config, files)
        self.assertIn("have one bibliography address", str(failed.exception))

    def test_a_backlink_shows_its_sources_title_as_the_source_does(self):
        # The title is HTML, as every template emits it; the backlink
        # escaped it, and a reader saw "&lt;em&gt;" (audit 2026-12-08, H08).
        # Backlinks come from make build's first pass: footer-data, then
        # the build again, as make build's stage 2.
        linking = ("---\ntitle: \"Legacy of <em>Notes</em>\"\ndate: 2026-03-27\ntags: [notes]\n---\n\n"
                   "A page that links [the long essay](/essays/long/) from its body.\n")
        site = self.rebuilt("backlink-title", lambda config: config, {"content/essays/legacy.md": linking})
        env = script_env(SITE_ENV="production", SITE_ROOT=str(site), SITE_BINARY=str(site_binary()))
        for step in (["footer-data"], ["build"]):
            done = subprocess.run([str(site_binary()), *step], cwd=site, env=env,
                                  capture_output=True, text=True, timeout=600)
            self.assertEqual(done.returncode, 0, done.stdout[-2000:] + done.stderr)
        html = switch_checks.text(site, "essays/long/index.html")
        sources = re.findall(r'<a class="backlink-source" href="[^"]*legacy[^"]*">(.*?)</a>', html, re.S)
        self.assertEqual(sources, ["Legacy of <em>Notes</em>"])

    def test_a_site_that_turns_commonplace_off_has_an_ordinary_page(self):
        site = self.turned_off("commonplace")
        self.assertTrue((site / "_site/commonplace.html").is_file(), "content/commonplace.md was not built")
        switch_checks.commonplace_off(site)

    def test_a_site_that_turns_now_off_has_no_now_page(self):
        switch_checks.now_off(self.turned_off("now"))

    def test_a_site_that_turns_the_signature_link_off_links_no_signature(self):
        # Signing is a make stage, which the minimal build's make sign shows
        # off; the link is the generator's.
        switch_checks.signature_link_off(self.turned_off("signature-link"))

    def test_a_site_that_turns_the_build_and_stats_pages_off_builds_neither(self):
        switch_checks.build_page_off(self.turned_off("build-page"))
        switch_checks.stats_page_off(self.turned_off("stats-page"))

    def test_the_version_history_lists_every_entry(self):
        # All five, newest first, in one list: none folded at the build.
        # Where the history stands beside the record or the map,
        # js/version-history.js folds what runs past them, on the screen
        # only (tests/test_browser_page_map.py).
        essay = switch_checks.text(self.sites["full"], "essays/long/index.html")
        start = essay.index('id="version-history"')
        section = essay[start:essay.index("</div>", start)]
        dates = re.findall(r'<li class="date-hover" data-date-start="([0-9-]+)">', section)
        self.assertEqual(dates, ["2026-01-20", "2026-01-18", "2026-01-17", "2026-01-16", "2026-01-15"])
        self.assertEqual(section.count("<ul"), 1)
        self.assertNotIn("<details", section)
        self.assertRegex(section, r'<script src="[^"]*/js/version-history\.js" defer></script>')

    def test_a_site_that_turns_the_footer_build_time_off_shows_none(self):
        # The stamp is a make stage, which the minimal build's make shows
        # off; the footer's span is the generator's.
        site = self.turned_off("footer-build-time")
        stamped = [p.name for p in switch_checks.pages(site) if "data-build-time" in p.read_text(encoding="utf-8")]
        self.assertEqual(stamped, [])

    def test_a_site_that_turns_tag_pages_off_links_none(self):
        # The full build's library, /stats/ and /build/ name tags too, and
        # /stats/ and /build/ still count them.
        site = self.turned_off("tag-pages")
        switch_checks.tag_pages_off(site)
        for page in ("stats/index.html", "build/index.html"):
            html = switch_checks.text(site, page)
            self.assertIn("Unique tags</dt><dd>1</dd>", html, page)
            self.assertIn(f"<td>{switch_checks.TAGGED}</td>", html, page)

    def test_a_site_that_turns_authors_off_links_no_author_page(self):
        # The full build's photography and music pages have bylines too.
        switch_checks.authors_off(self.turned_off("authors"))

    def test_a_site_that_turns_the_bibliography_index_off_links_no_keyword(self):
        # Its works are still cited, its keywords still named.
        switch_checks.bibliography_index_off(self.turned_off("bibliography-index"))

    def test_a_site_that_turns_the_library_off_builds_none(self):
        # Its intro, content/library.md, is left unbuilt.
        site = self.turned_off("library")
        self.assertTrue((site / "content/library.md").is_file())
        switch_checks.library_off(site)

    def test_a_site_that_turns_the_toolbar_off_loses_annotations_too(self):
        # Annotations are made through the toolbar (their needs).
        site = self.turned_off("selection-toolbar")
        switch_checks.selection_toolbar_off(site)
        switch_checks.annotations_off(site)

    def test_a_site_that_turns_new_off_links_no_new_page(self):
        # The full build's essay draws both its marks, the divider's and
        # its aftermatter's, without a link.
        switch_checks.new_off(self.turned_off("new"))

    def test_the_catalog_links_each_work_by_its_address(self):
        # Not by its file: /music/ linked …/index.html (audit 2026-12-08, M09).
        html = (self.sites["full"] / "_site/music/index.html").read_text(encoding="utf-8")
        links = re.findall(r'class="(?:shelf-spine|shelf-faceout|cat-work-row)" href="([^"]+)"', html)
        self.assertTrue(links)
        for href in links:
            with self.subTest(href=href):
                self.assertTrue(href.endswith("/"), href)

    def test_the_blog_s_landing_describes_itself_not_its_first_post(self):
        # Left to siteCtx's fallback, its description was the newest post's
        # opening paragraph (audit 2026-12-08, O10).
        html = switch_checks.text(self.sites["full"], "blog/index.html")
        self.assertIn('<meta name="description" content="Every post published here, newest first.">', html)

    def test_a_site_that_turns_music_off_keeps_none_of_it(self):
        # Its works still in content/music/: no work, reader or score of
        # theirs is built, nor listed anywhere.
        site = self.turned_off("music")
        self.assertTrue((site / "content/music" / switch_checks.PIECE / "index.md").is_file())
        switch_checks.music_off(site)

    def test_its_search_page_has_a_search_box(self):
        # search.js fills #search whatever the search switches: keyword
        # search is every site's. A prototype starts from this page.
        for build in self.builds:
            with self.subTest(build=build.name):
                self.refused(build.name)
                self.assertIn('id="search"', switch_checks.text(self.sites[build.name], "search.html"))

    def test_every_page_its_routes_name_is_built(self):
        # But a page a switch the build has off publishes (its registry
        # routes).
        owners = {route: name for name, spec in fixture_variants.registry().items()
                  for route in spec.get("routes") or []}
        builds = {b.name: b for b in self.builds}
        for name in ("minimal", "full"):
            with self.subTest(build=name):
                site = self.sites[name]
                routes = load_tool("browser/routes.py", "fixture_routes").Routes(site)
                not_found = routes.role("not-found")   # its own document is meant to 404
                off = {route for route, owner in owners.items() if not builds[name].switches[owner]}
                # And a page of a kind the build has off (the fixture's routes
                # are one list for both profiles).
                kinds = load_tool("browser/routes.py", "fixture_routes").KINDS
                off |= {routes.pages[page] for kind, page in routes.kinds.items()
                        if kinds[kind].switch and not builds[name].switches[kinds[kind].switch]}
                missing = [path for path in routes.pages.values() if path != not_found and path not in off
                           and not (site / "_site" / path.lstrip("/")
                                    / ("index.html" if path.endswith("/") else "")).is_file()]
                self.assertEqual(missing, [])

    def test_its_routes_name_a_page_of_every_kind_it_builds(self):
        for name in ("minimal", "full"):
            with self.subTest(build=name):
                site, switches = self.sites[name], {b.name: b for b in self.builds}[name].switches
                routes = load_tool("browser/routes.py", "fixture_routes").Routes(site)
                self.assertEqual(routes.uncovered(switches, shared=True), [])

                def built(path: str) -> Path:
                    return site / "_site" / path.lstrip("/") / ("index.html" if path.endswith("/") else "")

                self.assertEqual(routes.misnamed(built, switches), [])

    def test_a_role_s_page_has_what_the_role_is_for(self):
        # The list said the fixture had no essay with a peer status and none
        # with display maths, while its capabilities essay had both, so three
        # browser modules had nothing to run on here (audit 2026-12-24, T-6).
        # What each asks of its page, as the build writes it
        # (test_browser_popup_kinds and test_browser_font_tokens; test_browser_gallery).
        site = self.sites["full"]
        routes = load_tool("browser/routes.py", "fixture_routes").Routes(site)
        needs = {"essay-peer-reviewed": lambda html: 'data-ep-term="peer-status"' in html,
                 "essay-gallery": lambda html: html.count('class="math display"') > 5}
        for role, has in needs.items():
            with self.subTest(role=role):
                path = routes.role(role)
                self.assertTrue(has(switch_checks.text(site, path.lstrip("/") + "index.html")), path)

    def test_a_page_of_each_kind_is_of_no_other(self):
        # So a kind's name can't stand on another's page: each page is one
        # kind, its own, in the build with the most kinds.
        site = self.sites["full"]
        switches = {b.name: b for b in self.builds}["full"].switches
        routes = load_tool("browser/routes.py", "fixture_routes").Routes(site)
        for kind, page in sorted(routes.kinds.items()):
            if kind != "not-found":
                with self.subTest(kind=kind):
                    path = routes.pages[page]
                    file = site / "_site" / path.lstrip("/") / ("index.html" if path.endswith("/") else "")
                    self.assertEqual(routes.kinds_of(path, file.read_text(encoding="utf-8"), switches), {kind})
        # An entry in a collection is its section's kind, as the flat one is.
        first = "/poetry/a-set/first.html"
        self.assertEqual(routes.kinds_of(first, switch_checks.text(site, first[1:]), switches), {"poem"})

    def test_a_path_a_switch_leaves_free_is_a_tag_s(self):
        # With stats-page off a tag `stats` has /stats/ (test_route_check): its
        # page is a tag's, with the generator's own route table agreeing.
        tagged = "---\ntitle: Tagged\ndate: 2026-01-01\ntags: [stats]\n---\n\nBody.\n"
        routes_yaml = "pages: {stats-tag: /stats/}\nkinds: {tag: stats-tag}\n"
        site = self.rebuilt("full-stats-tag", lambda config: fixture_variants.switched(config, fixture_variants.settle(
                                dict(config["switches"], **{"stats-page": False}), fixture_variants.registry())),
                            files={"content/essays/tagged-stats.md": tagged, "tests/routes.yaml": routes_yaml})
        switches = yaml.safe_load((site / "site.yaml").read_text(encoding="utf-8"))["switches"]
        routes = load_tool("browser/routes.py", "fixture_routes").Routes(site)
        html = switch_checks.text(site, "stats/index.html")
        self.assertEqual(routes.kinds_of("/stats/", html, switches), {"tag"})
        self.assertEqual(routes.misnamed(lambda path: site / "_site" / path.lstrip("/") / "index.html", switches), [])

    def test_each_page_preloads_the_fonts_site_yaml_names(self):
        # The fixture names none, and a site's list is emitted as written,
        # in order, before the stylesheets (head.html).
        preload = re.compile(r'<link rel="preload" href="[./]*fonts/([^"]+)" as="font" type="font/woff2" crossorigin>')
        for page in ("index.html", "essays/long/index.html"):
            self.assertEqual(preload.findall(switch_checks.text(self.sites["full"], page)), [], page)
        site = self.rebuilt("full-preloads", lambda config: dict(config, **{"font-preloads": ["/fonts/a.woff2", "/fonts/b.woff2"]}))
        for page in ("index.html", "essays/long/index.html", "poetry/a-poem.html", "photography/index.html"):
            with self.subTest(page=page):
                html = switch_checks.text(site, page)
                self.assertEqual(preload.findall(html), ["a.woff2", "b.woff2"])
                self.assertLess(html.index("fonts/b.woff2"), html.index("css/core.css"))

    def test_the_math_face_is_preloaded_only_where_there_is_maths(self):
        # It has no size-matched fallback: an essay's abstract rewrapped
        # when it arrived, CLS 0.25 at 1440 px (2026-12-09).
        preload = re.compile(r'<link rel="preload" href="[./]*fonts/([^"]+)" as="font" type="font/woff2" crossorigin>')
        site = self.rebuilt("math-preloads", lambda config: dict(config, **{
            "font-preloads": ["/fonts/a.woff2"], "math-font-preloads": ["/fonts/math.woff2"]}))
        self.assertEqual(preload.findall(switch_checks.text(site, "essays/capabilities/index.html")),
                         ["a.woff2", "math.woff2"])
        for page in ("index.html", "essays/long/index.html"):
            with self.subTest(page=page):
                self.assertEqual(preload.findall(switch_checks.text(site, page)), ["a.woff2"])

    def test_a_post_s_footer_stands_after_its_main_where_search_skips_it(self):
        # Its backlinks, Related list and epistemic record stood inside
        # <main data-pagefind-body>, so the search index took another
        # page's quoted words as the post's (audit 2026-12-08, batch 3
        # review). An essay's footer is outside it, and so is this. The
        # record stands in for the three: backlinks come from make build's
        # first pass, which these builds do not run.
        post = ("---\ntitle: Weighed\ndate: 2026-03-21\ntags: [notes]\nstatus: Working\n---\n\n"
                "A post with an epistemic profile.\n")
        # A post under a license of its own, and nothing else for a footer:
        # the statement was in its <head> alone (audit 2026-12-24, H3-2).
        reserved = ("---\ntitle: Reserved\ndate: 2026-03-22\ntags: [notes]\n"
                    'license: "All rights reserved"\n---\n\nA post under its own license.\n')
        site = self.rebuilt("post-footer", lambda config: config,
                            {"content/blog/weighed.md": post, "content/blog/reserved.md": reserved})
        html = switch_checks.text(site, "blog/weighed.html")
        main_end = html.index("</main>")
        footer = html.index('<section class="page-meta-footer"')
        self.assertGreater(footer, main_end)
        self.assertGreater(html.index('id="epistemic"'), footer)
        self.assertIn('data-pagefind-ignore="all"', html[footer:html.index(">", footer)])
        # A section, not a <footer>: outside <main> that would be a second
        # contentinfo landmark beside the site's.
        self.assertNotIn('<footer class="page-meta-footer"', html)
        self.assertNotIn('id="rights"', html)
        html = switch_checks.text(site, "blog/reserved.html")
        footer = html.index('<section class="page-meta-footer"')
        self.assertGreater(footer, html.index("</main>"))
        self.assertEqual(html.count('<section class="page-meta-footer"'), 1)
        record = re.search(r'id="rights">\s*<h2 class="visually-hidden">Rights</h2>\s*<p>(.*?)</p>', html[footer:], re.S)
        self.assertEqual(record.group(1), "\u00a9 2026 Example Author. All rights reserved.")
        self.assertEqual(html.count("<section") - html.count("</section>"), 0)
        # A post with neither has no footer at all.
        self.assertNotIn("page-meta-footer", switch_checks.text(site, "blog/note-01.html"))

    def test_a_footer_s_sections_are_written_once_for_every_page_that_has_them(self):
        # Further reading, bibliography, backlinks and Related were written
        # out in the essay's footer and again in the post's, and backlinks a
        # third time on a photograph; the copies had drifted (audit
        # 2026-12-24, H3-2). They are partials now (footer-sections.html,
        # footer-backlinks.html), and each kind of page shows what they give
        # it. Backlinks come from make build's first pass, which these
        # builds do not run, so each page's footer file is given one here.
        entry = {"title": "A Page That Links Here", "url": "/essays/short.html", "abstract": "", "fragment": "",
                 "sentence": "It links here.", "paragraph": "It links here."}
        pages = {"essays/long/index.html": "%2Fessays%2Flong%2F.json", "blog/note-01.html": "%2Fblog%2Fnote-01.json",
                 "photography/lone-frame.html": "%2Fphotography%2Flone-frame.json"}
        files = {}
        for name in pages.values():
            kept = self.sites["full"] / "data/footer" / name
            had = json.loads(kept.read_text(encoding="utf-8")) if kept.exists() else {"related": []}
            files[f"data/footer/{name}"] = json.dumps(dict(had, backlinks=[entry]))
        site = self.rebuilt("footer-sections", lambda config: config, files)
        for page in pages:
            with self.subTest(page=page):
                soup = BeautifulSoup(switch_checks.text(site, page), "html.parser")
                footer, = soup.select(".page-meta-footer")
                section, = soup.select("#backlinks")
                self.assertIn(footer, section.parents)
                self.assertEqual(section.get("class"), ["meta-footer-full", "meta-footer-backlinks"])
                heading = soup.find(id=section["aria-labelledby"])
                self.assertEqual(heading.get_text(strip=True), "Backlinks")
                self.assertIn("A Page That Links Here", section.get_text())
                self.assertEqual(footer.get("data-pagefind-ignore"), "all")
                self.assertIsNone(footer.find_parent(attrs={"data-pagefind-body": True})
                                  if footer.name == "section" else None)
                # A photograph's sits inside its #markdownBody under the h1,
                # where an h2 would be a section of the page's prose.
                self.assertEqual(heading.name, "h3" if page.startswith("photography/") else "h2")
        for page in ("essays/long/index.html", "blog/note-01.html"):
            with self.subTest(order=page):
                soup = BeautifulSoup(switch_checks.text(site, page), "html.parser")
                full = [node.get("id") for node in soup.select(".page-meta-footer > .meta-footer-full")]
                order = [name for name in ("further-reading", "bibliography", "backlinks", "similar-links")
                         if name in full]
                self.assertEqual(full, order)
                self.assertIn("backlinks", full)
        essay = [node.get("id") for node in BeautifulSoup(
            switch_checks.text(site, "essays/long/index.html"), "html.parser").select(".meta-footer-full")]
        self.assertEqual(essay[:1], ["further-reading"], essay)

    def test_no_template_writes_a_footer_section_of_its_own(self):
        owners = {'id="further-reading"': "partials/footer-sections.html",
                  'id="bibliography"': "partials/footer-sections.html",
                  'id="similar-links"': "partials/footer-sections.html",
                  'id="backlinks"': "partials/footer-backlinks.html"}
        templates = sorted((ENGINE / "templates").rglob("*.html"))
        for mark, owner in owners.items():
            with self.subTest(mark=mark):
                found = [str(t.relative_to(ENGINE / "templates")) for t in templates
                         if mark in t.read_text(encoding="utf-8")]
                self.assertEqual(found, [owner])

    def test_its_override_stands_in_for_the_engine_s(self):
        essay = (self.sites["minimal"] / "_site/essays/long/index.html").read_text(encoding="utf-8")
        self.assertIn("fixture-ornament", essay)

    def test_its_banner_stands_between_the_menu_and_the_page_on_every_page_but_a_score_reader(self):
        # templates/partials/banner.html, empty in the engine: the fixture's
        # is on each page default.html renders, once, after the menu's
        # header and before the page shell, with the fields its entry gives.
        # A score reader has its own shell and no menu, and so no banner,
        # though the site's scripts load there (the test above).
        banner = '<header class="fixture-banner" role="presentation" data-pagefind-ignore="all"><h1>Example Site</h1></header>'
        for name in ("full", "minimal"):
            with self.subTest(build=name):
                self.refused(name)
                site = self.sites[name] / "_site"
                pages = [p for p in site.rglob("*.html") if 'name="ozy:assets"' in p.read_text(encoding="utf-8")]
                readers = [p for p in pages if p.relative_to(site).parts[0] == "music" and p.parent.name == "score"]
                self.assertEqual(bool(readers), name == "full")       # the minimal profile has no music
                self.assertGreater(len(pages), len(readers))
                for page in pages:
                    html = page.read_text(encoding="utf-8")
                    if page in readers:
                        self.assertNotIn("fixture-banner", html, page)
                        continue
                    self.assertEqual(html.count('class="fixture-banner"'), 1, page)
                    self.assertIn('<div class="banner-slot">' + banner + '</div><div class="page-shell">',
                                  html.replace("\n", ""), page)
                    # The first header to close is the menu's.
                    self.assertLess(html.index("</header>"), html.index(banner), page)

    def test_a_banner_s_heading_is_not_a_page_s_title_in_either_search_index(self):
        # The fixture's banner holds an <h1>, before the essay's own in the
        # page. Pagefind's result for the essay (its fragment's meta.title)
        # and the semantic index's (tools/embed.py's extraction) both give
        # the essay's title: the banner carries data-pagefind-ignore="all".
        self.refused("full")
        site = self.sites["full"] / "_site"
        essay = (site / "essays/long/index.html").read_text(encoding="utf-8")
        self.assertLess(essay.index("<h1>Example Site</h1>"), essay.index("A Long Essay</h1>"))
        titles = {}
        for fragment in (site / "pagefind/fragment").glob("*.pf_fragment"):
            data = gzip.decompress(fragment.read_bytes())
            entry = json.loads(data[data.index(b"{"):])
            titles[entry["url"]] = entry["meta"].get("title")
        self.assertEqual(titles.get("/essays/long/"), "A Long Essay")
        self.assertNotIn("Example Site", titles.values())
        try:
            embed = load_tool("embed.py", "embed_for_the_fixture")
        except ImportError as exc:                  # numpy or bs4 missing: no .venv
            self.skipTest(f"embed.py's dependencies are not installed: {exc}")
        with unittest.mock.patch.object(embed, "SITE_DIR", site):
            page, passages = embed.extract_document(site / "essays/long/index.html")
        self.assertEqual(page["title"], "A Long Essay")
        self.assertNotIn("Example Site", {p["title"] for p in passages} | {p["heading"] for p in passages})


if __name__ == "__main__":
    unittest.main()
