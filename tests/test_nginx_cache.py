"""The test server's Cache-Control is the site's nginx's.

tools/browser/serve.py --cache answers with the headers that drive a
browser's cache, for the tests of a warm cache across a deploy. It had a
table of its own, copied from one site's nginx/static-assets.conf, and the
copy fell behind: /pdfjs/ and /transformers/ scripts an hour for nginx's
week, the model, Pagefind's hashed index, recordings and PDFs no-cache for
nginx's month, year and day, and /archive/ and /source/ an hour for nginx's
no-cache (audit 2026-12-24, X-2). tools/browser/nginx_cache.py reads the
site's server block and chooses a location as nginx does.

Checked: nginx's choice among locations (exact, longest prefix, ^~, the
first regular expression, nested ones), which headers a level inherits,
`always`, includes, comments and quoting, on a scratch configuration; a
directory of configuration with no server block (the engine's defaults) and
with two (refused); serve.py's answers from such a directory; and that the
site's own rules (its nginx/, or the defaults) read and say what the deploy
tests rest on: a version's files kept, a page asked for again.

    python -m unittest tests.test_nginx_cache -v
"""

from __future__ import annotations

import http.client
import importlib.util
import json
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

from tests._helpers import SITE_ROOT, engine_path

spec = importlib.util.spec_from_file_location("nginx_cache", engine_path("tools/browser/nginx_cache.py"))
nginx_cache = importlib.util.module_from_spec(spec)
sys.modules["nginx_cache"] = nginx_cache
spec.loader.exec_module(nginx_cache)

YEAR, WEEK, DAY, HOUR = (f"public, max-age={n}" for n in (31536000, 604800, 86400, 3600))

# A vhost in the shape of a real one: a server with a root that includes
# its snippets, beside servers that have none.
VHOST = r"""
# The site.   { not a block; nor is this: "location / {" }
server {
    listen 443 ssl;
    server_name example.org;
    root /srv/http/example.org;
    include /etc/letsencrypt/options-ssl-nginx.conf;   # not ours: passed over
    include snippets/security.conf;
    include snippets/assets.conf;

    location = /papers/old.pdf { return 301 /essays/new.pdf; }
    location ~ ^/retired(?:/(?:index\.html)?)?$ { return 301 /; }
    location / {
        include snippets/security.conf;
        add_header Cache-Control "no-cache";
        try_files $uri $uri/ $uri.html =404;
    }
    location = /404.html {
        internal;
        add_header Cache-Control 'no-cache' always;
    }
    location ^~ /archive/ {
        add_header Cache-Control "no-cache";
        location ~ ^/archive/[^/]+/snapshot\.html$ {
            add_header X-Robots-Tag "noindex";
        }
        location ~ \.woff2$ { add_header Cache-Control "public, max-age=60"; }
    }
    location /docs/ { add_header Cache-Control "public, max-age=120"; }
    location /docs/api/ { }
    location @fallback { add_header Cache-Control "never"; }
}
server {
    listen 80;
    server_name example.org;
    location / { return 301 https://example.org$request_uri; }
}
"""
SECURITY = 'add_header X-Content-Type-Options "nosniff" always;\n'
ASSETS = r"""
location ^~ /assets/ { add_header Cache-Control "public, max-age=31536000, immutable"; }
location ^~ /fonts/ {
    include snippets/security.conf;
    add_header Cache-Control "public, max-age=604800, must-revalidate";
}
location ~ ^/pagefind/(?:fragment|index)/[^/]+$ { add_header Cache-Control "public, max-age=31536000, immutable"; }
location ~* \.(?:mp3|pdf)$ { add_header Cache-Control "public, max-age=86400, must-revalidate"; }
location ~* \.(?:css|js|svg|png|woff2?)$ { add_header Cache-Control "public, max-age=3600, must-revalidate"; }
"""
OTHER = "server { listen 443 ssl; server_name git.example.org; location / { proxy_pass http://127.0.0.1:3000; } }\n"

# path, the header on a 200, the header on a 404 (always-marked headers only).
ANSWERS = [
    ("/",                                "no-cache", None),
    ("/essays/a.html",                   "no-cache", None),
    ("/essays/a",                        "no-cache", None),
    ("/essays/",                         "no-cache", None),            # its index.html
    ("/data/a.json",                     "no-cache", None),
    ("/assets/1a2b/js/utils.js",         f"{YEAR}, immutable", None),  # ^~ before the .js expression
    ("/fonts/serif.woff2",               f"{WEEK}, must-revalidate", None),
    ("/pagefind/index/en_1a2b.pf_index", f"{YEAR}, immutable", None),
    ("/pagefind/pagefind.js",            f"{HOUR}, must-revalidate", None),
    ("/music/a/realization.mp3",         f"{DAY}, must-revalidate", None),
    ("/essays/a.PDF",                    f"{DAY}, must-revalidate", None),   # ~* is in any case
    ("/essays/a.pdf.js",                 f"{HOUR}, must-revalidate", None),
    ("/images/a.svg",                    f"{HOUR}, must-revalidate", None),
    ("/archive/a/",                      "no-cache", None),
    ("/archive/a/figure.png",            "no-cache", None),            # ^~: the .png expression is not tried
    ("/archive/a/snapshot.html",         None, None),                  # adds a header of its own, and no Cache-Control
    ("/archive/a/face.woff2",            "public, max-age=60", None),  # nested, after the first nested one fails
    ("/docs/a.html",                     "public, max-age=120", None),
    ("/docs/a.css",                      f"{HOUR}, must-revalidate", None),   # a plain prefix gives way to an expression
    ("/docs/api/a.html",                 None, None),                  # the longer prefix: adds nothing, inherits nothing sent
    ("/papers/old.pdf",                  None, None),                  # exact, before the .pdf expression
    ("/retired/",                        None, None),
    ("/404.html",                        "no-cache", "no-cache"),
]


def scratch(top: Path, **files: str) -> Path:
    directory = top / "nginx"
    directory.mkdir()
    for name, text in files.items():
        (directory / f"{name}.conf").write_text(text, encoding="utf-8")
    return directory


class Reading(unittest.TestCase):
    def setUp(self) -> None:
        tmp = tempfile.TemporaryDirectory(prefix="nginx-cache-")
        self.addCleanup(tmp.cleanup)
        self.top = Path(tmp.name)

    def test_a_path_gets_its_location_s_header(self) -> None:
        rules = nginx_cache.site_rules(scratch(self.top, vhost=VHOST, security=SECURITY, assets=ASSETS, forge=OTHER))
        self.assertTrue(rules.source.endswith("vhost.conf"))
        for path, ok, missing in ANSWERS:
            with self.subTest(path=path):
                self.assertEqual(rules.cache_control(path), ok)
                self.assertEqual(rules.cache_control(path, 404), missing)
                self.assertEqual(rules.cache_control(path, 206), ok)
                self.assertEqual(rules.cache_control(path, 304), ok)

    def test_a_server_s_own_header_reaches_locations_that_add_none(self) -> None:
        conf = ('server { root /srv; add_header Cache-Control "public, max-age=5";\n'
                '  location /quiet/ { try_files $uri =404; }\n'
                '  location /loud/ { add_header X-Robots-Tag "noindex"; } }\n')
        rules = nginx_cache.site_rules(scratch(self.top, vhost=conf))
        self.assertEqual(rules.cache_control("/quiet/a.html"), "public, max-age=5")
        self.assertEqual(rules.cache_control("/elsewhere.html"), "public, max-age=5")
        self.assertIsNone(rules.cache_control("/loud/a.html"))

    def test_without_a_server_block_the_defaults_answer(self) -> None:
        for directory in (None, self.top / "absent", scratch(self.top, security=SECURITY, forge=OTHER)):
            with self.subTest(directory=directory):
                rules = nginx_cache.site_rules(directory)
                self.assertEqual(rules.source, "the engine's defaults")
                self.assertEqual(rules.cache_control("/assets/1a2b/css/site.css"), f"{YEAR}, immutable")
                self.assertEqual(rules.cache_control("/fonts/serif.woff2"), f"{WEEK}, must-revalidate")
                self.assertEqual(rules.cache_control("/js/old.js"), f"{HOUR}, must-revalidate")
                self.assertEqual(rules.cache_control("/essays/a.html"), "no-cache")
                self.assertIsNone(rules.cache_control("/missing", 404))

    def test_two_sites_in_one_directory_are_refused(self) -> None:
        directory = scratch(self.top, vhost=VHOST, security=SECURITY, assets=ASSETS,
                            second="server { root /srv/other; location / { } }\n")
        with self.assertRaisesRegex(ValueError, "2 server blocks with a root"):
            nginx_cache.site_rules(directory)

    def test_a_configuration_that_does_not_read_is_refused(self) -> None:
        broken = {
            "is not closed": "server { root /srv; location / { add_header Cache-Control no-cache; }\n",
            "closes nothing": "server { root /srv; } }\n",
            "ends without": "server { root /srv; location / { add_header Cache-Control no-cache } }\n",
            "quoted word": 'server { root /srv; location / { add_header Cache-Control "no-cache; } }\n',
            "not a modifier": "server { root /srv; location ~~ /a { } }\n",
        }
        for message, conf in broken.items():
            with self.subTest(conf=conf), tempfile.TemporaryDirectory() as tmp:
                with self.assertRaisesRegex(ValueError, message):
                    nginx_cache.site_rules(scratch(Path(tmp), vhost=conf))


class Served(unittest.TestCase):
    """serve.py's answers, from a directory of configuration and without."""

    def serve(self, cache: bool = True, rules: bool = False) -> int:
        """A server over a small site, on a free port: with --cache if
        `cache`, answering from self.conf if `rules`."""
        tmp = tempfile.TemporaryDirectory(prefix="nginx-cache-serve-")
        self.addCleanup(tmp.cleanup)
        self.top = top = Path(tmp.name)
        root = top / "site"
        for name in ("index.html", "404.html", "essays/a.html", "essays/a.pdf", "assets/1a2b/js/utils.js",
                     "fonts/serif.woff2", "archive/a/figure.png", "archive/a/snapshot.html", "images/a.svg"):
            (root / name).parent.mkdir(parents=True, exist_ok=True)
            (root / name).write_text("x\n", encoding="utf-8")
        self.conf = scratch(top, vhost=VHOST, security=SECURITY, assets=ASSETS, forge=OTHER)
        self.log = top / "log"
        more = (["--cache"] if cache else []) + (["--cache-rules", str(self.conf)] if rules else [])
        proc = subprocess.Popen(
            [sys.executable, engine_path("tools/browser/serve.py"), "--root", str(root), "--port", "0",
             "--csp", "default-src 'self'", "--log", str(self.log), *more],
            stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True)
        self.addCleanup(proc.stderr.close)
        self.addCleanup(proc.stdout.close)
        self.addCleanup(proc.wait, 10)
        self.addCleanup(proc.kill)
        line = proc.stdout.readline()
        self.assertIn("127.0.0.1:", line, proc.stderr.read() if not line else "")
        return int(line.split("127.0.0.1:")[1].split()[0])

    def header(self, port: int, path: str) -> tuple[int, str | None]:
        c = http.client.HTTPConnection("127.0.0.1", port, timeout=10)
        self.addCleanup(c.close)
        c.request("GET", path)
        r = c.getresponse()
        r.read()
        return r.status, r.getheader("Cache-Control")

    def test_without_a_directory_the_defaults_answer(self) -> None:
        port = self.serve()
        want = {"/essays/a.pdf": (200, "no-cache"), "/archive/a/figure.png": (200, f"{HOUR}, must-revalidate"),
                "/assets/1a2b/js/utils.js": (200, f"{YEAR}, immutable"), "/missing.css": (404, None)}
        self.assertEqual({path: self.header(port, path) for path in want}, want)

    def test_each_path_is_served_as_its_location_says(self) -> None:
        port = self.serve(rules=True)
        want = {
            "/": (200, "no-cache"),
            "/essays/a": (200, "no-cache"),
            "/essays/a.pdf": (200, f"{DAY}, must-revalidate"),
            "/assets/1a2b/js/utils.js": (200, f"{YEAR}, immutable"),
            "/fonts/serif.woff2": (200, f"{WEEK}, must-revalidate"),
            "/images/a.svg": (200, f"{HOUR}, must-revalidate"),
            "/archive/a/figure.png": (200, "no-cache"),
            "/archive/a/snapshot.html": (200, None),
            "/missing.css": (404, "no-cache"),          # /404.html's, which is marked always
        }
        self.assertEqual({path: self.header(port, path) for path in want}, want)
        records = [json.loads(line) for line in self.log.read_text(encoding="utf-8").splitlines()]
        self.assertEqual([r["source"] for r in records if r["kind"] == "cache-rules"],
                         [str(self.conf / "vhost.conf")])

    def test_without_cache_no_such_header_is_sent(self) -> None:
        port = self.serve(cache=False)
        self.assertEqual(self.header(port, "/assets/1a2b/js/utils.js"), (200, None))

    def test_a_directory_with_two_sites_stops_the_server(self) -> None:
        tmp = tempfile.TemporaryDirectory(prefix="nginx-cache-two-")
        self.addCleanup(tmp.cleanup)
        conf = scratch(Path(tmp.name), vhost=VHOST, security=SECURITY, assets=ASSETS,
                       second="server { root /srv/other; }\n")
        done = subprocess.run(
            [sys.executable, engine_path("tools/browser/serve.py"), "--root", tmp.name, "--port", "0",
             "--csp", "", "--log", str(Path(tmp.name) / "log"), "--cache", "--cache-rules", str(conf)],
            capture_output=True, text=True, timeout=30)
        self.assertNotEqual(done.returncode, 0)
        self.assertIn("2 server blocks with a root", done.stderr)


class TheSite(unittest.TestCase):
    def test_its_rules_read_and_say_what_the_deploy_tests_rest_on(self) -> None:
        # The site's nginx/, or the defaults where it keeps none: either
        # way these are the rules the browser tests' server answers from.
        rules = nginx_cache.site_rules(SITE_ROOT / "nginx")
        self.assertIn("immutable", rules.cache_control("/assets/1a2b3c/js/utils.js") or "")
        for page in ("/", "/essays/a.html", "/essays/a/"):
            with self.subTest(page=page, rules=rules.source):
                self.assertEqual(rules.cache_control(page), "no-cache")


if __name__ == "__main__":
    unittest.main()
