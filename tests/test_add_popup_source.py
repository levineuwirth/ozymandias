"""tools/add-popup-source.sh drafts a proxy block as hardened as the ones
in the site's nginx/popup-proxy.conf (audit 2026-12-08, T04): GET only,
a shape guard, verified TLS, no cookies, the security headers. Run with
curl and the site's config stubbed; nothing is appended (the last answer
is no).
"""
import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ENGINE = Path(__file__).resolve().parents[1]


class AddPopupSource(unittest.TestCase):
    def run_tool(self, name, api_url, answer='n'):
        tmp = Path(tempfile.mkdtemp(prefix='popup-source-'))
        self.addCleanup(shutil.rmtree, tmp)
        (tmp / 'tools').mkdir()
        (tmp / 'bin').mkdir()
        (tmp / 'nginx').mkdir()
        shutil.copy(ENGINE / 'tools/add-popup-source.sh', tmp / 'tools')
        (tmp / 'tools/site-paths.sh').write_text(
            f'SITE_ROOT={tmp}\n'
            'site_config() { case "$1" in url) echo https://example.org;; '
            'host) echo example.org;; contact-email) echo ops@example.org;; esac; }\n')
        # An upstream without CORS, answering JSON.
        curl = tmp / 'bin/curl'
        curl.write_text('#!/bin/sh\nprintf "HTTP/2 200\\r\\ncontent-type: application/json\\r\\n\\r\\n{}"\n')
        curl.chmod(0o755)
        conf = tmp / 'nginx/popup-proxy.conf'
        conf.write_text('# existing\n')
        answers = '\n'.join([name, 'Zenodo', 'https://zenodo.org/records/1', api_url, answer]) + '\n'
        r = subprocess.run(['bash', str(tmp / 'tools/add-popup-source.sh')], input=answers,
                           capture_output=True, text=True, timeout=30,
                           env={**os.environ, 'PATH': f'{tmp}/bin:{os.environ["PATH"]}'})
        return r, conf.read_text()

    def test_the_drafted_block_is_the_hardened_shape(self):
        r, conf = self.run_tool('zen-odo', 'https://zenodo.org/api/records/12345')
        self.assertEqual(r.returncode, 0, r.stderr)
        out = r.stdout
        for line in ('if ($request_method !~ "^(?:GET|HEAD)$") { return 404; }',
                     r'if ($uri !~ "^/proxy/zen-odo/api/records/\d{1,20}$") { return 404; }',
                     'if ($args) { return 404; }',
                     'set $upstream_zen_odo zenodo.org;',
                     'rewrite ^/proxy/zen-odo/(.*)$ /$1 break;',
                     'proxy_pass https://$upstream_zen_odo;',
                     'proxy_ssl_verify             on;',
                     'proxy_set_header Cookie        "";',
                     'proxy_set_header Authorization "";',
                     'proxy_hide_header Set-Cookie;',
                     'proxy_hide_header Access-Control-Allow-Origin;',
                     'include snippets/security-headers.conf;',
                     'include snippets/security-framing.conf;',
                     '''add_header Content-Security-Policy "sandbox; default-src 'none'" always;''',
                     'location ^~ /proxy/zen-odo/ {'):
            with self.subTest(line=line):
                self.assertIn(line, out)
        # The old block's prefix-preserving pass, which sent the whole
        # request URI upstream, is gone.
        self.assertNotIn('proxy_pass https://$upstream_zen_odo/;', out)
        self.assertEqual(conf, '# existing\n')

    def test_a_query_gets_its_own_guard(self):
        r, _ = self.run_tool('zenodo', 'https://zenodo.org/api/records?q=doi.10.5281&size=1')
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertIn(r'if ($args !~ "^q=doi\.\d{1,20}\.\d{1,20}&size=\d{1,20}$") { return 404; }',
                      r.stdout)

    def test_an_unsafe_sample_leaves_a_guard_that_matches_nothing(self):
        r, _ = self.run_tool('zenodo', 'https://zenodo.org/api/rec"ords/1')
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertIn('^/proxy/zenodo/TODO-write-this-shape$', r.stdout)

    def test_an_upstream_that_is_not_a_host_name_is_refused(self):
        for url in ('https://user@zenodo.org/api/x', 'https://zenodo.org:8443/api/x',
                    'https://zen;odo.org/api/x', 'https://localhost/api/x',
                    'zenodo.org/records', 'zenodo.org/api/1'):
            with self.subTest(url=url):
                r, conf = self.run_tool('zenodo', url, answer='y')
                self.assertEqual(r.returncode, 1)
                self.assertIn('not a plain host name', r.stderr)
                self.assertEqual(conf, '# existing\n')

    def test_yes_appends_the_block(self):
        r, conf = self.run_tool('zenodo', 'https://zenodo.org/api/records/12345', answer='y')
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertIn('location ^~ /proxy/zenodo/ {', conf)

    def test_the_stub_has_what_every_provider_has(self):
        """popups.js asks `host` of every listed entry before `match`; the
        stub had none, and a pasted entry threw for every link no earlier
        entry claimed (audit 2026-12-24, P1-1). Whatever every entry of
        PROVIDERS has, the stub has."""
        def keys(entry):
            return set(re.findall(r'^ {12}(\w+):', entry, re.M)) | set(re.findall(r'^ {12}name: [^\n]*?\b(label):', entry, re.M))
        js = (ENGINE / 'static/js/popups.js').read_text()
        table = js[js.index('    var PROVIDERS = ['):]
        table = table[:table.index('\n    ];')]
        entries = re.findall(r'^ {8}\{\n.*?^ {8}\},?$', table, re.M | re.S)
        self.assertGreater(len(entries), 5)
        shared = set.intersection(*map(keys, entries))
        self.assertLessEqual({'name', 'label', 'host', 'match', 'url', 'parse'}, shared)

        r, _ = self.run_tool('zenodo', 'https://zenodo.org/api/records/12345')
        self.assertEqual(r.returncode, 0, r.stderr)
        stub = re.search(r'^ {8}\{\n.*?^ {8}\},?$', r.stdout, re.M | re.S)
        self.assertIsNotNone(stub, r.stdout)
        self.assertEqual(shared - keys(stub.group(0)), set())
        # The sample link's host, whole and escaped.
        self.assertIn(r"host:  /^zenodo\.org$/,", stub.group(0))

    def test_the_checklist_names_both_registrations(self):
        r, _ = self.run_tool('zenodo', 'https://zenodo.org/api/records/12345')
        self.assertIn("In switches.yaml: add zenodo to popups' `providers:` list", r.stdout)
        self.assertIn("site.yaml: add zenodo to `popup-providers:`", r.stdout)


if __name__ == '__main__':
    unittest.main()
