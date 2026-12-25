"""ozyUtils.srcsetCandidates (static/js/utils.js) reads a srcset as the HTML standard does.

The generator's reader was fixed to keep a comma that is inside a URL
(build/HtmlUrls.hs); the two JavaScript readers still cut at every comma,
so a lightbox opened /essays/a/lake for lake,summer.webp, and a transcluded
picture lost the rest of the name (audit 2026-12-24, J1-1). There is one
reader in the page now, and it is held here to the values the tests' own
reader gives (tests/_helpers.srcset_urls), which the generator's output is
already checked with. utils.js runs in node.
"""

from __future__ import annotations

import json
import shutil
import subprocess
import unittest

from tests._helpers import engine_path, srcset_urls

UTILS = engine_path("static/js/utils.js")

RUN = """
const vm = require('vm'), fs = require('fs');
const sandbox = {window: {document: {querySelector: () => null}}, URL};
sandbox.document = {baseURI: 'https://example.org/essays/a/'};
vm.createContext(sandbox);
vm.runInContext(fs.readFileSync(process.argv[1], 'utf8'), sandbox);
const u = sandbox.window.ozyUtils;
const picture = set => {
  const source = {getAttribute: () => set};
  const parent = {tagName: 'PICTURE', querySelector: () => source};
  return u.fullImage({src: 'https://example.org/fallback.jpg', parentElement: parent});
};
console.log(JSON.stringify(JSON.parse(process.argv[2]).map(set => ({
  candidates: u.srcsetCandidates(set), full: picture(set)}))));
"""

# value -> its descriptors, and the URL a lightbox opens (the widest)
CASES = {
    "a.webp 480w, b.webp 800w": (["480w", "800w"], "https://example.org/essays/a/b.webp"),
    "/essays/a/lake,summer.webp 1x, /essays/a/lake,summer@2x.webp 2x":
        (["1x", "2x"], "https://example.org/essays/a/lake,summer@2x.webp"),
    "lake,summer.webp": ([""], "https://example.org/essays/a/lake,summer.webp"),
    "one.webp, two.webp 2x": (["", "2x"], "https://example.org/essays/a/two.webp"),
    "one.webp,two.webp": ([""], "https://example.org/essays/a/one.webp,two.webp"),
    "  a.webp   320w ,\n\tb.webp\t1600w  ": (["320w", "1600w"], "https://example.org/essays/a/b.webp"),
    "data:image/gif;base64,R0lGODlhAQABAAAAACw= 1x": (["1x"], "data:image/gif;base64,R0lGODlhAQABAAAAACw="),
    "a.webp 1x,,b.webp 3x,": (["1x", "3x"], "https://example.org/essays/a/b.webp"),
    "": ([], "https://example.org/fallback.jpg"),
    " , ": ([], "https://example.org/fallback.jpg"),
}


@unittest.skipUnless(shutil.which("node"), "node not on PATH")
class Srcset(unittest.TestCase):
    def test_candidates_are_the_standard_s(self):
        sets = list(CASES)
        done = subprocess.run(["node", "-e", RUN, str(UTILS), json.dumps(sets)],
                              capture_output=True, text=True, timeout=60)
        self.assertEqual(done.returncode, 0, done.stderr)
        for value, got in zip(sets, json.loads(done.stdout)):
            descriptors, full = CASES[value]
            with self.subTest(srcset=value):
                self.assertEqual([c["url"] for c in got["candidates"]], srcset_urls(value))
                self.assertEqual([c["descriptor"] for c in got["candidates"]], descriptors)
                self.assertEqual(got["full"], full)

    def test_the_page_has_one_reader(self):
        """No script splits a srcset at its commas."""
        for script in sorted(engine_path("static/js").rglob("*.js")):
            text = script.read_text(encoding="utf-8")
            if "srcset" not in text:
                continue
            with self.subTest(script=script.name):
                self.assertNotRegex(text, r"split\(\s*[\'\"],[\'\"]\s*\)", "a split at commas beside a srcset")


if __name__ == "__main__":
    unittest.main()
