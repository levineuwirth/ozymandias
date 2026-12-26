"""PDF viewer query values preserve filenames through one query decode."""

import json
import subprocess
import unittest
from urllib.parse import parse_qs, urlsplit

from tests._helpers import CABAL_PROJECT, engine_path, requires_cabal
PATHS = [
    "/papers/result%20final.pdf",
    "/papers/result%2Ffinal.pdf",
    "/papers/100%.pdf",
    "/papers/result%ZZ.pdf",
    "/papers/research & notes+appendix?.pdf",
    '/papers/café "quoted".pdf',
]


@requires_cabal
class PdfViewerUrls(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        # The shared builder ('Filters.Links.pdfViewerTarget' is its one
        # caller), through GHCi: no test-only command in the site binary.
        paths = json.dumps(PATHS, ensure_ascii=False)
        commands = [
            ":module *Utils",
            "import qualified Data.Aeson as Aeson",
            "import qualified Data.ByteString.Lazy.Char8 as LBS",
            "LBS.putStrLn (Aeson.encode (map pdfViewerUrl " + paths + "))",
            ":quit",
        ]
        done = subprocess.run(
            ["cabal", "exec", "--", "ghc", "--interactive", "-ignore-dot-ghci", "-v0",
             f"-i{engine_path('build')}", str(engine_path("build/Utils.hs"))],
            cwd=CABAL_PROJECT, input="\n".join(commands) + "\n", text=True,
            capture_output=True, check=True, timeout=60,
        )
        if "error:" in done.stderr:
            raise AssertionError(done.stderr)
        cls.rendered = json.loads(done.stdout)

    def test_viewer_query_preserves_the_original_path(self):
        self.assertEqual(len(self.rendered), len(PATHS))
        for path, url in zip(PATHS, self.rendered):
            with self.subTest(path=path):
                parsed = urlsplit(url)
                self.assertEqual(parsed.path, "/pdfjs/web/viewer.html")
                self.assertEqual(parse_qs(parsed.query), {"file": [path]})
                self.assertEqual(parsed.fragment, "")


if __name__ == "__main__":
    unittest.main()
