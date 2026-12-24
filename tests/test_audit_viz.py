"""tools/audit-viz.py runs a figure as the build does, and reads what it printed.

`make audit-viz` ran each figure script without the environment
Filters/Viz.hs gives it, so every script failed at `import viz_theme` and
the report said only "script exited non-zero" for all of them (audit
2026-12-24, P1-2). With that put right, a figure that prints a table after
its <svg>, as the build allows, stopped the audit with a traceback.
"""
import tempfile
import unittest
from pathlib import Path

from tests._helpers import load_tool
from tests.target import requires_switch

SVG = '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 4 4"><title>é</title><rect width="4" height="4"/></svg>'


class AuditViz(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tool = load_tool("audit-viz.py")

    def script(self, body: str) -> Path:
        tmp = Path(self.enterContext(tempfile.TemporaryDirectory(prefix="audit-viz-")))
        (tmp / "figure.py").write_text(body, encoding="utf-8")
        return tmp / "figure.py"

    @requires_switch("viz")
    def test_a_script_finds_the_theme_and_draws_without_a_display(self):
        out, said = self.tool.render(self.script(
            "import os, sys\n"
            "sys.path.insert(0, 'tools')\n"      # as the figure scripts do
            "import viz_theme, matplotlib\n"
            "print(matplotlib.get_backend().lower(), os.path.basename(viz_theme.__file__))\n"))
        self.assertEqual((out or said).split(), ["agg", "viz_theme.py"])

    def test_a_script_that_fails_says_why(self):
        out, said = self.tool.render(self.script("raise SystemExit('no data for this figure')\n"))
        self.assertIsNone(out)
        self.assertIn("no data for this figure", said)

    def test_the_figure_is_the_first_document_printed(self):
        doc = self.tool.svg_document
        self.assertEqual(doc(SVG), (SVG, ""))
        for after in ("<details><summary>As a table</summary><table></table></details>",
                      "\n<ol class=\"steps\"><li>One</li></ol>\n"):
            with self.subTest(after=after):
                self.assertEqual(doc(SVG + after), (SVG, ""))
        # Lines before the companion, and text beyond ASCII in the figure.
        tall = SVG.replace("><rect", ">\n<rect")
        self.assertEqual(doc(tall + "<p>é</p>"), (tall, ""))
        wide = SVG.replace("é", "é — 𝛑 ≤ ½")
        self.assertEqual(doc(wide + "<p>after</p>"), (wide, ""))

    def test_what_is_not_a_figure_is_said_to_be_none(self):
        for output in ("", "not markup", "<svg><g></svg>"):
            with self.subTest(output=output):
                svg, why = self.tool.svg_document(output)
                self.assertIsNone(svg)
                self.assertTrue(why)


if __name__ == "__main__":
    unittest.main()
