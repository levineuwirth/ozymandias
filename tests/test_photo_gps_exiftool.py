"""tools/check-site.py's photo-gps gate on a photograph whose tags a real
tool wrote (exiftool), as a camera or an editor would: position in Exif and
XMP, and a body serial number (audit 2026-12-08, X8). Outside the GitHub
subset (tests/ci.py), which runs without exiftool; test_check_site has the
gate's cases in bytes written by hand."""

import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

from tests._helpers import load_tool

check_site = load_tool("check-site.py")


@unittest.skipUnless(shutil.which("exiftool"), "needs exiftool")
class ExiftoolTags(unittest.TestCase):
    def test_a_camera_s_tags_written_by_exiftool_are_found(self):
        try:
            from PIL import Image
        except ImportError:
            self.skipTest("needs Pillow")
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        path = Path(tmp.name) / "a.jpg"
        Image.new("RGB", (8, 8)).save(path)
        subprocess.run(["exiftool", "-q", "-overwrite_original", "-GPSLatitude=55.67", "-GPSLatitudeRef=N",
                        "-SerialNumber=123", "-XMP-exif:GPSLongitude=12.5", str(path)], check=True)
        self.assertEqual(sorted(check_site.photo_private(str(path))),
                         ["GPS position", "GPS position (XMP)", "body serial number"])
        subprocess.run(["exiftool", "-q", "-overwrite_original", "-all=", "--icc_profile:all", str(path)],
                       check=True)
        self.assertEqual(check_site.photo_private(str(path)), [])


if __name__ == "__main__":
    unittest.main()
