#!/usr/bin/env python3
"""tools/profile-build.py reads the stage banners engine.mk echoes, and a
scenario's timeout stops the whole build (audit 2026-12-08, D08).

Run with: ``python3 -m unittest tests.test_profile_build``.
"""

from __future__ import annotations

import re
import subprocess
import sys
import time
import unittest

from tests._helpers import engine_path, load_tool

profile_build = load_tool("profile-build.py")


class Stages(unittest.TestCase):
    def test_every_banner_engine_mk_echoes_is_a_stage(self):
        recipe = engine_path("engine.mk").read_text(encoding="utf-8")
        banners = re.findall(r'@echo "(build: stage \d+, [^"]*)"', recipe)
        self.assertGreaterEqual(len(banners), 7)
        for line in banners:
            self.assertTrue(profile_build.STAGE_RE.match(line), line)
        # What a stage says of itself is no new stage.
        self.assertIsNone(profile_build.STAGE_RE.match(
            "build: stage 2 changed nothing — the second compile pass is skipped"))
        lines = [(float(i), line) for i, line in enumerate(banners)]
        stages = [row["stage"] for row in profile_build.stage_table(lines, len(lines) + 1.0, [])]
        self.assertEqual(stages, [line.removeprefix("build: ") for line in banners])


class Timeout(unittest.TestCase):
    def test_a_timeout_stops_the_programs_the_command_started(self):
        # A grandchild that would outlive its parent's death.
        child = ("import subprocess, sys, time; "
                 "p = subprocess.Popen([sys.executable, '-c', 'import time; time.sleep(60)']); "
                 "print(p.pid, flush=True); time.sleep(60)")
        proc = subprocess.Popen([sys.executable, "-c", child], stdout=subprocess.PIPE, text=True,
                                start_new_session=True)
        self.addCleanup(proc.stdout.close)
        grandchild = int(proc.stdout.readline())
        profile_build.kill_group(proc)
        proc.wait(timeout=10)
        deadline = time.monotonic() + 10
        while time.monotonic() < deadline:
            try:
                with open(f"/proc/{grandchild}/stat") as stat:
                    if stat.read().split(")")[-1].split()[0] == "Z":
                        break
            except FileNotFoundError:
                break
            time.sleep(0.1)
        else:
            self.fail("the grandchild outlived the timeout")
        profile_build.kill_group(proc)  # a second time is no error


if __name__ == "__main__":
    unittest.main()
