# Copyright 2022 The Ip2Region Authors. All rights reserved.
# Use of this source code is governed by a Apache2.0-style
# license that can be found in the LICENSE file.

import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

MAIN = Path(__file__).with_name("main.py")
SEGMENTS = "0.0.0.0|127.255.255.255|A|0|0|0|0\n128.0.0.0|255.255.255.255|B|0|0|0|0\n"


def run_gen(*args: str) -> subprocess.CompletedProcess:
    return subprocess.run(
        [sys.executable, str(MAIN), "gen", *args],
        capture_output=True,
        text=True,
    )


class GenCommandTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.src = Path(tmp.name) / "ipv4_source.txt"
        self.src.write_text(SEGMENTS, encoding="utf-8")
        self.dst = Path(tmp.name) / "ip2region.xdb"

    def test_generates_the_xdb(self):
        result = run_gen("--src={}".format(self.src), "--dst={}".format(self.dst))

        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertTrue(self.dst.is_file())

    def test_logs_each_segment_at_debug_level(self):
        default = run_gen("--src={}".format(self.src), "--dst={}".format(self.dst))
        debug = run_gen(
            "--src={}".format(self.src),
            "--dst={}".format(self.dst),
            "--log-level=debug",
        )

        self.assertEqual(default.returncode, 0, default.stderr)
        self.assertNotIn("load segment:", default.stderr)
        self.assertEqual(debug.returncode, 0, debug.stderr)
        self.assertIn("load segment:", debug.stderr)

    def test_rejects_an_invalid_log_level(self):
        result = run_gen(
            "--src={}".format(self.src),
            "--dst={}".format(self.dst),
            "--log-level=verbose",
        )

        self.assertEqual(result.returncode, 1)
        self.assertIn("invalid log level", result.stderr)
        self.assertFalse(self.dst.exists())

    def test_rejects_an_undefined_option(self):
        result = run_gen(
            "--src={}".format(self.src), "--dst={}".format(self.dst), "--unknown=1"
        )

        self.assertEqual(result.returncode, 1)
        self.assertIn("undefined option", result.stderr)
        self.assertFalse(self.dst.exists())

    def test_rejects_missing_paths(self):
        for option in ("--src={}".format(self.src), "--dst={}".format(self.dst)):
            with self.subTest(option=option):
                result = run_gen(option)

                self.assertEqual(result.returncode, 2)
                self.assertIn("gen [command options]", result.stdout)
                self.assertFalse(self.dst.exists())


if __name__ == "__main__":
    unittest.main()
