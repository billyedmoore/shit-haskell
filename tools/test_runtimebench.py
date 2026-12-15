#!/usr/bin/env python3
"""Tests of runtimebench's build-time environment overrides, with a mock compiler.

Run: python3 -m unittest tools/test_runtimebench.py (no hsc, GHC or Rust build needed).

The mock compiler stands in for hsc and GHC. Like hsc, it ignores -fforce-recomp and keeps an
executable that already exists, so a rerun in the same work directory only sees the new build
environment if runtimebench really starts each build afresh. Each executable embeds the HSC_*
variables of its build and, when run, prints the same output everywhere and records its runtime
environment beside itself.
"""

import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

TOOL = Path(__file__).resolve().with_name("runtimebench.py")

MOCK = r'''#!/usr/bin/env python3
import json, os, sys
from pathlib import Path
argv = sys.argv[1:]
if argv == ["--numeric-version"]:
    print("9.99.0")
    sys.exit(0)
exe = Path(argv[argv.index("-o") + 1])
hsc = {k: v for k, v in sorted(os.environ.items()) if k.startswith("HSC_")}
with open(os.environ["MOCK_LOG"], "a") as log:
    log.write(json.dumps(dict(exe=str(exe), argv=argv, hsc=hsc, existed=exe.exists(),
                              cache=os.environ.get("XDG_CACHE_HOME"))) + "\n")
if not exe.exists():
    exe.write_text("#!/bin/sh\n# build " + json.dumps(hsc) + "\n"
                   'echo same-output\nenv | sort > "$0.runtime-env"\n')
    exe.chmod(0o755)
'''


class RuntimeBenchEnv(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        root = Path(self.tmp.name)
        self.mock = root / "mockc"
        self.mock.write_text(MOCK)
        self.mock.chmod(0o755)
        (root / "progs").mkdir()
        (root / "progs" / "p.hs").write_text("main = putStrLn \"same-output\"\n")
        self.root, self.work, self.log = root, root / "work", root / "builds.log"

    def tearDown(self):
        self.tmp.cleanup()

    def bench(self, *extra, check=True):
        # The inherited environment has HSC_NO_FLOAT set, as a developer's shell might.
        env = dict(os.environ, MOCK_LOG=str(self.log), HSC_NO_FLOAT="1")
        env.pop("HSC_NO_RULES", None)
        command = [sys.executable, str(TOOL), "--before", str(self.mock), "--after", str(self.mock),
                   "--ghc", str(self.mock), "--levels", "1", "--runs", "1", "--warmups", "0",
                   "--bench", str(self.root / "progs"), "--work", str(self.work), *extra]
        proc = subprocess.run(command, env=env, capture_output=True, text=True)
        if check:
            self.assertEqual(proc.returncode, 0, proc.stderr)
        return proc

    def builds(self):
        lines = self.log.read_text().splitlines() if self.log.exists() else []
        self.log.unlink(missing_ok=True)
        return {Path(b["exe"]).parent.name: b for b in map(json.loads, lines)}

    def built_with(self, name):
        exe = self.work / "p" / name / "program"
        return json.loads(exe.read_text().splitlines()[1].removeprefix("# build "))

    def test_overrides_apply_per_side_and_rerun_rebuilds(self):
        self.bench("--before-env", "HSC_NO_RULES=1", "--after-unset", "HSC_NO_FLOAT")
        builds = self.builds()
        self.assertEqual(builds["Before-O1"]["hsc"], {"HSC_NO_FLOAT": "1", "HSC_NO_RULES": "1"})
        self.assertEqual(builds["After-O1"]["hsc"], {})
        self.assertEqual(builds["GHC-O1"]["hsc"], {"HSC_NO_FLOAT": "1"})
        self.assertIn("--native", builds["After-O1"]["argv"])
        # Each distinct HSC_* build environment gets its own module cache; GHC keeps the shared one.
        caches = {name: b["cache"] for name, b in builds.items()}
        self.assertEqual(len(set(caches.values())), 3)
        self.assertEqual(caches["GHC-O1"], str(self.work / "cache"))

        # Every program runs in the same, unmodified environment.
        # (The shell's own PWD and _ name each build's directory.)
        runtime = {name: "".join(line for line in (self.work / "p" / name / "program.runtime-env")
                                 .read_text().splitlines(keepends=True)
                                 if not line.startswith(("PWD=", "OLDPWD=", "_=")))
                   for name in ("Before-O1", "After-O1", "GHC-O1")}
        self.assertEqual(len(set(runtime.values())), 1)
        self.assertIn("HSC_NO_FLOAT=1\n", runtime["After-O1"])
        self.assertNotIn("HSC_NO_RULES", runtime["Before-O1"])

        evidence = json.loads((self.work / "times.json").read_text())
        self.assertEqual(evidence["build_env"], {
            "before": {"set": {"HSC_NO_RULES": "1"}, "unset": []},
            "after": {"set": {}, "unset": ["HSC_NO_FLOAT"]}})
        self.assertEqual(evidence["metadata"]["build_cache"]["before"], caches["Before-O1"])
        chart = (self.work / "chart.md").read_text()
        self.assertIn("Before `HSC_NO_RULES=1`; After unset `HSC_NO_FLOAT`", chart)

        # The same work directory again, sides swapped: the executables are rebuilt, not reused.
        self.bench("--after-env", "HSC_NO_RULES=1", "--before-unset", "HSC_NO_FLOAT")
        builds = self.builds()
        self.assertFalse(any(b["existed"] for b in builds.values()))
        self.assertEqual(self.built_with("Before-O1"), {})
        self.assertEqual(self.built_with("After-O1"), {"HSC_NO_FLOAT": "1", "HSC_NO_RULES": "1"})

    def test_no_overrides_keeps_one_cache_and_plain_report(self):
        self.bench()
        builds = self.builds()
        self.assertEqual({b["cache"] for b in builds.values()}, {str(self.work / "cache")})
        chart = (self.work / "chart.md").read_text()
        self.assertNotIn("build environment", chart)
        self.assertIn("## Compile time", chart)
        self.assertIn("### Compile -O1", chart)
        evidence = json.loads((self.work / "times.json").read_text())
        bt = evidence["programs"]["p"]["build_times"]
        self.assertEqual(set(bt.keys()), {"Before -O1", "After -O1", "GHC -O1"})
        self.assertTrue(all(v >= 0.0 for v in bt.values()))

    def test_invalid_overrides_are_rejected(self):
        for bad in (["--before-env", "HSC_NO_RULES"], ["--before-env", "1X=1"],
                    ["--after-unset", "A=B"], ["--after-env", "XDG_CACHE_HOME=/x"],
                    ["--before-env", "K=1", "--before-env", "K=2"],
                    ["--before-env", "K=1", "--before-unset", "K"]):
            proc = self.bench(*bad, check=False)
            self.assertEqual(proc.returncode, 2, bad)
            self.assertIn("error:", proc.stderr)
        self.assertFalse(self.log.exists())


if __name__ == "__main__":
    unittest.main()
