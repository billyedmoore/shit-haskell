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

    def test_compile_regression_check_unit(self):
        sys.path.insert(0, str(TOOL.parent))
        import runtimebench

        evidence = {
            "programs": {
                "a": {"build_times": {"Before -O1": 1.0, "After -O1": 1.05, "GHC -O1": 2.0}},
                "b": {"build_times": {"Before -O1": 1.0, "After -O1": 1.02, "GHC -O1": 2.0}},
                "z": {"build_times": {"Before -O1": 0.0, "After -O1": 0.0, "GHC -O1": 2.0}},
                "n": {"build_times": {"Before -O1": float("nan"), "After -O1": 1.0, "GHC -O1": 2.0}},
            }
        }
        disabled = runtimebench.check_compile_regressions(evidence, [1])
        self.assertFalse(disabled["checked"])
        self.assertEqual(runtimebench.format_compile_regression_section(disabled), [])

        ok = runtimebench.check_compile_regressions(
            evidence, [1], max_compile_regression=1.10, max_compile_prog_regression=1.35
        )
        self.assertTrue(ok["checked"])
        self.assertEqual(ok["failures"], [])
        self.assertIn("PASS", "\n".join(runtimebench.format_compile_regression_section(ok)))

        evidence["programs"]["a"]["build_times"]["After -O1"] = 1.50
        bad = runtimebench.check_compile_regressions(
            evidence, [1], max_compile_regression=1.10, max_compile_prog_regression=1.35
        )
        self.assertTrue(bad["checked"])
        joined = "\n".join(bad["failures"])
        self.assertIn("Compile -O1 / a", joined)
        self.assertIn("Compile -O1 geomean", joined)
        self.assertIn("FAIL", "\n".join(runtimebench.format_compile_regression_section(bad)))

        # Tiny absolute jitter (+20ms on 40ms build = 1.50x) suppressed by min_compile_delta_ms=50
        jitter = {
            "programs": {
                "tiny": {"build_times": {"Before -O1": 0.04, "After -O1": 0.06, "GHC -O1": 0.1}},
                "big": {"build_times": {"Before -O1": 1.0, "After -O1": 0.80, "GHC -O1": 1.0}},
            }
        }
        suppressed = runtimebench.check_compile_regressions(
            jitter, [1], max_compile_regression=1.10, max_compile_prog_regression=1.35, min_compile_delta_ms=50.0
        )
        self.assertEqual(suppressed["failures"], [])
        self.assertIn("for >= +50ms", "\n".join(runtimebench.format_compile_regression_section(suppressed)))

    def test_cli_compile_regression_pass_and_fail(self):
        # Pass case with generous thresholds
        self.bench("--max-compile-regression", "50.0", "--max-compile-prog-regression", "50.0")
        ev_ok = json.loads((self.work / "times.json").read_text())
        self.assertTrue(ev_ok["compile_regression_check"]["checked"])
        self.assertEqual(ev_ok["compile_regression_check"]["failures"], [])
        self.assertIn("PASS", (self.work / "chart.md").read_text())

        # Fail case: slower After compiler (distinct binary also gets isolated cache)
        slow_mock = self.root / "slow_mockc"
        slow_mock.write_text(
            "#!/usr/bin/env python3\n"
            "import sys, time\n"
            "if sys.argv[1:] != ['--numeric-version']:\n"
            "    time.sleep(0.08)\n"
            + MOCK.split("\n", 1)[1]
        )
        slow_mock.chmod(0o755)
        summary = self.root / "summary.md"
        env = dict(os.environ, MOCK_LOG=str(self.log))
        cmd = [
            sys.executable, str(TOOL),
            "--before", str(self.mock), "--after", str(slow_mock), "--ghc", str(self.mock),
            "--levels", "1", "--runs", "1", "--warmups", "0",
            "--max-compile-regression", "1.10", "--max-compile-prog-regression", "1.35",
            "--bench", str(self.root / "progs"), "--work", str(self.work),
            "--summary", str(summary),
        ]
        proc = subprocess.run(cmd, env=env, capture_output=True, text=True)
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("compile-time regression check failed", proc.stderr)
        ev_bad = json.loads((self.work / "times.json").read_text())
        self.assertNotEqual(
            ev_bad["metadata"]["build_cache"]["before"],
            ev_bad["metadata"]["build_cache"]["after"],
        )
        self.assertTrue(ev_bad["compile_regression_check"]["checked"])
        self.assertTrue(ev_bad["compile_regression_check"]["failures"])
        for path in (self.work / "chart.md", summary):
            text = path.read_text()
            self.assertIn("## Compile-Time Regression Check", text)
            self.assertIn("FAIL", text)

    def test_invalid_compile_regression_limits_rejected(self):
        for bad in (
            ["--max-compile-regression", "1.0"],
            ["--max-compile-regression", "0.5"],
            ["--max-compile-regression", "nan"],
            ["--max-compile-regression", "inf"],
            ["--max-compile-prog-regression", "1.0"],
            ["--max-compile-prog-regression", "nan"],
            ["--min-compile-delta-ms", "-1"],
            ["--min-compile-delta-ms", "nan"],
            ["--max-runtime-regression", "1.0"],
            ["--max-runtime-regression", "0.5"],
            ["--max-runtime-regression", "nan"],
            ["--max-runtime-regression", "inf"],
            ["--max-runtime-prog-regression", "1.0"],
            ["--max-runtime-prog-regression", "nan"],
            ["--min-runtime-delta-ms", "-1"],
            ["--min-runtime-delta-ms", "nan"],
        ):
            proc = self.bench(*bad, check=False)
            self.assertEqual(proc.returncode, 2, bad)
            self.assertIn("error:", proc.stderr)

    def test_runtime_regression_check_unit(self):
        sys.path.insert(0, str(TOOL.parent))
        import runtimebench

        evidence = {
            "has_before": True,
            "programs": {
                "a": {"medians": {"Before -O1": 1.0, "After -O1": 1.04, "GHC -O1": 1.0}},
                "b": {"medians": {"Before -O1": 1.0, "After -O1": 1.02, "GHC -O1": 1.0}},
                "z": {"medians": {"Before -O1": 0.0, "After -O1": 0.0, "GHC -O1": 1.0}},
                "n": {"medians": {"Before -O1": float("nan"), "After -O1": 1.0, "GHC -O1": 1.0}},
            },
        }
        disabled = runtimebench.check_runtime_regressions(evidence, [1])
        self.assertFalse(disabled["checked"])
        self.assertEqual(runtimebench.format_runtime_regression_section(disabled), [])

        no_before = runtimebench.check_runtime_regressions(
            dict(evidence, has_before=False), [1], max_runtime_regression=1.10, max_runtime_prog_regression=1.25
        )
        self.assertFalse(no_before["checked"])

        ok = runtimebench.check_runtime_regressions(
            evidence, [1], max_runtime_regression=1.10, max_runtime_prog_regression=1.25
        )
        self.assertTrue(ok["checked"])
        self.assertEqual(ok["failures"], [])
        self.assertIn("PASS", "\n".join(runtimebench.format_runtime_regression_section(ok)))

        evidence["programs"]["a"]["medians"]["After -O1"] = 1.40
        bad = runtimebench.check_runtime_regressions(
            evidence, [1], max_runtime_regression=1.10, max_runtime_prog_regression=1.25
        )
        self.assertTrue(bad["checked"])
        joined = "\n".join(bad["failures"])
        self.assertIn("Runtime -O1 / a", joined)
        self.assertIn("Runtime -O1 geomean", joined)
        self.assertIn("FAIL", "\n".join(runtimebench.format_runtime_regression_section(bad)))

        # Tiny jitter (+5ms on 10ms = 1.50x) suppressed by min_runtime_delta_ms=10
        jitter = {
            "has_before": True,
            "programs": {
                "tiny": {"medians": {"Before -O1": 0.010, "After -O1": 0.015, "GHC -O1": 0.020}},
                "big": {"medians": {"Before -O1": 1.0, "After -O1": 0.80, "GHC -O1": 1.0}},
            },
        }
        suppressed = runtimebench.check_runtime_regressions(
            jitter, [1], max_runtime_regression=1.10, max_runtime_prog_regression=1.25, min_runtime_delta_ms=10.0
        )
        self.assertEqual(suppressed["failures"], [])
        self.assertIn("for >= +10ms", "\n".join(runtimebench.format_runtime_regression_section(suppressed)))

    def test_cli_runtime_regression_pass_and_fail(self):
        # Pass case with generous limits
        self.bench("--max-runtime-regression", "50.0", "--max-runtime-prog-regression", "50.0")
        ev_ok = json.loads((self.work / "times.json").read_text())
        self.assertTrue(ev_ok["runtime_regression_check"]["checked"])
        self.assertEqual(ev_ok["runtime_regression_check"]["failures"], [])
        self.assertIn("## Runtime Regression Check", (self.work / "chart.md").read_text())

        # Fail case: After compiler emits an executable that sleeps 0.08s
        slow_runtime_mock = self.root / "slow_rt_mockc"
        slow_runtime_mock.write_text(
            MOCK.replace(
                'echo same-output\\n',
                'sleep 0.08\\necho same-output\\n',
            )
        )
        slow_runtime_mock.chmod(0o755)
        summary = self.root / "rt_summary.md"
        env = dict(os.environ, MOCK_LOG=str(self.log))
        cmd = [
            sys.executable, str(TOOL),
            "--before", str(self.mock), "--after", str(slow_runtime_mock), "--ghc", str(self.mock),
            "--levels", "1", "--runs", "1", "--warmups", "0",
            "--max-runtime-regression", "1.10", "--max-runtime-prog-regression", "1.25",
            "--min-runtime-delta-ms", "10",
            "--bench", str(self.root / "progs"), "--work", str(self.work),
            "--summary", str(summary),
        ]
        proc = subprocess.run(cmd, env=env, capture_output=True, text=True)
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("runtime regression check failed", proc.stderr)
        ev_bad = json.loads((self.work / "times.json").read_text())
        self.assertTrue(ev_bad["runtime_regression_check"]["checked"])
        self.assertTrue(ev_bad["runtime_regression_check"]["failures"])
        for path in (self.work / "chart.md", summary):
            text = path.read_text()
            self.assertIn("## Runtime Regression Check", text)
            self.assertIn("FAIL", text)

    def test_after_only_without_before(self):
        env = dict(os.environ, MOCK_LOG=str(self.log))
        cmd = [
            sys.executable, str(TOOL),
            "--after", str(self.mock), "--ghc", str(self.mock),
            "--levels", "1", "--runs", "1", "--warmups", "0",
            "--max-runtime-regression", "1.10", "--max-compile-regression", "1.10",
            "--bench", str(self.root / "progs"), "--work", str(self.work),
        ]
        proc = subprocess.run(cmd, env=env, capture_output=True, text=True)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        ev = json.loads((self.work / "times.json").read_text())
        self.assertFalse(ev["has_before"])
        self.assertFalse(ev["runtime_regression_check"]["checked"])
        self.assertFalse(ev["compile_regression_check"]["checked"])
        self.assertEqual(set(ev["programs"]["p"]["medians"].keys()), {"After -O1", "GHC -O1"})
        chart = (self.work / "chart.md").read_text()
        self.assertIn("| Program | hsc ms | GHC ms | hsc/GHC |", chart)
        self.assertNotIn("Before", chart)

    def test_confirm_runs_clears_transient_spike_and_catches_real_regression(self):
        # Transient spike: After executable sleeps 0.08s ONLY on its first invocation.
        marker = self.root / "spike_once_marker"
        flaky_mock = self.root / "flaky_rt_mockc"
        flaky_mock.write_text(
            MOCK.replace(
                'echo same-output\\n',
                f'if [ ! -f "{marker}" ]; then touch "{marker}"; sleep 0.08; fi\\necho same-output\\n',
            )
        )
        flaky_mock.chmod(0o755)
        env = dict(os.environ, MOCK_LOG=str(self.log))
        cmd = [
            sys.executable, str(TOOL),
            "--before", str(self.mock), "--after", str(flaky_mock), "--ghc", str(self.mock),
            "--levels", "1", "--runs", "1", "--warmups", "0", "--confirm-runs", "3",
            "--max-runtime-regression", "1.50", "--max-runtime-prog-regression", "1.25",
            "--min-runtime-delta-ms", "15",
            "--bench", str(self.root / "progs"), "--work", str(self.work),
        ]
        proc = subprocess.run(cmd, env=env, capture_output=True, text=True)
        self.assertEqual(proc.returncode, 0, proc.stderr + proc.stdout)
        ev_ok = json.loads((self.work / "times.json").read_text())
        self.assertIn("O1", ev_ok["programs"]["p"].get("confirmations", {}))
        self.assertEqual(ev_ok["runtime_regression_check"]["failures"], [])

        # Persistent regression: After executable ALWAYS sleeps 0.08s -> confirmation still fails.
        slow_mock = self.root / "always_slow_rt_mockc"
        slow_mock.write_text(
            MOCK.replace(
                'echo same-output\\n',
                'sleep 0.08\\necho same-output\\n',
            )
        )
        slow_mock.chmod(0o755)
        cmd_bad = [
            sys.executable, str(TOOL),
            "--before", str(self.mock), "--after", str(slow_mock), "--ghc", str(self.mock),
            "--levels", "1", "--runs", "1", "--warmups", "0", "--confirm-runs", "3",
            "--max-runtime-regression", "1.10", "--max-runtime-prog-regression", "1.25",
            "--min-runtime-delta-ms", "15",
            "--bench", str(self.root / "progs"), "--work", str(self.work),
        ]
        proc_bad = subprocess.run(cmd_bad, env=env, capture_output=True, text=True)
        self.assertNotEqual(proc_bad.returncode, 0)
        self.assertIn("runtime regression check failed", proc_bad.stderr)

        # Invalid negative --confirm-runs rejected
        proc_inv = subprocess.run(
            [sys.executable, str(TOOL), "--after", str(self.mock), "--confirm-runs", "-1"],
            env=env, capture_output=True, text=True,
        )
        self.assertEqual(proc_inv.returncode, 2)


if __name__ == "__main__":
    unittest.main()
