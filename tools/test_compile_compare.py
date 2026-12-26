#!/usr/bin/env python3
"""Unit tests for `tools/timing_parse.py` and `tools/compile_compare.py`.

Run: python3 -m unittest tools/test_compile_compare.py (no hsc, GHC or Rust build needed).
"""

import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

TOOLS_DIR = Path(__file__).resolve().parent
if str(TOOLS_DIR) not in sys.path:
    sys.path.insert(0, str(TOOLS_DIR))

import timing_parse

COMPARE_TOOL = TOOLS_DIR / "compile_compare.py"

MOCK_COMPILER = r'''#!/usr/bin/env python3
import json, os, sys
from pathlib import Path

argv = sys.argv[1:]
if argv == ["--numeric-version"]:
    print("9.12.2")
    sys.exit(0)

is_hsc = "--native" in argv or os.environ.get("MOCK_ROLE") == "hsc"
out_path = None
if "-o" in argv:
    out_path = Path(argv[argv.index("-o") + 1])
    out_path.parent.mkdir(parents=True, exist_ok=True)
    out_path.write_text("#!/bin/sh\necho ok\n")
    out_path.chmod(0o755)

with open(os.environ["MOCK_LOG"], "a") as f:
    f.write(json.dumps({
        "argv": argv,
        "hsc_time": os.environ.get("HSC_TIME"),
        "hsc_no_cache": os.environ.get("HSC_NO_CACHE"),
        "xdg_cache": os.environ.get("XDG_CACHE_HOME"),
        "hsc_libdir": os.environ.get("HSC_LIBDIR"),
    }) + "\n")

if os.environ.get("HSC_TIME") == "1":
    sys.stderr.write(
        "native-cache: 8 units (6 hits, 2 misses)\n"
        "hsc time: parse           0.015s\n"
        "hsc time: rename          0.010s\n"
        "hsc time: typecheck       0.025s\n"
        "hsc time: optimise        0.040s\n"
        "hsc time: opt: prune      0.005s\n"
        "hsc time: opt: simplify   0.030s\n"
        "hsc time: stg lower       0.008s\n"
        "hsc time: native: probe   0.002s\n"
        "hsc time: native: units   0.012s\n"
        "hsc time: native: glue    0.003s\n"
        "hsc time: codegen         0.025s\n"
        "hsc time: link: C sources 0.001s\n"
        "hsc time: link            0.020s\n"
        "hsc time: total           0.145s\n"
    )
elif "-ddump-timings" in argv:
    sys.stderr.write(
        "Chasing dependencies: alloc=250000 time=2.500\n"
        "Parser [Main]: alloc=500000 time=4.000\n"
        "Renamer/typechecker [Main]: alloc=4000000 time=28.000\n"
        "Desugar [Main]: alloc=900000 time=6.000\n"
        "Simplifier [Main]: alloc=6000000 time=45.000\n"
        "CorePrep [Main]: alloc=800000 time=5.000\n"
        "CodeGen [Main]: alloc=3500000 time=22.000\n"
    )
'''


class TimingParseTests(unittest.TestCase):
    def test_parse_hsc_time_and_buckets_no_double_count(self):
        sample = """\
native-cache: 10 units (7 hits, 3 misses)
hsc time: interfaces      0.005s
hsc time: cache load      0.010s
hsc time: parse           0.015s
hsc time: splices         0.012s
hsc time: rename          0.010s
hsc time: typecheck       0.020s
hsc time: optimise        0.050s
hsc time: opt: prune      0.010s
hsc time: opt: simplify   0.035s
hsc time: stg lower       0.010s
hsc time: native: probe   0.004s
hsc time: native: units   0.020s
hsc time: native: glue    0.006s
hsc time: codegen         0.040s
hsc time: link: C sources 0.002s
hsc time: link            0.030s
hsc time: total           0.200s
"""
        parsed = timing_parse.parse_hsc_time(sample)
        self.assertEqual(parsed["invocations"], 1)
        self.assertEqual(parsed["native_cache"], {"units": 10, "hits": 7, "misses": 3})
        self.assertEqual(parsed["last_native_cache"], {"units": 10, "hits": 7, "misses": 3})
        self.assertAlmostEqual(parsed["phases_ms"]["splices"], 12.0)
        self.assertAlmostEqual(parsed["phases_ms"]["opt: simplify"], 35.0)
        self.assertAlmostEqual(parsed["phases_ms"]["native: units"], 20.0)

        # Bucketing must NOT double-count sub-phases (splices, opt:*, stg lower, native:*, link: C sources).
        buckets = timing_parse.bucket_hsc(parsed["phases_ms"], wall_ms=200.0)
        self.assertAlmostEqual(buckets["front_end"], 60.0)   # 5+10+15+10+20 (excludes splices)
        self.assertAlmostEqual(buckets["optimise"], 50.0)    # outer optimise only
        self.assertAlmostEqual(buckets["codegen"], 40.0)     # outer codegen only
        self.assertAlmostEqual(buckets["link_other"], 50.0)  # 30 link + 20 residual overhead
        self.assertAlmostEqual(sum(buckets.values()), 200.0)

    def test_parse_hsc_time_multi_invocation_sums_and_tracks_last(self):
        sample = """\
native-cache: 2 units (1 hits, 1 misses)
hsc time: parse           0.010s
hsc time: typecheck       0.020s
hsc time: total           0.035s
native-cache: 4 units (4 hits, 0 misses)
hsc time: optimise        0.100s
hsc time: codegen         0.050s
hsc time: link            0.040s
hsc time: total           0.210s
"""
        parsed = timing_parse.parse_hsc_time(sample)
        self.assertEqual(parsed["invocations"], 2)
        self.assertAlmostEqual(parsed["phases_ms"]["total"], 245.0)
        self.assertAlmostEqual(parsed["last_phases_ms"]["total"], 210.0)
        self.assertNotIn("parse", parsed["last_phases_ms"])
        self.assertEqual(parsed["native_cache"], {"units": 6, "hits": 5, "misses": 1})
        self.assertEqual(parsed["last_native_cache"], {"units": 4, "hits": 4, "misses": 0})

    def test_parse_ghc_timings_and_buckets(self):
        sample = """\
Chasing dependencies: alloc=100000 time=2.000
Parser [Main]: alloc=200000 time=3.500
Renamer/typechecker [Main]: alloc=-12 time=20.000
Simplifier [Main]: alloc=5000000 time=30.000
CorePrep [Main]: alloc=400000 time=4.500
StgCmm [Main]: alloc=2000000 time=15.000
Native code gen [Main]: alloc=1500000 time=10.000
"""
        parsed = timing_parse.parse_ghc_timings(sample)
        self.assertEqual(parsed["module_count"], 1)
        self.assertAlmostEqual(parsed["total_cpu_ms"], 85.0)
        # Negative alloc is clamped to 0.
        self.assertEqual(parsed["alloc_bytes"]["Renamer/typechecker"], 0)
        self.assertEqual(parsed["total_alloc_bytes"], 9200000)

        # Wall time 120ms vs 85ms GHC CPU -> 35ms attributed to Link / Other (as/ld/startup).
        buckets = timing_parse.bucket_ghc(parsed["phases_ms"], wall_ms=120.0)
        self.assertAlmostEqual(buckets["front_end"], 25.5)
        self.assertAlmostEqual(buckets["optimise"], 34.5)
        self.assertAlmostEqual(buckets["codegen"], 25.0)
        self.assertAlmostEqual(buckets["link_other"], 35.0)
        self.assertAlmostEqual(sum(buckets.values()), 120.0)

        # External tool passes reported by GHC should land in the right bucket.
        self.assertEqual(timing_parse.classify_ghc_pass("systool:linker"), "link_other")
        self.assertEqual(timing_parse.classify_ghc_pass("systool:cc"), "link_other")
        self.assertEqual(timing_parse.classify_ghc_pass("systool:as"), "codegen")
        self.assertEqual(timing_parse.classify_ghc_pass("systool:cpp"), "front_end")


class CompileCompareEndToEndTests(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.root = Path(self.tmp.name)
        self.mock = self.root / "mockc"
        self.mock.write_text(MOCK_COMPILER)
        self.mock.chmod(0o755)
        self.progs = self.root / "progs"
        self.progs.mkdir()
        (self.progs / "fib.hs").write_text("main = print (1 :: Int)\n")
        self.work = self.root / "work"
        self.log = self.root / "calls.log"

    def tearDown(self):
        self.tmp.cleanup()

    def test_progs_cold_and_warm_hygiene_and_report(self):
        env = dict(os.environ, MOCK_LOG=str(self.log))
        cmd = [
            sys.executable, str(COMPARE_TOOL),
            "--before", str(self.mock),
            "--after", str(self.mock),
            "--ghc", str(self.mock),
            "--suite", "progs",
            "--levels", "1",
            "--cache-modes", "cold,warm",
            "--runs", "1",
            "--bench", str(self.progs),
            "--work", str(self.work),
        ]
        proc = subprocess.run(cmd, env=env, capture_output=True, text=True)
        self.assertEqual(proc.returncode, 0, proc.stderr)

        calls = [json.loads(line) for line in self.log.read_text().splitlines()]
        # Verify headline runs have neither HSC_TIME nor -ddump-timings, and cold runs set HSC_NO_CACHE=1.
        hsc_calls = [c for c in calls if "--native" in c["argv"]]
        cold_hsc = [c for c in hsc_calls if c["hsc_no_cache"] == "1"]
        warm_hsc = [c for c in hsc_calls if c["hsc_no_cache"] is None]
        self.assertTrue(len(cold_hsc) >= 4)  # Before+After x (1 run + 1 profile)
        self.assertTrue(len(warm_hsc) >= 6)  # Before+After x (1 warmup + 1 run + 1 profile)

        # Warm before & after must have distinct XDG_CACHE_HOME directories.
        warm_caches = {c["xdg_cache"] for c in warm_hsc}
        self.assertEqual(len(warm_caches), 2)

        # Profile passes enable HSC_TIME=1 (for hsc) and -ddump-timings (for GHC).
        self.assertEqual(sum(1 for c in hsc_calls if c["hsc_time"] == "1"), 4)
        ghc_calls = [c for c in calls if "--native" not in c["argv"]]
        self.assertEqual(sum(1 for c in ghc_calls if "-ddump-timings" in c["argv"]), 2)

        data = json.loads((self.work / "compile_times.json").read_text())
        self.assertIn("cold", data["progs"])
        self.assertIn("warm", data["progs"])
        fib_cold = data["progs"]["cold"]["O1"]["fib"]
        self.assertEqual(fib_cold["profiles"]["After"]["native_cache"]["hits"], 6)
        self.assertIn("Simplifier", fib_cold["profiles"]["GHC"]["phases_ms"])

        report = (self.work / "report.md").read_text()
        self.assertIn("# Compile-Time Comparison (hsc vs GHC)", report)
        self.assertIn("Phase breakdown — cold -O1", report)
        self.assertIn("opt: simplify", report)
        self.assertIn("Simplifier", report)
        self.assertIn("xychart-beta", report)

    def test_after_only_mode_without_before(self):
        env = dict(os.environ, MOCK_LOG=str(self.log))
        cmd = [
            sys.executable, str(COMPARE_TOOL),
            "--after", str(self.mock),
            "--ghc", str(self.mock),
            "--suite", "progs",
            "--levels", "0",
            "--cache-modes", "warm",
            "--runs", "1",
            "--bench", str(self.progs),
            "--work", str(self.work),
        ]
        proc = subprocess.run(cmd, env=env, capture_output=True, text=True)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        report = (self.work / "report.md").read_text()
        self.assertIn("| Program | hsc ms | GHC ms | hsc/GHC |", report)

    def test_regression_check_unit_pass_fail_and_edge_cases(self):
        import compile_compare

        evidence = {
            "has_before": True,
            "progs": {
                "warm": {
                    "O1": {
                        "fib": {"median_ms": {"Before": 100.0, "After": 105.0, "GHC": 200.0}},
                        "nbody": {"median_ms": {"Before": 100.0, "After": 102.0, "GHC": 200.0}},
                    }
                }
            },
            "stress": {
                "wide-kinds": {"median_ms": {"Before": 50.0, "After": 52.0, "GHC -O1": 100.0}},
                "zero-edge": {"median_ms": {"Before": 0.0, "After": 0.0, "GHC -O1": 100.0}},
            },
        }
        disabled = compile_compare.check_regressions(evidence)
        self.assertFalse(disabled["checked"])
        self.assertEqual(disabled["failures"], [])

        no_before = compile_compare.check_regressions(
            dict(evidence, has_before=False), max_suite_regression=1.10, max_item_regression=1.25
        )
        self.assertFalse(no_before["checked"])

        ok = compile_compare.check_regressions(
            evidence, max_suite_regression=1.10, max_item_regression=1.25
        )
        self.assertTrue(ok["checked"])
        self.assertEqual(ok["failures"], [])
        self.assertIn("PASS", "\n".join(compile_compare._format_regression_section(ok)))

        # Regress one program past item limit and push suite geomean past 1.10
        regressed = json.loads(json.dumps(evidence))
        regressed["progs"]["warm"]["O1"]["fib"]["median_ms"]["After"] = 140.0
        regressed["stress"]["wide-kinds"]["median_ms"]["After"] = 70.0
        bad = compile_compare.check_regressions(
            regressed, max_suite_regression=1.10, max_item_regression=1.25
        )
        self.assertTrue(bad["checked"])
        joined = "\n".join(bad["failures"])
        self.assertIn("fib", joined)
        self.assertIn("bench/progs (warm, -O1)", joined)
        self.assertIn("front-end stress", joined)
        self.assertIn("wide-kinds", joined)
        self.assertIn("FAIL", "\n".join(compile_compare._format_regression_section(bad)))

        # Tiny absolute jitter (+10ms on 30ms workload = 1.33x) suppressed when min_item_delta_ms=25
        jitter = {
            "has_before": True,
            "progs": {},
            "stress": {
                "tiny-a": {"median_ms": {"Before": 30.0, "After": 40.0, "GHC -O1": 100.0}},
                "tiny-b": {"median_ms": {"Before": 100.0, "After": 90.0, "GHC -O1": 100.0}},
            },
        }
        suppressed = compile_compare.check_regressions(
            jitter, max_suite_regression=1.10, max_item_regression=1.25, min_item_delta_ms=25.0
        )
        self.assertEqual(suppressed["failures"], [])
        self.assertIn("for >= +25ms", "\n".join(compile_compare._format_regression_section(suppressed)))

    def test_cli_regression_failure_writes_artifacts_and_exits_nonzero(self):
        slow_mock = self.root / "slow_mockc"
        slow_mock.write_text(
            "#!/usr/bin/env python3\n"
            "import sys, time\n"
            "if sys.argv[1:] != ['--numeric-version']:\n"
            "    time.sleep(0.08)\n"
            + MOCK_COMPILER.split("\n", 1)[1]
        )
        slow_mock.chmod(0o755)
        summary = self.root / "summary.md"
        env = dict(os.environ, MOCK_LOG=str(self.log))
        cmd = [
            sys.executable, str(COMPARE_TOOL),
            "--before", str(self.mock),
            "--after", str(slow_mock),
            "--ghc", str(self.mock),
            "--suite", "progs",
            "--levels", "1",
            "--cache-modes", "warm",
            "--runs", "1",
            "--max-suite-regression", "1.10",
            "--max-item-regression", "1.25",
            "--bench", str(self.progs),
            "--work", str(self.work),
            "--summary", str(summary),
        ]
        proc = subprocess.run(cmd, env=env, capture_output=True, text=True)
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("compile-time regression check failed", proc.stderr)
        data = json.loads((self.work / "compile_times.json").read_text())
        self.assertTrue(data["regression_check"]["checked"])
        self.assertTrue(data["regression_check"]["failures"])
        for path in (self.work / "report.md", summary):
            text = path.read_text()
            self.assertIn("## Compile-Time Regression Check", text)
            self.assertIn("FAIL", text)

    def test_cli_invalid_regression_limits_rejected(self):
        env = dict(os.environ, MOCK_LOG=str(self.log))
        for flag, val in (
            ("--max-suite-regression", "1.0"),
            ("--max-suite-regression", "0.9"),
            ("--max-suite-regression", "nan"),
            ("--max-suite-regression", "inf"),
            ("--max-item-regression", "1.0"),
            ("--max-item-regression", "nan"),
            ("--min-item-delta-ms", "-1"),
            ("--min-item-delta-ms", "nan"),
        ):
            cmd = [
                sys.executable, str(COMPARE_TOOL),
                "--before", str(self.mock),
                "--after", str(self.mock),
                "--ghc", str(self.mock),
                "--suite", "progs",
                "--bench", str(self.progs),
                "--work", str(self.work),
                flag, val,
            ]
            proc = subprocess.run(cmd, env=env, capture_output=True, text=True)
            self.assertEqual(proc.returncode, 2, (flag, val))
            self.assertIn("error:", proc.stderr)

    def test_before_libdir_applies_only_to_before(self):
        before_libs = self.root / "before-libs"
        after_libs = self.root / "after-libs"
        before_libs.mkdir()
        after_libs.mkdir()
        env = dict(os.environ, MOCK_LOG=str(self.log), HSC_LIBDIR=str(after_libs))
        cmd = [
            sys.executable, str(COMPARE_TOOL),
            "--before", str(self.mock),
            "--before-libdir", str(before_libs),
            "--after", str(self.mock),
            "--ghc", str(self.mock),
            "--suite", "progs",
            "--levels", "1",
            "--cache-modes", "warm",
            "--runs", "1",
            "--bench", str(self.progs),
            "--work", str(self.work),
        ]
        proc = subprocess.run(cmd, env=env, capture_output=True, text=True)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        calls = [json.loads(line) for line in self.log.read_text().splitlines()]
        hsc_calls = [c for c in calls if "--native" in c["argv"]]
        before_calls = [c for c in hsc_calls if c["xdg_cache"] and c["xdg_cache"].endswith("before")]
        after_calls = [c for c in hsc_calls if c["xdg_cache"] and c["xdg_cache"].endswith("after")]
        self.assertTrue(before_calls)
        self.assertTrue(after_calls)
        self.assertTrue(all(c["hsc_libdir"] == str(before_libs.resolve()) for c in before_calls))
        self.assertTrue(all(c["hsc_libdir"] == str(after_libs) for c in after_calls))

    def test_confirm_runs_clears_transient_compile_spike_and_catches_real_regression(self):
        # Transient spike: After compiler sleeps 0.08s ONLY on its first non-profile build.
        marker = self.root / "compile_spike_once"
        flaky_mock = self.root / "flaky_compile_mockc"
        spike_code = (
            f"import time\n"
            f"if os.environ.get('HSC_TIME') != '1' and not os.path.exists({str(marker)!r}):\n"
            f"    open({str(marker)!r}, 'w').close()\n"
            f"    time.sleep(0.08)\n"
        )
        flaky_mock.write_text(MOCK_COMPILER + "\n" + spike_code)
        flaky_mock.chmod(0o755)
        env = dict(os.environ, MOCK_LOG=str(self.log))
        cmd = [
            sys.executable, str(COMPARE_TOOL),
            "--before", str(self.mock), "--after", str(flaky_mock), "--ghc", str(self.mock),
            "--suite", "progs", "--levels", "1", "--cache-modes", "cold",
            "--runs", "1", "--confirm-runs", "3",
            "--max-suite-regression", "1.50", "--max-item-regression", "1.35",
            "--min-item-delta-ms", "15",
            "--bench", str(self.progs), "--work", str(self.work),
        ]
        proc = subprocess.run(cmd, env=env, capture_output=True, text=True)
        self.assertEqual(proc.returncode, 0, proc.stderr + proc.stdout)
        ev_ok = json.loads((self.work / "compile_times.json").read_text())
        self.assertIn("initial_samples_s", ev_ok["progs"]["cold"]["O1"]["fib"])
        self.assertEqual(ev_ok["regression_check"]["failures"], [])

        # Persistent regression: After compiler ALWAYS sleeps 0.08s -> confirmation still fails.
        slow_mock = self.root / "slow_compile_mockc"
        slow_mock.write_text(
            MOCK_COMPILER + "\nimport time\nif os.environ.get('HSC_TIME') != '1': time.sleep(0.08)\n"
        )
        slow_mock.chmod(0o755)
        cmd_bad = [
            sys.executable, str(COMPARE_TOOL),
            "--before", str(self.mock), "--after", str(slow_mock), "--ghc", str(self.mock),
            "--suite", "progs", "--levels", "1", "--cache-modes", "cold",
            "--runs", "1", "--confirm-runs", "3",
            "--max-suite-regression", "1.10", "--max-item-regression", "1.35",
            "--min-item-delta-ms", "15",
            "--bench", str(self.progs), "--work", str(self.work),
        ]
        proc_bad = subprocess.run(cmd_bad, env=env, capture_output=True, text=True)
        self.assertNotEqual(proc_bad.returncode, 0)
        self.assertIn("compile-time regression check failed", proc_bad.stderr)

        # Invalid negative --confirm-runs rejected
        proc_inv = subprocess.run(
            [sys.executable, str(COMPARE_TOOL), "--after", str(self.mock), "--confirm-runs", "-1"],
            env=env, capture_output=True, text=True,
        )
        self.assertEqual(proc_inv.returncode, 2)


if __name__ == "__main__":
    unittest.main()
