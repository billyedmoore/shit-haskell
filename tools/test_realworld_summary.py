#!/usr/bin/env python3
"""Unit tests for `tools/realworld.py` summary rendering (`report.md` / `$GITHUB_STEP_SUMMARY`).

Run: python3 -m unittest tools/test_realworld_summary.py (no hsc, GHC or Rust build needed).
"""

from pathlib import Path
import sys
import unittest

TOOLS_DIR = Path(__file__).resolve().parent
if str(TOOLS_DIR) not in sys.path:
    sys.path.insert(0, str(TOOLS_DIR))

import realworld


def _sample_hsc_timing(total_ms=41200.0):
    return {
        "invocations": 1,
        "phases_ms": {
            "interfaces": 600.0,
            "parse": 400.0,
            "rename": 300.0,
            "typecheck": 500.0,
            "optimise": 24500.0,
            "opt: simplify": 20000.0,
            "codegen": 10100.0,
            "link": 4800.0,
            "total": total_ms,
        },
        "final_phases_ms": {
            "interfaces": 600.0,
            "parse": 400.0,
            "rename": 300.0,
            "typecheck": 500.0,
            "optimise": 24500.0,
            "opt: simplify": 20000.0,
            "codegen": 10100.0,
            "link": 4800.0,
            "total": total_ms,
        },
        "final_total_ms": total_ms,
        "native_cache": {"units": 142, "hits": 140, "misses": 2},
        "final_native_cache": {"units": 142, "hits": 140, "misses": 2},
        "buckets_ms": {
            "front_end": 1800.0,
            "optimise": 24500.0,
            "codegen": 10100.0,
            "link_other": 4800.0,
        },
    }


def _sample_ghc_timing(cpu_ms=1050.0, module_count=1):
    return {
        "phases_ms": {
            "Simplifier": cpu_ms * 0.5,
            "Renamer/typechecker": cpu_ms * 0.3,
            "CodeGen": cpu_ms * 0.2,
        },
        "alloc_bytes": {
            "Simplifier": 50 * 1024 * 1024,
            "Renamer/typechecker": 30 * 1024 * 1024,
            "CodeGen": 20 * 1024 * 1024,
        },
        "total_cpu_ms": cpu_ms,
        "total_alloc_bytes": 100 * 1024 * 1024,
        "module_count": module_count,
        "buckets_ms": {
            "front_end": cpu_ms * 0.3,
            "optimise": cpu_ms * 0.5,
            "codegen": cpu_ms * 0.2,
            "link_other": 500.0,
        },
    }


def _ghc_compiler_results(
    core_ratio=1.68,
    asm_ratio=1.68,
    ghc_build_s=918.0,
    hsc_build_s=652.0,
    same_output=True,
    exit_code=0,
):
    core_g = 4120.0
    asm_g = 5830.0
    return {
        "opt": 1,
        "hsc_builder": "church",
        "programs": {
            "ghc-compiler": {
                "build_seconds": {"ghc": ghc_build_s, "hsc": hsc_build_s},
                "build_timing": {
                    "ghc": _sample_ghc_timing(cpu_ms=1050.0, module_count=1),
                    "hsc": _sample_hsc_timing(total_ms=41200.0),
                },
                "cases": {
                    "17 files core 2": {
                        "same_output": same_output,
                        "exit_code": exit_code,
                        "ghc": [core_g / 1000.0],
                        "hsc": [(core_g * core_ratio) / 1000.0],
                        "ghc_min_ms": core_g * 0.99,
                        "hsc_min_ms": core_g * 0.99 * core_ratio,
                        "ghc_median_ms": core_g,
                        "hsc_median_ms": core_g * core_ratio,
                    },
                    "17 files asm 2": {
                        "same_output": True,
                        "exit_code": 0,
                        "ghc": [asm_g / 1000.0],
                        "hsc": [(asm_g * asm_ratio) / 1000.0],
                        "ghc_min_ms": asm_g * 0.99,
                        "hsc_min_ms": asm_g * 0.99 * asm_ratio,
                        "ghc_median_ms": asm_g,
                        "hsc_median_ms": asm_g * asm_ratio,
                    },
                },
            }
        },
    }


def _realworld_extra_results():
    return {
        "opt": 1,
        "hsc_builder": "cabal",
        "programs": {
            "happy": {
                "build_seconds": {"ghc": 18.4, "hsc": 14.2},
                "build_timing": {
                    "ghc": _sample_ghc_timing(cpu_ms=9200.0, module_count=22),
                    "hsc": _sample_hsc_timing(total_ms=6500.0),
                },
                "cases": {
                    "GHC.Parser.y -g -a -c -o -": {
                        "same_output": True,
                        "exit_code": 0,
                        "ghc": [0.1205],
                        "hsc": [0.1452],
                        "ghc_min_ms": 118.0,
                        "hsc_min_ms": 142.0,
                        "ghc_median_ms": 120.5,
                        "hsc_median_ms": 145.2,
                    },
                    "GHC.Parser.y -g -c -o -": {
                        "same_output": True,
                        "exit_code": 0,
                        "ghc": [0.1100],
                        "hsc": [0.1210],
                        "ghc_min_ms": 108.0,
                        "hsc_min_ms": 119.0,
                        "ghc_median_ms": 110.0,
                        "hsc_median_ms": 121.0,
                    },
                },
            },
            "alex": {
                "build_seconds": {"ghc": 12.0, "hsc": 10.5},
                "build_timing": {
                    "ghc": _sample_ghc_timing(cpu_ms=6100.0, module_count=15),
                    "hsc": _sample_hsc_timing(total_ms=5100.0),
                },
                "cases": {
                    "GHC.Parser.Lexer.x -g -o": {
                        "same_output": True,
                        "exit_code": 0,
                        "ghc": [0.0850],
                        "hsc": [0.0782],
                        "ghc_min_ms": 84.1,
                        "hsc_min_ms": 77.5,
                        "ghc_median_ms": 85.0,
                        "hsc_median_ms": 78.2,
                    },
                    "GHC.Parser.Lexer.x -o": {
                        "same_output": True,
                        "exit_code": 0,
                        "ghc": [0.0900],
                        "hsc": [0.0901],
                        "ghc_min_ms": 89.0,
                        "hsc_min_ms": 89.2,
                        "ghc_median_ms": 90.0,
                        "hsc_median_ms": 90.1,
                    },
                },
            },
            "aeson": {
                "build_seconds": {"ghc": 21.0, "hsc": 20.5},
                "build_timing": {
                    "ghc": _sample_ghc_timing(cpu_ms=1100.0, module_count=1),
                    "hsc": _sample_hsc_timing(total_ms=8900.0),
                },
                "cases": {
                    "canada.json decode 4": {
                        "same_output": True,
                        "exit_code": 0,
                        "ghc": [0.2100],
                        "hsc": [0.2520],
                        "ghc_min_ms": 208.0,
                        "hsc_min_ms": 249.6,
                        "ghc_median_ms": 210.0,
                        "hsc_median_ms": 252.0,
                    },
                    "citm_catalog.json roundtrip 2": {
                        "same_output": True,
                        "exit_code": 0,
                        "ghc": [0.1600],
                        "hsc": [0.1840],
                        "ghc_min_ms": 158.0,
                        "hsc_min_ms": 181.7,
                        "ghc_median_ms": 160.0,
                        "hsc_median_ms": 184.0,
                    },
                },
            },
        },
    }


class RealworldSummaryTests(unittest.TestCase):
    def test_expand_cases_backwards_compatible_keys(self):
        """`expand_cases` must keep exact legacy keys so `times.json` stays 100% backwards-compatible."""
        inputs = {f"p{i:02d}.hs": f"/tmp/p{i:02d}.hs" for i in range(17)}
        cases = list(
            realworld.expand_cases(
                inputs,
                realworld.PROGRAMS["ghc-compiler"]["runs"],
                extra_vars={"ghc_libdir": "/usr/lib/ghc"},
            )
        )
        self.assertEqual([c[0] for c in cases], ["17 files core 2", "17 files asm 2"])

    def test_helpers_format_duration_and_ratio(self):
        self.assertEqual(realworld.format_duration(41.2), "41.2s")
        self.assertEqual(realworld.format_duration(652.0), "652.0s (10m 52s)")
        self.assertEqual(realworld.format_duration(918.0), "918.0s (15m 18s)")
        self.assertEqual(realworld.format_duration(3665.0), "3665.0s (1h 1m 5s)")

        self.assertEqual(realworld.format_ratio_vs_ghc(0.71), "**0.71x** (1.41x faster)")
        self.assertEqual(realworld.format_ratio_vs_ghc(1.68), "**1.68x** (1.68x slower)")
        self.assertEqual(realworld.format_ratio_vs_ghc(1.002), "**1.00x** (parity)")
        self.assertEqual(realworld.format_ratio_vs_ghc(None), "-")
        self.assertEqual(realworld.format_ratio_vs_ghc(0.0), "-")

    def test_ghc_compiler_summary_clarity_and_structure(self):
        report = realworld.render_report(_ghc_compiler_results())

        # Top-level At-a-Glance distinguishing Runtime Speed vs Build Time.
        self.assertIn(
            "## Full GHC 9.12.2 Compiler Benchmark (`hsc`-compiled GHC vs GHC-compiled GHC, -O1)",
            report,
        )
        self.assertIn("**At a Glance**", report)
        self.assertIn("`hsc` built via `church`", report)
        self.assertIn("| **1. Runtime Speed** |", report)
        self.assertIn("**1.68x** (1.68x slower)", report)
        self.assertIn("`hsc`-built GHC takes **1.68x** as long as GHC-built GHC", report)
        self.assertIn("✅ 2/2 exact hash match", report)

        self.assertIn("| **2. Build Time** |", report)
        self.assertIn("**0.71x** (1.41x faster)", report)
        self.assertIn("652.0s (10m 52s)", report)
        self.assertIn("918.0s (15m 18s)", report)
        self.assertIn("`hsc link`: 41.2s", report)

        # Section 1: Runtime Speed table with human-readable workloads instead of opaque labels.
        self.assertIn("### 1. Runtime Speed: `hsc`-compiled GHC vs GHC-compiled GHC (-O1)", report)
        self.assertIn("| Case | Workload | GHC-built med (ms) | hsc-built med (ms) | Speed vs GHC (med) |", report)
        self.assertIn("Compile 17 `bench/progs/*.hs` → Core `-O1` (×2 iters)", report)
        self.assertIn("Compile 17 `bench/progs/*.hs` → x86_64 NCG asm `-O1` (×2 iters)", report)
        self.assertIn("✅ exact hash match", report)
        self.assertNotIn("| 17 files core 2 |", report)
        self.assertNotIn("| 17 files asm 2 |", report)

        # Mermaid bar chart comparing runtime & build against 1.0x parity.
        self.assertIn("```mermaid", report)
        self.assertIn("xychart-beta", report)
        self.assertIn('"Runtime: core", "Runtime: asm", "Build: ghc-lib"', report)

        # Section 2: Build Time & 4-bucket phase breakdown.
        self.assertIn("### 2. Compiling GHC (`ghc-lib`, 821 modules) — Build Time (`hsc` vs GHC, -O1)", report)
        self.assertIn("140/142 hits", report)

        # Clarified `<details>` GHC `-ddump-timings` heading and note.
        self.assertIn("**GHC local target driver passes only (`ghc-compile-bench`, 1 module, `-ddump-timings`)**", report)
        self.assertIn("only instruments the local target driver package (`ghc-compile-bench`)", report)
        self.assertIn("including building `ghc-lib` (821 modules)", report)
        self.assertIn("reflects only the small driver package, not `ghc-lib`", report)

    def test_ghc_compiler_faster_runtime_and_parity_failure(self):
        fast_report = realworld.render_report(
            _ghc_compiler_results(core_ratio=0.80, asm_ratio=0.80, ghc_build_s=500.0, hsc_build_s=625.0)
        )
        self.assertIn("**0.80x** (1.25x faster)", fast_report)
        self.assertIn("`hsc`-built GHC is **1.25x faster** than GHC-built GHC", fast_report)
        self.assertIn("**1.25x** (1.25x slower)", fast_report)

        diff_report = realworld.render_report(_ghc_compiler_results(same_output=False, exit_code=[0, 0]))
        self.assertIn("❌ **differs**", diff_report)
        self.assertIn("❌ 1/2 exact", diff_report)

        exit_report = realworld.render_report(_ghc_compiler_results(same_output=True, exit_code=1))
        self.assertIn("❌ **exit!=0**", exit_report)
        self.assertIn("❌ 1/2 exact", exit_report)

    def test_realworld_extra_happy_alex_aeson_summary(self):
        report = realworld.render_report(_realworld_extra_results())

        self.assertIn("## Real-World Programs Benchmark (`hsc` vs GHC, -O1)", report)
        self.assertIn("Programs: `happy`, `alex`, `aeson` · `hsc` built via `cabal`", report)
        self.assertIn("| **1. Runtime Speed** (geomean median) |", report)
        self.assertIn("6 cases across 3 programs · Parity: ✅ 6/6 exact match", report)
        self.assertIn("| **2. Build Time** (total wall) |", report)
        self.assertIn("`hsc`: **45.2s** vs GHC: **51.4s**", report)
        self.assertIn("**0.88x** (1.14x faster)", report)

        # Human-readable workloads for happy, alex, aeson.
        self.assertIn("`GHC.Parser.y` — LALR(1) tables (`-g -a -c`, array+coercions)", report)
        self.assertIn("`GHC.Parser.Lexer.x` — DFA lexer tables (`-g`, GHC extensions)", report)
        self.assertIn("`GHC.Parser.Lexer.x` — DFA lexer tables (Haskell 98)", report)
        self.assertIn("`canada.json` — strict JSON decode + AST walk (×4 iters)", report)
        self.assertIn("`citm_catalog.json` — decode + transform + Builder encode (×2 iters)", report)

        # Speed vs GHC wording covers slower, faster, and parity.
        self.assertIn("**0.92x** (1.09x faster)", report)
        self.assertIn("**1.00x** (parity)", report)
        self.assertIn("**1.20x** (1.20x slower)", report)

        # Multi-program compile table includes total row and clarified notes.
        self.assertIn("| **total** | **51.4** | **45.2** | **0.88x** (1.14x faster) |", report)
        self.assertIn("`aeson-bench`, 1 module, `-ddump-timings`", report)
        self.assertIn("(such as `aeson`)", report)

        # Mermaid chart present with concise labels.
        self.assertIn("xychart-beta", report)
        self.assertIn('"aeson: canada dec"', report)
        self.assertIn('"aeson: citm rt"', report)

    def test_mixed_run_includes_ghc_compiler_highlight_row(self):
        mixed = _realworld_extra_results()
        mixed["programs"]["ghc-compiler"] = _ghc_compiler_results()["programs"]["ghc-compiler"]
        report = realworld.render_report(mixed)
        self.assertIn("## Real-World Programs Benchmark (`hsc` vs GHC, -O1)", report)
        self.assertIn("| **GHC Compiler (`ghc-compiler`)** |", report)
        self.assertIn("Runtime: **1.68x** (1.68x slower) · Build: **0.71x** (1.41x faster)", report)

    def test_describe_case_all_programs_and_edge_cases(self):
        self.assertEqual(
            realworld.describe_case("shellcheck", "neofetch -x -a -o all -f tty"),
            ("neofetch (tty)", "`neofetch` — lint all checks (`-f tty`)"),
        )
        self.assertEqual(
            realworld.describe_case("pandoc", "MANUAL.txt -f markdown -t html5"),
            ("markdown->html5", "`MANUAL.txt` — markdown → html5"),
        )
        self.assertEqual(
            realworld.describe_case("ghc", "5 files ppr 2"),
            ("ppr", "Parse + SDoc pretty-print 5 GHC 9.12.2 modules (×2 iters)"),
        )
        self.assertEqual(
            realworld.describe_case("custom", "weird-input"),
            ("weird-input", "`weird-input`"),
        )

        # Empty / zero-valued results must not raise ZeroDivisionError or StatisticsError.
        empty_report = realworld.render_report({"opt": 1, "programs": {}})
        self.assertIn("## Real-World Programs Benchmark", empty_report)

    def test_parse_max_link_seconds_valid_and_invalid(self):
        self.assertEqual(realworld.parse_max_link_seconds(None), {})
        self.assertEqual(
            realworld.parse_max_link_seconds(["ghc-compiler=500", "happy=18.5"]),
            {"ghc-compiler": 500.0, "happy": 18.5},
        )
        for bad in (
            ["ghc-compiler"],
            ["unknown-prog=10"],
            ["happy=10", "happy=12"],
            ["happy=abc"],
            ["happy=0"],
            ["happy=-5"],
            ["happy=nan"],
            ["happy=inf"],
        ):
            with self.assertRaises(ValueError, msg=bad):
                realworld.parse_max_link_seconds(bad)

    def test_check_link_time_regressions_and_formatting(self):
        res = _realworld_extra_results()
        # No limits -> unchecked
        unchecked = realworld.check_link_time_regressions(res, {})
        self.assertFalse(unchecked["checked"])
        self.assertEqual(realworld.format_link_time_guardrails(unchecked), "")

        # Pass case (happy 6.5s <= 18s, alex 5.1s <= 12s, aeson 8.9s <= 14s; unrun ghc ignored)
        limits = {"happy": 18.0, "alex": 12.0, "aeson": 14.0, "ghc": 45.0}
        passed = realworld.check_link_time_regressions(res, limits)
        self.assertTrue(passed["checked"])
        self.assertEqual(passed["failures"], [])
        self.assertEqual(len(passed["entries"]), 3)
        md_pass = realworld.format_link_time_guardrails(passed)
        self.assertIn("Compile-Time Guardrails", md_pass)
        self.assertIn("✅ PASS", md_pass)
        self.assertNotIn("❌ FAIL", md_pass)

        # Fail case (aeson 8.9s > 8.0s)
        failed = realworld.check_link_time_regressions(res, {"happy": 18.0, "aeson": 8.0})
        self.assertTrue(failed["checked"])
        self.assertEqual(len(failed["failures"]), 1)
        self.assertIn("aeson (hsc link): 8.9s > limit 8.0s", failed["failures"][0])
        md_fail = realworld.format_link_time_guardrails(failed)
        self.assertIn("❌ FAIL", md_fail)

        # Fallback to build_seconds when final_total_ms is absent/zero/None
        no_timing = {
            "programs": {
                "ghc": {"build_seconds": {"ghc": 10.0, "hsc": 50.0}, "build_timing": {"hsc": {"final_total_ms": None}}}
            }
        }
        fb = realworld.check_link_time_regressions(no_timing, {"ghc": 45.0})
        self.assertEqual(fb["entries"][0]["metric"], "hsc build")
        self.assertEqual(len(fb["failures"]), 1)

    def test_format_before_after_ratio(self):
        self.assertEqual(realworld.format_before_after_ratio(None), "-")
        self.assertEqual(realworld.format_before_after_ratio(0.0), "-")
        self.assertEqual(realworld.format_before_after_ratio(float("nan")), "-")
        self.assertEqual(realworld.format_before_after_ratio(1.0), "**1.000x** (0.0%)")
        self.assertEqual(realworld.format_before_after_ratio(1.05), "**1.050x** (+5.0%)")
        self.assertEqual(realworld.format_before_after_ratio(0.92), "**0.920x** (-8.0%)")
        self.assertEqual(realworld.format_before_after_ratio(1.12, bold_ratio=False), "1.120x (+12.0%)")

    def _before_after_results(self):
        res = _realworld_extra_results()
        res["has_before"] = True
        for pname, prog in res["programs"].items():
            prog["build_seconds"]["before"] = prog["build_seconds"]["hsc"] * 1.0
            prog["build_timing"]["before"] = _sample_hsc_timing(
                total_ms=prog["build_timing"]["hsc"]["final_total_ms"]
            )
            for cdata in prog["cases"].values():
                cdata["before"] = list(cdata["hsc"])
                cdata["before_min_ms"] = cdata["hsc_min_ms"]
                cdata["before_median_ms"] = cdata["hsc_median_ms"]
                cdata["before_same_output"] = True
        # Give happy a slight speedup and aeson a slight slowdown to exercise formatting
        res["programs"]["happy"]["build_seconds"]["before"] = 15.0
        res["programs"]["happy"]["build_timing"]["before"]["final_total_ms"] = 7000.0
        res["programs"]["happy"]["cases"]["GHC.Parser.y -g -a -c -o -"]["before_median_ms"] = 160.0
        res["programs"]["aeson"]["cases"]["canada.json decode 4"]["before_median_ms"] = 240.0
        return res

    def test_render_report_before_vs_after(self):
        res = self._before_after_results()
        report = realworld.render_report(res)
        self.assertIn("## Real-World Programs Benchmark (Before vs After vs GHC, -O1)", report)
        self.assertIn("| Metric | After / Before | After / GHC | Details |", report)
        self.assertIn("### 1. Runtime Speed (Before vs After vs GHC, -O1)", report)
        self.assertIn("| Program | Workload | Before med (ms) | After med (ms) | GHC med (ms) | After / Before | After / GHC | Output Parity |", report)
        self.assertIn("### 2. Compile Times (Before vs After vs GHC, -O1)", report)
        self.assertIn("| Program | Before (s) | After (s) | GHC (s) | After / Before | After / GHC | hsc link (s) |", report)
        self.assertIn("7.0 → 6.5", report)
        self.assertIn("| **total / geomean** |", report)
        self.assertIn("After (`hsc`) final executable link/optimise phases", report)
        self.assertIn("Before (`hsc`) final executable link/optimise phases", report)
        self.assertIn("Runtime regression check (-O1): After / Before median ratio", report)

    def test_check_runtime_and_compile_regressions_and_guardrails(self):
        # Without has_before -> unchecked
        no_before = _realworld_extra_results()
        self.assertFalse(realworld.check_runtime_regressions(no_before, max_runtime_regression=1.10)["checked"])
        self.assertFalse(realworld.check_compile_regressions(no_before, max_compile_regression=1.15)["checked"])

        res = self._before_after_results()
        # Limits omitted -> unchecked
        self.assertFalse(realworld.check_runtime_regressions(res)["checked"])
        self.assertFalse(realworld.check_compile_regressions(res)["checked"])

        # Pass case
        rt_ok = realworld.check_runtime_regressions(
            res, max_runtime_regression=1.10, max_runtime_case_regression=1.20, min_runtime_delta_ms=15.0
        )
        ct_ok = realworld.check_compile_regressions(
            res, max_compile_regression=1.15, max_compile_prog_regression=1.25, min_compile_delta_s=2.0
        )
        lk_ok = realworld.check_link_time_regressions(res, {"happy": 18.0, "alex": 12.0, "aeson": 14.0})
        self.assertTrue(rt_ok["checked"])
        self.assertEqual(rt_ok["failures"], [])
        self.assertTrue(ct_ok["checked"])
        self.assertEqual(ct_ok["failures"], [])
        md_ok = realworld.format_regression_guardrails(rt_ok, ct_ok, lk_ok)
        self.assertIn("### Runtime Regression Check (Before vs After)", md_ok)
        self.assertIn("### Compile-Time Regression Check (Before vs After)", md_ok)
        self.assertIn("### Compile-Time Guardrails (`hsc link` ceiling)", md_ok)
        self.assertIn("✅ **PASS**", md_ok)
        self.assertNotIn("❌ **FAIL**", md_ok)

        # Delta suppression: huge ratio on a tiny case (+5ms < 15ms; +0.5s < 2.0s) should not trigger single-item fail
        jitter = {
            "has_before": True,
            "programs": {
                "happy": {
                    "build_seconds": {"ghc": 5.0, "before": 1.0, "hsc": 1.5},
                    "cases": {
                        "GHC.Parser.y -g -a -c -o -": {"before_median_ms": 10.0, "hsc_median_ms": 15.0},
                        "GHC.Parser.y -g -c -o -": {"before_median_ms": 200.0, "hsc_median_ms": 140.0},
                    },
                },
                "alex": {
                    "build_seconds": {"ghc": 10.0, "before": 10.0, "hsc": 7.0},
                    "cases": {},
                },
            },
        }
        rt_sup = realworld.check_runtime_regressions(
            jitter, max_runtime_regression=1.10, max_runtime_case_regression=1.20, min_runtime_delta_ms=15.0
        )
        ct_sup = realworld.check_compile_regressions(
            jitter, max_compile_regression=1.15, max_compile_prog_regression=1.25, min_compile_delta_s=2.0
        )
        self.assertEqual(rt_sup["failures"], [])
        self.assertEqual(ct_sup["failures"], [])

        # Fail case: regress runtime & compile beyond both single and geomean thresholds
        bad = self._before_after_results()
        for prog in bad["programs"].values():
            prog["build_seconds"]["hsc"] = prog["build_seconds"]["before"] * 1.40 + 5.0
            for cdata in prog["cases"].values():
                cdata["hsc_median_ms"] = cdata["before_median_ms"] * 1.35 + 30.0
        # Also include a NaN/zero case to confirm graceful skipping
        bad["programs"]["happy"]["cases"]["bad-nan"] = {"before_median_ms": float("nan"), "hsc_median_ms": 100.0}
        rt_bad = realworld.check_runtime_regressions(
            bad, max_runtime_regression=1.10, max_runtime_case_regression=1.20, min_runtime_delta_ms=15.0
        )
        ct_bad = realworld.check_compile_regressions(
            bad, max_compile_regression=1.15, max_compile_prog_regression=1.25, min_compile_delta_s=2.0
        )
        self.assertTrue(any("geomean" in f for f in rt_bad["failures"]))
        self.assertTrue(any("happy /" in f for f in rt_bad["failures"]))
        self.assertTrue(any("geomean" in f for f in ct_bad["failures"]))
        self.assertTrue(any("aeson compile" in f for f in ct_bad["failures"]))
        md_bad = realworld.format_regression_guardrails(rt_bad, ct_bad, {"checked": False})
        self.assertIn("❌ **FAIL**", md_bad)
        self.assertIn("for >= +15ms", md_bad)
        self.assertIn("for >= +2.0s", md_bad)

    def test_cli_invalid_regression_args_rejected(self):
        import subprocess
        script = str(TOOLS_DIR / "realworld.py")
        for flag, val in (
            ("--max-runtime-regression", "1.0"),
            ("--max-runtime-regression", "0.9"),
            ("--max-runtime-regression", "nan"),
            ("--max-runtime-case-regression", "inf"),
            ("--min-runtime-delta-ms", "-1"),
            ("--max-compile-regression", "1.0"),
            ("--max-compile-prog-regression", "0.5"),
            ("--min-compile-delta-s", "-0.5"),
            ("--confirm-runs", "-1"),
        ):
            proc = subprocess.run(
                [sys.executable, script, "--hsc", "/bin/true", "--work", "/tmp/rw-unused", flag, val],
                capture_output=True,
                text=True,
            )
            self.assertEqual(proc.returncode, 2, (flag, val))
            self.assertIn("error:", proc.stderr)

    def test_link_time_slow_runner_waiver_and_regression(self):
        # Slow runner: both Before (72.0s) and After (71.6s) exceed 60s ceiling, After <= Before -> PASS (waived)
        res_slow_ok = {
            "has_before": True,
            "programs": {
                "shellcheck": {
                    "build_seconds": {"before": 167.7, "hsc": 163.9},
                    "build_timing": {
                        "before": {"final_total_ms": 72000.0},
                        "hsc": {"final_total_ms": 71600.0},
                    },
                }
            },
        }
        chk_ok = realworld.check_link_time_regressions(res_slow_ok, {"shellcheck": 60.0}, max_link_ratio=1.25)
        self.assertEqual(chk_ok["failures"], [])
        self.assertTrue(chk_ok["entries"][0]["ok"])
        self.assertTrue(chk_ok["entries"][0]["waived_slow_runner"])
        md_ok = realworld.format_link_time_guardrails(chk_ok)
        self.assertIn("slow runner: base 72.0s", md_ok)

        # Slow runner + real regression: Before 72.0s, After 95.0s (1.319x > 1.25x) -> FAIL
        res_slow_reg = {
            "has_before": True,
            "programs": {
                "shellcheck": {
                    "build_seconds": {"before": 167.7, "hsc": 210.0},
                    "build_timing": {
                        "before": {"final_total_ms": 72000.0},
                        "hsc": {"final_total_ms": 95000.0},
                    },
                }
            },
        }
        chk_reg = realworld.check_link_time_regressions(res_slow_reg, {"shellcheck": 60.0}, max_link_ratio=1.25)
        self.assertEqual(len(chk_reg["failures"]), 1)
        self.assertIn("Before: 72.0s", chk_reg["failures"][0])

        # PR pushed over ceiling: Before 55.0s <= 60s, After 63.0s > 60s -> FAIL
        res_pushed = {
            "has_before": True,
            "programs": {
                "shellcheck": {
                    "build_seconds": {"before": 140.0, "hsc": 150.0},
                    "build_timing": {
                        "before": {"final_total_ms": 55000.0},
                        "hsc": {"final_total_ms": 63000.0},
                    },
                }
            },
        }
        chk_pushed = realworld.check_link_time_regressions(res_pushed, {"shellcheck": 60.0}, max_link_ratio=1.25)
        self.assertEqual(len(chk_pushed["failures"]), 1)

        # Push to main (has_before=False): After 71.6s > 60s -> FAIL
        res_main = {
            "has_before": False,
            "programs": {
                "shellcheck": {
                    "build_seconds": {"hsc": 163.9},
                    "build_timing": {"hsc": {"final_total_ms": 71600.0}},
                }
            },
        }
        chk_main = realworld.check_link_time_regressions(res_main, {"shellcheck": 60.0}, max_link_ratio=1.25)
        self.assertEqual(len(chk_main["failures"]), 1)


if __name__ == "__main__":
    unittest.main()
