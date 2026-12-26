#!/usr/bin/env python3
"""Compare compile times and phase breakdowns: hsc (Before/After) against GHC.

Measures two complementary suites:
  1. `progs`  (`bench/progs/*.hs`): end-to-end native compilation at `-O0`/`-O1`/`-O2`, in both
              `cold` (no hsc cache, fresh outputdir) and `warm` (populated hsc module+native cache,
              clean outputdir rebuild) modes.
  2. `stress` (front-end stress workloads from `tools/compilebench.py`): instance lookup,
              application equalities, type substitution, wide kinds, module/boot/typed/view caches.

Headline wall-clock medians are measured WITHOUT profiling flags (zero instrumentation overhead),
followed by a dedicated profiling pass with `HSC_TIME=1` (for hsc) and `-ddump-timings` (for GHC)
so phase breakdowns and cross-compiler 4-bucket comparisons (Front-end / Optimise / Codegen /
Link & Other) are recorded cleanly.

Writes `compile_times.json` and `report.md` to `--work`, and optionally appends to `--summary`.
"""

import argparse
import json
import math
import os
from pathlib import Path
import platform
import shlex
import shutil
import statistics
import subprocess
import sys
import time

# Allow importing sibling modules in tools/ regardless of cwd.
TOOLS_DIR = Path(__file__).resolve().parent
if str(TOOLS_DIR) not in sys.path:
    sys.path.insert(0, str(TOOLS_DIR))

import compilebench
import timing_parse

ALL_STRESS_WORKLOADS = (
    "instance-lookup",
    "application-equalities",
    "type-substitution",
    "wide-kinds",
    "module-cache",
    "boot-cache",
    "typed-cache",
    "view-cache",
)

WARM_STRESS_WORKLOADS = frozenset({"boot-cache", "typed-cache", "view-cache"})
WARMUP_STRESS_WORKLOADS = frozenset({"module-cache", "boot-cache", "typed-cache", "view-cache"})


def geomean(values):
    positive = [v for v in values if v > 0]
    if not positive:
        return 1.0
    return math.exp(statistics.fmean(math.log(v) for v in positive))


def compiler_path(command):
    if command is None:
        return None
    return str(Path(shutil.which(command) or command).resolve())


def output_of(command, cwd=None):
    try:
        return subprocess.check_output(command, cwd=cwd, text=True, stderr=subprocess.DEVNULL).strip()
    except (OSError, subprocess.CalledProcessError):
        return None


def clean_base_env():
    env = dict(os.environ)
    for key in (
        "HSC_NO_CACHE", "HSC_NATIVE", "HSC_TIME", "HSC_TIME_TC", "HSC_PROGRESS",
        "HSC_DEBUG_CACHE", "HSC_DEBUG_SCHEME", "HSC_DEBUG_BINDS", "GHCRTS",
    ):
        env.pop(key, None)
    return env


def run_cmd(cmd, env, cwd, log_stem, timeout):
    start = time.monotonic()
    try:
        proc = subprocess.run(cmd, env=env, cwd=cwd, capture_output=True, text=True, timeout=timeout)
    except subprocess.TimeoutExpired as exc:
        log_stem.with_suffix(".stdout").write_text((exc.stdout or "") if isinstance(exc.stdout, str) else (exc.stdout or b"").decode(errors="replace"))
        log_stem.with_suffix(".stderr").write_text((exc.stderr or "") if isinstance(exc.stderr, str) else (exc.stderr or b"").decode(errors="replace"))
        raise SystemExit(f"compile timed out after {timeout}s: {' '.join(cmd)}") from exc
    elapsed = time.monotonic() - start
    log_stem.with_suffix(".stdout").write_text(proc.stdout)
    log_stem.with_suffix(".stderr").write_text(proc.stderr)
    if proc.returncode != 0:
        tail = "\n".join((proc.stderr or proc.stdout).splitlines()[-30:])
        raise SystemExit(f"compile failed (exit {proc.returncode}): {' '.join(cmd)}\n{tail}")
    return elapsed, proc.stdout, proc.stderr


def build_metadata(args, before, after, ghc):
    cpuinfo = Path("/proc/cpuinfo")
    model = next(
        (line.split(":", 1)[1].strip() for line in cpuinfo.read_text().splitlines() if line.startswith("model name")),
        "unknown",
    ) if cpuinfo.exists() else "unknown"
    meta = {
        "before_commit": output_of(["git", "rev-parse", "HEAD"], Path(before).parent) if before else None,
        "after_commit": output_of(["git", "rev-parse", "HEAD"], Path(after).parent),
        "platform": platform.platform(),
        "cpu_model": model,
        "cpu": args.cpu,
        "ghc": output_of([ghc, "--numeric-version"]),
        "rustc": output_of(["rustc", "--version"]),
        "hsc_libdir": os.environ.get("HSC_LIBDIR"),
    }
    if os.environ.get("GITHUB_RUN_ID"):
        meta["run_url"] = (
            f"{os.environ.get('GITHUB_SERVER_URL', 'https://github.com')}/"
            f"{os.environ['GITHUB_REPOSITORY']}/actions/runs/{os.environ['GITHUB_RUN_ID']}"
        )
    return meta


def measure_progs(
    sources, before, after, ghc, levels, cache_modes, runs, work, base_env, timeout,
    cold_runs=None, before_libdir=None, confirm_runs=0, max_item_regression=None, min_item_delta_ms=0.0,
):
    """Measure cold and/or warm end-to-end native compile times + phase profiles on bench/progs."""
    sides = []
    if before:
        sides.append(("Before", "hsc", before))
    sides.append(("After", "hsc", after))
    sides.append(("GHC", "ghc", ghc))

    progs_data = {}
    for cache_mode in cache_modes:
        mode_runs = (cold_runs if (cache_mode == "cold" and cold_runs is not None) else runs)
        mode_root = work / "progs" / cache_mode
        mode_root.mkdir(parents=True, exist_ok=True)
        progs_data[cache_mode] = {}

        # Separate XDG_CACHE_HOME per compiler side for warm runs so hsc's cache pruning never evicts a sibling.
        warm_caches = {
            side_name: mode_root / f"cache-{side_name.lower()}"
            for side_name, kind, _ in sides if kind == "hsc"
        }
        for p in warm_caches.values():
            p.mkdir(parents=True, exist_ok=True)

        for level in levels:
            level_key = f"O{level}"
            progs_data[cache_mode][level_key] = {}

            for source in sources:
                prog_name = source.stem
                flags_file = source.with_suffix(".flags")
                extra_flags = shlex.split(flags_file.read_text()) if flags_file.exists() else []
                prog_dir = mode_root / level_key / prog_name
                prog_dir.mkdir(parents=True, exist_ok=True)

                def make_env_and_cmd(side_name, kind, binary, out_dir, run_tag, profile=False):
                    env = dict(base_env)
                    if kind == "hsc":
                        if side_name == "Before" and before_libdir:
                            env["HSC_LIBDIR"] = before_libdir
                        if cache_mode == "cold":
                            env["HSC_NO_CACHE"] = "1"
                            cold_cache = out_dir / "xdg-cache"
                            shutil.rmtree(cold_cache, ignore_errors=True)
                            cold_cache.mkdir(parents=True, exist_ok=True)
                            env["XDG_CACHE_HOME"] = str(cold_cache)
                        else:
                            env["XDG_CACHE_HOME"] = str(warm_caches[side_name])
                        if profile:
                            env["HSC_TIME"] = "1"
                        opts = ["--native", f"-O{level}"]
                    else:
                        opts = [f"-O{level}"]
                        if profile:
                            opts.append("-ddump-timings")
                    exe = out_dir / "program"
                    cmd = [
                        binary, "-v0", "-fforce-recomp", *extra_flags, *opts,
                        str(source), "-outputdir", str(out_dir), "-o", str(exe),
                    ]
                    return env, cmd

                # Untimed warmup in warm mode so checked-module and native-unit caches are populated.
                if cache_mode == "warm":
                    for side_name, kind, binary in sides:
                        out_dir = prog_dir / f"{side_name.lower()}-warmup"
                        shutil.rmtree(out_dir, ignore_errors=True)
                        out_dir.mkdir(parents=True, exist_ok=True)
                        env, cmd = make_env_and_cmd(side_name, kind, binary, out_dir, "warmup", profile=False)
                        run_cmd(cmd, env, source.parent, out_dir / "build", timeout)
                        shutil.rmtree(out_dir, ignore_errors=True)

                # Alternating wall-clock runs (no profiling instrumentation).
                wall_samples = {side_name: [] for side_name, _, _ in sides}
                for r in range(mode_runs):
                    order = sides if r % 2 == 0 else list(reversed(sides))
                    for side_name, kind, binary in order:
                        out_dir = prog_dir / f"{side_name.lower()}-run-{r + 1}"
                        shutil.rmtree(out_dir, ignore_errors=True)
                        out_dir.mkdir(parents=True, exist_ok=True)
                        env, cmd = make_env_and_cmd(side_name, kind, binary, out_dir, f"run-{r + 1}", profile=False)
                        elapsed, _, _ = run_cmd(cmd, env, source.parent, out_dir / "build", timeout)
                        wall_samples[side_name].append(elapsed)
                        print(f"[progs/{cache_mode}/-O{level}] {prog_name} {side_name} run {r + 1}: {elapsed * 1000:.1f}ms", flush=True)
                        shutil.rmtree(out_dir, ignore_errors=True)

                initial_samples = None
                if before and confirm_runs > 0 and max_item_regression is not None:
                    b_med = statistics.median(wall_samples["Before"])
                    a_med = statistics.median(wall_samples["After"])
                    if (
                        b_med > 0
                        and (a_med / b_med) > max_item_regression
                        and (a_med - b_med) * 1000.0 >= min_item_delta_ms
                    ):
                        print(
                            f"[progs/{cache_mode}/-O{level}] confirming flagged {prog_name}: "
                            f"initial {a_med * 1000:.1f}ms vs {b_med * 1000:.1f}ms ({a_med / b_med:.3f}x) "
                            f"with {confirm_runs} paired runs",
                            flush=True,
                        )
                        hsc_pair = [("Before", "hsc", before), ("After", "hsc", after)]
                        confirm = {"Before": [], "After": []}
                        for r in range(confirm_runs):
                            order = hsc_pair if r % 2 == 0 else list(reversed(hsc_pair))
                            for side_name, kind, binary in order:
                                out_dir = prog_dir / f"{side_name.lower()}-confirm-{r + 1}"
                                shutil.rmtree(out_dir, ignore_errors=True)
                                out_dir.mkdir(parents=True, exist_ok=True)
                                env, cmd = make_env_and_cmd(side_name, kind, binary, out_dir, f"confirm-{r + 1}", profile=False)
                                elapsed, _, _ = run_cmd(cmd, env, source.parent, out_dir / "build", timeout)
                                confirm[side_name].append(elapsed)
                                print(f"[progs/{cache_mode}/-O{level}] {prog_name} {side_name} confirm {r + 1}: {elapsed * 1000:.1f}ms", flush=True)
                                shutil.rmtree(out_dir, ignore_errors=True)
                        initial_samples = {"Before": wall_samples["Before"], "After": wall_samples["After"]}
                        wall_samples["Before"] = confirm["Before"]
                        wall_samples["After"] = confirm["After"]

                # Single dedicated profiling pass with HSC_TIME=1 / -ddump-timings.
                profiles = {}
                for side_name, kind, binary in sides:
                    out_dir = prog_dir / f"{side_name.lower()}-profile"
                    shutil.rmtree(out_dir, ignore_errors=True)
                    out_dir.mkdir(parents=True, exist_ok=True)
                    env, cmd = make_env_and_cmd(side_name, kind, binary, out_dir, "profile", profile=True)
                    prof_elapsed, stdout, stderr = run_cmd(cmd, env, source.parent, out_dir / "build", timeout)
                    combined = stderr + "\n" + stdout
                    if kind == "hsc":
                        parsed = timing_parse.parse_hsc_time(combined)
                        buckets = timing_parse.bucket_hsc(parsed["phases_ms"], wall_ms=prof_elapsed * 1000.0)
                        profiles[side_name] = {
                            "profile_wall_ms": round(prof_elapsed * 1000.0, 3),
                            "phases_ms": parsed["phases_ms"],
                            "native_cache": parsed["native_cache"],
                            "buckets_ms": buckets,
                        }
                    else:
                        parsed = timing_parse.parse_ghc_timings(combined)
                        buckets = timing_parse.bucket_ghc(parsed["phases_ms"], wall_ms=prof_elapsed * 1000.0)
                        profiles[side_name] = {
                            "profile_wall_ms": round(prof_elapsed * 1000.0, 3),
                            "phases_ms": parsed["phases_ms"],
                            "alloc_bytes": parsed["alloc_bytes"],
                            "total_cpu_ms": parsed["total_cpu_ms"],
                            "total_alloc_bytes": parsed["total_alloc_bytes"],
                            "buckets_ms": buckets,
                        }
                    # Keep profile logs tiny; remove compiled binaries/objects.
                    for p in out_dir.iterdir():
                        if p.suffix not in (".stdout", ".stderr"):
                            if p.is_dir():
                                shutil.rmtree(p, ignore_errors=True)
                            else:
                                p.unlink(missing_ok=True)

                entry = {
                    "samples_s": wall_samples,
                    "median_ms": {k: round(statistics.median(v) * 1000.0, 3) for k, v in wall_samples.items()},
                    "best_ms": {k: round(min(v) * 1000.0, 3) for k, v in wall_samples.items()},
                    "profiles": profiles,
                }
                if initial_samples is not None:
                    entry["initial_samples_s"] = initial_samples
                progs_data[cache_mode][level_key][prog_name] = entry
    return progs_data


def setup_stress_workload(workload, wl_dir):
    wl_dir.mkdir(parents=True, exist_ok=True)
    if workload == "view-cache":
        return compilebench.view_sources(wl_dir), ["--make", "-no-link"]
    if workload == "typed-cache":
        return compilebench.typed_sources(wl_dir), ["--make", "-no-link"]
    if workload == "boot-cache":
        return compilebench.boot_sources(wl_dir), ["--make", "-no-link"]
    if workload == "module-cache":
        return compilebench.module_sources(wl_dir), ["--make", "-no-link"]
    if workload == "application-equalities":
        hs = wl_dir / "ApplicationEqualities.hs"
        hs.write_text(compilebench.application_equalities_source())
        return hs, ["-c"]
    if workload == "type-substitution":
        hs = wl_dir / "TypeSubstitution.hs"
        hs.write_text(compilebench.type_substitution_source())
        return hs, ["-c"]
    if workload == "wide-kinds":
        hs = wl_dir / "WideKinds.hs"
        hs.write_text(compilebench.wide_kinds_source())
        return hs, ["-c"]
    hs = wl_dir / "InstanceLookup.hs"
    hs.write_text(compilebench.source())
    return hs, ["-c"]


def measure_stress(
    workloads, before, after, ghc, runs, work, base_env, timeout,
    before_libdir=None, confirm_runs=0, max_item_regression=None, min_item_delta_ms=0.0,
):
    """Measure front-end stress workloads from compilebench.py with phase profiles."""
    stress_data = {}
    for workload in workloads:
        wl_dir = work / "stress" / workload
        shutil.rmtree(wl_dir, ignore_errors=True)
        hs, mode = setup_stress_workload(workload, wl_dir)
        warm = workload in WARM_STRESS_WORKLOADS
        warmups = 1 if workload in WARMUP_STRESS_WORKLOADS else 0

        compilers = []
        if before:
            compilers.append(("Before", "hsc", before, []))
        compilers.append(("After", "hsc", after, []))
        compilers.append(("GHC -O0", "ghc", ghc, ["-O0", *([] if warm else ["-fno-code"])]))
        compilers.append(("GHC -O1", "ghc", ghc, ["-O1", *([] if warm else ["-fno-code"])]))

        samples = {name: [] for name, _, _, _ in compilers}
        for r in range(-warmups, runs):
            order = compilers if (r < 0 or r % 2 == 0) else list(reversed(compilers))
            for name, kind, binary, flags in order:
                out = wl_dir / name.replace(" ", "-")
                out.mkdir(exist_ok=True)
                env = dict(base_env, XDG_CACHE_HOME=str(wl_dir / f"cache-{name.replace(' ', '-')}"))
                if name == "Before" and before_libdir:
                    env["HSC_LIBDIR"] = before_libdir
                if not warm:
                    env["HSC_NO_CACHE"] = "1"
                cmd = [
                    binary, *flags, *([] if warm else ["-fforce-recomp"]), *mode, str(hs),
                    "-i" + str(wl_dir), "-odir", str(out), "-hidir", str(out),
                ]
                tag = "warmup" if r < 0 else f"run-{r + 1}"
                elapsed, _, _ = run_cmd(cmd, env, wl_dir, out / tag, timeout)
                if r >= 0:
                    samples[name].append(elapsed)
                    print(f"[stress/{workload}] {name} run {r + 1}: {elapsed * 1000:.1f}ms", flush=True)

        initial_samples = None
        if before and confirm_runs > 0 and max_item_regression is not None:
            b_med = statistics.median(samples["Before"])
            a_med = statistics.median(samples["After"])
            if (
                b_med > 0
                and (a_med / b_med) > max_item_regression
                and (a_med - b_med) * 1000.0 >= min_item_delta_ms
            ):
                print(
                    f"[stress/{workload}] confirming flagged workload: "
                    f"initial {a_med * 1000:.1f}ms vs {b_med * 1000:.1f}ms ({a_med / b_med:.3f}x) "
                    f"with {confirm_runs} paired runs",
                    flush=True,
                )
                hsc_pair = [("Before", "hsc", before, []), ("After", "hsc", after, [])]
                confirm = {"Before": [], "After": []}
                for r in range(confirm_runs):
                    order = hsc_pair if r % 2 == 0 else list(reversed(hsc_pair))
                    for name, kind, binary, flags in order:
                        out = wl_dir / name.replace(" ", "-")
                        out.mkdir(exist_ok=True)
                        env = dict(base_env, XDG_CACHE_HOME=str(wl_dir / f"cache-{name.replace(' ', '-')}"))
                        if name == "Before" and before_libdir:
                            env["HSC_LIBDIR"] = before_libdir
                        if not warm:
                            env["HSC_NO_CACHE"] = "1"
                        cmd = [
                            binary, *flags, *([] if warm else ["-fforce-recomp"]), *mode, str(hs),
                            "-i" + str(wl_dir), "-odir", str(out), "-hidir", str(out),
                        ]
                        elapsed, _, _ = run_cmd(cmd, env, wl_dir, out / f"confirm-{r + 1}", timeout)
                        confirm[name].append(elapsed)
                        print(f"[stress/{workload}] {name} confirm {r + 1}: {elapsed * 1000:.1f}ms", flush=True)
                initial_samples = {"Before": samples["Before"], "After": samples["After"]}
                samples["Before"] = confirm["Before"]
                samples["After"] = confirm["After"]

        # Dedicated profiling pass per compiler. Reuse the warmed `-odir`/`-hidir` directory
        # so warm stress workloads profile the same warmed state measured above.
        profiles = {}
        for name, kind, binary, flags in compilers:
            out = wl_dir / name.replace(" ", "-")
            out.mkdir(exist_ok=True)
            env = dict(base_env, XDG_CACHE_HOME=str(wl_dir / f"cache-{name.replace(' ', '-')}"))
            if name == "Before" and before_libdir:
                env["HSC_LIBDIR"] = before_libdir
            if not warm:
                env["HSC_NO_CACHE"] = "1"
            prof_flags = list(flags)
            if kind == "hsc":
                env["HSC_TIME"] = "1"
            else:
                prof_flags.append("-ddump-timings")
            cmd = [
                binary, *prof_flags, *([] if warm else ["-fforce-recomp"]), *mode, str(hs),
                "-i" + str(wl_dir), "-odir", str(out), "-hidir", str(out),
            ]
            prof_elapsed, stdout, stderr = run_cmd(cmd, env, wl_dir, out / "profile", timeout)
            combined = stderr + "\n" + stdout
            if kind == "hsc":
                parsed = timing_parse.parse_hsc_time(combined)
                profiles[name] = {
                    "profile_wall_ms": round(prof_elapsed * 1000.0, 3),
                    "phases_ms": parsed["phases_ms"],
                    "buckets_ms": timing_parse.bucket_hsc(parsed["phases_ms"], wall_ms=prof_elapsed * 1000.0),
                }
            else:
                parsed = timing_parse.parse_ghc_timings(combined)
                profiles[name] = {
                    "profile_wall_ms": round(prof_elapsed * 1000.0, 3),
                    "phases_ms": parsed["phases_ms"],
                    "total_cpu_ms": parsed["total_cpu_ms"],
                    "total_alloc_bytes": parsed["total_alloc_bytes"],
                    "buckets_ms": timing_parse.bucket_ghc(parsed["phases_ms"], wall_ms=prof_elapsed * 1000.0),
                }

        entry = {
            "warm": warm,
            "samples_s": samples,
            "median_ms": {k: round(statistics.median(v) * 1000.0, 3) for k, v in samples.items()},
            "profiles": profiles,
        }
        if initial_samples is not None:
            entry["initial_samples_s"] = initial_samples
        stress_data[workload] = entry
    return stress_data


def _aggregate_buckets(programs_dict, side_name):
    totals = {b: 0.0 for b in timing_parse.BUCKETS}
    wall_total = 0.0
    for pdata in programs_dict.values():
        prof = pdata.get("profiles", {}).get(side_name)
        if not prof:
            continue
        wall_total += prof.get("profile_wall_ms", 0.0)
        b = prof.get("buckets_ms", {})
        for k in timing_parse.BUCKETS:
            totals[k] += b.get(k, 0.0)
    return totals, wall_total


def _aggregate_hsc_phases(programs_dict, side_name):
    phases = {}
    cache = None
    for pdata in programs_dict.values():
        prof = pdata.get("profiles", {}).get(side_name)
        if not prof:
            continue
        for k, v in prof.get("phases_ms", {}).items():
            phases[k] = phases.get(k, 0.0) + v
        nc = prof.get("native_cache")
        if nc:
            if cache is None:
                cache = {"units": 0, "hits": 0, "misses": 0}
            for ck in ("units", "hits", "misses"):
                cache[ck] += nc[ck]
    return phases, cache


def _aggregate_ghc_passes(programs_dict, side_name="GHC"):
    phases = {}
    allocs = {}
    total_cpu = 0.0
    total_alloc = 0
    for pdata in programs_dict.values():
        prof = pdata.get("profiles", {}).get(side_name)
        if not prof:
            continue
        for k, v in prof.get("phases_ms", {}).items():
            phases[k] = phases.get(k, 0.0) + v
        for k, v in prof.get("alloc_bytes", {}).items():
            allocs[k] = allocs.get(k, 0) + v
        total_cpu += prof.get("total_cpu_ms", 0.0)
        total_alloc += prof.get("total_alloc_bytes", 0)
    return {
        "phases_ms": phases,
        "alloc_bytes": allocs,
        "total_cpu_ms": total_cpu,
        "total_alloc_bytes": total_alloc,
    }


def render_report(evidence):
    meta = evidence["metadata"]
    has_before = evidence["has_before"]
    lines = [
        "# Compile-Time Comparison (hsc vs GHC)",
        "",
        f"Median of {evidence['runs']} alternating wall-clock builds (no profiling flags during headline timing). "
        f"Phase breakdowns collected via a dedicated `HSC_TIME=1` / `ghc -ddump-timings` pass.",
        f"CPU: {meta['cpu_model']}, affinity {meta['cpu'] if meta['cpu'] is not None else 'inherited'}. "
        f"GHC {meta['ghc']}. Ratios below 1 favour After / hsc.",
        "",
    ]

    # Executive summary
    summary_rows = []
    for cache_mode, levels_dict in evidence.get("progs", {}).items():
        for level_key, progs_dict in levels_dict.items():
            if not progs_dict:
                continue
            vs_before, vs_ghc = [], []
            for pdata in progs_dict.values():
                med = pdata["median_ms"]
                if has_before and med.get("Before", 0) > 0:
                    vs_before.append(med["After"] / med["Before"])
                if med.get("GHC", 0) > 0:
                    vs_ghc.append(med["After"] / med["GHC"])
            summary_rows.append((
                f"bench/progs ({cache_mode}, -{level_key})",
                f"{geomean(vs_before):.3f}" if vs_before else "-",
                f"{geomean(vs_ghc):.3f}" if vs_ghc else "-",
            ))

    stress_dict = evidence.get("stress", {})
    if stress_dict:
        s_before, s_ghc0, s_ghc1 = [], [], []
        for sdata in stress_dict.values():
            med = sdata["median_ms"]
            if has_before and med.get("Before", 0) > 0:
                s_before.append(med["After"] / med["Before"])
            if med.get("GHC -O0", 0) > 0:
                s_ghc0.append(med["After"] / med["GHC -O0"])
            if med.get("GHC -O1", 0) > 0:
                s_ghc1.append(med["After"] / med["GHC -O1"])
        summary_rows.append((
            "front-end stress (vs GHC -O1)",
            f"{geomean(s_before):.3f}" if s_before else "-",
            f"{geomean(s_ghc1):.3f}" if s_ghc1 else "-",
        ))

    if summary_rows:
        lines += [
            "## Summary (geomean compile time ratios)",
            "",
            "| Suite | After / Before | After / GHC |",
            "|---|---:|---:|",
        ]
        for label, rb, rg in summary_rows:
            lines.append(f"| {label} | {rb} | {rg} |")
        lines.append("")

    # Per-cache-mode & per-level details for bench/progs
    for cache_mode, levels_dict in evidence.get("progs", {}).items():
        mode_desc = (
            "Cold build (`HSC_NO_CACHE=1`, fresh `XDG_CACHE_HOME` & `-outputdir`)"
            if cache_mode == "cold"
            else "Warm rebuild (populated hsc module + native unit cache, fresh `-outputdir`)"
        )
        lines += [f"## Native Programs — {cache_mode.title()}", "", mode_desc, ""]
        for level_key, progs_dict in levels_dict.items():
            if not progs_dict:
                continue
            lines += [f"### {cache_mode.title()} -{level_key}", ""]
            if has_before:
                lines += [
                    "| Program | Before ms | After ms | GHC ms | After/Before | After/GHC |",
                    "|---|---:|---:|---:|---:|---:|",
                ]
            else:
                lines += [
                    "| Program | hsc ms | GHC ms | hsc/GHC |",
                    "|---|---:|---:|---:|",
                ]
            vs_before, vs_ghc = [], []
            prog_names = list(progs_dict.keys())
            for pname, pdata in progs_dict.items():
                med = pdata["median_ms"]
                rg = med["After"] / med["GHC"] if med["GHC"] > 0 else 1.0
                vs_ghc.append(rg)
                if has_before:
                    rb = med["After"] / med["Before"] if med["Before"] > 0 else 1.0
                    vs_before.append(rb)
                    lines.append(
                        f"| {pname} | {med['Before']:.1f} | {med['After']:.1f} | {med['GHC']:.1f} "
                        f"| {rb:.3f} | {rg:.3f} |"
                    )
                else:
                    lines.append(f"| {pname} | {med['After']:.1f} | {med['GHC']:.1f} | {rg:.3f} |")
            if has_before:
                lines.append(f"| **geomean** | | | | **{geomean(vs_before):.3f}** | **{geomean(vs_ghc):.3f}** |")
            else:
                lines.append(f"| **geomean** | | | **{geomean(vs_ghc):.3f}** |")
            lines.append("")

            # Mermaid chart of After/GHC compile time ratio
            lines += [
                "```mermaid",
                "xychart-beta",
                f'    title "Compile time ({cache_mode}, -{level_key}): hsc / GHC ratio (bar), parity (line)"',
                "    x-axis [" + ", ".join(f'"{n}"' for n in prog_names) + "]",
                f'    y-axis "Ratio" 0 --> {max(vs_ghc + [1.0]) * 1.1:.3f}',
                "    bar [" + ", ".join(f"{r:.3f}" for r in vs_ghc) + "]",
                "    line [" + ", ".join("1" for _ in prog_names) + "]",
                "```",
                "",
            ]

            # 4-bucket cross-compiler phase comparison (summed across all programs in this slice)
            sides_present = (["Before", "After", "GHC"] if has_before else ["After", "GHC"])
            agg = {s: _aggregate_buckets(progs_dict, s) for s in sides_present}
            lines += [
                f"#### Phase breakdown — {cache_mode} -{level_key} (sum across {len(prog_names)} programs)",
                "",
                "| Phase Bucket | " + " | ".join(f"{s} ms (%)" for s in sides_present) + " | After / GHC |",
                "|---|" + "---:|" * (len(sides_present) + 1),
            ]
            for bkey in timing_parse.BUCKETS:
                label = timing_parse.BUCKET_LABELS[bkey]
                cells = []
                for s in sides_present:
                    btot, wtot = agg[s]
                    val = btot[bkey]
                    pct = (100.0 * val / wtot) if wtot > 0 else 0.0
                    cells.append(f"{val:.1f} ({pct:.0f}%)")
                after_v = agg["After"][0][bkey]
                ghc_v = agg["GHC"][0][bkey]
                ratio = f"{after_v / ghc_v:.2f}x" if ghc_v >= 1.0 else "-"
                lines.append(f"| {label} | " + " | ".join(cells) + f" | {ratio} |")
            total_cells = [f"**{agg[s][1]:.1f}**" for s in sides_present]
            tot_ratio = f"**{agg['After'][1] / agg['GHC'][1]:.2f}x**" if agg["GHC"][1] > 0 else "-"
            lines.append("| **Profile Wall Total** | " + " | ".join(total_cells) + f" | {tot_ratio} |")
            lines.append("")

            # Detailed HSC phases + GHC top passes in collapsible block
            hsc_phases, hsc_cache = _aggregate_hsc_phases(progs_dict, "After")
            ghc_passes = _aggregate_ghc_passes(progs_dict, "GHC")
            lines += [
                f"<details><summary>Detailed compiler phases ({cache_mode} -{level_key})</summary>",
                "",
            ]
            lines += timing_parse.format_hsc_phase_table(hsc_phases, hsc_cache)
            lines.append("")
            lines += timing_parse.format_ghc_top_passes(ghc_passes, top_n=12)
            lines += ["", "</details>", ""]

    # Front-end stress workloads
    if stress_dict:
        lines += [
            "## Front-End & Cache Stress Workloads",
            "",
            "Synthetic stress tests from `tools/compilebench.py` isolating typechecker, instance lookup, "
            "type substitution, kind checking, and module/boot/typed/view caches.",
            "",
        ]
        if has_before:
            lines += [
                "| Workload | Mode | Before ms | After ms | GHC -O0 ms | GHC -O1 ms | After/Before | After/GHC -O1 |",
                "|---|---|---:|---:|---:|---:|---:|---:|",
            ]
        else:
            lines += [
                "| Workload | Mode | hsc ms | GHC -O0 ms | GHC -O1 ms | hsc/GHC -O1 |",
                "|---|---|---:|---:|---:|---:|",
            ]
        s_before, s_ghc1 = [], []
        wl_names = list(stress_dict.keys())
        for wl, sdata in stress_dict.items():
            med = sdata["median_ms"]
            mode_str = "warm" if sdata["warm"] else "cold"
            rg1 = med["After"] / med["GHC -O1"] if med["GHC -O1"] > 0 else 1.0
            s_ghc1.append(rg1)
            if has_before:
                rb = med["After"] / med["Before"] if med["Before"] > 0 else 1.0
                s_before.append(rb)
                lines.append(
                    f"| {wl} | {mode_str} | {med['Before']:.1f} | {med['After']:.1f} | "
                    f"{med['GHC -O0']:.1f} | {med['GHC -O1']:.1f} | {rb:.3f} | {rg1:.3f} |"
                )
            else:
                lines.append(
                    f"| {wl} | {mode_str} | {med['After']:.1f} | {med['GHC -O0']:.1f} | "
                    f"{med['GHC -O1']:.1f} | {rg1:.3f} |"
                )
        if has_before:
            lines.append(f"| **geomean** | | | | | | **{geomean(s_before):.3f}** | **{geomean(s_ghc1):.3f}** |")
        else:
            lines.append(f"| **geomean** | | | | | **{geomean(s_ghc1):.3f}** |")
        lines += [
            "",
            "```mermaid",
            "xychart-beta",
            '    title "Front-end stress: hsc / GHC -O1 ratio (bar), parity (line)"',
            "    x-axis [" + ", ".join(f'"{n}"' for n in wl_names) + "]",
            f'    y-axis "Ratio" 0 --> {max(s_ghc1 + [1.0]) * 1.1:.3f}',
            "    bar [" + ", ".join(f"{r:.3f}" for r in s_ghc1) + "]",
            "    line [" + ", ".join("1" for _ in wl_names) + "]",
            "```",
            "",
        ]

    return "\n".join(lines)


def check_regressions(evidence, max_suite_regression=None, max_item_regression=None, min_item_delta_ms=0.0):
    """Evaluate After/Before compile-time ratios against regression thresholds.

    Returns a dict with `checked`, configured thresholds, and `failures` (list of messages).
    """
    enabled = (
        evidence.get("has_before", False)
        and (max_suite_regression is not None or max_item_regression is not None)
    )
    failures = []
    if not enabled:
        return {
            "checked": False,
            "max_suite_regression": max_suite_regression,
            "max_item_regression": max_item_regression,
            "min_item_delta_ms": min_item_delta_ms,
            "failures": failures,
        }

    for cache_mode, levels_dict in evidence.get("progs", {}).items():
        for level_key, progs_dict in levels_dict.items():
            if not progs_dict:
                continue
            suite_label = f"bench/progs ({cache_mode}, -{level_key})"
            ratios = []
            for pname, pdata in progs_dict.items():
                med = pdata["median_ms"]
                before_ms = med.get("Before", 0.0)
                after_ms = med.get("After", 0.0)
                if not (math.isfinite(before_ms) and math.isfinite(after_ms)) or before_ms <= 0 or after_ms <= 0:
                    continue
                ratio = after_ms / before_ms
                ratios.append(ratio)
                if (
                    max_item_regression is not None
                    and ratio > max_item_regression
                    and (after_ms - before_ms) >= min_item_delta_ms
                ):
                    failures.append(
                        f"{suite_label} / {pname}: After/Before {ratio:.3f}x "
                        f"({after_ms:.1f}ms vs {before_ms:.1f}ms) > limit {max_item_regression:.3f}x"
                    )
            if ratios and max_suite_regression is not None:
                geo = geomean(ratios)
                if geo > max_suite_regression:
                    failures.append(
                        f"suite '{suite_label}': geomean After/Before {geo:.3f}x > limit {max_suite_regression:.3f}x"
                    )

    stress_dict = evidence.get("stress", {})
    if stress_dict:
        suite_label = "front-end stress"
        ratios = []
        for wl, sdata in stress_dict.items():
            med = sdata["median_ms"]
            before_ms = med.get("Before", 0.0)
            after_ms = med.get("After", 0.0)
            if not (math.isfinite(before_ms) and math.isfinite(after_ms)) or before_ms <= 0 or after_ms <= 0:
                continue
            ratio = after_ms / before_ms
            ratios.append(ratio)
            if (
                max_item_regression is not None
                and ratio > max_item_regression
                and (after_ms - before_ms) >= min_item_delta_ms
            ):
                failures.append(
                    f"{suite_label} / {wl}: After/Before {ratio:.3f}x "
                    f"({after_ms:.1f}ms vs {before_ms:.1f}ms) > limit {max_item_regression:.3f}x"
                )
        if ratios and max_suite_regression is not None:
            geo = geomean(ratios)
            if geo > max_suite_regression:
                failures.append(
                    f"suite '{suite_label}': geomean After/Before {geo:.3f}x > limit {max_suite_regression:.3f}x"
                )

    return {
        "checked": True,
        "max_suite_regression": max_suite_regression,
        "max_item_regression": max_item_regression,
        "min_item_delta_ms": min_item_delta_ms,
        "failures": failures,
    }


def _format_regression_section(regression_check):
    if not regression_check or not regression_check.get("checked"):
        return []
    limits = []
    if regression_check.get("max_suite_regression") is not None:
        limits.append(f"suite geomean <= {regression_check['max_suite_regression']:.2f}x")
    if regression_check.get("max_item_regression") is not None:
        item_desc = f"single program/workload <= {regression_check['max_item_regression']:.2f}x"
        min_delta = regression_check.get("min_item_delta_ms", 0.0)
        if min_delta and min_delta > 0:
            item_desc += f" (for >= +{min_delta:.0f}ms)"
        limits.append(item_desc)
    lines = ["## Compile-Time Regression Check", "", f"Limits: {', '.join(limits)}.", ""]
    failures = regression_check.get("failures", [])
    if not failures:
        lines.append("✅ **PASS** — no compile-time regressions exceeded the configured limits.")
    else:
        lines.append(f"❌ **FAIL** — {len(failures)} compile-time regression(s) exceeded limits:")
        lines.append("")
        for msg in failures:
            lines.append(f"- {msg}")
    lines.append("")
    return lines


def main():
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--before", help="baseline hsc binary (optional; omit to compare --after vs GHC only)")
    parser.add_argument("--before-libdir", help="optional HSC_LIBDIR for --before (defaults to current HSC_LIBDIR)")
    parser.add_argument("--after", required=True, help="candidate hsc binary")
    parser.add_argument("--ghc", default="ghc", help="GHC binary")
    parser.add_argument("--suite", choices=("all", "progs", "stress"), default="all")
    parser.add_argument("--levels", default="0,1", help="comma-separated optimisation levels for progs")
    parser.add_argument("--cache-modes", default="cold,warm", help="comma-separated cache modes: cold,warm")
    parser.add_argument("--runs", type=int, default=3, help="timed wall-clock runs per compiler")
    parser.add_argument("--cold-runs", type=int, default=None,
                        help="optional override for cold prog build runs (defaults to --runs)")
    parser.add_argument("--confirm-runs", type=int, default=0,
                        help="if > 0, tightly re-measure any single program/workload that trips --max-item-regression")
    parser.add_argument("--cpu", help="CPU to pin to, or 'auto' for the lowest available")
    parser.add_argument("--program", action="append", help="program stem in --bench; repeat to select several")
    parser.add_argument("--stress-workload", action="append", choices=ALL_STRESS_WORKLOADS,
                        help="stress workload(s) to run (default: all)")
    parser.add_argument("--bench", type=Path, default=Path("bench/progs"))
    parser.add_argument("--work", type=Path, default=Path("target/compile-compare"))
    parser.add_argument("--summary", type=Path, help="append report to this Markdown file")
    parser.add_argument("--timeout", type=float, default=600)
    parser.add_argument("--max-suite-regression", type=float, default=None,
                        help="fail if any suite geomean After/Before exceeds this ratio (e.g. 1.10)")
    parser.add_argument("--max-item-regression", type=float, default=None,
                        help="fail if any single program or stress workload After/Before exceeds this ratio (e.g. 1.25)")
    parser.add_argument("--min-item-delta-ms", type=float, default=0.0,
                        help="minimum absolute slowdown in ms for --max-item-regression to trigger (default: 0)")
    args = parser.parse_args()

    if args.runs < 1 or args.timeout <= 0 or (args.cold_runs is not None and args.cold_runs < 1):
        parser.error("--runs, --cold-runs, and --timeout must be positive")
    if args.confirm_runs < 0:
        parser.error("--confirm-runs must be nonnegative")
    if args.max_suite_regression is not None and (
        not math.isfinite(args.max_suite_regression) or args.max_suite_regression <= 1.0
    ):
        parser.error("--max-suite-regression must be a finite number > 1.0")
    if args.max_item_regression is not None and (
        not math.isfinite(args.max_item_regression) or args.max_item_regression <= 1.0
    ):
        parser.error("--max-item-regression must be a finite number > 1.0")
    if not math.isfinite(args.min_item_delta_ms) or args.min_item_delta_ms < 0.0:
        parser.error("--min-item-delta-ms must be a finite nonnegative number")
    try:
        levels = sorted({int(x) for x in args.levels.split(",") if x.strip()})
    except ValueError:
        parser.error("--levels must be comma-separated integers 0..2")
    if not levels or not all(0 <= lvl <= 2 for lvl in levels):
        parser.error("--levels must name levels 0 to 2")

    cache_modes = [m.strip() for m in args.cache_modes.split(",") if m.strip()]
    if not cache_modes or any(m not in ("cold", "warm") for m in cache_modes):
        parser.error("--cache-modes must be comma-separated values from {cold,warm}")

    if args.cpu is not None:
        if not hasattr(os, "sched_setaffinity"):
            parser.error("--cpu needs sched_setaffinity")
        avail = os.sched_getaffinity(0)
        args.cpu = min(avail) if args.cpu == "auto" else int(args.cpu)
        if args.cpu not in avail:
            parser.error("--cpu must name an available CPU")
        os.sched_setaffinity(0, {args.cpu})

    before = compiler_path(args.before)
    before_libdir = str(Path(args.before_libdir).resolve()) if args.before_libdir else None
    after = compiler_path(args.after)
    ghc = compiler_path(args.ghc)
    work = args.work.resolve()
    work.mkdir(parents=True, exist_ok=True)
    base_env = clean_base_env()

    evidence = {
        "runs": args.runs,
        "cold_runs": args.cold_runs if args.cold_runs is not None else args.runs,
        "has_before": before is not None,
        "levels": levels,
        "cache_modes": cache_modes,
        "metadata": build_metadata(args, before, after, ghc),
        "progs": {},
        "stress": {},
    }

    if args.suite in ("all", "progs"):
        sources = sorted(args.bench.resolve().glob("*.hs"))
        if args.program:
            missing = set(args.program) - {s.stem for s in sources}
            if missing:
                parser.error("unknown programs: " + ", ".join(sorted(missing)))
            sources = [s for s in sources if s.stem in args.program]
        if not sources:
            parser.error(f"no .hs benchmarks found in {args.bench}")
        evidence["progs"] = measure_progs(
            sources, before, after, ghc, levels, cache_modes, args.runs, work, base_env, args.timeout,
            cold_runs=args.cold_runs, before_libdir=before_libdir,
            confirm_runs=args.confirm_runs, max_item_regression=args.max_item_regression,
            min_item_delta_ms=args.min_item_delta_ms,
        )
        (work / "compile_times.json").write_text(json.dumps(evidence, indent=2) + "\n")

    if args.suite in ("all", "stress"):
        workloads = args.stress_workload or list(ALL_STRESS_WORKLOADS)
        evidence["stress"] = measure_stress(
            workloads, before, after, ghc, args.runs, work, base_env, args.timeout,
            before_libdir=before_libdir,
            confirm_runs=args.confirm_runs, max_item_regression=args.max_item_regression,
            min_item_delta_ms=args.min_item_delta_ms,
        )
        (work / "compile_times.json").write_text(json.dumps(evidence, indent=2) + "\n")

    regression_check = check_regressions(
        evidence,
        max_suite_regression=args.max_suite_regression,
        max_item_regression=args.max_item_regression,
        min_item_delta_ms=args.min_item_delta_ms,
    )
    evidence["regression_check"] = regression_check
    (work / "compile_times.json").write_text(json.dumps(evidence, indent=2) + "\n")

    report_md = render_report(evidence)
    reg_lines = _format_regression_section(regression_check)
    if reg_lines:
        report_md = report_md + "\n" + "\n".join(reg_lines)
    (work / "report.md").write_text(report_md + "\n")
    if args.summary:
        with args.summary.open("a") as f:
            f.write(report_md + "\n")
    print(report_md)
    if regression_check["failures"]:
        raise SystemExit(
            "compile-time regression check failed:\n  - "
            + "\n  - ".join(regression_check["failures"])
        )


if __name__ == "__main__":
    main()
