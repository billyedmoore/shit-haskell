#!/usr/bin/env python3
r"""Compare native program runtime: before/after hsc against GHC, level for level.

Every program is built by each compiler at each optimisation level (`-O0`, `-O1`, `-O2` by
default): hsc with `--native -On`, GHC with `-On`. Builds and correctness warmups are untimed.
Timed samples alternate order and verify that stdout, stderr and exit status agree across every
build. Run without competing local jobs.

Writes `times.json` (samples, commands, metadata) and `chart.md` (a report) to the work
directory; `--summary` appends the report to a file too (a CI step summary).

Build-time environment: `--before-env KEY=VALUE` / `--after-env KEY=VALUE` set a variable and
`--before-unset KEY` / `--after-unset KEY` remove an inherited one, for that side's hsc builds
only (repeatable). The `HSC_NO_*` switches are on when present, whatever the value, so turning
an inherited one off needs `--*-unset`, not `=0`. GHC builds and every timed run use the same
unmodified environment. Each side's builds get a module cache of their own when their `HSC_*`
build environments differ (hsc's cache key does not include them). Every build starts from an
empty output directory, so a rerun in the same work directory always rebuilds.

One-binary A/B of an optimisation switch, e.g. with and without inline propagation at -O2:

    python3 tools/runtimebench.py --before target/release/hsc --after target/release/hsc \
        --before-env HSC_NO_INLINE_PROP=1 --levels 2 --runs 5 --cpu auto

Limits: this measures the switch inside one compiler, not a commit against its parent: code
the switch does not guard (and passes reacting to its absence) stays as built. The variables are
read by hsc itself, so a misspelt name silently compares a build with itself; check the
recorded `build_env` (and the generated code, if in doubt). Use a release-profile hsc for
walltime numbers, not the `fast` profile.
"""

import argparse
import hashlib
import re
import json
import math
import os
from pathlib import Path
import platform
import shlex
import shutil
import statistics
import subprocess
import time


def run(command, env, cwd, stdin, log, timeout):
    start = time.monotonic()
    try:
        proc = subprocess.run(command, env=env, cwd=cwd, input=stdin,
                              capture_output=True, timeout=timeout)
    except subprocess.TimeoutExpired as error:
        log.with_suffix(".stdout").write_bytes(error.stdout or b"")
        log.with_suffix(".stderr").write_bytes(error.stderr or b"")
        raise SystemExit(f"timed out: see {log}") from error
    elapsed = time.monotonic() - start
    log.with_suffix(".stdout").write_bytes(proc.stdout)
    log.with_suffix(".stderr").write_bytes(proc.stderr)
    if proc.returncode:
        raise SystemExit(f"exit {proc.returncode}: see {log}")
    return elapsed, (proc.stdout, proc.stderr, proc.returncode)


ENV_NAME = re.compile(r"[A-Za-z_][A-Za-z0-9_]*\Z")
# Variables this tool sets or clears itself for every build.
RESERVED = {"XDG_CACHE_HOME", "HSC_NO_CACHE", "HSC_NATIVE", "HSC_TIME", "HSC_TIME_TC", "HSC_PROGRESS",
            "HSC_DEBUG_CACHE", "HSC_DEBUG_SCHEME", "HSC_DEBUG_BINDS", "GHCRTS"}


def build_overrides(parser, side, sets, unsets):
    """A side's validated build-time overrides: {"set": {key: value}, "unset": [key]}."""
    assigned, removed = {}, []
    for item in sets or []:
        key, eq, value = item.partition("=")
        if not eq or not ENV_NAME.match(key):
            parser.error(f"--{side}-env takes KEY=VALUE with a variable name, not {item!r}")
        if key in assigned and assigned[key] != value:
            parser.error(f"--{side}-env sets {key} twice")
        assigned[key] = value
    for key in unsets or []:
        if not ENV_NAME.match(key):
            parser.error(f"--{side}-unset takes a variable name, not {key!r}")
        if key in assigned:
            parser.error(f"{key} is both set and unset for {side}")
        if key not in removed:
            removed.append(key)
    clash = sorted(RESERVED & (set(assigned) | set(removed)))
    if clash:
        parser.error(f"--{side}-env/--{side}-unset cannot change {', '.join(clash)}: runtimebench sets them")
    if "\0" in "".join(assigned.values()):
        parser.error(f"--{side}-env values cannot contain NUL")
    return {"set": dict(sorted(assigned.items())), "unset": sorted(removed)}


def build_env(base, overrides, work):
    """The environment of one side's hsc builds, with a module cache for its HSC_* settings."""
    env = dict(base)
    for key in overrides["unset"]:
        env.pop(key, None)
    env.update(overrides["set"])
    hsc = sorted((k, v) for k, v in env.items() if k.startswith("HSC_"))
    if hsc != sorted((k, v) for k, v in base.items() if k.startswith("HSC_")):
        digest = hashlib.sha256(json.dumps(hsc).encode()).hexdigest()[:16]
        env["XDG_CACHE_HOME"] = str(work / f"cache-{digest}")
    return env


def describe_overrides(overrides):
    parts = [f"`{k}={v}`" for k, v in overrides["set"].items()] + [f"unset `{k}`" for k in overrides["unset"]]
    return ", ".join(parts) if parts else "none"


def compiler_path(command):
    return str(Path(shutil.which(command) or command).resolve())


def output_of(command, cwd=None):
    try:
        return subprocess.check_output(command, cwd=cwd, text=True, stderr=subprocess.DEVNULL).strip()
    except (OSError, subprocess.CalledProcessError):
        return None


def metadata(args, before, after, ghc):
    cpuinfo = Path("/proc/cpuinfo")
    model = next((line.split(":", 1)[1].strip() for line in cpuinfo.read_text().splitlines()
                  if line.startswith("model name")), "unknown") if cpuinfo.exists() else "unknown"
    meta = dict(
        # A compiler built in a checkout (`<repo>/target/release/hsc`) names its commit.
        before_commit=output_of(["git", "rev-parse", "HEAD"], Path(before).parent) if before else None,
        after_commit=output_of(["git", "rev-parse", "HEAD"], Path(after).parent),
        platform=platform.platform(), cpu_model=model, cpu=args.cpu,
        ghc=output_of([ghc, "--numeric-version"]), rustc=output_of(["rustc", "--version"]),
        hsc_libdir=os.environ.get("HSC_LIBDIR"))
    if os.environ.get("GITHUB_RUN_ID"):
        meta["run_url"] = (f"{os.environ.get('GITHUB_SERVER_URL', 'https://github.com')}/"
                           f"{os.environ['GITHUB_REPOSITORY']}/actions/runs/{os.environ['GITHUB_RUN_ID']}")
    return meta


def geomean(values):
    return math.exp(statistics.fmean(math.log(v) for v in values))


def report(evidence, levels):
    meta = evidence["metadata"]
    has_before = evidence.get("has_before", True)
    lines = [
        f"Native runtime; median of {evidence['runs']} alternating samples, "
        f"{evidence['warmups']} untimed correctness warmups per build.",
        "Builds excluded; process startup included. Every stdout/stderr/exit result agrees across all builds.",
        f"hsc builds with `--native -On`, GHC with `-On` (default RTS settings). "
        f"CPU: {meta['cpu_model']}, affinity {meta['cpu'] if meta['cpu'] is not None else 'inherited'}. "
        f"GHC {meta['ghc']}.",
        "Ratios below 1 favour After." if has_before else "Ratios below 1 favour hsc.", ""]
    overrides = evidence.get("build_env", {})
    if any(o["set"] or o["unset"] for o in overrides.values()):
        lines[-1:-1] = [f"hsc build environment: Before {describe_overrides(overrides['before'])}; "
                        f"After {describe_overrides(overrides['after'])}. "
                        "GHC builds and every timed run use the unmodified environment."]
    programs = evidence["programs"]
    for level in levels:
        before, after, ghc = (f"{who} -O{level}" for who in ("Before", "After", "GHC"))
        if has_before:
            lines += [f"### -O{level}", "",
                      "| Program | Before ms | After ms | GHC ms | After/Before | After/GHC |",
                      "|---|---:|---:|---:|---:|---:|"]
        else:
            lines += [f"### -O{level}", "",
                      "| Program | hsc ms | GHC ms | hsc/GHC |",
                      "|---|---:|---:|---:|"]
        vs_before, vs_ghc = [], []
        for name, p in programs.items():
            m = p["medians"]
            vs_ghc.append(m[after] / m[ghc])
            if has_before:
                vs_before.append(m[after] / m[before])
                lines.append(f"| {name} | {m[before] * 1000:.3f} | {m[after] * 1000:.3f} | {m[ghc] * 1000:.3f} "
                             f"| {vs_before[-1]:.3f} | {vs_ghc[-1]:.3f} |")
            else:
                lines.append(f"| {name} | {m[after] * 1000:.3f} | {m[ghc] * 1000:.3f} | {vs_ghc[-1]:.3f} |")
        if has_before:
            lines += [f"| **geomean** | | | | **{geomean(vs_before):.3f}** | **{geomean(vs_ghc):.3f}** |", ""]
        else:
            lines += [f"| **geomean** | | | **{geomean(vs_ghc):.3f}** |", ""]
        lines += ["```mermaid", "xychart-beta",
                  f'    title "-O{level}: {"After" if has_before else "hsc"} runtime / GHC runtime (bar), parity (line)"',
                  "    x-axis [" + ", ".join(f'"{name}"' for name in programs) + "]",
                  f'    y-axis "Ratio" 0 --> {max(vs_ghc + [1.0]) * 1.1:.3f}',
                  "    bar [" + ", ".join(f"{r:.3f}" for r in vs_ghc) + "]",
                  "    line [" + ", ".join("1" for _ in programs) + "]", "```", ""]
    lines += format_runtime_regression_section(evidence.get("runtime_regression_check"))
    if any(p.get("build_times") for p in programs.values()):
        lines += ["## Compile time", "",
                  "Wall-clock compile time during benchmark setup (shared hsc module cache across programs; "
                  f"ratios below 1 favour {'After' if has_before else 'hsc'}).", ""]
        for level in levels:
            before, after, ghc = (f"{who} -O{level}" for who in ("Before", "After", "GHC"))
            if has_before:
                lines += [f"### Compile -O{level}", "",
                          "| Program | Before ms | After ms | GHC ms | After/Before | After/GHC |",
                          "|---|---:|---:|---:|---:|---:|"]
            else:
                lines += [f"### Compile -O{level}", "",
                          "| Program | hsc ms | GHC ms | hsc/GHC |",
                          "|---|---:|---:|---:|"]
            vs_before, vs_ghc = [], []
            for name, p in programs.items():
                bt = p.get("build_times")
                if not bt or after not in bt or ghc not in bt:
                    continue
                if has_before and before not in bt:
                    continue
                rg = bt[after] / bt[ghc] if bt[ghc] > 0 else 1.0
                vs_ghc.append(rg)
                if has_before:
                    rb = bt[after] / bt[before] if bt[before] > 0 else 1.0
                    vs_before.append(rb)
                    lines.append(f"| {name} | {bt[before] * 1000:.1f} | {bt[after] * 1000:.1f} | {bt[ghc] * 1000:.1f} "
                                 f"| {rb:.3f} | {rg:.3f} |")
                else:
                    lines.append(f"| {name} | {bt[after] * 1000:.1f} | {bt[ghc] * 1000:.1f} | {rg:.3f} |")
            if has_before and vs_before:
                lines += [f"| **geomean** | | | | **{geomean(vs_before):.3f}** | **{geomean(vs_ghc):.3f}** |", ""]
            elif not has_before and vs_ghc:
                lines += [f"| **geomean** | | | **{geomean(vs_ghc):.3f}** |", ""]
    lines += format_compile_regression_section(evidence.get("compile_regression_check"))
    return "\n".join(lines)


def check_runtime_regressions(
    evidence,
    levels,
    max_runtime_regression=None,
    max_runtime_prog_regression=None,
    min_runtime_delta_ms=0.0,
):
    """Evaluate After/Before median runtime ratios across levels against regression limits."""
    enabled = (
        evidence.get("has_before", True)
        and (max_runtime_regression is not None or max_runtime_prog_regression is not None)
    )
    failures = []
    if not enabled:
        return {
            "checked": False,
            "max_runtime_regression": max_runtime_regression,
            "max_runtime_prog_regression": max_runtime_prog_regression,
            "min_runtime_delta_ms": min_runtime_delta_ms,
            "failures": failures,
        }
    programs = evidence.get("programs", {})
    for level in levels:
        before, after = f"Before -O{level}", f"After -O{level}"
        ratios = []
        for name, p in programs.items():
            med = p.get("medians")
            if not med or before not in med or after not in med:
                continue
            b_s, a_s = med[before], med[after]
            if not (math.isfinite(b_s) and math.isfinite(a_s)) or b_s <= 0 or a_s <= 0:
                continue
            ratio = a_s / b_s
            ratios.append(ratio)
            if (
                max_runtime_prog_regression is not None
                and ratio > max_runtime_prog_regression
                and (a_s - b_s) * 1000.0 >= min_runtime_delta_ms
            ):
                failures.append(
                    f"Runtime -O{level} / {name}: After/Before {ratio:.3f}x "
                    f"({a_s * 1000:.1f}ms vs {b_s * 1000:.1f}ms) "
                    f"> limit {max_runtime_prog_regression:.3f}x"
                )
        if ratios and max_runtime_regression is not None:
            geo = geomean(ratios)
            if geo > max_runtime_regression:
                failures.append(
                    f"Runtime -O{level} geomean After/Before {geo:.3f}x > limit {max_runtime_regression:.3f}x"
                )
    return {
        "checked": True,
        "max_runtime_regression": max_runtime_regression,
        "max_runtime_prog_regression": max_runtime_prog_regression,
        "min_runtime_delta_ms": min_runtime_delta_ms,
        "failures": failures,
    }


def format_runtime_regression_section(regression_check):
    if not regression_check or not regression_check.get("checked"):
        return []
    limits = []
    if regression_check.get("max_runtime_regression") is not None:
        limits.append(f"level geomean <= {regression_check['max_runtime_regression']:.2f}x")
    if regression_check.get("max_runtime_prog_regression") is not None:
        prog_desc = f"single program <= {regression_check['max_runtime_prog_regression']:.2f}x"
        min_delta = regression_check.get("min_runtime_delta_ms", 0.0)
        if min_delta and min_delta > 0:
            prog_desc += f" (for >= +{min_delta:.0f}ms)"
        limits.append(prog_desc)
    lines = ["## Runtime Regression Check", "", f"Limits: {', '.join(limits)}.", ""]
    failures = regression_check.get("failures", [])
    if not failures:
        lines.append("✅ **PASS** — no runtime regressions exceeded the configured limits.")
    else:
        lines.append(f"❌ **FAIL** — {len(failures)} runtime regression(s) exceeded limits:")
        lines.append("")
        for msg in failures:
            lines.append(f"- {msg}")
    lines.append("")
    return lines


def check_compile_regressions(
    evidence,
    levels,
    max_compile_regression=None,
    max_compile_prog_regression=None,
    min_compile_delta_ms=0.0,
):
    """Evaluate After/Before compile-time ratios across levels against regression limits."""
    enabled = (
        evidence.get("has_before", True)
        and (max_compile_regression is not None or max_compile_prog_regression is not None)
    )
    failures = []
    if not enabled:
        return {
            "checked": False,
            "max_compile_regression": max_compile_regression,
            "max_compile_prog_regression": max_compile_prog_regression,
            "min_compile_delta_ms": min_compile_delta_ms,
            "failures": failures,
        }
    programs = evidence.get("programs", {})
    for level in levels:
        before, after = f"Before -O{level}", f"After -O{level}"
        ratios = []
        for name, p in programs.items():
            bt = p.get("build_times")
            if not bt or before not in bt or after not in bt:
                continue
            b_s, a_s = bt[before], bt[after]
            if not (math.isfinite(b_s) and math.isfinite(a_s)) or b_s <= 0 or a_s <= 0:
                continue
            ratio = a_s / b_s
            ratios.append(ratio)
            if (
                max_compile_prog_regression is not None
                and ratio > max_compile_prog_regression
                and (a_s - b_s) * 1000.0 >= min_compile_delta_ms
            ):
                failures.append(
                    f"Compile -O{level} / {name}: After/Before {ratio:.3f}x "
                    f"({a_s * 1000:.1f}ms vs {b_s * 1000:.1f}ms) "
                    f"> limit {max_compile_prog_regression:.3f}x"
                )
        if ratios and max_compile_regression is not None:
            geo = geomean(ratios)
            if geo > max_compile_regression:
                failures.append(
                    f"Compile -O{level} geomean After/Before {geo:.3f}x > limit {max_compile_regression:.3f}x"
                )
    return {
        "checked": True,
        "max_compile_regression": max_compile_regression,
        "max_compile_prog_regression": max_compile_prog_regression,
        "min_compile_delta_ms": min_compile_delta_ms,
        "failures": failures,
    }


def format_compile_regression_section(regression_check):
    if not regression_check or not regression_check.get("checked"):
        return []
    limits = []
    if regression_check.get("max_compile_regression") is not None:
        limits.append(f"level geomean <= {regression_check['max_compile_regression']:.2f}x")
    if regression_check.get("max_compile_prog_regression") is not None:
        prog_desc = f"single program <= {regression_check['max_compile_prog_regression']:.2f}x"
        min_delta = regression_check.get("min_compile_delta_ms", 0.0)
        if min_delta and min_delta > 0:
            prog_desc += f" (for >= +{min_delta:.0f}ms)"
        limits.append(prog_desc)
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
    parser.add_argument("--after", required=True)
    parser.add_argument("--ghc", default="ghc")
    parser.add_argument("--levels", default="0,1,2", help="comma-separated optimisation levels")
    parser.add_argument("--runs", type=int, default=3)
    parser.add_argument("--warmups", type=int, default=1)
    parser.add_argument("--confirm-runs", type=int, default=0,
                        help="if > 0, tightly re-measure any single program/level cell that trips --max-runtime-prog-regression")
    parser.add_argument("--cpu", help="CPU to pin to, or 'auto' for the lowest available")
    parser.add_argument("--program", action="append", help="program stem; repeat to select several")
    parser.add_argument("--bench", type=Path, default=Path("bench/progs"))
    parser.add_argument("--work", type=Path, default=Path("target/runtimebench"))
    parser.add_argument("--summary", type=Path, help="also append the report to this file")
    parser.add_argument("--timeout", type=float, default=600)
    parser.add_argument("--max-runtime-regression", type=float, default=None,
                        help="fail if Runtime -On geomean After/Before exceeds this ratio (e.g. 1.10)")
    parser.add_argument("--max-runtime-prog-regression", type=float, default=None,
                        help="fail if any single program runtime After/Before exceeds this ratio (e.g. 1.25)")
    parser.add_argument("--min-runtime-delta-ms", type=float, default=0.0,
                        help="minimum absolute runtime slowdown in ms for --max-runtime-prog-regression to trigger (default: 0)")
    parser.add_argument("--max-compile-regression", type=float, default=None,
                        help="fail if Compile -On geomean After/Before exceeds this ratio (e.g. 1.10)")
    parser.add_argument("--max-compile-prog-regression", type=float, default=None,
                        help="fail if any single program compile After/Before exceeds this ratio (e.g. 1.35)")
    parser.add_argument("--min-compile-delta-ms", type=float, default=0.0,
                        help="minimum absolute slowdown in ms for --max-compile-prog-regression to trigger (default: 0)")
    for side in ("before", "after"):
        parser.add_argument(f"--{side}-env", action="append", metavar="KEY=VALUE",
                            help=f"set a variable for the {side} hsc builds only; repeatable")
        parser.add_argument(f"--{side}-unset", action="append", metavar="KEY",
                            help=f"remove a variable for the {side} hsc builds only; repeatable")
    args = parser.parse_args()
    overrides = {side: build_overrides(parser, side, getattr(args, f"{side}_env"), getattr(args, f"{side}_unset"))
                 for side in ("before", "after")}
    if args.runs < 1 or args.warmups < 0 or args.confirm_runs < 0 or args.timeout <= 0:
        parser.error("runs/timeout must be positive and warmups/confirm-runs nonnegative")
    for flag, val in (
        ("--max-runtime-regression", args.max_runtime_regression),
        ("--max-runtime-prog-regression", args.max_runtime_prog_regression),
        ("--max-compile-regression", args.max_compile_regression),
        ("--max-compile-prog-regression", args.max_compile_prog_regression),
    ):
        if val is not None and (not math.isfinite(val) or val <= 1.0):
            parser.error(f"{flag} must be a finite number > 1.0")
    for flag, val in (
        ("--min-runtime-delta-ms", args.min_runtime_delta_ms),
        ("--min-compile-delta-ms", args.min_compile_delta_ms),
    ):
        if not math.isfinite(val) or val < 0.0:
            parser.error(f"{flag} must be a finite nonnegative number")
    try:
        levels = sorted({int(level) for level in args.levels.split(",")})
    except ValueError:
        parser.error("--levels takes comma-separated numbers")
    if not levels or not all(0 <= level <= 2 for level in levels):
        parser.error("--levels must name levels 0 to 2")
    if args.cpu is not None:
        if not hasattr(os, "sched_setaffinity"):
            parser.error("--cpu needs affinity support")
        available = os.sched_getaffinity(0)
        args.cpu = min(available) if args.cpu == "auto" else int(args.cpu)
        if args.cpu not in available:
            parser.error("--cpu must name an available CPU")
        os.sched_setaffinity(0, {args.cpu})
    sources = sorted(args.bench.resolve().glob("*.hs"))
    if args.program:
        missing = set(args.program) - {source.stem for source in sources}
        if missing:
            parser.error("unknown programs: " + ", ".join(sorted(missing)))
        sources = [source for source in sources if source.stem in args.program]
    if not sources:
        parser.error("no benchmark sources found")
    work = args.work.resolve()
    work.mkdir(parents=True, exist_ok=True)
    env = dict(os.environ, XDG_CACHE_HOME=str(work / "cache"))
    for key in ("HSC_NO_CACHE", "HSC_NATIVE", "HSC_TIME", "HSC_TIME_TC", "HSC_PROGRESS",
                "HSC_DEBUG_CACHE", "HSC_DEBUG_SCHEME", "HSC_DEBUG_BINDS", "GHCRTS"):
        env.pop(key, None)
    before = compiler_path(args.before) if args.before else None
    after, ghc = compiler_path(args.after), compiler_path(args.ghc)
    before_env, after_env = (build_env(env, overrides[side], work) for side in ("before", "after"))
    if before and before != after and before_env["XDG_CACHE_HOME"] == after_env["XDG_CACHE_HOME"]:
        # Keep c-objects/ (keyed by gcc, not hsc) isolated so Before's cold build does not warm After.
        before_env["XDG_CACHE_HOME"] = f"{before_env['XDG_CACHE_HOME']}-before"
        after_env["XDG_CACHE_HOME"] = f"{after_env['XDG_CACHE_HOME']}-after"
    compilers = []
    for level in levels:
        if before:
            compilers.append((f"Before -O{level}", before, ["--native", f"-O{level}"], before_env))
        compilers += [(f"After -O{level}", after, ["--native", f"-O{level}"], after_env),
                      (f"GHC -O{level}", ghc, [f"-O{level}"], env)]
    labels = [name for name, _, _, _ in compilers]
    meta = metadata(args, before, after, ghc)
    meta["build_cache"] = {"before": before_env["XDG_CACHE_HOME"] if before else None,
                           "after": after_env["XDG_CACHE_HOME"]}
    evidence = dict(runs=args.runs, warmups=args.warmups, levels=levels, has_before=before is not None,
                    metadata=meta, build_env=overrides, programs={})
    for source in sources:
        program = work / source.stem
        program.mkdir(exist_ok=True)
        flags_file, input_file = source.with_suffix(".flags"), source.with_suffix(".stdin")
        flags = shlex.split(flags_file.read_text()) if flags_file.exists() else []
        stdin = input_file.read_bytes() if input_file.exists() else b""
        builds, commands, build_times = {}, {}, {}
        for name, compiler, options, build in compilers:
            out = program / name.replace(" ", "")
            # A fresh directory: hsc ignores -fforce-recomp and reuses an executable its build
            # record calls up to date, which would carry a previous run's build over.
            shutil.rmtree(out, ignore_errors=True)
            out.mkdir()
            executable = out / "program"
            command = [compiler, "-v0", "-fforce-recomp", *flags, *options,
                       str(source), "-outputdir", str(out), "-o", str(executable)]
            build_elapsed, _ = run(command, build, source.parent, b"", out / "build", args.timeout)
            builds[name], commands[name], build_times[name] = command, [str(executable)], build_elapsed
        expected = None

        def sample(name, tag):
            nonlocal expected
            out = program / name.replace(" ", "")
            elapsed, output = run(commands[name], env, out, stdin, out / tag, args.timeout)
            if expected is None:
                expected = output
            if output != expected:
                raise SystemExit(f"output mismatch: {source.stem}, {name}, {tag}")
            return elapsed

        for i in range(args.warmups):
            for name in labels:
                sample(name, f"warmup-{i + 1}")
        results = {name: [] for name in labels}
        for i in range(args.runs):
            for name in labels[::1 if i % 2 == 0 else -1]:
                elapsed = sample(name, f"run-{i + 1}")
                results[name].append(elapsed)
                print(f"{source.stem} {name}: {elapsed:.6f}s", flush=True)
        medians = {name: statistics.median(values) for name, values in results.items()}
        best = {name: min(values) for name, values in results.items()}
        confirm_meta = {}
        if before and args.confirm_runs > 0 and args.max_runtime_prog_regression is not None:
            for level in levels:
                b_name, a_name = f"Before -O{level}", f"After -O{level}"
                b_med, a_med = medians[b_name], medians[a_name]
                if (
                    b_med > 0
                    and (a_med / b_med) > args.max_runtime_prog_regression
                    and (a_med - b_med) * 1000.0 >= args.min_runtime_delta_ms
                ):
                    print(
                        f"confirming flagged {source.stem} -O{level}: initial "
                        f"{a_med * 1000:.1f}ms vs {b_med * 1000:.1f}ms ({a_med / b_med:.3f}x) "
                        f"with {args.confirm_runs} paired runs",
                        flush=True,
                    )
                    for name in (b_name, a_name):
                        sample(name, f"confirm-warmup-O{level}")
                    confirm = {b_name: [], a_name: []}
                    for j in range(args.confirm_runs):
                        pair = (b_name, a_name) if j % 2 == 0 else (a_name, b_name)
                        for name in pair:
                            elapsed = sample(name, f"confirm-{j + 1}")
                            confirm[name].append(elapsed)
                    cb_med = statistics.median(confirm[b_name])
                    ca_med = statistics.median(confirm[a_name])
                    print(
                        f"confirmed {source.stem} -O{level}: {ca_med * 1000:.1f}ms vs "
                        f"{cb_med * 1000:.1f}ms ({ca_med / cb_med:.3f}x)",
                        flush=True,
                    )
                    confirm_meta[f"O{level}"] = {
                        "initial": {b_name: results[b_name], a_name: results[a_name]},
                        "confirm": confirm,
                    }
                    results[b_name] = confirm[b_name]
                    results[a_name] = confirm[a_name]
                    medians[b_name] = cb_med
                    medians[a_name] = ca_med
                    best[b_name] = min(confirm[b_name])
                    best[a_name] = min(confirm[a_name])
        prog_entry = dict(
            source=str(source), source_sha256=hashlib.sha256(source.read_bytes()).hexdigest(),
            builds=builds, build_times=build_times, commands=commands, results=results,
            medians=medians, best=best)
        if confirm_meta:
            prog_entry["confirmations"] = confirm_meta
        evidence["programs"][source.stem] = prog_entry
        # Retain completed programs if a later workload fails or exceeds its timeout.
        (work / "times.json").write_text(json.dumps(evidence, indent=2) + "\n")
    rt_check = check_runtime_regressions(
        evidence,
        levels,
        max_runtime_regression=args.max_runtime_regression,
        max_runtime_prog_regression=args.max_runtime_prog_regression,
        min_runtime_delta_ms=args.min_runtime_delta_ms,
    )
    reg_check = check_compile_regressions(
        evidence,
        levels,
        max_compile_regression=args.max_compile_regression,
        max_compile_prog_regression=args.max_compile_prog_regression,
        min_compile_delta_ms=args.min_compile_delta_ms,
    )
    evidence["runtime_regression_check"] = rt_check
    evidence["compile_regression_check"] = reg_check
    (work / "times.json").write_text(json.dumps(evidence, indent=2) + "\n")
    text = report(evidence, levels)
    (work / "chart.md").write_text(text)
    if args.summary:
        with args.summary.open("a") as summary:
            summary.write(text + "\n")
    print(text)
    errors = []
    if rt_check["failures"]:
        errors.append("runtime regression check failed:\n  - " + "\n  - ".join(rt_check["failures"]))
    if reg_check["failures"]:
        errors.append("compile-time regression check failed:\n  - " + "\n  - ".join(reg_check["failures"]))
    if errors:
        raise SystemExit("\n".join(errors))


if __name__ == "__main__":
    main()
