#!/usr/bin/env python3
"""Benchmark hsc-compiled GHC 9.12.2 (`ghc-lib-parser` and 821-module `ghc-lib`)
against GHC-compiled GHC 9.12.2.

Supports:
  - Alternating wall-clock runs with exact stdout verification (`--rounds`, `--iters`).
  - Optional `perf stat` hardware counters (`--perf-stat`).
  - Fast runtime-only relinking of preserved `HSC_DEBUG=1` `.hsc-build-*` directories
    against a newly built `libhsc.a` (`--relink-dir` + `--libhsc`).
"""

from __future__ import annotations

import argparse
import glob
import os
import statistics
import subprocess
import sys
import time
from pathlib import Path

DEFAULT_PARSE_MODULES = [
    "GHC/Tc/Errors/Ppr.hs",
    "GHC/Tc/Errors/Types.hs",
    "GHC/Core/Lint.hs",
    "GHC/Parser/PostProcess.hs",
    "GHC/Core/Opt/ConstantFold.hs",
    "GHC/Core/Type.hs",
    "GHC/Types/Demand.hs",
    "GHC/Core/Utils.hs",
    "GHC/Core/Coercion.hs",
    "GHC/Iface/Syntax.hs",
    "GHC/Builtin/Types.hs",
    "GHC/Hs/Expr.hs",
    "GHC/Types/Id/Make.hs",
    "GHC/Iface/Type.hs",
    "GHC/Tc/Types/Constraint.hs",
]


def relink_runtime(build_dir: Path, libhsc: Path, out_bin: Path) -> None:
    """Relink preserved `.o`/`.s` files from an `HSC_DEBUG=1` build against `libhsc.a`."""
    from concurrent.futures import ThreadPoolExecutor

    rsp = build_dir / "objs.rsp"
    use_rsp = False
    if rsp.exists():
        # Check if cached object files referenced by objs.rsp still exist.
        first_line = rsp.read_text().splitlines()[0].strip().strip('"')
        use_rsp = os.path.exists(first_line)

    if use_rsp:
        obj_args = [f"@{rsp}"]
    else:
        cache_dir = build_dir / "relink-objs"
        cache_dir.mkdir(exist_ok=True)
        asm_files = sorted(glob.glob(str(build_dir / "u-*.s"))) + sorted(
            glob.glob(str(build_dir / "runtime-*.s"))
        )
        if not asm_files:
            raise SystemExit(f"Neither live objs.rsp nor preserved .s files found in {build_dir}")
        to_assemble = []
        unit_objs = []
        for s_path in asm_files:
            o_path = cache_dir / (Path(s_path).stem + ".o")
            unit_objs.append(str(o_path))
            if not o_path.exists():
                to_assemble.append((s_path, str(o_path)))
        if to_assemble:
            t_as = time.monotonic()

            def _as(pair: tuple[str, str]) -> None:
                subprocess.run(["cc", "-c", pair[0], "-o", pair[1]], check=True)

            with ThreadPoolExecutor(max_workers=os.cpu_count() or 8) as pool:
                list(pool.map(_as, to_assemble))
            print(
                f"[relink] assembled {len(to_assemble)} preserved .s files in {time.monotonic() - t_as:.2f}s",
                file=sys.stderr,
            )
        glue_o = build_dir / "glue.o"
        if glue_o.exists():
            unit_objs.append(str(glue_o))
        local_rsp = cache_dir / "local-objs.rsp"
        local_rsp.write_text("\n".join(f'"{p}"' for p in unit_objs) + "\n")
        obj_args = [f"@{local_rsp}"]

    c_objs = sorted(glob.glob(str(build_dir / "c*.o")))
    for path in sorted(glob.glob(str(build_dir / "a*" / "*.o"))):
        with open(path, "rb") as f:
            if f.read(4) == b"\x7fELF":
                c_objs.append(path)
    exports = build_dir / "exports.list"
    cmd = ["cc", *obj_args, *c_objs, str(libhsc), "-no-pie"]
    if exports.exists():
        cmd.append(f"-Wl,--dynamic-list={exports}")
    cmd.extend(
        [
            "-Wl,--gc-sections",
            "-Wl,--as-needed",
            "-o",
            str(out_bin),
            "-lpthread",
            "-ldl",
            "-lm",
            "-lgcc_s",
        ]
    )
    t0 = time.monotonic()
    subprocess.run(cmd, check=True)
    dt = time.monotonic() - t0
    print(f"[relink] {out_bin} ({len(c_objs)} C objs + {libhsc.name}) in {dt:.2f}s", file=sys.stderr)


def run_once(cmd: list[str], env: dict[str, str] | None = None) -> tuple[float, str]:
    t0 = time.monotonic()
    res = subprocess.run(cmd, check=True, capture_output=True, text=True, env=env)
    dt = time.monotonic() - t0
    return dt, res.stdout.strip()


def run_perf_stat(label: str, cmd: list[str], env: dict[str, str] | None = None) -> None:
    p = subprocess.run(
        [
            "perf",
            "stat",
            "-e",
            "cycles,instructions,branches,branch-misses,L1-dcache-loads,L1-dcache-load-misses,LLC-loads,LLC-load-misses",
            "--",
            *cmd,
        ],
        check=True,
        capture_output=True,
        text=True,
        env=env,
    )
    print(f"\n=== perf stat: {label} (stdout={p.stdout.strip()}) ===")
    for line in p.stderr.splitlines():
        if line.strip():
            print(line)


def main() -> int:
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("mode", choices=["parse", "compile"], help="Benchmark mode")
    ap.add_argument("--hsc-bin", required=True, type=Path, help="hsc-built benchmark binary")
    ap.add_argument("--ghc-bin", required=True, type=Path, help="GHC-built reference binary")
    ap.add_argument("--iters", type=int, default=3, help="Iterations per invocation (default: 3)")
    ap.add_argument("--rounds", type=int, default=5, help="Alternating rounds (default: 5)")
    ap.add_argument("--compiler-dir", type=Path, help="ghc-lib-parser compiler/ dir (parse mode)")
    ap.add_argument("--libdir", type=Path, help="GHC libdir (compile mode)")
    ap.add_argument("--progs-dir", type=Path, help="Directory of .hs modules (compile mode)")
    ap.add_argument("--relink-dir", type=Path, help="Optional .hsc-build-* dir to relink --hsc-bin first")
    ap.add_argument("--libhsc", type=Path, help="Path to libhsc.a when using --relink-dir")
    ap.add_argument("--perf-stat", action="store_true", help="Also run perf stat on both binaries")
    ap.add_argument("--hsc-env", action="append", default=[], help="Extra KEY=VAL env for hsc binary")
    args = ap.parse_args()

    if args.relink_dir:
        if not args.libhsc:
            ap.error("--libhsc is required when --relink-dir is set")
        relink_runtime(args.relink_dir, args.libhsc, args.hsc_bin)

    if args.mode == "parse":
        if not args.compiler_dir:
            ap.error("--compiler-dir is required for parse mode")
        inputs = [str(args.compiler_dir / m) for m in DEFAULT_PARSE_MODULES]
        hsc_cmd = [str(args.hsc_bin), str(args.iters), *inputs]
        ghc_cmd = [str(args.ghc_bin), str(args.iters), *inputs]
    else:
        if not args.libdir or not args.progs_dir:
            ap.error("--libdir and --progs-dir are required for compile mode")
        inputs = sorted(glob.glob(str(args.progs_dir / "*.hs")))
        if not inputs:
            raise SystemExit(f"No .hs files found in {args.progs_dir}")
        hsc_cmd = [str(args.hsc_bin), str(args.libdir), str(args.iters), *inputs]
        ghc_cmd = [str(args.ghc_bin), str(args.libdir), str(args.iters), *inputs]

    hsc_env = os.environ.copy()
    for kv in args.hsc_env:
        k, v = kv.split("=", 1)
        hsc_env[k] = v

    hsc_times: list[float] = []
    ghc_times: list[float] = []
    expected_out: str | None = None

    print(f"Benchmark: ghc-{args.mode}-bench ({len(inputs)} modules x {args.iters} iters, {args.rounds} rounds)")
    for r in range(1, args.rounds + 1):
        dt_h, out_h = run_once(hsc_cmd, env=hsc_env)
        dt_g, out_g = run_once(ghc_cmd)
        if out_h != out_g:
            raise SystemExit(f"Output mismatch on round {r}: hsc={out_h!r} != ghc={out_g!r}")
        if expected_out is None:
            expected_out = out_g
        elif out_g != expected_out:
            raise SystemExit(f"Non-deterministic output on round {r}: {out_g!r} != {expected_out!r}")
        hsc_times.append(dt_h)
        ghc_times.append(dt_g)
        print(f"  round {r}: hsc={dt_h:.3f}s  ghc={dt_g:.3f}s  ratio={dt_h / dt_g:.3f}x  out={out_h}")

    h_med, h_min = statistics.median(hsc_times), min(hsc_times)
    g_med, g_min = statistics.median(ghc_times), min(ghc_times)
    print(f"\nSummary (out={expected_out}):")
    print(f"  hsc: median={h_med:.3f}s  min={h_min:.3f}s")
    print(f"  ghc: median={g_med:.3f}s  min={g_min:.3f}s")
    print(f"  ratio (hsc/ghc): median={h_med / g_med:.3f}x  min={h_min / g_min:.3f}x")

    if args.perf_stat:
        run_perf_stat("hsc", hsc_cmd, env=hsc_env)
        run_perf_stat("ghc", ghc_cmd)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
