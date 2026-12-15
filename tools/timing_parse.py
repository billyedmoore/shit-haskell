#!/usr/bin/env python3
"""Shared parsers and phase-bucketing helpers for hsc (`HSC_TIME=1`) and GHC (`-ddump-timings`).

Used by `tools/compile_compare.py` and `tools/realworld.py` so compile-time phase breakdowns
and cross-compiler comparisons stay consistent across standalone and Cabal builds.
"""

from collections import defaultdict
import re

HSC_TIME_RE = re.compile(r"^\s*hsc time:\s+(.+?)\s+([0-9]+(?:\.[0-9]+)?)s\s*$")
NATIVE_CACHE_RE = re.compile(
    r"^\s*native-cache:\s+(\d+)\s+units\s+\((\d+)\s+hits,\s+(\d+)\s+misses\)\s*$"
)
# GHC `-ddump-timings` format:
#   "Simplifier [Main]: alloc=1234567 time=12.345"
#   "Chasing dependencies: alloc=45678 time=1.234"
GHC_TIMING_RE = re.compile(
    r"^\s*(.+?)(?:\s+\[([^\]]+)\])?:\s+alloc=(-?\d+)\s+time=([0-9]+(?:\.[0-9]+)?)\s*$"
)

# Canonical 4-bucket cross-compiler breakdown order.
BUCKETS = ("front_end", "optimise", "codegen", "link_other")
BUCKET_LABELS = {
    "front_end": "Front-end",
    "optimise": "Optimise",
    "codegen": "Codegen",
    "link_other": "Link / Other",
}

# Top-level hsc phases (mutually exclusive; sub-phases like `splices`, `opt: *`, `native: *`,
# `stg lower`, and `link: C sources` are nested inside their parent or invoke inner `load`/
# `compile_module`/`write_native_with` calls that already record top-level phases, so they are
# excluded from bucket summation to avoid double-counting).
HSC_FRONT_END_PHASES = frozenset({
    "interfaces",
    "cache load",
    "cache snapshot",
    "cache save",
    "parse",
    "rename",
    "typecheck",
})
HSC_OPTIMISE_PHASES = frozenset({"optimise"})
HSC_CODEGEN_PHASES = frozenset({"codegen", "assemble"})
HSC_LINK_PHASES = frozenset({"link"})
HSC_SUBPHASES = frozenset({
    "splices",
    "opt: prune",
    "opt: simplify",
    "stg lower",
    "native: probe",
    "native: units",
    "native: glue",
    "link: C sources",
})


def parse_hsc_time(text):
    """Parse `HSC_TIME=1` and `native-cache:` output from one or more hsc invocations.

    Returns a dict:
      phases_ms:         {phase_name: summed milliseconds}
      last_phases_ms:    phases from the final invocation (useful for Cabal builds where
                         the final invocation is the whole-program link/optimise step)
      invocations:       count of `hsc time: total ...` lines seen
      native_cache:      summed {"units": int, "hits": int, "misses": int} across all
                         invocations (None if not observed)
      last_native_cache: {"units": int, "hits": int, "misses": int} from the final
                         invocation only (None if not observed in the final invocation)
    """
    phases_ms = defaultdict(float)
    current = defaultdict(float)
    last_phases = {}
    invocations = 0
    cache = None
    current_cache = None
    last_cache = None

    for line in text.splitlines():
        m = HSC_TIME_RE.match(line)
        if m:
            phase = m.group(1).strip()
            ms = float(m.group(2)) * 1000.0
            phases_ms[phase] += ms
            current[phase] += ms
            if phase == "total":
                invocations += 1
                last_phases = dict(current)
                last_cache = dict(current_cache) if current_cache is not None else None
                current = defaultdict(float)
                current_cache = None
            continue
        mc = NATIVE_CACHE_RE.match(line)
        if mc:
            u, h, ms_cnt = int(mc.group(1)), int(mc.group(2)), int(mc.group(3))
            if cache is None:
                cache = {"units": 0, "hits": 0, "misses": 0}
            cache["units"] += u
            cache["hits"] += h
            cache["misses"] += ms_cnt
            if current_cache is None:
                current_cache = {"units": 0, "hits": 0, "misses": 0}
            current_cache["units"] += u
            current_cache["hits"] += h
            current_cache["misses"] += ms_cnt

    if current and not last_phases:
        last_phases = dict(current)
        last_cache = dict(current_cache) if current_cache is not None else None

    return {
        "phases_ms": {k: round(v, 3) for k, v in phases_ms.items()},
        "last_phases_ms": {k: round(v, 3) for k, v in last_phases.items()},
        "invocations": invocations,
        "native_cache": cache,
        "last_native_cache": last_cache,
    }


def classify_ghc_pass(pass_name):
    """Map a GHC `-ddump-timings` pass name to one of BUCKETS."""
    p = pass_name.strip().lower()

    # Explicit systool classification (GHC reports external tool invocations as `systool:<tool>`).
    if p.startswith("systool:"):
        tool = p.split(":", 1)[1].strip()
        if tool in ("as", "llc", "opt"):
            return "codegen"
        if tool in ("cpp", "hscpp", "unlit"):
            return "front_end"
        return "link_other"

    # Codegen / STG / Cmm / NCG / Asm / LLVM
    if any(tok in p for tok in (
        "coretostg", "stg", "cmm", "codegen", "code gen", "native code",
        "register alloc", "ncg", "llvm", "codeoutput", "unarise", "asm",
        "layout", "cfg", "linear alloc", "graph coloring", "liveness",
        "shortcut", "instruction", "info table", "procpoint", "cps",
    )):
        return "codegen"

    # Core-to-Core optimisation / tidy / prep / lint
    if any(tok in p for tok in (
        "simplif", "core", "float", "specialis", "demand", "dmdanal",
        "worker", "wrapper", "cpr", "call arity", "exitif", "late",
        "liberate", "static arg", "common sub", "cse", "occurrence",
        "strict", "sat", "spec constr", "specconstr", "rule", "tidy",
        "prep", "inline", "beta", "eta", "binder", "case", "dead code",
        "gentle", "final", "opt",
    )):
        return "optimise"

    # Front-end: lex/parse/rename/typecheck/desugar/interfaces/deps/TH
    if any(tok in p for tok in (
        "pars", "renam", "typecheck", "desugar", "chas", "depend",
        "interface", "iface", "import", "export", "splice", "template",
        "cpp", "hsc", "module", "header", "driver", "frontend", "front-end",
        "downsweep", "upsweep", "package", "summary",
    )):
        return "front_end"

    return "link_other"


def parse_ghc_timings(text):
    """Parse GHC `-ddump-timings` lines from stderr or `.dump-timings` files.

    GHC reports `time` in CPU milliseconds (via `getCPUTime`) and `alloc` in bytes.
    Returns:
      phases_ms:         {pass_name: summed CPU ms}
      alloc_bytes:       {pass_name: summed non-negative bytes}
      total_cpu_ms:      sum of all pass CPU ms
      total_alloc_bytes: sum of all pass alloc bytes
      module_count:      distinct `[Module]` tags observed
    """
    phases_ms = defaultdict(float)
    alloc_bytes = defaultdict(int)
    modules = set()

    for line in text.splitlines():
        m = GHC_TIMING_RE.match(line)
        if not m:
            continue
        pass_name = m.group(1).strip()
        mod = m.group(2)
        alloc = max(0, int(m.group(3)))
        ms = float(m.group(4))
        phases_ms[pass_name] += ms
        alloc_bytes[pass_name] += alloc
        if mod:
            modules.add(mod.strip())

    total_cpu = sum(phases_ms.values())
    total_alloc = sum(alloc_bytes.values())
    return {
        "phases_ms": {k: round(v, 3) for k, v in phases_ms.items()},
        "alloc_bytes": dict(alloc_bytes),
        "total_cpu_ms": round(total_cpu, 3),
        "total_alloc_bytes": total_alloc,
        "module_count": len(modules),
    }


def bucket_hsc(phases_ms, wall_ms=None):
    """Aggregate hsc `phases_ms` into the 4 canonical cross-compiler buckets (in ms)."""
    out = {b: 0.0 for b in BUCKETS}
    for phase, ms in phases_ms.items():
        if phase == "total" or phase in HSC_SUBPHASES:
            continue
        if phase in HSC_FRONT_END_PHASES:
            out["front_end"] += ms
        elif phase in HSC_OPTIMISE_PHASES:
            out["optimise"] += ms
        elif phase in HSC_CODEGEN_PHASES:
            out["codegen"] += ms
        elif phase in HSC_LINK_PHASES:
            out["link_other"] += ms
        else:
            out["link_other"] += ms

    total_ref = wall_ms if wall_ms is not None else phases_ms.get("total")
    if total_ref is not None:
        accounted = sum(out.values())
        if total_ref > accounted:
            out["link_other"] += total_ref - accounted

    return {k: round(v, 3) for k, v in out.items()}


def bucket_ghc(phases_ms, wall_ms=None):
    """Aggregate GHC `-ddump-timings` `phases_ms` into the 4 canonical buckets (in ms).

    Because GHC `-ddump-timings` measures GHC Haskell CPU time and excludes external tools
    (`as`, `ld`, `gcc`) plus process startup, any positive `wall_ms - sum(ghc_cpu_ms)` gap is
    attributed to `link_other` (Link / External / Startup).
    """
    out = {b: 0.0 for b in BUCKETS}
    for pass_name, ms in phases_ms.items():
        out[classify_ghc_pass(pass_name)] += ms

    if wall_ms is not None:
        cpu_sum = sum(out.values())
        if wall_ms > cpu_sum:
            out["link_other"] += wall_ms - cpu_sum

    return {k: round(v, 3) for k, v in out.items()}


def merge_phase_dicts(dicts):
    """Element-wise median of a list of `{phase: float}` dicts (missing keys default to 0.0)."""
    import statistics

    if not dicts:
        return {}
    keys = []
    seen = set()
    for d in dicts:
        for k in d:
            if k not in seen:
                seen.add(k)
                keys.append(k)
    return {
        k: round(statistics.median(d.get(k, 0.0) for d in dicts), 3)
        for k in keys
    }


def format_hsc_phase_table(phases_ms, native_cache=None):
    """Return a Markdown table for detailed hsc phases (including nested sub-phases)."""
    if not phases_ms:
        return []
    total = phases_ms.get("total") or sum(
        v for k, v in phases_ms.items() if k != "total" and k not in HSC_SUBPHASES
    )
    order = [
        "interfaces",
        "cache load",
        "cache snapshot",
        "cache save",
        "parse",
        "splices",
        "rename",
        "typecheck",
        "optimise",
        "opt: prune",
        "opt: simplify",
        "codegen",
        "stg lower",
        "native: probe",
        "native: units",
        "native: glue",
        "assemble",
        "link",
        "link: C sources",
        "total",
    ]
    present = [k for k in order if k in phases_ms]
    extras = [k for k in phases_ms if k not in set(present)]
    lines = [
        "| hsc Phase | Time (ms) | Share of total | Notes |",
        "|---|---:|---:|---|",
    ]
    for phase in present + extras:
        ms = phases_ms[phase]
        pct = f"{(100.0 * ms / total):.1f}%" if total > 0 else "-"
        note = "sub-phase" if phase in HSC_SUBPHASES else ""
        if phase == "codegen" and native_cache:
            u, h, m = native_cache["units"], native_cache["hits"], native_cache["misses"]
            note = f"native-cache: {u} units ({h} hits, {m} misses)"
        label = f"`{phase}`" if phase in HSC_SUBPHASES else f"**{phase}**" if phase == "total" else phase
        lines.append(f"| {label} | {ms:.1f} | {pct} | {note} |")
    return lines


def format_ghc_top_passes(ghc_parsed, top_n=12):
    """Return a Markdown table of the top GHC `-ddump-timings` passes by CPU time."""
    phases = ghc_parsed.get("phases_ms") or {}
    allocs = ghc_parsed.get("alloc_bytes") or {}
    if not phases:
        return []
    total_cpu = ghc_parsed.get("total_cpu_ms") or sum(phases.values())
    ranked = sorted(phases.items(), key=lambda kv: kv[1], reverse=True)[:top_n]
    lines = [
        "| GHC Pass | Bucket | CPU (ms) | Share | Alloc (MB) |",
        "|---|---|---:|---:|---:|",
    ]
    for name, ms in ranked:
        bucket = BUCKET_LABELS[classify_ghc_pass(name)]
        pct = f"{(100.0 * ms / total_cpu):.1f}%" if total_cpu > 0 else "-"
        mb = allocs.get(name, 0) / (1024.0 * 1024.0)
        lines.append(f"| {name} | {bucket} | {ms:.1f} | {pct} | {mb:.1f} |")
    total_mb = ghc_parsed.get("total_alloc_bytes", 0) / (1024.0 * 1024.0)
    lines.append(f"| **Total GHC CPU** | | **{total_cpu:.1f}** | **100.0%** | **{total_mb:.1f}** |")
    return lines
