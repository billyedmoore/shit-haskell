#!/usr/bin/env python3
"""Real-world program benchmark: build Hackage programs with hsc and with GHC, run both on real
inputs, check that they agree, and compare their runtime.

The programs and their inputs are downloaded when this runs (pinned versions, checked against
SHA-256 sums), never stored in the repository:

  shellcheck  ShellCheck from Hackage, linting real shell scripts (neofetch, nvm.sh)
  pandoc      Pandoc from Hackage, converting Pandoc's MANUAL.txt to HTML5 and LaTeX

Each program is built with `cabal build` twice in its own store: with GHC (`-w ghc`) and with hsc
through its ghc shims (`hsc --install-ghc-shims`, `HSC_NATIVE=1`), at the optimisation level
given (cabal's default is -O1). Timed runs alternate between the two builds; stdout, stderr and
exit status must be identical.

  tools/realworld.py --hsc target/release/hsc --work target/realworld [--summary FILE]

Writes `times.json` and `report.md` to the work directory; `--summary` appends the report to a
file too (a CI step summary).
"""

import argparse
import glob
import hashlib
import json
import os
import shutil
import statistics
import subprocess
import sys
import time
import urllib.request

PROGRAMS = {
    "shellcheck": {
        "package": "ShellCheck-0.11.0",
        "target": "exe:shellcheck",
        "exe": "shellcheck",
        "inputs": {
            "neofetch": (
                "https://raw.githubusercontent.com/dylanaraps/neofetch/7.1.0/neofetch",
                "3dc33493e54029fb",
            ),
            "nvm.sh": (
                "https://raw.githubusercontent.com/nvm-sh/nvm/v0.40.1/nvm.sh",
                "dc84afb1ded75ccc",
            ),
        },
        # Every check, as text and as JSON (two different printers over the same analysis).
        "runs": [
            ["-x", "-a", "-o", "all", "-f", "tty", "{input}"],
            ["-x", "-a", "-o", "all", "-f", "json1", "{input}"],
        ],
    },
    "pandoc": {
        "package": "pandoc-cli-3.9",
        "target": "exe:pandoc",
        "exe": "pandoc",
        "constraints": [
            "pandoc -http -embed_data_files",
            "pandoc-cli -lua -server -repl",
        ],
        "inputs": {
            "MANUAL.txt": (
                "https://raw.githubusercontent.com/jgm/pandoc/3.9/MANUAL.txt",
                "3aafeb8ad2064ea3",
            ),
        },
        # Two different writers over the same Markdown parse.
        "runs": [
            ["-f", "markdown", "-t", "html5", "{input}"],
            ["-f", "markdown", "-t", "latex", "{input}"],
        ],
    },
}


def log(msg):
    print(msg, flush=True)


def fetch(url, dest, sha_prefix):
    if not os.path.exists(dest):
        log(f"fetch {url}")
        with urllib.request.urlopen(url, timeout=120) as r, open(dest + ".part", "wb") as f:
            shutil.copyfileobj(r, f)
        os.replace(dest + ".part", dest)
    digest = hashlib.sha256(open(dest, "rb").read()).hexdigest()
    if not digest.startswith(sha_prefix):
        sys.exit(f"{dest}: sha256 {digest} does not start with {sha_prefix}")


def build(name, spec, compiler, work, opt, hsc, timeout):
    """Builds the program with `compiler` ("ghc" or "hsc"); answers (executable, seconds)."""
    src = os.path.join(work, name, compiler)
    store = os.path.join(work, "store-" + compiler)
    pkg_dir = os.path.join(src, spec["package"])
    if not os.path.isdir(pkg_dir):
        os.makedirs(src, exist_ok=True)
        subprocess.run(["cabal", "get", spec["package"], "-d", src], check=True)
    with open(os.path.join(pkg_dir, "cabal.project"), "w") as f:
        f.write("packages: .\n")
        if compiler == "hsc":
            f.write("allow-newer: base, ghc-prim\n")
        if spec.get("constraints"):
            f.write("constraints: " + ",\n             ".join(spec["constraints"]) + "\n")
    if compiler == "hsc":
        # hsc optimises the whole program when it links the executable, so a cached build tree
        # (its dependencies built by an earlier hsc, in the store) is reused but the executable is
        # always linked again by this hsc: dropping its build directory makes cabal redo that.
        for d in glob.glob(os.path.join(pkg_dir, "dist-newstyle", "build", "*", "*", spec["package"], "x", spec["exe"])):
            shutil.rmtree(d)
    env = dict(os.environ)
    if compiler == "hsc":
        shims = os.path.join(work, "shims")
        subprocess.run([hsc, "--install-ghc-shims", shims], check=True)
        with_compiler = os.path.join(shims, "ghc")
        env["HSC_NATIVE"] = "1"
    else:
        with_compiler = shutil.which("ghc") or "ghc"
    cmd = [
        "cabal", f"--store-dir={store}", "build", spec["target"], "-j2", "-w", with_compiler,
        f"--ghc-options=-O{opt}", f"--enable-optimization={min(opt, 2)}",
    ]
    log(f"build {name} with {compiler}: {' '.join(cmd)}")
    logf = os.path.join(work, f"{name}-{compiler}-build.log")
    t = time.time()
    with open(logf, "w") as lf:
        r = subprocess.run(cmd, cwd=pkg_dir, env=env, stdout=lf, stderr=subprocess.STDOUT, timeout=timeout)
    secs = time.time() - t
    if r.returncode != 0:
        subprocess.run(["tail", "-40", logf])
        sys.exit(f"{name}: the {compiler} build failed (log {logf})")
    exe = subprocess.run(
        [
            "cabal", f"--store-dir={store}", "list-bin", spec["target"], "-w", with_compiler,
            f"--enable-optimization={min(opt, 2)}",
        ],
        cwd=pkg_dir, env=env, capture_output=True, text=True, check=True,
    ).stdout.strip().splitlines()[-1]
    return exe, secs


def run_once(exe, args):
    t = time.perf_counter()
    p = subprocess.run([exe] + args, capture_output=True)
    return time.perf_counter() - t, (p.returncode, p.stdout, p.stderr)


def main():
    ap = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    ap.add_argument("--hsc", required=True)
    ap.add_argument("--work", required=True)
    ap.add_argument("--opt", type=int, default=1, help="optimisation level for both compilers")
    ap.add_argument("--runs", type=int, default=5)
    ap.add_argument("--program", action="append", help="program to run; repeat for several")
    ap.add_argument("--summary")
    ap.add_argument("--build-timeout", type=int, default=3 * 3600)
    a = ap.parse_args()
    work = os.path.abspath(a.work)
    hsc = os.path.abspath(a.hsc)
    os.makedirs(work, exist_ok=True)
    results = {"opt": a.opt, "programs": {}}
    rows = []
    failed = False
    for name in a.program or list(PROGRAMS):
        spec = PROGRAMS[name]
        inputs = {}
        for iname, (url, sha) in spec["inputs"].items():
            dest = os.path.join(work, "inputs", iname)
            os.makedirs(os.path.dirname(dest), exist_ok=True)
            fetch(url, dest, sha)
            inputs[iname] = dest
        exes, build_secs = {}, {}
        for compiler in ("ghc", "hsc"):
            exes[compiler], build_secs[compiler] = build(name, spec, compiler, work, a.opt, hsc, a.build_timeout)
        prog = {"build_seconds": build_secs, "cases": {}}
        for iname, path in inputs.items():
            for k, argv in enumerate(spec["runs"]):
                args = [x.replace("{input}", path) for x in argv]
                case = f"{iname} {' '.join(argv[:-1])}"
                # A warm-up of each, which must agree.
                _, out_g = run_once(exes["ghc"], args)
                _, out_h = run_once(exes["hsc"], args)
                same = out_g == out_h
                if not same:
                    failed = True
                    for c, o in (("ghc", out_g), ("hsc", out_h)):
                        with open(os.path.join(work, f"{name}-{iname}-{k}-{c}.out"), "wb") as f:
                            f.write(o[1] + b"\n--- stderr ---\n" + o[2] + f"\n--- exit {o[0]}\n".encode())
                times = {"ghc": [], "hsc": []}
                for i in range(a.runs):
                    order = ("ghc", "hsc") if i % 2 == 0 else ("hsc", "ghc")
                    for c in order:
                        t, _ = run_once(exes[c], args)
                        times[c].append(t)
                g, h = min(times["ghc"]), min(times["hsc"])
                prog["cases"][case] = {"same_output": same, "ghc": times["ghc"], "hsc": times["hsc"]}
                rows.append((name, case, g * 1000, h * 1000, h / g, same))
        results["programs"][name] = prog
    with open(os.path.join(work, "times.json"), "w") as f:
        json.dump(results, f, indent=1)
    lines = [
        f"### Real-world programs (hsc against GHC, -O{a.opt})",
        "",
        "| Program | Input | GHC ms | hsc ms | hsc/GHC | Output |",
        "|---|---|---:|---:|---:|---|",
    ]
    for name, case, g, h, ratio, same in rows:
        lines.append(f"| {name} | {case} | {g:.1f} | {h:.1f} | {ratio:.3f} | {'same' if same else '**differs**'} |")
    if rows:
        geo = statistics.geometric_mean([r[4] for r in rows])
        lines.append(f"| **geomean** | | | | **{geo:.3f}** | |")
    lines.append("")
    for name, prog in results["programs"].items():
        b = prog["build_seconds"]
        lines.append(f"{name} build: GHC {b['ghc']:.0f} s, hsc {b['hsc']:.0f} s (dependencies from the cache when present; hsc always relinks).")
    report = "\n".join(lines) + "\n"
    with open(os.path.join(work, "report.md"), "w") as f:
        f.write(report)
    if a.summary:
        with open(a.summary, "a") as f:
            f.write(report)
    print(report)
    if failed:
        sys.exit("outputs differ between the hsc and GHC builds")


if __name__ == "__main__":
    main()
