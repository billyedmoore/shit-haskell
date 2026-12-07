#!/usr/bin/env python3
"""Real-world program benchmark: build Hackage programs with hsc and with GHC, run both on real
inputs, check that they agree, and compare their runtime.

The programs and their inputs are downloaded when this runs (pinned versions, checked against
SHA-256 sums), never stored in the repository:

  shellcheck  ShellCheck from Hackage, linting real shell scripts (neofetch, nvm.sh)
  pandoc      Pandoc from Hackage, converting Pandoc's MANUAL.txt to HTML5, LaTeX, RST, and JSON
  ghc         GHC 9.12.2 parser (ghc-lib-parser), parsing and pretty-printing real GHC compiler modules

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

GHC_PARSE_BENCH_CABAL = """\
cabal-version: 3.0
name:          ghc-parse-bench
version:       0.1.0.0
build-type:    Simple

executable ghc-parse-bench
  main-is:          Main.hs
  default-language: Haskell2010
  build-depends:
    base >= 4.19 && < 5,
    ghc-lib-parser == 9.12.2.20250421
"""

GHC_PARSE_BENCH_MAIN = """\
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Data.Bits (xor)
import Data.Char (ord)
import Data.Word (Word64)
import Numeric (showHex)
import System.Environment (getArgs)
import System.Exit (die)

import qualified GHC.Data.EnumSet as EnumSet
import GHC.Data.FastString (mkFastString)
import GHC.Data.StringBuffer (StringBuffer, hGetStringBuffer, len)
import GHC.Driver.Session (Language (GHC2021), languageExtensions)
import GHC.Hs (HsModule (..))
import qualified GHC.LanguageExtensions as LangExt
import GHC.Parser (parseModule)
import GHC.Parser.Lexer
  ( PState (..)
  , ParseResult (..)
  , ParserOpts
  , initParserState
  , mkParserOpts
  , unP
  )
import GHC.Types.Error (isEmptyMessages)
import GHC.Types.SrcLoc (mkRealSrcLoc, unLoc)
import GHC.Utils.Error (emptyDiagOpts)
import GHC.Utils.Outputable (defaultSDocContext, ppr, renderWithContext)

defaultExts :: EnumSet.EnumSet LangExt.Extension
defaultExts = EnumSet.fromList $
  languageExtensions (Just GHC2021) ++
  [ LangExt.LambdaCase
  , LangExt.MultiWayIf
  , LangExt.ViewPatterns
  , LangExt.PatternSynonyms
  , LangExt.UnboxedTuples
  , LangExt.MonadComprehensions
  , LangExt.RecordWildCards
  , LangExt.TypeFamilies
  , LangExt.DataKinds
  , LangExt.GADTs
  , LangExt.MagicHash
  , LangExt.BangPatterns
  , LangExt.BlockArguments
  , LangExt.OverloadedStrings
  , LangExt.InstanceSigs
  , LangExt.AllowAmbiguousTypes
  , LangExt.UndecidableInstances
  , LangExt.DeriveGeneric
  , LangExt.DeriveFunctor
  , LangExt.DeriveDataTypeable
  , LangExt.DerivingStrategies
  , LangExt.GeneralizedNewtypeDeriving
  , LangExt.RankNTypes
  , LangExt.TypeApplications
  , LangExt.ScopedTypeVariables
  , LangExt.FlexibleContexts
  , LangExt.FlexibleInstances
  , LangExt.KindSignatures
  , LangExt.NamedFieldPuns
  ]

parserOpts :: ParserOpts
parserOpts = mkParserOpts defaultExts emptyDiagOpts [] False False False True

fnv64 :: Word64 -> String -> (Int, Word64)
fnv64 = go 0
  where
    go !n !h [] = (n, h)
    go !n !h (c : cs) =
      let !h' = (h `xor` fromIntegral (ord c)) * 1099511628211
      in go (n + 1) h' cs

parseOne :: Bool -> (FilePath, StringBuffer) -> Either String (Int, Int, Int, Int, Word64)
parseOne doPpr (path, buf) =
  let loc = mkRealSrcLoc (mkFastString path) 1 1
      pst0 = initParserState parserOpts buf loc
  in case unP parseModule pst0 of
       PFailed _ -> Left ("parse failed: " ++ path)
       POk pst lmod
         | not (isEmptyMessages (errors pst)) -> Left ("parse errors: " ++ path)
         | otherwise ->
             let m = unLoc lmod
                 !decls = length (hsmodDecls m)
                 !imports = length (hsmodImports m)
                 !bytes = len buf
             in if doPpr
                  then
                    let rendered = renderWithContext defaultSDocContext (ppr m)
                        (!pprBytes, !h) = fnv64 14695981039346656037 rendered
                    in Right (decls, imports, bytes, pprBytes, h)
                  else Right (decls, imports, bytes, 0, 0)

runAll :: Bool -> Int -> [(FilePath, StringBuffer)] -> Either String (Int, Int, Int, Int, Int, Word64)
runAll doPpr iters files = go iters 0 0 0 0 0 14695981039346656037
  where
    go 0 !nf !nd !ni !nb !np !nh = Right (nf, nd, ni, nb, np, nh)
    go !k !nf !nd !ni !nb !np !nh =
      case stepFiles nf nd ni nb np nh files of
        Left err -> Left err
        Right (!nf', !nd', !ni', !nb', !np', !nh') ->
          go (k - 1) nf' nd' ni' nb' np' nh'

    stepFiles !nf !nd !ni !nb !np !nh [] = Right (nf, nd, ni, nb, np, nh)
    stepFiles !nf !nd !ni !nb !np !nh (f : fs) =
      case parseOne doPpr f of
        Left err -> Left err
        Right (!d, !i, !b, !p, !h) ->
          let !nh' = (nh `xor` h) * 1099511628211
          in stepFiles (nf + 1) (nd + d) (ni + i) (nb + b) (np + p) nh' fs

main :: IO ()
main = do
  args <- getArgs
  (doPpr, itersStr, paths) <- case args of
    ("parse" : n : ps@(_ : _)) -> pure (False, n, ps)
    ("ppr"   : n : ps@(_ : _)) -> pure (True,  n, ps)
    _ -> die "usage: ghc-parse-bench (parse|ppr) <iters> <file>..."
  iters <- case reads itersStr of
    [(n, "")] | n > 0 -> pure n
    _ -> die ("invalid iteration count: " ++ itersStr)
  files <- mapM (\\p -> do buf <- hGetStringBuffer p; pure (p, buf)) paths
  case runAll doPpr iters files of
    Left err -> die err
    Right (nf, nd, ni, nb, np, nh)
      | doPpr ->
          putStrLn $
            "files=" ++ show nf
            ++ " decls=" ++ show nd
            ++ " imports=" ++ show ni
            ++ " bytes=" ++ show nb
            ++ " ppr_bytes=" ++ show np
            ++ " hash=" ++ showHex nh ""
      | otherwise ->
          putStrLn $
            "files=" ++ show nf
            ++ " decls=" ++ show nd
            ++ " imports=" ++ show ni
            ++ " bytes=" ++ show nb
"""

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
        "expect_zero_exit": True,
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
        # Four different writers over the same Markdown parse.
        "runs": [
            ["-f", "markdown", "-t", "html5", "{input}"],
            ["-f", "markdown", "-t", "latex", "{input}"],
            ["-f", "markdown", "-t", "rst", "{input}"],
            ["-f", "markdown", "-t", "json", "{input}"],
        ],
    },
    "ghc": {
        "package": "ghc-parse-bench-0.1.0.0",
        "target": "exe:ghc-parse-bench",
        "exe": "ghc-parse-bench",
        "expect_zero_exit": True,
        "files": {
            "ghc-parse-bench.cabal": GHC_PARSE_BENCH_CABAL,
            "Main.hs": GHC_PARSE_BENCH_MAIN,
        },
        # Five large, zero-CPP Haskell compiler modules from GHC 9.12.2 (~984 KB total).
        "inputs": {
            "GHC.Tc.Errors.Ppr.hs": (
                "https://raw.githubusercontent.com/ghc/ghc/ghc-9.12.2-release/compiler/GHC/Tc/Errors/Ppr.hs",
                "1b13080b182df652",
            ),
            "GHC.Tc.Errors.Types.hs": (
                "https://raw.githubusercontent.com/ghc/ghc/ghc-9.12.2-release/compiler/GHC/Tc/Errors/Types.hs",
                "37f63e8ccb389d1b",
            ),
            "GHC.Core.Lint.hs": (
                "https://raw.githubusercontent.com/ghc/ghc/ghc-9.12.2-release/compiler/GHC/Core/Lint.hs",
                "2c58a71362a1ebf6",
            ),
            "GHC.Parser.PostProcess.hs": (
                "https://raw.githubusercontent.com/ghc/ghc/ghc-9.12.2-release/compiler/GHC/Parser/PostProcess.hs",
                "e430c7c7bc58faa6",
            ),
            "GHC.Core.Opt.ConstantFold.hs": (
                "https://raw.githubusercontent.com/ghc/ghc/ghc-9.12.2-release/compiler/GHC/Core/Opt/ConstantFold.hs",
                "5344a98f0260f922",
            ),
        },
        # Parse-only (lex + Happy parse + AST) and parse + SDoc pretty-print with 64-bit hash.
        "runs": [
            ["parse", "5", "{inputs}"],
            ["ppr", "2", "{inputs}"],
        ],
    },
}


def log(msg):
    print(msg, flush=True)


def write_if_changed(path, content):
    if os.path.exists(path):
        with open(path, "r") as f:
            if f.read() == content:
                return
    os.makedirs(os.path.dirname(path), exist_ok=True)
    with open(path, "w") as f:
        f.write(content)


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
    if spec.get("files"):
        os.makedirs(pkg_dir, exist_ok=True)
        for rel, content in spec["files"].items():
            write_if_changed(os.path.join(pkg_dir, rel), content)
    elif not os.path.isdir(pkg_dir):
        os.makedirs(src, exist_ok=True)
        subprocess.run(["cabal", "get", spec["package"], "-d", src], check=True)
    project_lines = ["packages: ."]
    if compiler == "hsc":
        project_lines.append("allow-newer: base, ghc-prim")
    if spec.get("constraints"):
        project_lines.append("constraints: " + ",\n             ".join(spec["constraints"]))
    write_if_changed(os.path.join(pkg_dir, "cabal.project"), "\n".join(project_lines) + "\n")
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


def expand_cases(inputs, runs):
    """Yields (case_label, out_stem, argv) for a program's inputs and run templates."""
    batch_runs = [(k, argv) for k, argv in enumerate(runs) if "{inputs}" in argv]
    per_input_runs = [(k, argv) for k, argv in enumerate(runs) if "{inputs}" not in argv]
    for iname, path in inputs.items():
        for k, argv in per_input_runs:
            args = [x.replace("{input}", path) for x in argv]
            case = f"{iname} {' '.join(argv[:-1])}"
            yield case, f"{iname}-{k}", args
    if batch_runs:
        all_paths = list(inputs.values())
        for k, argv in batch_runs:
            args = []
            label_parts = []
            for x in argv:
                if x == "{inputs}":
                    args.extend(all_paths)
                else:
                    args.append(x)
                    label_parts.append(x)
            case = f"{len(all_paths)} files {' '.join(label_parts)}"
            yield case, f"all-{k}", args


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
        for case, out_stem, args in expand_cases(inputs, spec["runs"]):
            # A warm-up of each, which must agree.
            _, out_g = run_once(exes["ghc"], args)
            _, out_h = run_once(exes["hsc"], args)
            same = out_g == out_h
            bad_exit = spec.get("expect_zero_exit") and (out_g[0] != 0 or out_h[0] != 0)
            if not same or bad_exit:
                failed = True
                for c, o in (("ghc", out_g), ("hsc", out_h)):
                    with open(os.path.join(work, f"{name}-{out_stem}-{c}.out"), "wb") as f:
                        f.write(o[1] + b"\n--- stderr ---\n" + o[2] + f"\n--- exit {o[0]}\n".encode())
            times = {"ghc": [], "hsc": []}
            for i in range(a.runs):
                order = ("ghc", "hsc") if i % 2 == 0 else ("hsc", "ghc")
                for c in order:
                    t, _ = run_once(exes[c], args)
                    times[c].append(t)
            g_min, h_min = min(times["ghc"]), min(times["hsc"])
            g_med, h_med = statistics.median(times["ghc"]), statistics.median(times["hsc"])
            prog["cases"][case] = {
                "same_output": same,
                "exit_code": out_g[0] if same else [out_g[0], out_h[0]],
                "ghc": times["ghc"],
                "hsc": times["hsc"],
                "ghc_min_ms": g_min * 1000,
                "hsc_min_ms": h_min * 1000,
                "ghc_median_ms": g_med * 1000,
                "hsc_median_ms": h_med * 1000,
            }
            status = "same" if (same and not bad_exit) else ("**exit!=0**" if bad_exit else "**differs**")
            rows.append((
                name,
                case,
                g_min * 1000,
                h_min * 1000,
                h_min / g_min,
                g_med * 1000,
                h_med * 1000,
                h_med / g_med,
                status,
            ))
        results["programs"][name] = prog
    with open(os.path.join(work, "times.json"), "w") as f:
        json.dump(results, f, indent=1)
    lines = [
        f"### Real-world programs (hsc against GHC, -O{a.opt})",
        "",
        "| Program | Input | GHC min ms | hsc min ms | min hsc/GHC | GHC med ms | hsc med ms | med hsc/GHC | Output |",
        "|---|---|---:|---:|---:|---:|---:|---:|---|",
    ]
    for name, case, g_min, h_min, r_min, g_med, h_med, r_med, status in rows:
        lines.append(
            f"| {name} | {case} | {g_min:.1f} | {h_min:.1f} | {r_min:.3f} | "
            f"{g_med:.1f} | {h_med:.1f} | {r_med:.3f} | {status} |"
        )
    if rows:
        geo_min = statistics.geometric_mean([r[4] for r in rows])
        geo_med = statistics.geometric_mean([r[7] for r in rows])
        lines.append(f"| **geomean** | | | | **{geo_min:.3f}** | | | **{geo_med:.3f}** | |")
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
        sys.exit("outputs differ or unexpected non-zero exit between the hsc and GHC builds")


if __name__ == "__main__":
    main()
