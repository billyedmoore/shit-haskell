//! hsfuzz: Deterministic differential fuzzer for comparing `hsc` against GHC.
//!
//! Generates structurally diverse Haskell programs from a SplitMix64 PRNG keyed
//! by `(seed, case_id)`, supporting both batched runtime fuzzing (`run`) and
//! front-end/type-system accept-vs-reject fuzzing (`compile`).

mod gen_compile;
mod gen_run;
mod rng;
mod runner;

use std::collections::BTreeMap;
use std::env;
use std::fmt::Write as _;
use std::fs;
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
use std::sync::{mpsc, Arc, Mutex};
use std::thread;
use std::time::{Duration, Instant};

use gen_compile::gen_compile_case;
use gen_run::{gen_typed_case, render_typed_batch};
use runner::{
    json_escape, run_compile_case_task, run_typed_batch_task, save_failure, Config, Failure,
    HscMode, TaskOutcome,
};

const USAGE: &str = "\
usage: hsfuzz [options]
  --hsc <path>           path to hsc binary (default: target/release/hsc)
  --ghc <path>           path to ghc binary (default: ghc)
  --mode <m>             run, compile, or all (default: all)
  --count <n>            total number of cases to run (default: 200)
  --start <n>            starting case ID (default: 0)
  --seed <n>             deterministic PRNG seed (default: 1)
  --batch <n>            cases per compiled module in run mode (default: 20)
  -j, --workers <n>      parallel worker threads (default: min(cores, 12))
  --hsc-modes <list>     comma-separated: interp,native-O0,native-O1,native-O2 (default: native-O1)
  --ghc-opt <flag>       GHC optimization level in run mode: -O0, -O1, -O2 (default: -O0)
  --no-lint              disable -dcore-lint on hsc
  --check-warnings       also check -Wunused-* and pattern warnings under -Werror in compile mode
  --compile-timeout <s>  per-compile timeout in seconds (default: 30)
  --run-timeout <s>      per-run timeout in seconds (default: 10)
  --max-failures <n>     stop starting new work after n failures, 0=unlimited (default: 0)
  --out <dir>            directory to save standalone reproducers and summary.json
  --tmp <dir>            temp directory root (default: /dev/shm if available, else temp_dir)
  --emit <case_id>       print the generated Haskell source for a single case ID and exit
  -h, --help             show this help message";

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum FuzzMode {
    Run,
    Compile,
    All,
}

impl FuzzMode {
    fn as_str(self) -> &'static str {
        match self {
            Self::Run => "run",
            Self::Compile => "compile",
            Self::All => "all",
        }
    }
}

struct Opts {
    hsc: String,
    ghc: String,
    mode: FuzzMode,
    count: u64,
    start: u64,
    seed: u64,
    batch: usize,
    workers: usize,
    hsc_modes: Vec<HscMode>,
    ghc_opt: String,
    lint: bool,
    check_warnings: bool,
    compile_timeout: u64,
    run_timeout: u64,
    max_failures: usize,
    out: Option<PathBuf>,
    tmp: Option<PathBuf>,
    emit: Option<u64>,
}

fn default_workers() -> usize {
    thread::available_parallelism()
        .map(|n| n.get())
        .unwrap_or(4)
        .min(12)
}

fn parse_args(args: &[String]) -> Result<Opts, String> {
    let mut o = Opts {
        hsc: "target/release/hsc".into(),
        ghc: "ghc".into(),
        mode: FuzzMode::All,
        count: 200,
        start: 0,
        seed: 1,
        batch: 20,
        workers: default_workers(),
        hsc_modes: vec![HscMode::NativeO1],
        ghc_opt: "-O0".into(),
        lint: true,
        check_warnings: false,
        compile_timeout: 30,
        run_timeout: 10,
        max_failures: 0,
        out: None,
        tmp: None,
        emit: None,
    };

    let mut i = 0;
    while i < args.len() {
        let a = args[i].as_str();
        let next = |i: &mut usize, flag: &str| -> Result<String, String> {
            *i += 1;
            args.get(*i)
                .cloned()
                .ok_or_else(|| format!("missing value for {flag}"))
        };
        match a {
            "-h" | "--help" => return Err(String::new()),
            "--hsc" => o.hsc = next(&mut i, a)?,
            "--ghc" => o.ghc = next(&mut i, a)?,
            "--mode" => {
                let v = next(&mut i, a)?;
                o.mode = match v.as_str() {
                    "run" => FuzzMode::Run,
                    "compile" => FuzzMode::Compile,
                    "all" => FuzzMode::All,
                    _ => return Err(format!("invalid --mode {v:?}; choose run, compile, or all")),
                };
            }
            "--count" => {
                let v = next(&mut i, a)?;
                o.count = v.parse().map_err(|_| format!("invalid --count {v:?}"))?;
            }
            "--start" => {
                let v = next(&mut i, a)?;
                o.start = v.parse().map_err(|_| format!("invalid --start {v:?}"))?;
            }
            "--seed" => {
                let v = next(&mut i, a)?;
                o.seed = v.parse().map_err(|_| format!("invalid --seed {v:?}"))?;
            }
            "--batch" => {
                let v = next(&mut i, a)?;
                o.batch = v.parse().map_err(|_| format!("invalid --batch {v:?}"))?;
                if o.batch == 0 {
                    return Err("--batch must be >= 1".into());
                }
            }
            "-j" | "--workers" => {
                let v = next(&mut i, a)?;
                o.workers = v.parse().map_err(|_| format!("invalid {a} {v:?}"))?;
                if o.workers == 0 {
                    return Err("--workers must be >= 1".into());
                }
            }
            "--hsc-modes" => {
                let v = next(&mut i, a)?;
                let mut modes = Vec::new();
                for part in v.split(',').map(str::trim).filter(|s| !s.is_empty()) {
                    modes.push(HscMode::parse(part)?);
                }
                if modes.is_empty() {
                    return Err("--hsc-modes must specify at least one mode".into());
                }
                o.hsc_modes = modes;
            }
            "--ghc-opt" => {
                let v = next(&mut i, a)?;
                if !matches!(v.as_str(), "-O0" | "-O1" | "-O2") {
                    return Err(format!("invalid --ghc-opt {v:?}; choose -O0, -O1, or -O2"));
                }
                o.ghc_opt = v;
            }
            "--no-lint" => o.lint = false,
            "--check-warnings" => o.check_warnings = true,
            "--compile-timeout" => {
                let v = next(&mut i, a)?;
                o.compile_timeout = v.parse().map_err(|_| format!("invalid --compile-timeout {v:?}"))?;
            }
            "--run-timeout" => {
                let v = next(&mut i, a)?;
                o.run_timeout = v.parse().map_err(|_| format!("invalid --run-timeout {v:?}"))?;
            }
            "--max-failures" => {
                let v = next(&mut i, a)?;
                o.max_failures = v.parse().map_err(|_| format!("invalid --max-failures {v:?}"))?;
            }
            "--out" => {
                let v = next(&mut i, a)?;
                o.out = if v.is_empty() { None } else { Some(PathBuf::from(v)) };
            }
            "--tmp" => o.tmp = Some(PathBuf::from(next(&mut i, a)?)),
            "--emit" => {
                let v = next(&mut i, a)?;
                o.emit = Some(v.parse().map_err(|_| format!("invalid --emit {v:?}"))?);
            }
            other => return Err(format!("unknown option {other:?}")),
        }
        i += 1;
    }
    Ok(o)
}

fn resolve_executable(cmd: &str) -> Option<PathBuf> {
    let p = PathBuf::from(cmd);
    if cmd.contains(std::path::MAIN_SEPARATOR) || cmd.contains('/') {
        let abs = if p.is_absolute() {
            p
        } else {
            env::current_dir().ok()?.join(p)
        };
        return abs.is_file().then_some(abs);
    }
    let path_var = env::var_os("PATH")?;
    for dir in env::split_paths(&path_var) {
        let cand = dir.join(cmd);
        if cand.is_file() {
            return Some(cand);
        }
    }
    None
}

enum WorkItem {
    RunBatch(Vec<u64>),
    Compile(u64),
}

type BucketKey = (&'static str, &'static str, &'static str, String);

fn write_summary_json(
    out_dir: &Path,
    opts: &Opts,
    done_cases: usize,
    diffs: usize,
    oracle_rejects: usize,
    elapsed_sec: f64,
    buckets: &BTreeMap<BucketKey, Vec<u64>>,
) -> std::io::Result<()> {
    let mut sorted: Vec<(&BucketKey, &Vec<u64>)> = buckets.iter().collect();
    sorted.sort_by(|(ka, va), (kb, vb)| vb.len().cmp(&va.len()).then_with(|| ka.cmp(kb)));

    let mut js = String::new();
    let _ = writeln!(js, "{{");
    let _ = writeln!(js, "  \"seed\": {},", opts.seed);
    let _ = writeln!(js, "  \"mode\": {},", json_escape(opts.mode.as_str()));
    let _ = writeln!(js, "  \"start\": {},", opts.start);
    let _ = writeln!(js, "  \"count\": {},", opts.count);
    let _ = writeln!(js, "  \"done_cases\": {done_cases},");
    let _ = writeln!(js, "  \"diffs\": {diffs},");
    let _ = writeln!(js, "  \"oracle_rejects\": {oracle_rejects},");
    let _ = writeln!(js, "  \"unique_buckets\": {},", buckets.len());
    let _ = writeln!(js, "  \"elapsed_sec\": {:.2},", elapsed_sec);
    let _ = writeln!(js, "  \"buckets\": [");
    for (idx, ((mg, cat, kind, sig), cids)) in sorted.iter().enumerate() {
        let mut scids = (*cids).clone();
        scids.sort_unstable();
        let sample = scids[0];
        let shown: Vec<String> = scids.iter().take(20).map(|x| x.to_string()).collect();
        let comma = if idx + 1 < sorted.len() { "," } else { "" };
        let _ = writeln!(js, "    {{");
        let _ = writeln!(js, "      \"mode_group\": {},", json_escape(mg));
        let _ = writeln!(js, "      \"category\": {},", json_escape(cat));
        let _ = writeln!(js, "      \"kind\": {},", json_escape(kind));
        let _ = writeln!(js, "      \"sig\": {},", json_escape(sig));
        let _ = writeln!(js, "      \"count\": {},", cids.len());
        let _ = writeln!(js, "      \"sample_case_id\": {sample},");
        let _ = writeln!(js, "      \"case_ids\": [{}]", shown.join(", "));
        let _ = writeln!(js, "    }}{comma}");
    }
    let _ = writeln!(js, "  ]");
    let _ = writeln!(js, "}}");
    fs::write(out_dir.join("summary.json"), js)
}

fn main() {
    let args: Vec<String> = env::args().skip(1).collect();
    let opts = match parse_args(&args) {
        Ok(o) => o,
        Err(e) => {
            if !e.is_empty() {
                eprintln!("hsfuzz: {e}");
            }
            eprintln!("{USAGE}");
            std::process::exit(if e.is_empty() { 0 } else { 2 });
        }
    };

    if let Some(cid) = opts.emit {
        let is_compile = opts.mode == FuzzMode::Compile
            || (opts.mode == FuzzMode::All && cid % 2 == 1);
        if is_compile {
            let (_, src) = gen_compile_case(opts.seed, cid);
            print!("{src}");
        } else {
            let tc = gen_typed_case(opts.seed, cid);
            print!("{}", render_typed_batch(&[tc], opts.seed));
        }
        return;
    }

    let Some(hsc) = resolve_executable(&opts.hsc) else {
        eprintln!("hsfuzz: hsc binary not found at {}", opts.hsc);
        std::process::exit(2);
    };
    let Some(ghc) = resolve_executable(&opts.ghc) else {
        eprintln!("hsfuzz: ghc binary not found: {}", opts.ghc);
        std::process::exit(2);
    };

    let tmp_root = opts.tmp.clone().unwrap_or_else(|| {
        let shm = PathBuf::from("/dev/shm");
        if shm.is_dir() {
            shm
        } else {
            env::temp_dir()
        }
    });

    let out_dir = match &opts.out {
        Some(p) => {
            if let Err(e) = fs::create_dir_all(p) {
                eprintln!("hsfuzz: cannot create {}: {e}", p.display());
                std::process::exit(2);
            }
            Some(fs::canonicalize(p).unwrap_or_else(|_| p.clone()))
        }
        None => None,
    };

    let mut run_ids = Vec::new();
    let mut compile_ids = Vec::new();
    for id in opts.start..opts.start.saturating_add(opts.count) {
        match opts.mode {
            FuzzMode::Run => run_ids.push(id),
            FuzzMode::Compile => compile_ids.push(id),
            FuzzMode::All => {
                if id % 2 == 0 {
                    run_ids.push(id);
                } else {
                    compile_ids.push(id);
                }
            }
        }
    }

    let mut items = Vec::new();
    for chunk in run_ids.chunks(opts.batch) {
        items.push(WorkItem::RunBatch(chunk.to_vec()));
    }
    let num_batches = items.len();
    for cid in &compile_ids {
        items.push(WorkItem::Compile(*cid));
    }

    let modes_str: Vec<&str> = opts.hsc_modes.iter().map(|m| m.name()).collect();
    println!(
        "hsfuzz: mode={} cases={} (run={} in {} batches, compile={}) seed={} workers={} hsc_modes={} lint={}",
        opts.mode.as_str(),
        opts.count,
        run_ids.len(),
        num_batches,
        compile_ids.len(),
        opts.seed,
        opts.workers,
        modes_str.join(","),
        opts.lint,
    );

    let cfg = Arc::new(Config {
        ghc,
        hsc,
        seed: opts.seed,
        ghc_opt: opts.ghc_opt.clone(),
        hsc_modes: opts.hsc_modes.clone(),
        lint: opts.lint,
        check_warnings: opts.check_warnings,
        single_thread_hsc: opts.workers > 1,
        compile_timeout: Duration::from_secs(opts.compile_timeout),
        run_timeout: Duration::from_secs(opts.run_timeout),
        tmp_root,
    });

    // Reverse so Vec::pop() dispatches in ascending deterministic order.
    items.reverse();
    let queue = Arc::new(Mutex::new(items));
    let stop = Arc::new(AtomicBool::new(false));
    let fail_count = Arc::new(AtomicUsize::new(0));
    let (tx, rx) = mpsc::channel::<TaskOutcome>();

    let t0 = Instant::now();
    let workers = opts.workers.min(opts.count.max(1) as usize);
    let mut handles = Vec::with_capacity(workers);
    for _ in 0..workers {
        let cfg = cfg.clone();
        let queue = queue.clone();
        let stop = stop.clone();
        let tx = tx.clone();
        handles.push(thread::spawn(move || loop {
            if stop.load(Ordering::Relaxed) {
                break;
            }
            let item = queue.lock().expect("queue lock").pop();
            let Some(work) = item else { break };
            let res = match work {
                WorkItem::RunBatch(ids) => run_typed_batch_task(&cfg, &ids),
                WorkItem::Compile(cid) => run_compile_case_task(&cfg, cid),
            };
            if tx.send(res).is_err() {
                break;
            }
        }));
    }
    drop(tx);

    let mut done_cases = 0usize;
    let mut oracle_rejects = 0usize;
    let mut all_failures: Vec<Failure> = Vec::new();
    let mut buckets: BTreeMap<BucketKey, Vec<u64>> = BTreeMap::new();
    let mut last_report = Instant::now();

    for res in rx {
        done_cases += res.count;
        oracle_rejects += res.oracle_rejects;
        for fl in res.failures {
            let bkey: BucketKey = (fl.mode_group, fl.category, fl.kind, fl.sig.clone());
            let entry = buckets.entry(bkey).or_default();
            let is_new = entry.is_empty();
            entry.push(fl.case_id);
            let bcount = entry.len();

            if let Some(dir) = &out_dir {
                if is_new || bcount <= 3 {
                    let _ = save_failure(dir, opts.seed, &fl);
                }
            }
            if is_new {
                println!(
                    "  [DIFF #{}] case={} {}/{} {}: {}",
                    buckets.len(),
                    fl.case_id,
                    fl.mode_group,
                    fl.category,
                    fl.kind,
                    fl.sig,
                );
            }
            all_failures.push(fl);
            let total_f = fail_count.fetch_add(1, Ordering::Relaxed) + 1;
            if opts.max_failures > 0 && total_f >= opts.max_failures {
                stop.store(true, Ordering::Relaxed);
            }
        }
        if last_report.elapsed() >= Duration::from_secs(5) {
            let dt = t0.elapsed().as_secs_f64().max(0.001);
            let extra = if oracle_rejects > 0 {
                format!(" | oracle_rejects={oracle_rejects}")
            } else {
                String::new()
            };
            println!(
                "  progress: {done_cases}/{} cases ({:.1}/s) | diffs={} unique={}{extra}",
                opts.count,
                done_cases as f64 / dt,
                all_failures.len(),
                buckets.len(),
            );
            last_report = Instant::now();
        }
    }

    for h in handles {
        let _ = h.join();
    }

    let elapsed = t0.elapsed().as_secs_f64();
    let orej_str = if oracle_rejects > 0 {
        format!(" | Oracle-rejects: {oracle_rejects}")
    } else {
        String::new()
    };
    println!("\n=== hsfuzz Summary ===");
    println!(
        "Cases: {done_cases}/{} | Pass: {} | Diffs: {} | Unique buckets: {}{orej_str} | Time: {:.2}s ({:.1} cases/s)",
        opts.count,
        done_cases.saturating_sub(all_failures.len()),
        all_failures.len(),
        buckets.len(),
        elapsed,
        done_cases as f64 / elapsed.max(0.001),
    );

    if !buckets.is_empty() {
        let mut sorted: Vec<(&BucketKey, &Vec<u64>)> = buckets.iter().collect();
        sorted.sort_by(|(ka, va), (kb, vb)| vb.len().cmp(&va.len()).then_with(|| ka.cmp(kb)));
        println!("\nUnique differences (sorted by frequency):");
        for ((mg, cat, kind, sig), cids) in sorted {
            let sample = *cids.iter().min().unwrap();
            println!(
                "  [{:4}x] {mg}/{cat} {kind:16} sample={sample:6}  {sig}",
                cids.len()
            );
        }
        println!(
            "\nReproduce any case with: hsfuzz --mode <run|compile> --seed {} --emit <case_id>",
            opts.seed
        );
    }

    if let Some(dir) = &out_dir {
        if let Err(e) = write_summary_json(
            dir,
            &opts,
            done_cases,
            all_failures.len(),
            oracle_rejects,
            elapsed,
            &buckets,
        ) {
            eprintln!("hsfuzz: failed to write summary.json: {e}");
        } else {
            println!("Saved reproducers and summary to {}", dir.display());
        }
    }

    if !all_failures.is_empty() {
        std::process::exit(1);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn cli_parses_defaults_and_flags() {
        let args: Vec<String> = [
            "--mode",
            "run",
            "--count",
            "500",
            "--seed",
            "99",
            "--batch",
            "25",
            "--workers",
            "4",
            "--hsc-modes",
            "interp,native-O0,native-O2",
            "--ghc-opt",
            "-O2",
            "--no-lint",
        ]
        .iter()
        .map(|s| s.to_string())
        .collect();
        let o = parse_args(&args).expect("parse ok");
        assert_eq!(o.mode, FuzzMode::Run);
        assert_eq!(o.count, 500);
        assert_eq!(o.seed, 99);
        assert_eq!(o.batch, 25);
        assert_eq!(o.workers, 4);
        assert_eq!(
            o.hsc_modes,
            vec![HscMode::Interp, HscMode::NativeO0, HscMode::NativeO2]
        );
        assert_eq!(o.ghc_opt, "-O2");
        assert!(!o.lint);
    }
}
