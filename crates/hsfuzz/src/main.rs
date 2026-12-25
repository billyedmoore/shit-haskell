//! hsfuzz: Deterministic differential fuzzer for comparing `hsc` against GHC.
//!
//! Generates structurally diverse Haskell programs from a SplitMix64 PRNG keyed
//! by `(seed, case_id)`, supporting both batched runtime fuzzing (`run`) and
//! front-end/type-system accept-vs-reject fuzzing (`compile`).

mod gen_compile;
mod gen_realworld;
mod gen_realworld_extra;
mod gen_run;
mod rng;
mod runner;

use std::collections::{BTreeMap, VecDeque};
use std::env;
use std::fmt::Write as _;
use std::fs;
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
use std::sync::{mpsc, Arc, Mutex};
use std::thread;
use std::time::{Duration, Instant};

use gen_compile::gen_compile_case;
use gen_realworld::gen_realworld_case;
use gen_run::{gen_typed_case, render_typed_batch};
use runner::{
    json_escape, run_compile_case_task, run_realworld_case_task, run_typed_batch_task,
    save_failure, Config, HscMode, TaskOutcome,
};

const USAGE: &str = "\
usage: hsfuzz [options]
  --hsc <path>           path to hsc binary (default: target/release/hsc)
  --ghc <path>           path to ghc binary (default: ghc)
  --mode <m>             run, compile, realworld, or all (default: all)
  --count <n>            maximum number of cases to run (default: 200, or unlimited if --duration is set)
  --duration <dur>       time limit, e.g. 60, 10m, 2h30m, 1d (default: unlimited)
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
    Realworld,
    All,
}

impl FuzzMode {
    fn as_str(self) -> &'static str {
        match self {
            Self::Run => "run",
            Self::Compile => "compile",
            Self::Realworld => "realworld",
            Self::All => "all",
        }
    }
}

struct Opts {
    hsc: String,
    ghc: String,
    mode: FuzzMode,
    count: Option<u64>,
    duration: Option<Duration>,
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

fn parse_duration(raw: &str) -> Result<Duration, String> {
    let s = raw.trim();
    if s.is_empty() {
        return Err(format!("invalid --duration {raw:?}"));
    }
    if s.bytes().all(|b| b.is_ascii_digit()) {
        let secs: u64 = s
            .parse()
            .map_err(|_| format!("invalid --duration {raw:?}"))?;
        if secs == 0 {
            return Err("--duration must be > 0".into());
        }
        return Ok(Duration::from_secs(secs));
    }

    let bytes = s.as_bytes();
    let mut i = 0usize;
    let mut total_secs = 0u64;
    while i < bytes.len() {
        let num_start = i;
        while i < bytes.len() && bytes[i].is_ascii_digit() {
            i += 1;
        }
        if i == num_start || i >= bytes.len() {
            return Err(format!(
                "invalid --duration {raw:?}; use seconds or units like 30s, 10m, 2h30m, 1d"
            ));
        }
        let val: u64 = s[num_start..i]
            .parse()
            .map_err(|_| format!("invalid --duration {raw:?}"))?;
        let mult: u64 = match bytes[i] {
            b's' | b'S' => 1,
            b'm' | b'M' => 60,
            b'h' | b'H' => 3600,
            b'd' | b'D' => 86_400,
            _ => {
                return Err(format!(
                    "invalid --duration {raw:?}; unknown unit {:?}",
                    bytes[i] as char
                ));
            }
        };
        i += 1;
        let part = val
            .checked_mul(mult)
            .ok_or_else(|| format!("--duration overflow: {raw:?}"))?;
        total_secs = total_secs
            .checked_add(part)
            .ok_or_else(|| format!("--duration overflow: {raw:?}"))?;
    }
    if total_secs == 0 {
        return Err("--duration must be > 0".into());
    }
    Ok(Duration::from_secs(total_secs))
}

fn format_duration(total_secs: u64) -> String {
    let d = total_secs / 86_400;
    let h = (total_secs % 86_400) / 3600;
    let m = (total_secs % 3600) / 60;
    let s = total_secs % 60;
    let mut out = String::new();
    if d > 0 {
        let _ = write!(out, "{d}d");
    }
    if h > 0 {
        let _ = write!(out, "{h}h");
    }
    if m > 0 {
        let _ = write!(out, "{m}m");
    }
    if s > 0 || out.is_empty() {
        let _ = write!(out, "{s}s");
    }
    out
}

fn parse_args(args: &[String]) -> Result<Opts, String> {
    let mut explicit_count: Option<u64> = None;
    let mut o = Opts {
        hsc: "target/release/hsc".into(),
        ghc: "ghc".into(),
        mode: FuzzMode::All,
        count: None,
        duration: None,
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
                    "realworld" => FuzzMode::Realworld,
                    "all" => FuzzMode::All,
                    _ => {
                        return Err(format!(
                            "invalid --mode {v:?}; choose run, compile, realworld, or all"
                        ))
                    }
                };
            }
            "--count" => {
                let v = next(&mut i, a)?;
                let n: u64 = v.parse().map_err(|_| format!("invalid --count {v:?}"))?;
                explicit_count = Some(n);
            }
            "--duration" => {
                let v = next(&mut i, a)?;
                o.duration = Some(parse_duration(&v)?);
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
                o.compile_timeout = v
                    .parse()
                    .map_err(|_| format!("invalid --compile-timeout {v:?}"))?;
            }
            "--run-timeout" => {
                let v = next(&mut i, a)?;
                o.run_timeout = v
                    .parse()
                    .map_err(|_| format!("invalid --run-timeout {v:?}"))?;
            }
            "--max-failures" => {
                let v = next(&mut i, a)?;
                o.max_failures = v
                    .parse()
                    .map_err(|_| format!("invalid --max-failures {v:?}"))?;
            }
            "--out" => {
                let v = next(&mut i, a)?;
                o.out = if v.is_empty() {
                    None
                } else {
                    Some(PathBuf::from(v))
                };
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

    o.count = match (explicit_count, o.duration) {
        (Some(n), _) => Some(n),
        (None, Some(_)) => None,
        (None, None) => Some(200),
    };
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

#[derive(Debug, PartialEq, Eq)]
enum WorkItem {
    RunBatch(Vec<u64>),
    Compile(u64),
    Realworld(u64),
}

struct WorkCursor {
    mode: FuzzMode,
    batch: usize,
    next_id: u64,
    end_id: Option<u64>,
    exhausted: bool,
    pending: VecDeque<WorkItem>,
}

impl WorkCursor {
    fn new(mode: FuzzMode, batch: usize, start: u64, count: Option<u64>) -> Self {
        let end_id = count.map(|c| start.saturating_add(c));
        let exhausted = end_id.is_some_and(|end| start >= end);
        Self {
            mode,
            batch,
            next_id: start,
            end_id,
            exhausted,
            pending: VecDeque::new(),
        }
    }

    fn take_ids(&mut self, max_n: usize) -> Vec<u64> {
        let mut ids = Vec::new();
        while ids.len() < max_n && !self.exhausted {
            if let Some(end) = self.end_id {
                if self.next_id >= end {
                    self.exhausted = true;
                    break;
                }
            }
            ids.push(self.next_id);
            match self.next_id.checked_add(1) {
                Some(n) => self.next_id = n,
                None => self.exhausted = true,
            }
        }
        ids
    }

    fn next_item(&mut self) -> Option<WorkItem> {
        if let Some(item) = self.pending.pop_front() {
            return Some(item);
        }
        if self.exhausted {
            return None;
        }
        match self.mode {
            FuzzMode::Run => {
                let ids = self.take_ids(self.batch);
                if ids.is_empty() {
                    None
                } else {
                    Some(WorkItem::RunBatch(ids))
                }
            }
            FuzzMode::Compile => {
                let ids = self.take_ids(1);
                ids.into_iter().next().map(WorkItem::Compile)
            }
            FuzzMode::Realworld => {
                let ids = self.take_ids(1);
                ids.into_iter().next().map(WorkItem::Realworld)
            }
            FuzzMode::All => {
                // Take enough IDs so 20% (id % 10 in {0, 5}) fill roughly one RunBatch.
                // Mix: 50% realworld, 30% compile, 20% run.
                let chunk = self.batch.saturating_mul(5);
                let ids = self.take_ids(chunk.max(1));
                if ids.is_empty() {
                    return None;
                }
                let mut runs = Vec::new();
                let mut singles = Vec::new();
                for id in ids {
                    match id % 10 {
                        0 | 5 => runs.push(id),
                        1 | 4 | 7 => singles.push(WorkItem::Compile(id)),
                        _ => singles.push(WorkItem::Realworld(id)),
                    }
                }
                if !runs.is_empty() {
                    self.pending.push_back(WorkItem::RunBatch(runs));
                }
                for item in singles {
                    self.pending.push_back(item);
                }
                self.pending.pop_front()
            }
        }
    }
}

type BucketKey = (&'static str, &'static str, &'static str, String);

struct BucketStats {
    count: usize,
    min_case_id: u64,
    sample_ids: Vec<u64>,
}

impl BucketStats {
    const MAX_SAMPLE_IDS: usize = 20;

    fn new(case_id: u64) -> Self {
        Self {
            count: 1,
            min_case_id: case_id,
            sample_ids: vec![case_id],
        }
    }

    fn record(&mut self, case_id: u64) {
        self.count += 1;
        if case_id < self.min_case_id {
            self.min_case_id = case_id;
        }
        if self.sample_ids.len() < Self::MAX_SAMPLE_IDS {
            self.sample_ids.push(case_id);
            self.sample_ids.sort_unstable();
        } else if let Some(&last) = self.sample_ids.last() {
            if case_id < last {
                self.sample_ids.pop();
                self.sample_ids.push(case_id);
                self.sample_ids.sort_unstable();
            }
        }
    }
}

fn write_summary_json(
    out_dir: &Path,
    opts: &Opts,
    done_cases: usize,
    diffs: usize,
    oracle_rejects: usize,
    elapsed_sec: f64,
    buckets: &BTreeMap<BucketKey, BucketStats>,
) -> std::io::Result<()> {
    let mut sorted: Vec<(&BucketKey, &BucketStats)> = buckets.iter().collect();
    sorted.sort_by(|(ka, va), (kb, vb)| vb.count.cmp(&va.count).then_with(|| ka.cmp(kb)));

    let mut js = String::new();
    let _ = writeln!(js, "{{");
    let _ = writeln!(js, "  \"seed\": {},", opts.seed);
    let _ = writeln!(js, "  \"mode\": {},", json_escape(opts.mode.as_str()));
    let _ = writeln!(js, "  \"start\": {},", opts.start);
    match opts.count {
        Some(c) => {
            let _ = writeln!(js, "  \"count\": {c},");
        }
        None => {
            let _ = writeln!(js, "  \"count\": null,");
        }
    }
    match opts.duration {
        Some(d) => {
            let _ = writeln!(js, "  \"duration_sec\": {},", d.as_secs());
        }
        None => {
            let _ = writeln!(js, "  \"duration_sec\": null,");
        }
    }
    let _ = writeln!(js, "  \"done_cases\": {done_cases},");
    let _ = writeln!(js, "  \"diffs\": {diffs},");
    let _ = writeln!(js, "  \"oracle_rejects\": {oracle_rejects},");
    let _ = writeln!(js, "  \"unique_buckets\": {},", buckets.len());
    let _ = writeln!(js, "  \"elapsed_sec\": {:.2},", elapsed_sec);
    let _ = writeln!(js, "  \"buckets\": [");
    for (idx, ((mg, cat, kind, sig), stats)) in sorted.iter().enumerate() {
        let shown: Vec<String> = stats.sample_ids.iter().map(|x| x.to_string()).collect();
        let comma = if idx + 1 < sorted.len() { "," } else { "" };
        let _ = writeln!(js, "    {{");
        let _ = writeln!(js, "      \"mode_group\": {},", json_escape(mg));
        let _ = writeln!(js, "      \"category\": {},", json_escape(cat));
        let _ = writeln!(js, "      \"kind\": {},", json_escape(kind));
        let _ = writeln!(js, "      \"sig\": {},", json_escape(sig));
        let _ = writeln!(js, "      \"count\": {},", stats.count);
        let _ = writeln!(js, "      \"sample_case_id\": {},", stats.min_case_id);
        let _ = writeln!(js, "      \"case_ids\": [{}]", shown.join(", "));
        let _ = writeln!(js, "    }}{comma}");
    }
    let _ = writeln!(js, "  ]");
    let _ = writeln!(js, "}}");

    let tmp_path = out_dir.join("summary.json.tmp");
    let final_path = out_dir.join("summary.json");
    fs::write(&tmp_path, js)?;
    fs::rename(&tmp_path, &final_path)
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
        let effective = match opts.mode {
            FuzzMode::All => match cid % 10 {
                0 | 5 => FuzzMode::Run,
                1 | 4 | 7 => FuzzMode::Compile,
                _ => FuzzMode::Realworld,
            },
            m => m,
        };
        match effective {
            FuzzMode::Compile => {
                let (_, src) = gen_compile_case(opts.seed, cid);
                print!("{src}");
            }
            FuzzMode::Realworld => {
                let spec = gen_realworld_case(opts.seed, cid);
                print!("{}", spec.render_combined());
            }
            FuzzMode::Run | FuzzMode::All => {
                let tc = gen_typed_case(opts.seed, cid);
                print!("{}", render_typed_batch(&[tc], opts.seed));
            }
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

    let modes_str: Vec<&str> = opts.hsc_modes.iter().map(|m| m.name()).collect();
    let mut limits = Vec::new();
    if let Some(c) = opts.count {
        limits.push(format!("cases={c}"));
    }
    if let Some(d) = opts.duration {
        limits.push(format!("duration={}", format_duration(d.as_secs())));
    }
    println!(
        "hsfuzz: mode={} {} batch={} seed={} workers={} hsc_modes={} lint={}",
        opts.mode.as_str(),
        limits.join(" "),
        opts.batch,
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

    let cursor = Arc::new(Mutex::new(WorkCursor::new(
        opts.mode, opts.batch, opts.start, opts.count,
    )));
    let stop = Arc::new(AtomicBool::new(false));
    let fail_count = Arc::new(AtomicUsize::new(0));
    let (tx, rx) = mpsc::channel::<TaskOutcome>();

    let t0 = Instant::now();
    let deadline = opts.duration.map(|d| t0 + d);
    let workers = match opts.count {
        Some(c) => opts.workers.min(c.max(1) as usize),
        None => opts.workers,
    };
    let mut handles = Vec::with_capacity(workers);
    for _ in 0..workers {
        let cfg = cfg.clone();
        let cursor = cursor.clone();
        let stop = stop.clone();
        let tx = tx.clone();
        handles.push(thread::spawn(move || loop {
            if stop.load(Ordering::Relaxed) || deadline.is_some_and(|d| Instant::now() >= d) {
                break;
            }
            let item = cursor.lock().expect("cursor lock").next_item();
            let Some(work) = item else { break };
            let res = match work {
                WorkItem::RunBatch(ids) => run_typed_batch_task(&cfg, &ids),
                WorkItem::Compile(cid) => run_compile_case_task(&cfg, cid),
                WorkItem::Realworld(cid) => run_realworld_case_task(&cfg, cid),
            };
            if tx.send(res).is_err() {
                break;
            }
        }));
    }
    drop(tx);

    let mut done_cases = 0usize;
    let mut oracle_rejects = 0usize;
    let mut total_diffs = 0usize;
    let mut buckets: BTreeMap<BucketKey, BucketStats> = BTreeMap::new();
    let mut last_report = Instant::now();
    let mut last_checkpoint = Instant::now();

    for res in rx {
        done_cases += res.count;
        oracle_rejects += res.oracle_rejects;
        let mut found_new_bucket = false;
        for fl in res.failures {
            let bkey: BucketKey = (fl.mode_group, fl.category, fl.kind, fl.sig.clone());
            let (is_new, bcount) = match buckets.get_mut(&bkey) {
                Some(stats) => {
                    stats.record(fl.case_id);
                    (false, stats.count)
                }
                None => {
                    buckets.insert(bkey, BucketStats::new(fl.case_id));
                    (true, 1)
                }
            };

            if let Some(dir) = &out_dir {
                if is_new || bcount <= 3 {
                    let _ = save_failure(dir, opts.seed, &fl);
                }
            }
            if is_new {
                found_new_bucket = true;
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
            total_diffs += 1;
            let total_f = fail_count.fetch_add(1, Ordering::Relaxed) + 1;
            if opts.max_failures > 0 && total_f >= opts.max_failures {
                stop.store(true, Ordering::Relaxed);
            }
        }
        if let Some(dir) = &out_dir {
            if found_new_bucket || last_checkpoint.elapsed() >= Duration::from_secs(30) {
                let _ = write_summary_json(
                    dir,
                    &opts,
                    done_cases,
                    total_diffs,
                    oracle_rejects,
                    t0.elapsed().as_secs_f64(),
                    &buckets,
                );
                last_checkpoint = Instant::now();
            }
        }
        if last_report.elapsed() >= Duration::from_secs(5) {
            let dt = t0.elapsed().as_secs_f64().max(0.001);
            let cases_part = match opts.count {
                Some(c) => format!("{done_cases}/{c}"),
                None => format!("{done_cases}"),
            };
            let dur_part = match opts.duration {
                Some(d) => format!(
                    " | elapsed={}/{}",
                    format_duration(t0.elapsed().as_secs()),
                    format_duration(d.as_secs())
                ),
                None => String::new(),
            };
            let extra = if oracle_rejects > 0 {
                format!(" | oracle_rejects={oracle_rejects}")
            } else {
                String::new()
            };
            println!(
                "  progress: {cases_part} cases ({:.1}/s){dur_part} | diffs={total_diffs} unique={}{extra}",
                done_cases as f64 / dt,
                buckets.len(),
            );
            last_report = Instant::now();
        }
    }

    for h in handles {
        let _ = h.join();
    }

    let elapsed = t0.elapsed().as_secs_f64();
    let cases_summary = match opts.count {
        Some(c) => format!("{done_cases}/{c}"),
        None => format!("{done_cases}"),
    };
    let orej_str = if oracle_rejects > 0 {
        format!(" | Oracle-rejects: {oracle_rejects}")
    } else {
        String::new()
    };
    println!("\n=== hsfuzz Summary ===");
    println!(
        "Cases: {cases_summary} | Pass: {} | Diffs: {total_diffs} | Unique buckets: {}{orej_str} | Time: {:.2}s ({:.1} cases/s)",
        done_cases.saturating_sub(total_diffs),
        buckets.len(),
        elapsed,
        done_cases as f64 / elapsed.max(0.001),
    );

    if !buckets.is_empty() {
        let mut sorted: Vec<(&BucketKey, &BucketStats)> = buckets.iter().collect();
        sorted.sort_by(|(ka, va), (kb, vb)| vb.count.cmp(&va.count).then_with(|| ka.cmp(kb)));
        println!("\nUnique differences (sorted by frequency):");
        for ((mg, cat, kind, sig), stats) in sorted {
            println!(
                "  [{:4}x] {mg}/{cat} {kind:16} sample={:6}  {sig}",
                stats.count, stats.min_case_id
            );
        }
        println!(
            "\nReproduce any case with: hsfuzz --mode <run|compile|realworld> --seed {} --emit <case_id>",
            opts.seed
        );
    }

    if let Some(dir) = &out_dir {
        if let Err(e) = write_summary_json(
            dir,
            &opts,
            done_cases,
            total_diffs,
            oracle_rejects,
            elapsed,
            &buckets,
        ) {
            eprintln!("hsfuzz: failed to write summary.json: {e}");
        } else {
            println!("Saved reproducers and summary to {}", dir.display());
        }
    }

    if total_diffs > 0 {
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
        assert_eq!(o.count, Some(500));
        assert_eq!(o.duration, None);
        assert_eq!(o.seed, 99);
        assert_eq!(o.batch, 25);
        assert_eq!(o.workers, 4);
        assert_eq!(
            o.hsc_modes,
            vec![HscMode::Interp, HscMode::NativeO0, HscMode::NativeO2]
        );
        assert_eq!(o.ghc_opt, "-O2");
        assert!(!o.lint);

        let rw: Vec<String> = ["--mode", "realworld"].iter().map(|s| s.to_string()).collect();
        assert_eq!(parse_args(&rw).unwrap().mode, FuzzMode::Realworld);
    }

    #[test]
    fn duration_parses_units_and_defaults_count_to_unlimited() {
        assert_eq!(parse_duration("45").unwrap(), Duration::from_secs(45));
        assert_eq!(parse_duration("30s").unwrap(), Duration::from_secs(30));
        assert_eq!(parse_duration("10m").unwrap(), Duration::from_secs(600));
        assert_eq!(parse_duration("2h30m").unwrap(), Duration::from_secs(9000));
        assert_eq!(
            parse_duration("1d2h3m4s").unwrap(),
            Duration::from_secs(86_400 + 7200 + 180 + 4)
        );
        assert!(parse_duration("0").is_err());
        assert!(parse_duration("0s").is_err());
        assert!(parse_duration("10x").is_err());
        assert!(parse_duration("").is_err());

        let dur_only: Vec<String> = ["--duration", "1h30m"]
            .iter()
            .map(|s| s.to_string())
            .collect();
        let o1 = parse_args(&dur_only).unwrap();
        assert_eq!(o1.duration, Some(Duration::from_secs(5400)));
        assert_eq!(o1.count, None);

        let both: Vec<String> = ["--duration", "10m", "--count", "1000"]
            .iter()
            .map(|s| s.to_string())
            .collect();
        let o2 = parse_args(&both).unwrap();
        assert_eq!(o2.duration, Some(Duration::from_secs(600)));
        assert_eq!(o2.count, Some(1000));
    }

    #[test]
    fn work_cursor_interleaves_all_mode_and_respects_bounds() {
        let mut cur = WorkCursor::new(FuzzMode::All, 2, 0, Some(12));
        let mut items = Vec::new();
        while let Some(it) = cur.next_item() {
            items.push(it);
        }
        assert_eq!(
            items,
            vec![
                WorkItem::RunBatch(vec![0, 5]),
                WorkItem::Compile(1),
                WorkItem::Realworld(2),
                WorkItem::Realworld(3),
                WorkItem::Compile(4),
                WorkItem::Realworld(6),
                WorkItem::Compile(7),
                WorkItem::Realworld(8),
                WorkItem::Realworld(9),
                WorkItem::RunBatch(vec![10]),
                WorkItem::Compile(11),
            ]
        );
    }
}
