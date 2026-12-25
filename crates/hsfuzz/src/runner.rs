//! Subprocess runner, differential comparator, batch isolator/bisector, and reproducer writer.

use std::collections::{BTreeMap, BTreeSet};
use std::fmt::Write as _;
use std::fs;
use std::io::Read;
use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};
use std::sync::atomic::{AtomicU64, Ordering};
use std::thread;
use std::time::{Duration, Instant};

use crate::gen_compile::gen_compile_case;
use crate::gen_realworld::gen_realworld_case;
use crate::gen_run::{gen_typed_case, render_typed_batch, TypedCase};

static TMP_SEQ: AtomicU64 = AtomicU64::new(0);

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum HscMode {
    Interp,
    NativeO0,
    NativeO1,
    NativeO2,
}

impl HscMode {
    pub fn parse(s: &str) -> Result<Self, String> {
        match s {
            "interp" => Ok(Self::Interp),
            "native-O0" => Ok(Self::NativeO0),
            "native-O1" => Ok(Self::NativeO1),
            "native-O2" => Ok(Self::NativeO2),
            _ => Err(format!(
                "invalid hsc mode {s:?}; choose from interp, native-O0, native-O1, native-O2"
            )),
        }
    }

    pub fn name(self) -> &'static str {
        match self {
            Self::Interp => "interp",
            Self::NativeO0 => "native-O0",
            Self::NativeO1 => "native-O1",
            Self::NativeO2 => "native-O2",
        }
    }

    fn opt_flag(self) -> &'static str {
        match self {
            Self::NativeO0 => "-O0",
            Self::NativeO1 => "-O1",
            Self::NativeO2 => "-O2",
            Self::Interp => "",
        }
    }
}

#[derive(Clone, Debug)]
pub struct Config {
    pub ghc: PathBuf,
    pub hsc: PathBuf,
    pub seed: u64,
    pub ghc_opt: String,
    pub hsc_modes: Vec<HscMode>,
    pub lint: bool,
    pub check_warnings: bool,
    pub single_thread_hsc: bool,
    pub compile_timeout: Duration,
    pub run_timeout: Duration,
    pub tmp_root: PathBuf,
}

#[derive(Clone, Debug)]
pub struct ExecRes {
    pub compile_ok: bool,
    pub compile_rc: Option<i32>,
    pub compile_to: bool,
    pub compile_err: String,
    pub run_rc: Option<i32>,
    pub run_to: bool,
    pub stdout: String,
    pub stderr: String,
}

#[derive(Clone, Debug)]
pub struct Failure {
    pub case_id: u64,
    pub mode_group: &'static str,
    pub category: &'static str,
    pub kind: &'static str,
    pub sig: String,
    pub diffs: BTreeMap<String, (&'static str, String)>,
    pub oracle_err: String,
    pub hsc_err: String,
    pub src: String,
}

pub struct TaskOutcome {
    pub count: usize,
    pub failures: Vec<Failure>,
    pub oracle_rejects: usize,
}

struct TempDir {
    path: PathBuf,
}

impl TempDir {
    fn new(root: &Path, prefix: &str) -> std::io::Result<Self> {
        let pid = std::process::id();
        let seq = TMP_SEQ.fetch_add(1, Ordering::Relaxed);
        let path = root.join(format!("{prefix}_{pid}_{seq}"));
        fs::create_dir_all(&path)?;
        Ok(Self { path })
    }
}

impl Drop for TempDir {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.path);
    }
}

struct ProcOut {
    code: Option<i32>,
    timed_out: bool,
    stdout: String,
    stderr: String,
}

fn run_cmd(mut cmd: Command, timeout: Duration) -> ProcOut {
    cmd.stdin(Stdio::null())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped());
    let mut child = match cmd.spawn() {
        Ok(c) => c,
        Err(e) => {
            return ProcOut {
                code: None,
                timed_out: false,
                stdout: String::new(),
                stderr: format!("spawn error: {e}"),
            };
        }
    };

    let mut out_pipe = child.stdout.take().expect("piped stdout");
    let mut err_pipe = child.stderr.take().expect("piped stderr");
    let t_out = thread::spawn(move || {
        let mut buf = Vec::new();
        let _ = out_pipe.read_to_end(&mut buf);
        buf
    });
    let t_err = thread::spawn(move || {
        let mut buf = Vec::new();
        let _ = err_pipe.read_to_end(&mut buf);
        buf
    });

    let start = Instant::now();
    let mut timed_out = false;
    let status = loop {
        match child.try_wait() {
            Ok(Some(st)) => break Some(st),
            Ok(None) => {
                if start.elapsed() >= timeout {
                    timed_out = true;
                    let _ = child.kill();
                    let _ = child.wait();
                    break None;
                }
                thread::sleep(Duration::from_millis(5));
            }
            Err(_) => break None,
        }
    };

    let stdout = String::from_utf8_lossy(&t_out.join().unwrap_or_default()).into_owned();
    let stderr = String::from_utf8_lossy(&t_err.join().unwrap_or_default()).into_owned();
    let code = status.map(|st| {
        if let Some(c) = st.code() {
            c
        } else {
            #[cfg(unix)]
            {
                use std::os::unix::process::ExitStatusExt;
                st.signal().map(|s| 128 + s).unwrap_or(-1)
            }
            #[cfg(not(unix))]
            {
                -1
            }
        }
    });

    ProcOut {
        code,
        timed_out,
        stdout,
        stderr,
    }
}

fn build_cmd(program: &Path, cwd: &Path, single_thread_hsc: bool) -> Command {
    let mut cmd = Command::new(program);
    cmd.current_dir(cwd);
    if single_thread_hsc {
        cmd.env("HSC_SIMPLIFY_THREADS", "1");
    }
    cmd
}

fn compile_ghc(
    cfg: &Config,
    src_path: &Path,
    work_dir: &Path,
    extra_flags: &[&str],
    run_args: &[&str],
    do_run: bool,
) -> ExecRes {
    let odir = work_dir.join("obj_ghc");
    let _ = fs::create_dir_all(&odir);
    let mut cmd = build_cmd(&cfg.ghc, work_dir, false);
    cmd.arg("-v0")
        .arg("-fforce-recomp")
        .arg("-outputdir")
        .arg(&odir);
    let exe = work_dir.join("bin_ghc");
    if do_run {
        cmd.arg(&cfg.ghc_opt).arg("-o").arg(&exe);
    } else {
        cmd.arg("-fno-code");
    }
    cmd.args(extra_flags).arg(src_path);

    let c = run_cmd(cmd, cfg.compile_timeout);
    if c.timed_out {
        return ExecRes {
            compile_ok: false,
            compile_rc: None,
            compile_to: true,
            compile_err: format!("compile timeout after {}s", cfg.compile_timeout.as_secs()),
            run_rc: None,
            run_to: false,
            stdout: String::new(),
            stderr: String::new(),
        };
    }
    let combined = format!("{}{}", c.stderr, c.stdout);
    if c.code != Some(0) {
        return ExecRes {
            compile_ok: false,
            compile_rc: c.code,
            compile_to: false,
            compile_err: combined,
            run_rc: None,
            run_to: false,
            stdout: String::new(),
            stderr: String::new(),
        };
    }
    if !do_run {
        return ExecRes {
            compile_ok: true,
            compile_rc: Some(0),
            compile_to: false,
            compile_err: combined,
            run_rc: None,
            run_to: false,
            stdout: String::new(),
            stderr: String::new(),
        };
    }
    if !exe.is_file() {
        return ExecRes {
            compile_ok: false,
            compile_rc: Some(0),
            compile_to: false,
            compile_err: "ghc exited 0 without producing executable".into(),
            run_rc: None,
            run_to: false,
            stdout: String::new(),
            stderr: String::new(),
        };
    }
    let mut rcmd = build_cmd(&exe, work_dir, false);
    rcmd.args(run_args);
    let r = run_cmd(rcmd, cfg.run_timeout);
    let _ = fs::remove_file(&exe);
    ExecRes {
        compile_ok: true,
        compile_rc: Some(0),
        compile_to: false,
        compile_err: c.stderr,
        run_rc: r.code,
        run_to: r.timed_out,
        stdout: r.stdout,
        stderr: r.stderr,
    }
}

fn compile_hsc(
    cfg: &Config,
    mode: Option<HscMode>,
    src_path: &Path,
    work_dir: &Path,
    extra_flags: &[&str],
    run_args: &[&str],
    do_run: bool,
) -> ExecRes {
    if let Some(HscMode::Interp) = mode {
        let mut cmd = build_cmd(&cfg.hsc, work_dir, cfg.single_thread_hsc);
        cmd.arg("--run");
        if cfg.lint {
            cmd.arg("-dcore-lint");
        }
        cmd.args(extra_flags).arg(src_path);
        let r = run_cmd(cmd, cfg.compile_timeout);
        if r.timed_out {
            return ExecRes {
                compile_ok: false,
                compile_rc: None,
                compile_to: true,
                compile_err: format!("timeout after {}s", cfg.compile_timeout.as_secs()),
                run_rc: None,
                run_to: false,
                stdout: String::new(),
                stderr: String::new(),
            };
        }
        if r.code != Some(0)
            && (r.stderr.contains("Core lint")
                || r.stderr.contains("error:")
                || r.stderr.contains("panicked at"))
        {
            return ExecRes {
                compile_ok: false,
                compile_rc: r.code,
                compile_to: false,
                compile_err: format!("{}{}", r.stderr, r.stdout),
                run_rc: None,
                run_to: false,
                stdout: String::new(),
                stderr: String::new(),
            };
        }
        return ExecRes {
            compile_ok: true,
            compile_rc: Some(0),
            compile_to: false,
            compile_err: String::new(),
            run_rc: r.code,
            run_to: false,
            stdout: r.stdout,
            stderr: r.stderr,
        };
    }

    let tag = mode.map(HscMode::name).unwrap_or("nocode");
    let odir = work_dir.join(format!("obj_hsc_{tag}"));
    let _ = fs::create_dir_all(&odir);
    let mut cmd = build_cmd(&cfg.hsc, work_dir, cfg.single_thread_hsc);
    cmd.arg("-v0")
        .arg("-fforce-recomp")
        .arg("-outputdir")
        .arg(&odir);
    if cfg.lint {
        cmd.arg("-dcore-lint");
    }
    let exe = work_dir.join(format!("bin_hsc_{tag}"));
    if do_run {
        let m = mode.expect("run mode");
        cmd.arg("--native").arg(m.opt_flag()).arg("-o").arg(&exe);
    } else {
        cmd.arg("-fno-code");
    }
    cmd.args(extra_flags).arg(src_path);

    let c = run_cmd(cmd, cfg.compile_timeout);
    if c.timed_out {
        return ExecRes {
            compile_ok: false,
            compile_rc: None,
            compile_to: true,
            compile_err: format!("compile timeout after {}s", cfg.compile_timeout.as_secs()),
            run_rc: None,
            run_to: false,
            stdout: String::new(),
            stderr: String::new(),
        };
    }
    let combined = format!("{}{}", c.stderr, c.stdout);
    if c.code != Some(0) {
        return ExecRes {
            compile_ok: false,
            compile_rc: c.code,
            compile_to: false,
            compile_err: combined,
            run_rc: None,
            run_to: false,
            stdout: String::new(),
            stderr: String::new(),
        };
    }
    if !do_run {
        return ExecRes {
            compile_ok: true,
            compile_rc: Some(0),
            compile_to: false,
            compile_err: combined,
            run_rc: None,
            run_to: false,
            stdout: String::new(),
            stderr: String::new(),
        };
    }
    if !exe.is_file() {
        return ExecRes {
            compile_ok: false,
            compile_rc: Some(0),
            compile_to: false,
            compile_err: "hsc exited 0 without producing executable".into(),
            run_rc: None,
            run_to: false,
            stdout: String::new(),
            stderr: String::new(),
        };
    }
    let mut rcmd = build_cmd(&exe, work_dir, false);
    rcmd.args(run_args);
    let r = run_cmd(rcmd, cfg.run_timeout);
    let _ = fs::remove_file(&exe);
    ExecRes {
        compile_ok: true,
        compile_rc: Some(0),
        compile_to: false,
        compile_err: c.stderr,
        run_rc: r.code,
        run_to: r.timed_out,
        stdout: r.stdout,
        stderr: r.stderr,
    }
}

fn truncate(s: &str, max_bytes: usize) -> &str {
    if s.len() <= max_bytes {
        return s;
    }
    let mut i = max_bytes;
    while i > 0 && !s.is_char_boundary(i) {
        i -= 1;
    }
    &s[..i]
}

fn first_diff_line(exp: &str, got: &str) -> String {
    let el: Vec<&str> = exp.lines().collect();
    let gl: Vec<&str> = got.lines().collect();
    let n = el.len().max(gl.len());
    for i in 0..n {
        let a = el.get(i).copied().unwrap_or("<eof>");
        let b = gl.get(i).copied().unwrap_or("<eof>");
        if a != b {
            return format!("line {}: ghc={a:?} vs hsc={b:?}", i + 1);
        }
    }
    format!("byte diff: len ghc={} vs hsc={}", exp.len(), got.len())
}

pub fn normalize_sig(text: &str) -> String {
    let mut chosen = "";
    for line in text.lines() {
        let s = line.trim();
        if s.is_empty() || s.starts_with('|') || s.starts_with('^') {
            continue;
        }
        if chosen.is_empty() {
            chosen = s;
        }
        if s.contains("error:") || s.contains("Core lint") || s.contains("panicked at") {
            chosen = s;
            break;
        }
    }
    // Strip temp path prefixes before any `.hs` filename (Main.hs, LibA.hs, etc.)
    let mut norm = String::with_capacity(chosen.len());
    let mut rest = chosen;
    while let Some(pos) = rest.find(".hs") {
        let before = &rest[..pos];
        let token_start = before
            .rfind(|c: char| c.is_whitespace() || c == '"' || c == '\'' || c == '(')
            .map(|i| i + 1)
            .unwrap_or(0);
        let token = &before[token_start..];
        if let Some(slash) = token.rfind('/') {
            norm.push_str(&before[..token_start]);
            norm.push_str(&token[slash + 1..]);
        } else {
            norm.push_str(before);
        }
        norm.push_str(".hs");
        rest = &rest[pos + ".hs".len()..];
    }
    norm.push_str(rest);

    // Replace `:line:col(-col)?` with `:L:C` and `_digits` with `_N`.
    let bytes = norm.as_bytes();
    let mut out = String::with_capacity(norm.len());
    let mut i = 0;
    while i < bytes.len() {
        if bytes[i] == b':' {
            let mut j = i + 1;
            let l_start = j;
            while j < bytes.len() && bytes[j].is_ascii_digit() {
                j += 1;
            }
            if j > l_start && j < bytes.len() && bytes[j] == b':' {
                j += 1;
                let c_start = j;
                while j < bytes.len() && bytes[j].is_ascii_digit() {
                    j += 1;
                }
                if j > c_start {
                    if j < bytes.len() && bytes[j] == b'-' {
                        let d_start = j + 1;
                        let mut k = d_start;
                        while k < bytes.len() && bytes[k].is_ascii_digit() {
                            k += 1;
                        }
                        if k > d_start {
                            j = k;
                        }
                    }
                    out.push_str(":L:C");
                    i = j;
                    continue;
                }
            }
        }
        if bytes[i] == b'_' && i + 1 < bytes.len() && bytes[i + 1].is_ascii_digit() {
            let mut j = i + 1;
            while j < bytes.len() && bytes[j].is_ascii_digit() {
                j += 1;
            }
            out.push_str("_N");
            i = j;
            continue;
        }
        let ch = norm[i..].chars().next().unwrap();
        out.push(ch);
        i += ch.len_utf8();
    }
    truncate(&out, 120).to_string()
}

pub fn compare_outcomes(oracle: &ExecRes, hsc: &ExecRes, do_run: bool) -> Option<(&'static str, String)> {
    if oracle.compile_to {
        return None;
    }
    if hsc.compile_to {
        return Some(("compile_timeout", hsc.compile_err.clone()));
    }
    if let Some(rc) = hsc.compile_rc {
        if rc != 0 && rc != 1 {
            return Some((
                "hsc_crash",
                format!("exit={rc}: {}", truncate(&hsc.compile_err, 400)),
            ));
        }
    }
    if hsc.compile_err.contains("Core lint") || hsc.stderr.contains("Core lint") {
        let src = if hsc.compile_err.contains("Core lint") {
            &hsc.compile_err
        } else {
            &hsc.stderr
        };
        return Some(("core_lint", truncate(src, 400).to_string()));
    }
    if hsc.compile_err.contains("panicked at") || hsc.stderr.contains("panicked at") {
        let src = if hsc.compile_err.contains("panicked at") {
            &hsc.compile_err
        } else {
            &hsc.stderr
        };
        return Some(("hsc_panic", truncate(src, 400).to_string()));
    }

    if oracle.compile_ok != hsc.compile_ok {
        return if oracle.compile_ok {
            Some(("false_reject", truncate(&hsc.compile_err, 400).to_string()))
        } else {
            Some((
                "false_accept",
                format!("ghc rejected: {}", truncate(&oracle.compile_err, 400)),
            ))
        };
    }

    if !oracle.compile_ok || !do_run {
        return None;
    }

    if oracle.run_to {
        return None;
    }
    if hsc.run_to {
        return Some((
            "run_timeout",
            format!("run timed out (ghc rc={:?})", oracle.run_rc),
        ));
    }
    if oracle.run_rc != hsc.run_rc {
        return Some((
            "exit_mismatch",
            format!(
                "ghc={:?} vs hsc={:?}; hsc stderr={}",
                oracle.run_rc,
                hsc.run_rc,
                truncate(&hsc.stderr, 250)
            ),
        ));
    }
    if oracle.stdout != hsc.stdout {
        return Some(("stdout_mismatch", first_diff_line(&oracle.stdout, &hsc.stdout)));
    }
    if oracle.stderr != hsc.stderr {
        return Some(("stderr_mismatch", first_diff_line(&oracle.stderr, &hsc.stderr)));
    }
    None
}

fn eval_single_run(cfg: &Config, tc: &TypedCase) -> (Option<Failure>, usize) {
    let src = render_typed_batch(std::slice::from_ref(tc), cfg.seed);
    let Ok(work) = TempDir::new(&cfg.tmp_root, &format!("hsfuzz_r{}", tc.case_id)) else {
        return (None, 0);
    };
    let src_path = work.path.join("Main.hs");
    if fs::write(&src_path, &src).is_err() {
        return (None, 0);
    }

    let oracle = compile_ghc(cfg, &src_path, &work.path, &[], &[], true);
    let oracle_reject = usize::from(!oracle.compile_ok && !oracle.compile_to);
    let mut diffs: BTreeMap<String, (&'static str, String)> = BTreeMap::new();
    let mut last_hsc_err = String::new();

    for &m in &cfg.hsc_modes {
        let hres = compile_hsc(cfg, Some(m), &src_path, &work.path, &[], &[], true);
        if let Some((kind, detail)) = compare_outcomes(&oracle, &hres, true) {
            last_hsc_err = truncate(&hres.compile_err, 400).to_string();
            diffs.insert(m.name().to_string(), (kind, detail));
        }
    }

    if let Some(&(kind, ref detail)) = diffs.values().next() {
        let fl = Failure {
            case_id: tc.case_id,
            mode_group: "run",
            category: "typed",
            kind,
            sig: normalize_sig(detail),
            diffs,
            oracle_err: truncate(&oracle.compile_err, 400).to_string(),
            hsc_err: last_hsc_err,
            src,
        };
        (Some(fl), oracle_reject)
    } else {
        (None, oracle_reject)
    }
}

fn parse_case_tags(stdout: &str) -> BTreeMap<u64, &str> {
    let mut map = BTreeMap::new();
    for line in stdout.lines() {
        if let Some(rest) = line.strip_prefix('C') {
            if let Some((k, v)) = rest.split_once(':') {
                if let Ok(id) = k.parse::<u64>() {
                    map.insert(id, v);
                }
            }
        }
    }
    map
}

fn bisect_run_batch(cfg: &Config, cases: &[TypedCase]) -> (Vec<Failure>, usize) {
    if cases.len() == 1 {
        let (fl, orej) = eval_single_run(cfg, &cases[0]);
        return (fl.into_iter().collect(), orej);
    }
    let mid = cases.len() / 2;
    let mut found = Vec::new();
    let mut orej = 0;
    for half in [&cases[..mid], &cases[mid..]] {
        if half.is_empty() {
            continue;
        }
        if half.len() == 1 {
            let (fl, o) = eval_single_run(cfg, &half[0]);
            orej += o;
            if let Some(f) = fl {
                found.push(f);
            }
        } else {
            let sub = run_typed_batch_prebuilt(cfg, half);
            found.extend(sub.failures);
            orej += sub.oracle_rejects;
        }
    }
    (found, orej)
}

pub fn run_typed_batch_task(cfg: &Config, case_ids: &[u64]) -> TaskOutcome {
    let cases: Vec<TypedCase> = case_ids
        .iter()
        .map(|&id| gen_typed_case(cfg.seed, id))
        .collect();
    run_typed_batch_prebuilt(cfg, &cases)
}

fn run_typed_batch_prebuilt(cfg: &Config, cases: &[TypedCase]) -> TaskOutcome {
    if cases.len() == 1 {
        let (fl, orej) = eval_single_run(cfg, &cases[0]);
        return TaskOutcome {
            count: 1,
            failures: fl.into_iter().collect(),
            oracle_rejects: orej,
        };
    }

    let src = render_typed_batch(cases, cfg.seed);
    let mut suspect_ids: BTreeSet<u64> = BTreeSet::new();
    let mut need_bisect = false;

    {
        let Ok(work) = TempDir::new(&cfg.tmp_root, &format!("hsfuzz_b{}", cases[0].case_id)) else {
            return TaskOutcome {
                count: cases.len(),
                failures: Vec::new(),
                oracle_rejects: 0,
            };
        };
        let src_path = work.path.join("Main.hs");
        if fs::write(&src_path, &src).is_err() {
            return TaskOutcome {
                count: cases.len(),
                failures: Vec::new(),
                oracle_rejects: 0,
            };
        }

        let oracle = compile_ghc(cfg, &src_path, &work.path, &[], &[], true);
        if oracle.compile_to || oracle.run_to || !oracle.compile_ok {
            need_bisect = true;
        } else {
            for &m in &cfg.hsc_modes {
                let hres = compile_hsc(cfg, Some(m), &src_path, &work.path, &[], &[], true);
                let Some((kind, _)) = compare_outcomes(&oracle, &hres, true) else {
                    continue;
                };
                if kind == "stdout_mismatch" && oracle.compile_ok && hres.compile_ok {
                    let o_map = parse_case_tags(&oracle.stdout);
                    let h_map = parse_case_tags(&hres.stdout);
                    let mut matched_any = false;
                    for c in cases {
                        if o_map.get(&c.case_id) != h_map.get(&c.case_id) {
                            suspect_ids.insert(c.case_id);
                            matched_any = true;
                        }
                    }
                    if !matched_any {
                        need_bisect = true;
                    }
                } else {
                    need_bisect = true;
                }
            }
        }
    }

    if !need_bisect && suspect_ids.is_empty() {
        return TaskOutcome {
            count: cases.len(),
            failures: Vec::new(),
            oracle_rejects: 0,
        };
    }

    if need_bisect {
        let (failures, orej) = bisect_run_batch(cfg, cases);
        TaskOutcome {
            count: cases.len(),
            failures,
            oracle_rejects: orej,
        }
    } else {
        let mut failures = Vec::new();
        let mut orej = 0;
        for c in cases {
            if suspect_ids.contains(&c.case_id) {
                let (fl, o) = eval_single_run(cfg, c);
                orej += o;
                if let Some(f) = fl {
                    failures.push(f);
                }
            }
        }
        TaskOutcome {
            count: cases.len(),
            failures,
            oracle_rejects: orej,
        }
    }
}

pub fn run_compile_case_task(cfg: &Config, case_id: u64) -> TaskOutcome {
    let (cat, src) = gen_compile_case(cfg.seed, case_id);
    let Ok(work) = TempDir::new(&cfg.tmp_root, &format!("hsfuzz_c{case_id}")) else {
        return TaskOutcome {
            count: 1,
            failures: Vec::new(),
            oracle_rejects: 0,
        };
    };
    let src_path = work.path.join("Main.hs");
    if fs::write(&src_path, &src).is_err() {
        return TaskOutcome {
            count: 1,
            failures: Vec::new(),
            oracle_rejects: 0,
        };
    }

    let warn_flags: &[&str] = if cfg.check_warnings {
        &[
            "-Wunused-binds",
            "-Wunused-local-binds",
            "-Wincomplete-patterns",
            "-Woverlapping-patterns",
            "-Werror",
        ]
    } else {
        &[]
    };

    let oracle = compile_ghc(cfg, &src_path, &work.path, warn_flags, &[], false);
    let hres = compile_hsc(cfg, None, &src_path, &work.path, warn_flags, &[], false);

    if let Some((kind, detail)) = compare_outcomes(&oracle, &hres, false) {
        let mut diffs = BTreeMap::new();
        diffs.insert("fno-code".to_string(), (kind, detail.clone()));
        let fl = Failure {
            case_id,
            mode_group: "compile",
            category: cat,
            kind,
            sig: normalize_sig(&detail),
            diffs,
            oracle_err: truncate(&oracle.compile_err, 400).to_string(),
            hsc_err: truncate(&hres.compile_err, 400).to_string(),
            src,
        };
        TaskOutcome {
            count: 1,
            failures: vec![fl],
            oracle_rejects: 0,
        }
    } else {
        TaskOutcome {
            count: 1,
            failures: Vec::new(),
            oracle_rejects: 0,
        }
    }
}

pub fn run_realworld_case_task(cfg: &Config, case_id: u64) -> TaskOutcome {
    let spec = gen_realworld_case(cfg.seed, case_id);
    let Ok(work) = TempDir::new(&cfg.tmp_root, &format!("hsfuzz_rw{case_id}")) else {
        return TaskOutcome {
            count: 1,
            failures: Vec::new(),
            oracle_rejects: 0,
        };
    };
    for (rel_path, content) in &spec.files {
        let full = work.path.join(rel_path);
        if let Some(parent) = full.parent() {
            let _ = fs::create_dir_all(parent);
        }
        if fs::write(&full, content).is_err() {
            return TaskOutcome {
                count: 1,
                failures: Vec::new(),
                oracle_rejects: 0,
            };
        }
    }

    let main_path = work.path.join(&spec.main_file);
    let mut owned_flags: Vec<String> = Vec::new();
    if spec.files.len() > 1 {
        owned_flags.push("--make".into());
        owned_flags.push(format!("-i{}", work.path.display()));
    }
    owned_flags.extend(spec.extra_flags.iter().cloned());
    let flag_refs: Vec<&str> = owned_flags.iter().map(String::as_str).collect();
    let run_arg_refs: Vec<&str> = spec.run_args.iter().map(String::as_str).collect();

    let oracle = compile_ghc(cfg, &main_path, &work.path, &flag_refs, &run_arg_refs, true);
    let oracle_reject = usize::from(!oracle.compile_ok && !oracle.compile_to);
    let mut diffs: BTreeMap<String, (&'static str, String)> = BTreeMap::new();
    let mut last_hsc_err = String::new();

    for &m in &cfg.hsc_modes {
        let hres = compile_hsc(
            cfg,
            Some(m),
            &main_path,
            &work.path,
            &flag_refs,
            &run_arg_refs,
            true,
        );
        if let Some((kind, detail)) = compare_outcomes(&oracle, &hres, true) {
            last_hsc_err = truncate(&hres.compile_err, 400).to_string();
            diffs.insert(m.name().to_string(), (kind, detail));
        }
    }

    if let Some(&(kind, ref detail)) = diffs.values().next() {
        let fl = Failure {
            case_id,
            mode_group: "realworld",
            category: spec.category,
            kind,
            sig: normalize_sig(detail),
            diffs,
            oracle_err: truncate(&oracle.compile_err, 400).to_string(),
            hsc_err: last_hsc_err,
            src: spec.render_combined(),
        };
        TaskOutcome {
            count: 1,
            failures: vec![fl],
            oracle_rejects: oracle_reject,
        }
    } else {
        TaskOutcome {
            count: 1,
            failures: Vec::new(),
            oracle_rejects: oracle_reject,
        }
    }
}

pub fn json_escape(s: &str) -> String {
    let mut out = String::with_capacity(s.len() + 2);
    out.push('"');
    for ch in s.chars() {
        match ch {
            '"' => out.push_str("\\\""),
            '\\' => out.push_str("\\\\"),
            '\n' => out.push_str("\\n"),
            '\r' => out.push_str("\\r"),
            '\t' => out.push_str("\\t"),
            c if (c as u32) < 0x20 => {
                let _ = write!(out, "\\u{:04x}", c as u32);
            }
            c => out.push(c),
        }
    }
    out.push('"');
    out
}

pub fn save_failure(out_dir: &Path, seed: u64, fl: &Failure) -> std::io::Result<()> {
    let tag = format!("{}_{:06}_{}", fl.mode_group, fl.case_id, fl.kind);
    let hs_path = out_dir.join(format!("{tag}.hs"));
    let js_path = out_dir.join(format!("{tag}.json"));
    let replay = format!(
        "-- Replay: hsfuzz --mode {} --seed {} --emit {}\n",
        fl.mode_group, seed, fl.case_id
    );
    fs::write(&hs_path, format!("{replay}{}", fl.src))?;

    let mut js = String::new();
    let _ = writeln!(js, "{{");
    let _ = writeln!(js, "  \"case_id\": {},", fl.case_id);
    let _ = writeln!(js, "  \"mode_group\": {},", json_escape(fl.mode_group));
    let _ = writeln!(js, "  \"category\": {},", json_escape(fl.category));
    let _ = writeln!(js, "  \"kind\": {},", json_escape(fl.kind));
    let _ = writeln!(js, "  \"sig\": {},", json_escape(&fl.sig));
    let _ = writeln!(js, "  \"diffs\": {{");
    for (idx, (m, (k, d))) in fl.diffs.iter().enumerate() {
        let comma = if idx + 1 < fl.diffs.len() { "," } else { "" };
        let _ = writeln!(
            js,
            "    {}: {{ \"kind\": {}, \"detail\": {} }}{comma}",
            json_escape(m),
            json_escape(k),
            json_escape(d)
        );
    }
    let _ = writeln!(js, "  }},");
    let _ = writeln!(js, "  \"oracle_err\": {},", json_escape(&fl.oracle_err));
    let _ = writeln!(js, "  \"hsc_err\": {}", json_escape(&fl.hsc_err));
    let _ = writeln!(js, "}}");
    fs::write(&js_path, js)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn normalize_sig_prefers_error_and_strips_paths() {
        let raw = "/dev/shm/hsfuzz_c57_123/Main.hs:1:14: warning: [GHC-98887]\n\
                   /dev/shm/hsfuzz_c57_123/Main.hs:4:1: error: [GHC-44360] unsafe import fn_57_2";
        assert_eq!(
            normalize_sig(raw),
            "Main.hs:L:C: error: [GHC-44360] unsafe import fn_N_N"
        );
        let multi = "/dev/shm/hsfuzz_rw9_88/LibA.hs:12:5: error: type mismatch in step_99";
        assert_eq!(
            normalize_sig(multi),
            "LibA.hs:L:C: error: type mismatch in step_N"
        );
        let boot = "/dev/shm/hsfuzz_rw12_4/MutA.hs-boot:4:1: error: mismatch in evalA_7";
        assert_eq!(
            normalize_sig(boot),
            "MutA.hs-boot:L:C: error: mismatch in evalA_N"
        );
    }

    #[test]
    fn parse_case_tags_extracts_ids() {
        let m = parse_case_tags("C0:OK:1\nC42:EXC\nnoise\n");
        assert_eq!(m.get(&0), Some(&"OK:1"));
        assert_eq!(m.get(&42), Some(&"EXC"));
        assert_eq!(m.len(), 2);
    }
}
