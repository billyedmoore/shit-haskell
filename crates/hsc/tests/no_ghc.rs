//! Regression tests for Issue #10: `hsc`, `hsc-pkg`, `hsc-hsc2hs`, and the executables `hsc`
//! builds never read host GHC files or invoke `ghc`/`ghc-pkg`/`runghc`/`hsc2hs`/`ghcup` (only
//! system `gcc`/`as`/`ld`/`ar`/`nm` remain).

use std::ffi::OsString;
use std::fs;
use std::os::unix::fs::symlink;
use std::path::{Path, PathBuf};
use std::process::Command;
use std::sync::atomic::{AtomicUsize, Ordering};

/// The compiler, with its runtime beside it (`cargo test` alone does not put it there).
fn hsc() -> &'static Path {
    &hsc_testkit::toolchain().hsc
}

fn hsc_pkg() -> &'static Path {
    &hsc_testkit::toolchain().hsc_pkg
}

fn hsc2hs() -> &'static Path {
    &hsc_testkit::toolchain().hsc2hs
}

const GHC_TOOL_NAMES: &[&str] = &[
    "ghc", "ghc-pkg", "ghci", "runghc", "runhaskell", "hsc2hs", "ghcup", "haddock", "hp2ps", "hpc",
];
const GHC_TOOL_PREFIXES: &[&str] = &[
    "ghc-", "ghc-pkg-", "ghci-", "runghc-", "runhaskell-", "hsc2hs-", "haddock-",
];
const SYSTEM_TOOL_NAMES: &[&str] = &["gcc", "as", "ld", "ar", "nm", "sh"];

struct TempDir(PathBuf);

impl TempDir {
    fn new(label: &str) -> Self {
        static NEXT: AtomicUsize = AtomicUsize::new(0);
        let n = NEXT.fetch_add(1, Ordering::Relaxed);
        let dir = std::env::temp_dir().join(format!("hsc-no-ghc-{label}-{}-{n}", std::process::id()));
        let _ = fs::remove_dir_all(&dir);
        fs::create_dir_all(&dir).expect("create temp dir");
        TempDir(dir)
    }

    fn path(&self) -> &Path {
        &self.0
    }
}

impl Drop for TempDir {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

fn repo_root() -> PathBuf {
    fs::canonicalize(Path::new(env!("CARGO_MANIFEST_DIR")).join("../..")).expect("repo root")
}

fn is_ghc_tool(name: &str) -> bool {
    GHC_TOOL_NAMES.contains(&name) || GHC_TOOL_PREFIXES.iter().any(|p| name.starts_with(p))
}

fn dir_has_ghc_tools(dir: &Path) -> bool {
    let path_mentions_ghc = dir.components().any(|c| {
        let s = c.as_os_str().to_string_lossy().to_ascii_lowercase();
        s.contains("ghcup") || s == "ghc" || s.starts_with("ghc-")
    });
    if path_mentions_ghc {
        return true;
    }
    let Ok(rd) = fs::read_dir(dir) else { return false };
    rd.flatten().any(|e| e.file_name().to_str().is_some_and(is_ghc_tool))
}

fn dir_has_system_tools(dir: &Path) -> bool {
    SYSTEM_TOOL_NAMES.iter().any(|t| dir.join(t).exists())
}

/// Builds a PATH with every GHC/ghcup tool removed while retaining system toolchain binaries
/// (`gcc`, `as`, `ld`, `ar`, `nm`, `sh`).
fn sanitized_path(work: &Path) -> OsString {
    let raw = std::env::var_os("PATH").unwrap_or_default();
    let mut kept = Vec::new();
    let mut idx = 0usize;
    for dir in std::env::split_paths(&raw) {
        if !dir.is_dir() {
            continue;
        }
        if !dir_has_ghc_tools(&dir) {
            kept.push(dir);
            continue;
        }
        if !dir_has_system_tools(&dir) {
            continue;
        }
        let shadow = work.join(format!("clean-bin-{idx}"));
        idx += 1;
        fs::create_dir_all(&shadow).expect("create clean bin dir");
        for entry in fs::read_dir(&dir).expect("read PATH dir").flatten() {
            let name = entry.file_name();
            if name.to_str().is_some_and(is_ghc_tool) {
                continue;
            }
            let _ = symlink(entry.path(), shadow.join(&name));
        }
        kept.push(shadow);
    }
    for dir in &kept {
        for tool in GHC_TOOL_NAMES {
            assert!(
                !dir.join(tool).exists(),
                "GHC tool `{tool}` must not exist in sanitized PATH entry {}",
                dir.display()
            );
        }
    }
    assert!(
        kept.iter().any(|d| d.join("gcc").exists()),
        "sanitized PATH must still contain system `gcc`: {kept:?}"
    );
    std::env::join_paths(&kept).expect("join sanitized PATH")
}

fn cmd_without_ghc(program: impl AsRef<Path>, path: &OsString) -> Command {
    let mut cmd = Command::new(program.as_ref());
    cmd.env("PATH", path)
        .env("GHC_PACKAGE_PATH", "/nonexistent/host-ghc/package.conf.d")
        .env_remove("GHC_ENVIRONMENT")
        .env_remove("GHCRTS");
    cmd
}

#[test]
fn info_and_pkg_db_have_no_ghc_paths() {
    let tmp = TempDir::new("info");
    let path = sanitized_path(tmp.path());
    let expected_libs = repo_root().join("libs");
    let expected_db = expected_libs.join("package.conf.d");

    let libdir = cmd_without_ghc(hsc(), &path).arg("--print-libdir").output().expect("hsc --print-libdir");
    assert!(libdir.status.success(), "stderr: {}", String::from_utf8_lossy(&libdir.stderr));
    assert_eq!(PathBuf::from(String::from_utf8_lossy(&libdir.stdout).trim()), expected_libs);

    let db = cmd_without_ghc(hsc(), &path).arg("--print-global-package-db").output().expect("hsc --print-global-package-db");
    assert!(db.status.success(), "stderr: {}", String::from_utf8_lossy(&db.stderr));
    assert_eq!(PathBuf::from(String::from_utf8_lossy(&db.stdout).trim()), expected_db);

    let info = cmd_without_ghc(hsc(), &path).arg("--info").output().expect("hsc --info");
    assert!(info.status.success(), "stderr: {}", String::from_utf8_lossy(&info.stderr));
    let info_text = String::from_utf8_lossy(&info.stdout);
    assert!(!info_text.to_ascii_lowercase().contains("ghcup"), "--info mentioned ghcup:\n{info_text}");
    assert!(info_text.contains(&expected_libs.display().to_string()), "--info missing LibDir");
    assert!(info_text.contains(&expected_db.display().to_string()), "--info missing Global Package DB");

    let list = cmd_without_ghc(hsc_pkg(), &path).arg("list").output().expect("hsc-pkg list");
    assert!(list.status.success(), "stderr: {}", String::from_utf8_lossy(&list.stderr));
    let list_text = String::from_utf8_lossy(&list.stdout);
    assert!(list_text.contains("base-4.21.0.0"), "missing base in hsc-pkg list:\n{list_text}");
    assert!(list_text.contains("containers-0.7"), "missing containers in hsc-pkg list:\n{list_text}");
    assert!(list_text.contains("unix-2.8.6.0"), "missing unix in hsc-pkg list:\n{list_text}");
    assert!(!list_text.contains("/nonexistent/host-ghc"), "hsc-pkg read GHC_PACKAGE_PATH");
}

#[test]
fn install_ghc_shims_points_only_to_hsc_binaries() {
    let tmp = TempDir::new("shims");
    let path = sanitized_path(tmp.path());
    let shims = tmp.path().join("shims");

    let st = cmd_without_ghc(hsc(), &path)
        .args(["--install-ghc-shims", &shims.display().to_string()])
        .output()
        .expect("hsc --install-ghc-shims");
    assert!(st.status.success(), "stderr: {}", String::from_utf8_lossy(&st.stderr));

    let hsc_bin = fs::canonicalize(hsc()).expect("canonical hsc");
    let pkg_bin = fs::canonicalize(hsc_pkg()).expect("canonical hsc-pkg");
    let hsc2hs_bin = fs::canonicalize(hsc2hs()).expect("canonical hsc-hsc2hs");
    for (name, expected) in [
        ("ghc", &hsc_bin),
        ("ghc-pkg", &pkg_bin),
        ("hsc2hs", &hsc2hs_bin),
        ("runghc", &hsc_bin),
        ("runhaskell", &hsc_bin),
    ] {
        let target = fs::canonicalize(shims.join(name)).expect(name);
        assert_eq!(&target, expected, "shim `{name}` resolved to unexpected target");
    }

    for (shim, arg) in [("ghc", "--numeric-version"), ("ghc-pkg", "--version"), ("hsc2hs", "--version")] {
        let out = cmd_without_ghc(shims.join(shim), &path).arg(arg).output().expect(shim);
        assert!(out.status.success(), "{shim} {arg} failed: {}", String::from_utf8_lossy(&out.stderr));
    }
}

#[test]
fn hsc2hs_and_runghc_work_without_ghc() {
    let tmp = TempDir::new("tools");
    let path = sanitized_path(tmp.path());

    // hsc-hsc2hs translates a .hsc file using hsc's bundled libs/include/HsFFI.h and system gcc.
    let hsc_file = tmp.path().join("Probe.hsc");
    let hs_out = tmp.path().join("Probe.hs");
    fs::write(
        &hsc_file,
        "module Probe where\n#include <HsFFI.h>\nhsIntSize :: Int\nhsIntSize = #size HsInt\n",
    )
    .expect("write Probe.hsc");
    let out = cmd_without_ghc(hsc2hs(), &path)
        .args([hsc_file.to_str().unwrap(), "-o", hs_out.to_str().unwrap()])
        .output()
        .expect("hsc-hsc2hs");
    assert!(out.status.success(), "hsc-hsc2hs failed: {}", String::from_utf8_lossy(&out.stderr));
    let generated = fs::read_to_string(&hs_out).expect("read Probe.hs");
    assert!(generated.contains("hsIntSize = 8"), "unexpected hsc2hs output:\n{generated}");

    // hsc --runghc -e works without GHC.
    let eval = cmd_without_ghc(hsc(), &path)
        .args(["--runghc", "-e", "sum [1..10 :: Int]"])
        .output()
        .expect("hsc --runghc -e");
    assert!(eval.status.success(), "runghc failed: {}", String::from_utf8_lossy(&eval.stderr));
    assert_eq!(String::from_utf8_lossy(&eval.stdout), "55\n");
}

fn run_case_both_backends(label: &str, src: &str, flags: &[&str]) {
    let tmp = TempDir::new(label);
    let path = sanitized_path(tmp.path());
    let root = repo_root();

    let mut outputs = Vec::new();
    for (mode, extra) in [("interp", &[][..]), ("native", &["--native"][..])] {
        let outdir = tmp.path().join(mode);
        let bin = outdir.join("prog");
        fs::create_dir_all(&outdir).expect("create case outdir");

        let build = cmd_without_ghc(hsc(), &path)
            .current_dir(&root)
            .args(extra)
            .args(flags)
            .arg("-outputdir")
            .arg(&outdir)
            .arg("-o")
            .arg(&bin)
            .arg(src)
            .output()
            .expect("run hsc");
        assert!(
            build.status.success(),
            "{src} ({mode}) failed to compile without GHC:\n{}",
            String::from_utf8_lossy(&build.stderr)
        );

        let run = cmd_without_ghc(&bin, &path)
            .current_dir(&outdir)
            .output()
            .expect("run compiled binary");
        assert!(
            run.status.success(),
            "{src} ({mode}) exited with {:?}:\nstderr: {}",
            run.status.code(),
            String::from_utf8_lossy(&run.stderr)
        );
        outputs.push((run.stdout, run.stderr));
    }
    assert_eq!(outputs[0], outputs[1], "{src}: interpreter and native output diverged");
}

#[test]
fn containers_runs_without_ghc_interp_and_native() {
    run_case_both_backends("containers", "tests/run/containers_basic.hs", &["-package", "containers"]);
}

#[test]
fn system_libs_run_without_ghc_interp_and_native() {
    run_case_both_backends(
        "syslibs",
        "tests/run/system_libs.hs",
        &["-package", "directory", "-package", "process", "-package", "time", "-package", "unix"],
    );
}

#[test]
fn template_haskell_runs_without_ghc_interp_and_native() {
    run_case_both_backends(
        "th",
        "tests/run/th_lift.hs",
        &["-package", "template-haskell", "-package", "bytestring", "-itests/run/_mods/th_lift"],
    );
}

#[test]
fn source_audit_no_ghc_invocations_or_host_paths() {
    let root = repo_root();

    // 1. No literal Command::new(...) in crates/hsc/src/ may invoke a GHC/ghcup tool.
    let allowed_tools = ["gcc", "as", "ar", "nm", "ld"];
    fn visit_rs(dir: &Path, allowed: &[&str]) {
        for entry in fs::read_dir(dir).expect("read src dir").flatten() {
            let p = entry.path();
            if p.is_dir() {
                visit_rs(&p, allowed);
                continue;
            }
            if p.extension().is_none_or(|e| e != "rs") {
                continue;
            }
            let text = fs::read_to_string(&p).expect("read rs file");
            for (lineno, line) in text.lines().enumerate() {
                let Some((_, after)) = line.split_once("Command::new(\"") else { continue };
                let Some((tool, _)) = after.split_once('"') else { continue };
                assert!(
                    allowed.contains(&tool),
                    "{}:{}: unexpected external command `{tool}` in hsc",
                    p.display(),
                    lineno + 1
                );
            }
        }
    }
    visit_rs(&root.join("crates/hsc/src"), &allowed_tools);

    // 2. No vendored package.conf.d entry may reference host paths or ghcup.
    let conf_dir = root.join("libs/package.conf.d");
    let mut conf_count = 0usize;
    for entry in fs::read_dir(&conf_dir).expect("read package.conf.d").flatten() {
        let p = entry.path();
        if p.extension().is_none_or(|e| e != "conf") {
            continue;
        }
        conf_count += 1;
        let text = fs::read_to_string(&p).expect("read conf file");
        for forbidden in ["/usr/", "/opt/", "/home/", "/root/", "ghcup"] {
            assert!(
                !text.contains(forbidden),
                "{}: contains forbidden host path `{forbidden}`",
                p.display()
            );
        }
    }
    assert!(conf_count > 0, "expected .conf files in {}", conf_dir.display());
}
