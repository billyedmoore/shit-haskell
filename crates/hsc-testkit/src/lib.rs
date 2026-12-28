//! An up-to-date hsc toolchain for the workspace's integration tests.
//!
//! hsc is used as a set of files in one directory: the `hsc`, `hsc-pkg` and `hsc-hsc2hs`
//! executables, and beside them the runtime archive `libhsc.a`, which `hsc --native` links every
//! program against. `cargo build -p hsc` produces that layout; `cargo test` does not. It builds
//! the executables of the package under test for its integration tests (`CARGO_BIN_EXE_*`), and
//! the library as their dependency, but Cargo copies a library out of `deps/` only when it was
//! asked for on the command line, so `libhsc.a` never reaches the executables' directory. And a
//! test in another package (church's) gets no hsc at all.
//!
//! [`toolchain`] supplies it. The first call in a test process runs `cargo build -p hsc` for the
//! profile and target the test was built with, so everything `cargo test` has already compiled is
//! reused (the cost is Cargo's freshness check and the archive's copy), and the files are built
//! from the sources being tested. The paths are the ones Cargo reports, not guessed. A failure
//! panics with Cargo's output: a test that needs the compiler never passes without running it.
//!
//! Stable Cargo cannot declare an executable or a static library of another package as a
//! dependency of a test (artifact dependencies, `-Z bindeps`, are unstable). Building it from the
//! test is the usual substitute.

use std::collections::BTreeMap;
use std::path::{Path, PathBuf};
use std::process::Command;
use std::sync::OnceLock;

/// The hsc toolchain, built from the workspace's sources.
#[derive(Debug)]
pub struct Toolchain {
    /// The compiler.
    pub hsc: PathBuf,
    /// The package database tool.
    pub hsc_pkg: PathBuf,
    /// The `hsc2hs` replacement.
    pub hsc2hs: PathBuf,
    /// The runtime archive, beside [`Toolchain::hsc`] where the compiler looks for it.
    pub runtime: PathBuf,
    /// The boot library directory (`libs/`, with its `package.conf.d`).
    pub libdir: PathBuf,
}

/// The toolchain, built (if out of date) on the first call in this process.
///
/// Panics, with the reason, if it cannot be built.
pub fn toolchain() -> &'static Toolchain {
    static TOOLCHAIN: OnceLock<Result<Toolchain, String>> = OnceLock::new();
    match TOOLCHAIN.get_or_init(build) {
        Ok(t) => t,
        Err(e) => panic!("cannot provide the hsc toolchain: {e}"),
    }
}

/// The workspace root.
pub fn workspace_root() -> &'static Path {
    static ROOT: OnceLock<PathBuf> = OnceLock::new();
    ROOT.get_or_init(|| {
        let dir = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
        dir.canonicalize().unwrap_or(dir)
    })
}

/// How the running test was built: the Cargo profile, and the target if it was given explicitly.
///
/// Read from the test executable's path, `<dir>/[<triple>/]<profile-dir>/deps/<test>-<hash>`.
/// The `dev` and `test` profiles share the directory `debug`; any other profile's directory is
/// its name (`release`, which `bench` shares, or a custom one).
fn test_build() -> Result<(String, Option<String>), String> {
    let exe = std::env::current_exe().map_err(|e| format!("cannot find the test executable: {e}"))?;
    let deps = exe.parent().filter(|d| d.file_name().is_some_and(|n| n == "deps"));
    let Some(profile_dir) = deps.and_then(Path::parent) else {
        return Err(format!("{} is not in a Cargo output directory (`.../deps/`)", exe.display()));
    };
    let name = |p: &Path| p.file_name().and_then(|n| n.to_str()).map(str::to_owned);
    let profile = match name(profile_dir) {
        Some(d) if d == "debug" => "dev".to_owned(),
        Some(d) => d,
        None => return Err(format!("cannot read the profile from {}", exe.display())),
    };
    let target = env!("HSC_TESTKIT_TARGET");
    let explicit = profile_dir.parent().and_then(name).is_some_and(|t| t == target);
    Ok((profile, explicit.then(|| target.to_owned())))
}

fn build() -> Result<Toolchain, String> {
    let (profile, target) = test_build()?;
    let root = workspace_root();
    let cargo = std::env::var_os("CARGO").unwrap_or_else(|| "cargo".into());
    let mut cmd = Command::new(&cargo);
    cmd.current_dir(root)
        .args(["build", "--package", "hsc", "--lib", "--bins", "--message-format=json-render-diagnostics"])
        .args(["--profile", &profile]);
    if let Some(t) = &target {
        cmd.args(["--target", t]);
    }
    let out = cmd.output().map_err(|e| format!("cannot run {}: {e}", Path::new(&cargo).display()))?;
    let stderr = String::from_utf8_lossy(&out.stderr);
    if !out.status.success() {
        return Err(format!("{cmd:?} failed ({}):\n{stderr}", out.status));
    }
    let artifacts = artifacts(&String::from_utf8_lossy(&out.stdout), &root.join("crates/hsc/Cargo.toml"))
        .map_err(|e| format!("{e}\n{cmd:?} printed:\n{stderr}"))?;
    let exe = |name: &str| {
        artifacts.executables.get(name).cloned().ok_or_else(|| format!("{cmd:?} reported no `{name}` executable"))
    };
    let hsc = exe("hsc")?;
    let runtime = artifacts.staticlib.ok_or_else(|| format!("{cmd:?} reported no static library"))?;
    if runtime.parent() != hsc.parent() {
        return Err(format!("the runtime {} is not beside {}, where hsc looks for it", runtime.display(), hsc.display()));
    }
    Ok(Toolchain { hsc_pkg: exe("hsc-pkg")?, hsc2hs: exe("hsc-hsc2hs")?, hsc, runtime, libdir: root.join("libs") })
}

/// What one `cargo build` of the hsc package produced.
#[derive(Debug, Default, PartialEq)]
struct Artifacts {
    /// Each executable, by target name.
    executables: BTreeMap<String, PathBuf>,
    /// The library's static archive.
    staticlib: Option<PathBuf>,
}

/// The artifacts of the package `manifest` in Cargo's JSON messages (`--message-format=json`).
fn artifacts(messages: &str, manifest: &Path) -> Result<Artifacts, String> {
    let is_manifest = |p: &str| {
        let p = Path::new(p);
        p == manifest || matches!((p.canonicalize(), manifest.canonicalize()), (Ok(a), Ok(b)) if a == b)
    };
    let mut found = Artifacts::default();
    for line in messages.lines().filter(|l| l.starts_with('{')) {
        let msg: serde_json::Value = serde_json::from_str(line).map_err(|e| format!("bad Cargo message {line:?}: {e}"))?;
        if msg["reason"] != "compiler-artifact" || !msg["manifest_path"].as_str().is_some_and(is_manifest) {
            continue;
        }
        let target = &msg["target"];
        let has_kind = |k: &str| target["kind"].as_array().is_some_and(|ks| ks.iter().any(|v| v == k));
        if has_kind("bin") {
            if let (Some(name), Some(exe)) = (target["name"].as_str(), msg["executable"].as_str()) {
                found.executables.insert(name.to_owned(), PathBuf::from(exe));
            }
        }
        if has_kind("staticlib") {
            let files = msg["filenames"].as_array().into_iter().flatten().filter_map(|f| f.as_str());
            found.staticlib = files.map(PathBuf::from).find(|f| f.extension().is_some_and(|e| e == "a"));
        }
    }
    Ok(found)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn artifacts_are_read_from_cargo_messages() {
        let messages = r#"{"reason":"compiler-artifact","package_id":"path+file:///w/crates/hsc#0.1.0","manifest_path":"/w/crates/hsc/Cargo.toml","target":{"kind":["custom-build"],"name":"build-script-build"},"filenames":["/w/target/debug/build/hsc-1/build-script-build"],"executable":null,"fresh":true}
{"reason":"compiler-artifact","package_id":"path+file:///w/crates/hsc#0.1.0","manifest_path":"/w/crates/hsc/Cargo.toml","target":{"kind":["rlib","staticlib"],"name":"hsc"},"filenames":["/w/target/debug/libhsc.rlib","/w/target/debug/libhsc.a"],"executable":null,"fresh":true}
{"reason":"compiler-artifact","package_id":"path+file:///w/crates/other#0.1.0","manifest_path":"/w/crates/other/Cargo.toml","target":{"kind":["bin"],"name":"hsc"},"filenames":["/w/target/debug/other"],"executable":"/w/target/debug/other","fresh":true}
{"reason":"compiler-artifact","package_id":"path+file:///w/crates/hsc#0.1.0","manifest_path":"/w/crates/hsc/Cargo.toml","target":{"kind":["bin"],"name":"hsc"},"filenames":["/w/target/debug/hsc"],"executable":"/w/target/debug/hsc","fresh":false}
{"reason":"build-finished","success":true}
"#;
        let found = artifacts(messages, Path::new("/w/crates/hsc/Cargo.toml")).unwrap();
        assert_eq!(found.executables, BTreeMap::from([("hsc".to_owned(), PathBuf::from("/w/target/debug/hsc"))]));
        assert_eq!(found.staticlib, Some(PathBuf::from("/w/target/debug/libhsc.a")));
    }

    #[test]
    fn toolchain_is_complete_and_runs() {
        let t = toolchain();
        for f in [&t.hsc, &t.hsc_pkg, &t.hsc2hs, &t.runtime] {
            assert!(f.is_file(), "{} is missing", f.display());
        }
        assert_eq!(t.runtime, t.hsc.with_file_name("libhsc.a"));
        assert!(t.libdir.join("package.conf.d").is_dir());
        let out = Command::new(&t.hsc).arg("--numeric-version").output().unwrap();
        assert!(out.status.success(), "{}", String::from_utf8_lossy(&out.stderr));
    }
}
