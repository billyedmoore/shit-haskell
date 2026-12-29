use std::env;
use std::fs;
use std::io::Read;
use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};

fn main() {
    // Programs' C code (loaded as a shared library by interpreted programs, which run in a copy of
    // this binary) calls foreign exports through the runtime's `hsc_fexport_call`.
    println!("cargo:rustc-link-arg-bin=hsc=-Wl,-u,hsc_fexport_call");
    println!("cargo:rustc-link-arg-bin=hsc=-Wl,--export-dynamic-symbol=hsc_fexport_call");

    build_embedded_rts();
}

/// Builds `crates/hsc-rts` as a `staticlib` via a nested `cargo rustc` into an isolated
/// `--target-dir` under `OUT_DIR` (avoiding the outer Cargo lock), then exposes the archive path
/// and its content hash to `hsc` via `HSC_RTS_ARCHIVE` / `HSC_RTS_HASH` for `include_bytes!`.
fn build_embedded_rts() {
    let manifest_dir = PathBuf::from(env::var_os("CARGO_MANIFEST_DIR").expect("CARGO_MANIFEST_DIR"));
    let workspace_root = manifest_dir.join("../..");
    let workspace_manifest = workspace_root.join("Cargo.toml");
    let rts_dir = manifest_dir.join("../hsc-rts");
    let out_dir = PathBuf::from(env::var_os("OUT_DIR").expect("OUT_DIR"));

    println!("cargo:rerun-if-changed=build.rs");
    println!("cargo:rerun-if-changed={}", workspace_manifest.display());
    println!("cargo:rerun-if-changed={}", rts_dir.join("Cargo.toml").display());
    emit_rerun_tree(&rts_dir.join("src"));
    println!("cargo:rerun-if-env-changed=CARGO_ENCODED_RUSTFLAGS");
    println!("cargo:rerun-if-env-changed=RUSTFLAGS");

    // Cargo sets `PROFILE` to "release" for profiles inheriting from release (including `--profile fast`)
    // and "debug" for profiles inheriting from dev/test.
    let profile_dir = match env::var("PROFILE").as_deref() {
        Ok("release") => "release",
        _ => "debug",
    };
    let cargo_profile = if profile_dir == "release" { "release" } else { "dev" };

    let target = env::var("TARGET").expect("TARGET");
    let host = env::var("HOST").expect("HOST");
    let cross = target != host;
    let rts_target_dir = out_dir.join("rts-target");

    let cargo = env::var_os("CARGO").unwrap_or_else(|| "cargo".into());
    let mut cmd = Command::new(&cargo);
    cmd.args(["rustc", "--manifest-path"])
        .arg(&workspace_manifest)
        .args([
            "--package",
            "hsc-rts",
            "--lib",
            "--crate-type",
            "staticlib",
            "--offline",
            "--profile",
            cargo_profile,
            "--target-dir",
        ])
        .arg(&rts_target_dir);
    if cross {
        cmd.args(["--target", &target]);
    }

    // Isolate the nested Cargo invocation:
    // - remove jobserver variables so `cargo build -j 1` cannot deadlock;
    // - remove target/dir overrides so `--target-dir` and `cross` control output layout;
    // - remove workspace wrappers (e.g. `clippy-driver`) so `cargo clippy` still produces a `.a`;
    // - drop empty `CARGO_ENCODED_RUSTFLAGS` (Cargo always sets it in build scripts) so it does
    //   not override `.cargo/config.toml` rustflags.
    cmd.env_remove("CARGO_MAKEFLAGS")
        .env_remove("MAKEFLAGS")
        .env_remove("CARGO_TARGET_DIR")
        .env_remove("CARGO_BUILD_TARGET")
        .env_remove("RUSTC_WORKSPACE_WRAPPER");
    if env::var_os("CARGO_ENCODED_RUSTFLAGS").is_some_and(|v| v.is_empty()) {
        cmd.env_remove("CARGO_ENCODED_RUSTFLAGS");
    }

    // Keep stdout clean for Cargo `cargo:` directives; diagnostics go to stderr.
    cmd.stdout(Stdio::null());

    let status = cmd
        .status()
        .unwrap_or_else(|e| panic!("failed to run nested cargo for hsc-rts ({cmd:?}): {e}"));
    assert!(status.success(), "building embedded hsc-rts staticlib failed ({status}): {cmd:?}");

    let archive_name = if env::var("CARGO_CFG_TARGET_ENV").as_deref() == Ok("msvc") {
        "hsc_rts.lib"
    } else {
        "libhsc_rts.a"
    };
    let mut built_archive = rts_target_dir;
    if cross {
        built_archive = built_archive.join(&target);
    }
    built_archive = built_archive.join(profile_dir).join(archive_name);
    assert!(
        built_archive.is_file(),
        "nested cargo succeeded but expected runtime archive is missing: {}",
        built_archive.display()
    );

    // Stage a copy in `OUT_DIR` (leaving Cargo's own `rts-target` artifact untouched) and
    // best-effort strip `.debug_*` sections on native Unix builds to shrink the embedded payload
    // and speed up linking while keeping all symbols and the archive symbol index intact.
    let staged_archive = out_dir.join(archive_name);
    fs::copy(&built_archive, &staged_archive).unwrap_or_else(|e| {
        panic!("failed to copy {} to {}: {e}", built_archive.display(), staged_archive.display())
    });
    if !cross && cfg!(unix) {
        let stripped = Command::new("strip")
            .arg("-S")
            .arg(&staged_archive)
            .stdout(Stdio::null())
            .stderr(Stdio::null())
            .status()
            .is_ok_and(|s| s.success());
        if !stripped {
            fs::copy(&built_archive, &staged_archive).unwrap_or_else(|e| {
                panic!(
                    "failed to restore {} after strip failure: {e}",
                    staged_archive.display()
                )
            });
        }
    }

    let hash = fnv1a_128_file(&staged_archive);
    println!("cargo:rustc-env=HSC_RTS_ARCHIVE={}", staged_archive.display());
    println!("cargo:rustc-env=HSC_RTS_HASH={hash:032x}");
}

fn emit_rerun_tree(dir: &Path) {
    println!("cargo:rerun-if-changed={}", dir.display());
    let mut entries: Vec<PathBuf> = fs::read_dir(dir)
        .unwrap_or_else(|e| panic!("failed to read {}: {e}", dir.display()))
        .map(|entry| entry.expect("read_dir entry").path())
        .collect();
    entries.sort();
    for path in entries {
        if path.is_dir() {
            emit_rerun_tree(&path);
        } else {
            println!("cargo:rerun-if-changed={}", path.display());
        }
    }
}

fn fnv1a_128_file(path: &Path) -> u128 {
    let mut f = fs::File::open(path)
        .unwrap_or_else(|e| panic!("failed to open {} for hashing: {e}", path.display()));
    let mut hash: u128 = 0x6c62_272e_07bb_0142_62b8_2175_6295_c58d;
    let mut buf = [0u8; 64 * 1024];
    loop {
        let n = f
            .read(&mut buf)
            .unwrap_or_else(|e| panic!("failed to read {} for hashing: {e}", path.display()));
        if n == 0 {
            break;
        }
        for &b in &buf[..n] {
            hash ^= u128::from(b);
            hash = hash.wrapping_mul(0x0000_0000_0100_0000_0000_0000_0000_013b);
        }
    }
    hash
}

