//! End-to-end: `church build` on a `tests: True` project whose doctest suite needs the GHC API
//! warns, skips that suite only, builds the library and exits 0. Needs a built `hsc` (next to
//! the `church` binary, or `HSC_BIN`) and its libdir (`HSC_LIBDIR`, or `<repo>/libs`); skips
//! itself when they are missing.

use std::path::PathBuf;
use std::process::Command;

fn hsc_bin() -> Option<PathBuf> {
    if let Some(p) = std::env::var_os("HSC_BIN") {
        return Some(PathBuf::from(p));
    }
    let p = PathBuf::from(env!("CARGO_BIN_EXE_church")).with_file_name("hsc");
    p.exists().then_some(p)
}

fn hsc_libdir() -> Option<PathBuf> {
    if let Some(p) = std::env::var_os("HSC_LIBDIR") {
        return Some(PathBuf::from(p));
    }
    let p = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../libs");
    p.join("package.conf.d").exists().then_some(p)
}

#[test]
fn build_skips_project_enabled_test_suite_that_needs_ghc_api() {
    let (Some(hsc), Some(libdir)) = (hsc_bin(), hsc_libdir()) else {
        eprintln!("skipping: no built hsc / libdir");
        return;
    };
    let tmp = std::env::temp_dir().join(format!("church-ghc-api-cli-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&tmp);
    let proj = tmp.join("proj");
    std::fs::create_dir_all(proj.join("src")).unwrap();
    std::fs::create_dir_all(proj.join("test")).unwrap();
    std::fs::write(proj.join("cabal.project"), "packages: .\ntests: True\n").unwrap();
    std::fs::write(
        proj.join("mylib.cabal"),
        "cabal-version: 3.0\nname: mylib\nversion: 1.0.0\nbuild-type: Simple\n\
         library\n  exposed-modules: MyLib\n  hs-source-dirs: src\n  build-depends: base\n  default-language: Haskell2010\n\
         test-suite doctests\n  type: exitcode-stdio-1.0\n  main-is: Doctests.hs\n  hs-source-dirs: test\n  build-depends: base, mylib, ghc\n  default-language: Haskell2010\n\
         test-suite unit\n  type: exitcode-stdio-1.0\n  main-is: Unit.hs\n  hs-source-dirs: test\n  build-depends: base, mylib\n  default-language: Haskell2010\n",
    )
    .unwrap();
    std::fs::write(proj.join("src/MyLib.hs"), "module MyLib (answer) where\n\nanswer :: Int\nanswer = 42\n").unwrap();
    std::fs::write(proj.join("test/Doctests.hs"), "main :: IO ()\nmain = pure ()\n").unwrap();
    std::fs::write(
        proj.join("test/Unit.hs"),
        "import MyLib (answer)\n\nmain :: IO ()\nmain = if answer == 42 then pure () else error \"bad\"\n",
    )
    .unwrap();

    let out = Command::new(env!("CARGO_BIN_EXE_church"))
        .arg("build")
        .current_dir(&proj)
        .env("HOME", tmp.join("home"))
        .env("HSC_BIN", &hsc)
        .env("HSC_LIBDIR", &libdir)
        .env("RUST_MIN_STACK", "268435456")
        .env_remove("HSC_CABAL_DIR")
        .output()
        .unwrap();
    let stderr = String::from_utf8_lossy(&out.stderr);
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert!(out.status.success(), "church build failed\nstdout:\n{stdout}\nstderr:\n{stderr}");
    assert!(
        stderr.contains("Warning: skipping mylib:test:doctests") && stderr.contains("GHC API"),
        "missing warning\nstderr:\n{stderr}"
    );
    assert!(!stderr.contains("skipping mylib:test:unit"), "unit suite skipped\n{stderr}");
    let all = format!("{stdout}{stderr}");
    assert!(all.contains("Building library for mylib-1.0.0"), "library not built\n{all}");
    assert!(all.contains("Building test suite 'unit' for mylib-1.0.0"), "unit suite not built\n{all}");
    assert!(!all.contains("'doctests'"), "doctests suite was built\n{all}");

    let _ = std::fs::remove_dir_all(&tmp);
}
