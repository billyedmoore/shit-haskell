//! Wave 3 integration tests covering:
//! - `.hs-boot` / `.lhs-boot` propagation next to preprocessed sources (`copy_sibling_boot_files`)
//!   and into installed library `import-dirs` (`install_library_boot_files`),
//! - `hsc2hs` C header mtime invalidation (`headers_are_fresh`),
//! - `type: detailed-0.9` test-suite harness codegen (`render_detailed_test_main` / `write_detailed_test_main`),
//! - `church repl` library closure filtering (excluding `tool_depends` & executables) and
//!   interactive/scriptable `ReplSession` command & codegen handling.

use church::build::codegen::{render_detailed_test_main, write_detailed_test_main};
use church::build::preproc::{copy_sibling_boot_files, headers_are_fresh};
use church::build::simple::install_library_boot_files;
use church::commands::repl::{main_library_closure, EvalMode, ReplAction, ReplSession};
use church::solver::plan::{InstallPlan, PlanUnit, UnitStyle};
use church::solver::provider::CompKey;
use church::syntax::cabal::BuildInfo;
use church::syntax::version::Version;
use std::collections::BTreeMap;
use std::path::PathBuf;
use std::time::Duration;

fn temp_dir(name: &str) -> PathBuf {
    let nanos = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .unwrap()
        .as_nanos();
    let dir = std::env::temp_dir().join(format!(
        "church-wave3-{name}-{}-{nanos}",
        std::process::id()
    ));
    std::fs::create_dir_all(&dir).unwrap();
    dir
}

#[test]
fn copy_sibling_boot_files_propagates_hs_boot_and_lhs_boot() {
    let root = temp_dir("boot-preproc");
    let src1 = root.join("src1");
    let src2 = root.join("src2");
    let preproc = root.join("preproc");
    std::fs::create_dir_all(src1.join("GHC")).unwrap();
    std::fs::create_dir_all(src2.join("Alt")).unwrap();
    std::fs::create_dir_all(&preproc).unwrap();

    std::fs::write(
        src1.join("GHC/Parser.hs-boot"),
        "module GHC.Parser where\ndata ParseState\n",
    )
    .unwrap();
    std::fs::write(
        src2.join("Alt/Lit.lhs-boot"),
        "> module Alt.Lit where\n> data Lit\n",
    )
    .unwrap();

    let dirs = vec![src1, src2];
    copy_sibling_boot_files(&dirs, &preproc, "GHC/Parser").unwrap();
    copy_sibling_boot_files(&dirs, &preproc, "Alt/Lit").unwrap();
    copy_sibling_boot_files(&dirs, &preproc, "No/Boot").unwrap();

    assert_eq!(
        std::fs::read_to_string(preproc.join("GHC/Parser.hs-boot")).unwrap(),
        "module GHC.Parser where\ndata ParseState\n"
    );
    assert_eq!(
        std::fs::read_to_string(preproc.join("Alt/Lit.lhs-boot")).unwrap(),
        "> module Alt.Lit where\n> data Lit\n"
    );
    assert!(!preproc.join("No/Boot.hs-boot").exists());

    let _ = std::fs::remove_dir_all(&root);
}

#[test]
fn install_library_boot_files_copies_from_preproc_and_source_dirs() {
    let root = temp_dir("boot-install");
    let src = root.join("src");
    let preproc = root.join("preproc");
    let lib_out = root.join("lib");
    std::fs::create_dir_all(src.join("Demo")).unwrap();
    std::fs::create_dir_all(preproc.join("GHC")).unwrap();
    std::fs::create_dir_all(&lib_out).unwrap();

    // Preprocessed boot file takes precedence over hs-source-dirs
    std::fs::write(
        preproc.join("GHC/Parser.hs-boot"),
        "module GHC.Parser where -- preproc\n",
    )
    .unwrap();
    std::fs::create_dir_all(src.join("GHC")).unwrap();
    std::fs::write(
        src.join("GHC/Parser.hs-boot"),
        "module GHC.Parser where -- orig\n",
    )
    .unwrap();
    std::fs::write(
        src.join("Demo/Node.hs-boot"),
        "module Demo.Node where\ndata Node\n",
    )
    .unwrap();

    let modules = vec![
        "GHC.Parser".to_string(),
        "Demo.Node".to_string(),
        "Demo.Plain".to_string(),
    ];
    let copied = install_library_boot_files(&[src], &preproc, &modules, &lib_out).unwrap();
    assert_eq!(copied, 2);
    assert_eq!(
        std::fs::read_to_string(lib_out.join("GHC/Parser.hs-boot")).unwrap(),
        "module GHC.Parser where -- preproc\n"
    );
    assert_eq!(
        std::fs::read_to_string(lib_out.join("Demo/Node.hs-boot")).unwrap(),
        "module Demo.Node where\ndata Node\n"
    );
    assert!(!lib_out.join("Demo/Plain.hs-boot").exists());

    let _ = std::fs::remove_dir_all(&root);
}

#[test]
fn hsc2hs_header_invalidation_detects_newer_headers() {
    let root = temp_dir("hsc-headers");
    let src = root.join("src");
    let inc = root.join("include");
    let preproc = root.join("preproc");
    std::fs::create_dir_all(&src).unwrap();
    std::fs::create_dir_all(&inc).unwrap();
    std::fs::create_dir_all(&preproc).unwrap();

    let hdr = inc.join("defs.h");
    let hsc = src.join("Mod.hsc");
    let out = preproc.join("Mod.hs");
    std::fs::write(&hdr, "#define VAL 1\n").unwrap();
    std::fs::write(&hsc, "module Mod where\n").unwrap();
    // Ensure output timestamp is strictly newer than header
    std::thread::sleep(Duration::from_millis(50));
    std::fs::write(&out, "module Mod where\n").unwrap();

    let mut bi = BuildInfo::default();
    bi.include_dirs = vec!["include".into()];

    assert!(
        headers_are_fresh(&root, &hsc, &bi, &out),
        "older header should keep preprocessed .hs fresh"
    );

    // Touch header after output -> must invalidate!
    std::thread::sleep(Duration::from_millis(50));
    std::fs::write(&hdr, "#define VAL 2\n").unwrap();

    assert!(
        !headers_are_fresh(&root, &hsc, &bi, &out),
        "newer header in include-dirs must invalidate .hsc output"
    );

    let _ = std::fs::remove_dir_all(&root);
}

#[test]
fn detailed_test_main_codegen_writes_valid_runner_module() {
    let root = temp_dir("detailed-09");
    let rendered = render_detailed_test_main("MyPkg.Suite");
    assert!(rendered.contains("module Main (main) where"));
    assert!(rendered.contains("import qualified Distribution.TestSuite as DTS"));
    assert!(rendered.contains("import qualified MyPkg.Suite as TestMod"));
    assert!(rendered.contains("ts <- TestMod.tests"));
    assert!(rendered.contains("DTS.Finished r"));
    assert!(rendered.contains("DTS.Group gname"));
    assert!(rendered.contains("Exit.exitSuccess"));
    assert!(rendered.contains("Exit.exitFailure"));

    let path = write_detailed_test_main(&root, "MyPkg.Suite").unwrap();
    assert_eq!(path, root.join("DetailedTestMain.hs"));
    assert_eq!(std::fs::read_to_string(&path).unwrap(), rendered);

    let _ = std::fs::remove_dir_all(&root);
}

#[test]
fn repl_main_library_closure_excludes_tool_depends_and_non_libs() {
    let mk_unit = |uid: &str, pkg: &str, comp: CompKey, deps: &[&str], tools: &[&str]| PlanUnit {
        unit_id: uid.into(),
        pkg_name: pkg.into(),
        version: Version::new(vec![1, 0]),
        comp,
        style: UnitStyle::Store,
        local_dir: None,
        gpd: None,
        flags: BTreeMap::new(),
        depends: deps.iter().map(|s| s.to_string()).collect(),
        tool_depends: tools.iter().map(|s| s.to_string()).collect(),
        bin_path: None,
    };

    let mut units = BTreeMap::new();
    units.insert(
        "base-4.21".into(),
        mk_unit("base-4.21", "base", CompKey::Lib(None), &[], &[]),
    );
    units.insert(
        "happy-lib-2.1".into(),
        mk_unit("happy-lib-2.1", "happy-lib", CompKey::Lib(None), &["base-4.21"], &[]),
    );
    units.insert(
        "happy-2.1-exe".into(),
        mk_unit(
            "happy-2.1-exe",
            "happy",
            CompKey::Exe("happy".into()),
            &["happy-lib-2.1"],
            &[],
        ),
    );
    units.insert(
        "my-lib-1.0".into(),
        mk_unit(
            "my-lib-1.0",
            "my-lib",
            CompKey::Lib(None),
            &["base-4.21"],
            &["happy-2.1-exe"],
        ),
    );
    units.insert(
        "my-app-1.0-exe".into(),
        mk_unit(
            "my-app-1.0-exe",
            "my-app",
            CompKey::Exe("my-app".into()),
            &["my-lib-1.0"],
            &[],
        ),
    );

    let compiler = church::config::CompilerInfo {
        hsc_bin: PathBuf::from("/usr/bin/hsc"),
        hsc_pkg_bin: None,
        hsc2hs_bin: None,
        hsc_version: Version::new(vec![0, 1, 0]),
        ghc_compat_version: Version::new(vec![9, 12, 2]),
        libdir: PathBuf::from("/tmp/hsc-lib"),
        global_db: PathBuf::from("/tmp/hsc-lib/package.conf.d"),
        per_module_native: false,
        binary_fingerprint: "deadbeef01234567".into(),
        eval_env: church::syntax::cabal::EvalEnv::default(),
    };
    let plan = InstallPlan {
        compiler,
        units,
        order: vec![
            "base-4.21".into(),
            "happy-lib-2.1".into(),
            "happy-2.1-exe".into(),
            "my-lib-1.0".into(),
            "my-app-1.0-exe".into(),
        ],
        targets: vec!["my-app-1.0-exe".into()],
    };

    let closure = main_library_closure(&plan);
    assert_eq!(closure, vec!["base-4.21", "my-lib-1.0"]);
    assert!(
        !closure.iter().any(|u| u.contains("happy")),
        "tool-only dependencies must be excluded from REPL / .ghc.environment closure"
    );
}

#[test]
fn repl_session_commands_imports_let_extensions_and_eval_modes() {
    let mut sess = ReplSession {
        auto_modules: vec!["Data.DList".into()],
        ..Default::default()
    };

    assert_eq!(sess.handle_line("   "), ReplAction::Continue);
    assert_eq!(sess.handle_line("-- comment"), ReplAction::Continue);
    assert_eq!(
        sess.handle_line(":set -XOverloadedStrings -XScopedTypeVariables"),
        ReplAction::Continue
    );
    assert_eq!(
        sess.extensions,
        vec!["OverloadedStrings", "ScopedTypeVariables"]
    );
    assert_eq!(sess.handle_line(":m +Data.List"), ReplAction::Continue);
    assert_eq!(
        sess.handle_line("import qualified Data.Map as M"),
        ReplAction::Continue
    );
    assert_eq!(sess.handle_line("let x = 41 + 1"), ReplAction::Continue);
    assert_eq!(
        sess.handle_line("toList (singleton x)"),
        ReplAction::Eval("toList (singleton x)".into())
    );

    let pure_src = sess.render_eval_module("toList (singleton x)", EvalMode::PurePrint);
    assert!(pure_src.contains("{-# LANGUAGE OverloadedStrings #-}"));
    assert!(pure_src.contains("import qualified Prelude as ChurchPrelude__"));
    assert!(pure_src.contains("import Data.DList"));
    assert!(pure_src.contains("import Data.List"));
    assert!(pure_src.contains("import qualified Data.Map as M"));
    assert!(pure_src.contains("x = 41 + 1"));
    assert!(pure_src.contains("main = ChurchPrelude__.print (toList (singleton x))"));

    let io_unit_src = sess.render_eval_module("putStrLn \"hi\"", EvalMode::IoUnit);
    assert!(io_unit_src.contains("main = (putStrLn \"hi\")"));

    let io_print_src = sess.render_eval_module("return x", EvalMode::IoPrint);
    assert!(io_print_src.contains("main = (return x) ChurchPrelude__.>>= ChurchPrelude__.print"));

    // Removing a module works for both auto_modules and user_imports
    assert_eq!(sess.handle_line(":m -Data.DList -Data.List"), ReplAction::Continue);
    assert!(sess.auto_modules.is_empty());
    assert!(!sess.user_imports.iter().any(|i| i == "import Data.List"));
    assert_eq!(sess.handle_line(":quit"), ReplAction::Quit);
}
