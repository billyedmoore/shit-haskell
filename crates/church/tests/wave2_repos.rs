use church::cli::{parse_cli, CommandKind};
use church::config::CompilerInfo;
use church::hackage::index::HackageIndex;
use church::pkgdb::{InstalledPackage, PackageDb, PackageStack};
use church::solver::plan::{InstallPlan, PlanUnit, UnitStyle};
use church::solver::provider::{
    solve_install_plan, CompKey, LocalPackage, SolveRequest, SolveScope,
};
use church::syntax::cabal::{parse_cabal, BuildType, EvalEnv};
use church::syntax::project::ProjectConfig;
use church::syntax::version::{Version, VersionRange};
use std::collections::BTreeMap;
use std::path::{Path, PathBuf};

fn fake_compiler() -> CompilerInfo {
    CompilerInfo {
        hsc_bin: PathBuf::from("/usr/bin/hsc"),
        hsc_pkg_bin: None,
        hsc2hs_bin: None,
        hsc_version: Version::new(vec![0, 1, 0]),
        ghc_compat_version: Version::new(vec![9, 12, 2]),
        libdir: PathBuf::from("/tmp/hsc-lib"),
        global_db: PathBuf::from("/tmp/hsc-lib/package.conf.d"),
        per_module_native: false,
        binary_fingerprint: "deadbeef01234567".into(),
        eval_env: EvalEnv {
            os: "linux".into(),
            arch: "x86_64".into(),
            ghc_compat_version: Version::new(vec![9, 12, 2]),
            hsc_version: Version::new(vec![0, 1, 0]),
        },
    }
}

fn boot_stack_with_base() -> PackageStack {
    let mut base = InstalledPackage::default();
    base.set("name", "base");
    base.set("version", "4.21.0.0");
    base.set("id", "base-4.21.0.0");
    base.set("key", "base-4.21.0.0");
    base.set("exposed", "True");
    base.set("depends", "ghc-prim-0.13.0");

    let mut prim = InstalledPackage::default();
    prim.set("name", "ghc-prim");
    prim.set("version", "0.13.0");
    prim.set("id", "ghc-prim-0.13.0");
    prim.set("key", "ghc-prim-0.13.0");
    prim.set("exposed", "True");
    prim.set("depends", "");

    PackageStack {
        dbs: vec![PackageDb {
            path: PathBuf::from("/tmp/boot"),
            packages: vec![prim, base],
        }],
    }
}

fn open_synthetic_index(dir: &Path, entries: &[(&str, u64, &[u8])]) -> HackageIndex {
    let hackage_dir = dir.join("packages").join("hackage.haskell.org");
    std::fs::create_dir_all(&hackage_dir).unwrap();
    let tar_path = hackage_dir.join("01-index.tar");
    {
        let f = std::fs::File::create(&tar_path).unwrap();
        let mut builder = tar::Builder::new(f);
        for (path, mtime, content) in entries {
            let mut hdr = tar::Header::new_gnu();
            hdr.set_size(content.len() as u64);
            hdr.set_mode(0o644);
            hdr.set_mtime(*mtime);
            hdr.set_cksum();
            builder.append_data(&mut hdr, path, *content).unwrap();
        }
        builder.finish().unwrap();
    }
    let dirs = church::config::ChurchDirs {
        home_root: dir.to_path_buf(),
        cabal_dir: dir.to_path_buf(),
        config_file: dir.join("config"),
        packages_dir: dir.join("packages"),
        hackage_dir,
        git_cache_dir: dir.join("git-cache"),
        store_root: dir.join("store"),
        install_dir: dir.join("bin"),
        legacy_cabal_pkg_dir: dir.join("nonexistent-legacy"),
    };
    HackageIndex::open(&dirs, false, None).unwrap()
}

#[test]
fn cabal_1_0_flat_erf_synthesizes_implicit_library_and_solves() {
    // Verbatim legacy Cabal 1.0 syntax from Hackage `erf-2.0.0.0.cabal` (unblocks `jgm/pandoc` -> `typst` -> `erf`).
    let erf_cabal = r#"Name:           erf
Version:        2.0.0.0
License:        BSD3
Author:         Lennart Augustsson
Maintainer:     Lennart Augustsson
Category:       Math
Synopsis:       The error function, erf, and friends
Stability:      experimental
Build-type:     Simple
Description:    A type class for the error function, erf, and related functions.
                Instances for Float and Double.
Hs-Source-Dirs: src
Build-Depends:          base >= 4 && < 10
Exposed-modules:        Data.Number.Erf
"#;
    let gpd = parse_cabal(erf_cabal).unwrap();
    assert_eq!(gpd.name, "erf");
    assert_eq!(gpd.version, Version::new(vec![2, 0, 0, 0]));
    let lib = gpd
        .library
        .as_ref()
        .expect("Cabal 1.0 flat file must synthesize implicit library")
        .evaluate(&EvalEnv::default(), &BTreeMap::new());
    assert_eq!(lib.exposed_modules, vec!["Data.Number.Erf"]);
    assert_eq!(lib.build_info.hs_source_dirs, vec!["src"]);
    assert_eq!(lib.build_info.build_depends.len(), 1);
    assert_eq!(lib.build_info.build_depends[0].package, "base");

    // Verify solver resolves a package depending on `erf` cleanly!
    let tmp = std::env::temp_dir().join(format!("church-test-erf-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&tmp);
    let idx = open_synthetic_index(&tmp, &[("erf/2.0.0.0/erf.cabal", 1000, erf_cabal.as_bytes())]);

    let app_cabal = r#"
cabal-version: 3.0
name: pandoc-like
version: 3.14
library
  exposed-modules: App
  build-depends: base >= 4.14 && < 5, erf >= 2.0 && < 3
"#;
    let local = LocalPackage {
        dir: tmp.clone(),
        cabal_file: tmp.join("pandoc-like.cabal"),
        gpd: parse_cabal(app_cabal).unwrap(),
        cabal_hash: "deadbeef".into(),
    };

    let compiler = fake_compiler();
    let boot = boot_stack_with_base();
    let project = ProjectConfig::default();
    let plan = solve_install_plan(&SolveRequest {
        local_packages: &[local],
        root_targets: vec![("pandoc-like".into(), CompKey::Lib(None), VersionRange::Any)],
        project: &project,
        compiler: &compiler,
        boot_db: &boot,
        index: Some(&idx),
        dist_dir: &tmp.join("dist"),
        backend: "native",
        opt_level: 1,
        extra_ghc_opts: &[],
        scope: SolveScope::Main,
    })
    .expect("solver must resolve Cabal 1.0 erf dependency");

    assert!(plan
        .units
        .values()
        .any(|u| u.pkg_name == "erf" && u.version == Version::new(vec![2, 0, 0, 0])));
    let _ = std::fs::remove_dir_all(&tmp);
}

#[test]
fn cabal_1_0_flat_top_level_build_depends_propagates_to_executable() {
    let src = r#"
Name: legacy-cli
Version: 0.1
Build-Type: Default
Build-Depends: base >= 4 && < 5, containers

Executable legacy-cli
  Main-Is: Main.hs
  Hs-Source-Dirs: src
"#;
    let gpd = parse_cabal(src).unwrap();
    assert_eq!(gpd.build_type, BuildType::Simple);
    assert!(
        gpd.library.is_none(),
        "exe-only Cabal 1.0 package without exposed-modules should not synthesize a library"
    );
    assert_eq!(gpd.executables.len(), 1);
    let exe = gpd.executables[0]
        .1
        .evaluate(&EvalEnv::default(), &BTreeMap::new());
    let dep_names: Vec<&str> = exe
        .build_info
        .build_depends
        .iter()
        .map(|d| d.package.as_str())
        .collect();
    assert!(dep_names.contains(&"base"));
    assert!(dep_names.contains(&"containers"));
}

#[test]
fn cabal_inline_comment_in_if_condition_and_full_common_inheritance() {
    let src = r#"
cabal-version: 3.0
name: modern-common
version: 1.0.0

common base-common
  default-language: GHC2021
  build-depends: base >= 4.14 && < 5

common test-common
  import: base-common
  type: exitcode-stdio-1.0
  hs-source-dirs: test
  if impl(ghc >= 9.0) -- inline comment like patch-0.0.8.1
    cpp-options: -DGHC9

common lib-common
  import: base-common
  exposed-modules: Shared.Api
  reexported-modules: Data.List as Shared.List

library
  import: lib-common, base-common
  exposed-modules: Extra.Mod

test-suite spec
  import: test-common
  main-is: Spec.hs
"#;
    let gpd = parse_cabal(src).unwrap();
    let env = EvalEnv::default();
    let lib = gpd.library.as_ref().unwrap().evaluate(&env, &BTreeMap::new());
    assert!(lib.exposed_modules.contains(&"Shared.Api".to_string()));
    assert!(lib.exposed_modules.contains(&"Extra.Mod".to_string()));
    assert_eq!(lib.reexported_modules.len(), 1);
    assert_eq!(lib.reexported_modules[0].exposed_name, "Shared.List");
    assert_eq!(lib.build_info.default_language.as_deref(), Some("GHC2021"));

    let ts = gpd
        .test_suite("spec")
        .unwrap()
        .evaluate(&env, &BTreeMap::new());
    assert_eq!(ts.test_type, "exitcode-stdio-1.0");
    assert_eq!(ts.main_is, "Spec.hs");
    assert!(ts.build_info.cpp_options.contains(&"-DGHC9".to_string()));
}

#[test]
fn render_freeze_excludes_isolated_tool_subgraphs_and_boot_flags() {
    let compiler = fake_compiler();
    let mut units = BTreeMap::new();

    // Pre-existing boot unix-2.8.6.0 pulled ONLY by isolated build-tool `happy` (NOT main plan!)
    let mut bogus_boot_flags = BTreeMap::new();
    bogus_boot_flags.insert("os-string".into(), false);
    units.insert(
        "unix-2.8.6.0".into(),
        PlanUnit {
            unit_id: "unix-2.8.6.0".into(),
            pkg_name: "unix".into(),
            version: Version::new(vec![2, 8, 6, 0]),
            comp: CompKey::Lib(None),
            style: UnitStyle::PreExisting,
            local_dir: None,
            gpd: None,
            flags: bogus_boot_flags,
            depends: vec!["time-1.14".into()],
            tool_depends: vec![],
            bin_path: None,
        },
    );
    units.insert(
        "happy-2.2-toolhash".into(),
        PlanUnit {
            unit_id: "happy-2.2-toolhash".into(),
            pkg_name: "happy".into(),
            version: Version::new(vec![2, 2]),
            comp: CompKey::Exe("happy".into()),
            style: UnitStyle::Store,
            local_dir: None,
            gpd: None,
            flags: BTreeMap::new(),
            depends: vec!["unix-2.8.6.0".into()],
            tool_depends: vec![],
            bin_path: None,
        },
    );

    // Main plan uses Store `unix-2.8.8.0` (+os-string) and `time-1.12.2` and boot `base-4.21.0.0`.
    let mut main_unix_flags = BTreeMap::new();
    main_unix_flags.insert("os-string".into(), true);
    units.insert(
        "unix-2.8.8.0-mainhash".into(),
        PlanUnit {
            unit_id: "unix-2.8.8.0-mainhash".into(),
            pkg_name: "unix".into(),
            version: Version::new(vec![2, 8, 8, 0]),
            comp: CompKey::Lib(None),
            style: UnitStyle::Store,
            local_dir: None,
            gpd: None,
            flags: main_unix_flags,
            depends: vec!["time-1.12.2-mainhash".into(), "base-4.21.0.0".into()],
            tool_depends: vec![],
            bin_path: None,
        },
    );
    units.insert(
        "time-1.12.2-mainhash".into(),
        PlanUnit {
            unit_id: "time-1.12.2-mainhash".into(),
            pkg_name: "time".into(),
            version: Version::new(vec![1, 12, 2]),
            comp: CompKey::Lib(None),
            style: UnitStyle::Store,
            local_dir: None,
            gpd: None,
            flags: BTreeMap::new(),
            depends: vec!["base-4.21.0.0".into()],
            tool_depends: vec![],
            bin_path: None,
        },
    );
    let mut base_bogus_flags = BTreeMap::new();
    base_bogus_flags.insert("should-not-appear".into(), true);
    units.insert(
        "base-4.21.0.0".into(),
        PlanUnit {
            unit_id: "base-4.21.0.0".into(),
            pkg_name: "base".into(),
            version: Version::new(vec![4, 21, 0, 0]),
            comp: CompKey::Lib(None),
            style: UnitStyle::PreExisting,
            local_dir: None,
            gpd: None,
            flags: base_bogus_flags,
            depends: vec![],
            tool_depends: vec![],
            bin_path: None,
        },
    );
    units.insert(
        "patat-0.15-localhash".into(),
        PlanUnit {
            unit_id: "patat-0.15-localhash".into(),
            pkg_name: "patat".into(),
            version: Version::new(vec![0, 15]),
            comp: CompKey::Lib(None),
            style: UnitStyle::Local,
            local_dir: None,
            gpd: None,
            flags: BTreeMap::new(),
            depends: vec!["unix-2.8.8.0-mainhash".into()],
            tool_depends: vec!["happy-2.2-toolhash".into()],
            bin_path: None,
        },
    );

    let plan = InstallPlan {
        compiler,
        order: units.keys().cloned().collect(),
        units,
        targets: vec!["patat-0.15-localhash".into()],
    };

    let freeze = plan.render_freeze();
    assert!(
        freeze.contains("any.unix ==2.8.8.0"),
        "expected main unix-2.8.8.0, got:\n{freeze}"
    );
    assert!(
        !freeze.contains("any.unix ==2.8.6.0"),
        "tool unix-2.8.6.0 must NOT poison main freeze:\n{freeze}"
    );
    assert!(
        !freeze.contains("any.happy"),
        "isolated tool happy must NOT appear in main freeze:\n{freeze}"
    );
    assert!(
        freeze.contains("unix +os-string"),
        "expected main unix flags:\n{freeze}"
    );
    assert!(
        !freeze.contains("should-not-appear"),
        "PreExisting boot package flags must NOT be emitted:\n{freeze}"
    );
}

#[test]
fn solver_error_includes_actionable_pkgconfig_hint() {
    let tmp = std::env::temp_dir().join(format!("church-test-pkgcfg-hint-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&tmp);

    let lzma_like = r#"
cabal-version: 2.4
name: lzma-like
version: 0.0.1.1
flag pkgconfig
  default: True
  manual: True
library
  build-depends: base >= 4 && < 5
  if flag(pkgconfig)
    pkgconfig-depends: nonexistent-wave2-lib-xyz >= 99.0
"#;
    let idx = open_synthetic_index(
        &tmp,
        &[("lzma-like/0.0.1.1/lzma-like.cabal", 1000, lzma_like.as_bytes())],
    );
    let compiler = fake_compiler();
    let boot = boot_stack_with_base();
    let project = ProjectConfig::default();

    let err = solve_install_plan(&SolveRequest {
        local_packages: &[],
        root_targets: vec![("lzma-like".into(), CompKey::Lib(None), VersionRange::Any)],
        project: &project,
        compiler: &compiler,
        boot_db: &boot,
        index: Some(&idx),
        dist_dir: &tmp.join("dist"),
        backend: "native",
        opt_level: 1,
        extra_ghc_opts: &[],
        scope: SolveScope::Main,
    })
    .unwrap_err();

    assert!(
        err.contains("nonexistent-wave2-lib-xyz"),
        "error should name the missing pkg-config library:\n{err}"
    );
    assert!(
        err.contains("pkg-config"),
        "error should include actionable pkg-config hint:\n{err}"
    );
    let _ = std::fs::remove_dir_all(&tmp);
}

#[test]
fn cli_edge_cases_verbose_flag_aliases_and_two_arg_ignores() {
    let args = parse_cli(
        "/usr/local/bin/cabal",
        vec![
            "-v".into(),
            "2".into(),
            "v2-build".into(),
            "--flag".into(),
            "+fast -debug".into(),
            "--with-ghc-pkg".into(),
            "/opt/fake/ghc-pkg".into(),
            "--config-file".into(),
            "/tmp/cabal.config".into(),
            "my-pkg".into(),
            "--".into(),
            "--extra-arg".into(),
        ],
    )
    .unwrap();
    assert!(args.invoked_as_cabal);
    assert_eq!(args.command, CommandKind::Build);
    assert_eq!(args.verbose, 2);
    assert_eq!(
        args.flags,
        vec![("fast".into(), true), ("debug".into(), false)]
    );
    assert_eq!(args.targets, vec!["my-pkg"]);
    assert_eq!(args.passthrough, vec!["--extra-arg"]);
}

#[test]
fn sublibrary_unit_id_ends_with_valid_hex_abi_hash() {
    let tmp = std::env::temp_dir().join(format!("church-test-sublib-abi-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&tmp);
    let cabal = r#"
cabal-version: 3.0
name: attoparsec-like
version: 0.14.4

library attoparsec-internal
  exposed-modules: Internal
  build-depends: base >= 4.14 && < 5

library
  exposed-modules: Public
  build-depends: base >= 4.14 && < 5, attoparsec-like:attoparsec-internal
"#;
    let local = LocalPackage {
        dir: tmp.clone(),
        cabal_file: tmp.join("attoparsec-like.cabal"),
        gpd: parse_cabal(cabal).unwrap(),
        cabal_hash: "cafebabe".into(),
    };
    let compiler = fake_compiler();
    let boot = boot_stack_with_base();
    let project = ProjectConfig::default();
    let plan = solve_install_plan(&SolveRequest {
        local_packages: &[local],
        root_targets: vec![("attoparsec-like".into(), CompKey::Lib(None), VersionRange::Any)],
        project: &project,
        compiler: &compiler,
        boot_db: &boot,
        index: None,
        dist_dir: &tmp.join("dist"),
        backend: "native",
        opt_level: 1,
        extra_ghc_opts: &[],
        scope: SolveScope::Main,
    })
    .unwrap();

    let sub_unit = plan
        .units
        .values()
        .find(|u| u.comp == CompKey::Lib(Some("attoparsec-internal".into())))
        .expect("plan must include attoparsec-internal sublibrary");
    let abi = &sub_unit.unit_id[sub_unit.unit_id.len().saturating_sub(16)..];
    assert_eq!(abi.len(), 16);
    assert!(
        abi.bytes().all(|b| b.is_ascii_hexdigit()),
        "sublibrary unit_id `{}` must end with 16 hex chars for valid Cabal AbiHash (got `{abi}`)",
        sub_unit.unit_id
    );
    assert!(
        sub_unit.unit_id.contains("attoparsec-internal"),
        "sublibrary unit_id `{}` should retain sublibrary name",
        sub_unit.unit_id
    );
}

#[test]
fn in_plan_and_transitive_build_tool_depends_resolved() {
    let tmp = std::env::temp_dir().join(format!("church-test-tool-trans-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&tmp);

    // Synthetic index:
    // - `fake-alex` exe tool (not on PATH)
    // - `syntax-lib` lib requiring `build-tool-depends: fake-alex:fake-alex`
    // - `ext-tool` exe requiring `syntax-lib` (tests transitive tool resolution inside SolveScope::Tool!)
    let fake_alex = r#"
cabal-version: 3.0
name: fake-alex
version: 3.5.4.2
executable fake-alex
  main-is: Main.hs
  build-depends: base >= 4 && < 5
"#;
    let syntax_lib = r#"
cabal-version: 3.0
name: syntax-lib
version: 3.16.1.0
library
  exposed-modules: Syntax
  build-depends: base >= 4 && < 5
  build-tool-depends: fake-alex:fake-alex < 3.5.4.1 || > 3.5.4.1
"#;
    let ext_tool = r#"
cabal-version: 3.0
name: ext-tool
version: 1.0
executable ext-tool
  main-is: Main.hs
  build-depends: base >= 4 && < 5, syntax-lib
"#;
    let idx = open_synthetic_index(
        &tmp,
        &[
            ("fake-alex/3.5.4.2/fake-alex.cabal", 1000, fake_alex.as_bytes()),
            ("syntax-lib/3.16.1.0/syntax-lib.cabal", 1000, syntax_lib.as_bytes()),
            ("ext-tool/1.0/ext-tool.cabal", 1000, ext_tool.as_bytes()),
        ],
    );

    // Local package mimics `fourmolu`: lib + exe + test where test has `build-tool-depends: app:app` AND `ext-tool:ext-tool`.
    let local_cabal = r#"
cabal-version: 3.0
name: app
version: 0.1
library
  exposed-modules: App
  build-depends: base >= 4 && < 5, syntax-lib
executable app
  main-is: Main.hs
  build-depends: base >= 4 && < 5, app, syntax-lib
test-suite spec
  type: exitcode-stdio-1.0
  main-is: Spec.hs
  build-depends: base >= 4 && < 5, app
  build-tool-depends: app:app, ext-tool:ext-tool
"#;
    let local = LocalPackage {
        dir: tmp.clone(),
        cabal_file: tmp.join("app.cabal"),
        gpd: parse_cabal(local_cabal).unwrap(),
        cabal_hash: "feedface".into(),
    };
    let compiler = fake_compiler();
    let boot = boot_stack_with_base();
    let project = ProjectConfig::default();
    let plan = solve_install_plan(&SolveRequest {
        local_packages: &[local],
        root_targets: vec![
            ("app".into(), CompKey::Lib(None), VersionRange::Any),
            ("app".into(), CompKey::Exe("app".into()), VersionRange::Any),
            ("app".into(), CompKey::Test("spec".into()), VersionRange::Any),
        ],
        project: &project,
        compiler: &compiler,
        boot_db: &boot,
        index: Some(&idx),
        dist_dir: &tmp.join("dist"),
        backend: "native",
        opt_level: 1,
        extra_ghc_opts: &[],
        scope: SolveScope::Main,
    })
    .unwrap();

    // 1. `app:exe:app` must NOT be duplicated in the plan!
    let app_exes: Vec<_> = plan
        .units
        .values()
        .filter(|u| u.pkg_name == "app" && u.comp == CompKey::Exe("app".into()))
        .collect();
    assert_eq!(app_exes.len(), 1, "in-plan tool exe must not be duplicated");

    // 2. EVERY `syntax-lib` unit (both main and inside `ext-tool` tool subgraph) must have `fake-alex` in tool_depends!
    let syntax_units: Vec<_> = plan
        .units
        .values()
        .filter(|u| u.pkg_name == "syntax-lib")
        .collect();
    assert!(!syntax_units.is_empty());
    for su in &syntax_units {
        assert!(
            su.tool_depends.iter().any(|t| t.starts_with("fake-alex-")),
            "syntax-lib unit `{}` missing transitive fake-alex tool_depends: {:?}",
            su.unit_id,
            su.tool_depends
        );
    }

    // 3. `app:test:spec` must reference the single `app:exe:app` unit ID in `tool_depends`!
    let spec_unit = plan
        .units
        .values()
        .find(|u| u.pkg_name == "app" && u.comp == CompKey::Test("spec".into()))
        .unwrap();
    assert!(spec_unit.tool_depends.contains(&app_exes[0].unit_id));

    let _ = std::fs::remove_dir_all(&tmp);
}


