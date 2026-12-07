use church::cli::CommandKind;
use church::commands::resolve_targets;
use church::config::CompilerInfo;
use church::hackage::index::HackageIndex;
use church::pkgdb::{InstalledPackage, PackageDb, PackageStack};
use church::solver::provider::{
    solve_install_plan, CompKey, LocalPackage, SolveRequest, SolveScope,
};
use church::syntax::cabal::{parse_cabal, BuildType, EvalEnv};
use church::syntax::project::{parse_project_str, ProjectConfig};
use church::syntax::version::{Version, VersionRange};
use std::collections::{BTreeMap, HashMap};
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
fn version_canonical_eq_hash_ord_consistency() {
    let v1 = Version::parse("1.0").unwrap();
    let v2 = Version::parse("1.0.0").unwrap();
    let v3 = Version::parse("1").unwrap();
    assert_eq!(v1, v2);
    assert_eq!(v2, v3);
    assert_eq!(v1.cmp(&v2), std::cmp::Ordering::Equal);
    assert_eq!(v2.cmp(&v3), std::cmp::Ordering::Equal);

    let mut map = HashMap::new();
    map.insert(v1.clone(), "canonical");
    assert_eq!(map.get(&v2), Some(&"canonical"));
    assert_eq!(map.get(&v3), Some(&"canonical"));

    // Loose parsing for pkg-config --modversion outputs
    assert_eq!(
        Version::parse_loose("1.2.13-ubuntu1"),
        Some(Version::new(vec![1, 2, 13]))
    );
    assert_eq!(
        Version::parse_loose("0.2.5"),
        Some(Version::new(vec![0, 2, 5]))
    );
    assert_eq!(Version::parse_loose("unknown"), None);
}

#[test]
fn cabal_parser_hooks_multiline_cond_brace_field_and_os_arch_aliases() {
    let src = r#"
cabal-version: 3.14
name: modern-pkg
version: 0.1.0.13
build-type: Hooks
description: {
  A multi-line brace-delimited description
  that should not confuse section brace tracking.
}

flag extra
  default: True
  manual: False

library
  exposed-modules: Modern
  build-depends: base >= 4.14 && < 5
  if os(darwin) &&
     arch(arm64)
    cpp-options: -DMAC_ARM64
  elif os(mingw32) ||
       os(windows)
    cpp-options: -DWIN
  else
    cpp-options: -DUNIX_OTHER
"#;
    let gpd = parse_cabal(src).unwrap();
    assert_eq!(gpd.name, "modern-pkg");
    assert_eq!(gpd.build_type, BuildType::Custom);
    assert!(gpd.is_hooks_build_type);
    assert!(gpd.library.is_some());

    // macOS arm64 matches os(darwin) && arch(arm64)
    let mac_env = EvalEnv {
        os: "osx".into(),
        arch: "aarch64".into(),
        ghc_compat_version: Version::new(vec![9, 12, 2]),
        hsc_version: Version::new(vec![0, 1, 0]),
    };
    let lib_mac = gpd
        .library
        .as_ref()
        .unwrap()
        .evaluate(&mac_env, &BTreeMap::new());
    assert!(lib_mac.build_info.cpp_options.contains(&"-DMAC_ARM64".to_string()));

    // Windows matches os(mingw32)
    let win_env = EvalEnv {
        os: "windows".into(),
        arch: "x86_64".into(),
        ghc_compat_version: Version::new(vec![9, 12, 2]),
        hsc_version: Version::new(vec![0, 1, 0]),
    };
    let lib_win = gpd
        .library
        .as_ref()
        .unwrap()
        .evaluate(&win_env, &BTreeMap::new());
    assert!(lib_win.build_info.cpp_options.contains(&"-DWIN".to_string()));

    // Linux falls into else branch
    let linux_env = EvalEnv {
        os: "linux".into(),
        arch: "x86_64".into(),
        ghc_compat_version: Version::new(vec![9, 12, 2]),
        hsc_version: Version::new(vec![0, 1, 0]),
    };
    let lib_linux = gpd
        .library
        .as_ref()
        .unwrap()
        .evaluate(&linux_env, &BTreeMap::new());
    assert!(lib_linux
        .build_info
        .cpp_options
        .contains(&"-DUNIX_OTHER".to_string()));
}

#[test]
fn solver_skips_external_hooks_build_type() {
    let tmp = std::env::temp_dir().join(format!("church-test-hooks-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&tmp);

    let older_simple = r#"
cabal-version: 2.4
name: fake-paths
version: 0.1.0.12
build-type: Simple
library
  build-depends: base >= 4.10 && < 5
"#;
    let newer_hooks = r#"
cabal-version: 3.14
name: fake-paths
version: 0.1.0.13
build-type: Hooks
library
  build-depends: base >= 4.10 && < 5
"#;

    let idx = open_synthetic_index(
        &tmp,
        &[
            ("fake-paths/0.1.0.12/fake-paths.cabal", 1000, older_simple.as_bytes()),
            ("fake-paths/0.1.0.13/fake-paths.cabal", 2000, newer_hooks.as_bytes()),
        ],
    );

    let compiler = fake_compiler();
    let boot = boot_stack_with_base();
    let project = ProjectConfig::default();

    let plan = solve_install_plan(&SolveRequest {
        local_packages: &[],
        root_targets: vec![("fake-paths".into(), CompKey::Lib(None), VersionRange::Any)],
        project: &project,
        compiler: &compiler,
        boot_db: &boot,
        index: Some(&idx),
        dist_dir: &tmp.join("dist"),
        backend: "llvm",
        opt_level: 1,
        extra_ghc_opts: &[],
        scope: SolveScope::Main,
    })
    .expect("solver should skip external build-type: Hooks 0.1.0.13 and pick 0.1.0.12");

    let u = plan
        .units
        .values()
        .find(|u| u.pkg_name == "fake-paths")
        .unwrap();
    assert_eq!(u.version, Version::new(vec![0, 1, 0, 12]));

    let _ = std::fs::remove_dir_all(&tmp);
}

#[test]
fn solver_backtracks_on_empty_range_trustee_deprecation() {
    let tmp = std::env::temp_dir().join(format!("church-test-depr-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&tmp);

    let good_ver = r#"
cabal-version: 2.4
name: fake-cassava
version: 0.5.4.1
library
  build-depends: base >= 4.10 && < 5
"#;
    // Hackage trustees deprecate broken releases with `base < 0`
    let deprecated_ver = r#"
cabal-version: 2.4
name: fake-cassava
version: 0.5.5.0
library
  build-depends: base < 0
"#;

    let idx = open_synthetic_index(
        &tmp,
        &[
            ("fake-cassava/0.5.4.1/fake-cassava.cabal", 1000, good_ver.as_bytes()),
            ("fake-cassava/0.5.5.0/fake-cassava.cabal", 2000, deprecated_ver.as_bytes()),
        ],
    );

    let compiler = fake_compiler();
    let boot = boot_stack_with_base();
    let project = ProjectConfig::default();

    let plan = solve_install_plan(&SolveRequest {
        local_packages: &[],
        root_targets: vec![("fake-cassava".into(), CompKey::Lib(None), VersionRange::Any)],
        project: &project,
        compiler: &compiler,
        boot_db: &boot,
        index: Some(&idx),
        dist_dir: &tmp.join("dist"),
        backend: "llvm",
        opt_level: 1,
        extra_ghc_opts: &[],
        scope: SolveScope::Main,
    })
    .expect("solver should backtrack past `base < 0` deprecated version and select 0.5.4.1");

    let u = plan
        .units
        .values()
        .find(|u| u.pkg_name == "fake-cassava")
        .unwrap();
    assert_eq!(u.version, Version::new(vec![0, 5, 4, 1]));

    let _ = std::fs::remove_dir_all(&tmp);
}

#[test]
fn solver_flips_automatic_flag_on_unsatisfied_pkgconfig_depends() {
    let tmp = std::env::temp_dir().join(format!("church-test-pkgcfg-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&tmp);

    let pkg_cabal = r#"
cabal-version: 2.4
name: native-or-bundled
version: 1.0.0
flag use-system-lib
  default: True
  manual: False
library
  build-depends: base >= 4.10 && < 5
  if flag(use-system-lib)
    pkgconfig-depends: church-definitely-missing-lib-99999 >= 1.0
  else
    cpp-options: -DUSE_BUNDLED
"#;

    let idx = open_synthetic_index(
        &tmp,
        &[("native-or-bundled/1.0.0/native-or-bundled.cabal", 1000, pkg_cabal.as_bytes())],
    );

    let compiler = fake_compiler();
    let boot = boot_stack_with_base();
    let project = ProjectConfig::default();

    let plan = solve_install_plan(&SolveRequest {
        local_packages: &[],
        root_targets: vec![(
            "native-or-bundled".into(),
            CompKey::Lib(None),
            VersionRange::Any,
        )],
        project: &project,
        compiler: &compiler,
        boot_db: &boot,
        index: Some(&idx),
        dist_dir: &tmp.join("dist"),
        backend: "llvm",
        opt_level: 1,
        extra_ghc_opts: &[],
        scope: SolveScope::Main,
    })
    .expect("solver should flip automatic flag to False when pkgconfig-depends is unavailable");

    let u = plan
        .units
        .values()
        .find(|u| u.pkg_name == "native-or-bundled")
        .unwrap();
    assert_eq!(u.flags.get("use-system-lib"), Some(&false));

    let _ = std::fs::remove_dir_all(&tmp);
}

#[test]
fn solver_handles_trailing_zero_version_constraints_without_panic() {
    let tmp = std::env::temp_dir().join(format!("church-test-zeros-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&tmp);

    // Mix 1.0, 1.0.0, 1.0.0.0 across package versions and bounds to stress PubGrub Range invariants
    let dep_10 = "cabal-version: 2.4\nname: dep-z\nversion: 1.0\nlibrary\n  build-depends: base < 4.15\n";
    let dep_110 = "cabal-version: 2.4\nname: dep-z\nversion: 1.1.0\nlibrary\n  build-depends: base >= 4.15 && < 5\n";
    let top = r#"
cabal-version: 2.4
name: top-z
version: 0.1.0.0
library
  build-depends: base >= 4.10 && < 5, dep-z >= 1.0.0 && < 2.0
"#;

    let idx = open_synthetic_index(
        &tmp,
        &[
            ("dep-z/1.0/dep-z.cabal", 1000, dep_10.as_bytes()),
            ("dep-z/1.1.0/dep-z.cabal", 2000, dep_110.as_bytes()),
            ("top-z/0.1.0.0/top-z.cabal", 3000, top.as_bytes()),
        ],
    );

    let compiler = fake_compiler();
    let boot = boot_stack_with_base();
    let project = ProjectConfig::default();

    let plan = solve_install_plan(&SolveRequest {
        local_packages: &[],
        root_targets: vec![("top-z".into(), CompKey::Lib(None), VersionRange::Any)],
        project: &project,
        compiler: &compiler,
        boot_db: &boot,
        index: Some(&idx),
        dist_dir: &tmp.join("dist"),
        backend: "llvm",
        opt_level: 1,
        extra_ghc_opts: &[],
        scope: SolveScope::Main,
    })
    .expect("solver must not panic on mixed trailing-zero versions");

    let dep_u = plan.units.values().find(|u| u.pkg_name == "dep-z").unwrap();
    assert_eq!(dep_u.version, Version::new(vec![1, 1, 0]));

    let _ = std::fs::remove_dir_all(&tmp);
}

#[test]
fn resolve_targets_skips_unbuildable_manual_and_default_false_components() {
    let src = r#"
cabal-version: 2.4
name: ShellCheck
version: 0.11.0

flag dev-mode
  manual: True
  default: False

library
  exposed-modules: ShellCheck.Checker
  build-depends: base >= 4.10 && < 5

executable shellcheck
  main-is: shellcheck.hs
  build-depends: base, ShellCheck

executable shellcheck-dev
  if flag(dev-mode)
    buildable: True
  else
    buildable: False
  main-is: shellcheck-dev.hs
  build-depends: base, ShellCheck

test-suite doctest
  type: exitcode-stdio-1.0
  main-is: doctests.hs
  buildable: False
  build-depends: base, doctest

test-suite test-shellcheck
  type: exitcode-stdio-1.0
  main-is: test.hs
  build-depends: base, ShellCheck
"#;
    let gpd = parse_cabal(src).unwrap();
    let lp = LocalPackage {
        dir: PathBuf::from("/tmp/shellcheck"),
        cabal_file: PathBuf::from("/tmp/shellcheck/ShellCheck.cabal"),
        gpd,
        cabal_hash: "0".repeat(64),
    };
    let env = EvalEnv::default();
    let default_proj = ProjectConfig::default();

    // Default `church build`: skips shellcheck-dev
    let build_targets = resolve_targets(
        std::slice::from_ref(&lp),
        &[],
        &CommandKind::Build,
        false,
        false,
        &env,
        &default_proj,
    )
    .unwrap();
    assert!(build_targets.contains(&("ShellCheck".into(), CompKey::Lib(None))));
    assert!(build_targets.contains(&("ShellCheck".into(), CompKey::Exe("shellcheck".into()))));
    assert!(!build_targets.contains(&("ShellCheck".into(), CompKey::Exe("shellcheck-dev".into()))));

    // Default `church run`: resolves unambiguously to the single buildable exe `shellcheck`
    let run_targets = resolve_targets(
        std::slice::from_ref(&lp),
        &[],
        &CommandKind::Run,
        false,
        false,
        &env,
        &default_proj,
    )
    .unwrap();
    assert_eq!(
        run_targets,
        vec![("ShellCheck".into(), CompKey::Exe("shellcheck".into()))]
    );

    // Default `church test`: skips unbuildable `doctest`
    let test_targets = resolve_targets(
        std::slice::from_ref(&lp),
        &[],
        &CommandKind::Test,
        true,
        false,
        &env,
        &default_proj,
    )
    .unwrap();
    assert_eq!(
        test_targets,
        vec![("ShellCheck".into(), CompKey::Test("test-shellcheck".into()))]
    );

    // With `-f +dev-mode` (via project config): `shellcheck-dev` becomes buildable!
    let dev_proj = parse_project_str("package ShellCheck\n  flags: +dev-mode\n", None).unwrap();
    let dev_targets = resolve_targets(
        std::slice::from_ref(&lp),
        &[],
        &CommandKind::Build,
        false,
        false,
        &env,
        &dev_proj,
    )
    .unwrap();
    assert!(dev_targets.contains(&("ShellCheck".into(), CompKey::Exe("shellcheck-dev".into()))));
}

#[test]
fn hackage_index_latest_preferred_version_respects_preferred_versions() {
    let tmp = std::env::temp_dir().join(format!("church-test-pref-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&tmp);

    let v1 = b"cabal-version: 2.4\nname: cassava\nversion: 0.5.4.1\nlibrary\n  build-depends: base\n";
    let v2 = b"cabal-version: 2.4\nname: cassava\nversion: 0.5.5.0\nlibrary\n  build-depends: base < 0\n";
    let pref = b"CASSAVA < 0.5.5.0\n";

    let idx = open_synthetic_index(
        &tmp,
        &[
            ("cassava/0.5.4.1/cassava.cabal", 1000, v1),
            ("cassava/0.5.5.0/cassava.cabal", 2000, v2),
            ("cassava/preferred-versions", 2500, pref),
        ],
    );

    assert_eq!(
        idx.latest_preferred_version("cassava"),
        Some(Version::new(vec![0, 5, 4, 1]))
    );

    let _ = std::fs::remove_dir_all(&tmp);
}
