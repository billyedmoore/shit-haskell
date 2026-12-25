use church::build::codegen::{
    generate_autogen_files, render_cabal_macros, render_package_info_module, render_paths_module,
};
use church::cli::{parse_cli, CommandKind};
use church::config::CompilerInfo;
use church::hackage::index::{build_index_from_tar, load_binary_cache, save_binary_cache, HackageIndex};
use church::pkgdb::{parse_conf, InstalledPackage, PackageDb, PackageStack};
use church::solver::provider::{solve_install_plan, CompKey, LocalPackage, SolveRequest, SolveScope};
use church::store::{compute_unit_id, UnitHashInput};
use church::syntax::buildinfo::parse_buildinfo;
use church::syntax::cabal::{parse_cabal, BuildType, EvalEnv};
use church::syntax::project::{bound_allowed, parse_project_str, ProjectConfig};
use church::syntax::version::{Version, VersionRange};
use std::collections::BTreeMap;
use std::path::{Path, PathBuf};

fn fake_compiler(per_module_native: bool) -> CompilerInfo {
    CompilerInfo {
        hsc_bin: PathBuf::from("/usr/bin/hsc"),
        hsc_pkg_bin: None,
        hsc2hs_bin: None,
        hsc_version: Version::new(vec![0, 1, 0]),
        ghc_compat_version: Version::new(vec![9, 12, 2]),
        libdir: PathBuf::from("/tmp/hsc-lib"),
        global_db: PathBuf::from("/tmp/hsc-lib/package.conf.d"),
        per_module_native,
        binary_fingerprint: "deadbeef01234567".into(),
        eval_env: EvalEnv::default(),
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

fn make_tar_index(dir: &Path, entries: &[(&str, u64, &[u8])]) -> PathBuf {
    let tar_path = dir.join("01-index.tar");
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
    tar_path
}

fn open_synthetic_index(dir: &Path, entries: &[(&str, u64, &[u8])], index_state: Option<&str>) -> HackageIndex {
    let hackage_dir = dir.join("packages").join("hackage.haskell.org");
    std::fs::create_dir_all(&hackage_dir).unwrap();
    let _tar_path = make_tar_index(&hackage_dir, entries);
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
    HackageIndex::open(&dirs, false, index_state).unwrap()
}

#[test]
fn cabal_parser_brace_layout_custom_setup_and_impl_hsc() {
    let src = r#"
cabal-version: >= 1.10
name: complex-pkg
version: 2.3.4
build-type: Custom
data-dir: share
data-files: data/**/*.txt

custom-setup
  setup-depends: base >= 4.10 && < 5, Cabal >= 3.0

flag use-new
  default: True
  manual: False

common base-opts
  default-language: Haskell2010
  if impl(hsc >= 0.1)
    cpp-options: -DHSC_BUILD=1

library
  import: base-opts
  exposed-modules: Complex.A, Complex.B
  hs-source-dirs: src
  build-tool-depends: happy:happy >= 1.20, alex:alex >= 3.2
  pkgconfig-depends: zlib >= 1.2
  if flag(use-new)
  {
    build-depends: base >= 4.18 && < 4.22
  }
  else
  {
    build-depends: base >= 4.10 && < 4.18
  }
"#;
    let gpd = parse_cabal(src).unwrap();
    assert_eq!(gpd.name, "complex-pkg");
    assert_eq!(gpd.build_type, BuildType::Custom);
    assert_eq!(gpd.data_dir, "share");
    assert_eq!(gpd.data_files, vec!["data/**/*.txt"]);
    assert_eq!(gpd.custom_setup.as_ref().unwrap().setup_depends.len(), 2);

    let env = EvalEnv::default();
    let lib = gpd.library.as_ref().unwrap().evaluate(&env, &gpd.default_flags());
    assert!(lib.build_info.cpp_options.contains(&"-DHSC_BUILD=1".to_string()));
    assert_eq!(lib.build_info.build_tool_depends.len(), 2);
    assert_eq!(lib.build_info.pkgconfig_depends.len(), 1);
    assert_eq!(lib.build_info.build_depends[0].package, "base");
}

#[test]
fn index_revision_replay_and_binary_cache_roundtrip() {
    let tmp = std::env::temp_dir().join(format!("church-test-idx-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&tmp);
    std::fs::create_dir_all(&tmp).unwrap();

    let rev0 = b"cabal-version: 2.4\nname: foo\nversion: 1.0\nlibrary\n  build-depends: base < 4.19\n";
    let rev1 = b"cabal-version: 2.4\nname: foo\nversion: 1.0\nlibrary\n  build-depends: base < 4.22\n";
    let pkg_json = br#"{"signed":{"targets":{"<repo>/package/foo-1.0.tar.gz":{"hashes":{"sha256":"abcd"},"length":123}}}}"#;
    let tar_path = make_tar_index(
        &tmp,
        &[
            ("foo/1.0/foo.cabal", 1000, rev0),
            ("foo/1.0/package.json", 1000, pkg_json),
            ("foo/1.0/foo.cabal", 2000, rev1),
            ("foo/preferred-versions", 2000, b"foo >= 1.0\n"),
        ],
    );

    let built = build_index_from_tar(&tar_path).unwrap();
    let tar_len = std::fs::metadata(&tar_path).unwrap().len();
    let cache_path = tmp.join("01-index.church-idx");
    save_binary_cache(&cache_path, tar_len, &built).unwrap();
    let reloaded = load_binary_cache(&cache_path, tar_len).unwrap();
    assert_eq!(reloaded["foo"].versions.len(), 1);
    assert_eq!(reloaded["foo"].versions[0].revisions.len(), 2);
    assert_eq!(
        reloaded["foo"].versions[0].tarball_sha256.as_deref(),
        Some("abcd")
    );

    // Verify revision replay at HEAD vs historical index-state
    let idx_head = open_synthetic_index(
        &tmp.join("s1"),
        &[
            ("foo/1.0/foo.cabal", 1_700_000_000, rev0),
            ("foo/1.0/foo.cabal", 1_750_000_000, rev1),
        ],
        None,
    );
    let head_txt = idx_head
        .read_cabal_string("foo", &Version::new(vec![1, 0]))
        .unwrap();
    assert!(head_txt.contains("base < 4.22"));

    let idx_old = open_synthetic_index(
        &tmp.join("s2"),
        &[
            ("foo/1.0/foo.cabal", 1_700_000_000, rev0),
            ("foo/1.0/foo.cabal", 1_750_000_000, rev1),
        ],
        Some("2024-01-01T00:00:00Z"),
    );
    let old_txt = idx_old
        .read_cabal_string("foo", &Version::new(vec![1, 0]))
        .unwrap();
    assert!(old_txt.contains("base < 4.19"));

    let _ = std::fs::remove_dir_all(&tmp);
}

#[test]
fn solver_automatic_flag_flip_and_manual_flag_pin() {
    let tmp = std::env::temp_dir().join(format!("church-test-solver-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&tmp);

    // Package `auto-pkg` defaults `old-base: True` requiring `base < 4.15` (unsatisfiable against 4.21),
    // but flipping `old-base` to `False` requires `base >= 4.15 && < 5` (satisfiable!).
    let auto_cabal = r#"
cabal-version: 2.4
name: auto-pkg
version: 1.0.0
flag old-base
  default: True
  manual: False
library
  if flag(old-base)
    build-depends: base < 4.15
  else
    build-depends: base >= 4.15 && < 5
"#;
    let manual_cabal = r#"
cabal-version: 2.4
name: manual-pkg
version: 1.0.0
flag old-base
  default: True
  manual: True
library
  if flag(old-base)
    build-depends: base < 4.15
  else
    build-depends: base >= 4.15 && < 5
"#;

    let idx = open_synthetic_index(
        &tmp,
        &[
            ("auto-pkg/1.0.0/auto-pkg.cabal", 1000, auto_cabal.as_bytes()),
            ("manual-pkg/1.0.0/manual-pkg.cabal", 1000, manual_cabal.as_bytes()),
        ],
        None,
    );

    let compiler = fake_compiler(false);
    let boot = boot_stack_with_base();
    let project = ProjectConfig::default();

    // Automatic flag MUST flip to False and solve cleanly!
    let plan = solve_install_plan(&SolveRequest {
        local_packages: &[],
        root_targets: vec![("auto-pkg".into(), CompKey::Lib(None), VersionRange::Any)],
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
    let auto_u = plan.units.values().find(|u| u.pkg_name == "auto-pkg").unwrap();
    assert_eq!(auto_u.flags.get("old-base"), Some(&false));

    // Manual flag MUST NOT flip -> solver must report error!
    let err = solve_install_plan(&SolveRequest {
        local_packages: &[],
        root_targets: vec![("manual-pkg".into(), CompKey::Lib(None), VersionRange::Any)],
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
    assert!(err.contains("Could not resolve dependencies"));

    let _ = std::fs::remove_dir_all(&tmp);
}

#[test]
fn solver_rebuilds_installed_version_from_source_when_its_deps_conflict() {
    // gitHUD: the installed parsec-3.1.18.0 depends on the installed bytestring-0.12.2.0, but
    // githud needs `bytestring < 0.12`; cabal-install then builds parsec-3.1.18.0 from Hackage.
    let tmp = std::env::temp_dir().join(format!("church-test-solver-src-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&tmp);
    let lib = |name: &str, ver: &str, deps: &str| {
        format!("cabal-version: 2.4\nname: {name}\nversion: {ver}\nlibrary\n  build-depends: {deps}\n")
    };
    let (bs11, bs12) = (lib("bs", "1.1", "base"), lib("bs", "1.2", "base"));
    let psec = lib("psec", "3.1", "base, bs");
    let app = lib("app", "1.0", "base, bs < 1.2, psec == 3.1");
    let idx = open_synthetic_index(
        &tmp,
        &[
            ("bs/1.1/bs.cabal", 1000, bs11.as_bytes()),
            ("bs/1.2/bs.cabal", 1000, bs12.as_bytes()),
            ("psec/3.1/psec.cabal", 1000, psec.as_bytes()),
            ("app/1.0/app.cabal", 1000, app.as_bytes()),
        ],
        None,
    );
    let mut boot = boot_stack_with_base();
    for (name, ver, deps) in [("bs", "1.2", "base-4.21.0.0"), ("psec", "3.1", "base-4.21.0.0 bs-1.2")] {
        let mut p = InstalledPackage::default();
        p.set("name", name);
        p.set("version", ver);
        p.set("id", format!("{name}-{ver}"));
        p.set("key", format!("{name}-{ver}"));
        p.set("exposed", "True");
        p.set("depends", deps);
        boot.dbs[0].packages.push(p);
    }
    let compiler = fake_compiler(false);
    let project = ProjectConfig::default();
    let solve = |root: &str| {
        solve_install_plan(&SolveRequest {
            local_packages: &[],
            root_targets: vec![(root.into(), CompKey::Lib(None), VersionRange::Any)],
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
        .unwrap()
    };
    let plan = solve("app");
    let unit = |p: &str| plan.units.values().find(|u| u.pkg_name == p).unwrap();
    assert_eq!(unit("bs").version, Version::new(vec![1, 1]));
    assert_eq!(unit("psec").version, Version::new(vec![3, 1]));
    assert_ne!(unit("psec").style, church::solver::plan::UnitStyle::PreExisting, "psec must be rebuilt");

    // Without the conflict the installed instance is still preferred.
    let plan = solve("psec");
    let p = plan.units.values().find(|u| u.pkg_name == "psec").unwrap();
    assert_eq!(p.style, church::solver::plan::UnitStyle::PreExisting);
    let _ = std::fs::remove_dir_all(&tmp);
}

#[test]
fn solver_prefers_the_cabal_version_ghc_bundles() {
    // stylish-haskell: cabal-install with GHC 9.12.2 uses the installed Cabal-3.14.1.0, not the
    // newest Cabal on Hackage; hsc builds Cabal from source, so church prefers GHC's version.
    let tmp = std::env::temp_dir().join(format!("church-test-solver-bundled-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&tmp);
    let lib = |name: &str, ver: &str, deps: &str| {
        format!("cabal-version: 2.4\nname: {name}\nversion: {ver}\nlibrary\n  build-depends: {deps}\n")
    };
    let (c314, c318) = (lib("Cabal", "3.14.1.0", "base"), lib("Cabal", "3.18.2.0", "base"));
    let (app, newer) = (lib("app", "1.0", "base, Cabal >= 3.10"), lib("newer", "1.0", "base, Cabal >= 3.16"));
    let idx = open_synthetic_index(
        &tmp,
        &[
            ("Cabal/3.14.1.0/Cabal.cabal", 1000, c314.as_bytes()),
            ("Cabal/3.18.2.0/Cabal.cabal", 1000, c318.as_bytes()),
            ("app/1.0/app.cabal", 1000, app.as_bytes()),
            ("newer/1.0/newer.cabal", 1000, newer.as_bytes()),
        ],
        None,
    );
    let boot = boot_stack_with_base();
    let compiler = fake_compiler(false);
    let project = ProjectConfig::default();
    let cabal_of = |root: &str| {
        let plan = solve_install_plan(&SolveRequest {
            local_packages: &[],
            root_targets: vec![(root.into(), CompKey::Lib(None), VersionRange::Any)],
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
        plan.units.values().find(|u| u.pkg_name == "Cabal").unwrap().version.clone()
    };
    assert_eq!(cabal_of("app"), Version::new(vec![3, 14, 1, 0]));
    // A package that needs a newer Cabal still gets one.
    assert_eq!(cabal_of("newer"), Version::new(vec![3, 18, 2, 0]));
    let _ = std::fs::remove_dir_all(&tmp);
}

#[test]
fn solver_test_suite_cycle_avoidance_and_sublib_pinning() {
    let tmp = std::env::temp_dir().join(format!("church-test-cycle-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&tmp);

    // Classic Haskell cycle: `mylib:test:spec` -> `helper` -> `mylib` (main lib),
    // PLUS sublibrary `mylib:internal` pinned to exact same version as `mylib`!
    let mylib_cabal = r#"
cabal-version: 3.0
name: mylib
version: 1.0.0
library
  build-depends: base >= 4.18, mylib:internal
library internal
  build-depends: base >= 4.18
test-suite spec
  type: exitcode-stdio-1.0
  main-is: Spec.hs
  build-depends: base, mylib, helper
"#;
    let helper_cabal = r#"
cabal-version: 2.4
name: helper
version: 0.5.0
library
  build-depends: base >= 4.18, mylib >= 1.0
"#;

    let idx = open_synthetic_index(
        &tmp,
        &[("helper/0.5.0/helper.cabal", 1000, helper_cabal.as_bytes())],
        None,
    );
    let lp = LocalPackage {
        dir: tmp.join("mylib"),
        cabal_file: tmp.join("mylib/mylib.cabal"),
        gpd: parse_cabal(mylib_cabal).unwrap(),
        cabal_hash: "0123456789abcdef".into(),
    };

    let compiler = fake_compiler(false);
    let boot = boot_stack_with_base();
    let project = ProjectConfig::default();

    let plan = solve_install_plan(&SolveRequest {
        local_packages: &[lp],
        root_targets: vec![("mylib".into(), CompKey::Test("spec".into()), VersionRange::Any)],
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

    // Verify topological order: mylib:internal before mylib:lib before helper before mylib:test:spec
    let pos = |pkg: &str, comp: CompKey| {
        plan.order
            .iter()
            .position(|uid| {
                let u = &plan.units[uid];
                u.pkg_name == pkg && u.comp == comp
            })
            .unwrap()
    };
    assert!(pos("mylib", CompKey::Lib(Some("internal".into()))) < pos("mylib", CompKey::Lib(None)));
    assert!(pos("mylib", CompKey::Lib(None)) < pos("helper", CompKey::Lib(None)));
    assert!(pos("helper", CompKey::Lib(None)) < pos("mylib", CompKey::Test("spec".into())));

    let _ = std::fs::remove_dir_all(&tmp);
}

#[test]
fn solver_cabal_pre34_unqualified_internal_sublib() {
    let tmp = std::env::temp_dir().join(format!("church-test-unqual-sublib-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&tmp);

    let compiler = fake_compiler(false);
    let boot = boot_stack_with_base();
    let project = ProjectConfig::default();

    for (ver, pkg, sub) in [("2.4", "mydoc", "xml-light"), ("3.0", "mylib30", "grammar")] {
        let cabal = format!(
            "cabal-version: {ver}\nname: {pkg}\nversion: 1.0\nlibrary {sub}\n  build-depends: base >= 4.18\nlibrary\n  build-depends: base >= 4.18, {sub}\n"
        );
        let lp = LocalPackage {
            dir: tmp.join(pkg),
            cabal_file: tmp.join(format!("{pkg}/{pkg}.cabal")),
            gpd: parse_cabal(&cabal).unwrap(),
            cabal_hash: format!("hash-{pkg}"),
        };

        let plan = solve_install_plan(&SolveRequest {
            local_packages: &[lp],
            root_targets: vec![(pkg.into(), CompKey::Lib(None), VersionRange::Any)],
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

        let pos = |comp: CompKey| {
            plan.order
                .iter()
                .position(|uid| {
                    let u = &plan.units[uid];
                    u.pkg_name == pkg && u.comp == comp
                })
                .unwrap()
        };
        let sub_idx = pos(CompKey::Lib(Some(sub.into())));
        let main_idx = pos(CompKey::Lib(None));
        assert!(sub_idx < main_idx, "expected {pkg}:{sub} before {pkg}:lib");
        let main_uid = &plan.order[main_idx];
        let sub_uid = &plan.order[sub_idx];
        assert!(plan.units[main_uid].depends.contains(sub_uid));
    }

    let _ = std::fs::remove_dir_all(&tmp);
}

#[test]
fn autogen_and_store_hashing_and_cli_and_buildinfo() {
    let gpd = parse_cabal(
        "cabal-version: 3.0\nname: my-app\nversion: 1.4.2\nsynopsis: Demo\nlibrary\n  build-depends: base\n",
    )
    .unwrap();
    let compiler_wp = fake_compiler(false);
    let compiler_pm = fake_compiler(true);

    let mut deps = BTreeMap::new();
    deps.insert("base".into(), Version::new(vec![4, 21, 0, 0]));
    deps.insert("text-short".into(), Version::new(vec![0, 1, 6]));

    let macros = render_cabal_macros(&gpd, "my-app-1.4.2-abc", &deps, &compiler_wp);
    assert!(macros.contains("MIN_VERSION_base"));
    assert!(macros.contains("MIN_VERSION_text_short"));
    assert!(macros.contains("CURRENT_PACKAGE_VERSION \"1.4.2\""));

    // Like Cabal, the generated header also covers the package itself: an executable that does not
    // depend on its own library still sees `VERSION_<pkg>` (hjsmin).
    assert!(!macros.contains("VERSION_my_app"));
    let autogen = std::env::temp_dir().join(format!("church-autogen-{}", std::process::id()));
    let h = generate_autogen_files(&autogen, &gpd, "my-app-1.4.2-abc", &deps, &compiler_wp, Path::new("/p"), Path::new("/p/share")).unwrap();
    let written = std::fs::read_to_string(h).unwrap();
    assert!(written.contains("#define VERSION_my_app \"1.4.2\""));
    assert!(written.contains("#define MIN_VERSION_my_app(major1,major2,minor)"));
    let _ = std::fs::remove_dir_all(&autogen);

    let paths = render_paths_module(&gpd, "my_app", Path::new("/store/u"), Path::new("/store/u/share"));
    assert!(paths.contains("module Paths_my_app"));
    assert!(paths.contains("my_app_datadir"));
    assert!(paths.contains("getDataFileName"));

    let pinfo = render_package_info_module(&gpd, "my_app");
    assert!(pinfo.contains("module PackageInfo_my_app"));

    // Whole-program library Unit IDs are optimization-independent; per-module library Unit IDs depend on -O!
    let flags = BTreeMap::new();
    let id_wp_o0 = compute_unit_id(&UnitHashInput {
        pkg_name: "foo",
        version: "1.0",
        comp_kind: "lib",
        comp_name: None,
        source_digest: "abc",
        flags: &flags,
        dep_unit_ids: &[],
        tool_unit_ids: &[],
        compiler: &compiler_wp,
        backend: "native",
        opt_level: 0,
        extra_ghc_opts: &[],
    });
    let id_wp_o2 = compute_unit_id(&UnitHashInput {
        pkg_name: "foo",
        version: "1.0",
        comp_kind: "lib",
        comp_name: None,
        source_digest: "abc",
        flags: &flags,
        dep_unit_ids: &[],
        tool_unit_ids: &[],
        compiler: &compiler_wp,
        backend: "native",
        opt_level: 2,
        extra_ghc_opts: &[],
    });
    assert_eq!(id_wp_o0, id_wp_o2);

    let id_pm_o0 = compute_unit_id(&UnitHashInput {
        pkg_name: "foo",
        version: "1.0",
        comp_kind: "lib",
        comp_name: None,
        source_digest: "abc",
        flags: &flags,
        dep_unit_ids: &[],
        tool_unit_ids: &[],
        compiler: &compiler_pm,
        backend: "native",
        opt_level: 0,
        extra_ghc_opts: &[],
    });
    let id_pm_o2 = compute_unit_id(&UnitHashInput {
        pkg_name: "foo",
        version: "1.0",
        comp_kind: "lib",
        comp_name: None,
        source_digest: "abc",
        flags: &flags,
        dep_unit_ids: &[],
        tool_unit_ids: &[],
        compiler: &compiler_pm,
        backend: "native",
        opt_level: 2,
        extra_ghc_opts: &[],
    });
    assert_ne!(id_pm_o0, id_pm_o2);

    // CLI aliases & argv[0] detection
    let cli = parse_cli(
        "/usr/local/bin/cabal",
        vec![
            "v2-build".into(),
            "-j4".into(),
            "-O2".into(),
            "--allow-newer=base,ghc-prim".into(),
            "exe:demo".into(),
        ],
    )
    .unwrap();
    assert!(cli.invoked_as_cabal);
    assert_eq!(cli.command, CommandKind::Build);
    assert_eq!(cli.jobs, Some(4));
    assert_eq!(cli.optimization, Some(2));
    assert!(bound_allowed(&cli.allow_newer, "anything", "base"));
    assert_eq!(cli.targets, vec!["exe:demo"]);

    assert!(parse_cli("church", vec!["v1-install".into()]).is_err());

    // .buildinfo parsing
    let hbi = parse_buildinfo("extra-libraries: z\ncc-options: -DUSE_ZLIB\n").unwrap();
    assert_eq!(hbi.default_lib.unwrap().extra_libraries, vec!["z"]);

    // Project parsing & pkgdb roundtrip
    let pcfg = parse_project_str("packages: ./*.cabal\nallow-newer: all\n", None).unwrap();
    assert!(bound_allowed(&pcfg.allow_newer, "a", "b"));
    let parsed_conf = parse_conf("name: x\nversion: 1.0\nid: x-1.0\n").unwrap();
    assert_eq!(parsed_conf[0].id(), "x-1.0");
}

fn ghc_api_fixture(tmp: &Path, test_deps: &str, extra: &[(&str, u64, &[u8])]) -> (HackageIndex, LocalPackage) {
    // A Hackage `ghc` upload that would *look* solvable against our fake boot DB.
    let ghc_cabal = "cabal-version: 2.4\nname: ghc\nversion: 9.12.2\nlibrary\n  build-depends: base >= 4.18\n";
    let doctest_cabal =
        "cabal-version: 2.4\nname: doctest\nversion: 0.24.0\nlibrary\n  build-depends: base >= 4.18, ghc >= 9.0\n";
    let mylib_cabal = format!(
        "cabal-version: 3.0\nname: mylib\nversion: 1.0.0\nlibrary\n  build-depends: base >= 4.18\n\
         test-suite doctests\n  type: exitcode-stdio-1.0\n  main-is: Doctests.hs\n  build-depends: {test_deps}\n\
         test-suite unit\n  type: exitcode-stdio-1.0\n  main-is: Unit.hs\n  build-depends: base, mylib\n"
    );
    let mut entries: Vec<(&str, u64, &[u8])> = vec![
        ("ghc/9.12.2/ghc.cabal", 1000, ghc_cabal.as_bytes()),
        ("doctest/0.24.0/doctest.cabal", 1000, doctest_cabal.as_bytes()),
    ];
    entries.extend_from_slice(extra);
    let idx = open_synthetic_index(tmp, &entries, None);
    let lp = LocalPackage {
        dir: tmp.join("mylib"),
        cabal_file: tmp.join("mylib/mylib.cabal"),
        gpd: parse_cabal(&mylib_cabal).unwrap(),
        cabal_hash: "0123456789abcdef".into(),
    };
    (idx, lp)
}

fn solve_ghc_api(
    tmp: &Path,
    idx: &HackageIndex,
    lp: &LocalPackage,
    roots: Vec<(String, CompKey, VersionRange)>,
) -> Result<church::solver::plan::InstallPlan, church::solver::provider::SolveFailure> {
    let compiler = fake_compiler(false);
    let boot = boot_stack_with_base();
    let project = parse_project_str("packages: .\ntests: True\n", None).unwrap();
    church::solver::provider::solve_install_plan_detailed(&SolveRequest {
        local_packages: std::slice::from_ref(lp),
        root_targets: roots,
        project: &project,
        compiler: &compiler,
        boot_db: &boot,
        index: Some(idx),
        dist_dir: &tmp.join("dist"),
        backend: "native",
        opt_level: 1,
        extra_ghc_opts: &[],
        scope: SolveScope::Main,
    })
}

fn ghc_api_roots() -> Vec<(String, CompKey, VersionRange)> {
    vec![
        ("mylib".into(), CompKey::Lib(None), VersionRange::Any),
        ("mylib".into(), CompKey::Test("doctests".into()), VersionRange::Any),
        ("mylib".into(), CompKey::Test("unit".into()), VersionRange::Any),
    ]
}

/// `ghc` / `ghci` (the GHC API) are never rebuilt from Hackage, as in cabal-install. hsc ships no
/// GHC API, so a test suite that reaches it through `doctest` must fail with a short, plain note
/// (naming `doctest`), and the failure must point at exactly the offending root component.
#[test]
fn solver_ghc_api_is_not_reinstallable() {
    use church::commands::{ghc_api_stanzas_to_skip, project_stanzas_to_drop};

    let tmp = std::env::temp_dir().join(format!("church-test-ghc-api-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&tmp);
    let (idx, lp) = ghc_api_fixture(&tmp, "base, mylib, doctest", &[]);

    let lib_only = vec![("mylib".into(), CompKey::Lib(None), VersionRange::Any)];
    assert!(solve_ghc_api(&tmp, &idx, &lp, lib_only).is_ok());

    let f = solve_ghc_api(&tmp, &idx, &lp, ghc_api_roots()).unwrap_err();
    let g = f.ghc_api.clone().expect("GHC API cause not detected");
    assert_eq!(g.users, vec!["doctest".to_string()]);
    let second_line = f.message.lines().nth(1).unwrap();
    assert!(second_line.contains("GHC API") && second_line.contains("doctest"), "{}", f.message);

    // Only the doctest suite is skipped, never the library or the unrelated `unit` suite.
    let skip = ghc_api_stanzas_to_skip(&f, true, false, &[]);
    assert_eq!(skip, vec![("mylib".to_string(), CompKey::Test("doctests".into()))]);
    let roots: Vec<_> = ghc_api_roots().into_iter().filter(|(p, c, _)| !skip.contains(&(p.clone(), c.clone()))).collect();
    let plan = solve_ghc_api(&tmp, &idx, &lp, roots).unwrap();
    assert!(plan.units.values().all(|u| u.pkg_name != "ghc" && u.pkg_name != "doctest"));

    // Only stanzas enabled by cabal.project may be dropped, never ones asked for explicitly.
    let project = parse_project_str("packages: .\ntests: True\n", None).unwrap();
    let cli = |args: &[&str]| parse_cli("church", args.iter().map(|s| s.to_string()).collect()).unwrap();
    assert_eq!(project_stanzas_to_drop(&cli(&["build"]), &project, true, false), (true, false));
    assert_eq!(project_stanzas_to_drop(&cli(&["build", "mylib"]), &project, true, false), (true, false));
    assert_eq!(project_stanzas_to_drop(&cli(&["build", "--enable-tests"]), &project, true, false), (false, false));
    assert_eq!(project_stanzas_to_drop(&cli(&["build", "test:doctests"]), &project, true, false), (false, false));
    assert_eq!(project_stanzas_to_drop(&cli(&["test"]), &project, true, false), (false, false));
    assert_eq!(project_stanzas_to_drop(&cli(&["build"]), &ProjectConfig::default(), true, false), (false, false));

    let _ = std::fs::remove_dir_all(&tmp);
}

/// A bare `build-depends: ghc` (any version) makes pubgrub word the report differently
/// ("no available version for ghc"); detection walks the derivation tree, so it still works.
#[test]
fn solver_ghc_api_detected_for_unbounded_dependency() {
    let tmp = std::env::temp_dir().join(format!("church-test-ghc-bare-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&tmp);
    let (idx, lp) = ghc_api_fixture(&tmp, "base, mylib, ghc", &[]);
    let f = solve_ghc_api(&tmp, &idx, &lp, ghc_api_roots()).unwrap_err();
    let g = f.ghc_api.clone().expect("GHC API cause not detected for bare `ghc`");
    assert_eq!(g.users, vec!["mylib".to_string()]);
    assert!(g.root_components.contains(&("mylib".to_string(), CompKey::Test("doctests".into()))));
    assert!(!g.root_components.contains(&("mylib".to_string(), CompKey::Test("unit".into()))));
    assert!(f.message.lines().nth(1).unwrap().contains("GHC API"), "{}", f.message);
    let _ = std::fs::remove_dir_all(&tmp);
}

/// A `ghc` dependency behind an automatic flag: the solver flips the flag off and solves.
#[test]
fn solver_flips_automatic_flag_away_from_ghc_api() {
    let tmp = std::env::temp_dir().join(format!("church-test-ghc-flag-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&tmp);
    let plugin_cabal = "cabal-version: 2.4\nname: maybe-plugin\nversion: 1.0.0\n\
        flag ghc-plugin\n  default: True\n  manual: False\n\
        library\n  build-depends: base >= 4.18\n  if flag(ghc-plugin)\n    build-depends: ghc >= 9.0\n";
    let (idx, lp) = ghc_api_fixture(
        &tmp,
        "base, mylib, maybe-plugin",
        &[("maybe-plugin/1.0.0/maybe-plugin.cabal", 1000, plugin_cabal.as_bytes())],
    );
    let plan = solve_ghc_api(&tmp, &idx, &lp, ghc_api_roots()).unwrap();
    let u = plan.units.values().find(|u| u.pkg_name == "maybe-plugin").unwrap();
    assert_eq!(u.flags.get("ghc-plugin"), Some(&false));
    assert!(plan.units.values().all(|u| u.pkg_name != "ghc"));
    let _ = std::fs::remove_dir_all(&tmp);
}

#[test]
fn solver_prefers_installed_boot_packages_over_automatic_flag_default() {
    // Reproduces mega-sdist: `path-0.10.0` defaults `flag os-string` to False (`filepath < 1.5`),
    // while `tar-0.7.2.0` depends on `filepath >= 1.4.100 && < 1.6`, `directory`, and `os-string`.
    // The solver must choose the installed boot `filepath-1.5.4.0`, `directory-1.3.9.0`, and
    // `os-string-2.0.7` (flipping `path`'s automatic `os-string` flag to True) instead of
    // deciding the flag default first and reinstalling `filepath-1.4.301.0` + `directory` from
    // Hackage. An explicit `filepath < 1.5` consumer must still backtrack and reinstall cleanly.
    let tmp = std::env::temp_dir().join(format!("church-test-boot-flag-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&tmp);
    let lib = |name: &str, ver: &str, deps: &str| {
        format!("cabal-version: 2.4\nname: {name}\nversion: {ver}\nlibrary\n  build-depends: {deps}\n")
    };
    let os206 = lib("os-string", "2.0.6", "base");
    let os207 = lib("os-string", "2.0.7", "base");
    let fp14 = lib("filepath", "1.4.301.0", "base");
    let fp15 = lib("filepath", "1.5.4.0", "base, os-string >= 2.0 && < 2.1");
    let dir138 = lib("directory", "1.3.8.5", "base, filepath >= 1.4 && < 1.5");
    let dir139 = lib("directory", "1.3.9.0", "base, filepath >= 1.5 && < 1.6, os-string >= 2.0");
    let path_cabal = "\
cabal-version: 2.4
name: path
version: 0.10.0
flag os-string
  default: False
  manual: False
library
  build-depends: base >= 4.18
  if flag(os-string)
    build-depends: filepath >= 1.5 && < 1.6
  else
    build-depends: filepath >= 1.4.100 && < 1.5
";
    let tar_cabal = lib(
        "tar",
        "0.7.2.0",
        "base, filepath >= 1.4.100 && < 1.6, directory >= 1.3, os-string >= 2.0 && < 2.1",
    );
    let app_cabal = lib("mega", "1.0.0", "base, path >= 0.10, tar >= 0.7");
    let legacy_cabal = lib("legacy", "1.0.0", "base, path >= 0.10, tar >= 0.7, filepath < 1.5");
    let idx = open_synthetic_index(
        &tmp,
        &[
            ("os-string/2.0.6/os-string.cabal", 1000, os206.as_bytes()),
            ("os-string/2.0.7/os-string.cabal", 1000, os207.as_bytes()),
            ("filepath/1.4.301.0/filepath.cabal", 1000, fp14.as_bytes()),
            ("filepath/1.5.4.0/filepath.cabal", 1000, fp15.as_bytes()),
            ("directory/1.3.8.5/directory.cabal", 1000, dir138.as_bytes()),
            ("directory/1.3.9.0/directory.cabal", 1000, dir139.as_bytes()),
            ("path/0.10.0/path.cabal", 1000, path_cabal.as_bytes()),
            ("tar/0.7.2.0/tar.cabal", 1000, tar_cabal.as_bytes()),
            ("mega/1.0.0/mega.cabal", 1000, app_cabal.as_bytes()),
            ("legacy/1.0.0/legacy.cabal", 1000, legacy_cabal.as_bytes()),
        ],
        None,
    );
    let mut boot = boot_stack_with_base();
    for (name, ver, deps) in [
        ("os-string", "2.0.7", "base-4.21.0.0"),
        ("filepath", "1.5.4.0", "base-4.21.0.0 os-string-2.0.7"),
        ("directory", "1.3.9.0", "base-4.21.0.0 filepath-1.5.4.0 os-string-2.0.7"),
    ] {
        let mut p = InstalledPackage::default();
        p.set("name", name);
        p.set("version", ver);
        p.set("id", format!("{name}-{ver}"));
        p.set("key", format!("{name}-{ver}"));
        p.set("exposed", "True");
        p.set("depends", deps);
        boot.dbs[0].packages.push(p);
    }
    let compiler = fake_compiler(false);
    let project = ProjectConfig::default();
    let solve = |root: &str| {
        solve_install_plan(&SolveRequest {
            local_packages: &[],
            root_targets: vec![(root.into(), CompKey::Lib(None), VersionRange::Any)],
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
        .unwrap()
    };

    // With no conflicting bound, all three boot packages remain PreExisting and `os-string` flips True.
    let plan = solve("mega");
    let unit = |p: &str| plan.units.values().find(|u| u.pkg_name == p).unwrap();
    assert_eq!(unit("filepath").version, Version::new(vec![1, 5, 4, 0]));
    assert_eq!(unit("filepath").style, church::solver::plan::UnitStyle::PreExisting);
    assert_eq!(unit("directory").version, Version::new(vec![1, 3, 9, 0]));
    assert_eq!(unit("directory").style, church::solver::plan::UnitStyle::PreExisting);
    assert_eq!(unit("os-string").version, Version::new(vec![2, 0, 7]));
    assert_eq!(unit("os-string").style, church::solver::plan::UnitStyle::PreExisting);
    assert_eq!(unit("path").flags.get("os-string"), Some(&true));

    // When a package genuinely requires `filepath < 1.5`, backtracking still reinstalls cleanly.
    let plan = solve("legacy");
    let unit = |p: &str| plan.units.values().find(|u| u.pkg_name == p).unwrap();
    assert_eq!(unit("filepath").version, Version::new(vec![1, 4, 301, 0]));
    assert_ne!(unit("filepath").style, church::solver::plan::UnitStyle::PreExisting);
    assert_eq!(unit("path").flags.get("os-string"), Some(&false));

    let _ = std::fs::remove_dir_all(&tmp);
}

#[test]
fn solver_prefers_direct_target_deps_over_transitive_leaves() {
    // Reproduces hsendxmpp -> pontarius-xmpp + tls:
    // `hsendxmpp` directly depends on `pontarius-xmpp` and `tls >= 1.5.5 && < 2.2`, while
    // `pontarius-xmpp-0.5.7.2` depends on `tls >= 1.3.9` and `crypton-x509-system >= 1.4`.
    // Because `crypton-x509-system` has fewer candidate versions than `tls`, pure domain-size
    // ordering would choose `crypton-x509-system-1.10.3` first (pulling `crypton-x509 >= 1.11`)
    // and force `tls` to downgrade to legacy `1.6.0` (`x509-store` instead of `crypton-x509-store`).
    // Prioritizing direct target dependencies (tier 2) ahead of transitive leaves (tier 3) lets
    // `tls-2.1.14` win and selects the matching `crypton-x509-system-1.6.8`.
    let tmp = std::env::temp_dir().join(format!(
        "church-test-direct-dep-priority-{}",
        std::process::id()
    ));
    let _ = std::fs::remove_dir_all(&tmp);
    let lib = |name: &str, ver: &str, deps: &str| {
        format!(
            "cabal-version: 2.4\nname: {name}\nversion: {ver}\nlibrary\n  build-depends: {deps}\n"
        )
    };
    let x509_store = lib("x509-store", "1.6.9", "base");
    let cx509_17 = lib("crypton-x509", "1.7.7", "base");
    let cx509_111 = lib("crypton-x509", "1.11.0", "base");
    let cstore_16 = lib(
        "crypton-x509-store",
        "1.6.14",
        "base, crypton-x509 >= 1.7 && < 1.8",
    );
    let cstore_110 = lib(
        "crypton-x509-store",
        "1.10.2",
        "base, crypton-x509 >= 1.11",
    );
    let csys_16 = lib(
        "crypton-x509-system",
        "1.6.8",
        "base, crypton-x509 >= 1.7 && < 1.8, crypton-x509-store >= 1.6 && < 1.7",
    );
    let csys_110 = lib(
        "crypton-x509-system",
        "1.10.3",
        "base, crypton-x509 >= 1.11, crypton-x509-store >= 1.10",
    );
    let tls_16 = lib("tls", "1.6.0", "base, x509-store >= 1.6");
    let tls_modern = |ver: &str| {
        lib(
            "tls",
            ver,
            "base, crypton-x509 >= 1.7 && < 1.8, crypton-x509-store >= 1.6 && < 1.7",
        )
    };
    let tls_17 = tls_modern("1.7.0");
    let tls_19 = tls_modern("1.9.0");
    let tls_20 = tls_modern("2.0.0");
    let tls_21 = tls_modern("2.1.14");
    let xmpp = lib(
        "pontarius-xmpp",
        "0.5.7.2",
        "base, tls >= 1.3.9, crypton-x509-system >= 1.4",
    );
    let hsendxmpp = lib(
        "hsendxmpp",
        "0.1.3.3",
        "base, pontarius-xmpp >= 0.4.5 && < 0.6, tls >= 1.5.5 && < 2.2",
    );
    let legacy_tls = lib(
        "legacy-tls",
        "1.0.0",
        "base, pontarius-xmpp >= 0.4.5 && < 0.6, tls >= 1.5.5 && < 1.7",
    );

    let idx = open_synthetic_index(
        &tmp,
        &[
            ("x509-store/1.6.9/x509-store.cabal", 1000, x509_store.as_bytes()),
            ("crypton-x509/1.7.7/crypton-x509.cabal", 1000, cx509_17.as_bytes()),
            ("crypton-x509/1.11.0/crypton-x509.cabal", 1000, cx509_111.as_bytes()),
            (
                "crypton-x509-store/1.6.14/crypton-x509-store.cabal",
                1000,
                cstore_16.as_bytes(),
            ),
            (
                "crypton-x509-store/1.10.2/crypton-x509-store.cabal",
                1000,
                cstore_110.as_bytes(),
            ),
            (
                "crypton-x509-system/1.6.8/crypton-x509-system.cabal",
                1000,
                csys_16.as_bytes(),
            ),
            (
                "crypton-x509-system/1.10.3/crypton-x509-system.cabal",
                1000,
                csys_110.as_bytes(),
            ),
            ("tls/1.6.0/tls.cabal", 1000, tls_16.as_bytes()),
            ("tls/1.7.0/tls.cabal", 1000, tls_17.as_bytes()),
            ("tls/1.9.0/tls.cabal", 1000, tls_19.as_bytes()),
            ("tls/2.0.0/tls.cabal", 1000, tls_20.as_bytes()),
            ("tls/2.1.14/tls.cabal", 1000, tls_21.as_bytes()),
            ("pontarius-xmpp/0.5.7.2/pontarius-xmpp.cabal", 1000, xmpp.as_bytes()),
            ("hsendxmpp/0.1.3.3/hsendxmpp.cabal", 1000, hsendxmpp.as_bytes()),
            ("legacy-tls/1.0.0/legacy-tls.cabal", 1000, legacy_tls.as_bytes()),
        ],
        None,
    );
    let boot = boot_stack_with_base();
    let compiler = fake_compiler(false);
    let project = ProjectConfig::default();
    let solve = |root: &str| {
        solve_install_plan(&SolveRequest {
            local_packages: &[],
            root_targets: vec![(root.into(), CompKey::Lib(None), VersionRange::Any)],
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
        .unwrap()
    };

    let plan = solve("hsendxmpp");
    let unit = |p: &str| plan.units.values().find(|u| u.pkg_name == p).unwrap();
    assert_eq!(unit("tls").version, Version::new(vec![2, 1, 14]));
    assert_eq!(
        unit("crypton-x509-system").version,
        Version::new(vec![1, 6, 8])
    );
    assert_eq!(
        unit("crypton-x509-store").version,
        Version::new(vec![1, 6, 14])
    );
    assert!(plan.units.values().all(|u| u.pkg_name != "x509-store"));

    // Explicit legacy bound (`tls < 1.7`) still resolves cleanly.
    let plan = solve("legacy-tls");
    let unit = |p: &str| plan.units.values().find(|u| u.pkg_name == p).unwrap();
    assert_eq!(unit("tls").version, Version::new(vec![1, 6, 0]));
    assert_eq!(unit("x509-store").version, Version::new(vec![1, 6, 9]));

    let _ = std::fs::remove_dir_all(&tmp);
}
