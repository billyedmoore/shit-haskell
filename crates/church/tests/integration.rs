use church::build::codegen::{
    render_cabal_macros, render_package_info_module, render_paths_module,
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
