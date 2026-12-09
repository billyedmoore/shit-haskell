//! Integration tests covering complex real-world multi-package, Custom-Setup,
//! C-FFI, `hsc2hs`, conditional `cabal.project`, and incremental-build fixes.

use church::build::cbits::compile_native_sources;
use church::build::codegen::render_cabal_macros_hsc2hs;
use church::build::fingerprint::ComponentFingerprint;
use church::build::simple::make_package_conf;
use church::cli::CommandKind;
use church::commands::{effective_project_compiler, resolve_targets_with_env};
use church::config::CompilerInfo;
use church::pkgdb::{parse_conf, PackageStack};
use church::solver::plan::{PlanUnit, UnitStyle};
use church::solver::provider::{CompKey, LocalPackage};
use church::syntax::cabal::{parse_cabal, BuildInfo, EvalEnv};
use church::syntax::project::{parse_project_str, ProjectConfig};
use church::syntax::version::Version;
use std::collections::{BTreeMap, BTreeSet};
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
        eval_env: EvalEnv::default(),
    }
}

#[test]
fn make_package_conf_cabal_field_grammar_compat() {
    let cabal = r#"
cabal-version: 3.0
name: my-pkg
version: 1.2.3
license: BSD-3-Clause

library internal
  exposed-modules: MyPkg.Internal
  other-modules: MyPkg.HiddenA, MyPkg.HiddenB, MyPkg.HiddenC
  build-depends: base
"#;
    let gpd = parse_cabal(cabal).unwrap();
    let unit = PlanUnit {
        unit_id: "my-pkg-1.2.3-internal-abcdef01".into(),
        pkg_name: "my-pkg".into(),
        version: Version::new(vec![1, 2, 3]),
        comp: CompKey::Lib(Some("internal".into())),
        style: UnitStyle::Store,
        local_dir: None,
        gpd: Some(gpd.clone()),
        flags: BTreeMap::new(),
        depends: vec!["base-4.21.0.0".into()],
        tool_depends: vec![],
        bin_path: None,
    };
    let mut bi = BuildInfo::default();
    bi.other_modules = vec![
        "MyPkg.HiddenA".into(),
        "MyPkg.HiddenB".into(),
        "MyPkg.HiddenC".into(),
    ];
    let stack = PackageStack { dbs: vec![] };
    let inc_dirs = vec![
        "${pkgroot}/../my-pkg/include".into(),
        "${pkgroot}/../my-pkg/cbits".into(),
    ];
    let conf = make_package_conf(
        &unit,
        &gpd,
        &bi,
        &["MyPkg.Internal".into()],
        &[],
        "private",
        &stack,
        "${pkgroot}/../my-pkg/lib",
        &inc_dirs,
        Some("HSmy-pkg-1.2.3-internal".into()),
    );

    // 1. `hidden-modules` MUST be space-separated (no commas) for Cabal's InstalledPackageInfo FieldGrammar.
    let hidden = conf.get("hidden-modules").unwrap();
    assert!(!hidden.contains(','), "hidden-modules must not contain commas: {hidden}");
    assert_eq!(hidden, "MyPkg.HiddenA MyPkg.HiddenB MyPkg.HiddenC");

    // 2. Sublibrary uses `lib-name` (not `library-name`) and `package-name`.
    assert_eq!(conf.get("name"), Some("z-my-pkg-z-internal"));
    assert_eq!(conf.get("package-name"), Some("my-pkg"));
    assert_eq!(conf.get("lib-name"), Some("internal"));
    assert_eq!(conf.get("library-name"), None);

    // 3. `abi` MUST be a 32-character lowercase hexadecimal string.
    let abi = conf.get("abi").unwrap();
    assert_eq!(abi.len(), 32);
    assert!(abi.chars().all(|c| c.is_ascii_hexdigit()));

    // 4. Multiple `include-dirs` are preserved and round-trip cleanly.
    let rendered = conf.render();
    let parsed_vec = parse_conf(&rendered).unwrap();
    let parsed = &parsed_vec[0];
    assert_eq!(parsed.get("lib-name"), Some("internal"));
    assert_eq!(
        parsed.get("hidden-modules"),
        Some("MyPkg.HiddenA MyPkg.HiddenB MyPkg.HiddenC")
    );
    let parsed_incs = parsed.list("include-dirs");
    assert_eq!(parsed_incs.len(), 2);

    // 5. Absolute include dirs (a `configure`-written `.buildinfo`, pkg-config) are registered
    //    too, as Cabal does, so dependents find e.g. `libpq-fe.h` (postgresql-libpq-configure).
    bi.include_dirs = vec!["/usr/include/postgresql".into(), "cbits".into()];
    let conf = make_package_conf(&unit, &gpd, &bi, &[], &[], "public", &stack, "${pkgroot}/l", &inc_dirs, None);
    let incs = conf.list("include-dirs");
    assert_eq!(incs[0], "/usr/include/postgresql");
    assert_eq!(incs.len(), 3, "{incs:?}");
}

#[test]
fn cabal_project_flags_disable_opt_program_opts_and_conditionals() {
    let text = r#"
packages: .
          sub-a/

flags: +executable -debug

disable-optimization: True

program-options
  ghc-options: -fhide-source-paths -Wall

if os(linux)
  packages: linux-only/
elif os(windows)
  packages: windows-only/
else
  packages: other-os/

if arch(wasm32)
  packages: wasm-only/
else
  constraints: foo >= 1.0
"#;
    let cfg = parse_project_str(text, Some(Path::new("/tmp/proj"))).unwrap();

    assert_eq!(cfg.default_flags.get("executable"), Some(&true));
    assert_eq!(cfg.default_flags.get("debug"), Some(&false));
    assert_eq!(cfg.optimization, Some(0));
    assert_eq!(
        cfg.program_ghc_options,
        vec!["-fhide-source-paths".to_string(), "-Wall".to_string()]
    );

    // Conditional evaluation on Linux x86_64/aarch64
    if cfg!(target_os = "linux") {
        assert!(cfg.packages.iter().any(|p| p == "linux-only/"));
        assert!(!cfg.packages.iter().any(|p| p == "windows-only/"));
        assert!(!cfg.packages.iter().any(|p| p == "other-os/"));
    }
    assert!(!cfg.packages.iter().any(|p| p == "wasm-only/"));
    assert!(cfg.constraints.iter().any(|c| c.package == "foo"));
}

#[test]
fn cabal_macros_hsc2hs_undefs_boot_macros_before_redefining() {
    let gpd = parse_cabal("cabal-version: 3.0\nname: unix\nversion: 2.8.8.0\nlibrary\n").unwrap();
    let mut deps = BTreeMap::new();
    deps.insert("base".to_string(), Version::new(vec![4, 21, 0, 0]));
    deps.insert("filepath".to_string(), Version::new(vec![1, 4, 301, 0]));
    let compiler = fake_compiler();
    let hdr = render_cabal_macros_hsc2hs(&gpd, "unix-2.8.8.0-abcd", &deps, &compiler);

    assert!(hdr.contains("#undef VERSION_filepath"));
    assert!(hdr.contains("#define VERSION_filepath \"1.4.301.0\""));
    assert!(hdr.contains("#undef MIN_VERSION_filepath"));
    assert!(hdr.contains("#define MIN_VERSION_filepath(major1,major2,minor)"));
    assert!(hdr.contains("(major1) == 1 && (major2) == 4 && (minor) <= 301"));
    // Undef must appear before define so boot macros emitted by hsc-hsc2hs are overridden.
    let undef_pos = hdr.find("#undef MIN_VERSION_filepath").unwrap();
    let def_pos = hdr.find("#define MIN_VERSION_filepath").unwrap();
    assert!(undef_pos < def_pos);
}

#[test]
fn effective_project_compiler_ignores_generic_ghc_but_honors_cli_and_hsc() {
    assert_eq!(
        effective_project_compiler(None, Some(Path::new("ghc"))),
        None
    );
    assert_eq!(
        effective_project_compiler(None, Some(Path::new("ghc-9.12.2"))),
        None
    );
    assert_eq!(
        effective_project_compiler(None, Some(Path::new("/usr/bin/ghc-9.10"))),
        None
    );
    assert_eq!(
        effective_project_compiler(None, Some(Path::new("/opt/bin/hsc"))),
        Some(Path::new("/opt/bin/hsc"))
    );
    // Explicit CLI `-w` always takes precedence
    assert_eq!(
        effective_project_compiler(Some(Path::new("/custom/ghc")), Some(Path::new("ghc"))),
        Some(Path::new("/custom/ghc"))
    );
}

#[test]
fn resolve_targets_skips_unbuildable_and_excludes_srp_from_wildcards() {
    let hadolint_cabal = r#"
cabal-version: 3.0
name: hadolint
version: 2.12.0
library
  exposed-modules: Hadolint
executable hadolint
  main-is: Main.hs
executable hadolint-embedded
  main-is: Embedded.hs
  if arch(wasm32)
    buildable: True
  else
    buildable: False
"#;
    let texmath_cabal = r#"
cabal-version: 3.0
name: texmath
version: 0.13.0
flag executable
  default: False
library
  exposed-modules: Text.TeXMath
executable texmath
  main-is: Main.hs
  if flag(executable)
    buildable: True
  else
    buildable: False
"#;
    let srp_cabal = r#"
cabal-version: 3.0
name: git-dep
version: 0.1.0
library
  exposed-modules: GitDep
"#;

    let locals = vec![
        LocalPackage {
            dir: PathBuf::from("/tmp/ws/hadolint"),
            cabal_file: PathBuf::from("/tmp/ws/hadolint/hadolint.cabal"),
            gpd: parse_cabal(hadolint_cabal).unwrap(),
            cabal_hash: "h1".into(),
        },
        LocalPackage {
            dir: PathBuf::from("/tmp/ws/texmath"),
            cabal_file: PathBuf::from("/tmp/ws/texmath/texmath.cabal"),
            gpd: parse_cabal(texmath_cabal).unwrap(),
            cabal_hash: "h2".into(),
        },
        LocalPackage {
            dir: PathBuf::from("/tmp/ws/dist-newstyle/src/git-dep"),
            cabal_file: PathBuf::from("/tmp/ws/dist-newstyle/src/git-dep/git-dep.cabal"),
            gpd: parse_cabal(srp_cabal).unwrap(),
            cabal_hash: "h3".into(),
        },
    ];
    let ws: BTreeSet<String> = ["hadolint".into(), "texmath".into()].into_iter().collect();
    let env = EvalEnv::default();

    // 1. Default flags: `all` skips wasm32 `hadolint-embedded`, skips `-executable` `texmath`,
    //    and excludes `git-dep` (source-repository-package).
    let proj_default = ProjectConfig::default();
    let targets = resolve_targets_with_env(
        &locals,
        Some(&ws),
        &[],
        &CommandKind::Build,
        false,
        false,
        Some(&env),
        Some(&proj_default),
    )
    .unwrap();
    assert!(targets.contains(&("hadolint".into(), CompKey::Lib(None))));
    assert!(targets.contains(&("hadolint".into(), CompKey::Exe("hadolint".into()))));
    assert!(!targets.contains(&("hadolint".into(), CompKey::Exe("hadolint-embedded".into()))));
    assert!(targets.contains(&("texmath".into(), CompKey::Lib(None))));
    assert!(!targets.contains(&("texmath".into(), CompKey::Exe("texmath".into()))));
    assert!(!targets.iter().any(|(p, _)| p == "git-dep"));

    // 2. Enabling `+executable` on `texmath` makes `exe:texmath` buildable and included in `all`.
    let mut proj_exe = ProjectConfig::default();
    proj_exe
        .package_settings
        .entry("texmath".into())
        .or_default()
        .flags
        .insert("executable".into(), true);
    let targets2 = resolve_targets_with_env(
        &locals,
        Some(&ws),
        &[],
        &CommandKind::Build,
        false,
        false,
        Some(&env),
        Some(&proj_exe),
    )
    .unwrap();
    assert!(targets2.contains(&("texmath".into(), CompKey::Exe("texmath".into()))));

    // 3. Explicit selector still matches a `source-repository-package` or non-buildable exe.
    let explicit = resolve_targets_with_env(
        &locals,
        Some(&ws),
        &["git-dep".into(), "exe:hadolint-embedded".into()],
        &CommandKind::Build,
        false,
        false,
        Some(&env),
        Some(&proj_default),
    )
    .unwrap();
    assert!(explicit.contains(&("git-dep".into(), CompKey::Lib(None))));
    assert!(explicit.contains(&("hadolint".into(), CompKey::Exe("hadolint-embedded".into()))));
}

#[test]
fn cbits_excludes_haskell_cpp_options_and_forwards_optc() {
    let tmp = std::env::temp_dir().join(format!("church-test-cbits-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&tmp);
    let cbits_dir = tmp.join("cbits");
    let obj_dir = tmp.join("obj");
    std::fs::create_dir_all(&cbits_dir).unwrap();
    std::fs::create_dir_all(&obj_dir).unwrap();

    // Fails if Haskell-only `cpp-options` leaks to C compiler, or if `-optc` is dropped.
    std::fs::write(
        cbits_dir.join("check.c"),
        r#"
#ifdef FORBIDDEN_HS_ONLY_CPP_OPT
#error "Haskell cpp-options must not be passed to the C compiler"
#endif
#ifndef EXPECTED_FROM_OPTC
#error "-optc macro was not forwarded to the C compiler"
#endif
int church_cbits_check(void) { return EXPECTED_FROM_OPTC; }
"#,
    )
    .unwrap();

    let mut bi = BuildInfo::default();
    bi.c_sources = vec!["cbits/check.c".into()];
    bi.cpp_options = vec!["-DFORBIDDEN_HS_ONLY_CPP_OPT=1".into()];
    bi.ghc_options = vec!["-optc-DEXPECTED_FROM_OPTC=42".into()];

    let autogen_dir = tmp.join("autogen");
    std::fs::create_dir_all(&autogen_dir).unwrap();
    let compiler = fake_compiler();
    let objs = compile_native_sources(
        &tmp,
        &obj_dir,
        &autogen_dir,
        &bi,
        &[],
        &[],
        &[],
        &compiler,
        0,
    )
    .unwrap();
    assert_eq!(objs.len(), 1);
    assert!(objs[0].is_file());

    let _ = std::fs::remove_dir_all(&tmp);
}

#[test]
fn incremental_fingerprint_invalidates_on_source_c_header_and_local_dep_edits() {
    let tmp = std::env::temp_dir().join(format!("church-test-fp-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&tmp);
    let src_dir = tmp.join("src");
    let inc_dir = tmp.join("include");
    let cbits_dir = tmp.join("cbits");
    std::fs::create_dir_all(&src_dir).unwrap();
    std::fs::create_dir_all(&inc_dir).unwrap();
    std::fs::create_dir_all(&cbits_dir).unwrap();

    let hs = src_dir.join("Lib.hs");
    let hdr = inc_dir.join("defs.h");
    let csrc = cbits_dir.join("helper.c");
    let dep_fp = tmp.join("dep.fingerprint");

    std::fs::write(&hs, "module Lib where\nx = 1\n").unwrap();
    std::fs::write(&hdr, "#define VAL 1\n").unwrap();
    std::fs::write(&csrc, "int f(void) { return 1; }\n").unwrap();
    std::fs::write(&dep_fp, "{\"sources_hash\":\"aaa\"}").unwrap();

    let compiler = fake_compiler();
    let compute = || {
        ComponentFingerprint::compute(
            "app-0.1.0-inplace",
            &compiler,
            "native",
            1,
            &BTreeMap::new(),
            &["dep-0.1.0-inplace".into()],
            &[],
            &[src_dir.clone(), inc_dir.clone()],
            &[csrc.clone(), dep_fp.clone()],
        )
    };

    let fp0 = compute();
    assert_eq!(fp0, compute(), "unchanged inputs must produce identical fingerprint");

    // 1. Editing Haskell source invalidates
    std::fs::write(&hs, "module Lib where\nx = 2\n").unwrap();
    let fp1 = compute();
    assert_ne!(fp0, fp1);

    // 2. Editing C header in include-dirs invalidates
    std::fs::write(&hdr, "#define VAL 2\n").unwrap();
    let fp2 = compute();
    assert_ne!(fp1, fp2);

    // 3. Editing C source in extra_files invalidates
    std::fs::write(&csrc, "int f(void) { return 2; }\n").unwrap();
    let fp3 = compute();
    assert_ne!(fp2, fp3);

    // 4. Rebuilding a local dependency (updating its church.fingerprint) invalidates downstream!
    std::fs::write(&dep_fp, "{\"sources_hash\":\"bbb\"}").unwrap();
    let fp4 = compute();
    assert_ne!(fp3, fp4);

    let _ = std::fs::remove_dir_all(&tmp);
}
