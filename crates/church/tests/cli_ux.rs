//! cabal-style CLI behaviour: help output, `help CMD` / `CMD --help`, did-you-mean for
//! commands and flags, unsupported cabal commands, `--dry-run`, and `cabal` symlink mode.

use church::cli::{parse_cli, CommandKind};
use church::help;
use std::path::PathBuf;
use std::process::{Command, Output};

fn args(a: &[&str]) -> Vec<String> {
    a.iter().map(|s| s.to_string()).collect()
}

fn church() -> PathBuf {
    PathBuf::from(env!("CARGO_BIN_EXE_church"))
}

fn run_in(dir: &std::path::Path, exe: &std::path::Path, a: &[&str]) -> Output {
    Command::new(exe)
        .args(a)
        .current_dir(dir)
        .env("HOME", dir)
        .output()
        .expect("spawn church")
}

fn temp_dir(name: &str) -> PathBuf {
    let d = std::env::temp_dir().join(format!("church-cli-ux-{name}-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&d);
    std::fs::create_dir_all(&d).unwrap();
    d
}

const SUPPORTED: &[&str] = &[
    "build", "run", "test", "bench", "exec", "repl", "install", "update", "list-bin", "clean",
    "freeze", "get", "unpack", "init", "check", "info", "path",
];

#[test]
fn every_command_has_cabal_style_help() {
    for name in SUPPORTED {
        for form in [
            args(&["help", name]),
            args(&[name, "--help"]),
            args(&[&format!("v2-{name}"), "-h"]),
        ] {
            let cli = parse_cli("church", form.clone()).unwrap();
            assert_eq!(cli.command, CommandKind::Help, "{form:?}");
            let topic = cli.help_topic.clone().expect("help topic");
            let c = help::find(&topic).unwrap_or_else(|| panic!("no help for {topic}"));
            assert!(c.supported, "{name} should be marked supported");
            let text = help::command_help(c, false);
            assert!(text.contains("Usage: church "), "{name}: {text}");
            assert!(text.contains(c.synopsis));
        }
    }
    let build = help::command_help(help::find("build").unwrap(), true);
    assert!(build.starts_with("Compile targets within the project.\n\nUsage: cabal build [TARGETS] [FLAGS]"));
    for needle in ["Flags for build:", "--dry-run", "-O0, -O1, -O2", "--enable-tests", "Examples:", "  cabal build ./pkgfoo"] {
        assert!(build.contains(needle), "missing {needle:?}");
    }
}

#[test]
fn global_help_lists_commands_in_cabal_groups() {
    let text = help::global_help(false);
    assert!(text.contains("Usage: church [GLOBAL FLAGS] [COMMAND [FLAGS]]"));
    for g in ["[package database]", "[project building and installing]", "[running and testing]"] {
        assert!(text.contains(g), "missing group {g}");
    }
    assert!(text.contains("  build                  Compile targets within the project."));
    assert!(text.contains("sdist                  Generate a source distribution file (.tar.gz). (not supported yet)"));
    assert!(text.contains("or church help COMMAND"));
    assert!(help::global_help(true).contains("Usage: cabal [GLOBAL FLAGS]"));
}

#[test]
fn unknown_command_suggests_closest() {
    let e = parse_cli("church", args(&["biuld"])).unwrap_err();
    assert!(e.contains("unrecognised command: biuld"), "{e}");
    assert!(e.contains("Maybe you meant `build`?"), "{e}");
    let e = parse_cli("church", args(&["isntall", "foo"])).unwrap_err();
    assert!(e.contains("`install`"), "{e}");
    let e = parse_cli("church", args(&["frobnicate"])).unwrap_err();
    assert!(!e.contains("Maybe"), "{e}");
    assert!(e.contains("--help"), "{e}");
}

#[test]
fn unsupported_cabal_commands_say_so() {
    for cmd in ["sdist", "outdated", "haddock", "v2-haddock", "configure", "list", "upload", "gen-bounds"] {
        let e = parse_cli("church", args(&[cmd])).unwrap_err();
        assert!(e.contains("church does not support yet"), "{cmd}: {e}");
    }
    let e = parse_cli("church", args(&["outdated"])).unwrap_err();
    assert!(e.contains("Hint: `info PKG`"), "{e}");
    // ...but their help still works.
    let cli = parse_cli("church", args(&["sdist", "--help"])).unwrap();
    assert_eq!(cli.help_topic.as_deref(), Some("sdist"));
    assert!(help::command_help(help::find("sdist").unwrap(), false).contains("does not support `sdist` yet"));
}

#[test]
fn flags_dry_run_and_unknown_flag_warnings() {
    let cli = parse_cli("church", args(&["build", "--dry-run", "-j4", "-v2", "-ffoo", "-O2", "--enable-tests"])).unwrap();
    assert!(cli.dry_run);
    assert_eq!(cli.jobs, Some(4));
    assert_eq!(cli.verbose, 2);
    assert_eq!(cli.flags, vec![("foo".to_string(), true)]);
    assert_eq!(cli.optimization, Some(2));
    assert_eq!(cli.enable_tests, Some(true));
    assert!(cli.warnings.is_empty(), "{:?}", cli.warnings);

    let cli = parse_cli("church", args(&["build", "--dry-rn", "--enable-profiling", "--with-alex", "/x/alex", "exe:foo"])).unwrap();
    assert_eq!(cli.targets, vec!["exe:foo".to_string()], "value of ignored flag must be consumed");
    assert_eq!(cli.warnings.len(), 2, "{:?}", cli.warnings);
    assert!(cli.warnings[0].contains("`--dry-rn`") && cli.warnings[0].contains("did you mean `--dry-run`?"));
    assert!(cli.warnings[1].contains("--enable-profiling") && cli.warnings[1].contains("not supported"));
    assert_eq!(cli.notes.len(), 1);

    let cli = parse_cli("church", args(&["build", "--projet-file=x.project"])).unwrap();
    assert!(cli.warnings[0].contains("did you mean `--project-file`?"), "{:?}", cli.warnings);
}

#[test]
fn binary_help_errors_and_cabal_symlink_mode() {
    let dir = temp_dir("bin");
    let exe = church();

    let out = run_in(&dir, &exe, &["help", "run"]);
    assert!(out.status.success());
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert!(stdout.starts_with("Run an executable.\n\nUsage: church run [TARGET] [FLAGS] [-- EXECUTABLE_FLAGS]"), "{stdout}");

    let out = run_in(&dir, &exe, &["biuld"]);
    assert_eq!(out.status.code(), Some(1));
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(stderr.starts_with("church: unrecognised command: biuld"), "{stderr}");

    let out = run_in(&dir, &exe, &["help", "nosuch"]);
    assert_eq!(out.status.code(), Some(1));

    // argv[0] == cabal
    let link = dir.join("cabal");
    std::os::unix::fs::symlink(&exe, &link).unwrap();
    let out = run_in(&dir, &link, &["build", "--help"]);
    assert!(out.status.success());
    assert!(String::from_utf8_lossy(&out.stdout).contains("Usage: cabal build [TARGETS] [FLAGS]"));
    let out = run_in(&dir, &link, &["biuld"]);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(stderr.starts_with("Error: cabal: unrecognised command: biuld (try --help)\nMaybe you meant `build`?"), "{stderr}");
    let out = run_in(&dir, &link, &["--numeric-version"]);
    assert!(String::from_utf8_lossy(&out.stdout).trim().starts_with("3."));

    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn help_help_and_prefixed_help_errors() {
    let dir = temp_dir("helphelp");
    let exe = church();
    let out = run_in(&dir, &exe, &["help", "help"]);
    assert!(out.status.success());
    assert!(String::from_utf8_lossy(&out.stdout).starts_with("Help about commands.\n\nUsage: church help [COMMAND]"));

    let out = run_in(&dir, &exe, &["help", "biuld"]);
    assert_eq!(out.status.code(), Some(1));
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(stderr.starts_with("church: unrecognised command: biuld"), "{stderr}");

    let link = dir.join("cabal");
    std::os::unix::fs::symlink(&exe, &link).unwrap();
    let out = run_in(&dir, &link, &["help", "biuld"]);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(stderr.starts_with("Error: cabal: unrecognised command: biuld"), "{stderr}");
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn dry_run_rejected_by_commands_that_would_act() {
    for cmd in ["clean", "update", "init", "get", "unpack", "exec", "repl", "check", "info", "path"] {
        let e = parse_cli("church", args(&[cmd, "--dry-run"])).unwrap_err();
        assert!(e.contains(&format!("unrecognised '{cmd}' option `--dry-run'")), "{cmd}: {e}");
    }
    for cmd in ["build", "run", "test", "bench", "install", "freeze", "list-bin", "v2-build"] {
        assert!(parse_cli("church", args(&[cmd, "--dry-run"])).unwrap().dry_run, "{cmd}");
    }

    // `clean --dry-run` must not delete anything.
    let dir = temp_dir("cleandry");
    std::fs::create_dir_all(dir.join("dist-newstyle")).unwrap();
    let out = run_in(&dir, &church(), &["clean", "--dry-run"]);
    assert_eq!(out.status.code(), Some(1));
    assert!(String::from_utf8_lossy(&out.stderr).starts_with("church: unrecognised 'clean' option `--dry-run'"));
    assert!(dir.join("dist-newstyle").is_dir());
    let _ = std::fs::remove_dir_all(&dir);
}

/// A one-executable, one-test-suite project whose program prints its arguments.
fn echo_project(name: &str) -> PathBuf {
    let dir = temp_dir(name);
    std::fs::write(
        dir.join("echo.cabal"),
        "cabal-version: 2.4\nname: echo\nversion: 0.1.0.0\n\n\
         executable echo\n  main-is: Main.hs\n  hs-source-dirs: app\n  build-depends: base\n  default-language: Haskell2010\n\n\
         test-suite spec\n  type: exitcode-stdio-1.0\n  main-is: Main.hs\n  hs-source-dirs: app\n  build-depends: base\n  default-language: Haskell2010\n",
    )
    .unwrap();
    std::fs::create_dir_all(dir.join("app")).unwrap();
    std::fs::write(
        dir.join("app/Main.hs"),
        "import System.Environment (getArgs)\nmain :: IO ()\nmain = getArgs >>= print\n",
    )
    .unwrap();
    dir
}

/// As `run_in` for a command that compiles: with the workspace's hsc, built if out of date, named
/// explicitly rather than left to be discovered (an `HSC_BIN` or `HSC_LIBDIR` in the caller's
/// environment would otherwise pick the compiler).
fn run_with_hsc(dir: &std::path::Path, a: &[&str]) -> Output {
    let hsc = hsc_testkit::toolchain();
    Command::new(church())
        .args(a)
        .current_dir(dir)
        .env("HOME", dir)
        .env("HSC_BIN", &hsc.hsc)
        .env("HSC_LIBDIR", &hsc.libdir)
        .env_remove("HSC_CABAL_DIR")
        .output()
        .expect("spawn church")
}

#[test]
fn dry_run_plans_without_building_or_writing() {
    let dir = echo_project("dryrun");
    for cmd in [&["build", "--dry-run"][..], &["run", "--dry-run"], &["test", "--dry-run"], &["install", "--dry-run", "--installdir=inst"]] {
        let out = run_with_hsc(&dir, cmd);
        let stderr = String::from_utf8_lossy(&out.stderr);
        assert!(out.status.success(), "{cmd:?}: {stderr}");
        assert!(stderr.contains("In order, the following would be built:"), "{cmd:?}: {stderr}");
        let unit = if cmd[0] == "test" { "test:spec" } else { "exe:echo" };
        assert!(stderr.contains(&format!(" - echo-0.1.0.0 ({unit}) (local package)")), "{cmd:?}: {stderr}");
        assert!(!stderr.contains("Building"), "{cmd:?} built something: {stderr}");
        assert!(!dir.join("dist-newstyle").exists(), "{cmd:?} left dist-newstyle/ behind");
        assert!(!dir.join("inst").exists(), "{cmd:?} created the installdir");
    }

    let out = run_with_hsc(&dir, &["freeze", "--dry-run"]);
    assert!(out.status.success(), "{}", String::from_utf8_lossy(&out.stderr));
    assert!(String::from_utf8_lossy(&out.stdout).contains("constraints:"));
    assert!(!dir.join("cabal.project.freeze").exists(), "freeze --dry-run wrote the file");
    assert!(!dir.join("dist-newstyle").exists());
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn run_passthrough_progress_counter_and_v0_silence() {
    let dir = echo_project("runpass");
    let out = run_with_hsc(&dir, &["run", "echo", "--frob", "--", "--help", "x"]);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(out.status.success(), "{stderr}");
    assert_eq!(String::from_utf8_lossy(&out.stdout).trim(), r#"["--help","x"]"#);
    assert!(stderr.contains("Warning: unrecognised flag `--frob` (ignored)"), "{stderr}");
    assert!(stderr.contains("Resolving dependencies..."), "{stderr}");
    assert!(stderr.contains("] Building executable 'echo' for echo-0.1.0.0.."), "{stderr}");

    let out = run_with_hsc(&dir, &["run", "echo", "-v0", "--frob", "--enable-profiling", "--", "y"]);
    assert!(out.status.success(), "{}", String::from_utf8_lossy(&out.stderr));
    assert_eq!(String::from_utf8_lossy(&out.stdout).trim(), r#"["y"]"#);
    assert_eq!(String::from_utf8_lossy(&out.stderr), "", "-v0 should be silent");
    let _ = std::fs::remove_dir_all(&dir);
}
