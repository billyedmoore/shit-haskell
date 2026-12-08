//! Hand-written Cabal-compatible CLI parser (`v2-*` / `new-*` aliases, all build/solver flags,
//! target selectors, and `--` passthrough arguments).

use crate::syntax::cabal::split_shell_words;
use crate::syntax::project::{
    parse_allow_bounds, parse_constraint, parse_flag_assignments, parse_opt_level, AllowBoundSpec,
    Constraint,
};
use std::path::PathBuf;

#[derive(Clone, Debug, Default)]
pub struct CliArgs {
    pub invoked_as_cabal: bool,
    pub command: CommandKind,
    pub targets: Vec<String>,
    pub passthrough: Vec<String>,

    // Paths & parallelism
    pub store_dir: Option<PathBuf>,
    pub builddir: Option<PathBuf>,
    pub project_file: Option<PathBuf>,
    pub jobs: Option<usize>,
    pub offline: Option<bool>,
    pub verbose: u8,
    pub verbose_set: bool,

    // Compiler & optimization
    pub with_compiler: Option<PathBuf>,
    pub optimization: Option<u8>,
    pub ghc_options: Vec<String>,
    pub hsc_backend: Option<String>,

    // Solver controls
    pub constraints: Vec<Constraint>,
    pub allow_newer: Vec<AllowBoundSpec>,
    pub allow_older: Vec<AllowBoundSpec>,
    pub flags: Vec<(String, bool)>,
    pub index_state: Option<String>,
    pub reuse_cabal_packages: Option<bool>,

    // Package DBs & env
    pub package_dbs: Vec<PathBuf>,
    pub write_ghc_env_files: Option<String>,

    // Component toggles & runners
    pub enable_tests: Option<bool>,
    pub enable_benchmarks: Option<bool>,
    pub test_options: Vec<String>,
    pub test_show_details: Option<String>,
    pub benchmark_options: Vec<String>,

    // Command-specific flags
    pub destdir: Option<PathBuf>,
    pub installdir: Option<PathBuf>,
    pub install_method: Option<String>,
    pub overwrite_policy: Option<String>,
    pub install_lib: bool,
    pub non_interactive: bool,
    pub shims_dir: Option<PathBuf>,

    /// `help CMD` / `CMD --help`: the command to show help for (`None` = global help).
    pub help_topic: Option<String>,
    /// `--dry-run`: solve and print the plan, build nothing.
    pub dry_run: bool,
    /// Messages about unknown flags, printed by `main` unless `-v0`.
    pub warnings: Vec<String>,
    /// Messages about cabal flags church accepts but ignores, printed at `-v2` and up.
    pub notes: Vec<String>,
}

#[derive(Clone, Debug, Default, Eq, PartialEq)]
pub enum CommandKind {
    #[default]
    Help,
    Version,
    NumericVersion,
    InstallShims,
    Build,
    Run,
    Test,
    Bench,
    Exec,
    Repl,
    Install,
    Update,
    ListBin,
    Clean,
    Freeze,
    Unpack,
    Init,
    Check,
    Info,
    Path,
    StoreGc,
}

pub fn parse_cli(argv0: &str, raw_args: Vec<String>) -> Result<CliArgs, String> {
    let bin_name = std::path::Path::new(argv0)
        .file_name()
        .and_then(|s| s.to_str())
        .unwrap_or("church");
    let mut cli = CliArgs {
        invoked_as_cabal: bin_name == "cabal",
        verbose: 1,
        ..CliArgs::default()
    };

    if raw_args.is_empty() {
        cli.command = CommandKind::Help;
        return Ok(cli);
    }

    let mut cmd_set = false;
    let mut cmd_word = String::new();
    let mut i = 0usize;
    while i < raw_args.len() {
        let a = raw_args[i].as_str();

        // Everything after `--` is passthrough
        if a == "--" {
            cli.passthrough.extend(raw_args[i + 1..].iter().cloned());
            break;
        }

        // For `exec` once we see the first positional command (even without `--`), everything after is passthrough
        if cmd_set && cli.command == CommandKind::Exec && !a.starts_with('-') {
            cli.passthrough.extend(raw_args[i..].iter().cloned());
            break;
        }

        // Handle top-level meta flags
        if !cmd_set {
            match a {
                "--help" | "-h" => {
                    cli.command = CommandKind::Help;
                    return Ok(cli);
                }
                "help" => {
                    cli.command = CommandKind::Help;
                    cli.help_topic = raw_args[i + 1..]
                        .iter()
                        .find(|a| !a.starts_with('-'))
                        .cloned();
                    return Ok(cli);
                }
                "--version" | "-V" => {
                    cli.command = CommandKind::Version;
                    return Ok(cli);
                }
                "--numeric-version" => {
                    cli.command = CommandKind::NumericVersion;
                    return Ok(cli);
                }
                "--install-shims" => {
                    cli.command = CommandKind::InstallShims;
                    let dir = raw_args
                        .get(i + 1)
                        .cloned()
                        .unwrap_or_else(|| ".".to_string());
                    cli.shims_dir = Some(PathBuf::from(dir));
                    return Ok(cli);
                }
                _ => {}
            }
        } else if a == "--help" || a == "-h" {
            cli.command = CommandKind::Help;
            cli.help_topic = Some(cmd_word);
            return Ok(cli);
        }

        // Parse known flags (valid before or after subcommand, matching cabal-install!)
        if let Some(consumed) = parse_flag(&mut cli, &raw_args, i)? {
            i += consumed;
            continue;
        }

        // Subcommand dispatch
        if !cmd_set {
            if let Some(v1) = a.strip_prefix("v1-") {
                return Err(format!(
                    "legacy `v1-{v1}` is not supported by CHURCH; use `v2-{v1}` or `{v1}` instead"
                ));
            }
            let norm = a
                .strip_prefix("v2-")
                .or_else(|| a.strip_prefix("new-"))
                .unwrap_or(a);
            cli.command = match norm {
                "build" => CommandKind::Build,
                "run" => CommandKind::Run,
                "test" => CommandKind::Test,
                "bench" => CommandKind::Bench,
                "exec" => CommandKind::Exec,
                "repl" => CommandKind::Repl,
                "install" => CommandKind::Install,
                "update" => CommandKind::Update,
                "list-bin" => CommandKind::ListBin,
                "clean" => CommandKind::Clean,
                "freeze" => CommandKind::Freeze,
                "unpack" | "get" => CommandKind::Unpack,
                "init" => CommandKind::Init,
                "check" => CommandKind::Check,
                "info" => CommandKind::Info,
                "path" => CommandKind::Path,
                "store" => {
                    if raw_args.get(i + 1).map(String::as_str) == Some("gc") {
                        i += 1;
                    }
                    CommandKind::StoreGc
                }
                other => {
                    // `--help` anywhere after an unknown command still shows help.
                    let wants_help = raw_args[i + 1..].iter().any(|a| a == "--help" || a == "-h");
                    return match crate::help::find(other) {
                        Some(_) if wants_help => {
                            cli.command = CommandKind::Help;
                            cli.help_topic = Some(other.to_string());
                            Ok(cli)
                        }
                        Some(c) => Err(crate::help::unsupported_command(c, cli.invoked_as_cabal)),
                        None => Err(crate::help::unknown_command(a, cli.invoked_as_cabal)),
                    };
                }
            };
            cmd_set = true;
            cmd_word = a.to_string();
            i += 1;
            continue;
        }

        // Positional target argument
        cli.targets.push(a.to_string());
        i += 1;
    }

    // Like cabal, only commands that can plan without acting accept `--dry-run`; elsewhere it
    // would be silently ignored while the command does real work (e.g. `clean` deleting files).
    if cli.dry_run
        && !matches!(
            cli.command,
            CommandKind::Help
                | CommandKind::Build
                | CommandKind::Run
                | CommandKind::Test
                | CommandKind::Bench
                | CommandKind::Install
                | CommandKind::Freeze
                | CommandKind::ListBin
        )
    {
        return Err(format!(
            "unrecognised '{cmd_word}' option `--dry-run' (supported by build, run, test, bench, \
             install, freeze and list-bin)"
        ));
    }

    Ok(cli)
}

fn next_val(args: &[String], i: usize, flag: &str) -> Result<String, String> {
    args.get(i + 1)
        .cloned()
        .ok_or_else(|| format!("flag `{flag}` requires a value"))
}

fn parse_flag(cli: &mut CliArgs, args: &[String], i: usize) -> Result<Option<usize>, String> {
    let a = args[i].as_str();
    if !a.starts_with('-') || a == "-" {
        return Ok(None);
    }

    // `--key=value` form
    if let Some((k, v)) = a.split_once('=') {
        match k {
            "--store-dir" => cli.store_dir = Some(PathBuf::from(v)),
            "--builddir" => cli.builddir = Some(PathBuf::from(v)),
            "--project-file" => cli.project_file = Some(PathBuf::from(v)),
            "--with-compiler" | "--with-ghc" => cli.with_compiler = Some(PathBuf::from(v)),
            "--jobs" => {
                if v == "$ncpus" {
                    cli.jobs = Some(
                        std::thread::available_parallelism()
                            .map(|n| n.get())
                            .unwrap_or(4),
                    );
                } else {
                    cli.jobs = Some(v.parse::<usize>().unwrap_or(1).max(1));
                }
            }
            "--verbose" => {
                cli.verbose = v.parse().unwrap_or(1);
                cli.verbose_set = true;
            }
            "--enable-optimization" | "--enable-optimisation" => {
                cli.optimization = parse_opt_level(v).or(Some(1));
            }
            "--ghc-options" | "--hsc-options" => {
                cli.ghc_options.extend(split_shell_words(v));
            }
            "--ghc-option" | "--hsc-option" => {
                cli.ghc_options.push(v.to_string());
            }
            "--hsc-backend" => cli.hsc_backend = Some(v.to_ascii_lowercase()),
            "--constraint" => {
                if let Some(c) = parse_constraint(v)? {
                    cli.constraints.push(c);
                }
            }
            "--allow-newer" => cli.allow_newer.extend(parse_allow_bounds(v)),
            "--allow-older" => cli.allow_older.extend(parse_allow_bounds(v)),
            "--flags" | "--flag" => cli.flags.extend(parse_flag_assignments(v)),
            "--index-state" => cli.index_state = Some(v.to_string()),
            "--package-db" => cli.package_dbs.push(PathBuf::from(v)),
            "--write-ghc-environment-files" => {
                cli.write_ghc_env_files = Some(v.to_ascii_lowercase());
            }
            "--test-options" => cli.test_options.extend(split_shell_words(v)),
            "--test-option" => cli.test_options.push(v.to_string()),
            "--test-show-details" => cli.test_show_details = Some(v.to_ascii_lowercase()),
            "--benchmark-options" => cli.benchmark_options.extend(split_shell_words(v)),
            "--benchmark-option" => cli.benchmark_options.push(v.to_string()),
            "--destdir" => cli.destdir = Some(PathBuf::from(v)),
            "--installdir" => cli.installdir = Some(PathBuf::from(v)),
            "--install-method" => cli.install_method = Some(v.to_ascii_lowercase()),
            "--overwrite-policy" => cli.overwrite_policy = Some(v.to_ascii_lowercase()),
            "--reuse-cabal-packages" => {
                cli.reuse_cabal_packages = Some(v.eq_ignore_ascii_case("true") || v == "1");
            }
            "--dry-run" => cli.dry_run = !v.eq_ignore_ascii_case("false"),
            _ => note_unhandled(cli, a, k),
        }
        return Ok(Some(1));
    }

    // Standalone or two-arg flags
    match a {
        "--store-dir" => {
            cli.store_dir = Some(PathBuf::from(next_val(args, i, a)?));
            return Ok(Some(2));
        }
        "--builddir" => {
            cli.builddir = Some(PathBuf::from(next_val(args, i, a)?));
            return Ok(Some(2));
        }
        "--project-file" => {
            cli.project_file = Some(PathBuf::from(next_val(args, i, a)?));
            return Ok(Some(2));
        }
        "-w" | "--with-compiler" | "--with-ghc" => {
            cli.with_compiler = Some(PathBuf::from(next_val(args, i, a)?));
            return Ok(Some(2));
        }
        "-j" | "--jobs" => {
            if let Some(next) = args.get(i + 1) {
                if next.chars().all(|c| c.is_ascii_digit()) {
                    cli.jobs = Some(next.parse::<usize>().unwrap_or(1).max(1));
                    return Ok(Some(2));
                }
            }
            cli.jobs = Some(
                std::thread::available_parallelism()
                    .map(|n| n.get())
                    .unwrap_or(4),
            );
            return Ok(Some(1));
        }
        "--offline" => {
            cli.offline = Some(true);
            return Ok(Some(1));
        }
        "-v" | "--verbose" => {
            if let Some(next) = args.get(i + 1) {
                if next.len() == 1 && next.chars().all(|c| ('0'..='3').contains(&c)) {
                    cli.verbose = next.parse().unwrap_or(2);
                    cli.verbose_set = true;
                    return Ok(Some(2));
                }
            }
            cli.verbose = 2;
            cli.verbose_set = true;
            return Ok(Some(1));
        }
        "-O" | "-O1" | "--enable-optimization" | "--enable-optimisation" => {
            cli.optimization = Some(1);
            return Ok(Some(1));
        }
        "-O0" | "--disable-optimization" | "--disable-optimisation" => {
            cli.optimization = Some(0);
            return Ok(Some(1));
        }
        "-O2" => {
            cli.optimization = Some(2);
            return Ok(Some(1));
        }
        "--ghc-options" | "--hsc-options" => {
            let v = next_val(args, i, a)?;
            cli.ghc_options.extend(split_shell_words(&v));
            return Ok(Some(2));
        }
        "--ghc-option" | "--hsc-option" => {
            let v = next_val(args, i, a)?;
            cli.ghc_options.push(v);
            return Ok(Some(2));
        }
        "--hsc-backend" => {
            cli.hsc_backend = Some(next_val(args, i, a)?.to_ascii_lowercase());
            return Ok(Some(2));
        }
        "--constraint" => {
            let v = next_val(args, i, a)?;
            if let Some(c) = parse_constraint(&v)? {
                cli.constraints.push(c);
            }
            return Ok(Some(2));
        }
        "--allow-newer" => {
            // Bare `--allow-newer` allows all newer bounds
            cli.allow_newer.extend(parse_allow_bounds("all"));
            return Ok(Some(1));
        }
        "--allow-older" => {
            cli.allow_older.extend(parse_allow_bounds("all"));
            return Ok(Some(1));
        }
        "-f" | "--flags" | "--flag" => {
            let v = next_val(args, i, a)?;
            cli.flags.extend(parse_flag_assignments(&v));
            return Ok(Some(2));
        }
        "--index-state" => {
            cli.index_state = Some(next_val(args, i, a)?);
            return Ok(Some(2));
        }
        "--package-db" => {
            cli.package_dbs.push(PathBuf::from(next_val(args, i, a)?));
            return Ok(Some(2));
        }
        "--enable-tests" => {
            cli.enable_tests = Some(true);
            return Ok(Some(1));
        }
        "--disable-tests" => {
            cli.enable_tests = Some(false);
            return Ok(Some(1));
        }
        "--enable-benchmarks" => {
            cli.enable_benchmarks = Some(true);
            return Ok(Some(1));
        }
        "--disable-benchmarks" => {
            cli.enable_benchmarks = Some(false);
            return Ok(Some(1));
        }
        "--test-options" => {
            let v = next_val(args, i, a)?;
            cli.test_options.extend(split_shell_words(&v));
            return Ok(Some(2));
        }
        "--test-option" => {
            cli.test_options.push(next_val(args, i, a)?);
            return Ok(Some(2));
        }
        "--test-show-details" => {
            cli.test_show_details = Some(next_val(args, i, a)?.to_ascii_lowercase());
            return Ok(Some(2));
        }
        "--benchmark-options" => {
            let v = next_val(args, i, a)?;
            cli.benchmark_options.extend(split_shell_words(&v));
            return Ok(Some(2));
        }
        "-d" | "--destdir" => {
            cli.destdir = Some(PathBuf::from(next_val(args, i, a)?));
            return Ok(Some(2));
        }
        "--installdir" => {
            cli.installdir = Some(PathBuf::from(next_val(args, i, a)?));
            return Ok(Some(2));
        }
        "--install-method" => {
            cli.install_method = Some(next_val(args, i, a)?.to_ascii_lowercase());
            return Ok(Some(2));
        }
        "--overwrite-policy" => {
            cli.overwrite_policy = Some(next_val(args, i, a)?.to_ascii_lowercase());
            return Ok(Some(2));
        }
        "--lib" => {
            cli.install_lib = true;
            return Ok(Some(1));
        }
        "--non-interactive" | "-n" => {
            cli.non_interactive = true;
            return Ok(Some(1));
        }
        "--reuse-cabal-packages" => {
            cli.reuse_cabal_packages = Some(true);
            return Ok(Some(1));
        }
        "--dry-run" => {
            cli.dry_run = true;
            return Ok(Some(1));
        }
        _ => {}
    }

    // Compact short flags: `-j4`, `-v0`, `-v2`, `-f+foo`
    if let Some(rest) = a.strip_prefix("-j") {
        if !rest.is_empty() && rest.chars().all(|c| c.is_ascii_digit()) {
            cli.jobs = Some(rest.parse::<usize>().unwrap_or(1).max(1));
            return Ok(Some(1));
        }
    }
    if let Some(rest) = a.strip_prefix("-v") {
        if !rest.is_empty() && rest.chars().all(|c| c.is_ascii_digit()) {
            cli.verbose = rest.parse().unwrap_or(1);
            cli.verbose_set = true;
            return Ok(Some(1));
        }
    }
    if let Some(rest) = a.strip_prefix("-f") {
        if !rest.is_empty() {
            cli.flags.extend(parse_flag_assignments(rest));
            return Ok(Some(1));
        }
    }

    // Unknown or ignored flag: never fatal, so drop-in scripts with niche cabal flags keep
    // working, but say so (cabal itself would reject an unknown flag).
    note_unhandled(cli, a, a);
    if crate::help::IGNORED_VALUE_FLAGS.contains(&a) {
        let _ = next_val(args, i, a)?;
        return Ok(Some(2));
    }
    Ok(Some(1))
}

/// Records a warning (unknown flag) or note (known cabal flag church ignores).
fn note_unhandled(cli: &mut CliArgs, arg: &str, key: &str) {
    use crate::help::{unknown_flag, NO_EFFECT_FLAGS, QUIET_FLAGS};
    if NO_EFFECT_FLAGS.contains(&key) {
        cli.warnings
            .push(format!("Warning: `{key}` is not supported by church yet (ignored)"));
    } else if QUIET_FLAGS.contains(&key) {
        cli.notes.push(format!("Note: `{key}` has no effect with church (ignored)"));
    } else {
        cli.warnings.push(unknown_flag(arg));
    }
}

/// Top-level help text (`church --help`).
pub fn help_text() -> String {
    crate::help::global_help(false)
}
