//! cabal-install 3.16-style help text: the command table behind `church --help`,
//! `church help CMD` and `church CMD --help`, plus "did you mean" suggestions for
//! mistyped commands and flags.

/// One command in the help table.
pub struct CmdHelp {
    pub name: &'static str,
    /// Extra spellings accepted on the command line (besides `v2-NAME` / `new-NAME`).
    pub aliases: &'static [&'static str],
    pub group: &'static str,
    pub synopsis: &'static str,
    /// Usage line after the program name, e.g. `build [TARGETS] [FLAGS]`.
    pub usage: &'static str,
    pub description: &'static str,
    pub flag_groups: &'static [&'static [Flag]],
    pub examples: &'static [(&'static str, &'static str)],
    /// `false` for cabal-install commands church recognises but does not implement yet.
    pub supported: bool,
}

/// `(flag spelling, description)`.
pub type Flag = (&'static str, &'static str);

const COMMON: &[Flag] = &[
    ("-h, --help", "Show this help text"),
    ("-v[n], --verbose[=n]", "Control verbosity (n is 0--3, default 1)"),
];

const PROJECT: &[Flag] = &[
    ("--project-file=FILE", "Set the path of the cabal.project file"),
    ("--builddir=DIR", "Build directory (default: dist-newstyle)"),
    ("--store-dir=DIR", "Location of the build store (default: ~/.hsc/store)"),
];

const BUILD: &[Flag] = &[
    ("-w PATH, --with-compiler=PATH", "Path to the hsc binary (or a ghc -> hsc shim)"),
    ("-O0, -O1, -O2", "Optimisation level (default: -O1)"),
    ("--enable-optimization[=n]", "Same as -On; --disable-optimization is -O0"),
    ("--hsc-backend=native|interp", "hsc backend (default: native)"),
    ("--ghc-options=OPTS", "Extra compiler options for local packages"),
    ("-j[N], --jobs[=N]", "Build N units in parallel (default: all cores)"),
    ("-f FLAGS, --flags=FLAGS", "Package flags, e.g. \"+foo -bar\""),
    ("--constraint=CONSTRAINT", "Solver constraint, e.g. \"text >= 2\" or \"pkg +flag\""),
    ("--allow-newer[=DEPS]", "Ignore upper bounds (all, or e.g. \"base,text\")"),
    ("--allow-older[=DEPS]", "Ignore lower bounds"),
    ("--enable-tests", "Include test-suites in the plan (--disable-tests)"),
    ("--enable-benchmarks", "Include benchmarks in the plan (--disable-benchmarks)"),
    ("--index-state=STATE", "Use the Hackage index as of this timestamp"),
    ("--package-db=DB", "Add a package database"),
    ("--offline", "Never touch the network"),
    ("--reuse-cabal-packages", "Read tarballs from ~/.cabal/packages (read-only)"),
    ("--dry-run", "Solve and print the build plan, build nothing"),
];

const TEST: &[Flag] = &[
    ("--test-show-details=FILTER", "always | never | failures | streaming | direct"),
    ("--test-options=OPTS", "Extra arguments for the test executables"),
    ("--test-option=OPT", "One extra argument for the test executables"),
];

const BENCH: &[Flag] = &[
    ("--benchmark-options=OPTS", "Extra arguments for the benchmark executables"),
    ("--benchmark-option=OPT", "One extra argument for the benchmark executables"),
];

const INSTALL: &[Flag] = &[
    ("--installdir=DIR", "Where to put executables (default: ~/.hsc/bin)"),
    ("--install-method=METHOD", "symlink (default) or copy"),
    ("--overwrite-policy=POLICY", "always (default) or never"),
    ("--lib", "Also build the library into the store"),
];

const ENV: &[Flag] = &[(
    "--write-ghc-environment-files=POLICY",
    "always | never | ghc8.4.4+ (default: never)",
)];

const UNPACK: &[Flag] = &[("-d DIR, --destdir=DIR", "Where to unpack (default: .)")];

const INIT: &[Flag] = &[("-n, --non-interactive", "Accepted for compatibility (init never prompts)")];

const BUILD_LIKE: &[&[Flag]] = &[COMMON, PROJECT, BUILD, ENV];
const ONLY_COMMON: &[&[Flag]] = &[COMMON];

pub const COMMANDS: &[CmdHelp] = &[
    // [global]
    CmdHelp {
        name: "help",
        aliases: &[],
        group: "global",
        synopsis: "Help about commands.",
        usage: "help [COMMAND]",
        description: "Show the list of commands, or detailed help for one command.",
        flag_groups: &[],
        examples: &[("help build", "Show help for the build command")],
        supported: true,
    },
    CmdHelp {
        name: "user-config",
        aliases: &[],
        group: "global",
        synopsis: "Display and update the user's global cabal configuration.",
        usage: "user-config [init|diff|update] [FLAGS]",
        description: "church has no global config file yet; use cabal.project / cabal.project.local.",
        flag_groups: ONLY_COMMON,
        examples: &[],
        supported: false,
    },
    // [package database]
    CmdHelp {
        name: "update",
        aliases: &[],
        group: "package database",
        synopsis: "Updates list of known packages.",
        usage: "update [FLAGS]",
        description: "Download the latest Hackage index (01-index.tar) and rebuild church's\n\
                      binary index cache.",
        flag_groups: &[COMMON, &[("--index-state=STATE", "Pin the index to this timestamp")]],
        examples: &[("update", "Download the most recent Hackage index")],
        supported: true,
    },
    CmdHelp {
        name: "list",
        aliases: &[],
        group: "package database",
        synopsis: "List packages matching a search string.",
        usage: "list [FLAGS] STRINGS",
        description: "Not implemented by church yet; use `info PKG` for a single package.",
        flag_groups: ONLY_COMMON,
        examples: &[],
        supported: false,
    },
    CmdHelp {
        name: "info",
        aliases: &[],
        group: "package database",
        synopsis: "Display detailed information about a particular package.",
        usage: "info [FLAGS] PACKAGES",
        description: "Show versions, flags and dependencies of Hackage packages.",
        flag_groups: ONLY_COMMON,
        examples: &[
            ("info text", "Show the latest version of text"),
            ("info text-2.1.1", "Show a specific version"),
        ],
        supported: true,
    },
    // [initialization and download]
    CmdHelp {
        name: "init",
        aliases: &[],
        group: "initialization and download",
        synopsis: "Create a new cabal package.",
        usage: "init [FLAGS]",
        description: "Create a minimal package (NAME.cabal and app/Main.hs) in the current\n\
                      directory, named after the directory.",
        flag_groups: &[COMMON, INIT],
        examples: &[("init -n", "Create a package in the current directory")],
        supported: true,
    },
    CmdHelp {
        name: "fetch",
        aliases: &[],
        group: "initialization and download",
        synopsis: "Downloads packages for later installation.",
        usage: "fetch [FLAGS] PACKAGES",
        description: "Not implemented by church yet; `build` downloads what it needs.",
        flag_groups: ONLY_COMMON,
        examples: &[],
        supported: false,
    },
    CmdHelp {
        name: "get",
        aliases: &["unpack"],
        group: "initialization and download",
        synopsis: "Download/Extract a package's source code (repository).",
        usage: "get [FLAGS] PACKAGES",
        description: "Download and unpack Hackage packages (with the latest .cabal revision).",
        flag_groups: &[COMMON, UNPACK],
        examples: &[
            ("get aeson", "Unpack the latest aeson into ./aeson-VERSION"),
            ("get aeson-2.2.3.0 -d src", "Unpack a specific version into ./src"),
        ],
        supported: true,
    },
    // [project configuration]
    CmdHelp {
        name: "configure",
        aliases: &[],
        group: "project configuration",
        synopsis: "Add extra project configuration.",
        usage: "configure [FLAGS]",
        description: "Not implemented by church yet; write flags to cabal.project.local by hand\n\
                      or pass them to `build`.",
        flag_groups: ONLY_COMMON,
        examples: &[],
        supported: false,
    },
    CmdHelp {
        name: "freeze",
        aliases: &[],
        group: "project configuration",
        synopsis: "Freeze dependencies.",
        usage: "freeze [FLAGS]",
        description: "Solve the project and write the exact versions and flags to\n\
                      cabal.project.freeze.",
        flag_groups: &[COMMON, PROJECT, BUILD],
        examples: &[("freeze", "Write cabal.project.freeze for the current project")],
        supported: true,
    },
    CmdHelp {
        name: "gen-bounds",
        aliases: &[],
        group: "project configuration",
        synopsis: "Generate dependency bounds for packages in the project.",
        usage: "gen-bounds [TARGETS] [FLAGS]",
        description: "Not implemented by church yet.",
        flag_groups: ONLY_COMMON,
        examples: &[],
        supported: false,
    },
    CmdHelp {
        name: "outdated",
        aliases: &[],
        group: "project configuration",
        synopsis: "Check for outdated dependencies.",
        usage: "outdated [FLAGS] [PACKAGES]",
        description: "Not implemented by church yet; `info PKG` shows the latest versions.",
        flag_groups: ONLY_COMMON,
        examples: &[],
        supported: false,
    },
    CmdHelp {
        name: "path",
        aliases: &[],
        group: "project configuration",
        synopsis: "Query for simple project information.",
        usage: "path [FLAGS]",
        description: "Print the store, cache, config and install directories and the compiler.",
        flag_groups: &[COMMON, &[("-w PATH, --with-compiler=PATH", "Path to the hsc binary")], PROJECT],
        examples: &[("path", "Show church's directories")],
        supported: true,
    },
    CmdHelp {
        name: "target",
        aliases: &[],
        group: "project configuration",
        synopsis: "Target a subset of all targets.",
        usage: "target [TARGETS] [FLAGS]",
        description: "Not implemented by church yet.",
        flag_groups: ONLY_COMMON,
        examples: &[],
        supported: false,
    },
    // [project building and installing]
    CmdHelp {
        name: "build",
        aliases: &[],
        group: "project building and installing",
        synopsis: "Compile targets within the project.",
        usage: "build [TARGETS] [FLAGS]",
        description: "Build one or more targets from within the project. The available targets are\n\
                      the packages in the project as well as individual components within those\n\
                      packages, including libraries, executables, test-suites or benchmarks. Targets\n\
                      can be specified by name or location. If no target is specified then the\n\
                      default is to build the package in the current directory.\n\
                      \n\
                      Dependencies are solved against Hackage and built into the store as needed.\n\
                      Flags given here extend 'cabal.project', 'cabal.project.local' and\n\
                      'cabal.project.freeze'.",
        flag_groups: BUILD_LIKE,
        examples: &[
            ("build", "Build the package in the current directory or all packages in the project"),
            ("build pkgname", "Build the package named pkgname in the project"),
            ("build ./pkgfoo", "Build the package in the ./pkgfoo directory"),
            ("build cname", "Build the component named cname in the project"),
            ("build pkgname:exe:cname", "Build one executable of one package"),
            ("build all --enable-tests", "Build everything, including test-suites"),
            ("build --dry-run", "Show what would be built"),
        ],
        supported: true,
    },
    CmdHelp {
        name: "install",
        aliases: &[],
        group: "project building and installing",
        synopsis: "Install packages.",
        usage: "install [TARGETS] [FLAGS]",
        description: "Build packages into the store and symlink (or copy) their executables into\n\
                      the --installdir directory (~/.hsc/bin by default). Targets are local\n\
                      packages/components or Hackage packages (NAME or NAME-VERSION).",
        flag_groups: &[COMMON, PROJECT, BUILD, INSTALL],
        examples: &[
            ("install", "Install the package in the current directory"),
            ("install pkgname", "Install the package named pkgname (fetching it from hackage if necessary)"),
            ("install ./pkgfoo", "Install the package in the ./pkgfoo directory"),
            ("install ShellCheck --installdir=$HOME/bin", "Install a Hackage executable into ~/bin"),
        ],
        supported: true,
    },
    CmdHelp {
        name: "haddock",
        aliases: &["haddock-project"],
        group: "project building and installing",
        synopsis: "Build Haddock documentation.",
        usage: "haddock [TARGETS] [FLAGS]",
        description: "Not implemented by church yet (hsc has no haddock).",
        flag_groups: ONLY_COMMON,
        examples: &[],
        supported: false,
    },
    CmdHelp {
        name: "clean",
        aliases: &[],
        group: "project building and installing",
        synopsis: "Clean the package store and remove temporary files.",
        usage: "clean [FLAGS]",
        description: "Remove the build directory (dist-newstyle, or --builddir).",
        flag_groups: &[COMMON, PROJECT],
        examples: &[("clean", "Remove dist-newstyle/")],
        supported: true,
    },
    // [running and testing]
    CmdHelp {
        name: "list-bin",
        aliases: &[],
        group: "running and testing",
        synopsis: "List the path to a single executable.",
        usage: "list-bin [FLAGS] TARGET",
        description: "Print the path of the executable a target builds (without building it).",
        flag_groups: BUILD_LIKE,
        examples: &[
            ("list-bin", "Path of the executable in the current package"),
            ("list-bin exe:foo", "Path of the executable named foo"),
        ],
        supported: true,
    },
    CmdHelp {
        name: "repl",
        aliases: &[],
        group: "running and testing",
        synopsis: "Open an interactive session for the given component.",
        usage: "repl [TARGET] [FLAGS]",
        description: "Build the dependencies of a component, then open an interactive hsc session\n\
                      with the component's modules in scope. Outside a project, opens a session\n\
                      with only the boot packages.",
        flag_groups: BUILD_LIKE,
        examples: &[
            ("repl", "for the default component in the package in the current directory"),
            ("repl pkgname", "for the default component in the package named 'pkgname'"),
            ("repl pkgname:cname", "for the component 'cname' in the package 'pkgname'"),
        ],
        supported: true,
    },
    CmdHelp {
        name: "run",
        aliases: &[],
        group: "running and testing",
        synopsis: "Run an executable.",
        usage: "run [TARGET] [FLAGS] [-- EXECUTABLE_FLAGS]",
        description: "Build the specified executable, then run it. Arguments after `--` (or after\n\
                      the target) are passed to the program. The default is the single executable\n\
                      in the package in the current directory.",
        flag_groups: BUILD_LIKE,
        examples: &[
            ("run", "Run the executable-like in the package in the current directory"),
            ("run foo-tool", "Run the named executable-like (in any package in the project)"),
            ("run pkgfoo:foo-tool", "Run the executable-like 'foo-tool' in the package 'pkgfoo'"),
            ("run foo -O2 -- dothing --fooflag", "Build with '-O2' and run the program, passing it extra arguments."),
        ],
        supported: true,
    },
    CmdHelp {
        name: "bench",
        aliases: &[],
        group: "running and testing",
        synopsis: "Run benchmarks.",
        usage: "bench [TARGETS] [FLAGS]",
        description: "Build and run the specified benchmarks (default: all benchmarks in the\n\
                      package in the current directory).",
        flag_groups: &[COMMON, PROJECT, BUILD, BENCH],
        examples: &[
            ("bench", "Run all the benchmarks in the package in the current directory"),
            ("bench pkgname", "Run all the benchmarks in the package named pkgname"),
            ("bench cname", "Run the benchmark named cname"),
        ],
        supported: true,
    },
    CmdHelp {
        name: "test",
        aliases: &[],
        group: "running and testing",
        synopsis: "Run test-suites.",
        usage: "test [TARGETS] [FLAGS]",
        description: "Build and run the specified test-suites (default: all test-suites in the\n\
                      package in the current directory).",
        flag_groups: &[COMMON, PROJECT, BUILD, TEST],
        examples: &[
            ("test", "Run all the test-suites in the package in the current directory"),
            ("test pkgname", "Run all the test-suites in the package named pkgname"),
            ("test cname", "Run the test-suite named cname"),
            ("test --test-show-details=direct", "Stream test output to the terminal"),
        ],
        supported: true,
    },
    CmdHelp {
        name: "exec",
        aliases: &[],
        group: "running and testing",
        synopsis: "Give a command access to the store.",
        usage: "exec [FLAGS] [--] COMMAND [--] [ARGS]",
        description: "Solve and build the project, then run COMMAND with GHC_ENVIRONMENT pointing\n\
                      at the project's package databases and the store's executables on PATH.",
        flag_groups: BUILD_LIKE,
        examples: &[
            ("exec -- hsc Main.hs", "Compile Main.hs against the project's dependencies"),
            ("exec -- happy --version", "Run a build tool from the plan"),
        ],
        supported: true,
    },
    // [sanity checks and shipping]
    CmdHelp {
        name: "check",
        aliases: &[],
        group: "sanity checks and shipping",
        synopsis: "Check the package for common mistakes.",
        usage: "check [FLAGS]",
        description: "Lint the .cabal file in the current directory (a small subset of cabal's checks).",
        flag_groups: ONLY_COMMON,
        examples: &[("check", "Check the package in the current directory")],
        supported: true,
    },
    CmdHelp {
        name: "sdist",
        aliases: &[],
        group: "sanity checks and shipping",
        synopsis: "Generate a source distribution file (.tar.gz).",
        usage: "sdist [FLAGS] [PACKAGES]",
        description: "Not implemented by church yet.",
        flag_groups: ONLY_COMMON,
        examples: &[],
        supported: false,
    },
    CmdHelp {
        name: "upload",
        aliases: &["report"],
        group: "sanity checks and shipping",
        synopsis: "Uploads source packages or documentation to Hackage.",
        usage: "upload [FLAGS] TARFILES",
        description: "Not implemented by church; use cabal-install to publish.",
        flag_groups: ONLY_COMMON,
        examples: &[],
        supported: false,
    },
    // [church]
    CmdHelp {
        name: "store",
        aliases: &[],
        group: "church extras",
        synopsis: "Store maintenance (`store gc` removes stale staging files).",
        usage: "store gc [FLAGS]",
        description: "Remove temporary staging directories left in the store by interrupted builds.",
        flag_groups: &[COMMON, &[("--store-dir=DIR", "Store to clean")]],
        examples: &[("store gc", "Clean the default store")],
        supported: true,
    },
];

/// Looks up a command by name, alias, or `v2-` / `new-` prefixed name.
pub fn find(name: &str) -> Option<&'static CmdHelp> {
    let norm = name
        .strip_prefix("v2-")
        .or_else(|| name.strip_prefix("new-"))
        .unwrap_or(name);
    COMMANDS
        .iter()
        .find(|c| c.name == norm || c.aliases.contains(&norm))
}

/// Every flag spelling church parses, for "did you mean" on unknown flags.
pub const KNOWN_LONG_FLAGS: &[&str] = &[
    "--help", "--version", "--numeric-version", "--verbose", "--store-dir", "--builddir",
    "--project-file", "--with-compiler", "--with-ghc", "--jobs", "--offline",
    "--enable-optimization", "--disable-optimization", "--ghc-options", "--ghc-option",
    "--hsc-options", "--hsc-backend", "--constraint", "--allow-newer", "--allow-older", "--flags",
    "--index-state", "--package-db", "--write-ghc-environment-files", "--enable-tests",
    "--disable-tests", "--enable-benchmarks", "--disable-benchmarks", "--test-options",
    "--test-option", "--test-show-details", "--benchmark-options", "--benchmark-option",
    "--destdir", "--installdir", "--install-method", "--overwrite-policy", "--lib",
    "--non-interactive", "--reuse-cabal-packages", "--dry-run", "--install-shims",
    "--hsc-option", "--flag", "--enable-optimisation", "--disable-optimisation",
];

/// cabal-install flags church accepts so scripts keep working, but which change what cabal
/// would build; church says so at the default verbosity.
pub const NO_EFFECT_FLAGS: &[&str] = &[
    "--only-dependencies", "--dependencies-only", "--enable-profiling", "--enable-library-profiling",
    "--enable-executable-profiling", "--enable-coverage", "--enable-documentation", "--ignore-project",
    "--enable-shared", "--enable-static", "--enable-executable-dynamic", "--enable-executable-static",
    "--prefer-oldest", "--upgrade-dependencies", "--repl-options", "--project-dir", "--cabal-file",
];

/// cabal-install flags church accepts and ignores silently (mentioned only at -v2): tool paths,
/// solver tuning and settings that already match church's behaviour.
pub const QUIET_FLAGS: &[&str] = &[
    "--minimize-conflict-set", "--disable-profiling", "--disable-library-profiling",
    "--disable-coverage", "--disable-documentation", "--keep-going", "--keep-temp-files",
    "--disable-shared", "--disable-static", "--disable-executable-dynamic", "--enable-split-sections",
    "--enable-executable-stripping", "--disable-executable-stripping", "--enable-library-stripping",
    "--disable-library-stripping", "--reorder-goals", "--count-conflicts", "--independent-goals",
    "--fine-grained-conflicts", "--strong-flags", "--allow-boot-library-installs",
    "--reject-unconstrained-dependencies", "--max-backjumps", "--ignore-expiry",
    "--active-repositories", "--semaphore", "--enable-package-tests", "--with-ghc-pkg",
    "--with-hc-pkg", "--with-hsc2hs", "--with-alex", "--with-happy", "--config-file",
    "--http-transport", "--haddock-options", "--repl-no-load", "--build-log", "--build-summary",
    "--remote-build-reporting", "--report-planning-failure", "--disable-nix", "--enable-nix",
    "--nix", "--keep-configs",
];

/// Ignored flags that take a value as the next argument (`--with-alex PATH`).
pub const IGNORED_VALUE_FLAGS: &[&str] = &[
    "--with-ghc-pkg", "--with-hc-pkg", "--with-hsc2hs", "--with-alex", "--with-happy",
    "--config-file", "--http-transport", "--haddock-options", "--cabal-file", "--project-dir",
    "--repl-options", "--max-backjumps", "--active-repositories", "--build-log", "--build-summary",
    "--remote-build-reporting",
];

/// Prefix for fatal errors: `church: ` or, in `cabal` symlink mode, cabal's `Error: cabal: `.
pub fn error_prefix(as_cabal: bool) -> &'static str {
    if as_cabal {
        "Error: cabal: "
    } else {
        "church: "
    }
}

/// Name of the program as the user invoked it.
fn prog(as_cabal: bool) -> &'static str {
    if as_cabal {
        "cabal"
    } else {
        "church"
    }
}

/// Top-level help, laid out like `cabal --help`.
pub fn global_help(as_cabal: bool) -> String {
    let p = prog(as_cabal);
    let mut s = String::new();
    s.push_str(&format!(
        "{}\nchurch {} -- a drop-in cabal-install {} replacement that builds with hsc.\n\n",
        crate::config::CHURCH_TAGLINE,
        crate::config::CHURCH_VERSION,
        crate::config::CABAL_COMPAT_VERSION,
    ));
    s.push_str(&format!("Usage: {p} [GLOBAL FLAGS] [COMMAND [FLAGS]]\n\nCommands:\n"));
    let mut group = "";
    for c in COMMANDS {
        if c.group != group {
            group = c.group;
            s.push_str(&format!(" [{group}]\n"));
        }
        let mark = if c.supported { "" } else { " (not supported yet)" };
        s.push_str(&format!("  {:<22} {}{mark}\n", c.name, c.synopsis));
    }
    s.push_str(
        "\nEvery command also answers to its v2-* and new-* names; `unpack` is `get`.\n\
         Legacy v1-* commands are not supported.\n",
    );
    s.push_str(&format!(
        "\nFor more information about a command use:\n   {p} COMMAND --help\nor {p} help COMMAND\n\n\
         To install Cabal packages from hackage use:\n  {p} install foo [--dry-run]\n\n\
         Occasionally you need to update the list of available packages:\n  {p} update\n\n"
    ));
    s.push_str("Global flags:\n");
    let globals: &[Flag] = &[
        ("-h, --help", "Show this help text"),
        ("-V, --version", "Print version information"),
        ("--numeric-version", "Print just the version number"),
        ("--store-dir=DIR", "The location of the build store"),
        ("--install-shims DIR", "Create a DIR/cabal -> church symlink"),
    ];
    push_flags(&mut s, globals);
    s
}

/// Per-command help, laid out like `cabal help CMD`.
pub fn command_help(cmd: &CmdHelp, as_cabal: bool) -> String {
    let p = prog(as_cabal);
    let mut s = format!("{}\n\nUsage: {p} {}\n\n", cmd.synopsis, cmd.usage);
    if !cmd.supported {
        s.push_str(&format!(
            "NOTE: church does not support `{}` yet.\n\n",
            cmd.name
        ));
    }
    s.push_str(cmd.description);
    s.push('\n');
    if !cmd.flag_groups.is_empty() {
        s.push_str(&format!("\nFlags for {}:\n", cmd.name));
        for g in cmd.flag_groups {
            push_flags(&mut s, g);
        }
    }
    if matches!(
        cmd.name,
        "build" | "run" | "test" | "bench" | "repl" | "list-bin" | "install" | "exec"
    ) {
        s.push_str(
            "\nTarget forms: all | PKG | ./DIR | COMPONENT | PKG:COMPONENT |\n\
             PKG:lib:NAME | PKG:exe:NAME | PKG:test:NAME | PKG:bench:NAME |\n\
             exes | tests | benches | libs\n",
        );
    }
    if !cmd.examples.is_empty() {
        s.push_str("\nExamples:\n");
        for (ex, what) in cmd.examples {
            s.push_str(&format!("  {p} {ex}\n    {what}\n"));
        }
    }
    s
}

fn push_flags(s: &mut String, flags: &[Flag]) {
    for (f, d) in flags {
        if f.len() > 30 {
            s.push_str(&format!(" {f}\n {:<30} {d}\n", ""));
        } else {
            s.push_str(&format!(" {f:<30} {d}\n"));
        }
    }
}

/// Edit distance counting insertions, deletions, substitutions and adjacent swaps
/// (optimal string alignment), so `biuld` is one edit from `build`.
pub fn edit_distance(a: &str, b: &str) -> usize {
    let a: Vec<char> = a.chars().collect();
    let b: Vec<char> = b.chars().collect();
    let mut d = vec![vec![0usize; b.len() + 1]; a.len() + 1];
    for (i, row) in d.iter_mut().enumerate() {
        row[0] = i;
    }
    for j in 0..=b.len() {
        d[0][j] = j;
    }
    for i in 1..=a.len() {
        for j in 1..=b.len() {
            let cost = usize::from(a[i - 1] != b[j - 1]);
            let mut v = (d[i - 1][j] + 1).min(d[i][j - 1] + 1).min(d[i - 1][j - 1] + cost);
            if i > 1 && j > 1 && a[i - 1] == b[j - 2] && a[i - 2] == b[j - 1] {
                v = v.min(d[i - 2][j - 2] + 1);
            }
            d[i][j] = v;
        }
    }
    d[a.len()][b.len()]
}

/// Closest candidates within a small edit distance (best first, ties kept).
pub fn suggest<'a>(word: &str, candidates: impl IntoIterator<Item = &'a str>) -> Vec<&'a str> {
    let max = (word.chars().count() / 3).clamp(1, 3);
    let mut scored: Vec<(usize, &str)> = candidates
        .into_iter()
        .map(|c| (edit_distance(word, c), c))
        .filter(|(d, _)| *d <= max)
        .collect();
    scored.sort();
    let best = scored.first().map(|(d, _)| *d);
    scored
        .into_iter()
        .filter(|(d, _)| Some(*d) == best)
        .map(|(_, c)| c)
        .collect()
}

/// Message for an unknown command, cabal style, with a suggestion when one is close.
pub fn unknown_command(word: &str, as_cabal: bool) -> String {
    let p = prog(as_cabal);
    let mut names: Vec<&str> = Vec::new();
    for c in COMMANDS {
        names.push(c.name);
        names.extend(c.aliases.iter().copied());
    }
    let mut msg = format!("unrecognised command: {word} (try --help)");
    let s = suggest(word, names);
    if !s.is_empty() {
        let quoted: Vec<String> = s.iter().map(|c| format!("`{c}`")).collect();
        msg.push_str(&format!("\nMaybe you meant {}?", quoted.join(" or ")));
    } else {
        msg.push_str(&format!("\nRun `{p} --help` for the list of commands."));
    }
    msg
}

/// Message for a cabal-install command church knows about but has not implemented.
pub fn unsupported_command(cmd: &CmdHelp, as_cabal: bool) -> String {
    let p = prog(as_cabal);
    let mut msg = format!(
        "`{p} {}` ({}) is a cabal-install command that church does not support yet.",
        cmd.name,
        cmd.synopsis.trim_end_matches('.').to_lowercase()
    );
    let hint = cmd.description;
    if hint.starts_with("Not implemented") {
        if let Some((_, rest)) = hint.split_once(';') {
            msg.push_str(&format!("\nHint:{}", rest.trim_end_matches('.')));
        }
    }
    msg
}

/// Warning for an unknown flag, with a suggestion when one is close.
pub fn unknown_flag(flag: &str) -> String {
    let key = flag.split_once('=').map(|(k, _)| k).unwrap_or(flag);
    let mut msg = format!("Warning: unrecognised flag `{flag}` (ignored)");
    let cands = KNOWN_LONG_FLAGS.iter().chain(NO_EFFECT_FLAGS).chain(QUIET_FLAGS).copied();
    let s = suggest(key, cands);
    if let Some(best) = s.first() {
        msg.push_str(&format!("; did you mean `{best}`?"));
    }
    msg
}
