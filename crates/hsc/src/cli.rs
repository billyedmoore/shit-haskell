//! The command line of hsc: GHC's flags (as cabal and users pass them), the information modes
//! (`--info`, `--numeric-version`, ...), and the compilation modes (`--make`, `-c`, `-no-link`).
//!
//! hsc compiles a program from source in one go. Building a package's modules (`-no-link`, `-c`)
//! type-checks them and writes, for each, an interface file that records its source and flags, and
//! an empty object file; a program that uses the package later compiles those sources with it. A
//! program's executable is not rebuilt when none of its sources or flags changed.

use std::path::{Path, PathBuf};

use crate::diagnostic::{self, Warning, WarningOptions};
use crate::driver;
use crate::pkg;

pub use crate::version::VERSION;
use crate::version::{self, GHC_COMPAT_VERSION};

/// What the command line asks for.
#[derive(Default, Clone)]
pub struct Opts {
    /// Source files and module names, in order.
    pub inputs: Vec<String>,
    pub output: Option<String>,
    /// `-c` or `-no-link`: build the modules, do not link a program.
    pub no_link: bool,
    /// `-fno-code`: check the modules without emitting object files or linking.
    pub no_code: bool,
    pub write_interface: bool,
    /// Entry module and binding selected by `-main-is`.
    pub main_is: Option<(String, String)>,
    pub odir: Option<PathBuf>,
    pub hidir: Option<PathBuf>,
    pub hisuf: String,
    pub osuf: String,
    pub dynamic_too: bool,
    pub dynosuf: String,
    pub dynhisuf: String,
    /// `-i` directories (None: the default, the current directory).
    pub search: Option<Vec<PathBuf>>,
    /// The flags of the program's own modules: `-X`, `-cpp`, CPP's `-D`/`-U`/`-I`/`-include=`, and
    /// the development flags (`-dcore-lint`).
    pub flags: Vec<String>,
    pub package_dbs: Vec<PathBuf>,
    pub no_global_db: bool,
    pub no_user_db: bool,
    pub hide_all: bool,
    pub package_ids: Vec<String>,
    pub package_names: Vec<String>,
    pub this_unit: Option<String>,
    pub native: bool,
    pub shared: bool,
    pub verbosity: u8,
    /// `-O0`, `-O1`, `-O2`: the program's optimisation level (see `crate::core::opt_level`).
    pub opt_level: u8,
    /// Development modes.
    pub run: bool,
    pub dump_ast: bool,
    pub dump_core: bool,
    pub preprocess_only: bool,
    /// `--abi-hash`: print a hash of the named modules' interfaces.
    pub abi_hash: bool,
    /// An information mode (`--info` and the like) answers by itself.
    pub info: Option<String>,
    /// Options for C/C++ compilations and links (`-optc`, `-optcxx`, `-optl`, `-l`, `-L`).
    pub c_opts: Vec<String>,
    pub cxx_opts: Vec<String>,
    pub link_opts: Vec<String>,
    /// `-package-env`: a file, or `-` for none (None: look for one, as GHC does).
    pub package_env: Option<String>,
    /// `-threaded`: link with the threaded SMP runtime (`rts_isThreaded == 1`).
    pub threaded: bool,
    /// `-with-rtsopts=...`: default RTS options baked into the native executable.
    pub with_rtsopts: Option<String>,
}

/// Flags whose value is the next argument.
const VALUE_FLAGS: &[&str] = &[
    "-o", "-odir", "-hidir", "-hiedir", "-stubdir", "-dumpdir", "-outputdir", "-tmpdir", "-package-db", "-package-id",
    "-package", "-hide-package", "-ignore-package", "-trust", "-distrust", "-this-unit-id", "-this-package-name",
    "-working-dir", "-dynosuf", "-dynhisuf", "-osuf", "-hisuf", "-hcsuf", "-x", "-main-is", "-dynload",
    "-framework", "-framework-path", "-unit", "-hidden-module", "-reexported-module", "-this-component-id",
    "-instantiated-with", "-component-id", "-package-name", "-ghcversion-file", "-pgmc", "-pgma", "-pgml", "-pgmP",
    "-pgmF", "-pgmlo", "-pgmlc", "-pgmi", "-pgmar", "-pgmranlib", "-pgmdll", "-pgmwindres", "-pgmlibtool", "-pgmc-supports-no-pie",
    "-pgmcxx", "-pgmL", "-pgms", "-pgmlm", "-pgmotool", "-pgminstall_name_tool", "-pgmJSP", "-pgmCmmP",
    "-dep-suffix", "-dep-makefile", "-include-pkg-deps", "-exclude-module", "-fplugin", "-fplugin-opt", "-plugin-package",
    "-plugin-package-id", "-ddump-file-prefix", "-hpcdir", "-dumpdir", "-jsem",
];

/// The arguments of a response file (`@file`): words separated by white space, with quotes and
/// backslash escapes, as GHC reads them.
fn response_args(text: &str) -> Vec<String> {
    let mut out = Vec::new();
    let mut cur = String::new();
    let mut has = false;
    let mut chars = text.chars();
    let mut quote: Option<char> = None;
    while let Some(c) = chars.next() {
        match (quote, c) {
            (_, '\\') => {
                if let Some(n) = chars.next() {
                    cur.push(n);
                    has = true;
                }
            }
            (Some(q), c) if c == q => quote = None,
            (Some(_), c) => cur.push(c),
            (None, '"') | (None, '\'') => {
                quote = Some(c);
                has = true;
            }
            (None, c) if c.is_whitespace() => {
                if has || !cur.is_empty() {
                    out.push(std::mem::take(&mut cur));
                    has = false;
                }
            }
            (None, c) => {
                cur.push(c);
                has = true;
            }
        }
    }
    if has || !cur.is_empty() {
        out.push(cur);
    }
    out
}

/// The arguments with response files expanded.
fn expand(args: Vec<String>) -> Result<Vec<String>, String> {
    let mut out = Vec::new();
    for a in args {
        match a.strip_prefix('@') {
            Some(f) if !f.is_empty() => {
                let text = std::fs::read_to_string(f).map_err(|e| format!("{f}: {e}"))?;
                out.extend(expand(response_args(&text))?);
            }
            _ => out.push(a),
        }
    }
    Ok(out)
}

fn absolute(p: &str) -> PathBuf {
    let path = PathBuf::from(p);
    if path.is_absolute() {
        path
    } else {
        std::env::current_dir().map(|d| d.join(&path)).unwrap_or(path)
    }
}

pub fn parse(args: Vec<String>) -> Result<Opts, String> {
    let args = expand(args)?;
    let mut o = Opts {
        hisuf: "hi".into(),
        osuf: "o".into(),
        dynosuf: "dyn_o".into(),
        dynhisuf: "dyn_hi".into(),
        verbosity: 1,
        opt_level: crate::core::DEFAULT_OPT_LEVEL,
        native: std::env::var_os("HSC_NATIVE").is_some(),
        ..Opts::default()
    };
    let mut optp_include = false;
    let mut i = 0;
    while i < args.len() {
        let a = args[i].as_str();
        let value = |i: &mut usize| -> Result<String, String> {
            *i += 1;
            args.get(*i).cloned().ok_or_else(|| format!("{a} needs a value"))
        };
        match a {
            "+RTS" => {
                while i + 1 < args.len() {
                    i += 1;
                    if args[i] == "-RTS" {
                        break;
                    }
                }
            }
            "-RTS" => {}
            "--version" | "-V" => o.info = Some("version".into()),
            "--numeric-version" => o.info = Some("numeric-version".into()),
            "--info" => o.info = Some("info".into()),
            "--supported-languages" | "--supported-extensions" => o.info = Some("languages".into()),
            "--print-libdir" => o.info = Some("libdir".into()),
            "--print-global-package-db" => o.info = Some("global-db".into()),
            "--abi-hash" => o.abi_hash = true,
            "--run" => o.run = true,
            "--dump-ast" => o.dump_ast = true,
            "--dump-core" => o.dump_core = true,
            "-E" => o.preprocess_only = true,
            "--native" | "-fhsc-native" => o.native = true,
            "--make" => {}
            "-c" | "-no-link" => o.no_link = true,
            "-fno-code" => o.no_code = true,
            "-fobject-code" => o.no_code = false,
            "-fwrite-interface" => o.write_interface = true,
            "-fno-write-interface" => o.write_interface = false,
            "-main-is" => {
                let entry = value(&mut i)?;
                let (module, name) = match entry.rsplit_once('.') {
                    Some((module, name)) if name.starts_with(|ch: char| ch.is_lowercase() || ch == '_') => (module, name),
                    _ if entry.starts_with(|ch: char| ch.is_lowercase() || ch == '_') => ("Main", entry.as_str()),
                    _ => (entry.as_str(), "main"),
                };
                o.main_is = Some((module.into(), name.into()));
            }
            "-shared" => o.shared = true,
            "-threaded" => o.threaded = true,
            "-with-rtsopts" => {
                let opt = value(&mut i)?;
                match &mut o.with_rtsopts {
                    Some(existing) => {
                        if !existing.is_empty() && !opt.is_empty() {
                            existing.push(' ');
                        }
                        existing.push_str(&opt);
                    }
                    None => o.with_rtsopts = Some(opt),
                }
            }
            "-dynamic-too" => o.dynamic_too = true,
            "-o" => o.output = Some(value(&mut i)?),
            "-odir" => o.odir = Some(PathBuf::from(value(&mut i)?)),
            "-hidir" => o.hidir = Some(PathBuf::from(value(&mut i)?)),
            "-outputdir" => {
                let d = PathBuf::from(value(&mut i)?);
                o.odir = Some(d.clone());
                o.hidir = Some(d);
            }
            "-hisuf" => o.hisuf = value(&mut i)?,
            "-osuf" => o.osuf = value(&mut i)?,
            "-dynosuf" => o.dynosuf = value(&mut i)?,
            "-dynhisuf" => o.dynhisuf = value(&mut i)?,
            "-package-db" => o.package_dbs.push(absolute(&value(&mut i)?)),
            "-package-env" => o.package_env = Some(value(&mut i)?),
            "-package-id" => o.package_ids.push(value(&mut i)?),
            "-package" => o.package_names.push(value(&mut i)?),
            "-this-unit-id" => o.this_unit = Some(value(&mut i)?),
            "-hide-all-packages" => o.hide_all = true,
            "-no-user-package-db" | "-no-user-package-conf" => o.no_user_db = true,
            "-no-global-package-db" => o.no_global_db = true,
            "-global-package-db" => o.no_global_db = false,
            "-user-package-db" => o.no_user_db = false,
            "-clear-package-db" => {
                o.package_dbs.clear();
                o.no_global_db = true;
                o.no_user_db = true;
            }
            "-cpp" => o.flags.push("-XCPP".into()),
            "-i" => o.search = Some(Vec::new()),
            "-v" => o.verbosity = 3,
            // GHC's levels: `-O` is `-O1`, and any level above 2 is `-O2`.
            "-O" => o.opt_level = 1,
            _ if a.starts_with("-O") && a.len() > 2 && a[2..].chars().all(|c| c.is_ascii_digit()) => {
                o.opt_level = a[2..].parse::<u32>().map_or(2, |n| n.min(2) as u8);
            }
            "-F" => o.flags.push("-F".into()),
            "-pgmF" => {
                let pgm = value(&mut i)?;
                o.flags.push(format!("-pgmF={pgm}"));
            }
            "-optF" => {
                let opt = value(&mut i)?;
                o.flags.push(format!("-optF={opt}"));
            }
            _ if a.starts_with("-optF") => o.flags.push(format!("-optF={}", drop_eq(&a[5..]))),
            _ if a.starts_with("-pgmF") => o.flags.push(format!("-pgmF={}", drop_eq(&a[5..]))),
            _ if VALUE_FLAGS.contains(&a) => i += 1,
            _ if a.starts_with("-v") && a[2..].chars().all(|c| c.is_ascii_digit()) => {
                o.verbosity = a[2..].parse().unwrap_or(1);
            }
            _ if a.starts_with("-i") => {
                let dirs = o.search.get_or_insert_with(Vec::new);
                dirs.extend(a[2..].split(':').filter(|d| !d.is_empty()).map(PathBuf::from));
            }
            _ if a.starts_with("-X") || a == "-dcore-lint" => o.flags.push(a.to_string()),
            _ if a.starts_with("-W") || a == "-w" || a.starts_with("-fwarn-") || a.starts_with("-fno-warn-") => o.flags.push(a.to_string()),
            _ if a.starts_with("-D") || a.starts_with("-U") => o.flags.push(a.to_string()),
            _ if a.starts_with("-I") && a.len() > 2 => o.flags.push(format!("-I{}", absolute(&a[2..]).display())),
            _ if a.starts_with("-optP") => {
                let opt = drop_eq(&a[5..]);
                if optp_include {
                    o.flags.push(format!("-include={}", absolute(opt).display()));
                    optp_include = false;
                } else if opt == "-include" {
                    optp_include = true;
                } else if let Some(file) = opt.strip_prefix("-include") {
                    o.flags.push(format!("-include={}", absolute(file).display()));
                } else if opt.starts_with("-D") || opt.starts_with("-U") {
                    o.flags.push(opt.to_string());
                } else if let Some(d) = opt.strip_prefix("-I") {
                    o.flags.push(format!("-I{}", absolute(d).display()));
                }
            }
            _ if a.starts_with("-optcxx") => o.cxx_opts.push(drop_eq(&a[7..]).to_string()),
            "-optc" => {
                let opt = value(&mut i)?;
                o.flags.push(format_cc_option(&opt));
                o.c_opts.push(opt);
            }
            _ if a.starts_with("-optc") => {
                let opt = drop_eq(&a[5..]);
                o.flags.push(format_cc_option(opt));
                o.c_opts.push(opt.to_string());
            }
            "-optl" => {
                let opt = value(&mut i)?;
                o.link_opts.push(opt);
            }
            _ if a.starts_with("-optl") => o.link_opts.push(drop_eq(&a[5..]).to_string()),
            "-l" => {
                let lib = value(&mut i)?;
                o.link_opts.push(format!("-l{lib}"));
            }
            "-L" => {
                let dir = value(&mut i)?;
                o.link_opts.push(format!("-L{dir}"));
            }
            _ if a.starts_with("-l") || a.starts_with("-L") => o.link_opts.push(a.to_string()),
            _ if a.starts_with("-with-rtsopts=") => {
                let opt = &a["-with-rtsopts=".len()..];
                match &mut o.with_rtsopts {
                    Some(existing) => {
                        if !existing.is_empty() && !opt.is_empty() {
                            existing.push(' ');
                        }
                        existing.push_str(opt);
                    }
                    None => o.with_rtsopts = Some(opt.to_string()),
                }
            }
            _ if a.starts_with("-package-env=") => o.package_env = Some(a["-package-env=".len()..].to_string()),
            _ if a.starts_with("-package-db=") => o.package_dbs.push(absolute(&a["-package-db=".len()..])),
            // Warnings, optimisation, code generation and debugging flags change nothing here.
            _ if a.starts_with('-') && a.len() > 1 => {}
            _ => o.inputs.push(a.to_string()),
        }
        i += 1;
    }
    Ok(o)
}

fn format_cc_option(opt: &str) -> String {
    if let Some(dir) = opt.strip_prefix("-I").filter(|d| !d.is_empty()) {
        format!("-cc-option=-I{}", absolute(dir).display())
    } else {
        format!("-cc-option={opt}")
    }
}

/// GHC's flag parser drops one `=` between a prefix flag and its argument, so `-optc=-Wall` is
/// `-optc-Wall` (`GHC.Driver.CmdLine.dropEq`).
pub fn drop_eq(arg: &str) -> &str {
    arg.strip_prefix('=').unwrap_or(arg)
}

/// The answer of an information mode.
pub fn info(what: &str) -> String {
    let libdir = driver::default_lib_dir();
    let libdir = std::fs::canonicalize(&libdir).unwrap_or(libdir);
    let global = libdir.join("package.conf.d");
    match what {
        "version" => format!("The Shit Haskell Compilation System, version {VERSION}\n"),
        // cabal reads the version here, refuses old GHCs and chooses its flags by it.
        "numeric-version" => format!("{GHC_COMPAT_VERSION}\n"),
        "libdir" => format!("{}\n", libdir.display()),
        "global-db" => format!("{}\n", global.display()),
        "languages" => {
            let mut out = String::new();
            for l in crate::syntax::extensions::supported_languages() {
                out.push_str(&l);
                out.push('\n');
            }
            out
        }
        _ => {
            let fields: Vec<(&str, String)> = vec![
                ("Project name", "The Shit Haskell Compilation System".into()),
                ("C compiler command", "gcc".into()),
                ("C compiler flags", String::new()),
                ("C++ compiler command", "g++".into()),
                ("C++ compiler flags", String::new()),
                ("C compiler link flags", "-Wl,--no-as-needed".into()),
                ("C compiler supports -no-pie", "YES".into()),
                ("CPP command", "gcc".into()),
                ("CPP flags", "-E".into()),
                ("Haskell CPP command", "gcc".into()),
                ("Haskell CPP flags", "-E -undef -traditional".into()),
                ("ld supports compact unwind", "NO".into()),
                ("ld supports filelist", "NO".into()),
                ("ld supports single module", "NO".into()),
                ("ld is GNU ld", "YES".into()),
                ("Merge objects command", "ld".into()),
                ("Merge objects flags", "-r".into()),
                ("Merge objects supports response files", "YES".into()),
                ("ar command", "ar".into()),
                ("ar flags", "q".into()),
                ("ar supports at file", "YES".into()),
                ("ar supports -L", "NO".into()),
                ("ranlib command", "ranlib".into()),
                ("cross compiling", "NO".into()),
                ("target platform string", "x86_64-unknown-linux".into()),
                ("target os", "OSLinux".into()),
                ("target arch", "ArchX86_64".into()),
                ("target word size", "8".into()),
                ("target word big endian", "NO".into()),
                ("target has GNU nonexec stack", "YES".into()),
                ("target has .ident directive", "YES".into()),
                ("target has subsections via symbols", "NO".into()),
                ("target has libm", "YES".into()),
                ("Unregisterised", "NO".into()),
                ("LLVM target", "x86_64-unknown-linux".into()),
                ("LLVM llc command", String::new()),
                ("LLVM opt command", String::new()),
                ("LLVM llvm-as command", String::new()),
                ("Use inplace MinGW toolchain", "NO".into()),
                ("target RTS linker only supports shared libraries", "NO".into()),
                ("Use interpreter", "NO".into()),
                ("Support SMP", "YES".into()),
                ("RTS ways", "v thr".into()),
                ("Tables next to code", "YES".into()),
                ("Leading underscore", "NO".into()),
                ("Use LibFFI", "NO".into()),
                ("RTS expects libdw", "NO".into()),
                ("Relative Global Package DB", "package.conf.d".into()),
                ("Project version", VERSION.into()),
                ("GHC compatibility version", GHC_COMPAT_VERSION.into()),
                // Cabal derives the compiler ABI tag from this identifier.
                ("Project Unit Id", format!("ghc-{GHC_COMPAT_VERSION}")),
                ("Build platform", "x86_64-unknown-linux".into()),
                ("Host platform", "x86_64-unknown-linux".into()),
                ("Target platform", "x86_64-unknown-linux".into()),
                ("Have interpreter", "NO".into()),
                ("Object splitting supported", "NO".into()),
                ("Have native code generator", "YES".into()),
                ("Per-module native objects", "NO".into()),
                ("target has RTS linker", "NO".into()),
                ("Target default backend", "native code generator".into()),
                ("Support dynamic-too", "NO".into()),
                ("Support parallel --make", "NO".into()),
                ("Support reexported-modules", "YES".into()),
                ("Support thinning and renaming package flags", "YES".into()),
                ("Support Backpack", "NO".into()),
                ("Requires unified installed package IDs", "YES".into()),
                ("Uses package keys", "YES".into()),
                ("Uses unit IDs", "YES".into()),
                ("GHC Dynamic", "NO".into()),
                ("GHC Profiled", "NO".into()),
                ("Debug on", "NO".into()),
                ("LibDir", libdir.display().to_string()),
                ("Global Package DB", global.display().to_string()),
            ];
            let mut out = String::new();
            for (i, (k, v)) in fields.iter().enumerate() {
                out.push_str(if i == 0 { " [" } else { " ," });
                out.push_str(&format!("({},{})\n", show_string(k), show_string(v)));
            }
            out.push_str(" ]\n");
            out
        }
    }
}

/// A string as Haskell's `show` writes it.
fn show_string(s: &str) -> String {
    let mut out = String::from("\"");
    for c in s.chars() {
        match c {
            '"' => out.push_str("\\\""),
            '\\' => out.push_str("\\\\"),
            '\n' => out.push_str("\\n"),
            c => out.push(c),
        }
    }
    out.push('"');
    out
}

/// The package environment file in effect, as GHC finds one: `-package-env`, then `GHC_ENVIRONMENT`,
/// then Cabal's `.ghc.environment.*` in the current directory or a parent, then hsc's
/// default user environment. `-` means none.
fn environment_file(o: &Opts) -> Option<PathBuf> {
    let named = o.package_env.clone().or_else(|| std::env::var("GHC_ENVIRONMENT").ok());
    if let Some(n) = named {
        if n == "-" {
            return None;
        }
        let p = PathBuf::from(&n);
        if p.is_file() {
            return Some(p);
        }
        // A bare name is an environment in the user's directory.
        return version::user_path(&Path::new("environments").join(n));
    }
    let local = version::ghc_environment_file_name();
    let mut dir = std::env::current_dir().ok();
    while let Some(d) = dir {
        let path = d.join(&local);
        if path.is_file() {
            return Some(path);
        }
        dir = d.parent().map(Path::to_path_buf);
    }
    let default = version::user_path(Path::new("environments/default"))?;
    default.is_file().then_some(default)
}

/// Applies a package environment file: its lines are package flags, and only the packages it names
/// are visible (as with `-hide-all-packages`).
fn apply_environment(o: &mut Opts) -> Result<(), String> {
    let Some(path) = environment_file(o) else { return Ok(()) };
    let text = std::fs::read_to_string(&path).map_err(|e| format!("{}: {e}", path.display()))?;
    if o.verbosity > 0 {
        eprintln!("Loaded package environment from {}", path.display());
    }
    o.hide_all = true;
    for line in text.lines() {
        let line = line.trim();
        let (cmd, arg) = line.split_once(char::is_whitespace).map(|(c, a)| (c, a.trim())).unwrap_or((line, ""));
        match cmd {
            "clear-package-db" => {
                o.package_dbs.clear();
                o.no_global_db = true;
                o.no_user_db = true;
            }
            "global-package-db" => o.no_global_db = false,
            "user-package-db" => o.no_user_db = false,
            "package-db" => o.package_dbs.push(PathBuf::from(arg)),
            "package-id" => o.package_ids.push(arg.to_string()),
            "package" => o.package_names.push(arg.to_string()),
            _ => {}
        }
    }
    Ok(())
}

/// The package databases a compilation reads, in order.
fn db_stack(o: &Opts) -> Vec<PathBuf> {
    let mut dbs = Vec::new();
    if !o.no_global_db {
        dbs.push(pkg::global_db_path());
    }
    if !o.no_user_db {
        if let Some(u) = pkg::user_db_path() {
            dbs.push(u);
        }
    }
    dbs.extend(o.package_dbs.iter().cloned());
    dbs
}

/// A `-package-id` or `-package` argument: the package, and the renamings of a
/// `"pkg (A as B, C)"` form (from, to).
pub fn split_package_arg(arg: &str) -> (String, Vec<(String, String)>) {
    let Some((pkg, rest)) = arg.split_once('(') else { return (arg.trim().to_string(), Vec::new()) };
    let body = rest.split(')').next().unwrap_or("");
    let renames = body
        .split(',')
        .filter_map(|item| match item.split_whitespace().collect::<Vec<_>>().as_slice() {
            [m] => Some((m.to_string(), m.to_string())),
            [m, "as", n] => Some((m.to_string(), n.to_string())),
            _ => None,
        })
        .collect();
    (pkg.trim().to_string(), renames)
}

/// The import directories of the packages a compilation can use: the closure of the packages it
/// names, and every exposed package unless `-hide-all-packages`.
/// The import directories of the packages in scope, and their include directories (which the C
/// preprocessor searches, as GHC's does).
fn package_dirs(o: &Opts) -> Result<(Vec<PathBuf>, Vec<PathBuf>, Vec<String>), String> {
    let stack = pkg::Stack::load(&db_stack(o))?;
    // `-package-id "uid (A as B, C)"` (Cabal's `mixins`): the unit, and its modules under new names.
    let mut roots: Vec<String> = Vec::new();
    let mut mixins: Vec<(String, String, String)> = Vec::new();
    for id in &o.package_ids {
        let (uid, renames) = split_package_arg(id);
        roots.push(uid.clone());
        mixins.extend(renames.into_iter().map(|(from, to)| (uid.clone(), from, to)));
    }
    for n in &o.package_names {
        let (n, renames) = split_package_arg(n);
        let p = stack.by_name(&n).ok_or_else(|| format!("<command line>: cannot satisfy -package {n}"))?;
        roots.push(p.id());
        mixins.extend(renames.into_iter().map(|(from, to)| (p.id(), from, to)));
    }
    if !o.hide_all {
        for db in &stack.dbs {
            for p in &db.packages {
                if p.get("exposed").is_none_or(|e| e.eq_ignore_ascii_case("true")) {
                    roots.push(p.id());
                }
            }
        }
    }
    // A package being built does not see an older registration of itself.
    if let Some(me) = &o.this_unit {
        roots.retain(|r| r != me);
    }
    let pkgs = stack.closure(&roots)?;
    let mut mixin_flags = Vec::new();
    for (uid, from, to) in &mixins {
        let p = stack.by_id(uid).ok_or_else(|| format!("<command line>: cannot satisfy -package-id {uid}"))?;
        if let Some(dir) = p.list("import-dirs").into_iter().next() {
            mixin_flags.push(format!("{}{to}={from}={dir}", crate::driver::MIXIN_FLAG));
        }
    }
    // The packages in scope (not their dependencies) have MIN_VERSION_ macros.
    let mut visible = mixin_flags;
    for r in &roots {
        if let Some(p) = stack.by_id(r) {
            let flag = format!("-hsc-pkgver={}:{}", p.name(), p.version());
            if !visible.contains(&flag) {
                visible.push(flag);
            }
        }
    }
    // Reexported modules (`Happy.Paths from unit:Paths_happy_lib`), of every package the program
    // uses (an installed module may import its package's dependency's reexport): the name, the
    // module it is, and that unit's import directory (`driver::REEXPORT_FLAG`).
    for p in &pkgs {
        for (name, unit, real) in p.reexports() {
            let Some(dir) = stack.by_id(&unit).and_then(|u| u.list("import-dirs").into_iter().next()) else { continue };
            let flag = format!("{}{name}={real}={dir}", crate::driver::REEXPORT_FLAG);
            if !visible.contains(&flag) {
                visible.push(flag);
            }
        }
    }
    // Per-package direct dependencies: an installed package's module resolves imports against its
    // own declared dependencies even when another package in the build exposes the same module
    // name (e.g. `base16` vs `base16-bytestring`, `base64` vs `base64-bytestring`).
    for p in &pkgs {
        for pdir in p.list("import-dirs") {
            for dep in p.list("depends") {
                if let Some(dp) = stack.by_id(&dep) {
                    for ddir in dp.list("import-dirs") {
                        let flag = format!("{}{pdir}={ddir}", crate::driver::PKGDEP_FLAG);
                        if !visible.contains(&flag) {
                            visible.push(flag);
                        }
                    }
                }
            }
            for hidden in p.list("hidden-modules") {
                let flag = format!("{}{pdir}={hidden}", crate::driver::HIDDEN_MOD_FLAG);
                if !visible.contains(&flag) {
                    visible.push(flag);
                }
            }
        }
    }
    let mut dirs = Vec::new();
    let mut includes = Vec::new();
    // The packages named directly come before all transitive dependencies in the search.
    for r in roots.iter().rev() {
        if let Some(p) = stack.by_id(r) {
            for d in p.list("import-dirs") {
                let d = PathBuf::from(d);
                if !dirs.contains(&d) {
                    dirs.push(d);
                }
            }
        }
    }
    for p in pkgs.iter().rev() {
        for d in p.list("import-dirs") {
            let d = PathBuf::from(d);
            if !dirs.contains(&d) {
                dirs.push(d);
            }
        }
        for d in p.list("include-dirs") {
            let d = PathBuf::from(d);
            if !includes.contains(&d) {
                includes.push(d);
            }
        }
        // A package built by a build tool keeps its C code in its library archive.
        for lib in p.list("hs-libraries") {
            for d in p.list("library-dirs") {
                let a = PathBuf::from(&d).join(format!("lib{lib}.a"));
                let flag = format!("-hsc-archive={}", a.display());
                if a.is_file() && !visible.contains(&flag) {
                    visible.push(flag);
                    break;
                }
            }
        }
        for lib in p.list("extra-libraries") {
            let flag = format!("-hsc-lib={lib}");
            if !visible.contains(&flag) {
                visible.push(flag);
            }
        }
        for dir in p.list("extra-lib-dirs") {
            let flag = format!("-hsc-libdir={dir}");
            if !visible.contains(&flag) {
                visible.push(flag);
            }
        }
        for opt in p.list("ld-options") {
            let flag = format!("-hsc-ldopt={opt}");
            if !visible.contains(&flag) {
                visible.push(flag);
            }
        }
    }
    Ok((dirs, includes, visible))
}

/// An input that names a source file (rather than a module).
fn is_file_input(s: &str) -> bool {
    s.ends_with(".hs") || s.ends_with(".lhs") || s.contains('/')
}

fn is_c_input(s: &str) -> bool {
    [".c", ".cc", ".cpp", ".cxx", ".s", ".S"].iter().any(|e| s.ends_with(e))
}

/// The object file of a module or input in the output directory: `dir/A/B.o`.
fn out_path(dir: &Option<PathBuf>, module: &str, source: &Path, suffix: &str) -> PathBuf {
    match dir {
        Some(d) => d.join(format!("{}.{suffix}", module.replace('.', "/"))),
        None => source.with_extension(suffix),
    }
}

/// Builds a minimal valid ELF64 little-endian relocatable object (`ET_REL`) containing only
/// `.note.GNU-stack`, an empty `.symtab`/`.strtab`, and `.shstrtab`. Accepted cleanly by `ar`,
/// `ld`, `lld`, `gcc`, `objdump`, and `readelf` without spawning an external compiler process.
#[cfg(all(target_os = "linux", any(target_arch = "x86_64", target_arch = "aarch64")))]
fn minimal_empty_elf64() -> Vec<u8> {
    #[cfg(target_arch = "x86_64")]
    const E_MACHINE: u16 = 62; // EM_X86_64
    #[cfg(target_arch = "aarch64")]
    const E_MACHINE: u16 = 183; // EM_AARCH64

    // Section string table: "\0.note.GNU-stack\0.symtab\0.strtab\0.shstrtab\0"
    const SHSTRTAB: &[u8] = b"\0.note.GNU-stack\0.symtab\0.strtab\0.shstrtab\0";
    const OFF_NOTE_NAME: u32 = 1;
    const OFF_SYMTAB_NAME: u32 = 17;
    const OFF_STRTAB_NAME: u32 = 25;
    const OFF_SHSTRTAB_NAME: u32 = 33;

    const EHDR_SIZE: usize = 64;
    const SYMTAB_OFF: usize = EHDR_SIZE; // 64 (8-byte aligned)
    const SYMTAB_SIZE: usize = 24; // 1 null Elf64_Sym
    const STRTAB_OFF: usize = SYMTAB_OFF + SYMTAB_SIZE; // 88
    const STRTAB_SIZE: usize = 1; // "\0"
    const SHSTRTAB_OFF: usize = STRTAB_OFF + STRTAB_SIZE; // 89
    const SHSTRTAB_SIZE: usize = SHSTRTAB.len(); // 43
    const SHDRS_OFF: usize = (SHSTRTAB_OFF + SHSTRTAB_SIZE + 7) & !7; // 136 (8-byte aligned)
    const NUM_SHDRS: u16 = 5;

    let mut buf = Vec::with_capacity(SHDRS_OFF + (NUM_SHDRS as usize) * 64);
    let push_u16 = |b: &mut Vec<u8>, v: u16| b.extend_from_slice(&v.to_le_bytes());
    let push_u32 = |b: &mut Vec<u8>, v: u32| b.extend_from_slice(&v.to_le_bytes());
    let push_u64 = |b: &mut Vec<u8>, v: u64| b.extend_from_slice(&v.to_le_bytes());

    // Elf64_Ehdr (64 bytes)
    buf.extend_from_slice(&[
        0x7f, b'E', b'L', b'F', // e_ident[0..4]
        2,                      // ELFCLASS64
        1,                      // ELFDATA2LSB
        1,                      // EV_CURRENT
        0,                      // ELFOSABI_NONE
        0, 0, 0, 0, 0, 0, 0, 0, // padding
    ]);
    push_u16(&mut buf, 1); // ET_REL
    push_u16(&mut buf, E_MACHINE);
    push_u32(&mut buf, 1); // EV_CURRENT
    push_u64(&mut buf, 0); // e_entry
    push_u64(&mut buf, 0); // e_phoff
    push_u64(&mut buf, SHDRS_OFF as u64); // e_shoff
    push_u32(&mut buf, 0); // e_flags
    push_u16(&mut buf, EHDR_SIZE as u16); // e_ehsize
    push_u16(&mut buf, 0); // e_phentsize
    push_u16(&mut buf, 0); // e_phnum
    push_u16(&mut buf, 64); // e_shentsize
    push_u16(&mut buf, NUM_SHDRS); // e_shnum
    push_u16(&mut buf, 4); // e_shstrndx (.shstrtab)
    debug_assert_eq!(buf.len(), SYMTAB_OFF);

    // .symtab: single null symbol (24 zero bytes)
    buf.resize(SYMTAB_OFF + SYMTAB_SIZE, 0);
    // .strtab: "\0"
    buf.push(0);
    // .shstrtab
    buf.extend_from_slice(SHSTRTAB);
    // Pad to 8-byte alignment for section header table
    buf.resize(SHDRS_OFF, 0);

    let push_shdr = |b: &mut Vec<u8>,
                     sh_name: u32,
                     sh_type: u32,
                     sh_flags: u64,
                     sh_offset: u64,
                     sh_size: u64,
                     sh_link: u32,
                     sh_info: u32,
                     sh_addralign: u64,
                     sh_entsize: u64| {
        push_u32(b, sh_name);
        push_u32(b, sh_type);
        push_u64(b, sh_flags);
        push_u64(b, 0); // sh_addr
        push_u64(b, sh_offset);
        push_u64(b, sh_size);
        push_u32(b, sh_link);
        push_u32(b, sh_info);
        push_u64(b, sh_addralign);
        push_u64(b, sh_entsize);
    };

    // [0] NULL
    push_shdr(&mut buf, 0, 0, 0, 0, 0, 0, 0, 0, 0);
    // [1] .note.GNU-stack (SHT_PROGBITS = 1, non-executable stack marker)
    push_shdr(&mut buf, OFF_NOTE_NAME, 1, 0, SYMTAB_OFF as u64, 0, 0, 0, 1, 0);
    // [2] .symtab (SHT_SYMTAB = 2, link=.strtab(3), info=1 first non-local)
    push_shdr(&mut buf, OFF_SYMTAB_NAME, 2, 0, SYMTAB_OFF as u64, SYMTAB_SIZE as u64, 3, 1, 8, 24);
    // [3] .strtab (SHT_STRTAB = 3)
    push_shdr(&mut buf, OFF_STRTAB_NAME, 3, 0, STRTAB_OFF as u64, STRTAB_SIZE as u64, 0, 0, 1, 0);
    // [4] .shstrtab (SHT_STRTAB = 3)
    push_shdr(&mut buf, OFF_SHSTRTAB_NAME, 3, 0, SHSTRTAB_OFF as u64, SHSTRTAB_SIZE as u64, 0, 0, 1, 0);
    buf
}

/// An empty object file (written where GHC writes a module's object code: hsc keeps the code of a
/// package in its sources until a program is built).
fn empty_object(path: &Path) -> Result<(), String> {
    if path.is_file() {
        return Ok(());
    }
    if let Some(d) = path.parent() {
        std::fs::create_dir_all(d).map_err(|e| format!("{}: {e}", d.display()))?;
    }
    #[cfg(all(target_os = "linux", any(target_arch = "x86_64", target_arch = "aarch64")))]
    {
        static EMPTY_ELF: std::sync::OnceLock<Vec<u8>> = std::sync::OnceLock::new();
        let bytes = EMPTY_ELF.get_or_init(minimal_empty_elf64);
        std::fs::write(path, bytes).map_err(|e| format!("{}: {e}", path.display()))?;
        return Ok(());
    }
    #[cfg(not(all(target_os = "linux", any(target_arch = "x86_64", target_arch = "aarch64"))))]
    {
        let st = std::process::Command::new("gcc")
            .args(["-c", "-x", "c", "/dev/null", "-o"])
            .arg(path)
            .status();
        if !st.is_ok_and(|s| s.success()) {
            std::fs::write(path, b"").map_err(|e| format!("{}: {e}", path.display()))?;
        }
        Ok(())
    }
}

/// Reports legacy language flags from this invocation before source pragmas are applied.
pub fn check_command_line_flags(flags: &[String]) -> Result<(), String> {
    let mut warning_options = WarningOptions::default();
    for flag in flags {
        warning_options.apply(flag);
    }
    let Some(fatal) = warning_options.level(Warning::DeprecatedFlags) else { return Ok(()) };
    let warnings: Vec<_> = flags.iter()
        .filter_map(|flag| flag.strip_prefix("-X"))
        .filter_map(crate::syntax::extensions::deprecated_extension)
        .map(|message| diagnostic::warning(
            Path::new("command line"), None, Default::default(), &message, Warning::DeprecatedFlags, fatal,
        ))
        .collect();
    if !warnings.is_empty() {
        let diagnostics = warnings.join("\n\n");
        if fatal {
            return Err(diagnostics);
        }
        eprintln!("{diagnostics}");
    }
    Ok(())
}

/// Runs a compilation. Answers the exit status.
pub fn compile(o: &Opts) -> Result<i32, String> {
    // C inputs go to the C compiler.
    let c_inputs: Vec<&String> = o.inputs.iter().filter(|i| is_c_input(i) || i.ends_with(".cmm")).collect();
    let any_c = !c_inputs.is_empty();
    // Their objects are linked into the program, as GHC does (`ghc Main.hs cbits.c`).
    let mut c_objects: Vec<String> = Vec::new();
    // The include directories of the packages in scope, as GHC passes them to the C compiler
    // (unix-compat's cbits include unix's HsUnixConfig.h).
    let pkg_includes: Vec<PathBuf> = if any_c { package_dirs(o).map(|(_, inc, _)| inc).unwrap_or_default() } else { Vec::new() };
    for c in c_inputs.iter().filter(|_| !o.no_code) {
        // A C file's object keeps its path under the output directory (`cbits/a.c` gives
        // `odir/cbits/a.o`), as GHC places it.
        let out = match (&o.output, o.no_link, &o.odir) {
            (Some(out), true, _) if c_inputs.len() == 1 => PathBuf::from(out),
            (_, _, Some(dir)) if Path::new(c.as_str()).is_relative() => dir.join(Path::new(c.as_str()).with_extension(&o.osuf)),
            _ => Path::new(c.as_str()).with_extension(&o.osuf),
        };
        if let Some(d) = out.parent().filter(|d| !d.as_os_str().is_empty()) {
            std::fs::create_dir_all(d).map_err(|e| format!("{}: {e}", d.display()))?;
        }
        // Cmm (a package's `cmm-sources`, ghc-heap's HeapPrim.cmm): hsc has no Cmm, and the
        // primitives it defines are not called; its object is empty.
        if c.ends_with(".cmm") {
            empty_object(&out)?;
            continue;
        }
        let is_cxx = [".cc", ".cpp", ".cxx"].iter().any(|e| c.ends_with(e));
        let st = std::process::Command::new("gcc")
            .arg("-c")
            .arg(c.as_str())
            .arg("-o")
            .arg(&out)
            // Position independent: the interpreter loads C objects as a shared library.
            .arg("-fPIC")
            .args(if is_cxx { &o.cxx_opts } else { &o.c_opts })
            .args(o.flags.iter().filter(|f| f.starts_with("-I") || f.starts_with("-D")))
            .args(pkg_includes.iter().map(|d| format!("-I{}", d.display())))
            // The RTS headers (HsFFI.h), as GHC passes its own include directory.
            .arg(format!("-I{}", driver::default_lib_dir().join("include").display()))
            .status()
            .map_err(|e| format!("gcc: {e}"))?;
        if !st.success() {
            return Ok(1);
        }
        c_objects.push(out.display().to_string());
    }
    if o.no_code {
        if let Some(missing) = c_inputs.iter().find(|path| !Path::new(path.as_str()).is_file()) {
            return Err(format!("<command line>: does not exist: {missing}"));
        }
    }
    let with_objects;
    let o = if c_objects.is_empty() || o.no_link {
        o
    } else {
        with_objects = Opts { inputs: o.inputs.iter().cloned().chain(c_objects).collect(), ..o.clone() };
        &with_objects
    };
    let hs_inputs: Vec<&String> = o.inputs.iter().filter(|i| !is_c_input(i) && !i.ends_with(".cmm") && !i.ends_with(".o") && !i.ends_with(".a")).collect();
    if hs_inputs.is_empty() {
        if !any_c {
            return Err("no input files".into());
        }
        return Ok(0);
    }
    if o.shared && !o.no_code {
        // A shared library of a package: hsc keeps a package's code in its sources, so the library is
        // an empty object.
        if let Some(out) = &o.output {
            empty_object(Path::new(out))?;
        }
        return Ok(0);
    }
    let search: Vec<PathBuf> = match &o.search {
        Some(dirs) => dirs.clone(),
        None => vec![PathBuf::from(".")],
    };
    if o.abi_hash {
        return abi_hash(o, &search, &hs_inputs);
    }
    let mut with_env;
    let o = if o.package_env.as_deref() != Some("-") {
        with_env = o.clone();
        apply_environment(&mut with_env)?;
        &with_env
    } else {
        o
    };
    let (pkg_dirs, pkg_includes, visible) = package_dirs(o)?;
    // The packages' include directories come after the command line's; the versions of the
    // packages in scope are the preprocessor's MIN_VERSION_ macros.
    let with_includes;
    let o = {
        let mut c = o.clone();
        c.flags.extend(pkg_includes.iter().map(|d| format!("-I{}", d.display())));
        c.flags.extend(visible);
        with_includes = c;
        &with_includes
    };
    // The modules to build: the files given, and the modules named (found in the search path).
    let mut targets: Vec<(String, PathBuf)> = Vec::new();
    for inp in &hs_inputs {
        if is_file_input(inp) {
            let path = PathBuf::from(inp.as_str());
            if !path.is_file() {
                return Err(format!("can't find file: {inp}"));
            }
            targets.push((driver::module_name_of(&path, &o.flags)?, path));
        } else {
            let mut d = driver::Driver::new(search.clone(), pkg_dirs.clone(), o.flags.clone());
            // The program's module of that name, before a package's (see `home_wired_key`).
            let key = d.home_wired_key(inp).unwrap_or_else(|| inp.to_string());
            let f = d.find_module(&key).filter(|f| f.home).ok_or_else(|| {
                format!("<no location info>: error:\n    Could not find module ‘{inp}’\n    It is not a module in the current program, or in any known package.")
            })?;
            targets.push((inp.to_string(), f.path));
        }
    }
    let mut files = std::collections::HashMap::new();
    for (module, path) in &targets {
        if let Some(first) = files.insert(module, path) {
            return Err(format!("<no location info>: error:\n    Module ‘{module}’ is defined in multiple files: {} and {}", first.display(), path.display()));
        }
    }
    let main_module = o.main_is.as_ref().map_or("Main", |(module, _)| module);
    let main_target = targets.iter().position(|(m, _)| m == main_module);
    if !o.no_link && !o.no_code && o.output.is_some() && main_target.is_none() {
        return Err(format!("<no location info>: error:\n    Output was redirected with -o, but there is no module named ‘{main_module}’."));
    }
    let link = !o.no_link && !o.no_code && main_target.is_some();
    // A program: its sources are compiled together, from its main module. A file given with its own
    // directory is searched there too, as GHC does when no -i is given.
    if link {
        let (_, main_path) = targets[main_target.unwrap_or(0)].clone();
        let mut search = search.clone();
        if o.search.is_none() {
            if let Some(dir) = main_path.parent().filter(|d| !d.as_os_str().is_empty()) {
                search.insert(0, dir.to_path_buf());
            }
        }
        let exe = match &o.output {
            Some(out) => PathBuf::from(out),
            None => main_path.with_extension(""),
        };
        return build_program(o, search, pkg_dirs, &main_path, &exe, &targets);
    }
    // Modules of a package: each is checked (with everything it imports) and gets its interface.
    let mut d = driver::Driver::new(search.clone(), pkg_dirs, o.flags.clone());
    d.objects = o.inputs.iter().filter(|i| i.ends_with(".o") || i.ends_with(".a")).map(PathBuf::from).collect();
    d.link_opts = o.link_opts.clone();
    d.home_targets.extend(targets.iter().cloned());
    if let Some((module, name)) = &o.main_is {
        d.entry_module = module.clone();
        d.entry_name = name.clone();
    }
    let needs_compile = o.flags.iter().any(|f| f == "-dcore-lint") || std::env::var_os("HSC_DEBUG_BINDS").is_some();
    for (m, path) in &targets {
        if m == main_module {
            if o.no_code || !needs_compile {
                driver::check_with(&mut d, path, &o.flags)?;
            } else {
                driver::compile_with(&mut d, path, &o.flags)?;
            }
        } else {
            let key = d.home_wired_key(m).unwrap_or_else(|| m.clone());
            d.load(&key)?;
        }
    }
    d.load_booted()?;
    for (m, path, home) in d.sources.clone() {
        if !home {
            continue;
        }
        let splices = d.recorded_splices.get(&m).map(|v| v.as_slice()).unwrap_or(&[]);
        if o.no_code {
            if o.write_interface {
                write_interface(o, d.real_name(&m), &path, &o.hisuf, splices, &d.preprocessed)?;
            }
        } else {
            write_outputs(o, d.real_name(&m), &path, splices, &d.preprocessed)?;
        }
    }
    Ok(0)
}

/// `--abi-hash`: a hash of the modules' interfaces. An interface of hsc is its module's source and
/// flags, so the hash is over those (the interface files written in `hidir`, or the sources).
fn abi_hash(o: &Opts, search: &[PathBuf], modules: &[&String]) -> Result<i32, String> {
    let hi_dir = o.hidir.clone().or_else(|| o.odir.clone());
    let d = driver::Driver::new(search.to_vec(), Vec::new(), o.flags.clone());
    let mut ctx = [0u8; 88];
    crate::interp::md5::init(&mut ctx);
    for m in modules {
        let iface = hi_dir.as_ref().map(|h| h.join(format!("{}.{}", m.replace('.', "/"), o.hisuf)));
        let source = match iface.as_ref().and_then(|i| driver::read_interface(i)) {
            Some((src, _)) => src,
            None => d.find_module(m).map(|f| f.path).ok_or_else(|| format!("Could not find module ‘{m}’"))?,
        };
        let text = std::fs::read(&source).map_err(|e| format!("{}: {e}", source.display()))?;
        crate::interp::md5::update(&mut ctx, m.as_bytes());
        crate::interp::md5::update(&mut ctx, &text);
    }
    for f in &o.flags {
        crate::interp::md5::update(&mut ctx, f.as_bytes());
    }
    let digest = crate::interp::md5::finish(&mut ctx);
    println!("{}", digest.iter().map(|b| format!("{b:02x}")).collect::<String>());
    Ok(0)
}

/// The interface and object files of a module of the program.
fn write_interface(
    o: &Opts,
    module: &str,
    path: &Path,
    suffix: &str,
    splices: &[(char, String)],
    preprocessed: &std::collections::HashMap<PathBuf, String>,
) -> Result<(), String> {
    let abs = std::fs::canonicalize(path).unwrap_or_else(|_| path.to_path_buf());
    let hi_dir = o.hidir.clone().or_else(|| o.odir.clone());
    let pre_text = preprocessed.get(&abs).map(String::as_str);
    let boot_path = abs.with_extension("hs-boot");
    let pre_boot = preprocessed.get(&boot_path).map(String::as_str);
    driver::write_interface_with_splices_cached(
        &out_path(&hi_dir, module, path, suffix),
        module,
        &abs,
        path,
        &o.flags,
        splices,
        pre_text,
        pre_boot,
    )
}

fn write_outputs(
    o: &Opts,
    module: &str,
    path: &Path,
    splices: &[(char, String)],
    preprocessed: &std::collections::HashMap<PathBuf, String>,
) -> Result<(), String> {
    write_interface(o, module, path, &o.hisuf, splices, preprocessed)?;
    empty_object(&out_path(&o.odir, module, path, &o.osuf))?;
    if o.dynamic_too {
        write_interface(o, module, path, &o.dynhisuf, splices, preprocessed)?;
        empty_object(&out_path(&o.odir, module, path, &o.dynosuf))?;
    }
    Ok(())
}

/// `runghc`: compiles the program rooted at `main` with the options' packages and runs it in the
/// interpreter, with `args` as its arguments. Answers its exit code.
pub fn run_program(o: &Opts, main: &Path, args: Vec<String>) -> Result<i32, String> {
    let mut search: Vec<PathBuf> = match &o.search {
        Some(dirs) => dirs.clone(),
        None => vec![PathBuf::from(".")],
    };
    if o.search.is_none() {
        if let Some(dir) = main.parent().filter(|d| !d.as_os_str().is_empty()) {
            search.insert(0, dir.to_path_buf());
        }
    }
    let mut with_env = o.clone();
    if o.package_env.as_deref() != Some("-") {
        apply_environment(&mut with_env)?;
    }
    let (pkg_dirs, pkg_includes, visible) = package_dirs(&with_env)?;
    let mut o = with_env;
    o.flags.extend(pkg_includes.iter().map(|d| format!("-I{}", d.display())));
    o.flags.extend(visible);
    let mut d = driver::Driver::new(search, pkg_dirs, o.flags.clone());
    d.objects = o.inputs.iter().filter(|i| i.ends_with(".o") || i.ends_with(".a")).map(PathBuf::from).collect();
    d.link_opts = o.link_opts.clone();
    if let Some((module, name)) = &o.main_is {
        d.entry_module = module.clone();
        d.entry_name = name.clone();
    }
    let binds = driver::compile_with(&mut d, main, &o.flags)?;
    let prog_name = main.file_stem().map(|s| s.to_string_lossy().into_owned()).unwrap_or_else(|| "main".into());
    crate::ccall::set_program_args(std::iter::once(prog_name.clone()).chain(args).collect());
    Ok(driver::run_binds_code(binds, prog_name))
}

/// Builds the executable of a program, unless it is up to date: the record beside it lists the
/// sources it was built from (with their sizes and modification times) and the flags.
fn build_program(
    o: &Opts,
    search: Vec<PathBuf>,
    pkg_dirs: Vec<PathBuf>,
    main_path: &Path,
    exe: &Path,
    targets: &[(String, PathBuf)],
) -> Result<i32, String> {
    let record_path = {
        let name = exe.file_name().map(|s| s.to_string_lossy().into_owned()).unwrap_or_default();
        match &o.odir {
            Some(d) => d.join(format!("{name}.hsc-deps")),
            None => exe.with_file_name(format!(".{name}.hsc-deps")),
        }
    };
    // HSC_DEBUG builds keep symbols: a different executable.
    let mut key = format!(
        "hsc {VERSION}\ncompat {GHC_COMPAT_VERSION}\nnative {}\nopt {}\ndebug {}\nthreaded {}\nrtsopts {}\n",
        o.native,
        o.opt_level,
        std::env::var_os("HSC_DEBUG").is_some(),
        o.threaded,
        o.with_rtsopts.as_deref().unwrap_or("")
    );
    for f in &o.flags {
        key.push_str(&format!("flag {f}\n"));
    }
    for l in &o.link_opts {
        key.push_str(&format!("link {l}\n"));
    }
    key.push_str(&exe_env_key(std::env::vars_os()));
    if let Some((module, name)) = &o.main_is {
        key.push_str(&format!("main {module}.{name}\n"));
    }
    for (module, path) in targets {
        key.push_str(&format!("target {module} {}\n", path.display()));
    }
    for d in search.iter().chain(pkg_dirs.iter()) {
        key.push_str(&format!("dir {}\n", d.display()));
    }
    key.push_str(&format!("compiler {}\n", stamp(&std::env::current_exe().unwrap_or_default())));
    if exe.is_file() {
        if let Ok(old) = std::fs::read_to_string(&record_path) {
            if let Some(rest) = old.strip_prefix(&key) {
                let fresh = rest.lines().all(|l| match l.split_once(' ') {
                    Some((st, p)) => stamp(Path::new(p)) == st,
                    None => false,
                });
                if fresh {
                    return Ok(0);
                }
            }
        }
    }
    let mut d = driver::Driver::new(search, pkg_dirs, o.flags.clone());
    // Objects and archives named on the command line (a build tool's compiled C sources).
    d.objects = o.inputs.iter().filter(|i| i.ends_with(".o") || i.ends_with(".a")).map(PathBuf::from).collect();
    d.link_opts = o.link_opts.clone();
    d.home_targets.extend(targets.iter().cloned());
    if let Some((module, name)) = &o.main_is {
        d.entry_module = module.clone();
        d.entry_name = name.clone();
    }
    let binds = driver::compile_with(&mut d, main_path, &o.flags)?;
    // The program's own modules get their interface and object files, as GHC writes them.
    for (m, path, home) in d.sources.clone() {
        if home && (o.odir.is_some() || o.hidir.is_some()) {
            write_outputs(
                o,
                &m,
                &path,
                d.recorded_splices.get(&m).map(|v| v.as_slice()).unwrap_or(&[]),
                &d.preprocessed,
            )?;
        }
    }
    if o.dump_core {
        for b in &binds {
            println!("{} = {}", b.name, crate::core::pretty::show(&b.body));
        }
        return Ok(0);
    }
    if let Some(dir) = exe.parent().filter(|d| !d.as_os_str().is_empty()) {
        std::fs::create_dir_all(dir).map_err(|e| format!("{}: {e}", dir.display()))?;
    }
    let out = exe.display().to_string();
    let c_sources = d.program_c_code(&binds, &[])?;
    let written = if o.native {
        driver::write_native_with_rts(
            &out,
            &binds,
            &c_sources,
            &driver::numeric_params_for(&d.checker.env, &binds),
            o.threaded,
            o.with_rtsopts.as_deref(),
        )
    } else {
        // The interpreter loads the C sources as a shared library named in the program.
        let mut binds = binds;
        if let Some(lib) = driver::c_sources_library(&c_sources)? {
            binds.push(crate::core::TopBind {
                name: driver::CBITS_BIND.into(),
                body: crate::core::Core::Lit(crate::core::Lit::Str(lib.display().to_string())),
            });
        }
        write_executable(&out, &binds).map_err(|e| e.to_string())
    };
    written.map_err(|e| format!("hsc: cannot write {out}: {e}"))?;
    let mut record = key;
    for (_, p, _) in &d.sources {
        record.push_str(&format!("{} {}\n", stamp(p), p.display()));
    }
    if let Some(dir) = record_path.parent() {
        let _ = std::fs::create_dir_all(dir);
    }
    let _ = std::fs::write(&record_path, record);
    Ok(0)
}

/// The environment switches that change what the optimiser or code generator emits, as lines of
/// an executable's build record: toggling one must rebuild the executable rather than reuse one
/// built without it. Every `HSC_NO_*` switch counts (new ones need no listing here) except
/// `HSC_NO_CACHE`, which changes only where interfaces come from; so does `HSC_ALLOC_SITES`.
/// Sorted by name, so the record does not depend on the environment's order.
fn exe_env_key(vars: impl Iterator<Item = (std::ffi::OsString, std::ffi::OsString)>) -> String {
    let mut lines: Vec<String> = vars
        .filter_map(|(k, v)| {
            let k = k.into_string().ok()?;
            let affects = (k.starts_with("HSC_NO_") && k != "HSC_NO_CACHE" && k != "HSC_NO_NATIVE_CACHE")
                || k == "HSC_ALLOC_SITES";
            affects.then(|| format!("env {k}={}\n", v.to_string_lossy()))
        })
        .collect();
    lines.sort();
    lines.concat()
}

/// A file's size and modification time, as one word.
fn stamp(p: &Path) -> String {
    match std::fs::metadata(p) {
        Ok(m) => {
            let t = m.modified().ok().and_then(|t| t.duration_since(std::time::UNIX_EPOCH).ok()).map(|d| d.as_nanos()).unwrap_or(0);
            format!("{}:{t}", m.len())
        }
        Err(_) => "missing".into(),
    }
}

/// The magic trailer of an executable that carries its program.
pub const MAGIC: &[u8; 8] = b"HSCPROG1";

/// Writes an executable: this binary, then the serialised program, its length, and a magic trailer.
pub fn write_executable(path: &str, binds: &[crate::core::TopBind]) -> std::io::Result<()> {
    let me = std::env::current_exe()?;
    let mut bytes = std::fs::read(me)?;
    if let Some(start) = payload_offset(&bytes) {
        bytes.truncate(start);
    }
    let payload = crate::core::serial::encode(binds);
    bytes.extend_from_slice(&payload);
    bytes.extend_from_slice(&(payload.len() as u64).to_le_bytes());
    bytes.extend_from_slice(MAGIC);
    // Written beside and renamed, so that a running copy of the program is not disturbed.
    let tmp = format!("{path}.hsc-tmp");
    std::fs::write(&tmp, &bytes)?;
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        std::fs::set_permissions(&tmp, std::fs::Permissions::from_mode(0o755))?;
    }
    std::fs::rename(&tmp, path)
}

/// Where an embedded payload starts, if this file has one.
pub fn payload_offset(bytes: &[u8]) -> Option<usize> {
    if bytes.len() < 16 || &bytes[bytes.len() - 8..] != MAGIC {
        return None;
    }
    let len_bytes: [u8; 8] = bytes[bytes.len() - 16..bytes.len() - 8].try_into().ok()?;
    let len = u64::from_le_bytes(len_bytes) as usize;
    (bytes.len() - 16).checked_sub(len)
}

#[cfg(test)]
mod tests {
    use super::{exe_env_key, split_package_arg};

    #[test]
    fn package_args_carry_module_renamings() {
        assert_eq!(split_package_arg("base-4.21.0.0"), ("base-4.21.0.0".into(), vec![]));
        assert_eq!(
            split_package_arg("relude-1.2 (Relude as Prelude, Relude.Extra)"),
            ("relude-1.2".into(), vec![("Relude".into(), "Prelude".into()), ("Relude.Extra".into(), "Relude.Extra".into())])
        );
    }

    #[test]
    fn prefix_flags_drop_one_equals_like_ghc() {
        let args = [
            "-optc=-Wno-pointer-sign",
            "-optcxx=-std=c++17",
            "-optl=-lz",
            "-optc-DA",
            "-optc",
            "-DPCRE2_CODE_UNIT_WIDTH=8",
            "-l",
            "wayland-client",
            "-L",
            "/tmp/lib",
            "x.hs",
        ];
        let o = super::parse(args.iter().map(|s| s.to_string()).collect()).unwrap();
        assert_eq!(o.c_opts, vec!["-Wno-pointer-sign", "-DA", "-DPCRE2_CODE_UNIT_WIDTH=8"]);
        assert_eq!(
            o.flags,
            vec![
                "-cc-option=-Wno-pointer-sign",
                "-cc-option=-DA",
                "-cc-option=-DPCRE2_CODE_UNIT_WIDTH=8",
            ]
        );
        assert_eq!(o.cxx_opts, vec!["-std=c++17"]);
        assert_eq!(o.link_opts, vec!["-lz", "-lwayland-client", "-L/tmp/lib"]);
    }
    use std::ffi::OsString;

    fn key(vars: &[(&str, &str)]) -> String {
        exe_env_key(vars.iter().map(|(k, v)| (OsString::from(k), OsString::from(v))))
    }

    #[test]
    fn exe_env_key_covers_every_no_switch_and_alloc_sites() {
        let k = key(&[
            ("HSC_NO_RULES", "1"),
            ("HSC_NO_SOME_FUTURE_PASS", ""),
            ("HSC_ALLOC_SITES", "1"),
            ("HSC_NO_CACHE", "1"),
            ("HSC_DEBUG_RULES", "1"),
            ("HSC_TIME", "1"),
            ("PATH", "/bin"),
        ]);
        assert_eq!(k, "env HSC_ALLOC_SITES=1\nenv HSC_NO_RULES=1\nenv HSC_NO_SOME_FUTURE_PASS=\n");
    }

    #[test]
    fn exe_env_key_is_order_independent_and_distinguishes_switches() {
        let a = key(&[("HSC_NO_ETA", "1"), ("HSC_NO_FLOAT", "1")]);
        assert_eq!(a, key(&[("HSC_NO_FLOAT", "1"), ("HSC_NO_ETA", "1")]));
        assert_ne!(a, key(&[("HSC_NO_ETA", "1")]));
        // A switch is on when present, whatever its value: `=0` still changes the build.
        assert_ne!(key(&[]), key(&[("HSC_NO_ETA", "0")]));
        assert_eq!(key(&[]), key(&[("HSC_NO_CACHE", "1"), ("HSC_DEBUG", "1")]));
    }

    #[cfg(all(target_os = "linux", any(target_arch = "x86_64", target_arch = "aarch64")))]
    #[test]
    fn minimal_empty_elf64_has_valid_header_and_sections() {
        let bytes = super::minimal_empty_elf64();
        assert_eq!(&bytes[0..4], b"\x7fELF");
        assert_eq!(bytes[4], 2); // ELFCLASS64
        assert_eq!(bytes[5], 1); // ELFDATA2LSB
        assert_eq!(u16::from_le_bytes(bytes[16..18].try_into().unwrap()), 1); // ET_REL
        let shoff = u64::from_le_bytes(bytes[40..48].try_into().unwrap()) as usize;
        let shentsize = u16::from_le_bytes(bytes[58..60].try_into().unwrap()) as usize;
        let shnum = u16::from_le_bytes(bytes[60..62].try_into().unwrap()) as usize;
        let shstrndx = u16::from_le_bytes(bytes[62..64].try_into().unwrap()) as usize;
        assert_eq!(shoff % 8, 0);
        assert_eq!(shentsize, 64);
        assert_eq!(shnum, 5);
        assert_eq!(shstrndx, 4);
        assert_eq!(bytes.len(), shoff + shnum * shentsize);
        let shstr_hdr = &bytes[shoff + shstrndx * 64..shoff + (shstrndx + 1) * 64];
        let shstr_off = u64::from_le_bytes(shstr_hdr[24..32].try_into().unwrap()) as usize;
        let shstr_sz = u64::from_le_bytes(shstr_hdr[32..40].try_into().unwrap()) as usize;
        let shstr = &bytes[shstr_off..shstr_off + shstr_sz];
        assert!(shstr.starts_with(b"\0.note.GNU-stack\0.symtab\0.strtab\0.shstrtab\0"));
    }
}
