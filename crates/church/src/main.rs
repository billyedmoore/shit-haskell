//! CHURCH binary entrypoint (`church`, also invocable as `cabal` via symlink).

use std::process::ExitCode;

fn main() -> ExitCode {
    let mut raw = std::env::args();
    let argv0 = raw.next().unwrap_or_else(|| "church".into());
    let args: Vec<String> = raw.collect();

    let as_cabal = std::path::Path::new(&argv0)
        .file_name()
        .is_some_and(|n| n == "cabal");
    let parsed = match church::cli::parse_cli(&argv0, args) {
        Ok(c) => c,
        Err(e) => {
            if as_cabal {
                eprintln!("Error: cabal: {e}");
            } else {
                eprintln!("church: {e}");
            }
            return ExitCode::from(1);
        }
    };
    if parsed.verbose > 0 {
        for w in &parsed.warnings {
            eprintln!("{w}");
        }
    }
    if parsed.verbose > 1 {
        for n in &parsed.notes {
            eprintln!("{n}");
        }
    }

    match church::commands::dispatch(&parsed) {
        Ok(code) => ExitCode::from(code as u8),
        Err(e) => {
            eprintln!("{e}");
            ExitCode::from(1)
        }
    }
}
