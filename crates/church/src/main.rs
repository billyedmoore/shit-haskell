//! CHURCH binary entrypoint (`church`, also invocable as `cabal` via symlink).

use std::process::ExitCode;

fn main() -> ExitCode {
    let mut raw = std::env::args();
    let argv0 = raw.next().unwrap_or_else(|| "church".into());
    let args: Vec<String> = raw.collect();

    let parsed = match church::cli::parse_cli(&argv0, args) {
        Ok(c) => c,
        Err(e) => {
            eprintln!("church: {e}");
            return ExitCode::from(1);
        }
    };

    match church::commands::dispatch(&parsed) {
        Ok(code) => ExitCode::from(code as u8),
        Err(e) => {
            eprintln!("{e}");
            ExitCode::from(1)
        }
    }
}
