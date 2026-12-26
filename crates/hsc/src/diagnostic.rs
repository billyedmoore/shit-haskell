use std::fmt::Write;
use std::path::Path;

use crate::syntax::ast::Loc;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Warning {
    Tabs,
    MissingSignatures,
    MissingFields,
    UnrecognisedPragmas,
    MissingDerivingStrategies,
    MissingMethods,
    MissingExportLists,
    MissingImportLists,
    DuplicateExports,
    DeprecatedFlags,
    UntickedPromotedConstructors,
    DataKindsTypeConstructors,
    IncompleteMinimal,
    IncompletePatterns,
    IncompleteUniPatterns,
    OverlappingPatterns,
    IncompleteRecordUpdates,
    SafeHaskell,
    UnusedImports,
    UnusedTopBinds,
    UnusedLocalBinds,
    UnusedMatches,
    InaccessibleCode,
    Deprecations,
    DodgyExports,
    DodgyImports,
    NameShadowing,
    Orphans,
    TypeDefaults,
}

impl Warning {
    const ALL: [Self; 29] = [
        Self::Tabs, Self::MissingSignatures, Self::MissingFields, Self::UnrecognisedPragmas,
        Self::MissingDerivingStrategies, Self::MissingMethods, Self::MissingExportLists,
        Self::MissingImportLists, Self::DuplicateExports, Self::DeprecatedFlags,
        Self::UntickedPromotedConstructors, Self::DataKindsTypeConstructors, Self::IncompleteMinimal,
        Self::IncompletePatterns, Self::IncompleteUniPatterns, Self::OverlappingPatterns,
        Self::IncompleteRecordUpdates, Self::SafeHaskell, Self::UnusedImports, Self::UnusedTopBinds,
        Self::UnusedLocalBinds, Self::UnusedMatches, Self::InaccessibleCode,
        Self::Deprecations, Self::DodgyExports, Self::DodgyImports, Self::NameShadowing,
        Self::Orphans, Self::TypeDefaults,
    ];

    fn name(self) -> Option<&'static str> {
        Some(match self {
            Self::Tabs => "tabs",
            Self::MissingSignatures => "missing-signatures",
            Self::MissingFields => "missing-fields",
            Self::UnrecognisedPragmas => "unrecognised-pragmas",
            Self::MissingDerivingStrategies => "missing-deriving-strategies",
            Self::MissingMethods => "missing-methods",
            Self::MissingExportLists => "missing-export-lists",
            Self::MissingImportLists => "missing-import-lists",
            Self::DuplicateExports => "duplicate-exports",
            Self::DeprecatedFlags => "deprecated-flags",
            Self::UntickedPromotedConstructors => "unticked-promoted-constructors",
            Self::DataKindsTypeConstructors => "data-kinds-tc",
            Self::IncompleteMinimal | Self::SafeHaskell => return None,
            Self::IncompletePatterns => "incomplete-patterns",
            Self::IncompleteUniPatterns => "incomplete-uni-patterns",
            Self::OverlappingPatterns => "overlapping-patterns",
            Self::IncompleteRecordUpdates => "incomplete-record-updates",
            Self::UnusedImports => "unused-imports",
            Self::UnusedTopBinds => "unused-top-binds",
            Self::UnusedLocalBinds => "unused-local-binds",
            Self::UnusedMatches => "unused-matches",
            Self::InaccessibleCode => "inaccessible-code",
            Self::Deprecations => "deprecations",
            Self::DodgyExports => "dodgy-exports",
            Self::DodgyImports => "dodgy-imports",
            Self::NameShadowing => "name-shadowing",
            Self::Orphans => "orphans",
            Self::TypeDefaults => "type-defaults",
        })
    }

    fn in_default(self) -> bool {
        matches!(
            self,
            Self::Tabs
                | Self::MissingFields
                | Self::UnrecognisedPragmas
                | Self::MissingMethods
                | Self::DuplicateExports
                | Self::DeprecatedFlags
                | Self::DataKindsTypeConstructors
                | Self::IncompleteMinimal
                | Self::OverlappingPatterns
                | Self::SafeHaskell
                | Self::InaccessibleCode
                | Self::Deprecations
        )
    }

    fn in_standard(self) -> bool {
        self.in_default()
            || matches!(
                self,
                Self::IncompletePatterns
                    | Self::UnusedImports
                    | Self::UnusedTopBinds
                    | Self::UnusedLocalBinds
                    | Self::UnusedMatches
                    | Self::DodgyExports
                    | Self::DodgyImports
            )
    }

    fn in_wall(self) -> bool {
        !matches!(
            self,
            Self::MissingDerivingStrategies
                | Self::MissingExportLists
                | Self::MissingImportLists
                | Self::UntickedPromotedConstructors
                | Self::Orphans
        )
    }
}

#[derive(Clone, Debug)]
pub(crate) struct WarningOptions {
    enabled: [bool; Warning::ALL.len()],
    fatal: [bool; Warning::ALL.len()],
}

impl Default for WarningOptions {
    fn default() -> Self {
        let mut enabled = [false; Warning::ALL.len()];
        for warning in Warning::ALL {
            enabled[warning as usize] = warning.in_default();
        }
        Self { enabled, fatal: [false; Warning::ALL.len()] }
    }
}

impl WarningOptions {
    fn apply_group(&mut self, group: &str, enable: Option<bool>, fatal: Option<bool>) -> bool {
        let filter: fn(Warning) -> bool = match group {
            "default" => |w| w.in_default(),
            "standard" | "extra" => |w| w.in_standard(),
            "all" => |w| w.in_wall(),
            "everything" => |_| true,
            "unused-binds" => |w| matches!(w, Warning::UnusedTopBinds | Warning::UnusedLocalBinds),
            "compat" => |_| false,
            _ => return false,
        };
        for warning in Warning::ALL.into_iter().filter(|w| w.name().is_some() && filter(*w)) {
            let index = warning as usize;
            if let Some(on) = enable {
                self.enabled[index] = on;
            }
            if let Some(is_fatal) = fatal {
                self.fatal[index] = is_fatal;
            }
        }
        true
    }

    pub(crate) fn apply(&mut self, flag: &str) {
        let normalized;
        let flag = if let Some(rest) = flag.strip_prefix("-fno-warn-") {
            normalized = format!("-Wno-{rest}");
            normalized.as_str()
        } else if let Some(rest) = flag.strip_prefix("-fwarn-") {
            normalized = format!("-W{rest}");
            normalized.as_str()
        } else {
            flag
        };
        match flag {
            "-W" => {
                self.apply_group("standard", Some(true), None);
            }
            "-Wextra" => {
                self.apply_group("extra", Some(true), None);
            }
            "-Wno-extra" => {
                self.apply_group("extra", Some(false), None);
            }
            "-Wall" => {
                self.apply_group("all", Some(true), None);
            }
            "-Wno-all" => {
                self.apply_group("all", Some(false), None);
            }
            "-Wdefault" => {
                self.apply_group("default", Some(true), None);
            }
            "-Wno-default" => {
                self.apply_group("default", Some(false), None);
            }
            "-Weverything" => {
                self.apply_group("everything", Some(true), None);
            }
            "-w" | "-Wno-everything" => {
                self.apply_group("everything", Some(false), None);
            }
            "-Wunused-binds" => {
                self.apply_group("unused-binds", Some(true), None);
            }
            "-Wno-unused-binds" => {
                self.apply_group("unused-binds", Some(false), None);
            }
            "-Wcompat" | "-Wno-compat" => {}
            "-Werror" => self.fatal.fill(true),
            "-Wwarn" | "-Wno-error" => self.fatal.fill(false),
            _ => {
                let Some(flag) = flag.strip_prefix("-W") else { return };
                if let Some(group) = flag.strip_prefix("error=") {
                    if self.apply_group(group, Some(true), Some(true)) {
                        return;
                    }
                } else if let Some(group) = flag.strip_prefix("no-error=").or_else(|| flag.strip_prefix("warn=")) {
                    if self.apply_group(group, None, Some(false)) {
                        return;
                    }
                }
                for warning in Warning::ALL {
                    let Some(name) = warning.name() else { continue };
                    let index = warning as usize;
                    if flag == name {
                        self.enabled[index] = true;
                    } else if flag.strip_prefix("no-") == Some(name) {
                        self.enabled[index] = false;
                    } else if flag.strip_prefix("error=") == Some(name) {
                        self.enabled[index] = true;
                        self.fatal[index] = true;
                    } else if flag.strip_prefix("no-error=").or_else(|| flag.strip_prefix("warn=")) == Some(name) {
                        self.fatal[index] = false;
                    }
                }
            }
        }
    }

    /// Returns whether the selected warning is fatal, or None when it is disabled.
    pub(crate) fn level(&self, warning: Warning) -> Option<bool> {
        self.enabled[warning as usize].then_some(self.fatal[warning as usize])
    }

    /// Fast check whether any `-Wunused-*` warning is enabled.
    pub(crate) fn any_unused(&self) -> bool {
        self.enabled[Warning::UnusedImports as usize]
            || self.enabled[Warning::UnusedTopBinds as usize]
            || self.enabled[Warning::UnusedLocalBinds as usize]
            || self.enabled[Warning::UnusedMatches as usize]
    }
}

pub(crate) fn warning(
    path: &Path, source: Option<&str>, loc: Loc, message: &str, flag: Warning, fatal: bool,
) -> String {
    let severity = if fatal { "error" } else { "warning" };
    let label = match flag.name() {
        Some(name) => format!("{severity}: [-W{name}]"),
        None if fatal => "error: [-Werror]".into(),
        None => "warning:".into(),
    };
    format_at(path, source, loc, &label, message)
}

/// Formats a compiler error with its source line when the location is available.
pub fn error(path: &Path, source: Option<&str>, loc: Loc, message: &str) -> String {
    format_at(path, source, loc, "error:", message)
}

fn format_at(path: &Path, source: Option<&str>, loc: Loc, label: &str, message: &str) -> String {
    let Loc { line, col } = loc;
    let mut out = if line == 0 || col == 0 {
        format!("{}: {label}", path.display())
    } else {
        format!("{}:{line}:{col}: {label}", path.display())
    };
    for part in message.lines() {
        let _ = write!(out, "\n    {part}");
    }

    let Some(index) = line.checked_sub(1) else { return out };
    let Some(text) = source.and_then(|src| src.split('\n').nth(index as usize)) else {
        return out;
    };
    let mut expanded = String::new();
    let mut columns = 0;
    let offset = col.saturating_sub(1) as usize;
    let mut tab_width = None;
    for ch in text.trim_end_matches('\r').chars() {
        if ch == '\t' {
            let spaces = 8 - columns % 8;
            if columns == offset {
                tab_width = Some(spaces);
            }
            expanded.extend(std::iter::repeat_n(' ', spaces));
            columns += spaces;
        } else {
            expanded.push(ch);
            columns += 1;
        }
    }
    if col == 0 || col as usize > columns + 1 {
        return out;
    }
    let gutter = line.to_string().len();
    let width = tab_width.or_else(|| crate::syntax::lexer::first_token_width(expanded.chars().skip(offset)))
        .unwrap_or(1);
    let marker = "^".repeat(width);
    let _ = write!(out, "\n{space:gutter$} |\n{line} | {expanded}\n{space:gutter$} | {space:offset$}{marker}", space = "");
    out
}

/// Match one insertion, deletion, substitution or adjacent transposition.
pub(crate) fn one_edit_apart(a: &str, b: &str) -> bool {
    let mut a = a.chars().peekable();
    let mut b = b.chars().peekable();
    while a.peek().is_some() && a.peek() == b.peek() {
        a.next();
        b.next();
    }
    match (a.next(), b.next()) {
        (None, Some(_)) => b.next().is_none(),
        (Some(_), None) => a.next().is_none(),
        (Some(x), Some(y)) => {
            if a.peek() == Some(&y) && b.peek() == Some(&x) && a.clone().skip(1).eq(b.clone().skip(1)) {
                return true;
            }
            a.clone().eq(b.clone())
                || a.clone().eq(std::iter::once(y).chain(b.clone()))
                || std::iter::once(x).chain(a).eq(b)
        }
        (None, None) => false,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn warning_flags_support_groups_errors_and_legacy_aliases() {
        let mut opts = WarningOptions::default();
        assert_eq!(opts.level(Warning::Tabs), Some(false));
        assert_eq!(opts.level(Warning::MissingSignatures), None);

        opts.apply("-W");
        assert_eq!(opts.level(Warning::Tabs), Some(false));
        assert_eq!(opts.level(Warning::MissingSignatures), None);

        opts.apply("-Wall");
        assert_eq!(opts.level(Warning::MissingSignatures), Some(false));

        opts.apply("-Wno-default");
        assert_eq!(opts.level(Warning::Tabs), None);
        assert_eq!(opts.level(Warning::MissingSignatures), Some(false));

        opts.apply("-Wdefault");
        assert_eq!(opts.level(Warning::Tabs), Some(false));

        opts.apply("-Werror=all");
        assert_eq!(opts.level(Warning::Tabs), Some(true));
        assert_eq!(opts.level(Warning::MissingSignatures), Some(true));
        assert_eq!(opts.level(Warning::MissingExportLists), None);

        opts.apply("-Wwarn=tabs");
        assert_eq!(opts.level(Warning::Tabs), Some(false));
        assert_eq!(opts.level(Warning::MissingSignatures), Some(true));

        opts.apply("-Wno-error=all");
        assert_eq!(opts.level(Warning::MissingSignatures), Some(false));

        opts.apply("-fno-warn-tabs");
        assert_eq!(opts.level(Warning::Tabs), None);
        opts.apply("-fwarn-tabs");
        assert_eq!(opts.level(Warning::Tabs), Some(false));

        opts.apply("-w");
        assert_eq!(opts.level(Warning::Tabs), None);
        assert_eq!(opts.level(Warning::MissingSignatures), None);
    }

    #[test]
    fn warning_and_error_headers_include_flag_and_source_context() {
        let src = "f x = x\n";
        let loc = Loc { line: 1, col: 7 };
        let w = warning(Path::new("M.hs"), Some(src), loc, "Top-level binding", Warning::MissingSignatures, false);
        assert!(w.starts_with("M.hs:1:7: warning: [-Wmissing-signatures]\n    Top-level binding"));
        assert!(w.contains("1 | f x = x"));

        let e = warning(Path::new("M.hs"), Some(src), loc, "Top-level binding", Warning::MissingSignatures, true);
        assert!(e.starts_with("M.hs:1:7: error: [-Wmissing-signatures]"));
    }

    #[test]
    fn pattern_warning_groups_match_ghc_9_12() {
        let mut opts = WarningOptions::default();
        assert_eq!(opts.level(Warning::OverlappingPatterns), Some(false));
        assert_eq!(opts.level(Warning::IncompletePatterns), None);
        assert_eq!(opts.level(Warning::IncompleteUniPatterns), None);
        assert_eq!(opts.level(Warning::IncompleteRecordUpdates), None);

        opts.apply("-W");
        assert_eq!(opts.level(Warning::OverlappingPatterns), Some(false));
        assert_eq!(opts.level(Warning::IncompletePatterns), Some(false));
        assert_eq!(opts.level(Warning::IncompleteUniPatterns), None);
        assert_eq!(opts.level(Warning::IncompleteRecordUpdates), None);

        opts.apply("-Wall");
        assert_eq!(opts.level(Warning::IncompletePatterns), Some(false));
        assert_eq!(opts.level(Warning::IncompleteUniPatterns), Some(false));
        assert_eq!(opts.level(Warning::OverlappingPatterns), Some(false));
        assert_eq!(opts.level(Warning::IncompleteRecordUpdates), Some(false));

        opts.apply("-Wno-incomplete-patterns");
        opts.apply("-Wno-overlapping-patterns");
        assert_eq!(opts.level(Warning::IncompletePatterns), None);
        assert_eq!(opts.level(Warning::OverlappingPatterns), None);

        opts.apply("-Werror=incomplete-patterns");
        assert_eq!(opts.level(Warning::IncompletePatterns), Some(true));
    }

    #[test]
    fn unused_warning_groups_match_ghc_9_12() {
        let mut opts = WarningOptions::default();
        assert!(!opts.any_unused());
        assert_eq!(opts.level(Warning::UnusedImports), None);
        assert_eq!(opts.level(Warning::UnusedTopBinds), None);
        assert_eq!(opts.level(Warning::UnusedLocalBinds), None);
        assert_eq!(opts.level(Warning::UnusedMatches), None);

        opts.apply("-W");
        assert!(opts.any_unused());
        assert_eq!(opts.level(Warning::UnusedImports), Some(false));
        assert_eq!(opts.level(Warning::UnusedTopBinds), Some(false));
        assert_eq!(opts.level(Warning::UnusedLocalBinds), Some(false));
        assert_eq!(opts.level(Warning::UnusedMatches), Some(false));

        opts.apply("-w");
        assert!(!opts.any_unused());

        opts.apply("-Wextra");
        assert_eq!(opts.level(Warning::UnusedImports), Some(false));
        assert_eq!(opts.level(Warning::UnusedTopBinds), Some(false));
        assert_eq!(opts.level(Warning::UnusedLocalBinds), Some(false));
        assert_eq!(opts.level(Warning::UnusedMatches), Some(false));

        opts.apply("-Wno-extra");
        assert!(!opts.any_unused());

        opts.apply("-Wunused-binds");
        assert!(opts.any_unused());
        assert_eq!(opts.level(Warning::UnusedImports), None);
        assert_eq!(opts.level(Warning::UnusedTopBinds), Some(false));
        assert_eq!(opts.level(Warning::UnusedLocalBinds), Some(false));
        assert_eq!(opts.level(Warning::UnusedMatches), None);

        opts.apply("-Werror=unused-binds");
        assert_eq!(opts.level(Warning::UnusedTopBinds), Some(true));
        assert_eq!(opts.level(Warning::UnusedLocalBinds), Some(true));

        opts.apply("-Wno-error=unused-local-binds");
        assert_eq!(opts.level(Warning::UnusedTopBinds), Some(true));
        assert_eq!(opts.level(Warning::UnusedLocalBinds), Some(false));

        opts.apply("-fno-warn-unused-binds");
        assert!(!opts.any_unused());

        opts.apply("-Wall");
        assert_eq!(opts.level(Warning::UnusedImports), Some(false));
        assert_eq!(opts.level(Warning::UnusedTopBinds), Some(true));
        assert_eq!(opts.level(Warning::UnusedLocalBinds), Some(false));
        assert_eq!(opts.level(Warning::UnusedMatches), Some(false));

        opts.apply("-Wno-error");
        opts.apply("-Werror=unused-imports");
        assert_eq!(opts.level(Warning::UnusedImports), Some(true));
        assert_eq!(opts.level(Warning::UnusedMatches), Some(false));
    }
}
