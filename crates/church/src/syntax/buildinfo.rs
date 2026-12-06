//! Parser for `Configure`-generated `<pkg>.buildinfo` files.

use crate::syntax::cabal::{apply_buildinfo_field, parse_raw_document, BuildInfo, RawItem};
use std::collections::HashMap;
use std::path::Path;

/// Parsed `.buildinfo` containing a default (library) `BuildInfo` and optional per-component
/// `BuildInfo` overrides (e.g. `executable foo`, `library bar`).
#[derive(Clone, Debug, Default)]
pub struct HookedBuildInfo {
    pub default_lib: Option<BuildInfo>,
    pub components: HashMap<String, BuildInfo>,
}

pub fn parse_buildinfo_file(path: &Path) -> Result<HookedBuildInfo, String> {
    let text = std::fs::read_to_string(path)
        .map_err(|e| format!("{}: {e}", path.display()))?;
    parse_buildinfo(&text)
}

pub fn parse_buildinfo(input: &str) -> Result<HookedBuildInfo, String> {
    let raw = parse_raw_document(input)?;
    let mut out = HookedBuildInfo::default();
    let mut top = BuildInfo::default();
    let mut has_top = false;

    for item in raw {
        match item {
            RawItem::Field { name, value, .. } => {
                has_top = true;
                apply_buildinfo_field(&mut top, &name, &value)?;
            }
            RawItem::Section {
                kind, args, items, ..
            } => {
                let key = if args.trim().is_empty() {
                    kind.clone()
                } else {
                    format!("{kind}:{}", args.trim())
                };
                let mut bi = BuildInfo::default();
                for sub in items {
                    if let RawItem::Field { name, value, .. } = sub {
                        apply_buildinfo_field(&mut bi, &name, &value)?;
                    }
                }
                if kind == "library" && args.trim().is_empty() {
                    out.default_lib = Some(bi);
                } else {
                    out.components.insert(key, bi);
                }
            }
        }
    }
    if has_top {
        if let Some(ref mut lib) = out.default_lib {
            lib.merge_from(&top);
        } else {
            out.default_lib = Some(top);
        }
    }
    Ok(out)
}
