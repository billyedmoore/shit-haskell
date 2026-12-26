//! Language extension sets. GHC 9.12 defaults to GHC2021 when no `{-# LANGUAGE #-}`
//! or cabal setting selects another edition.

use std::collections::{BTreeMap, BTreeSet};

/// Extensions enabled by the GHC2021 language edition.
const GHC2021: &[&str] = &[
    "BangPatterns",
    "BinaryLiterals",
    "ConstrainedClassMethods",
    "ConstraintKinds",
    "DeriveDataTypeable",
    "DeriveFoldable",
    "DeriveFunctor",
    "DeriveGeneric",
    "DeriveLift",
    "DeriveTraversable",
    "DoAndIfThenElse",
    "EmptyCase",
    "EmptyDataDecls",
    "EmptyDataDeriving",
    "ExistentialQuantification",
    "ExplicitForAll",
    "FieldSelectors",
    "FlexibleContexts",
    "FlexibleInstances",
    "ForeignFunctionInterface",
    "GADTSyntax",
    "GeneralizedNewtypeDeriving",
    "HexFloatLiterals",
    "ImplicitPrelude",
    "ImportQualifiedPost",
    "InstanceSigs",
    "KindSignatures",
    "MonomorphismRestriction",
    "MultiParamTypeClasses",
    "NamedFieldPuns",
    "NamedWildCards",
    "NumericUnderscores",
    "PatternGuards",
    "PolyKinds",
    "PostfixOperators",
    "RankNTypes",
    "RelaxedPolyRec",
    "ScopedTypeVariables",
    "StandaloneDeriving",
    "StandaloneKindSignatures",
    "StarIsType",
    "TraditionalRecordSyntax",
    "TupleSections",
    "TypeApplications",
    "TypeOperators",
    "TypeSynonymInstances",
];

/// Extensions added by GHC2024 to the GHC2021 edition.
const GHC2024_ADDITIONS: &[&str] = &[
    "DataKinds", "DerivingStrategies", "DisambiguateRecordFields", "ExplicitNamespaces",
    "GADTs", "MonoLocalBinds", "LambdaCase", "RoleAnnotations",
];

/// Extensions enabled by the Haskell2010 language edition.
const HASKELL2010: &[&str] = &[
    "CUSKs",
    "DatatypeContexts",
    "DeepSubsumption",
    "DoAndIfThenElse",
    "EmptyDataDecls",
    "FieldSelectors",
    "ForeignFunctionInterface",
    "ImplicitPrelude",
    "MonomorphismRestriction",
    "PatternGuards",
    "RelaxedPolyRec",
    "StarIsType",
    "TraditionalRecordSyntax",
];

/// Every extension name the parser recognises. Unknown names in pragmas are errors.
pub const KNOWN: &[&str] = &[
    "AllowAmbiguousTypes", "ApplicativeDo", "Arrows", "BangPatterns", "BinaryLiterals",
    "BlockArguments", "CApiFFI", "CPP", "CUSKs", "ConstrainedClassMethods", "ConstraintKinds",
    "DataKinds", "DatatypeContexts", "DeepSubsumption", "DefaultSignatures", "DeriveAnyClass",
    "DeriveDataTypeable", "DeriveFoldable", "DeriveFunctor", "DeriveGeneric", "DeriveLift",
    "DeriveTraversable", "DerivingStrategies", "DerivingVia", "DisambiguateRecordFields",
    "DoAndIfThenElse", "DuplicateRecordFields", "EmptyCase", "EmptyDataDecls",
    "EmptyDataDeriving", "ExistentialQuantification", "ExplicitForAll", "ExplicitNamespaces",
    "ExtendedDefaultRules", "FieldSelectors", "FlexibleContexts", "FlexibleInstances",
    "ForeignFunctionInterface", "FunctionalDependencies", "GADTSyntax", "GADTs",
    "GHCForeignImportPrim", "GeneralisedNewtypeDeriving", "GeneralizedNewtypeDeriving",
    "HexFloatLiterals", "ImplicitParams", "ImplicitPrelude", "ImportQualifiedPost",
    "ImpredicativeTypes", "IncoherentInstances", "InstanceSigs", "InterruptibleFFI",
    "KindSignatures", "LambdaCase", "LexicalNegation", "LiberalTypeSynonyms",
    "LinearTypes", "MagicHash", "MonadComprehensions", "MonoLocalBinds",
    "MonomorphismRestriction", "MultiParamTypeClasses", "MultiWayIf", "NamedFieldPuns",
    "NamedWildCards", "NegativeLiterals", "NondecreasingIndentation", "NPlusKPatterns",
    "NullaryTypeClasses", "NumDecimals", "NumericUnderscores", "OrPatterns", "OverlappingInstances",
    "OverloadedLabels", "OverloadedLists", "OverloadedRecordDot", "OverloadedRecordUpdate", "OverloadedStrings",
    "PackageImports", "ParallelListComp", "PartialTypeSignatures", "PatternGuards",
    "PatternSynonyms", "PolyKinds", "PostfixOperators", "QualifiedDo", "QuantifiedConstraints",
    "QuasiQuotes", "RankNTypes", "RebindableSyntax", "RecordWildCards", "RecursiveDo",
    "RelaxedLayout", "RelaxedPolyRec", "RequiredTypeArguments", "RoleAnnotations",
    "ScopedTypeVariables",
    "StandaloneDeriving", "StandaloneKindSignatures", "StarIsType", "StaticPointers",
    "Strict", "StrictData", "TemplateHaskell", "TemplateHaskellQuotes", "TraditionalRecordSyntax",
    "TransformListComp", "TupleSections", "TypeAbstractions", "TypeApplications",
    "TypeData", "TypeFamilies", "TypeFamilyDependencies", "TypeOperators",
    "TypeSynonymInstances", "UnboxedSums", "UnboxedTuples", "UndecidableInstances",
    "UndecidableSuperClasses", "UnicodeSyntax", "UnliftedDatatypes", "UnliftedFFITypes",
    "UnliftedNewtypes", "ViewPatterns", "Haskell98", "Haskell2010", "GHC2021", "Safe",
    "Trustworthy", "Unsafe", "ExtendedLiterals", "MultilineStrings",
];

/// Explicit Safe Haskell mode requested by flags or language pragmas.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum SafeMode {
    #[default]
    None,
    Safe,
    Trustworthy,
    Unsafe,
}

impl SafeMode {
    pub fn is_enabled(self) -> bool {
        self != SafeMode::None
    }
}

impl std::fmt::Display for SafeMode {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            SafeMode::None => write!(f, "None"),
            SafeMode::Safe => write!(f, "Safe"),
            SafeMode::Trustworthy => write!(f, "Trustworthy"),
            SafeMode::Unsafe => write!(f, "Unsafe"),
        }
    }
}

/// Extensions that are disallowed in `-XSafe` (ignored with a warning) and cause
/// Safe Inference to mark a module unsafe (matching GHC 9.12.2).
pub const UNSAFE_EXTENSIONS: &[&str] = &[
    "GeneralizedNewtypeDeriving",
    "DerivingVia",
    "TemplateHaskell",
];

#[derive(Clone, Debug)]
pub struct Extensions {
    on: BTreeSet<String>,
    overrides: BTreeMap<String, bool>,
    pub safe_mode: SafeMode,
    pub(crate) unsafe_ext_locs: BTreeMap<String, crate::syntax::ast::Loc>,
    pub(crate) warnings: crate::diagnostic::WarningOptions,
    pub(crate) tabs: Option<(crate::syntax::ast::Loc, usize)>,
    pub(crate) unknown_pragmas: Vec<(crate::syntax::ast::Loc, String)>,
    pub(crate) deprecated_flags: Vec<(crate::syntax::ast::Loc, String)>,
    pub(crate) syntax_warnings: Vec<(crate::syntax::ast::Loc, String, crate::diagnostic::Warning)>,
}

impl Default for Extensions {
    fn default() -> Self {
        Self::ghc2021()
    }
}

impl Extensions {
    pub fn ghc2021() -> Self {
        Extensions {
            on: GHC2021.iter().map(|s| s.to_string()).collect(),
            overrides: BTreeMap::new(),
            safe_mode: SafeMode::None,
            unsafe_ext_locs: BTreeMap::new(),
            warnings: Default::default(),
            tabs: None,
            unknown_pragmas: Vec::new(),
            deprecated_flags: Vec::new(),
            syntax_warnings: Vec::new(),
        }
    }

    pub fn is_on(&self, name: &str) -> bool {
        self.on.contains(name)
    }

    /// Whether any extension disallowed in Safe Haskell is currently enabled.
    pub fn has_unsafe_extensions(&self) -> bool {
        UNSAFE_EXTENSIONS.iter().any(|ext| self.is_on(ext))
    }

    /// Under `-XSafe`, disables any enabled unsafe extensions (keeping any safe extensions
    /// they already implied, such as `TemplateHaskellQuotes` or `DerivingStrategies`) and
    /// returns the corresponding warnings.
    pub(crate) fn disable_unsafe_for_safe(&mut self) -> Vec<(crate::syntax::ast::Loc, String)> {
        if self.safe_mode != SafeMode::Safe {
            return Vec::new();
        }
        let mut warnings = Vec::new();
        for &ext in UNSAFE_EXTENSIONS {
            if self.on.remove(ext) {
                self.overrides.insert(ext.to_string(), false);
                let loc = self.unsafe_ext_locs.get(ext).copied().unwrap_or_default();
                warnings.push((loc, format!("-X{ext} is not allowed in Safe Haskell; ignoring -X{ext}")));
            }
        }
        warnings
    }

    /// The extensions on, by name.
    pub fn names(&self) -> Vec<String> {
        self.on.iter().cloned().collect()
    }

    /// Applies one `LANGUAGE` item or `-X` flag. Returns an error for unknown names.
    pub fn apply(&mut self, item: &str) -> Result<(), String> {
        let item = item.trim();
        if item.is_empty() {
            return Ok(());
        }
        let defaults: Option<BTreeSet<String>> = match item {
            "GHC2021" => Some(GHC2021.iter().map(|s| s.to_string()).collect()),
            "GHC2024" => Some(GHC2021.iter().chain(GHC2024_ADDITIONS).map(|s| s.to_string()).collect()),
            "Haskell2010" | "Haskell98" => Some(HASKELL2010.iter().map(|s| s.to_string()).collect()),
            _ => None,
        };
        if let Some(mut defaults) = defaults {
            if item == "Haskell98" {
                defaults.remove("ForeignFunctionInterface");
                defaults.insert("NondecreasingIndentation".to_string());
                defaults.insert("NPlusKPatterns".to_string());
            }
            // The edition sets defaults. Explicit switches apply even when they precede it.
            for (name, enabled) in &self.overrides {
                if *enabled {
                    defaults.insert(name.clone());
                } else {
                    defaults.remove(name);
                }
            }
            self.on = defaults;
            return Ok(());
        }
        // Safe Haskell modes cannot be negated (`NoSafe`, `NoTrustworthy`, `NoUnsafe` are unsupported)
        // and different modes are mutually exclusive.
        if matches!(item, "NoSafe" | "NoTrustworthy" | "NoUnsafe") {
            return Err(format!("Unsupported extension: {item}"));
        }
        if let Some(mode) = match item {
            "Safe" => Some(SafeMode::Safe),
            "Trustworthy" => Some(SafeMode::Trustworthy),
            "Unsafe" => Some(SafeMode::Unsafe),
            _ => None,
        } {
            if self.safe_mode != SafeMode::None && self.safe_mode != mode {
                return Err(format!("Incompatible Safe Haskell flags! ({}, {mode})", self.safe_mode));
            }
            self.safe_mode = mode;
            self.set_extension(item, true);
            return Ok(());
        }
        // Old names of extensions.
        let canonical = |n: &str| -> String {
            match n {
                "PolymorphicComponents" | "Rank2Types" => "RankNTypes".into(),
                "GeneralisedNewtypeDeriving" => "GeneralizedNewtypeDeriving".into(),
                "RecordPuns" => "NamedFieldPuns".into(),
                "PatternSignatures" => "ScopedTypeVariables".into(),
                "NullaryTypeClasses" => "MultiParamTypeClasses".into(),
                "DoRec" => "RecursiveDo".into(),
                other => other.to_string(),
            }
        };
        let known = |n: &str| KNOWN.contains(&n) || supported_languages().iter().any(|l| l == n);
        let (enable, name) = match item.strip_prefix("No") {
            Some(rest) if known(&canonical(rest)) => (false, canonical(rest)),
            _ => (true, canonical(item)),
        };
        // An extension GHC has is accepted, whether or not this compiler does anything with it.
        if !known(&name) {
            return Err(format!("Unsupported extension: {item}"));
        }
        let name = name.as_str();
        // RebindableSyntax implies NoImplicitPrelude, as in GHC.
        if enable && name == "RebindableSyntax" {
            self.set_extension("ImplicitPrelude", false);
        }
        self.set_extension(name, enable || name == "RelaxedPolyRec");
        if enable {
            for implied in implied_by(name) {
                self.set_extension(implied, true);
            }
        }
        Ok(())
    }

    pub(super) fn apply_source_flag(&mut self, item: &str, loc: crate::syntax::ast::Loc) -> Result<(), String> {
        self.apply(item)?;
        let item = item.trim();
        let canonical = match item.strip_prefix("No").unwrap_or(item) {
            "GeneralisedNewtypeDeriving" => "GeneralizedNewtypeDeriving",
            other => other,
        };
        if UNSAFE_EXTENSIONS.contains(&canonical) {
            if item.starts_with("No") {
                self.unsafe_ext_locs.remove(canonical);
            } else {
                self.unsafe_ext_locs.insert(canonical.to_string(), loc);
            }
        }
        if let Some(message) = deprecated_extension(item) {
            self.deprecated_flags.push((loc, message));
        }
        Ok(())
    }

    fn set_extension(&mut self, name: &str, enabled: bool) {
        if enabled && name == "StandaloneKindSignatures" {
            self.set_extension("CUSKs", false);
        }
        self.overrides.insert(name.to_string(), enabled);
        if enabled {
            self.on.insert(name.to_string());
        } else {
            self.on.remove(name);
        }
    }
}

pub(crate) fn deprecated_extension(item: &str) -> Option<String> {
    let (prefix, name) = item.strip_prefix("No").map_or(("", item), |name| ("No", name));
    let replacement = match name {
        "PatternSignatures" => Some("ScopedTypeVariables"),
        "RecordPuns" => Some("NamedFieldPuns"),
        "NullaryTypeClasses" => Some("MultiParamTypeClasses"),
        "DoRec" => Some("RecursiveDo"),
        _ => None,
    };
    let advice = if let Some(replacement) = replacement {
        format!("Use ‘{prefix}{replacement}’.")
    } else {
        match item {
            "TypeInType" => "Use ‘DataKinds’ and ‘PolyKinds’.".into(),
            "NoTypeInType" => "Remove this flag. Use ‘NoDataKinds’ or ‘NoPolyKinds’ to disable those extensions explicitly.".into(),
            "OverlappingInstances" | "NoOverlappingInstances" =>
                "Use an OVERLAPPING, OVERLAPPABLE, or OVERLAPS pragma on each relevant instance.".into(),
            "AutoDeriveTypeable" => "Typeable instances are generated automatically.".into(),
            "DatatypeContexts" => "Move the constraints to the functions that need them.".into(),
            "NoRelaxedPolyRec" => "RelaxedPolyRec is always enabled. Remove this flag.".into(),
            _ => return None,
        }
    };
    Some(format!("Language extension ‘{item}’ is deprecated\n{advice}"))
}

/// Extensions switched on by enabling `name`.
fn implied_by(name: &str) -> &'static [&'static str] {
    match name {
        "GADTs" => &["GADTSyntax", "MonoLocalBinds"],
        "FlexibleInstances" => &["TypeSynonymInstances"],
        "FunctionalDependencies" => &["MultiParamTypeClasses"],
        "TypeFamilies" => &["MonoLocalBinds", "KindSignatures", "ExplicitNamespaces"],
        "TypeFamilyDependencies" => &["TypeFamilies", "MonoLocalBinds", "KindSignatures", "ExplicitNamespaces"],
        "TypeOperators" => &["ExplicitNamespaces"],
        "PolyKinds" => &["KindSignatures"],
        "ImpredicativeTypes" => &["RankNTypes", "ExplicitForAll"],
        "TypeInType" => &["DataKinds", "PolyKinds", "KindSignatures"],
        "RecordWildCards" | "DuplicateRecordFields" => &["DisambiguateRecordFields"],
        "RankNTypes" | "ScopedTypeVariables" | "ExistentialQuantification"
        | "LiberalTypeSynonyms" | "QuantifiedConstraints" | "RequiredTypeArguments" => &["ExplicitForAll"],
        "TemplateHaskell" => &["TemplateHaskellQuotes"],
        "DerivingVia" => &["DerivingStrategies"],
        "UnliftedDatatypes" => &["DataKinds", "StandaloneKindSignatures"],
        "UnboxedTuples" => &["UnboxedSums"],
        "Strict" => &["StrictData"],
        _ => &[],
    }
}

/// The language names `--supported-languages` lists: GHC 9.12's, so that build tools accept the
/// same package descriptions.
pub fn supported_languages() -> Vec<String> {
    include_str!("languages.txt").lines().map(String::from).collect()
}

#[cfg(test)]
mod safe_haskell_tests {
    use super::*;

    #[test]
    fn safe_mode_conflicts_and_negations_are_rejected() {
        let mut exts = Extensions::default();
        assert_eq!(exts.safe_mode, SafeMode::None);
        exts.apply("Safe").unwrap();
        assert_eq!(exts.safe_mode, SafeMode::Safe);
        // Repeating the same Safe Haskell mode is allowed.
        exts.apply("Safe").unwrap();
        // Conflicting modes are rejected.
        let err = exts.apply("Unsafe").unwrap_err();
        assert!(err.contains("Incompatible Safe Haskell flags!"), "got: {err}");
        let err = exts.apply("Trustworthy").unwrap_err();
        assert!(err.contains("Incompatible Safe Haskell flags!"), "got: {err}");

        let mut tw = Extensions::default();
        tw.apply("Trustworthy").unwrap();
        let err = tw.apply("Unsafe").unwrap_err();
        assert!(err.contains("Incompatible Safe Haskell flags!"), "got: {err}");

        for neg in ["NoSafe", "NoTrustworthy", "NoUnsafe"] {
            let mut e = Extensions::default();
            let err = e.apply(neg).unwrap_err();
            assert!(err.contains("Unsupported extension"), "expected unsupported for {neg}, got: {err}");
        }
    }

    #[test]
    fn safe_mode_disables_only_ghc_unsafe_extensions() {
        let mut exts = Extensions::default();
        exts.apply("TemplateHaskell").unwrap();
        exts.apply("DerivingVia").unwrap();
        exts.apply("OverlappingInstances").unwrap();
        exts.apply("QuasiQuotes").unwrap();
        exts.apply("Safe").unwrap();
        assert!(exts.has_unsafe_extensions());

        let warnings = exts.disable_unsafe_for_safe();
        assert!(!exts.has_unsafe_extensions());
        assert!(!exts.is_on("GeneralizedNewtypeDeriving"));
        assert!(!exts.is_on("DerivingVia"));
        assert!(!exts.is_on("TemplateHaskell"));
        // Implied safe extensions stay enabled, as in GHC 9.12.2.
        assert!(exts.is_on("TemplateHaskellQuotes"));
        assert!(exts.is_on("DerivingStrategies"));
        // Safe-compatible extensions stay enabled.
        assert!(exts.is_on("OverlappingInstances"));
        assert!(exts.is_on("QuasiQuotes"));
        assert_eq!(warnings.len(), 3);
        // Overrides stay in sync if an edition is applied afterwards.
        exts.apply("GHC2021").unwrap();
        assert!(!exts.is_on("GeneralizedNewtypeDeriving"));
        assert!(!exts.is_on("DerivingVia"));
        assert!(!exts.is_on("TemplateHaskell"));
    }

    #[test]
    fn safe_inference_extension_check_respects_editions() {
        // Default GHC2021 enables GeneralizedNewtypeDeriving.
        let ghc2021 = Extensions::default();
        assert!(ghc2021.has_unsafe_extensions());

        let mut h2010 = Extensions::default();
        h2010.apply("Haskell2010").unwrap();
        assert!(!h2010.has_unsafe_extensions());

        let mut no_gnd = Extensions::default();
        no_gnd.apply("NoGeneralizedNewtypeDeriving").unwrap();
        assert!(!no_gnd.has_unsafe_extensions());
    }

    #[test]
    fn unboxed_tuples_implies_unboxed_sums_but_not_vice_versa() {
        let mut sums_only = Extensions::default();
        sums_only.apply("UnboxedSums").unwrap();
        assert!(sums_only.is_on("UnboxedSums"));
        assert!(!sums_only.is_on("UnboxedTuples"));

        let mut tuples = Extensions::default();
        tuples.apply("UnboxedTuples").unwrap();
        assert!(tuples.is_on("UnboxedTuples"));
        assert!(tuples.is_on("UnboxedSums"));

        let mut tuples_no_sums = Extensions::default();
        tuples_no_sums.apply("UnboxedTuples").unwrap();
        tuples_no_sums.apply("NoUnboxedSums").unwrap();
        assert!(tuples_no_sums.is_on("UnboxedTuples"));
        assert!(!tuples_no_sums.is_on("UnboxedSums"));
    }
}

