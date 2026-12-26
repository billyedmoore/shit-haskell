//! Type inference with dictionary-passing elaboration to Core.
//!
//! The checker works on the renamed AST. Inference is Hindley–Milner with levels for
//! generalisation. Class constraints become *wanted* evidence placeholders, which are
//! solved by givens (from signatures and instance contexts) or by instances, and
//! residual constraints are either quantified over, floated outwards, or defaulted at
//! the top level.

pub mod bind;
pub mod convert;
pub mod decls;
pub mod derive;
pub mod env;
pub mod families;
pub mod expr;
pub mod kinds;
pub mod patcheck;
pub mod solve;
pub mod types;
pub mod usage;

use std::collections::HashMap;

use crate::core::{Alt, Core, TopBind};
use crate::syntax::ast::Loc;
use env::{ClassInfo, DataCon, Env, TyConInfo};
use types::{Metas, Pred, Scheme, Ty, LIST};

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TcError {
    pub loc: Loc,
    pub msg: String,
}

#[derive(Debug, Clone)]
pub struct TcErrors(pub Vec<TcError>);

impl From<TcError> for TcErrors {
    fn from(err: TcError) -> Self {
        Self(vec![err])
    }
}

/// Cap on accumulated typechecker errors per module to avoid runaway cascades.
pub const MAX_ERRORS: usize = 50;

pub type TR<T> = Result<T, TcError>;

/// Where a wanted constraint came from, for GHC-style `arising from ...` messages.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub enum WantedOrigin {
    /// Use of a variable, function, operator, constructor, or class method.
    UseOf(String),
    /// A numeric or overloaded literal.
    Literal(String),
    /// Superclasses of an instance declaration.
    Superclass,
    /// Implicit parameter `?x`.
    ImplicitParam(String),
    /// Template Haskell quotation.
    Quote,
    /// `Typeable` constraint.
    Typeable,
    /// Generic fallback.
    #[default]
    Other,
}

impl WantedOrigin {
    pub fn describe(&self) -> String {
        match self {
            Self::UseOf(name) => {
                let occ = types::unqualify(name);
                let occ = occ.split('%').next().unwrap_or(occ);
                format!("arising from a use of ‘{occ}’")
            }
            Self::Literal(lit) => format!("arising from the literal ‘{lit}’"),
            Self::Superclass => "arising from the superclasses of an instance declaration".to_string(),
            Self::ImplicitParam(name) => format!("arising from a use of implicit parameter ‘?{name}’"),
            Self::Quote => "arising from a Template Haskell quotation".to_string(),
            Self::Typeable => "arising from a ‘Typeable’ constraint".to_string(),
            Self::Other => "arising from a use of a class method".to_string(),
        }
    }
}

/// A constraint whose evidence (a Core expression bound to `ev`) is still needed.
#[derive(Clone, Debug)]
pub struct Wanted {
    pub pred: Pred,
    pub ev: String,
    pub loc: Loc,
    pub origin: WantedOrigin,
}

/// A dictionary available in scope, as a Core expression.
#[derive(Clone, Debug)]
pub struct Given {
    pub pred: Pred,
    pub ev: Core,
}

/// A deferred equality involving stuck type families, optionally scoped under local equality
/// givens (e.g. from `Data.Constraint.(\\)`) that must stay available when the equality is retried.
#[derive(Clone, Debug)]
pub struct DeferredEq {
    pub lhs: Ty,
    pub rhs: Ty,
    pub loc: Loc,
    pub givens: Vec<Pred>,
}

impl DeferredEq {
    pub fn plain(lhs: Ty, rhs: Ty, loc: Loc) -> Self {
        Self { lhs, rhs, loc, givens: Vec::new() }
    }
}

pub struct Checker {
    /// MonoLocalBinds: local bindings that are not closed are not generalised.
    pub mono_local_binds: bool,
    /// Rigid variables equal to an application that mentions them (a superclass equality
    /// `b ~ (Body b) GhcPs`): where a unification fails, the variable is taken as that
    /// application, which decomposes against an unknown applied (`body0 (GhcPass p0)`).
    pub skol_apps: HashMap<u32, (String, Ty)>,
    /// Local bindings that were generalised (closed ones, MonoLocalBinds): a binding that uses
    /// only these and top-level names is closed too.
    pub closed_locals: std::collections::HashSet<String>,
    /// ApplicativeDo: `do` blocks of independent statements need only Applicative.
    pub applicative_do: bool,
    /// The `Coercible a b` constraints solved so far that still mention unification variables:
    /// a variable left ambiguous is the type opposite it (see `coercible_partner`).
    pub coercions: Vec<(Ty, Ty)>,
    pub(super) lifted_checks: Vec<(Ty, Loc)>,
    pub env: Env,
    pub metas: Metas,
    pub level: u32,
    /// Schemes of local and top-level variables, by unique or qualified name.
    pub vars: HashMap<String, Scheme>,
    pub wanted: Vec<Wanted>,
    pub givens: Vec<Given>,
    pub counter: u64,
    /// Numbers the instance dictionaries of the module being checked. It starts afresh with each
    /// module, so that a dictionary's name depends on its module only (the module cache keeps
    /// the names other modules' Core refers to).
    pub dict_counter: u64,
    pub module: String,
    pub loc: Loc,
    pub(crate) warnings: Vec<(Loc, String, crate::diagnostic::Warning)>,
    /// Variables bound by the pattern currently being checked, with their types.
    pub pat_bound: Vec<(String, Ty)>,
    /// Top-level Core bindings produced for the current module.
    pub out: Vec<TopBind>,
    /// Whether the module being checked is user code (not the library). Call sites of
    /// `error` and `undefined` in user code record their location.
    pub user_module: bool,
    /// The source file name, as shown in call stacks.
    pub source_name: String,
    /// The call sites of `HasCallStack` functions in user code: the evidence name of each
    /// `?callStack` wanted, with the called function's name and the call's location.
    pub callsites: HashMap<String, (String, Loc)>,
    /// Explicit kind hints for `Typeable` wanteds created from visible type applications
    /// with kind signatures (e.g. `typeRep @(Proxy :: Bool -> Type)`).
    pub typeable_kind_hints: HashMap<String, kinds::Kind>,
    /// Checking a `.hs-boot` file: its signatures are the module's values, without bindings.
    pub boot: bool,
    /// Variables bound by nested `forall`s in the type being converted (innermost last),
    /// with an optional converted applied-data-kind annotation (`forall (a :: Method f Request).`).
    pub bound_scope: Vec<(String, u32, Option<Ty>)>,
    /// The next id for a variable bound by a nested `forall`.
    pub bound_counter: u32,
    /// Kinds of type constructors.
    pub kinds: kinds::KindEnv,
    /// Type variables in scope from enclosing signatures, declarations and patterns.
    pub scoped: Vec<(String, Ty)>,
    /// Renamer-unique local names bound as visible type parameters (`f n = ...` for `forall n -> ...`),
    /// mapped to their skolem types; used to resolve visible type arguments and reject term-level uses.
    pub(super) visible_ty_binders: Vec<(String, Ty)>,
    pub(crate) scoped_type_variables: bool,
    pub(crate) named_wildcards: bool,
    pub(crate) impredicative_types: bool,
    /// The variables a signature uses in kinds (`(a :: k)`, `TYPE r`), by binding key: they stay
    /// flexible when the binding is checked (kinds are not inferred).
    pub sig_kind_vars: HashMap<String, Vec<String>>,
    /// Explicit binder kind annotations (`forall (m :: Method f t)`) from signatures, by binding key.
    pub sig_var_kinds: HashMap<String, Vec<(String, crate::syntax::ast::Type)>>,
    /// OverloadedStrings is on in the module being checked: string literals are `fromString`.
    pub overloaded_strings: bool,
    pub flexible_instances: bool,
    pub type_synonym_instances: bool,
    pub liberal_type_synonyms: bool,
    pub undecidable_instances: bool,
    pub undecidable_superclasses: bool,
    pub extended_default_rules: bool,
    pub unlifted_ffi_types: bool,
    /// The current module's explicit default types, including an empty list.
    pub numeric_defaults: Option<Vec<Ty>>,
    /// OverloadedLists: list literals, sequences and list patterns go through `IsList`.
    pub overloaded_lists: bool,
    /// GeneralizedNewtypeDeriving: a newtype derives most classes through its representation.
    pub newtype_deriving: bool,
    pub derive_anyclass: bool,
    pub allow_ambiguous_types: bool,
    /// Data constructors (`Mod.Con`) in scope in the current module (from the renamer);
    /// `None` disables visibility filtering (used by unit tests checking ASTs directly).
    pub visible_cons: Option<std::collections::HashSet<String>>,
    /// MonomorphismRestriction (on unless the module turns it off).
    pub monomorphism_restriction: bool,
    /// The monads of the typed quotations being checked, innermost last (their splices share them).
    pub quote_monads: Vec<Ty>,
    /// The flexible kind variables of the signature being checked. Each clause of its body
    /// sees them afresh, as it would the rigid kind variables of a signature.
    pub flex_kinds: Vec<u32>,
    /// Equalities involving type families that cannot be decided yet.
    pub deferred_eqs: Vec<DeferredEq>,
    /// Annotated kinds of skolem variables in scope (e.g. from kind-annotated instance heads).
    pub skol_kinds: HashMap<u32, String>,
    /// Concrete applied data-kind `Ty` for skolem variables in scope (e.g. `Method ServerToClient Notification`).
    pub skol_kind_tys: HashMap<u32, Ty>,
    /// PolyKinds is on in the module being checked: unsolved declaration kind metas are generalised.
    pub poly_kinds: bool,
    /// CUSKs is on in the module being checked: data declarations with kinded tyvars have a CUSK.
    pub cusks: bool,
    /// Accumulated typechecker errors for multi-error reporting.
    pub errors: Vec<TcError>,
    /// Qualified variable names whose bindings failed and were given the polymorphic error scheme.
    pub(super) poisoned_vars: std::collections::HashSet<String>,
    /// Top-level occurrence names whose type signatures failed kind checking.
    pub(super) bad_sig_names: std::collections::HashSet<String>,
    /// True during speculative checks (rewrite rules, superclass probes) whose failures are
    /// discarded rather than recorded in `self.errors`.
    pub(super) speculative: bool,
    /// Active warning flags for the module being checked.
    pub(crate) warning_options: crate::diagnostic::WarningOptions,
    /// Suppresses pattern exhaustiveness/redundancy warnings (e.g. library modules, derived code).
    pub(crate) suppress_pat_warnings: bool,
    /// Source locations of expanded TH/QQ splices; matches synthesized at these sites suppress
    /// pattern-match warnings, matching GHC's `Generated` origin check.
    pub(crate) th_splice_locs: std::collections::BTreeSet<crate::syntax::ast::Loc>,
    /// Variables known to have matched a specific data constructor in the current branch
    /// (e.g. `r@(RA{})` or `case r of RA{} -> ...`), used to suppress false
    /// `-Wincomplete-record-updates` warnings.
    pub(crate) known_cons: Vec<(String, String)>,
    /// Explicit Safe Haskell mode for the module being checked.
    pub safe_mode: crate::syntax::extensions::SafeMode,
    /// Set by the typechecker when a module with no explicit Safe Haskell mode uses an unsafe
    /// construct (such as a non-IO foreign import or unsafe overlapping instance).
    pub inferred_unsafe: bool,
    /// Whether `-XOverlappingInstances` or `-XIncoherentInstances` is enabled for this module.
    pub overlapping_instances: bool,
    /// Whether `-XIncoherentInstances` is enabled for this module.
    pub incoherent_instances: bool,
    /// Whether `-XPostfixOperators` is enabled for this module.
    pub postfix_operators: bool,
    /// Whether `-XDeriveLift` is enabled for this module.
    pub derive_lift: bool,
    /// Whether `-XEmptyDataDeriving` is enabled for this module.
    pub empty_data_deriving: bool,
    /// Whether `-XUnliftedNewtypes` is enabled for this module.
    pub unlifted_newtypes: bool,
    /// Whether `-XGHCForeignImportPrim` is enabled for this module.
    pub ghc_foreign_import_prim: bool,
    /// Whether `-XLinearTypes` is enabled for this module.
    pub linear_types: bool,
    /// Depth of enclosing scopes tracking linear variable usage (0 on non-linear fast path).
    pub(super) usage_depth: u32,
    /// Accumulated variable usages for the expression currently being checked.
    pub(super) cur_usage: usage::UsageEnv,
    /// Multiplicity unification variables created for DataCon wrappers, lambdas, and spines;
    /// unsolved ones default to `'Many` at binding boundaries.
    pub(super) mult_metas: Vec<u32>,
    /// DeepSubsumption is on (explicitly or via Haskell98/Haskell2010): eta-expand higher-rank functions.
    pub deep_subsumption: bool,
    /// Real module name -> internal disambiguated module keys (`M_pkg_<hash>`, `M_home`), so
    /// Template Haskell `%G:M.x` references (including unexported helpers) resolve to the loaded
    /// renamed module that defines `x`.
    pub renamed_modules: HashMap<String, Vec<String>>,
    /// Existential rigid variables introduced by constructor patterns in enclosing alternatives,
    /// recorded as `(skolem_id, name, loc)` so `alt_end_binds` can verify none escape.
    pub(super) existential_skols: Vec<(u32, String, Loc)>,
    /// True when checking a pattern binding (`let p = rhs`, `where p = rhs`, or top-level
    /// `p = rhs`), where pattern-introduced existentials cannot escape into bound variables.
    pub(super) in_pat_bind: bool,
    /// Nesting depth of lazy (`~pat`) patterns: existential constructors are rejected inside `~`.
    pub(super) lazy_pat_depth: u32,
    /// Transitive import closure of the module currently being checked (including the module
    /// itself), used to isolate instances per GHC's module-scoped visibility rules. `None`
    /// means no module filtering (e.g. standalone unit tests checking a single module directly).
    pub visible_modules: Option<crate::fx::FxHashSet<String>>,
    /// Fast-path flag set by the driver right before checking a module when every instance
    /// already present in `self.env.instances` is visible under `visible_modules` (so any
    /// newly added instances in the current module are also visible, making `is_instance_visible`
    /// a single boolean check).
    pub all_instances_visible: bool,
    /// Recursion depth guard for flattening type-family applications during meta occurs-checks.
    flatten_depth: usize,
    /// Inferred types of enclosing unsigned generalized bindings, whose unbound metas are
    /// untouchable under local GADT equality refinements.
    pub(super) unsigned_bind_tys: Vec<Ty>,
}

/// The module name of built-in syntax.
pub const BUILTIN: &str = "Builtin";
/// The module whose names the desugarings refer to (`>>=`, `fromInteger`, ...).
pub const PRELUDE_MODULE: &str = "Base";

/// Modules of the real base layer that define names the checker refers to as `Base.x`.
pub const WIRED_MODULES: &[&str] = &[
    "GHC.Internal.Base",
    "GHC.Internal.Num",
    "GHC.Internal.Real",
    "GHC.Internal.Enum",
    "GHC.Internal.Show",
    "GHC.Internal.Err",
    "GHC.Internal.List",
    "GHC.Internal.Data.Maybe",
    "GHC.Internal.Float",
    "GHC.Internal.Control.Monad.Fail",
    "GHC.Internal.Data.Foldable",
    "GHC.Internal.Data.Traversable",
    "GHC.Internal.Read",
    "GHC.Internal.Exception",
    "GHC.Internal.Stack",
    "GHC.Internal.Unicode",
    "GHC.Internal.Data.OldList",
    "GHC.Internal.Data.Tuple",
    "GHC.Internal.Data.Typeable",
];

impl Checker {
    pub fn new() -> Checker {
        let mut c = Checker {
            mono_local_binds: false,
            skol_apps: HashMap::new(),
            closed_locals: std::collections::HashSet::new(),
            applicative_do: false,
            coercions: Vec::new(),
            lifted_checks: Vec::new(),
            env: Env::default(),
            metas: Metas::default(),
            level: 0,
            vars: HashMap::new(),
            wanted: Vec::new(),
            givens: Vec::new(),
            // (Numbered from this compilation's own base: see `core::name_base`.)
            counter: crate::core::name_base() + (1 << 23),
            dict_counter: 0,
            module: BUILTIN.to_string(),
            loc: Loc::default(),
            warnings: Vec::new(),
            pat_bound: Vec::new(),
            out: Vec::new(),
            user_module: false,
            boot: false,
            bound_scope: Vec::new(),
            bound_counter: 0,
            source_name: String::new(),
            callsites: HashMap::new(),
            typeable_kind_hints: HashMap::new(),
            kinds: kinds::KindEnv::default(),
            scoped: Vec::new(),
            visible_ty_binders: Vec::new(),
            scoped_type_variables: true,
            named_wildcards: true,
            impredicative_types: false,
            sig_kind_vars: HashMap::new(),
            sig_var_kinds: HashMap::new(),
            overloaded_strings: false,
            flexible_instances: true,
            type_synonym_instances: true,
            liberal_type_synonyms: false,
            undecidable_instances: true,
            undecidable_superclasses: false,
            extended_default_rules: false,
            unlifted_ffi_types: false,
            numeric_defaults: None,
            overloaded_lists: false,
            newtype_deriving: false,
            derive_anyclass: false,
            allow_ambiguous_types: false,
            visible_cons: None,
            monomorphism_restriction: true,
            quote_monads: Vec::new(),
            flex_kinds: Vec::new(),
            deferred_eqs: Vec::new(),
            skol_kinds: HashMap::new(),
            skol_kind_tys: HashMap::new(),
            poly_kinds: true,
            cusks: true,
            errors: Vec::new(),
            poisoned_vars: std::collections::HashSet::new(),
            bad_sig_names: std::collections::HashSet::new(),
            speculative: false,
            warning_options: crate::diagnostic::WarningOptions::default(),
            suppress_pat_warnings: false,
            th_splice_locs: std::collections::BTreeSet::new(),
            known_cons: Vec::new(),
            safe_mode: crate::syntax::extensions::SafeMode::None,
            inferred_unsafe: false,
            overlapping_instances: false,
            incoherent_instances: false,
            postfix_operators: true,
            derive_lift: true,
            empty_data_deriving: true,
            unlifted_newtypes: true,
            ghc_foreign_import_prim: false,
            linear_types: false,
            usage_depth: 0,
            cur_usage: usage::UsageEnv::empty(),
            mult_metas: Vec::new(),
            deep_subsumption: false,
            renamed_modules: HashMap::new(),
            existential_skols: Vec::new(),
            in_pat_bind: true,
            lazy_pat_depth: 0,
            visible_modules: None,
            all_instances_visible: false,
            flatten_depth: 0,
            unsigned_bind_tys: Vec::new(),
        };
        c.install_builtins();
        c
    }

    /// Whether `module` is a wired-in core GHC boot library module whose non-orphan instances
    /// may be referenced implicitly by compiler desugaring (e.g. `fromInteger`, `fromRational`,
    /// `deriving`) even under `NoImplicitPrelude`.
    #[inline]
    fn is_wired_instance_module(module: &str) -> bool {
        if module.ends_with("_home") || module.contains("_pkg_") {
            return false;
        }
        module == BUILTIN
            || module.starts_with("GHC.Internal.")
            || module == "GHC.Prim"
            || module.starts_with("GHC.Prim.")
            || module.starts_with("GHC.Num.")
            || matches!(module, "GHC.Types" | "GHC.Classes" | "GHC.Tuple")
    }

    /// Recomputes `all_instances_visible` for checking `current_module` against the current
    /// `visible_modules` set and loaded `env.instances`. Call right before `compile_module`
    /// (after any TH splice loading) so `is_instance_visible` becomes a single boolean check
    /// whenever no non-imported sibling instances are loaded.
    pub fn seal_instance_visibility(&mut self, current_module: &str) {
        self.all_instances_visible = match &self.visible_modules {
            None => true,
            Some(visible) => self.env.instances.iter().all(|inst| {
                let Some(m) = inst.defining_module() else {
                    return true;
                };
                m == current_module
                    || visible.contains(m)
                    || (!inst.is_orphan && Self::is_wired_instance_module(m))
            }),
        };
    }

    /// Whether `inst` is visible while checking the current module.
    ///
    /// Per GHC's module-scoped visibility rules, an instance defined in module `D` is visible
    /// while checking module `M` iff:
    /// - `visible_modules` is `None` (standalone single-module checks without a driver), OR
    /// - `inst` has no defining module prefix, OR
    /// - `D == M` or `D` is in `M`'s transitive import closure (`visible_modules`), OR
    /// - `inst` is non-orphan and `D` is a wired-in core library module referenced implicitly
    ///   by compiler desugaring (e.g. `fromInteger` under `NoImplicitPrelude`).
    ///
    /// Isolating non-orphan instances from non-imported sibling modules matches GHC's `--make`
    /// and separate-compilation semantics: two sibling modules that each define a local data
    /// type and a functional-dependency instance for an imported class do not conflict when
    /// neither imports the other.
    #[inline]
    pub fn is_instance_visible(&self, inst: &env::InstInfo) -> bool {
        if self.all_instances_visible {
            return true;
        }
        let Some(visible) = &self.visible_modules else {
            return true;
        };
        let Some(m) = inst.defining_module() else {
            return true;
        };
        if m == self.module || visible.contains(m) {
            return true;
        }
        !inst.is_orphan && Self::is_wired_instance_module(m)
    }

    /// Records a typechecker error, deduplicating identical `(loc, msg)` pairs and capping
    /// accumulated errors at `MAX_ERRORS`. Ignored during speculative checks.
    pub fn record_error(&mut self, err: TcError) {
        if self.speculative || self.errors.len() >= MAX_ERRORS {
            return;
        }
        if self.errors.iter().any(|e| e.loc == err.loc && e.msg == err.msg) {
            return;
        }
        self.errors.push(err);
    }

    /// Takes all accumulated errors, stably ordered by source location (unlocated errors last).
    pub fn take_errors(&mut self) -> Vec<TcError> {
        let mut errs = std::mem::take(&mut self.errors);
        errs.sort_by_key(|e| (e.loc.line == 0, e.loc.line, e.loc.col));
        errs
    }

    /// Whether a predicate mentions an unsolved unification variable from a failed binding.
    pub(super) fn pred_mentions_poisoned_meta(&self, p: &Pred) -> bool {
        if self.metas.poisoned_metas.is_empty() {
            return false;
        }
        p.args.iter().any(|a| self.metas.has_poisoned_meta(a))
    }

    /// Runs `f` in speculative mode so any errors encountered are not recorded in `self.errors`.
    pub(super) fn with_speculative<T>(&mut self, f: impl FnOnce(&mut Self) -> T) -> T {
        let prev = self.speculative;
        self.speculative = true;
        let res = f(self);
        self.speculative = prev;
        res
    }

    /// Runs an independent typechecking unit (binding group, signed binding, instance body,
    /// method, or declaration) with isolated transient state. On `Ok`, newly floated wanteds,
    /// callsites, Typeable kind hints, deferred equalities, and coercions merge back into the
    /// outer state. On `Err`, all transient state and meta mutations added by the failed unit are
    /// rolled back so they cannot leak into subsequent units, while `self.errors` is preserved.
    pub(super) fn with_recovery_scope<T>(&mut self, f: impl FnOnce(&mut Self) -> TR<T>) -> TR<T> {
        let metas_cp = self.metas.checkpoint();
        let mut saved_wanted = std::mem::take(&mut self.wanted);
        let mut saved_callsites = std::mem::take(&mut self.callsites);
        let mut saved_hints = std::mem::take(&mut self.typeable_kind_hints);
        let mut saved_deferred_eqs = std::mem::take(&mut self.deferred_eqs);
        let mut saved_coercions = std::mem::take(&mut self.coercions);
        let mut saved_lifted_checks = std::mem::take(&mut self.lifted_checks);
        let saved_level = self.level;
        let saved_givens_len = self.givens.len();
        let saved_scoped_len = self.scoped.len();
        let saved_vis_ty_len = self.visible_ty_binders.len();
        let saved_pat_bound_len = self.pat_bound.len();
        let saved_quote_monads_len = self.quote_monads.len();
        let saved_bound_scope_len = self.bound_scope.len();
        let saved_warnings_len = self.warnings.len();
        let saved_known_cons_len = self.known_cons.len();
        let saved_suppress_pat_warnings = self.suppress_pat_warnings;
        let saved_flex_kinds = self.flex_kinds.clone();
        let saved_skol_apps = self.skol_apps.clone();
        let saved_skol_binds = self.metas.skol_binds.clone();
        let saved_skol_kinds = self.skol_kinds.clone();
        let saved_skol_kind_tys = self.skol_kind_tys.clone();
        let saved_loc = self.loc;
        let saved_usage_depth = self.usage_depth;
        let mut saved_cur_usage = std::mem::take(&mut self.cur_usage);
        let saved_mult_metas_len = self.mult_metas.len();
        let saved_existentials_len = self.existential_skols.len();
        let saved_in_pat_bind = self.in_pat_bind;
        let saved_lazy_pat_depth = self.lazy_pat_depth;
        let saved_subst_log_len = self.metas.subst_log.len();
        let saved_subst_log_depth = self.metas.subst_log_depth;

        let res = f(self);
        if res.is_ok() {
            self.metas.commit(metas_cp);
            saved_wanted.extend(self.wanted.drain(..));
            self.wanted = saved_wanted;
            saved_callsites.extend(self.callsites.drain());
            self.callsites = saved_callsites;
            saved_hints.extend(self.typeable_kind_hints.drain());
            self.typeable_kind_hints = saved_hints;
            saved_deferred_eqs.extend(self.deferred_eqs.drain(..));
            self.deferred_eqs = saved_deferred_eqs;
            saved_coercions.extend(self.coercions.drain(..));
            self.coercions = saved_coercions;
            saved_lifted_checks.extend(self.lifted_checks.drain(..));
            self.lifted_checks = saved_lifted_checks;
            if self.usage_depth > 0 {
                let inner_usage = std::mem::take(&mut self.cur_usage);
                saved_cur_usage.add_assign(inner_usage);
            }
            self.cur_usage = saved_cur_usage;
        } else {
            self.metas.rollback(metas_cp);
            self.wanted = saved_wanted;
            self.callsites = saved_callsites;
            self.typeable_kind_hints = saved_hints;
            self.deferred_eqs = saved_deferred_eqs;
            self.coercions = saved_coercions;
            self.lifted_checks = saved_lifted_checks;
            self.level = saved_level;
            self.givens.truncate(saved_givens_len);
            self.scoped.truncate(saved_scoped_len);
            self.visible_ty_binders.truncate(saved_vis_ty_len);
            self.pat_bound.truncate(saved_pat_bound_len);
            self.quote_monads.truncate(saved_quote_monads_len);
            self.bound_scope.truncate(saved_bound_scope_len);
            self.warnings.truncate(saved_warnings_len);
            self.known_cons.truncate(saved_known_cons_len);
            self.suppress_pat_warnings = saved_suppress_pat_warnings;
            self.flex_kinds = saved_flex_kinds;
            self.skol_apps = saved_skol_apps;
            self.metas.skol_binds = saved_skol_binds;
            self.skol_kinds = saved_skol_kinds;
            self.skol_kind_tys = saved_skol_kind_tys;
            self.loc = saved_loc;
            self.usage_depth = saved_usage_depth;
            self.cur_usage = saved_cur_usage;
            self.mult_metas.truncate(saved_mult_metas_len);
            self.existential_skols.truncate(saved_existentials_len);
            self.in_pat_bind = saved_in_pat_bind;
            self.lazy_pat_depth = saved_lazy_pat_depth;
            self.metas.subst_log.truncate(saved_subst_log_len);
            self.metas.subst_log_depth = saved_subst_log_depth;
        }
        res
    }

    pub fn fresh_name(&mut self, base: &str) -> String {
        self.counter += 1;
        format!("{base}%{}", self.counter)
    }

    pub fn err<T>(&self, msg: impl Into<String>) -> TR<T> {
        Err(TcError {
            loc: self.loc,
            msg: msg.into(),
        })
    }

    pub fn meta(&mut self) -> Ty {
        self.metas.fresh(self.level)
    }

    pub fn show(&self, t: &Ty) -> String {
        types::show_ty(&self.metas, t)
    }

    pub(crate) fn show_type_pair(&self, first: &Ty, second: &Ty) -> (String, String) {
        types::show_ty_pair(&self.metas, first, second)
    }

    pub fn show_pred(&self, p: &Pred) -> String {
        types::show_pred(&self.metas, p)
    }

    pub fn show_scheme(&self, s: &Scheme) -> String {
        types::show_scheme(&self.metas, s)
    }

    pub(crate) fn show_signature(
        &self, scheme: &Scheme, body: &str, qualified: bool, binders: Option<&[String]>,
    ) -> String {
        let mut signature = String::new();
        if scheme.nvars != 0 {
            let variables = binders.map_or_else(
                || (0..scheme.nvars).map(|i| self.show(&Ty::Gen(i))).collect::<Vec<_>>().join(" "),
                |names| names.join(" "),
            );
            signature.push_str(&format!("forall {variables}. "));
        }
        let context: Vec<_> = scheme.preds.iter()
            .map(|pred| types::show_pred_with_names(&self.metas, pred, qualified))
            .collect();
        match context.as_slice() {
            [] => {}
            [pred] => signature.push_str(&format!("{pred} => ")),
            _ => signature.push_str(&format!("({}) => ", context.join(", "))),
        }
        signature.push_str(body);
        signature
    }

    /// Looks up the scheme of a variable: locals and this module's top-level bindings
    /// first, then the global environment.
    /// The real defining module of a wired-in name written `Base.x`: the module being checked
    /// (for a definition in progress), or the first library module that defines it.
    pub fn resolve_key(&self, key: &str) -> String {
        if self.vars.contains_key(key) {
            return key.to_string();
        }
        if let Some(occ) = key.strip_prefix("Base.") {
            // A definition of the module being checked (a class method included) comes first, for the
            // GHC library modules that define these names themselves; elsewhere a module's own `foldr`
            // (Data.ByteString's) is not the one desugaring means.
            let own = format!("{}.{occ}", self.module);
            if !self.user_module && self.module.starts_with("GHC.") && (self.vars.contains_key(&own) || self.env.values.contains_key(&own)) {
                return own;
            }
            // The real library's definition is preferred when it is loaded: a name written `Base.x`
            // stands for it, so that its classes are the ones the program's instances are for.
            for m in WIRED_MODULES {
                let candidate = format!("{m}.{occ}");
                if self.env.values.contains_key(&candidate) {
                    return candidate;
                }
            }
            return key.to_string();
        }
        if !self.env.values.contains_key(key) && !self.env.datacons.contains_key(key) {
            if let Some((m, occ)) = key.rsplit_once('.') {
                if let Some(alts) = self.renamed_modules.get(m) {
                    for alt in alts {
                        let candidate = format!("{alt}.{occ}");
                        if self.env.values.contains_key(&candidate) || self.env.datacons.contains_key(&candidate) {
                            return candidate;
                        }
                    }
                }
            }
        }
        key.to_string()
    }

    /// The real defining module of a wired-in type name written `Base.T`.
    pub fn resolve_type(&self, key: &str) -> String {
        if self.env.tycons.contains_key(key) {
            return key.to_string();
        }
        if let Some(occ) = key.strip_prefix("Base.") {
            let own = format!("{}.{occ}", self.module);
            if self.env.tycons.contains_key(&own) {
                return own;
            }
            for m in WIRED_MODULES {
                let candidate = format!("{m}.{occ}");
                if self.env.tycons.contains_key(&candidate) {
                    return candidate;
                }
            }
            return key.to_string();
        }
        if !self.env.synonyms.contains_key(key)
            && !self.env.families.contains_key(key)
            && !self.env.classes.contains_key(key)
        {
            if let Some((m, occ)) = key.rsplit_once('.') {
                if let Some(alts) = self.renamed_modules.get(m) {
                    for alt in alts {
                        let candidate = format!("{alt}.{occ}");
                        if self.env.tycons.contains_key(&candidate)
                            || self.env.synonyms.contains_key(&candidate)
                            || self.env.families.contains_key(&candidate)
                            || self.env.classes.contains_key(&candidate)
                        {
                            return candidate;
                        }
                    }
                }
            }
        }
        key.to_string()
    }

    pub fn lookup_var(&self, name: &str) -> Option<Scheme> {
        self.vars
            .get(name)
            .cloned()
            .or_else(|| self.env.values.get(name).cloned())
    }

    /// Unifies `actual` with `expected`, reporting GHC-style errors. Type families are reduced
    /// first; an equality stuck on a family application is deferred.
    pub fn unify_at(&mut self, actual: &Ty, expected: &Ty) -> TR<()> {
        if self.env.families.is_empty() {
            return self.unify_at_raw(actual, expected);
        }
        self.unify_fam(actual, expected)
    }

    /// Whether a type mentions a type family or a data instance's representation (through the
    /// solved unification variables), without copying it.
    pub(super) fn mentions_family(&self, t: &Ty) -> bool {
        match t {
            Ty::Meta(i) => match &self.metas.subst[*i as usize] {
                Some(s) => self.mentions_family(s),
                None => false,
            },
            Ty::Skol(id, _) => match self.metas.skol_binds.get(id) {
                Some(s) => self.mentions_family(s),
                None => false,
            },
            Ty::Con(c) => c.contains("R:") || self.env.families.contains_key(c),
            Ty::App(f, x) => self.mentions_family(f) || self.mentions_family(x),
            // Anything else (qualified or polymorphic types) takes the general path.
            Ty::Gen(_) | Ty::Bound(_) => false,
            _ => true,
        }
    }

    /// A type with each rigid variable of `skol_apps` replaced by its application (once).
    pub(super) fn expand_skol_apps(&self, t: &Ty) -> Ty {
        match self.metas.prune(t) {
            Ty::Skol(id, _) => match self.skol_apps.get(&id) {
                Some((_, app)) => app.clone(),
                None => self.metas.prune(t),
            },
            Ty::App(f, x) => Ty::app(self.expand_skol_apps(&f), self.expand_skol_apps(&x)),
            other => other,
        }
    }

    fn saturated_family(&self, t: &Ty) -> bool {
        match self.family_app(t) {
            Some((name, args)) => self.env.families.get(&name).is_some_and(|f| f.arity == args.len()),
            None => false,
        }
    }

    /// Whether `t` is a saturated non-data type-family application (`F a1 .. an`).
    fn saturated_type_family(&self, t: &Ty) -> bool {
        match self.family_app(t) {
            Some((name, args)) => {
                !self.is_data_family(&name)
                    && self.env.families.get(&name).is_some_and(|f| f.arity == args.len())
            }
            None => false,
        }
    }

    /// Whether meta `m` occurs in `t` outside any saturated non-data type-family application.
    /// Occurrences under a type family (`TransInv (Unwrapped m)`, `ST (PrimState m)`) may reduce
    /// away once `m`'s outer constructor is known; occurrences outside type families (`[m]`,
    /// `(m, F Int)`, or a generative data family `D m`) are genuine infinite types.
    fn occurs_meta_outside_tf(&self, m: u32, t: &Ty) -> bool {
        let t = self.metas.prune(t);
        if self.saturated_type_family(&t) {
            return false;
        }
        match t {
            Ty::Meta(i) => i == m,
            Ty::App(f, a) => self.occurs_meta_outside_tf(m, &f) || self.occurs_meta_outside_tf(m, &a),
            Ty::Qual(ps, b) | Ty::Forall(_, ps, b) => {
                self.occurs_meta_outside_tf(m, &b)
                    || ps
                        .iter()
                        .flat_map(|p| &p.args)
                        .any(|arg| self.occurs_meta_outside_tf(m, arg))
            }
            Ty::ForallVis(_, b) => self.occurs_meta_outside_tf(m, &b),
            _ => false,
        }
    }

    fn has_bound_var(t: &Ty) -> bool {
        match t {
            Ty::Bound(_) => true,
            Ty::App(f, a) => Self::has_bound_var(f) || Self::has_bound_var(a),
            Ty::Qual(ps, b) | Ty::Forall(_, ps, b) => {
                Self::has_bound_var(b) || ps.iter().any(|p| p.args.iter().any(Self::has_bound_var))
            }
            Ty::ForallVis(_, b) => Self::has_bound_var(b),
            _ => false,
        }
    }

    /// Replaces maximal saturated non-data type-family applications inside `t` that mention
    /// meta `m` (and no locally bound `forall` variables) with fresh metas at `level`, recording
    /// each `(original_tf_app, fresh_meta)` pair in `out`.
    fn flatten_meta_fams(&mut self, t: &Ty, m: u32, level: u32, out: &mut Vec<(Ty, Ty)>) -> Ty {
        let t = self.metas.prune(t);
        if self.saturated_type_family(&t) && self.occurs_meta(m, &t) && !Self::has_bound_var(&t) {
            if let Some((_, existing)) = out.iter().find(|(orig, _)| orig == &t) {
                return existing.clone();
            }
            let fm = self.metas.fresh(level);
            out.push((t, fm.clone()));
            return fm;
        }
        match t {
            Ty::App(f, a) => {
                let f2 = self.flatten_meta_fams(&f, m, level, out);
                let a2 = self.flatten_meta_fams(&a, m, level, out);
                Ty::app(f2, a2)
            }
            Ty::Qual(ps, b) => {
                let mut ps2 = Vec::with_capacity(ps.len());
                for p in ps {
                    let mut args2 = Vec::with_capacity(p.args.len());
                    for arg in &p.args {
                        args2.push(self.flatten_meta_fams(arg, m, level, out));
                    }
                    ps2.push(Pred { class: p.class, args: args2 });
                }
                let b2 = self.flatten_meta_fams(&b, m, level, out);
                Ty::Qual(ps2, std::rc::Rc::new(b2))
            }
            Ty::Forall(ids, ps, b) => {
                let mut ps2 = Vec::with_capacity(ps.len());
                for p in ps {
                    let mut args2 = Vec::with_capacity(p.args.len());
                    for arg in &p.args {
                        args2.push(self.flatten_meta_fams(arg, m, level, out));
                    }
                    ps2.push(Pred { class: p.class, args: args2 });
                }
                let b2 = self.flatten_meta_fams(&b, m, level, out);
                Ty::Forall(ids, ps2, std::rc::Rc::new(b2))
            }
            Ty::ForallVis(id, b) => {
                let b2 = self.flatten_meta_fams(&b, m, level, out);
                Ty::ForallVis(id, std::rc::Rc::new(b2))
            }
            other => other,
        }
    }

    /// Structural unification with families: applications are decomposed, so only the
    /// equalities whose head is a stuck family application are deferred.
    fn unify_fam(&mut self, actual: &Ty, expected: &Ty) -> TR<()> {
        // Neither side mentions a family or a data instance's representation: plain unification,
        // without the copies the family handling makes of both types at each level (the large
        // `Rep` of a derived Generic instance was quadratic).
        // (Inside a GADT alternative, types are zonked first so that its refinements are what
        // the unknowns are solved to: the general path.)
        if self.metas.skol_binds.is_empty() && !self.mentions_family(actual) && !self.mentions_family(expected) {
            let r = self.unify_at_raw(actual, expected);
            if r.is_ok() || self.skol_apps.is_empty() {
                return r;
            }
        }
        // A data family application against an application of an unknown (`MV s (a, a)` and
        // `v s (a, a)` from a class method): data families are generative, so the unknown is the
        // family partly applied, as GHC solves it, rather than the instance's representation.
        if self.env.families.values().any(|f| f.data || !f.equations.is_empty()) {
            let (a0, e0) = (self.metas.zonk(actual), self.metas.zonk(expected));
            if self.align_data_families(&a0, &e0, 0, true)? {
                return Ok(());
            }
        }
        let a = self.normalize(actual);
        let e = self.normalize(expected);
        if a == e {
            return Ok(());
        }
        let a_meta = matches!(self.metas.prune(&a), Ty::Meta(_));
        let e_meta = matches!(self.metas.prune(&e), Ty::Meta(_));
        // `m ~ TransInv (Unwrapped m)` / `m ~ ST (PrimState m)`: when `m` occurs only under
        // saturated non-data type-family applications (never outside them), flatten each
        // maximal such family application to a fresh meta `fm`, bind `m := flat`, and unify
        // each `fam_app ~ fm` so the family can reduce immediately (`Unwrapped (TransInv fm)`
        // -> `fm`). A top-level family application (`m ~ F m`) reveals no outer constructor and
        // waits as a deferred equality. Genuine infinite types (`m ~ [m]`, `m ~ (m, F Int)`,
        // `m ~ D m` for a data family `D`) fall through to `unify_at_raw` for an occurs-check.
        const MAX_FLATTEN_DEPTH: usize = 32;
        for (v, other, v_meta) in [(&a, &e, a_meta), (&e, &a, e_meta)] {
            if let (true, Ty::Meta(i)) = (v_meta, self.metas.prune(v)) {
                if !matches!(self.metas.prune(other), Ty::Meta(_)) && self.has_family(other) {
                    let mut free = Vec::new();
                    self.metas.free_metas(other, &mut free);
                    if free.contains(&i) {
                        if let Some(r) = self.typenat_inversion(&a, &e) {
                            return r;
                        }
                        if self.occurs_meta_outside_tf(i, other) {
                            break;
                        }
                        let mut other_inner = other;
                        while let Some((x, _)) = other_inner.as_kind_sig() {
                            other_inner = x;
                        }
                        if !self.saturated_type_family(other_inner) && self.flatten_depth < MAX_FLATTEN_DEPTH {
                            let level = self.metas.levels[i as usize];
                            let mut flat_eqs: Vec<(Ty, Ty)> = Vec::new();
                            let cp = self.metas.checkpoint();
                            let flat = self.flatten_meta_fams(other, i, level, &mut flat_eqs);
                            if !flat_eqs.is_empty() && !self.occurs_meta(i, &flat) {
                                self.metas.commit(cp);
                                self.unify_at_raw(v, &flat)?;
                                self.flatten_depth += 1;
                                let mut res = Ok(());
                                for (orig, fm) in flat_eqs {
                                    if let Err(err) = self.unify_fam(&orig, &fm) {
                                        res = Err(err);
                                        break;
                                    }
                                }
                                self.flatten_depth -= 1;
                                return res;
                            }
                            self.metas.rollback(cp);
                        }
                        self.deferred_eqs.push(DeferredEq::plain(a.clone(), e.clone(), self.loc));
                        return Ok(());
                    }
                }
            }
        }
        if a_meta || e_meta || !(self.has_family(&a) || self.has_family(&e)) {
            let r = self.unify_at_raw(&a, &e);
            if r.is_err() && !self.skol_apps.is_empty() {
                let (a2, e2) = (self.expand_skol_apps(&a), self.expand_skol_apps(&e));
                if a2 != a || e2 != e {
                    return self.unify_fam(&a2, &e2);
                }
            }
            return r;
        }
        match (a.as_kind_sig(), e.as_kind_sig()) {
            (Some((x, k1)), Some((y, k2))) => {
                self.unify_fam(x, y)?;
                return self.unify_fam(k1, k2);
            }
            (Some((x, _)), None) => return self.unify_fam(x, &e),
            (None, Some((y, _))) => return self.unify_fam(&a, y),
            (None, None) => {}
        }
        // A data family is injective: `F t1 .. tn ~ R u1 ..` with `R` the representation of the
        // instance `F p1 .. pn` fixes the arguments to that instance's patterns.
        if let Some(r) = self.data_family_injection(&a, &e).or_else(|| self.data_family_injection(&e, &a)) {
            return r;
        }
        // An injective family equal to a constructor type: the one equation whose right-hand side
        // has that constructor fixes the injective arguments; the equation itself is checked later.
        if let Some(r) = self.injective_improvement(&a, &e).or_else(|| self.injective_improvement(&e, &a)) {
            r?;
            self.deferred_eqs.push(DeferredEq::plain(a, e, self.loc));
            return Ok(());
        }
        // Built-in TypeNats arithmetic inversion and cancellation (e.g. `6 - p0 ~ 4` => `p0 ~ 2`).
        if let Some(r) = self.typenat_inversion(&a, &e) {
            return r;
        }
        // `F as ~ F bs` for a data family: the arguments are equal.
        if let (Some((f1, a1)), Some((f2, a2))) = (self.family_app(&a), self.family_app(&e)) {
            if f1 == f2 && a1.len() == a2.len() {
                if self.is_data_family(&f1)
                    || a1.iter().zip(&a2).all(|(x, y)| families::eq_ignoring_kind_sigs(x, y))
                {
                    for (x, y) in a1.iter().zip(&a2) {
                        self.unify_fam(x, y)?;
                    }
                    return Ok(());
                }
            }
            // An injective family (`= r | r -> a`): equal results have equal injective arguments.
            let injective = if f1 == f2 && a1.len() == a2.len() {
                self.env.families.get(&f1).map(|f| f.injective.clone()).unwrap_or_default()
            } else {
                Vec::new()
            };
            if !injective.is_empty() {
                for &i in &injective {
                    self.unify_fam(&a1[i], &a2[i])?;
                }
                if injective.len() == a1.len() {
                    return Ok(());
                }
            }
        }
        // A family applied to exactly its arity is stuck; extra arguments decompose as applications.
        if self.saturated_family(&a) || self.saturated_family(&e) {
            self.deferred_eqs.push(DeferredEq::plain(a, e, self.loc));
            return Ok(());
        }
        match (self.metas.prune(&a), self.metas.prune(&e)) {
            (Ty::App(f1, x1), Ty::App(f2, x2)) => {
                self.unify_fam(&f1, &f2)?;
                self.unify_fam(&x1, &x2)
            }
            (Ty::Forall(i1, p1, b1), Ty::Forall(i2, p2, b2)) if i1.len() == i2.len() && p1.len() == p2.len() => {
                let sk = self.metas.skolemise_bound(&i1);
                for (q1, q2) in p1.iter().zip(&p2) {
                    if q1.class == q2.class && q1.args.len() == q2.args.len() {
                        for (u, v) in q1.args.iter().zip(&q2.args) {
                            let su = types::subst_bound(u, &i1, &sk);
                            let sv = types::subst_bound(v, &i2, &sk);
                            self.unify_fam(&su, &sv)?;
                        }
                    }
                }
                let x = types::subst_bound(&b1, &i1, &sk);
                let y = types::subst_bound(&b2, &i2, &sk);
                self.unify_fam(&x, &y)
            }
            (Ty::ForallVis(i1, b1), Ty::ForallVis(i2, b2)) => {
                let sk = self.metas.skolemise_bound(&[i1]);
                let x = types::subst_bound(&b1, &[i1], &sk);
                let y = types::subst_bound(&b2, &[i2], &sk);
                self.unify_fam(&x, &y)
            }
            (Ty::Qual(p1, b1), Ty::Qual(p2, b2)) if p1.len() == p2.len() => {
                for (q1, q2) in p1.iter().zip(&p2) {
                    if q1.class != q2.class || q1.args.len() != q2.args.len() {
                        return self.unify_at_raw(&a, &e);
                    }
                    for (u, v) in q1.args.iter().zip(&q2.args) {
                        self.unify_fam(u, v)?;
                    }
                }
                self.unify_fam(&b1, &b2)
            }
            _ => {
                self.deferred_eqs.push(DeferredEq::plain(a, e, self.loc));
                Ok(())
            }
        }
    }

    /// Whether a family is a data family: its instances' right-hand sides are representation types.
    /// The data family applications (or their representations) facing an application of an
    /// unknown, anywhere in two types being unified: the unknown is the family partly applied.
    /// Answers whether it unified the two types itself (the caller unifies them otherwise). With
    /// `full` off (a pattern's type, refined rather than unified) only the families are aligned.
    fn align_data_families(&mut self, a: &Ty, b: &Ty, depth: usize, full: bool) -> TR<bool> {
        if depth > 32 {
            return Ok(false);
        }
        let (a, b) = (self.metas.prune(a), self.metas.prune(b));
        for (x, y) in [(&a, &b), (&b, &a)] {
            // A side that reduces to a data instance (`Mutable V r Any` to `MV r Any`'s
            // representation) is taken as that family application.
            let x = match self.rep_as_family(x) {
                Some(f) => f,
                None if self.has_family(x) => {
                    let xn = self.normalize(x);
                    self.rep_as_family(&xn).unwrap_or_else(|| x.clone())
                }
                None => x.clone(),
            };
            let Some((fam, fargs)) = self.family_app(&x) else { continue };
            if !self.is_data_family(&fam) {
                continue;
            }
            let (yh, yargs) = y.split_apps();
            // How many of `y`'s arguments face the family's last ones: all of an unknown's, or
            // those a type family takes beyond its arity (`Mutable v s a`, Mutable having one).
            let k = match self.metas.prune(yh) {
                Ty::Meta(_) => yargs.len(),
                Ty::Con(g) => match self.env.families.get(&g) {
                    Some(info) if info.arity < yargs.len() && !self.is_data_family(&g) => yargs.len() - info.arity,
                    _ => 0,
                },
                _ => 0,
            };
            let n = fargs.len();
            if k == 0 || k > n {
                continue;
            }
            let head = Ty::apps(Ty::Con(fam.clone()), fargs[..n - k].to_vec());
            let yhead = Ty::apps(yh.clone(), yargs[..yargs.len() - k].iter().map(|t| (*t).clone()).collect());
            let ytail: Vec<Ty> = yargs[yargs.len() - k..].iter().map(|t| (*t).clone()).collect();
            self.unify_fam(&yhead, &head)?;
            for (b, f) in ytail.iter().zip(&fargs[n - k..]) {
                self.unify_fam(b, f)?;
            }
            return Ok(true);
        }
        if let (Ty::App(f1, x1), Ty::App(f2, x2)) = (&a, &b) {
            // Where the heads are compatible non-family heads (`ST s _` against `ST s _`, or
            // `m R:Vector` against `?m (?v ?a)`), align the arguments pairwise.
            let (h1, n1) = (a.split_apps().0.clone(), a.split_apps().1.len());
            let (h2, n2) = (b.split_apps().0.clone(), b.split_apps().1.len());
            let non_fam = |h: &Ty| match self.metas.prune(h) {
                Ty::Con(c) => !self.env.families.contains_key(&c),
                Ty::Skol(..) => true,
                _ => false,
            };
            // An unknown head may stand for a constructor partly applied (`?t (?v ?a)` against
            // `StateT s Identity R:Vector`), so its argument count need not match.
            let compatible = (n1 == n2 && h1 == h2 && non_fam(&h1))
                || (full
                    && ((matches!(self.metas.prune(&h1), Ty::Meta(_)) && non_fam(&h2))
                        || (matches!(self.metas.prune(&h2), Ty::Meta(_)) && non_fam(&h1))));
            if compatible {
                let (f1, x1, f2, x2) = (f1.clone(), x1.clone(), f2.clone(), x2.clone());
                let done_f = self.align_data_families(&f1, &f2, depth + 1, full)?;
                let done_x = self.align_data_families(&x1, &x2, depth + 1, full)?;
                if !full || (!done_f && !done_x) {
                    return Ok(false);
                }
                if !done_f {
                    self.unify_fam(&f1, &f2)?;
                }
                if !done_x {
                    self.unify_fam(&x1, &x2)?;
                }
                return Ok(true);
            }
        }
        Ok(false)
    }

    /// A type with its data instance representations, at the top or inside, as the family
    /// applications they stand for (for matching instance heads).
    pub(super) fn family_form(&self, t: &Ty) -> Ty {
        let t = self.metas.zonk(t);
        if let Some(f) = self.rep_as_family(&t) {
            let (head, args) = f.split_apps();
            let args: Vec<Ty> = args.into_iter().map(|a| self.family_form(a)).collect();
            return Ty::apps(head.clone(), args);
        }
        match t {
            Ty::App(f, a) => Ty::app(self.family_form(&f), self.family_form(&a)),
            other => other,
        }
    }

    /// A data instance's representation type applied (`R:MV8_1 s a a`, or partially applied
    /// `R:Result169_4`) as the family application it stands for (`MV s (a, a)`, or `Result Checked`).
    fn rep_as_family(&self, t: &Ty) -> Option<Ty> {
        let (head, args) = t.split_apps();
        let Ty::Con(rep) = head else { return None };
        if !rep.contains("R:") {
            return None;
        }
        for (fam, info) in &self.env.families {
            for q in &info.equations {
                let (rh, mut rargs) = q.rhs.split_apps();
                if !matches!(rh, Ty::Con(c) if c == rep) {
                    continue;
                }
                let mut q_args: Vec<&Ty> = q.args.iter().collect();
                // Eta-reduce matching trailing variables when the representation is partially
                // applied (`Result Checked a = R:Result169_4 a` -> `R:Result169_4` is `Result Checked`).
                while args.len() < rargs.len() {
                    let (Some(Ty::Gen(ri)), Some(Ty::Gen(qi))) = (rargs.last().copied(), q_args.last().copied()) else {
                        break;
                    };
                    if ri != qi {
                        break;
                    }
                    let i = *ri;
                    if rargs[..rargs.len() - 1].iter().any(|t| families::mentions_gen(t, i))
                        || q_args[..q_args.len() - 1].iter().any(|t| families::mentions_gen(t, i))
                    {
                        break;
                    }
                    rargs.pop();
                    q_args.pop();
                }
                if args.len() < rargs.len() {
                    continue;
                }
                let mut sub: Vec<Ty> = (0..q.nvars).map(Ty::Gen).collect();
                for (ra, a) in rargs.iter().zip(&args[..rargs.len()]) {
                    match ra {
                        Ty::Gen(i) if (*i as usize) < sub.len() => sub[*i as usize] = (*a).clone(),
                        _ => return None,
                    }
                }
                let mut pats: Vec<Ty> = q_args.iter().map(|p| types::subst_gen(p, &sub)).collect();
                pats.extend(args[rargs.len()..].iter().map(|a| (*a).clone()));
                return Some(Ty::apps(Ty::Con(fam.clone()), pats));
            }
        }
        None
    }

    fn is_data_family(&self, name: &str) -> bool {
        self.env.families.get(name).is_some_and(|f| {
            f.data
                || (!f.equations.is_empty()
                    && f.equations.iter().all(|q| matches!(q.rhs.split_apps().0, Ty::Con(c) if c.contains("R:"))))
        })
    }

    /// `fam ~ rep` where `fam` is a saturated data family application and `rep` is headed by the
    /// representation type of one of its instances: the instance's patterns, instantiated, are
    /// unified with the family's arguments and its right-hand side with `rep`.
    /// `F as ~ T ..` for an injective family `F` (TypeFamilyDependencies) and a constructor type:
    /// when one equation's right-hand side is headed by `T`, its patterns at the injective
    /// positions are unified with the arguments.
    fn injective_improvement(&mut self, fam: &Ty, other: &Ty) -> Option<TR<()>> {
        let (name, args) = self.family_app(fam)?;
        let other = self.metas.prune(other);
        let Ty::Con(head) = other.split_apps().0.clone() else { return None };
        if self.env.families.contains_key(&head) {
            return None;
        }
        let info = self.env.families.get(&name)?;
        if info.injective.is_empty() || args.len() != info.arity {
            return None;
        }
        let eqns: Vec<env::FamEqn> = info.equations.clone();
        let injective = info.injective.clone();
        // Already determined: nothing to improve (so that the equation is not deferred forever).
        if injective.iter().all(|&i| !self.has_metas(&args[i])) {
            return None;
        }
        let mut candidates: Vec<env::FamEqn> = Vec::new();
        for q in eqns {
            if !matches!(q.rhs.split_apps().0, Ty::Con(c) if *c == head) {
                continue;
            }
            let cp = self.metas.checkpoint();
            let fresh: Vec<Ty> = (0..q.nvars).map(|_| self.meta()).collect();
            let rhs = types::subst_gen(&q.rhs, &fresh);
            let compatible = self.rhs_matches_injective_target(&rhs, &other);
            self.metas.rollback(cp);
            if compatible {
                candidates.push(q);
            }
        }
        let [eqn] = candidates.as_slice() else { return None };
        let fresh: Vec<Ty> = (0..eqn.nvars).map(|_| self.meta()).collect();
        let rhs = types::subst_gen(&eqn.rhs, &fresh);
        let pats: Vec<Ty> = eqn.args.iter().map(|p| types::subst_gen(p, &fresh)).collect();
        Some((|| {
            // The right-hand side may itself apply families (`XRec (GhcPass p) a = GenLocated (Anno a) a`).
            self.unify_fam(&rhs, &other)?;
            for &i in &injective {
                self.unify_fam(&args[i], &pats[i])?;
            }
            Ok(())
        })())
    }

    /// Speculative compatibility check for injective type-family improvement: returns `true`
    /// unless a rigid non-family constructor structure in `rhs` provably conflicts with `target`.
    fn rhs_matches_injective_target(&mut self, rhs: &Ty, target: &Ty) -> bool {
        let a = self.metas.prune(rhs).strip_kind_sig().clone();
        let b = self.metas.prune(target).strip_kind_sig().clone();
        if matches!(a, Ty::Meta(_)) || matches!(b, Ty::Meta(_)) {
            return true;
        }
        if self.family_app(&a).is_some() || self.family_app(&b).is_some() {
            return true;
        }
        match (&a, &b) {
            (Ty::Con(c1), Ty::Con(c2)) => c1 == c2,
            (Ty::Skol(s1, _), Ty::Skol(s2, _)) => s1 == s2,
            (Ty::App(f1, x1), Ty::App(f2, x2)) => {
                self.rhs_matches_injective_target(f1, f2) && self.rhs_matches_injective_target(x1, x2)
            }
            _ => false,
        }
    }

    /// Parses a `GHC.TypeNats` / `GHC.TypeLits` type-level natural literal (`#42`).
    fn nat_lit(t: &Ty) -> Option<u128> {
        match t.strip_kind_sig() {
            Ty::Con(c) => c.strip_prefix('#')?.parse().ok(),
            _ => None,
        }
    }

    /// Recognises a saturated binary `GHC.TypeNats` / `GHC.TypeLits` arithmetic application
    /// (`+`, `-`, `*`).
    fn typenat_binop(&self, t: &Ty) -> Option<(&'static str, Ty, Ty)> {
        let (name, args) = self.family_app(t.strip_kind_sig())?;
        if args.len() != 2 {
            return None;
        }
        let (module, op) = name.rsplit_once('.')?;
        if !module.starts_with("GHC.Internal.TypeNats")
            && !module.starts_with("GHC.Internal.TypeLits")
            && !module.starts_with("GHC.TypeNats")
            && !module.starts_with("GHC.TypeLits")
        {
            return None;
        }
        let op = match op {
            "+" => "+",
            "-" => "-",
            "*" => "*",
            _ => return None,
        };
        Some((op, args[0].clone(), args[1].clone()))
    }

    /// Bidirectional arithmetic inversion and cancellation for `GHC.TypeNats` / `GHC.TypeLits`
    /// equalities when solving unification variables:
    /// - `k1 - x ~ k2` (`k1 >= k2`) => `x ~ (k1 - k2)`
    /// - `x - k1 ~ k2` => `x ~ (k1 + k2)`
    /// - `k1 + x ~ k2` / `x + k1 ~ k2` (`k2 >= k1`) => `x ~ (k2 - k1)`
    /// - `k1 * x ~ k2` / `x * k1 ~ k2` (`k1 > 0 && k2 % k1 == 0`) => `x ~ (k2 / k1)`
    /// - `x + y ~ 0` => `x ~ 0, y ~ 0`; `x * y ~ 1` => `x ~ 1, y ~ 1`
    /// - identity and common-operand cancellation (`x + y ~ x`, `a + b1 ~ a + b2`, `a - b1 ~ a - b2`, `k * b1 ~ k * b2`).
    fn typenat_inversion(&mut self, lhs: &Ty, rhs: &Ty) -> Option<TR<()>> {
        let nat_ty = |n: u128| Ty::Con(format!("#{n}"));
        let lhs_p = self.metas.zonk(lhs);
        let rhs_p = self.metas.zonk(rhs);

        // 1. Binary TypeNat op against a concrete Nat literal (either orientation).
        for (fam, other) in [(&lhs_p, &rhs_p), (&rhs_p, &lhs_p)] {
            let Some((op, x, y)) = self.typenat_binop(fam) else {
                continue;
            };
            if let Some(k2) = Self::nat_lit(other) {
                let nx = Self::nat_lit(&x);
                let ny = Self::nat_lit(&y);
                match op {
                    "-" => {
                        if let Some(k1) = nx {
                            if let Some(diff) = k1.checked_sub(k2) {
                                if self.has_metas(&y) {
                                    return Some(self.unify_fam(&y, &nat_ty(diff)));
                                }
                            }
                        } else if let Some(k1) = ny {
                            if let Some(sum) = k1.checked_add(k2) {
                                if self.has_metas(&x) {
                                    return Some(self.unify_fam(&x, &nat_ty(sum)));
                                }
                            }
                        }
                    }
                    "+" => {
                        if k2 == 0 && (self.has_metas(&x) || self.has_metas(&y)) {
                            return Some((|| {
                                self.unify_fam(&x, &nat_ty(0))?;
                                self.unify_fam(&y, &nat_ty(0))
                            })());
                        }
                        if let Some(k1) = nx {
                            if let Some(diff) = k2.checked_sub(k1) {
                                if self.has_metas(&y) {
                                    return Some(self.unify_fam(&y, &nat_ty(diff)));
                                }
                            }
                        } else if let Some(k1) = ny {
                            if let Some(diff) = k2.checked_sub(k1) {
                                if self.has_metas(&x) {
                                    return Some(self.unify_fam(&x, &nat_ty(diff)));
                                }
                            }
                        }
                    }
                    "*" => {
                        if k2 == 1 && (self.has_metas(&x) || self.has_metas(&y)) {
                            return Some((|| {
                                self.unify_fam(&x, &nat_ty(1))?;
                                self.unify_fam(&y, &nat_ty(1))
                            })());
                        }
                        if let Some(k1) = nx {
                            if k1 > 0 && k2 % k1 == 0 && self.has_metas(&y) {
                                return Some(self.unify_fam(&y, &nat_ty(k2 / k1)));
                            }
                        } else if let Some(k1) = ny {
                            if k1 > 0 && k2 % k1 == 0 && self.has_metas(&x) {
                                return Some(self.unify_fam(&x, &nat_ty(k2 / k1)));
                            }
                        }
                    }
                    _ => {}
                }
            }
            // 2. Identity cancellation: `x + y ~ x`, `x + y ~ y`, `x - y ~ x`.
            match op {
                "+" => {
                    if families::eq_ignoring_kind_sigs(&x, other) && self.has_metas(&y) {
                        return Some(self.unify_fam(&y, &nat_ty(0)));
                    }
                    if families::eq_ignoring_kind_sigs(&y, other) && self.has_metas(&x) {
                        return Some(self.unify_fam(&x, &nat_ty(0)));
                    }
                }
                "-" => {
                    if families::eq_ignoring_kind_sigs(&x, other) && self.has_metas(&y) {
                        return Some(self.unify_fam(&y, &nat_ty(0)));
                    }
                }
                _ => {}
            }
        }

        // 3. Common-operand cancellation when both sides use the same TypeNat operator.
        if let (Some((op1, a1, b1)), Some((op2, a2, b2))) =
            (self.typenat_binop(&lhs_p), self.typenat_binop(&rhs_p))
        {
            if op1 == op2 {
                match op1 {
                    "+" => {
                        if families::eq_ignoring_kind_sigs(&a1, &a2)
                            && (self.has_metas(&b1) || self.has_metas(&b2))
                        {
                            return Some(self.unify_fam(&b1, &b2));
                        }
                        if families::eq_ignoring_kind_sigs(&b1, &b2)
                            && (self.has_metas(&a1) || self.has_metas(&a2))
                        {
                            return Some(self.unify_fam(&a1, &a2));
                        }
                        if families::eq_ignoring_kind_sigs(&a1, &b2)
                            && (self.has_metas(&b1) || self.has_metas(&a2))
                        {
                            return Some(self.unify_fam(&b1, &a2));
                        }
                        if families::eq_ignoring_kind_sigs(&b1, &a2)
                            && (self.has_metas(&a1) || self.has_metas(&b2))
                        {
                            return Some(self.unify_fam(&a1, &b2));
                        }
                    }
                    "-" => {
                        if families::eq_ignoring_kind_sigs(&a1, &a2)
                            && (self.has_metas(&b1) || self.has_metas(&b2))
                        {
                            return Some(self.unify_fam(&b1, &b2));
                        }
                        if families::eq_ignoring_kind_sigs(&b1, &b2)
                            && (self.has_metas(&a1) || self.has_metas(&a2))
                        {
                            return Some(self.unify_fam(&a1, &a2));
                        }
                    }
                    "*" => {
                        let na1 = Self::nat_lit(&a1);
                        let nb1 = Self::nat_lit(&b1);
                        let na2 = Self::nat_lit(&a2);
                        let nb2 = Self::nat_lit(&b2);
                        if na1.is_some_and(|k| k > 0)
                            && na1 == na2
                            && (self.has_metas(&b1) || self.has_metas(&b2))
                        {
                            return Some(self.unify_fam(&b1, &b2));
                        }
                        if nb1.is_some_and(|k| k > 0)
                            && nb1 == nb2
                            && (self.has_metas(&a1) || self.has_metas(&a2))
                        {
                            return Some(self.unify_fam(&a1, &a2));
                        }
                        if na1.is_some_and(|k| k > 0)
                            && na1 == nb2
                            && (self.has_metas(&b1) || self.has_metas(&a2))
                        {
                            return Some(self.unify_fam(&b1, &a2));
                        }
                        if nb1.is_some_and(|k| k > 0)
                            && nb1 == na2
                            && (self.has_metas(&a1) || self.has_metas(&b2))
                        {
                            return Some(self.unify_fam(&a1, &b2));
                        }
                    }
                    _ => {}
                }
            }
        }

        None
    }

    pub(super) fn has_metas(&self, t: &Ty) -> bool {
        match self.metas.prune(t) {
            Ty::Meta(_) => true,
            Ty::App(f, x) => self.has_metas(&f) || self.has_metas(&x),
            _ => false,
        }
    }

    fn data_family_injection(&mut self, fam: &Ty, rep: &Ty) -> Option<TR<()>> {
        let fam_pruned = self.metas.prune(fam);
        let (fam_head, fam_args_ref) = fam_pruned.split_apps();
        let Ty::Con(name) = fam_head.clone() else { return None };
        if !self.is_data_family(&name) {
            return None;
        }
        let args: Vec<Ty> = fam_args_ref.into_iter().cloned().collect();
        let rep_pruned = self.metas.prune(rep);
        let (rep_head, rep_args) = rep_pruned.split_apps();
        let Ty::Con(rep_head) = rep_head.clone() else { return None };
        if !rep_head.contains("R:") {
            return None;
        }
        let info = self.env.families.get(&name)?;
        let eqn = info.equations.iter().find(|q| matches!(q.rhs.split_apps().0, Ty::Con(c) if *c == rep_head))?.clone();
        let (rh, rargs_ref) = eqn.rhs.split_apps();
        let mut rargs: Vec<Ty> = rargs_ref.into_iter().cloned().collect();
        let mut q_args: Vec<Ty> = eqn.args.clone();
        while args.len() < q_args.len() && rep_args.len() < rargs.len() {
            let (Some(Ty::Gen(ri)), Some(Ty::Gen(qi))) = (rargs.last(), q_args.last()) else {
                break;
            };
            if ri != qi {
                break;
            }
            let i = *ri;
            if rargs[..rargs.len() - 1].iter().any(|t| families::mentions_gen(t, i))
                || q_args[..q_args.len() - 1].iter().any(|t| families::mentions_gen(t, i))
            {
                break;
            }
            rargs.pop();
            q_args.pop();
        }
        if args.len() < q_args.len() {
            return None;
        }
        let extra = args.len() - q_args.len();
        let rhs_arity = rargs.len();
        if rep_args.len() != rhs_arity + extra {
            return None;
        }
        let fresh: Vec<Ty> = (0..eqn.nvars).map(|_| self.meta()).collect();
        let rhs = types::subst_gen(&Ty::apps(rh.clone(), rargs), &fresh);
        let pats: Vec<Ty> = q_args.iter().map(|p| types::subst_gen(p, &fresh)).collect();
        let rep_base = Ty::apps(Ty::Con(rep_head), rep_args[..rhs_arity].iter().map(|t| (*t).clone()).collect());
        let rep_extra: Vec<Ty> = rep_args[rhs_arity..].iter().map(|t| (*t).clone()).collect();
        Some((|| {
            self.unify_at_raw(&rhs, &rep_base)?;
            for (p, a) in pats.iter().zip(&args[..q_args.len()]) {
                self.unify_fam(a, p)?;
            }
            for (r, a) in rep_extra.iter().zip(&args[q_args.len()..]) {
                self.unify_fam(a, r)?;
            }
            Ok(())
        })())
    }

    pub(super) fn format_unify_error(&self, actual: &Ty, expected: &Ty, err: types::UnifyError) -> TcError {
        let msg = match err {
            types::UnifyError::Occurs(i, rhs) => {
                let (v, r) = self.show_type_pair(&Ty::Meta(i), &rhs);
                format!("Occurs check: cannot construct the infinite type: {v} ~ {r}")
            }
            types::UnifyError::Mismatch => {
                if let Some((sub_a, sub_e)) = types::find_mismatch(&self.metas, actual, expected) {
                    let (a, e, sa, se) = types::show_mismatch_types(&self.metas, actual, expected, &sub_a, &sub_e);
                    format!("Couldn't match type ‘{sa}’ with ‘{se}’
Expected: {e}
  Actual: {a}")
                } else {
                    let (a, e) = self.show_type_pair(actual, expected);
                    format!("Couldn't match expected type ‘{e}’ with actual type ‘{a}’")
                }
            }
        };
        TcError { loc: self.loc, msg }
    }

    fn unify_at_raw(&mut self, actual: &Ty, expected: &Ty) -> TR<()> {
        match self.metas.unify(actual, expected) {
            Ok(()) => Ok(()),
            Err(err) => Err(self.format_unify_error(actual, expected, err)),
        }
    }

    /// The Core type of a list of a given element type.
    pub fn list_ty(&self, t: Ty) -> Ty {
        Ty::app(Ty::con(LIST), t)
    }

    pub fn bool_ty(&self) -> Ty {
        Ty::con("GHC.Types.Bool")
    }

    /// Registers the built-in type constructors, syntax and their Core wrappers.
    fn install_builtin_kinds(&mut self) {
        use std::rc::Rc;
        use kinds::Kind;
        let star = Kind::Star;
        let arr = |a: Kind, b: Kind| Kind::Arr(Rc::new(a), Rc::new(b));
        let app = |a: Kind, b: Kind| Kind::App(Rc::new(a), Rc::new(b));
        let con = |s: &str| Kind::Con(s.into());
        let constraint = con("GHC.Types.Constraint");
        let runtime_rep = con("GHC.Types.RuntimeRep");
        let multiplicity = con("GHC.Types.Multiplicity");
        let type_con = con("GHC.Prim.TYPE");
        let zero_bit_type = app(type_con.clone(), app(con("GHC.Types.'TupleRep"), con("Builtin.'[]")));

        self.kinds.tycons.insert("Builtin.()".into(), star.clone());
        self.kinds.tycons.insert(LIST.into(), arr(star.clone(), star.clone()));
        self.kinds.tycons.insert("GHC.Types.List".into(), arr(star.clone(), star.clone()));
        let arrow_kind = arr(
            app(type_con.clone(), Kind::Gen(0)),
            arr(app(type_con.clone(), Kind::Gen(1)), star.clone()),
        );
        self.kinds.tycons.insert(types::ARROW.into(), arrow_kind.clone());
        self.kinds.tycons.insert("GHC.Types.->".into(), arrow_kind);
        for n in 2..=64usize {
            let mut k = star.clone();
            for _ in 0..n {
                k = arr(star.clone(), k);
            }
            self.kinds.tycons.insert(Ty::tuple_con(n), k);
        }
        for n in 2..=64usize {
            let mut reps = con("Builtin.'[]");
            for i in (0..n).rev() {
                reps = app(app(con("Builtin.':"), Kind::Gen(i as u32)), reps);
            }
            let mut k = app(type_con.clone(), app(con("GHC.Types.'TupleRep"), reps));
            for i in (0..n).rev() {
                k = arr(app(type_con.clone(), Kind::Gen(i as u32)), k);
            }
            self.kinds.tycons.insert(format!("Builtin.(#{}#)", ",".repeat(n - 1)), k);
        }
        for n in 2..=16usize {
            let mut reps = con("Builtin.'[]");
            for i in (0..n).rev() {
                reps = app(app(con("Builtin.':"), Kind::Gen(i as u32)), reps);
            }
            let mut k = app(type_con.clone(), app(con("GHC.Types.'SumRep"), reps));
            for i in (0..n).rev() {
                k = arr(app(type_con.clone(), Kind::Gen(i as u32)), k);
            }
            self.kinds.tycons.insert(format!("Builtin.(#|{n}#)"), k);
        }
        // Wired-in primitive kinds and representation-polymorphic constructors.
        let type_kind = arr(runtime_rep.clone(), star.clone());
        self.kinds.tycons.insert("GHC.Prim.TYPE".into(), type_kind.clone());
        self.kinds.tycons.insert("GHC.Types.TYPE".into(), type_kind.clone());
        self.kinds.tycons.insert("GHC.Prim.CONSTRAINT".into(), type_kind.clone());
        self.kinds.tycons.insert("GHC.Types.CONSTRAINT".into(), type_kind);
        self.kinds.tycons.insert("GHC.Types.Type".into(), star.clone());
        self.kinds.tycons.insert("GHC.Types.Constraint".into(), star.clone());
        self.kinds.tycons.insert("GHC.Types.Symbol".into(), star.clone());
        self.kinds.tycons.insert("GHC.Types.Char".into(), star.clone());
        self.kinds.tycons.insert("GHC.Types.Bool".into(), star.clone());
        self.kinds.tycons.insert("GHC.Types.RuntimeRep".into(), star.clone());
        self.kinds.tycons.insert("GHC.Types.Levity".into(), star.clone());
        self.kinds.tycons.insert("GHC.Types.Multiplicity".into(), star.clone());
        self.kinds.tycons.insert("GHC.Types.'One".into(), multiplicity.clone());
        self.kinds.tycons.insert("GHC.Types.'Many".into(), multiplicity.clone());
        self.kinds.tycons.insert("GHC.Num.Integer.Natural".into(), star.clone());
        self.kinds.tycons.insert("GHC.Types.Any".into(), Kind::Gen(0));
        self.kinds.tycons.insert(
            "GHC.Prim.FUN".into(),
            arr(multiplicity, arr(app(type_con.clone(), Kind::Gen(0)), arr(app(type_con.clone(), Kind::Gen(1)), star.clone()))),
        );
        self.kinds.tycons.insert("GHC.Prim.Proxy#".into(), arr(Kind::Gen(0), zero_bit_type.clone()));
        self.kinds.tycons.insert("GHC.Prim.State#".into(), arr(star.clone(), zero_bit_type));
        for (prim, rep) in [
            ("GHC.Prim.Int#", "GHC.Types.'IntRep"),
            ("GHC.Prim.Word#", "GHC.Types.'WordRep"),
            ("GHC.Prim.Int8#", "GHC.Types.'Int8Rep"),
            ("GHC.Prim.Word8#", "GHC.Types.'Word8Rep"),
            ("GHC.Prim.Int16#", "GHC.Types.'Int16Rep"),
            ("GHC.Prim.Word16#", "GHC.Types.'Word16Rep"),
            ("GHC.Prim.Int32#", "GHC.Types.'Int32Rep"),
            ("GHC.Prim.Word32#", "GHC.Types.'Word32Rep"),
            ("GHC.Prim.Int64#", "GHC.Types.'Int64Rep"),
            ("GHC.Prim.Word64#", "GHC.Types.'Word64Rep"),
            ("GHC.Prim.Float#", "GHC.Types.'FloatRep"),
            ("GHC.Prim.Double#", "GHC.Types.'DoubleRep"),
            ("GHC.Prim.Char#", "GHC.Types.'WordRep"),
            ("GHC.Prim.Addr#", "GHC.Types.'AddrRep"),
        ] {
            self.kinds.tycons.insert(prim.into(), app(type_con.clone(), con(rep)));
        }
        // Boxed unlifted primitive types (`TVar# s a :: UnliftedType`), so they can instantiate
        // an `UnliftedType` parameter (primitive-unlifted's `UnliftedArray_ (TVar# s a) ...`).
        let unlifted_type = app(type_con.clone(), app(con("GHC.Types.'BoxedRep"), con("GHC.Types.'Unlifted")));
        for (prim, arity) in UNLIFTED_PRIM_TYCONS {
            let k = (0..*arity).rev().fold(unlifted_type.clone(), |acc, i| arr(Kind::Gen(i), acc));
            self.kinds.tycons.insert(format!("GHC.Prim.{prim}"), k);
        }
        // Equality, coercion, Typeable and type-level literal classes.
        let eq_kind = arr(Kind::Gen(0), arr(Kind::Gen(0), constraint.clone()));
        let heq_kind = arr(Kind::Gen(0), arr(Kind::Gen(1), constraint.clone()));
        self.kinds.tycons.insert("Builtin.~".into(), eq_kind.clone());
        self.kinds.tycons.insert("GHC.Types.~".into(), eq_kind.clone());
        self.kinds.tycons.insert("Builtin.~~".into(), heq_kind.clone());
        self.kinds.tycons.insert("GHC.Types.~~".into(), heq_kind);
        self.kinds.tycons.insert("GHC.Types.Coercible".into(), eq_kind);
        self.kinds.tycons.insert(
            "GHC.Internal.Data.Typeable.Internal.Typeable".into(),
            arr(Kind::Gen(0), constraint.clone()),
        );
        self.kinds.tycons.insert(
            "GHC.Internal.TypeLits.KnownSymbol".into(),
            arr(con("GHC.Types.Symbol"), constraint.clone()),
        );
        self.kinds.tycons.insert(
            "GHC.Internal.TypeNats.KnownNat".into(),
            arr(con("GHC.Num.Integer.Natural"), constraint.clone()),
        );
        self.kinds.tycons.insert(
            "GHC.Internal.TypeLits.KnownChar".into(),
            arr(con("GHC.Types.Char"), constraint),
        );
    }

    fn install_builtin_roles(&mut self) {
        use crate::syntax::ast::Role::{Nominal as N, Phantom as P, Representational as R};
        let entries: &[(&str, &[crate::syntax::ast::Role])] = &[
            ("Builtin.->", &[R, R]),
            ("Builtin.[]", &[R]),
            ("GHC.Prim.FUN", &[N, R, R]),
            ("Builtin.~", &[N, N]),
            ("Builtin.~~", &[N, N]),
            ("GHC.Types.~", &[N, N]),
            ("GHC.Types.~~", &[N, N]),
            ("GHC.Types.Coercible", &[N, N]),
            ("GHC.Internal.Data.Type.Coercion.Coercion", &[R, R]),
            ("GHC.Prim.Array#", &[R]),
            ("GHC.Prim.SmallArray#", &[R]),
            ("GHC.Prim.StablePtr#", &[R]),
            ("GHC.Prim.MutableArray#", &[N, R]),
            ("GHC.Prim.SmallMutableArray#", &[N, R]),
            ("GHC.Prim.MutVar#", &[N, R]),
            ("GHC.Prim.MVar#", &[N, R]),
            ("GHC.Prim.TVar#", &[N, R]),
            ("GHC.Prim.IOPort#", &[N, R]),
            ("GHC.Prim.State#", &[N]),
            ("GHC.Prim.Proxy#", &[P]),
            ("Data.Map.Internal.Map", &[N, R]),
            ("Data.Set.Internal.Set", &[N]),
            ("GHC.Internal.Ptr.Ptr", &[P]),
            ("GHC.Internal.Ptr.FunPtr", &[P]),
            ("GHC.Internal.Foreign.C.ConstPtr.ConstPtr", &[P]),
            ("GHC.Internal.Arr.Array", &[N, R]),
            ("GHC.Internal.IOArray.IOArray", &[N, R]),
            ("GHC.Internal.Arr.STArray", &[N, N, R]),
            ("Data.Array.IO.Internals.IOUArray", &[N, N]),
            ("Data.Array.Base.UArray", &[N, N]),
            ("Data.Array.Storable.Internals.StorableArray", &[N, N]),
            ("Data.Array.Base.STUArray", &[N, N, N]),
            ("GHC.Internal.TypeNats.SNat", &[N]),
            ("GHC.Internal.TypeLits.SSymbol", &[N]),
            ("GHC.Internal.TypeLits.SChar", &[N]),
            ("GHC.Internal.TH.Syntax.TExp", &[N]),
            ("GHC.Internal.TH.Syntax.Code", &[R, N]),
        ];
        for (name, roles) in entries {
            self.env.tycon_roles.insert((*name).to_string(), roles.to_vec());
        }
    }

    fn install_builtins(&mut self) {
        self.install_builtin_kinds();
        self.install_builtin_roles();
        let a = Ty::Gen(0);
        // Lists.
        self.env.tycons.insert(
            LIST.into(),
            TyConInfo {
                arity: 1,
                cons: vec!["Builtin.[]".into(), "Builtin.:".into()],
                is_boot_abstract: false,
            },
        );
        let list_a = Ty::list(a.clone());
        self.add_con(
            "Builtin.[]",
            LIST,
            0,
            Scheme {
                nvars: 1,
                names: vec!["a".into()],
                visible: vec![0],
                preds: vec![],
                ty: list_a.clone(),
                lifted_vars: vec![],
            },
            vec![],
            false,
            vec![],
        );
        self.add_con(
            "Builtin.:",
            LIST,
            1,
            Scheme {
                nvars: 1,
                names: vec!["a".into()],
                visible: vec![0],
                preds: vec![],
                ty: Ty::funs(vec![a.clone(), list_a.clone()], list_a.clone()),
                lifted_vars: vec![],
            },
            vec![],
            false,
            vec![],
        );
        // Unit and tuples.
        // Arity 1 has no tuple; `tuple_con(1)` would clash with unit.
        for n in (0..=64usize).filter(|n| *n != 1) {
            let name = Ty::tuple_con(n);
            let vars: Vec<Ty> = (0..n as u32).map(Ty::Gen).collect();
            let res = Ty::apps(Ty::Con(name.clone()), vars.clone());
            let ty = Ty::funs(vars.clone(), res);
            self.env.tycons.insert(
                name.clone(),
                TyConInfo {
                    arity: n,
                    cons: vec![name.clone()],
                    is_boot_abstract: false,
                },
            );
            self.add_con(
                &name,
                &name,
                0,
                Scheme {
                    nvars: n as u32,
                    names: (0..n).map(|i| types::gen_name(i as u32)).collect(),
                    visible: (0..n as u32).collect(),
                    preds: vec![],
                    ty,
                    lifted_vars: vec![],
                },
                vec![],
                false,
                vec![],
            );
        }
        // Unboxed sums `(# a | b #)`: one constructor per alternative, each holding one value.
        for n in 2..=16usize {
            let name = format!("Builtin.(#|{n}#)");
            let vars: Vec<Ty> = (0..n as u32).map(Ty::Gen).collect();
            let res = Ty::apps(Ty::Con(name.clone()), vars.clone());
            let cons: Vec<String> = (0..n).map(|i| format!("Builtin.(#_{i}|{n}#)")).collect();
            self.env.tycons.insert(name.clone(), TyConInfo { arity: n, cons: cons.clone(), is_boot_abstract: false });
            for (i, con) in cons.iter().enumerate() {
                self.add_con(
                    con,
                    &name,
                    i,
                    Scheme {
                        nvars: n as u32,
                        names: (0..n).map(|k| types::gen_name(k as u32)).collect(),
                        visible: (0..n as u32).collect(),
                        preds: vec![],
                        ty: Ty::fun(vars[i].clone(), res.clone()),
                        lifted_vars: vec![],
                    },
                    vec![],
                    false,
                    vec![],
                );
            }
        }
        // The function arrow.
        self.env.tycons.insert(
            types::ARROW.into(),
            TyConInfo {
                arity: 2,
                cons: vec![],
                is_boot_abstract: false,
            },
        );
    }

    /// Registers a data constructor, its type and its Core wrapper. The wrapper takes the
    /// constructor's context dictionaries first, then its fields.
    pub fn add_con(
        &mut self,
        name: &str,
        tycon: &str,
        tag: usize,
        scheme: Scheme,
        fields: Vec<String>,
        newtype: bool,
        strict: Vec<bool>,
    ) {
        self.add_con_with_mults(name, tycon, tag, scheme, fields, newtype, strict, Vec::new());
    }

    /// Registers a data constructor with explicit field multiplicities (empty = all `'One`).
    #[allow(clippy::too_many_arguments)]
    pub fn add_con_with_mults(
        &mut self,
        name: &str,
        tycon: &str,
        tag: usize,
        scheme: Scheme,
        fields: Vec<String>,
        newtype: bool,
        strict: Vec<bool>,
        field_mults: Vec<Ty>,
    ) {
        let arity = count_args(&scheme.ty);
        let ndicts = scheme.preds.len();
        self.env.values.insert(name.to_string(), scheme.clone());
        self.env.datacons.insert(
            name.to_string(),
            DataCon {
                name: name.to_string(),
                tycon: tycon.to_string(),
                tag,
                arity,
                scheme,
                fields,
                newtype,
                strict: strict.clone(),
                field_mults,
            },
        );
        let total = ndicts + arity;
        let body = if newtype || expr::is_boxing_con(name) {
            Core::Lam("nt%".into(), Box::new(Core::Var("nt%".into())))
        } else if total == 0 {
            Core::Con(name.to_string(), vec![])
        } else {
            let params: Vec<String> = (0..total).map(|i| format!("c{i}%")).collect();
            let args: Vec<Core> = params.iter().map(|p| Core::Var(p.clone())).collect();
            let mut core = Core::Con(name.to_string(), args);
            // Strict fields are evaluated before the constructor is built.
            for (i, is_strict) in strict.iter().enumerate().rev() {
                if *is_strict {
                    let b = format!("sb{i}%");
                    core = Core::Case(
                        Box::new(Core::Var(params[ndicts + i].clone())),
                        b,
                        vec![Alt::Default(core)],
                    );
                }
            }
            for p in params.iter().rev() {
                core = Core::Lam(p.clone(), Box::new(core));
            }
            core
        };
        self.out.push(TopBind {
            name: name.to_string(),
            body,
        });
    }

    /// The dictionary constructor and the selectors of a class.
    pub fn add_class_info(&mut self, info: ClassInfo) {
        self.env.classes.insert(info.name.clone(), info);
    }

    pub fn class(&self, name: &str) -> Option<&ClassInfo> {
        self.env.classes.get(name)
    }
}

impl Default for Checker {
    fn default() -> Self {
        Self::new()
    }
}

/// State saved when an alternative (case branch, clause, lambda) starts, so that the
/// givens and refinements it introduces can be scoped to it.
pub struct AltMark {
    givens: usize,
    skol: std::collections::HashMap<u32, Ty>,
    apps: HashMap<u32, (String, Ty)>,
    skol_kinds: HashMap<u32, String>,
    skol_kind_tys: HashMap<u32, Ty>,
    outer: Vec<Wanted>,
    scoped: usize,
    visible_ty_binders: usize,
    known_cons: usize,
    pub(super) existentials: usize,
    meta_mark: usize,
    subst_log_mark: usize,
    prev_in_pat_bind: bool,
}

impl Checker {
    /// Looks up the constructor key known for `var` in the current match branch (if any).
    pub(crate) fn lookup_known_con(&self, var: &str) -> Option<&str> {
        self.known_cons
            .iter()
            .rev()
            .find(|(v, _)| v == var)
            .map(|(_, c)| c.as_str())
    }

    /// Infers the kind (as a `Ty`) of a promoted data constructor, `type data` constructor, or
    /// skolem with a known kind, e.g. `'Method_TextDocumentImplementation` ->
    /// `Method 'ClientToServer 'Request`.
    fn infer_promoted_kind_ty(&mut self, ty: &Ty) -> Option<Ty> {
        let stripped = ty.strip_kind_sig();
        if let Ty::Skol(id, _) = stripped {
            return self.skol_kind_tys.get(id).cloned();
        }
        let (head, args) = stripped.split_apps();
        let arg_count = args.len();
        let Ty::Con(name) = head else {
            return None;
        };
        let value_key = match name.rfind('.') {
            Some(i) => name[i + 1..].strip_prefix('\'').map(|bare| format!("{}.{bare}", &name[..i])),
            None => name.strip_prefix('\'').map(str::to_string),
        };
        if let Some(key) = value_key {
            if let Some(dc) = self.env.datacons.get(&key).cloned() {
                let (mut cur, _, _) = self.metas.instantiate(&dc.scheme, self.level);
                for _ in 0..arg_count {
                    match cur.as_fun() {
                        Some((_, res)) => cur = res.clone(),
                        None => return None,
                    }
                }
                return Some(cur);
            }
        }
        if let Some(k) = self.kinds.tycons.get(name).cloned() {
            let mut gen_metas = Vec::new();
            let mut cur_k = &k;
            for _ in 0..arg_count {
                match cur_k {
                    kinds::Kind::Arr(_, res) => cur_k = res,
                    _ => return None,
                }
            }
            if !matches!(cur_k, kinds::Kind::Star | kinds::Kind::Arr(..)) {
                return self.kind_to_ty(cur_k, &mut gen_metas);
            }
        }
        None
    }

    fn kind_to_ty(&mut self, k: &kinds::Kind, gen_metas: &mut Vec<Option<Ty>>) -> Option<Ty> {
        match k {
            kinds::Kind::Con(c) => Some(Ty::Con(c.clone())),
            kinds::Kind::App(f, a) => {
                Some(Ty::app(self.kind_to_ty(f, gen_metas)?, self.kind_to_ty(a, gen_metas)?))
            }
            kinds::Kind::Gen(i) => {
                let i = *i as usize;
                if gen_metas.len() <= i {
                    gen_metas.resize(i + 1, None);
                }
                if gen_metas[i].is_none() {
                    gen_metas[i] = Some(self.metas.fresh(self.level));
                }
                gen_metas[i].clone()
            }
            _ => None,
        }
    }

    /// Preserves a refined skolem's applied data-kind annotation on its GADT refinement
    /// (e.g. `m :: Method ServerToClient Notification` refined to `Method_CustomMethod s`
    /// keeps `(Method_CustomMethod s :: Method ServerToClient Notification)` so kind-indexed
    /// type families and GADT constructors see the concrete direction/kind), and refines
    /// kind-index skolems when a skolem is bound to a promoted constructor whose kind fixes
    /// them (e.g. `m :: Method f t` refined to `'Method_TextDocumentImplementation` refines
    /// `f ~ 'ClientToServer`, `t ~ 'Request`).
    pub(super) fn attach_skol_kind_sigs(&mut self) -> TR<()> {
        if self.skol_kind_tys.is_empty() || self.metas.skol_binds.is_empty() {
            return Ok(());
        }
        for _ in 0..4 {
            let before = self.metas.skol_binds.len();
            let pairs: Vec<(u32, Ty)> =
                self.metas.skol_binds.iter().map(|(&id, rhs)| (id, rhs.clone())).collect();
            for (id, rhs) in pairs {
                let Some(existing_k) = self.skol_kind_tys.get(&id).cloned() else {
                    continue;
                };
                let mut rhs_kinds = Vec::new();
                if let Some((_, k)) = rhs.as_kind_sig() {
                    rhs_kinds.push(k.clone());
                }
                if let Some(k) = self.infer_promoted_kind_ty(&rhs) {
                    rhs_kinds.push(k);
                }
                if rhs_kinds.is_empty() {
                    continue;
                }
                let mut cur_k = existing_k;
                for rhs_k in rhs_kinds {
                    let existing_n = self.normalize(&self.metas.zonk(&cur_k));
                    let rhs_n = self.normalize(&self.metas.zonk(&rhs_k));
                    if let Err(err) = self.metas.unify_refine(&rhs_n, &existing_n) {
                        return Err(self.format_unify_error(&rhs_n, &existing_n, err));
                    }
                    cur_k = self.metas.zonk(&existing_n);
                }
                let tag = self.ty_to_kind_tag(&cur_k);
                self.skol_kinds.insert(id, tag);
                self.skol_kind_tys.insert(id, cur_k);
            }
            if self.metas.skol_binds.len() == before {
                break;
            }
        }
        for (&id, rhs) in self.metas.skol_binds.iter_mut() {
            if rhs.as_kind_sig().is_none() {
                if let Some(k_ty) = self.skol_kind_tys.get(&id) {
                    *rhs = Ty::kind_sig(rhs.clone(), k_ty.clone());
                }
            }
        }
        Ok(())
    }

    /// Records kind tags and kind types for any freshly skolemised `(sk :: k)` wrappers
    /// carried from a nested `forall (a :: K ...).` type into `skol_kinds` and `skol_kind_tys`.
    pub(super) fn record_skol_kind_sigs(&mut self, t: &Ty, recorded: &mut Vec<u32>) {
        if let Some((inner, k)) = t.as_kind_sig() {
            if let Ty::Skol(id, _) = inner {
                if !self.skol_kinds.contains_key(id) {
                    let k_z = self.metas.zonk(k);
                    self.skol_kinds.insert(*id, self.ty_to_kind_tag(&k_z));
                    self.skol_kind_tys.insert(*id, k_z);
                    recorded.push(*id);
                }
            }
            self.record_skol_kind_sigs(inner, recorded);
            self.record_skol_kind_sigs(k, recorded);
            return;
        }
        match t {
            Ty::App(f, a) => {
                self.record_skol_kind_sigs(f, recorded);
                self.record_skol_kind_sigs(a, recorded);
            }
            Ty::Qual(ps, b) | Ty::Forall(_, ps, b) => {
                for p in ps {
                    for a in &p.args {
                        self.record_skol_kind_sigs(a, recorded);
                    }
                }
                self.record_skol_kind_sigs(b, recorded);
            }
            Ty::ForallVis(_, b) => self.record_skol_kind_sigs(b, recorded),
            _ => {}
        }
    }

    /// Application forms come from givens. Keep those of the enclosing scope,
    /// including when checking the inner scope reports an error.
    fn with_application_scope<T>(&mut self, body: impl FnOnce(&mut Self) -> TR<T>) -> TR<T> {
        let apps = self.skol_apps.clone();
        let result = body(self);
        self.skol_apps = apps;
        result
    }

    pub fn alt_begin(&mut self) -> AltMark {
        let prev_in_pat_bind = self.in_pat_bind;
        self.in_pat_bind = false;
        let subst_log_mark = self.metas.subst_log.len();
        self.metas.subst_log_depth += 1;
        AltMark {
            givens: self.givens.len(),
            skol: self.metas.skol_binds.clone(),
            apps: self.skol_apps.clone(),
            skol_kinds: self.skol_kinds.clone(),
            skol_kind_tys: self.skol_kind_tys.clone(),
            outer: std::mem::take(&mut self.wanted),
            scoped: self.scoped.len(),
            visible_ty_binders: self.visible_ty_binders.len(),
            known_cons: self.known_cons.len(),
            existentials: self.existential_skols.len(),
            meta_mark: self.metas.subst.len(),
            subst_log_mark,
            prev_in_pat_bind,
        }
    }

    /// Ends an alternative. Constraints raised in it are solved while its givens are still
    /// in scope; the rest float outwards.
    pub fn alt_end(&mut self, mark: AltMark, body: crate::core::matcher::CBody) -> TR<crate::core::matcher::CBody> {
        let binds = self.alt_end_binds(mark)?;
        Ok(if binds.is_empty() { body } else { crate::core::matcher::CBody::Where(binds, Box::new(body)) })
    }

    /// Ends an alternative whose patterns are `pats`: as `alt_end`, and the expressions inside
    /// the patterns also get the evidence bindings they refer to (see `wrap_cpat_needed_binds`).
    pub fn alt_end_pats(
        &mut self, mark: AltMark, pats: &mut [crate::core::matcher::CPat], body: crate::core::matcher::CBody,
    ) -> TR<crate::core::matcher::CBody> {
        let binds = self.alt_end_binds(mark)?;
        if binds.is_empty() {
            return Ok(body);
        }
        for p in pats {
            expr::wrap_cpat_needed_binds(p, &binds);
        }
        Ok(crate::core::matcher::CBody::Where(binds, Box::new(body)))
    }

    /// Ends a scope that introduced nothing: its constraints rejoin the enclosing ones, and type
    /// variables its pattern signatures bound stay in scope (a pattern guard's, for the body).
    pub fn alt_merge(&mut self, mark: AltMark) {
        let inner = std::mem::replace(&mut self.wanted, mark.outer);
        self.wanted.extend(inner);
        self.in_pat_bind = mark.prev_in_pat_bind;
        self.metas.subst_log_depth = self.metas.subst_log_depth.saturating_sub(1);
        if self.metas.subst_log_depth == 0 {
            self.metas.subst_log.clear();
        }
    }

    /// Restores the state saved at `mark` when exiting an alternative early on error.
    pub(super) fn alt_abort(&mut self, mark: AltMark) {
        self.wanted = mark.outer;
        self.givens.truncate(mark.givens);
        self.metas.skol_binds = mark.skol;
        self.skol_apps = mark.apps;
        self.skol_kinds = mark.skol_kinds;
        self.skol_kind_tys = mark.skol_kind_tys;
        self.scoped.truncate(mark.scoped);
        self.visible_ty_binders.truncate(mark.visible_ty_binders);
        self.known_cons.truncate(mark.known_cons);
        self.existential_skols.truncate(mark.existentials);
        self.in_pat_bind = mark.prev_in_pat_bind;
        self.metas.subst_log_depth = self.metas.subst_log_depth.saturating_sub(1);
        if self.metas.subst_log_depth == 0 {
            self.metas.subst_log.clear();
        }
    }

    /// Refines skolem kinds when a GADT constructor result carries an applied data-kind
    /// annotation (e.g. `IsClientNot :: ClientNotOrReq (m :: Method ClientToServer Notification)`
    /// matched against `ClientNotOrReq m`, or `SML :: SMethod ('ML :: Method 'L)` matched
    /// against `SMethod m`).
    pub(super) fn refine_gadt_skol_kinds(&mut self, pat: &Ty, scrut: &Ty, changed: &mut bool) -> TR<()> {
        let pat_p = self.metas.prune(pat);
        let scrut_m = self.metas.prune_metas(scrut);
        if let Some((_, k_ty)) = pat_p.as_kind_sig() {
            let k_pat = self.normalize(&self.metas.zonk(k_ty));
            let inner_scrut = self.metas.prune_metas(scrut_m.strip_kind_sig());
            if let Ty::Skol(id, _) = inner_scrut {
                let mut check_ids = vec![id];
                let mut cur_id = id;
                for _ in 0..8 {
                    match self.metas.skol_binds.get(&cur_id) {
                        Some(next) => match next.strip_kind_sig() {
                            Ty::Skol(next_id, _) if !check_ids.contains(next_id) => {
                                check_ids.push(*next_id);
                                cur_id = *next_id;
                            }
                            _ => break,
                        },
                        None => break,
                    }
                }
                for cid in &check_ids {
                    if let Some(existing_k) = self.skol_kind_tys.get(cid).cloned() {
                        let k_existing = self.normalize(&self.metas.zonk(&existing_k));
                        let k_pat_cur = self.normalize(&self.metas.zonk(&k_pat));
                        if let Err(err) = self.metas.unify_refine(&k_pat_cur, &k_existing) {
                            return Err(self.format_unify_error(&k_pat_cur, &k_existing, err));
                        }
                    }
                }
                let k_final = self.metas.zonk(&k_pat);
                let tag = self.ty_to_kind_tag(&k_final);
                if self.skol_kinds.get(&id).map(String::as_str) != Some(tag.as_str()) {
                    *changed = true;
                }
                self.skol_kinds.insert(id, tag);
                self.skol_kind_tys.insert(id, k_final);
                return Ok(());
            }
            let scrut_p = self.metas.prune(&inner_scrut);
            if let Some(scrut_k) = scrut_p
                .as_kind_sig()
                .map(|(_, k)| k.clone())
                .or_else(|| self.infer_promoted_kind_ty(&scrut_p))
            {
                let k_scrut = self.normalize(&self.metas.zonk(&scrut_k));
                if let Err(err) = self.metas.unify_refine(&k_pat, &k_scrut) {
                    return Err(self.format_unify_error(&k_pat, &k_scrut, err));
                }
            }
            return Ok(());
        }
        let scrut_p = self.metas.prune(&scrut_m);
        if let (Ty::App(pf, pa), Ty::App(sf, sa)) = (pat_p.strip_kind_sig(), scrut_p.strip_kind_sig()) {
            self.refine_gadt_skol_kinds(pf, sf, changed)?;
            self.refine_gadt_skol_kinds(pa, sa, changed)?;
        }
        Ok(())
    }

    /// Whether the scope begun at `mark` has introduced givens, refinements, or existential
    /// rigid variables so far.
    pub fn alt_introduced(&self, mark: &AltMark) -> bool {
        self.givens.len() > mark.givens
            || self.metas.skol_binds.len() != mark.skol.len()
            || self.skol_apps != mark.apps
            || self.skol_kinds != mark.skol_kinds
            || self.skol_kind_tys != mark.skol_kind_tys
            || self.existential_skols.len() > mark.existentials
    }

    /// Collects currently-unbound unification variables appearing in the inferred types of
    /// enclosing unsigned generalized bindings.
    pub(super) fn collect_unbound_unsigned_metas(&self) -> Vec<u32> {
        if self.unsigned_bind_tys.is_empty() {
            return Vec::new();
        }
        let mut out = Vec::new();
        for ty in &self.unsigned_bind_tys {
            self.metas.free_metas(ty, &mut out);
        }
        out.sort_unstable();
        out.dedup();
        out.retain(|&m| matches!(self.metas.prune(&Ty::Meta(m)), Ty::Meta(k) if k == m));
        out
    }

    /// Enforces OutsideIn(X) untouchability for GADT equality refinements: if the current
    /// branch introduced a non-trivial local GADT equality on an outer/scrutinee skolem, none of
    /// the enclosing unsigned binding's previously-unbound signature metas (`pre_rhs_metas`) may
    /// be constrained inside the branch.
    pub(super) fn check_gadt_untouchable(
        &self,
        mark: &AltMark,
        pre_rhs_metas: &[u32],
        loc: Loc,
    ) -> TR<()> {
        if pre_rhs_metas.is_empty() {
            return Ok(());
        }
        let local_ex_ids: Vec<u32> = self.existential_skols[mark.existentials..]
            .iter()
            .map(|(id, _, _)| *id)
            .collect();
        let introduced_skol_eq = self.metas.skol_binds.iter().any(|(sk_id, rhs)| {
            !mark.skol.contains_key(sk_id)
                && !local_ex_ids.contains(sk_id)
                && !matches!(rhs.strip_kind_sig(), Ty::Skol(id, _) if id == sk_id)
        });
        let introduced_given_eq = self.givens[mark.givens..].iter().any(|g| {
            let c = types::unqualify(&g.pred.class);
            (c == "~" || c == "~~")
                && g.pred.args.len() >= 2
                && {
                    let n = g.pred.args.len();
                    let l = self.metas.prune(&g.pred.args[n - 2]);
                    let r = self.metas.prune(&g.pred.args[n - 1]);
                    l.strip_kind_sig() != r.strip_kind_sig()
                }
        });
        if !introduced_skol_eq && !introduced_given_eq {
            return Ok(());
        }
        for &m in pre_rhs_metas {
            let pruned = self.metas.prune(&Ty::Meta(m));
            let constrained = match pruned {
                Ty::Meta(k) if k == m => false,
                // Aliasing to a fresh inner unbound meta (e.g. `undefined :: a`) does not constrain `m`.
                Ty::Meta(k) if (k as usize) >= mark.meta_mark => false,
                _ => true,
            };
            if constrained {
                let actual = self.show(&pruned);
                return Err(TcError {
                    loc,
                    msg: format!(
                        "Could not deduce expected type from GADT pattern match (actual type ‘{actual}’)\n  Untouchable type variable cannot be unified under a GADT equality refinement\n  (Add a type signature for the enclosing binding)"
                    ),
                });
            }
        }
        Ok(())
    }

    /// Ends an alternative, answering the evidence bindings of the constraints solved in it (to
    /// be placed where its givens are bound).
    pub fn alt_end_binds(&mut self, mark: AltMark) -> TR<Vec<(String, Core)>> {
        let introduced = self.alt_introduced(&mark);
        let inner = std::mem::replace(&mut self.wanted, mark.outer);
        let mut result = if introduced {
            // Wanteds that wait for a given whose constraint is not known yet become implications.
            let under: Vec<(Pred, Core)> = self.givens[mark.givens..].iter().map(|g| (g.pred.clone(), g.ev.clone())).collect();
            let deferred_wanted_start = self.wanted.len();
            let (inner, deferred) = self.defer_under(inner, &under, true);
            self.solve(inner).and_then(|(mut binds, mut residual)| {
                binds.extend(deferred);
                if (!residual.is_empty() || self.wanted.len() > deferred_wanted_start) && !self.coercions.is_empty() {
                    let mut metas = Vec::new();
                    for w in residual.iter().chain(&self.wanted[deferred_wanted_start..]) {
                        let p = self.defaulting_view(&w.pred);
                        for a in &p.args {
                            self.metas.free_metas(a, &mut metas);
                        }
                    }
                    metas.sort_unstable();
                    metas.dedup();
                    let local_ex_ids: Vec<u32> = self.existential_skols[mark.existentials..]
                        .iter()
                        .map(|(id, _, _)| *id)
                        .collect();
                    let mut progress_nom = false;
                    for &m in &metas {
                        if matches!(self.metas.prune(&Ty::Meta(m)), Ty::Meta(x) if x == m) {
                            if let Some(t) = self.coercible_partner_nominal(m) {
                                let escapes = !local_ex_ids.is_empty()
                                    && (m as usize) < mark.meta_mark
                                    && types::Metas::find_skol_in_raw(
                                        &self.metas.zonk_local_skols(&t, &local_ex_ids),
                                        &local_ex_ids,
                                    )
                                    .is_some();
                                if !escapes {
                                    self.metas.set_subst(m, Some(t));
                                    progress_nom = true;
                                }
                            }
                        }
                    }
                    if progress_nom && !residual.is_empty() {
                        let (more, rest) = self.solve(residual)?;
                        binds.extend(more);
                        residual = rest;
                    }
                    let mut progress = false;
                    for m in metas {
                        if matches!(self.metas.prune(&Ty::Meta(m)), Ty::Meta(x) if x == m) {
                            if let Some(t) = self.coercible_partner(m) {
                                let escapes = !local_ex_ids.is_empty()
                                    && (m as usize) < mark.meta_mark
                                    && types::Metas::find_skol_in_raw(
                                        &self.metas.zonk_local_skols(&t, &local_ex_ids),
                                        &local_ex_ids,
                                    )
                                    .is_some();
                                if !escapes {
                                    self.metas.set_subst(m, Some(t));
                                    progress = true;
                                }
                            }
                        }
                    }
                    if progress && !residual.is_empty() {
                        let (more, rest) = self.solve(residual)?;
                        binds.extend(more);
                        residual = rest;
                    }
                }
                self.wanted.extend(residual);
                Ok(binds)
            })
        } else {
            self.wanted.extend(inner);
            Ok(Vec::new())
        };

        // Existential skolem escape check: verify that no existential rigid variable introduced
        // in this alternative escaped into any meta-variable created outside this alternative.
        // Run while local `skol_binds` are still active so GADT equalities (e.g. `a ~ Int`) that
        // eliminate a local existential are resolved and written back before `skol_binds` is popped.
        if result.is_ok() && self.existential_skols.len() > mark.existentials {
            let local_skols = self.existential_skols[mark.existentials..].to_vec();
            let local_ids: Vec<u32> = local_skols.iter().map(|(id, _, _)| *id).collect();
            let mut written: Vec<u32> = self.metas.subst_log[mark.subst_log_mark..]
                .iter()
                .copied()
                .filter(|&m| (m as usize) < mark.meta_mark)
                .collect();
            written.sort_unstable();
            written.dedup();
            for m in written {
                if self.flex_kinds.contains(&m) || self.metas.subst[m as usize].is_none() {
                    continue;
                }
                let mut z = self.metas.zonk_local_skols(&Ty::Meta(m), &local_ids);
                if types::Metas::find_skol_in_raw(&z, &local_ids).is_some() && self.mentions_family(&z) {
                    let z_norm = self.normalize(&z);
                    if types::Metas::find_skol_in_raw(&z_norm, &local_ids).is_none() {
                        z = z_norm;
                    }
                }
                if let Some(sk_id) = types::Metas::find_skol_in_raw(&z, &local_ids) {
                    let (_, name, sk_loc) = local_skols
                        .iter()
                        .find(|(id, _, _)| *id == sk_id)
                        .cloned()
                        .unwrap();
                    let actual = self.show(&z);
                    result = Err(TcError {
                        loc: self.loc,
                        msg: format!(
                            "Couldn't match expected type with actual type ‘{actual}’\n  because type variable ‘{name}’ would escape its scope\n  ‘{name}’ is a rigid type variable bound by a pattern at {}:{}",
                            sk_loc.line, sk_loc.col,
                        ),
                    });
                    break;
                }
                if self.metas.find_skol_in_metas_only(&Ty::Meta(m), &local_ids).is_some() {
                    self.metas.set_subst(m, Some(z));
                }
            }
        }

        self.givens.truncate(mark.givens);
        self.metas.skol_binds = mark.skol;
        self.skol_apps = mark.apps;
        self.skol_kinds = mark.skol_kinds;
        self.skol_kind_tys = mark.skol_kind_tys;
        // Type variables that a pattern signature bound are in scope in its alternative only.
        self.scoped.truncate(mark.scoped);
        self.visible_ty_binders.truncate(mark.visible_ty_binders);
        self.known_cons.truncate(mark.known_cons);
        self.existential_skols.truncate(mark.existentials);
        self.in_pat_bind = mark.prev_in_pat_bind;
        self.metas.subst_log_depth = self.metas.subst_log_depth.saturating_sub(1);
        if self.metas.subst_log_depth == 0 {
            self.metas.subst_log.clear();
        }
        result
    }
}

/// Counts the arrows of a function type (not counting the result).
pub fn count_args(t: &Ty) -> usize {
    let mut n = 0;
    let mut cur = t;
    while let Some((_, r)) = cur.as_fun() {
        n += 1;
        cur = r;
    }
    n
}

/// Helper to build an alternative selecting one field of a dictionary.
pub fn select_field(dict: Core, dict_con: &str, nfields: usize, index: usize, fresh: &mut dyn FnMut() -> String) -> Core {
    let vars: Vec<String> = (0..nfields).map(|_| fresh()).collect();
    let chosen = Core::Var(vars[index].clone());
    Core::Case(
        Box::new(dict),
        fresh(),
        vec![Alt::Con(dict_con.to_string(), vars, chosen)],
    )
}

#[cfg(test)]
mod application_scope_tests {
    use super::*;

    fn app(phase: &str) -> (String, Ty) {
        ("b".into(), Ty::app(Ty::con("Body"), Ty::con(phase)))
    }

    #[test]
    fn application_scopes_restore_outer_entries_after_nested_success_and_error() {
        let mut tc = Checker::new();
        tc.skol_apps.insert(1, app("outer"));
        let initial = tc.skol_apps.clone();
        tc.with_application_scope(|tc| {
            tc.skol_apps.insert(1, app("middle"));
            let middle = tc.skol_apps.clone();
            let result: TR<()> = tc.with_application_scope(|tc| {
                tc.skol_apps.insert(1, app("inner"));
                tc.skol_apps.insert(2, app("new"));
                tc.err("inner failure")
            });
            assert!(result.is_err());
            assert_eq!(tc.skol_apps, middle);
            Ok(())
        }).unwrap();
        assert_eq!(tc.skol_apps, initial);
    }

    #[test]
    fn alternative_restores_replaced_application_and_refinements_after_solver_error() {
        let mut tc = Checker::new();
        tc.skol_apps.insert(1, app("outer"));
        let initial = tc.skol_apps.clone();
        let mark = tc.alt_begin();
        tc.skol_apps.insert(1, app("inner"));
        assert!(tc.alt_introduced(&mark));
        tc.metas.skol_binds.insert(7, Ty::con("Refined"));
        tc.givens.push(Given { pred: Pred { class: "C".into(), args: Vec::new() }, ev: Core::Var("d".into()) });
        tc.wanted.push(Wanted {
            pred: Pred { class: solve::EQ_CLASS.into(), args: vec![Ty::con("A"), Ty::con("B")] },
            ev: "bad".into(), loc: Loc { line: 1, col: 1 }, origin: WantedOrigin::Other,
        });
        assert!(tc.alt_end_binds(mark).is_err());
        assert_eq!(tc.skol_apps, initial);
        assert!(tc.metas.skol_binds.is_empty());
        assert!(tc.givens.is_empty());
    }

    #[test]
    fn recovery_scope_restores_skol_kind_tys_on_error() {
        let mut tc = Checker::new();
        tc.skol_kind_tys.insert(1, Ty::con("OuterKind"));
        let initial = tc.skol_kind_tys.clone();
        let res: TR<()> = tc.with_recovery_scope(|tc| {
            tc.skol_kind_tys.insert(1, Ty::con("InnerKind"));
            tc.skol_kind_tys.insert(2, Ty::con("FreshKind"));
            tc.err("boom")
        });
        assert!(res.is_err());
        assert_eq!(tc.skol_kind_tys, initial);
    }
}

#[cfg(test)]
mod kind_soundness_tests {
    use super::*;
    use std::collections::BTreeMap;

    fn check_source_with_warnings(
        pragmas: &str,
        body: &str,
    ) -> Result<(Vec<TopBind>, Vec<(Loc, String, crate::diagnostic::Warning)>), Vec<TcError>> {
        let full = format!("{{-# LANGUAGE NoImplicitPrelude, {pragmas} #-}}\nmodule Test where\n{body}\n");
        let (parsed, exts) = crate::syntax::parse_module_source(&full, &[]).expect("parse failed");
        let ifaces = BTreeMap::new();
        let (renamed, _iface) = crate::rename::rename_module(parsed, &ifaces, &exts, false).expect("rename failed");
        let mut tc = Checker::new();
        tc.scoped_type_variables = exts.is_on("ScopedTypeVariables");
        let binds = tc.check_module(&renamed).map_err(|es| es.0)?;
        Ok((binds, tc.warnings))
    }

    fn check_source(pragmas: &str, body: &str) -> Result<Vec<TopBind>, Vec<TcError>> {
        check_source_with_warnings(pragmas, body).map(|(b, _)| b)
    }

    #[test]
    fn rejects_escaped_kind_only_sig_var_after_gadt_branch() {
        for var in ["d", "k"] {
            let body = format!(
                r#"
data Dir = L | R
data Method ({var} :: Dir) = ML | MR
data EqDir (a :: Dir) (b :: Dir) where
  ReflDir :: EqDir a a
type SMethod :: forall ({var} :: Dir). Method {var} -> *
data SMethod m where
  SML :: SMethod ('ML :: Method 'L)
  SMR :: SMethod ('MR :: Method 'R)

forgeLR :: forall ({var} :: Dir) (m :: Method {var}). SMethod m -> EqDir 'L 'R
forgeLR sm =
  let eqL = (case sm of SML -> ReflDir) :: EqDir 'L {var}
  in eqL
"#
            );
            let errs = check_source(
                "DataKinds, GADTs, KindSignatures, PolyKinds, ScopedTypeVariables, StandaloneKindSignatures, StarIsType",
                &body,
            )
            .expect_err(&format!("expected forgeLR with kind variable `{var}` to be rejected"));
            let rendered: String = errs.iter().map(|e| e.msg.as_str()).collect::<Vec<_>>().join("\n");
            assert!(
                rendered.contains("Couldn't match type") && rendered.contains(&format!("‘{var}’")),
                "expected rigid skolem mismatch on `{var}`, got:\n{rendered}"
            );
        }
    }

    #[test]
    fn rejects_kind_named_value_level_sig_vars() {
        let bad1 = r#"
data I = MkI
data Proxy (a :: k) = Proxy
bad :: forall k (x :: Proxy k). k -> I -> k
bad _ n = n
"#;
        let errs1 = check_source(
            "AllowAmbiguousTypes, DataKinds, KindSignatures, PolyKinds, ScopedTypeVariables",
            bad1,
        )
        .expect_err("expected `bad :: forall k (x :: Proxy k). k -> I -> k` to be rejected");
        assert!(
            errs1.iter().any(|e| e.msg.contains("Couldn't match expected type ‘k’")),
            "expected rigid mismatch on `k`, got: {errs1:?}"
        );

        let bad2 = r#"
data B = T | F
data Proxy (a :: k) = Proxy
bad2 :: forall k (x :: Proxy k). k -> k
bad2 _ = T
"#;
        let errs2 = check_source(
            "AllowAmbiguousTypes, DataKinds, KindSignatures, PolyKinds, ScopedTypeVariables",
            bad2,
        )
        .expect_err("expected `bad2 :: forall k (x :: Proxy k). k -> k` to be rejected");
        assert!(
            errs2.iter().any(|e| e.msg.contains("Couldn't match expected type ‘k’")),
            "expected rigid mismatch on `k`, got: {errs2:?}"
        );
    }

    #[test]
    fn rejects_gadt_kind_index_mismatch_both_sig_and_promoted() {
        // Explicit kind signature mismatch (`refine_gadt_skol_kinds`).
        let sig_mismatch = r#"
data Dir = L | R
data Method (d :: Dir) = ML | MR
data U = U
type SMethod :: forall (d :: Dir). Method d -> *
data SMethod m where
  SML :: SMethod ('ML :: Method 'L)
  SMR :: SMethod ('MR :: Method 'R)

impossible :: forall (m :: Method 'R). SMethod m -> U
impossible SML = U
impossible SMR = U
"#;
        let res1 = check_source_with_warnings(
            "DataKinds, GADTs, KindSignatures, PolyKinds, ScopedTypeVariables, StandaloneKindSignatures, StarIsType",
            sig_mismatch,
        );
        let msgs1: Vec<String> = match res1 {
            Err(errs) => errs.into_iter().map(|e| e.msg).collect(),
            Ok((_, warns)) => warns
                .into_iter()
                .filter(|(_, _, w)| *w == crate::diagnostic::Warning::InaccessibleCode)
                .map(|(_, m, _)| m)
                .collect(),
        };
        assert!(
            msgs1.iter().any(|m| m.contains("Couldn't match type") && m.contains("'L") && m.contains("'R")),
            "expected `'L` vs `'R` inaccessible-code/type diagnostic, got: {msgs1:?}"
        );

        // Promoted GADT constructor kind mismatch (`attach_skol_kind_sigs`).
        let promoted_mismatch = r#"
data Dir = L | R
data Method2 (d :: Dir) where
  M2L :: Method2 'L
  M2R :: Method2 'R
data U = U
type SMethod2 :: forall (d :: Dir). Method2 d -> *
data SMethod2 m where
  SM2L :: SMethod2 'M2L
  SM2R :: SMethod2 'M2R

impossible2 :: forall (m :: Method2 'R). SMethod2 m -> U
impossible2 SM2L = U
impossible2 SM2R = U
"#;
        let res2 = check_source_with_warnings(
            "DataKinds, GADTs, KindSignatures, PolyKinds, ScopedTypeVariables, StandaloneKindSignatures, StarIsType",
            promoted_mismatch,
        );
        let msgs2: Vec<String> = match res2 {
            Err(errs) => errs.into_iter().map(|e| e.msg).collect(),
            Ok((_, warns)) => warns
                .into_iter()
                .filter(|(_, _, w)| *w == crate::diagnostic::Warning::InaccessibleCode)
                .map(|(_, m, _)| m)
                .collect(),
        };
        assert!(
            msgs2.iter().any(|m| m.contains("Couldn't match type") && m.contains("'L") && m.contains("'R")),
            "expected `'L` vs `'R` inaccessible-code/type diagnostic, got: {msgs2:?}"
        );
    }

    #[test]
    fn accepts_positive_kind_only_gadt_refinement_with_scoped_annotations() {
        let positive = r#"
data Dir = L | R
data Method (d :: Dir) = ML | MR
data Method2 (d :: Dir) where
  M2L :: Method2 'L
  M2R :: Method2 'R
data SDir (d :: Dir) where
  SL :: SDir 'L
  SR :: SDir 'R
type SMethod :: forall (d :: Dir). Method d -> *
data SMethod m where
  SML :: SMethod ('ML :: Method 'L)
  SMR :: SMethod ('MR :: Method 'R)
type SMethod2 :: forall (d :: Dir). Method2 d -> *
data SMethod2 m where
  SM2L :: SMethod2 'M2L
  SM2R :: SMethod2 'M2R

useScoped1 :: forall (d :: Dir) (m :: Method d). SMethod m -> Dir
useScoped1 sm = case sm of
  SML -> case (SL :: SDir d) of SL -> L
  SMR -> case (SR :: SDir d) of SR -> R

useScoped2 :: forall (d :: Dir) (m :: Method2 d). SMethod2 m -> Dir
useScoped2 sm = case sm of
  SM2L -> case (SL :: SDir d) of SL -> L
  SM2R -> case (SR :: SDir d) of SR -> R
"#;
        let res = check_source(
            "DataKinds, GADTs, KindSignatures, PolyKinds, ScopedTypeVariables, StandaloneKindSignatures, StarIsType",
            positive,
        );
        assert!(res.is_ok(), "expected positive GADT kind-index refinement to pass, got: {res:?}");
    }

    #[test]
    fn rejects_pattern_guard_skol_kind_tys_leak() {
        let exploit = r#"
data Dir = L | R
data Method (d :: Dir) = ML | MR
data EqDir (a :: Dir) (b :: Dir) where
  ReflDir :: EqDir a a
data U = U
data B = BTrue | BFalse

type family OpenF (d :: Dir) :: Dir where
  OpenF 'L = 'L
  OpenF 'R = 'R

type SMethodO :: forall (d :: Dir). Method d -> *
data SMethodO m where
  IsOpen :: forall (d :: Dir) (m :: Method (OpenF d)). SMethodO m
  SMLO   :: SMethodO ('ML :: Method 'L)

exploit :: forall (d1 :: Dir) (m :: Method (OpenF d1)).
           B -> SMethodO m -> SMethodO m -> EqDir d1 'R -> U
exploit b sm1 sm2 eq
  | IsOpen <- sm1, BFalse <- b = U
  | ReflDir <- eq, SMLO <- sm2 = U
"#;
        let res = check_source_with_warnings(
            "DataKinds, GADTs, KindSignatures, PatternGuards, PolyKinds, ScopedTypeVariables, StandaloneKindSignatures, StarIsType, TypeFamilies",
            exploit,
        );
        let msgs: Vec<String> = match res {
            Err(errs) => errs.into_iter().map(|e| e.msg).collect(),
            Ok((_, warns)) => warns
                .into_iter()
                .filter(|(_, _, w)| *w == crate::diagnostic::Warning::InaccessibleCode)
                .map(|(_, m, _)| m)
                .collect(),
        };
        assert!(
            msgs.iter().any(|m| m.contains("Couldn't match type") && m.contains("'L") && m.contains("'R")),
            "expected `'L` vs `'R` inaccessible-code/type diagnostic, got: {msgs:?}"
        );
    }

    #[test]
    fn rolls_back_partial_given_eq_skol_kind_tys_refinement() {
        let given_rollback = r#"
data Dir = L | R
data Method2 (d :: Dir) where
  M2L :: Method2 'L
  M2R :: Method2 'R
data U = U
type SMethod2 :: forall (d :: Dir). Method2 d -> *
data SMethod2 m where
  SM2L :: SMethod2 'M2L
  SM2R :: SMethod2 'M2R
data Pair (a :: k1) (b :: k2) = Pair

testGiven :: forall (d :: Dir) (m1 :: Method2 d) (m2 :: Method2 'R).
             (Pair m1 m2 ~ Pair 'M2L 'M2L) => SMethod2 m1 -> U
testGiven SM2R = U
testGiven SM2L = U
"#;
        let res = check_source(
            "DataKinds, GADTs, KindSignatures, PolyKinds, ScopedTypeVariables, StandaloneKindSignatures, StarIsType, TypeOperators",
            given_rollback,
        );
        assert!(
            res.is_ok(),
            "expected partial refine_given_eq failure to roll back skol_kind_tys cleanly, got: {res:?}"
        );
    }

    #[test]
    fn transitive_family_eq_givens_in_local_dict() {
        let src = r#"
data Proxy a = Proxy
data Dict c where
  Dict :: c => Dict c

(\\) :: (c => r) -> Dict c -> r
r \\ Dict = r

type family Ext l t r
type family MapF (f :: * -> *) r
type family Lookup r l

data Rec r = Rec
data Box a = Box a

extMapDict :: Proxy l -> Proxy f -> Proxy t -> Proxy r -> Dict (Ext l (f t) (MapF f r) ~ MapF f (Ext l t r))
extMapDict _ _ _ _ = extMapDict Proxy Proxy Proxy Proxy

extLookupDict :: Proxy l -> Proxy a -> Proxy r -> Dict (Lookup (Ext l a r) l ~ a)
extLookupDict _ _ _ = extLookupDict Proxy Proxy Proxy

mkRec :: Proxy l -> a -> Rec r -> Rec (Ext l a r)
mkRec _ _ _ = Rec

getField :: Rec r -> Proxy l -> Lookup r l
getField _ _ = getField Rec Proxy

fmapRec :: forall l f t r. Proxy l -> f t -> Rec (MapF f r) -> Box (Lookup (MapF f (Ext l t r)) l)
fmapRec l ft mr =
  (Box (getField (mkRec l ft mr) l)
    \\ extLookupDict l (Proxy :: Proxy (f t)) (Proxy :: Proxy (MapF f r)))
    \\ extMapDict l (Proxy :: Proxy f) (Proxy :: Proxy t) (Proxy :: Proxy r)
"#;
        let res = check_source(
            "ConstraintKinds, FlexibleContexts, GADTs, KindSignatures, PolyKinds, RankNTypes, ScopedTypeVariables, StarIsType, TypeFamilies, TypeOperators",
            src,
        );
        assert!(
            res.is_ok(),
            "expected transitive family eq givens under local Dict to pass, got: {res:?}"
        );
    }

    #[test]
    fn given_fd_improvement_precedes_polymorphic_instance() {
        let src = r#"
data Proxy a = Proxy
data Rec r = Rec
data Var v = Var

type family Lookup r l

class HasType l t r | l r -> t where
  getField :: Rec r -> Proxy l -> t

class AppliesTo r f x | r x -> f, f r -> x where
  applyTo :: f -> x -> r

instance AppliesTo r (x -> r) x where
  applyTo f x = f x

data Pair a b = Pair a b

doUncons :: forall l f t phi rho x.
            (AppliesTo x f t, HasType l f phi, HasType l t rho, Lookup phi l ~ f, Lookup rho l ~ t)
         => Proxy l -> Rec phi -> (Lookup rho l) -> Pair (Lookup phi l) x
doUncons l r v = Pair (getField r l) (applyTo (getField r l) v)
"#;
        let res = check_source(
            "FlexibleContexts, FlexibleInstances, FunctionalDependencies, MultiParamTypeClasses, PolyKinds, ScopedTypeVariables, TypeFamilies, TypeOperators, UndecidableInstances",
            src,
        );
        assert!(
            res.is_ok(),
            "expected given FD improvement to take precedence over polymorphic instance, got: {res:?}"
        );
    }

    #[test]
    fn assoc_type_instances_disjoint_by_var_kind() {
        let src = r#"
data Sym = S
data (a :: k) :> (b :: *) = Path
data A = A
data B = B

class HasLink endpoint where
  type MkLink endpoint a

instance HasLink ((s :: Sym) :> sub) where
  type MkLink (s :> sub) a = A

instance HasLink ((arr :: k1 -> k2) :> sub) where
  type MkLink (arr :> sub) a = B

data Fix (f :: * -> *) = Fix (f (Fix f))
data TypeF t = TypeF t
type MyType = Fix TypeF
data UType = UType

class Trav (f :: * -> *) where
  trav :: f a -> f a

class WithU (t :: *) where
  type U t :: *

instance WithU MyType where
  type U MyType = UType

instance (WithU t, Trav f) => WithU (f t) where
  type U (f t) = f (U t)
"#;
        let res = check_source(
            "DataKinds, FlexibleInstances, KindSignatures, PolyKinds, StarIsType, TypeFamilies, TypeOperators",
            src,
        );
        assert!(
            res.is_ok(),
            "expected associated type instances with disjoint variable kinds not to conflict, got: {res:?}"
        );
    }

    #[test]
    fn rank2_forall_applied_data_kind_reduces_closed_family() {
        let src = r#"
data Dir = Client | Server
data Kind = Req | Notif
data Method (d :: Dir) (k :: Kind) = M
data ReqMsg (m :: Method d 'Req) = ReqMsg
data NotifMsg (m :: Method d 'Notif) = NotifMsg
data SMethodMap (v :: Method d k -> *) = SMethodMap
newtype ClientMessageHandler (f :: * -> *) (t :: Kind) (m :: Method 'Client t) = ClientMessageHandler (Handler f m)
data Handlers (f :: * -> *) = Handlers (SMethodMap (ClientMessageHandler f 'Req)) (SMethodMap (ClientMessageHandler f 'Notif))
data Iso m n = Iso { fwd :: forall a. m a -> n a, bwd :: forall a. n a -> m a }
data Unit = Unit

type family Handler (f :: * -> *) (m :: Method d k) :: * where
  Handler f (m :: Method d 'Req) = ReqMsg m -> (Unit -> f Unit) -> f Unit
  Handler f (m :: Method d 'Notif) = NotifMsg m -> f Unit

smap :: (forall (a :: Method d k). v1 a -> v2 a) -> SMethodMap v1 -> SMethodMap v2
smap _ _ = SMethodMap

mapHandlers
  :: (forall (a :: Method 'Client 'Req). Handler m a -> Handler n a)
  -> (forall (a :: Method 'Client 'Notif). Handler m a -> Handler n a)
  -> Handlers m
  -> Handlers n
mapHandlers mapReq mapNot (Handlers reqs nots) = Handlers reqs' nots'
  where
    reqs' = smap (\(ClientMessageHandler i) -> ClientMessageHandler (mapReq i)) reqs
    nots' = smap (\(ClientMessageHandler i) -> ClientMessageHandler (mapNot i)) nots

transmuteHandlers :: Iso m n -> Handlers m -> Handlers n
transmuteHandlers nat =
  mapHandlers
    (\i m k -> fwd nat (i m (\r -> bwd nat (k r))))
    (\i m -> fwd nat (i m))
"#;
        let res = check_source(
            "DataKinds, KindSignatures, PolyKinds, RankNTypes, ScopedTypeVariables, StarIsType, TypeFamilies",
            src,
        );
        assert!(
            res.is_ok(),
            "expected rank-2 forall applied data kind to reduce closed type family Handler, got: {res:?}"
        );
    }

    #[test]
    fn rejects_local_eq_given_leaked_to_outer_deferred_eq() {
        let src = r#"
data I = MkI
data B = T | F
data Unit = Unit
data Proxy a = Proxy

type family F1 a where
  F1 I = I
  F1 a = a

type family F2 a where
  F2 I = I
  F2 a = a

type family Gate x a b where
  Gate Unit a b = (a, b)

ignore :: forall c r. (c => r) -> r -> r
ignore _ y = y

mkGate :: Proxy x -> a -> b -> Gate x a b
mkGate px a b = mkGate px a b

idF1 :: Proxy m -> F1 m -> F1 m
idF1 _ x = x

idF2 :: Proxy m -> F2 m -> F2 m
idF2 _ x = x

keepSecond :: a -> b -> b
keepSecond _ y = y

pairSnd :: (a, b) -> b
pairSnd (_, y) = y

coerceStolen :: forall a. F1 a -> F2 a -> B
coerceStolen x1 x2 =
  let go = \px pm y1 y2 ->
        let g :: (F1 a, B)
            g = mkGate px (idF1 pm y1) (idF2 pm y2)
            step2 :: Proxy Unit
            step2 = ignore @(F2 a ~ B) px (Proxy :: Proxy Unit)
        in keepSecond step2 g
  in pairSnd (go Proxy (Proxy :: Proxy a) x1 x2)
"#;
        let errs = check_source(
            "AllowAmbiguousTypes, ConstraintKinds, FlexibleContexts, RankNTypes, ScopedTypeVariables, TypeApplications, TypeFamilies, TypeOperators",
            src,
        )
        .expect_err("expected coerceStolen (outer deferred eq stealing local eq given) to be rejected");
        let rendered: String = errs.iter().map(|e| e.msg.as_str()).collect::<Vec<_>>().join("\n");
        assert!(
            rendered.contains("Couldn't match") || rendered.contains("match"),
            "expected type mismatch rejecting stolen local eq given, got:\n{rendered}"
        );
    }

    #[test]
    fn rejects_indirect_applied_data_kind_mismatch_through_meta() {
        let src = r#"
data I = MkI
data Dir = Client | Server
data Method (d :: Dir) = MC | MS
data Proxy (a :: k) = Proxy

appP :: forall k (x :: k) y. (Proxy x -> y) -> Proxy x -> y
appP f p = f p

indirectBad :: (forall (a :: Method 'Server). Proxy a -> I) -> I
indirectBad g = appP g (Proxy :: Proxy ('MC :: Method 'Client))
"#;
        let errs = check_source(
            "DataKinds, KindSignatures, PolyKinds, RankNTypes, ScopedTypeVariables, TypeFamilies",
            src,
        )
        .expect_err("expected indirectBad (applied data-kind mismatch via appP meta) to be rejected");
        let rendered: String = errs.iter().map(|e| e.msg.as_str()).collect::<Vec<_>>().join("\n");
        assert!(
            rendered.contains("Couldn't match") || rendered.contains("Server") || rendered.contains("Client"),
            "expected kind mismatch error for indirectBad, got:\n{rendered}"
        );
    }

    #[test]
    fn rejects_conflicting_family_instances_with_type_family_kind() {
        let assoc_src = r#"
data B = T | F
data I = MkI
data C = MkC
type family MyKind :: *
type instance MyKind = B
data Proxy (a :: k) = Proxy

class C2 (a :: k) where
  type F2 a :: *
  mkF2 :: Proxy a -> F2 a

instance C2 (a :: MyKind) where
  type F2 a = I
  mkF2 _ = MkI

instance C2 (a :: B) where
  type F2 a = C
  mkF2 _ = MkC
"#;
        let errs = check_source(
            "DataKinds, FlexibleInstances, KindSignatures, PolyKinds, ScopedTypeVariables, StarIsType, TypeFamilies",
            assoc_src,
        )
        .expect_err("expected conflicting associated type instances under type-family kind to be rejected");
        let rendered: String = errs.iter().map(|e| e.msg.as_str()).collect::<Vec<_>>().join("\n");
        assert!(
            rendered.contains("Conflicting family instance declarations"),
            "expected conflicting family instance error, got:\n{rendered}"
        );

        let standalone_src = r#"
data B = T | F
data I = MkI
data C = MkC
type family MyKind :: *
type instance MyKind = B
type MyKindSyn = MyKind

type family G (a :: k) :: *
type instance G (a :: MyKindSyn) = I
type instance G (a :: B) = C
"#;
        let errs2 = check_source(
            "DataKinds, KindSignatures, PolyKinds, StarIsType, TypeFamilies",
            standalone_src,
        )
        .expect_err("expected conflicting standalone type family instances under synonym-to-family kind to be rejected");
        let rendered2: String = errs2.iter().map(|e| e.msg.as_str()).collect::<Vec<_>>().join("\n");
        assert!(
            rendered2.contains("Conflicting family instance declarations"),
            "expected conflicting family instance error for standalone family, got:\n{rendered2}"
        );
    }

    #[test]
    fn rejects_conflicting_family_instances_with_partial_app_and_arrow_kind_synonyms() {
        // 1. Nullary partial-application kind synonym `PairInt = Pair I` vs `Pair I B`
        let pair_src = r#"
data I = MkI
data B = T | F
data C = MkC
data Pair a b = MkPair a b
type PairI = Pair I

type family G (a :: k) :: *
type instance G (a :: PairI B) = I
type instance G (a :: Pair I B) = C
"#;
        let errs = check_source(
            "DataKinds, KindSignatures, PolyKinds, StarIsType, TypeFamilies",
            pair_src,
        )
        .expect_err("expected conflicting family instances via PairI partial-app kind synonym to be rejected");
        let rendered: String = errs.iter().map(|e| e.msg.as_str()).collect::<Vec<_>>().join("\n");
        assert!(
            rendered.contains("Conflicting family instance declarations"),
            "expected conflicting family instance error for PairI, got:\n{rendered}"
        );

        // 2. Prefix arrow synonym `type Arrow = (->)` and `(->) I B` vs `I -> B`
        let arrow_syn_src = r#"
data I = MkI
data B = T | F
data C = MkC
type Arrow = (->)

type family G (a :: k) :: *
type instance G (a :: Arrow I B) = I
type instance G (a :: I -> B) = C
"#;
        let errs2 = check_source(
            "DataKinds, KindSignatures, PolyKinds, StarIsType, TypeFamilies",
            arrow_syn_src,
        )
        .expect_err("expected conflicting family instances via Arrow synonym vs (->) to be rejected");
        let rendered2: String = errs2.iter().map(|e| e.msg.as_str()).collect::<Vec<_>>().join("\n");
        assert!(
            rendered2.contains("Conflicting family instance declarations"),
            "expected conflicting family instance error for Arrow synonym, got:\n{rendered2}"
        );

        let prefix_arrow_src = r#"
data I = MkI
data B = T | F
data C = MkC

type family G (a :: k) :: *
type instance G (a :: (->) I B) = I
type instance G (a :: I -> B) = C
"#;
        let errs3 = check_source(
            "DataKinds, KindSignatures, PolyKinds, StarIsType, TypeFamilies",
            prefix_arrow_src,
        )
        .expect_err("expected conflicting family instances via prefix (->) vs infix (->) to be rejected");
        let rendered3: String = errs3.iter().map(|e| e.msg.as_str()).collect::<Vec<_>>().join("\n");
        assert!(
            rendered3.contains("Conflicting family instance declarations"),
            "expected conflicting family instance error for prefix arrow, got:\n{rendered3}"
        );

        // 3. Partial arrow synonym `type ArrowI = (->) I` vs `I -> B`
        let partial_arrow_syn_src = r#"
data I = MkI
data B = T | F
data C = MkC
type ArrowI = (->) I

type family G (a :: k) :: *
type instance G (a :: ArrowI B) = I
type instance G (a :: I -> B) = C
"#;
        let errs4 = check_source(
            "DataKinds, KindSignatures, PolyKinds, StarIsType, TypeFamilies",
            partial_arrow_syn_src,
        )
        .expect_err("expected conflicting family instances via ArrowI partial arrow synonym to be rejected");
        let rendered4: String = errs4.iter().map(|e| e.msg.as_str()).collect::<Vec<_>>().join("\n");
        assert!(
            rendered4.contains("Conflicting family instance declarations"),
            "expected conflicting family instance error for ArrowI, got:\n{rendered4}"
        );

        // 4. Kind signature inside Type::App spine: ((Pair :: * -> * -> *) I :: * -> *) B vs Pair I B
        let sig_spine_src = r#"
data I = MkI
data B = T | F
data C = MkC
data Pair a b = MkPair a b

type family G (a :: k) :: *
type instance G (a :: ((Pair :: * -> * -> *) I :: * -> *) B) = I
type instance G (a :: Pair I B) = C
"#;
        let errs5 = check_source(
            "DataKinds, KindSignatures, PolyKinds, StarIsType, TypeFamilies",
            sig_spine_src,
        )
        .expect_err("expected conflicting family instances with Type::Sig in Type::App spine to be rejected");
        let rendered5: String = errs5.iter().map(|e| e.msg.as_str()).collect::<Vec<_>>().join("\n");
        assert!(
            rendered5.contains("Conflicting family instance declarations"),
            "expected conflicting family instance error for Type::Sig in spine, got:\n{rendered5}"
        );

        // 5. User-defined `type family Type :: *` must not be mistaken for `Data.Kind.Type`
        let user_type_fam_src = r#"
data I = MkI
data B = T | F
data C = MkC
type family Type :: *
type instance Type = B

type family G (a :: k) :: *
type instance G (a :: Type) = I
type instance G (a :: B) = C
"#;
        let errs6 = check_source(
            "DataKinds, KindSignatures, PolyKinds, StarIsType, TypeFamilies",
            user_type_fam_src,
        )
        .expect_err("expected conflicting family instances under user-defined `type family Type` to be rejected");
        let rendered6: String = errs6.iter().map(|e| e.msg.as_str()).collect::<Vec<_>>().join("\n");
        assert!(
            rendered6.contains("Conflicting family instance declarations"),
            "expected conflicting family instance error for user-defined type family Type, got:\n{rendered6}"
        );

        // 6. User-defined `type Type = B` synonym must reach `env.synonyms` instead of normalizing to Data.Kind.Type
        let user_type_syn_src = r#"
data I = MkI
data B = T | F
data C = MkC
type Type = B

type family G (a :: k) :: *
type instance G (a :: Type) = I
type instance G (a :: B) = C
"#;
        let errs7 = check_source(
            "DataKinds, KindSignatures, PolyKinds, StarIsType, TypeFamilies",
            user_type_syn_src,
        )
        .expect_err("expected conflicting family instances under user-defined `type Type = B` to be rejected");
        let rendered7: String = errs7.iter().map(|e| e.msg.as_str()).collect::<Vec<_>>().join("\n");
        assert!(
            rendered7.contains("Conflicting family instance declarations"),
            "expected conflicting family instance error for user-defined type Type = B, got:\n{rendered7}"
        );

        // 7. User-defined `type Constraint = B` synonym must reach `env.synonyms` instead of normalizing to GHC.Types.Constraint
        let user_constraint_syn_src = r#"
data I = MkI
data B = T | F
data C = MkC
type Constraint = B

type family G (a :: k) :: *
type instance G (a :: Constraint) = I
type instance G (a :: B) = C
"#;
        let errs8 = check_source(
            "DataKinds, KindSignatures, PolyKinds, StarIsType, TypeFamilies",
            user_constraint_syn_src,
        )
        .expect_err("expected conflicting family instances under user-defined `type Constraint = B` to be rejected");
        let rendered8: String = errs8.iter().map(|e| e.msg.as_str()).collect::<Vec<_>>().join("\n");
        assert!(
            rendered8.contains("Conflicting family instance declarations"),
            "expected conflicting family instance error for user-defined type Constraint = B, got:\n{rendered8}"
        );

        // 8. User-defined parameterized `type Type a = B` synonym must not normalize to Data.Kind.Type
        let user_param_type_syn_src = r#"
data I = MkI
data B = T | F
data C = MkC
type Type a = B

type family G (a :: k) :: *
type instance G (a :: Type I) = I
type instance G (a :: B) = C
"#;
        let errs9 = check_source(
            "DataKinds, KindSignatures, PolyKinds, StarIsType, TypeFamilies",
            user_param_type_syn_src,
        )
        .expect_err("expected conflicting family instances under user-defined `type Type a = B` to be rejected");
        let rendered9: String = errs9.iter().map(|e| e.msg.as_str()).collect::<Vec<_>>().join("\n");
        assert!(
            rendered9.contains("Conflicting family instance declarations"),
            "expected conflicting family instance error for user-defined type Type a = B, got:\n{rendered9}"
        );
    }

    #[test]
    fn open_poly_kinded_family_instances_disjoint_by_implicit_kind() {
        let src = r#"
data Maybe a = Nothing | Just a
data Ordering = LT | EQ | GT
data Proxy (a :: k) = Proxy

type family (<>) (x :: a) (y :: a) :: a
type instance (<>) 'Nothing b = b
type instance (<>) a 'Nothing = a
type instance (<>) ('Just a) ('Just b) = 'Just (a <> b)
type instance (<>) 'EQ b = b
type instance (<>) a 'EQ = a
type instance (<>) 'LT _ = 'LT
type instance (<>) 'GT _ = 'GT
type instance (<>) '[] b = b
type instance (<>) (a ': as) bs = a ': (as <> bs)
type instance (<>) '() '() = '()
type instance (<>) '(a1, a2) '(b1, b2) = '(a1 <> b1, a2 <> b2)

type family Mempty :: a
type instance Mempty = 'Nothing
type instance Mempty = 'EQ
type instance Mempty = '[]
type instance Mempty = '()

useMaybeL :: Proxy ('Nothing <> 'Just 'EQ) -> Proxy ('Just 'EQ)
useMaybeL p = p

useMaybeR :: Proxy ('Just 'LT <> 'Nothing) -> Proxy ('Just 'LT)
useMaybeR p = p

useOrd :: Proxy ('EQ <> 'GT) -> Proxy 'GT
useOrd p = p

useList :: Proxy (('LT ': '[]) <> ('GT ': '[])) -> Proxy ('LT ': 'GT ': '[])
useList p = p

usePair :: Proxy ('( 'Nothing, 'EQ) <> '( 'Just 'LT, 'GT)) -> Proxy '( 'Just 'LT, 'GT)
usePair p = p
"#;
        let res = check_source(
            "DataKinds, KindSignatures, PolyKinds, TypeFamilies, TypeOperators, UndecidableInstances",
            src,
        );
        assert!(
            res.is_ok(),
            "expected kind-disjoint poly-kinded open type family instances to be accepted, got: {res:?}"
        );

        let conflict_src = r#"
data Ordering = LT | EQ | GT
type family (<>) (x :: a) (y :: a) :: a
type instance (<>) 'LT b = 'LT
type instance (<>) a 'GT = 'GT
"#;
        let errs = check_source(
            "DataKinds, KindSignatures, PolyKinds, TypeFamilies, TypeOperators",
            conflict_src,
        )
        .expect_err("expected genuinely conflicting same-kind equations to be rejected");
        let rendered: String = errs.iter().map(|e| e.msg.as_str()).collect::<Vec<_>>().join("\n");
        assert!(
            rendered.contains("Conflicting family instance declarations"),
            "expected conflicting family instance error for same-kind overlap, got:\n{rendered}"
        );
    }

    #[test]
    fn data_family_partial_rep_instance_after_gadt_refinement() {
        let src = r#"
data Unit = Unit
data Bool = False | True
data Either a b = Left a | Right b
data Checked = MkChecked
data Unchecked = MkUnchecked

data Check check where
  Unchecked :: Check Unchecked
  Checked :: Check Checked

class MyFunctor f where
  myFmap :: (a -> b) -> f a -> f b

class MyFunctor f => MyApplicative f where
  myPure :: a -> f a

class Checking check where
  data Result check a
  withCheck :: (Check check -> Result check a) -> Result check a
  throwErr :: Unit -> Result check a

instance Checking Checked where
  newtype Result Checked a = CheckedResult (Either Unit a)
  withCheck f = f Checked
  throwErr e = CheckedResult (Left e)

instance Checking Unchecked where
  newtype Result Unchecked a = UncheckedResult a
  withCheck f = f Unchecked
  throwErr _ = UncheckedResult (throwUnchecked Unit)

throwUnchecked :: Unit -> a
throwUnchecked e = throwUnchecked e

instance Checking check => MyFunctor (Result check) where
  myFmap g r = withCheck (\check -> case check of
    Unchecked -> case r of UncheckedResult a -> UncheckedResult (g a)
    Checked -> case r of
      CheckedResult (Left e) -> CheckedResult (Left e)
      CheckedResult (Right a) -> CheckedResult (Right (g a)))

instance Checking check => MyApplicative (Result check) where
  myPure a = withCheck (\check -> case check of
    Unchecked -> UncheckedResult a
    Checked -> CheckedResult (Right a))

assertCheck :: Checking check => Unit -> Bool -> Result check Unit
assertCheck msg cond = withCheck (\check -> case check of
  Unchecked -> UncheckedResult Unit
  Checked -> case cond of
    True -> myPure Unit
    False -> throwErr msg)
"#;
        let res = check_source(
            "FlexibleContexts, FlexibleInstances, GADTs, ScopedTypeVariables, TypeFamilies",
            src,
        );
        assert!(
            res.is_ok(),
            "expected Applicative/Functor instance on Result check to match R:Result after GADT refinement, got: {res:?}"
        );
    }
}

#[cfg(test)]
mod existential_soundness_tests {
    use super::*;
    use std::collections::BTreeMap;

    fn check_source(pragmas: &str, body: &str) -> Result<Vec<TopBind>, Vec<TcError>> {
        let full = format!("{{-# LANGUAGE NoImplicitPrelude, {pragmas} #-}}\nmodule Test where\n{body}\n");
        let (parsed, exts) = crate::syntax::parse_module_source(&full, &[]).expect("parse failed");
        let ifaces = BTreeMap::new();
        let (renamed, _iface) = crate::rename::rename_module(parsed, &ifaces, &exts, false).expect("rename failed");
        let mut tc = Checker::new();
        tc.scoped_type_variables = exts.is_on("ScopedTypeVariables");
        tc.mono_local_binds = exts.is_on("MonoLocalBinds") || exts.is_on("GADTs") || exts.is_on("TypeFamilies");
        tc.check_module(&renamed).map_err(|es| es.0)
    }

    const PRELUDE_DEFS: &str = r#"
data Unit = Unit
data MyInt = Zero | Succ MyInt
data Str = Empty | Cat Str Str
data List a = Nil | Cons a (List a)
data Maybe a = Nothing | Just a
class MyShow a where
  myShow :: a -> Str
const :: a -> b -> a
const x _ = x
data Some = forall a. MyShow a => Some a
data PlainSome = forall a. PlainSome a
"#;

    #[test]
    fn rejects_existential_escape_in_clauses_lambdas_cases_and_guards() {
        let cases = [
            ("function_clause", "unSome (Some x) = x"),
            ("plain_function_clause", "unPlain (PlainSome x) = x"),
            ("lambda", "unSomeLam = \\(Some x) -> x"),
            ("case_expr", "unSomeCase s = case s of Some x -> x"),
            ("lambda_case", "unSomeLamCase = \\case Some x -> x"),
            ("pattern_guard", "unSomeGuard s | Some x <- s = x"),
            ("pattern_guard_chain", "unSomeGuardChain s | Some x <- s, y <- x = y"),
            (
                "outer_meta_unification",
                "leakOuter s z = case s of Some x -> const Unit (Cons x (Cons z Nil))",
            ),
            (
                "nested_existential",
                "data Wrap = Wrap PlainSome\nunWrap (Wrap (PlainSome x)) = x",
            ),
        ];
        for (name, snippet) in cases {
            let body = format!("{PRELUDE_DEFS}\n{snippet}\n");
            let res = check_source("ExistentialQuantification, GADTs, LambdaCase", &body);
            assert!(
                res.is_err(),
                "expected existential escape case `{name}` to be rejected, but it was accepted"
            );
        }
    }

    #[test]
    fn rejects_existential_escape_in_pattern_bindings_and_lazy_patterns() {
        let cases = [
            ("let_escape_result", "f s = let Some x = s in x"),
            ("let_escape_local_show", "f s = let Some x = s in myShow x"),
            ("let_escape_unused_in_result", "f s = let PlainSome x = s in const Unit x"),
            ("where_escape", "f s = myShow x where Some x = s"),
            ("top_level_pat_bind", "s0 :: Some\ns0 = s0\nSome topX = s0"),
            ("lazy_existential_wild", "f ~(Some _) = Unit"),
            ("lazy_existential_var", "f ~(Some x) = myShow x"),
            (
                "lazy_gadt_existential_nullary",
                "data Prox a where MkProx :: forall b. Prox (Maybe b)\nf :: Prox a -> Unit\nf ~MkProx = Unit",
            ),
            (
                "lazy_gadt_equality_leak",
                "data Eq a b where Refl :: Eq a a\nforge :: Eq a b -> a -> b\nforge ~Refl x = x",
            ),
            (
                "lazy_dict_leak",
                "data Dict a where Dict :: MyShow a => Dict a\nleakDict :: Dict a -> a -> Str\nleakDict ~Dict x = myShow x",
            ),
            (
                "let_dict_leak",
                "data Dict a where Dict :: MyShow a => Dict a\nleakDict :: Dict a -> a -> Str\nleakDict d x = let Dict = d in myShow x",
            ),
            (
                "let_refl_leak",
                "data Eq a b where Refl :: Eq a a\nforge :: Eq a b -> a -> b\nforge r x = let Refl = r in x",
            ),
        ];
        for (name, snippet) in cases {
            let body = format!("{PRELUDE_DEFS}\n{snippet}\n");
            let res = check_source("ExistentialQuantification, GADTs", &body);
            assert!(
                res.is_err(),
                "expected pattern-binding / lazy-pattern case `{name}` to be rejected, but it was accepted"
            );
        }
    }

    #[test]
    fn rejects_gadt_refinement_and_type_family_existential_escapes() {
        let cases = [
            (
                "gadt_existential_cast",
                r#"
data G a where
  MkG :: forall b. b -> G (Maybe b)
badCast :: G a -> c
badCast (MkG x) = x
"#,
            ),
            (
                "gadt_existential_inferred_case",
                r#"
data G a where
  MkG :: forall b. b -> G (Maybe b)
badCase :: G a -> Unit
badCase g = (\_ -> Unit) (case g of MkG b -> Just b)
"#,
            ),
            (
                "type_family_existential_escape",
                r#"
type family F a
data FamBox = forall a. FamBox a (F a)
badFam (FamBox _ y) = y
"#,
            ),
            (
                "fam_eq_box_inferred_untouchable",
                r#"
type family F a
data FamEqBox where
  FamEqBox :: forall a. (F a ~ MyInt) => a -> F a -> FamEqBox
unFamEqBoxInferred (FamEqBox _ y) = y
"#,
            ),
        ];
        for (name, snippet) in cases {
            let body = format!("{PRELUDE_DEFS}\n{snippet}\n");
            let res = check_source("ExistentialQuantification, GADTs, TypeFamilies", &body);
            assert!(
                res.is_err(),
                "expected GADT/type-family escape case `{name}` to be rejected, but it was accepted"
            );
        }
    }

    #[test]
    fn accepts_legitimate_existential_gadt_and_rankn_uses() {
        let body = format!(
            r#"{PRELUDE_DEFS}
data Eq a b where
  Refl :: Eq a a

data G a where
  MkG :: forall b. b -> G (Maybe b)

data GInt a where
  MkInt :: MyInt -> GInt MyInt

data EqBox where
  EqBox :: forall a. (a ~ MyInt) => a -> EqBox

type family F a
data FamEqBox where
  FamEqBox :: forall a. (F a ~ MyInt) => a -> F a -> FamEqBox

data Pair = Pair Some Some

showSome :: Some -> Str
showSome (Some x) = myShow x

showSomeInferred (Some x) = myShow x

repack :: Some -> Some
repack (Some x) = Some x

withSome :: Some -> (forall a. MyShow a => a -> r) -> r
withSome (Some x) k = k x

showPair :: Pair -> Str
showPair (Pair (Some x) (Some y)) = Cat (myShow x) (myShow y)

guardShow :: Some -> Str
guardShow s | Some x <- s, r <- myShow x = r

letWild :: Some -> Unit
letWild s = let Some _ = s in Unit

unEqBox :: EqBox -> MyInt
unEqBox (EqBox x) = x

unEqBoxInferred (EqBox x) = x

unEqBoxList (EqBox x) = Cons x Nil

unEqBoxLet :: EqBox -> MyInt
unEqBoxLet b = let EqBox x = b in x

unFamEqBox :: FamEqBox -> MyInt
unFamEqBox (FamEqBox _ y) = y

goodGadt :: G a -> a
goodGadt (MkG x) = Just x

goodGadtCase :: G a -> a
goodGadtCase g = case g of
  MkG x -> Just x

lazyNonLeakingGadt :: GInt a -> MyInt
lazyNonLeakingGadt ~(MkInt n) = n

lazyNonLeakingRefl :: Eq a b -> MyInt
lazyNonLeakingRefl ~Refl = Zero
"#
        );
        if let Err(errs) = check_source(
            "ExistentialQuantification, GADTs, RankNTypes, TypeFamilies, TypeOperators",
            &body,
        ) {
            let rendered: String = errs
                .iter()
                .map(|e| format!("{}:{}: {}", e.loc.line, e.loc.col, e.msg))
                .collect::<Vec<_>>()
                .join("\n");
            panic!("expected legitimate existential/GADT/rank-N uses to be accepted, got errors:\n{rendered}");
        }
    }
}

#[cfg(test)]
mod tc_regression_tests {
    use super::*;
    use std::collections::BTreeMap;

    fn check_source(pragmas: &str, body: &str) -> Result<Vec<TopBind>, Vec<TcError>> {
        let full = format!("{{-# LANGUAGE NoImplicitPrelude, {pragmas} #-}}\nmodule Test where\n{body}\n");
        let (parsed, exts) = crate::syntax::parse_module_source(&full, &[]).expect("parse failed");
        let ifaces = BTreeMap::new();
        let (renamed, _iface) = crate::rename::rename_module(parsed, &ifaces, &exts, false).expect("rename failed");
        let mut tc = Checker::new();
        tc.scoped_type_variables = exts.is_on("ScopedTypeVariables");
        tc.mono_local_binds = exts.is_on("MonoLocalBinds");
        tc.newtype_deriving = exts.is_on("GeneralizedNewtypeDeriving");
        tc.overloaded_strings = exts.is_on("OverloadedStrings");
        tc.flexible_instances = exts.is_on("FlexibleInstances");
        tc.check_module(&renamed).map_err(|es| es.0)
    }

    #[test]
    fn pinch_core_gadt_pat_sig_and_temp_skol_error_no_panic() {
        let body = r#"
data Bool = False | True
data Maybe a = Nothing | Just a
data Either a b = Left a | Right b
data ReflEq a b where
  Refl :: ReflEq a a

data TBool
data TInt
data TType a where
  TBool :: TType TBool
  TInt :: TType TInt

class IsTType a where
  ttype :: TType a

instance IsTType TBool where ttype = TBool
instance IsTType TInt where ttype = TInt

ttypeEqT :: forall a b. (IsTType a, IsTType b) => Maybe (ReflEq a b)
ttypeEqT = go (ttype :: TType a) (ttype :: TType b)
  where
    go :: TType x -> TType y -> Maybe (ReflEq x y)
    go TBool TBool = Just Refl
    go TInt TInt = Just Refl
    go _ _ = Nothing

data Value a where
  VBool :: Bool -> Value TBool
  VInt :: TInt -> Value TInt

class Eq a where
  eq :: a -> a -> Bool

instance Eq (Value a) where
  eq (VBool _) (VBool _) = True
  eq (VInt _) (VInt _) = True

areEqual1 :: forall a b f. (IsTType a, IsTType b, Eq (f (Value a))) => f (Value a) -> f (Value b) -> Bool
areEqual1 l r = case ttypeEqT of
  Just (Refl :: ReflEq a b) -> eq l r
  Nothing -> False

class IsTType (Tag a) => Pinchable a where
  type Tag a
  unpinch :: Value (Tag a) -> Either Bool a

checkedUnpinch :: forall a b. (Pinchable a, IsTType b) => Value b -> Either Bool a
checkedUnpinch = case ttypeEqT of
  Nothing -> \_ -> Left False
  Just (Refl :: ReflEq (Tag a) b) -> unpinch
"#;
        if let Err(errs) = check_source(
            "GADTs, RankNTypes, ScopedTypeVariables, TypeFamilies, TypeOperators, FlexibleContexts",
            body,
        ) {
            let rendered: String = errs
                .iter()
                .map(|e| format!("{}:{}: {}", e.loc.line, e.loc.col, e.msg))
                .collect::<Vec<_>>()
                .join("\n");
            panic!("expected pinch-core GADT pattern signature cases to typecheck, got:\n{rendered}");
        }

        // Also ensure that an actual type error inside a GADT-refining alt with temp_skols and
        // pending outer wanteds returns Err cleanly instead of panicking on self.wanted[wanted_before..].
        let bad_body = r#"
data Bool = False | True
data Maybe a = Nothing | Just a
data ReflEq a b where
  Refl :: ReflEq a a
class C a where
  mk :: Maybe (ReflEq a a)
bad :: Bool
bad = case mk of
  Just Refl -> Nothing
  Nothing -> False
"#;
        assert!(
            check_source("GADTs, ScopedTypeVariables", bad_body).is_err(),
            "expected ill-typed GADT alt to return Err without panicking"
        );
    }

    #[test]
    fn darcs_matchfun_where_binding_quantifies_deferred_family_eq() {
        let body = r#"
data Bool = False | True
data Maybe a = Nothing | Just a
data Str = Str
data PatchInfo = PatchInfo Str (Maybe Str)

data Sealed2 a where
  Sealed2 :: a wX wY -> Sealed2 a

type family PatchId (p :: * -> * -> *)

class Ident p where
  ident :: p wX wY -> PatchId p

class Apply p where
  applyTag :: p wX wY -> Str

class PatchInspect p where
  inspectTag :: p wX wY -> Str

type Matchable p = (Apply p, PatchInspect p, Ident p, PatchId p ~ PatchInfo)

data MatchFun = MatchFun (forall p. Matchable p => Sealed2 p -> Bool)
data Matcher = MATCH Str MatchFun

makeMatcher :: Str -> MatchFun -> Matcher
makeMatcher = MATCH

piTag :: PatchInfo -> Maybe Str
piTag (PatchInfo _ t) = t

matchStr :: Str -> Str -> Bool
matchStr _ _ = True

tagmatch :: Str -> Matcher
tagmatch r = makeMatcher r (MatchFun tm)
  where
    tm (Sealed2 p) =
      case piTag (ident p) of
        Just t -> matchStr r t
        Nothing -> False
"#;
        if let Err(errs) = check_source(
            "ConstraintKinds, FlexibleContexts, GADTs, KindSignatures, RankNTypes, ScopedTypeVariables, TypeFamilies, TypeOperators, NoMonoLocalBinds",
            body,
        ) {
            let rendered: String = errs
                .iter()
                .map(|e| format!("{}:{}: {}", e.loc.line, e.loc.col, e.msg))
                .collect::<Vec<_>>()
                .join("\n");
            panic!("expected darcs MatchFun where-binding to typecheck, got:\n{rendered}");
        }
    }

    #[test]
    fn instance_visibility_isolates_non_imported_siblings_and_allows_wired_non_orphans() {
        let mk_inst = |dict: &str, is_orphan: bool| env::InstInfo {
            class: "Value.MonadEval".into(),
            nvars: 0,
            ctx: Vec::new(),
            head: Vec::new(),
            dict: dict.into(),
            kinds: Vec::new(),
            var_kinds: Vec::new(),
            is_safe_compiled: false,
            overlap: env::OverlapMode::None,
            is_orphan,
        };

        let mut tc = Checker::new();
        tc.module = "ClosVal".into();

        // With `visible_modules = None` (standalone single-module check), everything is visible.
        assert!(tc.is_instance_visible(&mk_inst("MonoVal.$f1", false)));
        assert!(tc.is_instance_visible(&mk_inst("OrphanSib.$f1", true)));

        let mut visible = crate::fx::FxHashSet::default();
        visible.insert("ClosVal".to_string());
        visible.insert("Value".to_string());
        tc.visible_modules = Some(visible);

        // Own module and transitive imports are visible (both non-orphan and orphan).
        assert!(tc.is_instance_visible(&mk_inst("ClosVal.$f1", false)));
        assert!(tc.is_instance_visible(&mk_inst("ClosVal.$f2", true)));
        assert!(tc.is_instance_visible(&mk_inst("Value.$f1", false)));
        assert!(tc.is_instance_visible(&mk_inst("Value.$f2", true)));

        // Non-imported sibling modules are NOT visible, even when non-orphan.
        assert!(!tc.is_instance_visible(&mk_inst("MonoVal.$f1", false)));
        assert!(!tc.is_instance_visible(&mk_inst("MonoVal.$f2", true)));
        // User module named `Base` is NOT treated as wired-in.
        assert!(!tc.is_instance_visible(&mk_inst("Base.$f1", false)));
        // Home/package-renamed modules shadowing GHC.Internal.* are NOT treated as wired-in.
        assert!(!tc.is_instance_visible(&mk_inst("GHC.Internal.TH.Syntax_home.$f1", false)));
        assert!(!tc.is_instance_visible(&mk_inst("GHC.Internal.Foo_pkg_bar.$f1", false)));

        // Wired-in core library non-orphan instances remain visible (e.g. NoImplicitPrelude literals),
        // while orphan instances in wired-in modules still require transitive import.
        assert!(tc.is_instance_visible(&mk_inst("Builtin.$f1", false)));
        assert!(tc.is_instance_visible(&mk_inst("GHC.Internal.Num.$f1", false)));
        assert!(tc.is_instance_visible(&mk_inst("GHC.Num.Integer.$f1", false)));
        assert!(tc.is_instance_visible(&mk_inst("GHC.Classes.$f1", false)));
        assert!(!tc.is_instance_visible(&mk_inst("GHC.Internal.Num.$f2", true)));
        // Synthetic unqualified dicts remain visible.
        assert!(tc.is_instance_visible(&mk_inst("dict0", false)));
    }

    #[test]
    fn tf_occurs_check_flattening_diagrams_unwrapping() {
        let body = r#"
newtype Identity a = Identity { runIdentity :: a }

bot :: a
bot = bot

comp :: (b -> c) -> (a -> b) -> a -> c
comp f g x = f (g x)

class Wrapped s where
  type Unwrapped s
  _Wrapped' :: (Unwrapped s -> Identity (Unwrapped s)) -> s -> Identity s

_Unwrapping' :: Wrapped s => (Unwrapped s -> s) -> ((s -> Identity s) -> Unwrapped s -> Identity (Unwrapped s))
_Unwrapping' _ = bot

over :: ((a -> Identity b) -> s -> Identity t) -> (a -> b) -> s -> t
over l f = comp runIdentity (l (comp Identity f))

newtype TransInv t = TransInv t
instance Wrapped (TransInv t) where
  type Unwrapped (TransInv t) = t
  _Wrapped' = bot

class Qualifiable q where
  qfn :: q -> q

instance Qualifiable a => Qualifiable (TransInv a) where
  qfn = over (_Unwrapping' TransInv) qfn

data IntT = MkInt
data Box a = Box a
type family F a
type instance F (Box a) = IntT

useBox :: (F m -> m) -> m -> m
useBox _ x = x

testBox :: Box IntT
testBox = useBox Box (Box MkInt)
"#;
        if let Err(errs) = check_source("TypeFamilies, FlexibleInstances, RankNTypes", body) {
            let rendered: String = errs
                .iter()
                .map(|e| format!("{}:{}: {}", e.loc.line, e.loc.col, e.msg))
                .collect::<Vec<_>>()
                .join("\n");
            panic!("expected TF occurs-check flattening to typecheck, got:\n{rendered}");
        }
    }

    #[test]
    fn tf_occurs_check_still_rejects_genuine_infinite_types() {
        let cases = [
            (
                "direct list occurs check (a ~ List a)",
                r#"
data List a = Nil | Cons a (List a)
cons :: a -> List a -> List a
cons = Cons
bad x = cons x x
"#,
            ),
            (
                "mixed outside-TF and inside-TF occurrence (a ~ Pair a (F a))",
                r#"
data Pair a b = Pair a b
type family F a
same :: a -> a -> a
same x _ = x
mkPair :: a -> Pair a (F a)
mkPair = mkPair
bad x = same x (mkPair x)
"#,
            ),
            (
                "generative data family occurs check (a ~ D a)",
                r#"
data family D a
same :: a -> a -> a
same x _ = x
mkD :: a -> D a
mkD = mkD
bad x = same x (mkD x)
"#,
            ),
            (
                "TF reduction yielding infinite type (Box (BadF m) ~ m with BadF (Box a) = Box a)",
                r#"
data Box a = Box a
type family BadF a
type instance BadF (Box a) = Box a
useBox :: (BadF m -> m) -> m -> m
useBox _ x = x
bad x = useBox Box x
"#,
            ),
        ];
        for (label, body) in cases {
            match check_source("TypeFamilies", body) {
                Ok(_) => panic!("expected occurs-check error for {label}, but module typechecked"),
                Err(errs) => {
                    assert!(
                        errs.iter().any(|e| e.msg.contains("Occurs check")),
                        "expected 'Occurs check' error for {label}, got: {errs:?}"
                    );
                }
            }
        }
    }

    #[test]
    fn typenats_arithmetic_inversion_and_cancellation() {
        let mut tc = Checker::new();
        tc.register_family("GHC.Internal.TypeNats.-", 2, false, false);
        tc.register_family("GHC.Internal.TypeNats.+", 2, false, false);
        tc.register_family("GHC.Internal.TypeNats.*", 2, false, false);

        let nat = |n: u128| Ty::Con(format!("#{n}"));
        let sub = |a: Ty, b: Ty| Ty::apps(Ty::con("GHC.Internal.TypeNats.-"), vec![a, b]);
        let add = |a: Ty, b: Ty| Ty::apps(Ty::con("GHC.Internal.TypeNats.+"), vec![a, b]);
        let mul = |a: Ty, b: Ty| Ty::apps(Ty::con("GHC.Internal.TypeNats.*"), vec![a, b]);

        // Direct subtraction inversion in both orientations: `6 - p0 ~ 4` and `4 ~ 6 - p1`.
        let p0 = tc.meta();
        tc.unify_at(&sub(nat(6), p0.clone()), &nat(4)).expect("6 - p0 ~ 4");
        assert_eq!(tc.metas.zonk(&p0), nat(2));

        let p1 = tc.meta();
        tc.unify_at(&nat(4), &sub(nat(6), p1.clone())).expect("4 ~ 6 - p1");
        assert_eq!(tc.metas.zonk(&p1), nat(2));

        // hmatrix splitRows pattern: `m0 - p2 ~ 4` is deferred until `m0 ~ 6` is solved.
        let m0 = tc.meta();
        let p2 = tc.meta();
        tc.unify_at(&sub(m0.clone(), p2.clone()), &nat(4)).expect("defer m0 - p2 ~ 4");
        assert!(matches!(tc.metas.prune(&p2), Ty::Meta(_)));
        tc.unify_at(&m0, &nat(6)).expect("m0 ~ 6");
        tc.retry_deferred().expect("retry deferred resolves p2");
        assert_eq!(tc.metas.zonk(&p2), nat(2));

        // `x - k1 ~ k2` => `x ~ k1 + k2`.
        let p3 = tc.meta();
        tc.unify_at(&sub(p3.clone(), nat(2)), &nat(4)).expect("p3 - 2 ~ 4");
        assert_eq!(tc.metas.zonk(&p3), nat(6));

        // Addition inversion in both operand positions.
        let p4 = tc.meta();
        tc.unify_at(&add(nat(2), p4.clone()), &nat(6)).expect("2 + p4 ~ 6");
        assert_eq!(tc.metas.zonk(&p4), nat(4));

        let p5 = tc.meta();
        tc.unify_at(&add(p5.clone(), nat(2)), &nat(6)).expect("p5 + 2 ~ 6");
        assert_eq!(tc.metas.zonk(&p5), nat(4));

        // Multiplication inversion in both operand positions.
        let p6 = tc.meta();
        tc.unify_at(&mul(nat(2), p6.clone()), &nat(6)).expect("2 * p6 ~ 6");
        assert_eq!(tc.metas.zonk(&p6), nat(3));

        let p7 = tc.meta();
        tc.unify_at(&mul(p7.clone(), nat(3)), &nat(6)).expect("p7 * 3 ~ 6");
        assert_eq!(tc.metas.zonk(&p7), nat(2));

        // `x + y ~ 0` and `x * y ~ 1`.
        let z0 = tc.meta();
        let z1 = tc.meta();
        tc.unify_at(&add(z0.clone(), z1.clone()), &nat(0)).expect("z0 + z1 ~ 0");
        assert_eq!(tc.metas.zonk(&z0), nat(0));
        assert_eq!(tc.metas.zonk(&z1), nat(0));

        let u0 = tc.meta();
        let u1 = tc.meta();
        tc.unify_at(&mul(u0.clone(), u1.clone()), &nat(1)).expect("u0 * u1 ~ 1");
        assert_eq!(tc.metas.zonk(&u0), nat(1));
        assert_eq!(tc.metas.zonk(&u1), nat(1));

        // Nested arithmetic inversion: `6 - (p8 + 1) ~ 4` => `p8 ~ 1`.
        let p8 = tc.meta();
        tc.unify_at(&sub(nat(6), add(p8.clone(), nat(1))), &nat(4))
            .expect("6 - (p8 + 1) ~ 4");
        assert_eq!(tc.metas.zonk(&p8), nat(1));

        // Soundness guards: underflow and non-divisible quotients must stay deferred, not mis-solve.
        let bad_sub = tc.meta();
        let bad_add = tc.meta();
        let bad_mul = tc.meta();
        tc.unify_at(&sub(nat(2), bad_sub.clone()), &nat(4)).expect("defer underflow sub");
        tc.unify_at(&add(nat(6), bad_add.clone()), &nat(4)).expect("defer underflow add");
        tc.unify_at(&mul(nat(4), bad_mul.clone()), &nat(6)).expect("defer non-divisible mul");
        assert!(matches!(tc.metas.prune(&bad_sub), Ty::Meta(_)));
        assert!(matches!(tc.metas.prune(&bad_add), Ty::Meta(_)));
        assert!(matches!(tc.metas.prune(&bad_mul), Ty::Meta(_)));

        // Identity cancellation (`s - c0 ~ s`, `m1 + c1 ~ m1`).
        let skol = Ty::Skol(99, "s".into());
        let c0 = tc.meta();
        tc.unify_at(&sub(skol.clone(), c0.clone()), &skol).expect("s - c0 ~ s");
        assert_eq!(tc.metas.zonk(&c0), nat(0));

        let m1 = tc.meta();
        let c1 = tc.meta();
        tc.unify_at(&add(m1.clone(), c1.clone()), &m1).expect("m1 + c1 ~ m1");
        assert_eq!(tc.metas.zonk(&c1), nat(0));

        // Common-operand cancellation across `+`, `-`, and positive `*`.
        let c2 = tc.meta();
        tc.unify_at(&add(skol.clone(), c2.clone()), &add(skol.clone(), nat(3)))
            .expect("s + c2 ~ s + 3");
        assert_eq!(tc.metas.zonk(&c2), nat(3));

        let c3 = tc.meta();
        tc.unify_at(&add(c3.clone(), skol.clone()), &add(nat(9), skol.clone()))
            .expect("c3 + s ~ 9 + s");
        assert_eq!(tc.metas.zonk(&c3), nat(9));

        let c4 = tc.meta();
        tc.unify_at(&sub(skol.clone(), c4.clone()), &sub(skol.clone(), nat(5)))
            .expect("s - c4 ~ s - 5");
        assert_eq!(tc.metas.zonk(&c4), nat(5));

        let c5 = tc.meta();
        tc.unify_at(&mul(nat(3), c5.clone()), &mul(nat(3), nat(7)))
            .expect("3 * c5 ~ 3 * 7");
        assert_eq!(tc.metas.zonk(&c5), nat(7));
    }

    #[test]
    fn vdq_in_data_and_standalone_kind_signatures() {
        let body = r#"
data Name = N1 | N2
data BoolT = FalseT | TrueT
data NatT = Z | S NatT
data Proxy a = Proxy
data EqT (a :: k) (b :: k) where
  Refl :: EqT a a
data AnyT
data Exp (a :: *)

type family Params (name :: Name) :: *
type instance Params 'N1 = NatT
type instance Params 'N2 = Name

data ParamsProxy (name :: Name) (ks :: Params name) = ParamsProxy
data Args (name :: Name) (ks :: Params name) = Args
type family Res (name :: Name) (ks :: Params name) (x :: *) :: *
type instance Res 'N1 ks x = BoolT

data NDFamily_ :: forall (name :: Name) -> forall (ks :: Params name). ParamsProxy name ks -> EqT (Res name ks AnyT) r -> Args name ks -> Exp r

type NDFamily :: forall (name :: Name) -> forall (ks :: Params name). ParamsProxy name ks -> Args name ks -> Exp (Res name ks AnyT)
type NDFamily name proxy = NDFamily_ name proxy 'Refl

type family Eval (e :: Exp a) :: a
type instance Eval (NDFamily_ 'N1 p 'Refl a) = 'TrueT

data DepBox :: forall (k :: *) -> k -> * where
  MkDepBox :: Proxy a -> DepBox k a

data MultiVis :: forall (a :: *) (b :: *) -> a -> b -> * where
  MkMultiVis :: MultiVis a b x y

data Interleaved :: * -> forall k -> forall (a :: k). Proxy a -> * where
  MkInterleaved :: Interleaved t k p

type VisAlias name proxy = NDFamily name proxy

useEval :: Proxy (Eval (NDFamily 'N1 ('ParamsProxy :: ParamsProxy 'N1 'Z) ('Args :: Args 'N1 'Z))) -> Proxy 'TrueT
useEval p = p

useAlias :: Proxy (Eval (VisAlias 'N1 ('ParamsProxy :: ParamsProxy 'N1 'Z) ('Args :: Args 'N1 'Z))) -> Proxy 'TrueT
useAlias p = p

checkDepBox :: DepBox Name 'N1 -> Proxy 'N1
checkDepBox (MkDepBox p) = p

checkMultiVis :: MultiVis Name NatT 'N1 'Z -> MultiVis Name NatT 'N1 'Z
checkMultiVis MkMultiVis = MkMultiVis

checkInterleaved :: Interleaved Name Name ('Proxy :: Proxy 'N1) -> Interleaved Name Name ('Proxy :: Proxy 'N1)
checkInterleaved MkInterleaved = MkInterleaved
"#;
        if let Err(errs) = check_source(
            "DataKinds, EmptyDataDecls, ExplicitForAll, GADTs, KindSignatures, PolyKinds, RankNTypes, ScopedTypeVariables, StandaloneKindSignatures, StarIsType, TypeFamilies, TypeOperators",
            body,
        ) {
            let rendered: String = errs
                .iter()
                .map(|e| format!("{}:{}: {}", e.loc.line, e.loc.col, e.msg))
                .collect::<Vec<_>>()
                .join("\n");
            panic!("expected VDQ data/SAKS declarations to typecheck, got:\n{rendered}");
        }
    }

    #[test]
    fn gnd_monad_before_functor_applicative_over_list_newtype() {
        let body = r#"
class MyFunctor f where
  myFmap :: (a -> b) -> f a -> f b

class MyFunctor f => MyApplicative f where
  myPure :: a -> f a
  myAp :: f (a -> b) -> f a -> f b

class MyApplicative m => MyMonad m where
  myBind :: m a -> (a -> m b) -> m b

appendList :: [a] -> [a] -> [a]
appendList [] ys = ys
appendList (x : xs) ys = x : appendList xs ys

instance MyFunctor [] where
  myFmap _ [] = []
  myFmap f (x : xs) = f x : myFmap f xs

instance MyApplicative [] where
  myPure x = [x]
  myAp [] _ = []
  myAp (f : fs) xs = appendList (myFmap f xs) (myAp fs xs)

instance MyMonad [] where
  myBind [] _ = []
  myBind (x : xs) f = appendList (f x) (myBind xs f)

newtype Identifier a = Identifier { unIdentifier :: [a] }
  deriving (MyMonad, MyFunctor, MyApplicative)

useIdentifier :: Identifier a -> (a -> Identifier b) -> Identifier b
useIdentifier xs f =
  myBind (myFmap (\x -> x) xs) (\x -> myBind (myAp (myPure f) (myPure x)) (\y -> y))
"#;
        if let Err(errs) = check_source("GeneralizedNewtypeDeriving", body) {
            let rendered: String = errs
                .iter()
                .map(|e| format!("{}:{}: {}", e.loc.line, e.loc.col, e.msg))
                .collect::<Vec<_>>()
                .join("\n");
            panic!("expected GND Monad-before-Functor/Applicative over [a] to typecheck, got:\n{rendered}");
        }
    }

    #[test]
    fn quantified_ord_instance_prefers_direct_eq_quantified_given() {
        let body = r#"
data Bool = False | True
data Ordering = LT | EQ | GT

class MyEq a where
  myEq :: a -> a -> Bool

class MyEq a => MyOrd a where
  myCompare :: a -> a -> Ordering

instance MyEq Bool where
  myEq False False = True
  myEq True True = True
  myEq _ _ = False

instance MyOrd Bool where
  myCompare False False = EQ
  myCompare False True = LT
  myCompare True False = GT
  myCompare True True = EQ

instance MyEq a => MyEq [a] where
  myEq [] [] = True
  myEq (x : xs) (y : ys) =
    case myEq x y of
      True -> myEq xs ys
      False -> False
  myEq _ _ = False

instance MyOrd a => MyOrd [a] where
  myCompare [] [] = EQ
  myCompare [] (_ : _) = LT
  myCompare (_ : _) [] = GT
  myCompare (x : xs) (y : ys) =
    case myCompare x y of
      EQ -> myCompare xs ys
      other -> other

data Pattern l = NonVarPat (l (Pattern l)) | VarPat Bool

instance (forall a. MyEq a => MyEq (l a)) => MyEq (Pattern l) where
  myEq (NonVarPat a) (NonVarPat b) = myEq a b
  myEq (VarPat a) (VarPat b) = myEq a b
  myEq _ _ = False

instance (forall a. MyEq a => MyEq (l a), forall a. MyOrd a => MyOrd (l a)) => MyOrd (Pattern l) where
  myCompare (NonVarPat a) (NonVarPat b) = myCompare a b
  myCompare (NonVarPat _) (VarPat _) = LT
  myCompare (VarPat _) (NonVarPat _) = GT
  myCompare (VarPat a) (VarPat b) = myCompare a b

data PatternRev l = NonVarPatRev (l (PatternRev l)) | VarPatRev Bool

instance (forall a. MyEq a => MyEq (l a)) => MyEq (PatternRev l) where
  myEq (NonVarPatRev a) (NonVarPatRev b) = myEq a b
  myEq (VarPatRev a) (VarPatRev b) = myEq a b
  myEq _ _ = False

instance (forall a. MyOrd a => MyOrd (l a), forall a. MyEq a => MyEq (l a)) => MyOrd (PatternRev l) where
  myCompare (NonVarPatRev a) (NonVarPatRev b) = myCompare a b
  myCompare (NonVarPatRev _) (VarPatRev _) = LT
  myCompare (VarPatRev _) (NonVarPatRev _) = GT
  myCompare (VarPatRev a) (VarPatRev b) = myCompare a b

cmpPat :: Pattern [] -> Pattern [] -> Ordering
cmpPat = myCompare

cmpPatRev :: PatternRev [] -> PatternRev [] -> Ordering
cmpPatRev = myCompare
"#;
        if let Err(errs) = check_source(
            "QuantifiedConstraints, FlexibleContexts, FlexibleInstances, UndecidableInstances",
            body,
        ) {
            let rendered: String = errs
                .iter()
                .map(|e| format!("{}:{}: {}", e.loc.line, e.loc.col, e.msg))
                .collect::<Vec<_>>()
                .join("\n");
            panic!("expected quantified Ord instance (hegg Pattern) to typecheck, got:\n{rendered}");
        }
    }

    #[test]
    fn th_lifted_string_list_e_respects_overloaded_strings() {
        let full = "{-# LANGUAGE NoImplicitPrelude, OverloadedStrings #-}\nmodule Test where\ndata Val = Val\nsplicedVal :: Val -> Val\nsplicedVal _ = Val\n";
        let (parsed, exts) = crate::syntax::parse_module_source(full, &[]).expect("parse failed");
        let ifaces = BTreeMap::new();
        let (mut renamed, _iface) = crate::rename::rename_module(parsed, &ifaces, &exts, false).expect("rename failed");

        let results = crate::th::replay_exps(
            "(ListE ((:) (LitE (CharL #82)) ((:) (LitE (CharL #83)) ((:) (LitE (CharL #65)) ([])))))",
            vec![Loc::default()],
        )
        .expect("replay_exps failed");
        let crate::th::SpliceResult::Exp(spliced) = results.into_iter().next().unwrap() else {
            panic!("expected Exp");
        };

        let mut replaced = false;
        for d in &mut renamed.decls {
            if let crate::syntax::ast::Decl::Fun { name, clauses, .. } = d {
                if name == "Test.splicedVal" || name == "splicedVal" {
                    clauses[0].rhs.body = crate::syntax::ast::Body::Plain(spliced.clone());
                    replaced = true;
                }
            }
        }
        assert!(replaced, "expected to splice TH expression into splicedVal");

        let make_checker = |overloaded_strings: bool| {
            let mut tc = Checker::new();
            tc.overloaded_strings = overloaded_strings;
            let from_string_scheme = Scheme {
                nvars: 1,
                names: vec!["a".into()],
                visible: Vec::new(),
                preds: vec![Pred {
                    class: "GHC.Internal.Data.String.IsString".into(),
                    args: vec![Ty::Gen(0)],
                }],
                ty: Ty::fun(Ty::list(Ty::con("GHC.Types.Char")), Ty::Gen(0)),
                lifted_vars: Vec::new(),
            };
            tc.env.classes.insert(
                "GHC.Internal.Data.String.IsString".into(),
                ClassInfo {
                    name: "GHC.Internal.Data.String.IsString".into(),
                    nparams: 1,
                    supers: Vec::new(),
                    methods: vec![("GHC.Internal.Data.String.fromString".into(), from_string_scheme.clone())],
                    defaults: Default::default(),
                    default_schemes: Default::default(),
                    dict_con: "GHC.Internal.Data.String.C:IsString".into(),
                    fundeps: Vec::new(),
                    minimal: crate::syntax::ast::Minimal::All(Vec::new()),
                },
            );
            tc.env.values.insert("GHC.Internal.Data.String.fromString".into(), from_string_scheme);
            tc.env.instances.push(env::InstInfo {
                class: "GHC.Internal.Data.String.IsString".into(),
                nvars: 0,
                ctx: Vec::new(),
                head: vec![Ty::con("Test.Val")],
                dict: "Test.$fIsStringVal".into(),
                kinds: Vec::new(),
                var_kinds: Vec::new(),
                is_safe_compiled: false,
                overlap: env::OverlapMode::None,
                is_orphan: false,
            });
            tc
        };

        if let Err(errs) = make_checker(true).check_module(&renamed) {
            let rendered: String = errs
                .0
                .iter()
                .map(|e| format!("{}:{}: {}", e.loc.line, e.loc.col, e.msg))
                .collect::<Vec<_>>()
                .join("\n");
            panic!("expected TH-lifted string ListE to typecheck under OverloadedStrings, got:\n{rendered}");
        }

        assert!(
            make_checker(false).check_module(&renamed).is_err(),
            "expected TH-lifted string ListE to fail at Val without OverloadedStrings"
        );
    }

    #[test]
    fn data_family_head_does_not_conflict_with_other_tycon_fundep() {
        let body = r#"
data Unit = Unit
data IntT = IntT
data EitherT a b = LeftT a | RightT b
data family Vec a
class Each i s t a b | s -> i a, t -> i b, s b -> t, t a -> s where
  eachId :: s -> s
instance Each (EitherT Unit Unit) (EitherT a a) (EitherT c c) a c where
  eachId x = x
instance Each IntT (Vec a) (Vec b) a b where
  eachId x = x
"#;
        if let Err(errs) = check_source("MultiParamTypeClasses, FunctionalDependencies, FlexibleInstances, TypeFamilies", body) {
            let rendered: String = errs
                .iter()
                .map(|e| format!("{}:{}: {}", e.loc.line, e.loc.col, e.msg))
                .collect::<Vec<_>>()
                .join("\n");
            panic!("expected generative data family fundep instance not to conflict with EitherT, got:\n{rendered}");
        }
    }

    #[test]
    fn polysemy_subsume_rank2_defers_incoherent_instance_for_given() {
        let body = r#"
infixr 0 $
($) :: (a -> b) -> a -> b
f $ x = f x

infixr 9 .
(.) :: (b -> c) -> (a -> b) -> a -> c
(f . g) x = f (g x)

data Union (r :: [(* -> *) -> * -> *]) (m :: * -> *) a = Union a
newtype Sem r a = Sem { runSem :: forall m. (forall x. Union r (Sem r) x -> m x) -> m a }

hoist :: (forall x. m x -> n x) -> Union r m a -> Union r n a
hoist _ (Union a) = Union a

hoistSem :: (forall x. Union r (Sem r) x -> Union r' (Sem r') x) -> Sem r a -> Sem r' a
hoistSem nat (Sem m) = Sem (\k -> m (k . nat))

class Member e r
class Raise r r'
instance {-# OVERLAPPING #-} Raise r r
instance (r' ~ (e ': r''), Raise r r'') => Raise r r'

class Subsume r r' where
  subsumeUnion :: Union r m a -> Union r' m a
instance Subsume '[] r where
  subsumeUnion (Union a) = Union a
instance (Member e r', Subsume r r') => Subsume (e ': r) r' where
  subsumeUnion (Union a) = Union a
instance {-# INCOHERENT #-} Raise r r' => Subsume r r' where
  subsumeUnion (Union a) = Union a

subsume_ :: forall r r' a. Subsume r r' => Sem r a -> Sem r' a
subsume_ = hoistSem $ hoist subsume_ . subsumeUnion

class Subsume r r' => SubWrap r r'
subsumeViaSuper :: forall r r' a. SubWrap r r' => Sem r a -> Sem r' a
subsumeViaSuper = hoistSem $ hoist subsume_ . subsumeUnion
"#;
        if let Err(errs) = check_source(
            "DataKinds, FlexibleContexts, FlexibleInstances, GADTs, KindSignatures, MultiParamTypeClasses, PolyKinds, RankNTypes, ScopedTypeVariables, StarIsType, TypeOperators, UndecidableInstances",
            body,
        ) {
            let rendered: String = errs
                .iter()
                .map(|e| format!("{}:{}: {}", e.loc.line, e.loc.col, e.msg))
                .collect::<Vec<_>>()
                .join("\n");
            panic!("expected polysemy subsume_ and superclass given variant to typecheck, got:\n{rendered}");
        }
    }

    #[test]
    fn autodocodec_gadt_coercible_wildcard_partner_resolves_in_alt() {
        let full = r#"{-# LANGUAGE NoImplicitPrelude, DataKinds, FlexibleContexts, FlexibleInstances, GADTs, KindSignatures, MonoLocalBinds, MultiParamTypeClasses, PartialTypeSignatures, RankNTypes, RoleAnnotations, ScopedTypeVariables, StarIsType #-}
module GHC.Types where

class Coercible a b
coerce :: Coercible a b => a -> b
coerce = coerce

type role HashMap nominal representational
data HashMap k v = HM k v

newtype Parser a = Parser { runParser :: forall f r. (a -> f r) -> f r }
data Res = Res

emptyParser :: Parser a
emptyParser = emptyParser

class FromJSONKey k where
  fromKey :: k -> k

class ToJSONKey k where
  toKey :: k -> k

class FromJSON1 f where
  liftParse :: (a -> Parser a) -> Parser (f a)

class ToJSON1 f where
  liftTo :: (a -> Res) -> f a -> Res

instance FromJSONKey k => FromJSON1 (HashMap k) where
  liftParse _ = emptyParser

instance ToJSONKey k => ToJSON1 (HashMap k) where
  liftTo f (HM _ v) = f v

data ValueCodec a b where
  HashMapCodec ::
    (FromJSONKey k, ToJSONKey k, Coercible a (HashMap k v), Coercible b (HashMap k v)) =>
    ValueCodec v v -> ValueCodec a b

decodeCodec :: ValueCodec a b -> Parser b
decodeCodec codec = case codec of
  HashMapCodec c -> coerce (liftParse (\_ -> decodeCodec c) :: Parser (HashMap _ _))

encodeCodec :: ValueCodec a b -> a -> Res
encodeCodec codec val = case codec of
  HashMapCodec c -> liftTo (encodeCodec c) (coerce val :: HashMap _ _)

useMap :: HashMap k v -> Res
useMap _ = Res

encodeOnlyCoerce :: ValueCodec a b -> a -> Res
encodeOnlyCoerce codec val = case codec of
  HashMapCodec _ -> useMap (coerce val :: HashMap _ _)
"#;
        let (parsed, exts) = crate::syntax::parse_module_source(full, &[]).expect("parse failed");
        let ifaces = BTreeMap::new();
        let (renamed, _iface) = crate::rename::rename_module(parsed, &ifaces, &exts, false).expect("rename failed");
        let mut tc = Checker::new();
        tc.scoped_type_variables = exts.is_on("ScopedTypeVariables");
        tc.mono_local_binds = exts.is_on("MonoLocalBinds");
        tc.flexible_instances = exts.is_on("FlexibleInstances");
        if let Err(errs) = tc.check_module(&renamed) {
            let rendered: String = errs
                .0
                .iter()
                .map(|e| format!("{}:{}: {}", e.loc.line, e.loc.col, e.msg))
                .collect::<Vec<_>>()
                .join("\n");
            panic!("expected autodocodec HashMapCodec wildcards to resolve via Coercible partner, got:\n{rendered}");
        }
    }

    #[test]
    fn closed_type_family_nat_recursion_does_not_partial_reduce() {
        use crate::rename::iface::{EntKind, Entity, GName, Iface};
        let full = r#"{-# LANGUAGE NoImplicitPrelude, DataKinds, EmptyDataDecls, KindSignatures, PolyKinds, TypeFamilies, TypeOperators, UndecidableInstances #-}
module Test where
import GHC.Internal.TypeNats (Nat, type (-))

data Proxy a = Proxy
type family Err (n :: Nat) :: k

type family Index' (n :: Nat) (l :: [k]) (l2 :: [k]) :: k where
  Index' 0 (x ': _)  _  = x
  Index' n (_ ': xs) l2 = Index' (n - 1) xs l2
  Index' n '[]       l2 = Err n

type family Index (n :: Nat) (l :: [k]) :: k where
  Index n l = Index' n l l

check0 :: Proxy (Index 0 '[a, b]) -> Proxy a
check0 p = p

check1 :: Proxy (Index 1 '[b, a]) -> Proxy a
check1 p = p

check2 :: Proxy (Index 2 '[c, b, a]) -> Proxy a
check2 p = p

checkOob :: Proxy (Index 3 '[b, a]) -> Proxy (Err 1)
checkOob p = p
"#;
        let (parsed, exts) = crate::syntax::parse_module_source(full, &[]).expect("parse failed");
        let mut ifaces = BTreeMap::new();
        let mut fixities = BTreeMap::new();
        fixities.insert(
            GName::new("GHC.Internal.TypeNats", "-"),
            (crate::syntax::ast::Assoc::Left, 6),
        );
        ifaces.insert(
            "GHC.Internal.TypeNats".to_string(),
            Iface {
                module: "GHC.Internal.TypeNats".to_string(),
                exports: vec![
                    Entity {
                        kind: EntKind::TyCon,
                        global: GName::new("GHC.Internal.TypeNats", "Nat"),
                        subs: vec![],
                        fields: vec![],
                    },
                    Entity {
                        kind: EntKind::TyCon,
                        global: GName::new("GHC.Internal.TypeNats", "-"),
                        subs: vec![],
                        fields: vec![],
                    },
                ],
                fixities,
                patsyns: BTreeMap::new(),
                no_selectors: Vec::new(),
                trust: Default::default(),
                deprecations: BTreeMap::new(),
            },
        );
        let (renamed, _iface) =
            crate::rename::rename_module(parsed, &ifaces, &exts, false).expect("rename failed");
        let mut tc = Checker::new();
        tc.register_family("GHC.Internal.TypeNats.-", 2, false, false);
        if let Err(errs) = tc.check_module(&renamed) {
            let rendered: String = errs
                .0
                .iter()
                .map(|e| format!("{}:{}: {}", e.loc.line, e.loc.col, e.msg))
                .collect::<Vec<_>>()
                .join("\n");
            panic!("expected closed type family Nat recursion (variant Index') to typecheck, got:\n{rendered}");
        }
    }

    #[test]
    fn view_pattern_in_do_bind_irrefutable_no_monadfail() {
        let irref_base = r#"{-# LANGUAGE NoImplicitPrelude, ViewPatterns #-}
module Base where

newtype Identity a = Identity a
data Box a = MkBox a

(>>=) :: Identity a -> (a -> Identity b) -> Identity b
Identity x >>= f = f x

toList :: Box a -> [a]
toList (MkBox x) = [x]

idFn :: a -> a
idFn x = x

mkPair :: a -> (a, a)
mkPair x = (x, x)

irref :: Identity (Box a) -> Identity ([a], a, [a], [a])
irref m = do
  (toList -> xs) <- m
  (idFn -> (idFn -> y)) <- Identity xs
  (mkPair -> (p, q)) <- Identity y
  MkBox (idFn -> z) <- m
  Identity (xs, z, p, q)
"#;
        let (parsed, exts) = crate::syntax::parse_module_source(irref_base, &[]).expect("parse failed");
        let ifaces = BTreeMap::new();
        let (renamed, _) =
            crate::rename::rename_module(parsed, &ifaces, &exts, false).expect("rename failed");
        let mut tc = Checker::new();
        if let Err(errs) = tc.check_module(&renamed) {
            let rendered: String = errs
                .0
                .iter()
                .map(|e| format!("{}:{}: {}", e.loc.line, e.loc.col, e.msg))
                .collect::<Vec<_>>()
                .join("\n");
            panic!("expected irrefutable view pattern in do-bind to typecheck without MonadFail, got:\n{rendered}");
        }

        // A refutable view pattern in a do-bind must still require `fail`.
        let refut_base = r#"{-# LANGUAGE NoImplicitPrelude, ViewPatterns #-}
module Base where

newtype Identity a = Identity a
data Maybe a = Nothing | Just a

(>>=) :: Identity a -> (a -> Identity b) -> Identity b
Identity x >>= f = f x

idFn :: a -> a
idFn x = x

refut :: Identity (Maybe a) -> Identity a
refut m = do
  (idFn -> Just x) <- m
  Identity x
"#;
        let (parsed, exts) = crate::syntax::parse_module_source(refut_base, &[]).expect("parse failed");
        let (renamed, _) =
            crate::rename::rename_module(parsed, &ifaces, &exts, false).expect("rename failed");
        let mut tc = Checker::new();
        assert!(
            tc.check_module(&renamed).is_err(),
            "expected refutable view pattern in do-bind to require fail"
        );

        // Same under RebindableSyntax (desugared by Renamer::is_irrefutable_pat).
        let irref_rebind = r#"
newtype Identity a = Identity a
data Box a = MkBox a

(>>=) :: Identity a -> (a -> Identity b) -> Identity b
Identity x >>= f = f x

toList :: Box a -> [a]
toList (MkBox x) = [x]

irref :: Identity (Box a) -> Identity [a]
irref m = do
  (toList -> xs) <- m
  Identity xs
"#;
        if let Err(errs) = check_source("RebindableSyntax, ViewPatterns", irref_rebind) {
            let rendered: String = errs
                .iter()
                .map(|e| format!("{}:{}: {}", e.loc.line, e.loc.col, e.msg))
                .collect::<Vec<_>>()
                .join("\n");
            panic!("expected irrefutable view pattern under RebindableSyntax to typecheck without fail, got:\n{rendered}");
        }

        let refut_rebind = r#"{-# LANGUAGE NoImplicitPrelude, RebindableSyntax, ViewPatterns #-}
module Test where
newtype Identity a = Identity a
data Maybe a = Nothing | Just a
(>>=) :: Identity a -> (a -> Identity b) -> Identity b
Identity x >>= f = f x
idFn :: a -> a
idFn x = x
refut :: Identity (Maybe a) -> Identity a
refut m = do
  (idFn -> Just x) <- m
  Identity x
"#;
        let (parsed, exts) = crate::syntax::parse_module_source(refut_rebind, &[]).expect("parse failed");
        assert!(
            crate::rename::rename_module(parsed, &ifaces, &exts, false).is_err(),
            "expected refutable view pattern under RebindableSyntax to require fail in scope"
        );
    }

    #[test]
    fn operator_sections_with_rankn_parameters() {
        let body = r#"
data Bool = False | True

class MyFunctor f where
  myFmap :: (a -> b) -> f a -> f b

newtype Id a = Id { runId :: a }
instance MyFunctor Id where
  myFmap f (Id x) = Id (f x)

type Lens' s a = forall f. MyFunctor f => (a -> f a) -> s -> f s

data TCState = TCState { stFlag :: Bool }

stFlagLens :: Lens' TCState Bool
stFlagLens f s = myFmap (\b -> TCState b) (f (stFlag s))

setLens :: Lens' s a -> a -> s -> s
setLens l a s = runId (l (\_ -> Id a) s)

setLensFlip :: a -> Lens' s a -> s -> s
setLensFlip a l s = setLens l a s

secLeft :: Bool -> TCState -> TCState
secLeft = (stFlagLens `setLens`)

secLeftInferred = (stFlagLens `setLens`)

useLeft :: TCState -> TCState
useLeft = (stFlagLens `setLens`) True

secRight :: Bool -> TCState -> TCState
secRight = (`setLensFlip` stFlagLens)

secRightInferred = (`setLensFlip` stFlagLens)

useRight :: TCState -> TCState
useRight = (`setLensFlip` stFlagLens) True

higherOrder :: (Bool -> TCState -> TCState) -> TCState -> TCState
higherOrder f s = f True s

testExpectedLeft :: TCState -> TCState
testExpectedLeft = higherOrder (stFlagLens `setLens`)

testExpectedRight :: TCState -> TCState
testExpectedRight = higherOrder (`setLensFlip` stFlagLens)

consLeft :: [Bool] -> [Bool]
consLeft = (True :)

consRight :: Bool -> [Bool]
consRight = (: [])
"#;
        if let Err(errs) = check_source("RankNTypes, ScopedTypeVariables", body) {
            let rendered: String = errs
                .iter()
                .map(|e| format!("{}:{}: {}", e.loc.line, e.loc.col, e.msg))
                .collect::<Vec<_>>()
                .join("\n");
            panic!("expected left/right sections with rank-N parameters to typecheck, got:\n{rendered}");
        }
    }

    #[test]
    fn polykinded_class_instances_distinguished_by_applied_data_kind() {
        let pragmas = "DataKinds, FlexibleContexts, FlexibleInstances, GADTs, KindSignatures, PolyKinds, ScopedTypeVariables, StarIsType, TypeOperators, UndecidableInstances";
        let body = r#"
data Proxy a = Proxy
data Int = I
data Bool = False | True

infixr 5 :&&:
data LoT k where
  LoT0   ::                LoT *
  (:&&:) :: k -> LoT ks -> LoT (k -> ks)

data SLoT :: forall k. LoT k -> * where
  SLoT0 :: SLoT 'LoT0
  SLoTA :: Proxy t -> SLoT ts -> SLoT (t ':&&: ts)

class SForLoT (l :: LoT k) where
  slot :: SLoT l
instance (l ~ 'LoT0) => SForLoT (l :: LoT *) where
  slot = SLoT0
instance (l ~ (t ':&&: ts), SForLoT ts) => SForLoT (l :: LoT (k -> k')) where
  slot = SLoTA Proxy slot

slot0 :: SLoT 'LoT0
slot0 = slot

slot1 :: SLoT (Int ':&&: 'LoT0)
slot1 = slot

slot2 :: SLoT (Int ':&&: Bool ':&&: 'LoT0)
slot2 = slot

-- Overlapping polykinded instances: `LoT *` is strictly more specific than `LoT k`.
class TagLoT (l :: LoT k) where
  tagLoT :: Proxy l -> Bool
instance {-# OVERLAPPABLE #-} TagLoT (l :: LoT k) where
  tagLoT _ = False
instance {-# OVERLAPPING #-} TagLoT (l :: LoT *) where
  tagLoT _ = True

tag0 :: Bool
tag0 = tagLoT (Proxy :: Proxy 'LoT0)

tag1 :: Bool
tag1 = tagLoT (Proxy :: Proxy (Int ':&&: 'LoT0))
"#;
        if let Err(errs) = check_source(pragmas, body) {
            let rendered: String = errs
                .iter()
                .map(|e| format!("{}:{}: {}", e.loc.line, e.loc.col, e.msg))
                .collect::<Vec<_>>()
                .join("\n");
            panic!("expected polykinded instances (SForLoT & TagLoT) to typecheck, got:\n{rendered}");
        }

        // Genuine duplicate with identical applied data kind must still be rejected.
        let dup_body = r#"
data LoT k where
  LoT0 :: LoT *
class C (l :: LoT k) where
  c :: ()
instance C (l :: LoT *) where
  c = ()
instance C (m :: LoT *) where
  c = ()
"#;
        let errs = check_source(pragmas, dup_body)
            .expect_err("expected genuine duplicate polykinded instance to be rejected");
        let rendered: String = errs.iter().map(|e| e.msg.as_str()).collect::<Vec<_>>().join("\n");
        assert!(
            rendered.contains("Duplicate instance declaration"),
            "expected duplicate instance error, got:\n{rendered}"
        );
    }

    #[test]
    fn variant_mapnub_given_family_equality_does_not_oscillate() {
        let body = r#"
data Nat = Z | S Nat
data Bool = False | True
data V (xs :: [*]) = MkV

infixr 9 .
(.) :: (b -> c) -> (a -> b) -> a -> c
(.) f g x = f (g x)

type family IndexesOf' (n :: Nat) (a :: k) (l :: [k]) :: [Nat] where
  IndexesOf' n a '[]       = '[]
  IndexesOf' n a (a ': xs) = n ': IndexesOf' ('S n) a xs
  IndexesOf' n a (x ': xs) = IndexesOf' ('S n) a xs

type family IndexesOf (a :: k) (l :: [k]) :: [Nat] where
  IndexesOf x xs = IndexesOf' 'Z x xs

type family ReplaceN (n :: Nat) (x :: k) (l :: [k]) :: [k] where
  ReplaceN n x '[]            = '[]
  ReplaceN 'Z x (y ': xs)     = x ': xs
  ReplaceN ('S n) x (y ': xs) = y ': ReplaceN n x xs

type family ReplaceNS (ns :: [Nat]) (x :: k) (l :: [k]) :: [k] where
  ReplaceNS '[] x l       = l
  ReplaceNS (n ': ns) x l = ReplaceNS ns x (ReplaceN n x l)

type family Reverse' (l :: [k]) (acc :: [k]) :: [k] where
  Reverse' '[] acc       = acc
  Reverse' (x ': xs) acc = Reverse' xs (x ': acc)

type family Reverse (l :: [k]) :: [k] where
  Reverse l = Reverse' l '[]

type family Elem (a :: k) (l :: [k]) :: Bool where
  Elem a '[]       = 'False
  Elem a (a ': xs) = 'True
  Elem a (x ': xs) = Elem a xs

type family If (c :: Bool) (t :: k) (f :: k) :: k where
  If 'True  t f = t
  If 'False t f = f

type family Nub' (l :: [k]) (acc :: [k]) :: [k] where
  Nub' '[] acc       = acc
  Nub' (x ': xs) acc = If (Elem x acc) (Nub' xs acc) (Nub' xs (x ': acc))

type family Nub (l :: [k]) :: [k] where
  Nub xs = Reverse (Nub' xs '[])

class MapVariant a b (cs :: [*]) where
  mapVariant :: (a -> b) -> V cs -> V (ReplaceNS (IndexesOf a cs) b cs)

class LiftVariant' (xs :: [*]) (ys :: [*]) where
  liftVariant' :: V xs -> V ys

type LiftVariant xs ys = LiftVariant' xs ys

nubVariant :: LiftVariant xs (Nub xs) => V xs -> V (Nub xs)
nubVariant = liftVariant'

mapNubVariant
  :: ( MapVariant a b cs
     , ds ~ ReplaceNS (IndexesOf a cs) b cs
     , rs ~ Nub ds
     , LiftVariant ds rs
     )
  => (a -> b) -> V cs -> V rs
mapNubVariant f = nubVariant . mapVariant f
"#;
        if let Err(errs) = check_source(
            "ConstraintKinds, DataKinds, FlexibleContexts, FlexibleInstances, KindSignatures, MultiParamTypeClasses, PolyKinds, ScopedTypeVariables, TypeFamilies, TypeOperators, UndecidableInstances",
            body,
        ) {
            let rendered: String = errs
                .iter()
                .map(|e| format!("{}:{}: {}", e.loc.line, e.loc.col, e.msg))
                .collect::<Vec<_>>()
                .join("\n");
            panic!("expected variant mapNubVariant to typecheck without given-family oscillation, got:\n{rendered}");
        }
    }

    #[test]
    fn unsatisfiable_given_entails_any_wanted_and_rejects_without_given() {
        let ok_src = r#"{-# LANGUAGE NoImplicitPrelude, AllowAmbiguousTypes, DataKinds, FlexibleContexts, FlexibleInstances, KindSignatures, PolyKinds, ScopedTypeVariables, UndecidableInstances #-}
module GHC.TypeError where

data Msg = M1 | M2

class Unsatisfiable (msg :: Msg) where
  unsatisfiableLifted :: a

unsatisfiable :: Unsatisfiable msg => a
unsatisfiable = unsatisfiableLifted

-- Exact kdl-hs-1.2.2 `NoBind` pattern: `unsatisfiable` has an unconstrained `msg0`.
class NoBind a where
  bindOp :: a

instance Unsatisfiable 'M1 => NoBind a where
  bindOp = unsatisfiable

-- Explicit different message under an `Unsatisfiable` given.
wantM2 :: Unsatisfiable 'M2 => a
wantM2 = unsatisfiableLifted

rethrow :: Unsatisfiable 'M1 => a
rethrow = wantM2

-- Arbitrary wanted class constraint and missing superclass under an `Unsatisfiable` given.
class Other a where
  otherVal :: a

useOther :: Unsatisfiable 'M1 => a
useOther = otherVal

class Super a where
  superVal :: a

class Super a => Sub a where
  subVal :: a

data Ghost = Ghost

instance Unsatisfiable 'M1 => Sub Ghost where
  subVal = unsatisfiable

-- Superclass `Unsatisfiable` given.
class Unsatisfiable 'M1 => Impossible a

fromSuper :: Impossible a => a
fromSuper = otherVal

fromSuperUnsat :: Impossible a => b
fromSuperUnsat = unsatisfiable
"#;
        let (parsed, exts) = crate::syntax::parse_module_source(ok_src, &[]).expect("parse failed");
        let ifaces = BTreeMap::new();
        let (renamed, _) =
            crate::rename::rename_module(parsed, &ifaces, &exts, false).expect("rename failed");
        let mut tc = Checker::new();
        tc.scoped_type_variables = exts.is_on("ScopedTypeVariables");
        tc.flexible_instances = exts.is_on("FlexibleInstances");
        if let Err(errs) = tc.check_module(&renamed) {
            let rendered: String = errs
                .0
                .iter()
                .map(|e| format!("{}:{}: {}", e.loc.line, e.loc.col, e.msg))
                .collect::<Vec<_>>()
                .join("\n");
            panic!("expected Unsatisfiable given to entail all wanteds, got:\n{rendered}");
        }

        // Without an `Unsatisfiable` given in scope, `unsatisfiable` must still fail.
        let bad_src = r#"{-# LANGUAGE NoImplicitPrelude, AllowAmbiguousTypes, DataKinds, KindSignatures, PolyKinds #-}
module GHC.TypeError where

data Msg = M1

class Unsatisfiable (msg :: Msg) where
  unsatisfiableLifted :: a

unsatisfiable :: Unsatisfiable msg => a
unsatisfiable = unsatisfiableLifted

bad :: a
bad = unsatisfiable
"#;
        let (parsed, exts) = crate::syntax::parse_module_source(bad_src, &[]).expect("parse failed");
        let (renamed, _) =
            crate::rename::rename_module(parsed, &ifaces, &exts, false).expect("rename failed");
        let mut tc = Checker::new();
        assert!(
            tc.check_module(&renamed).is_err(),
            "expected `unsatisfiable` without an `Unsatisfiable` given to fail typechecking"
        );
    }
}

/// GHC.Prim's boxed unlifted types and their arities: each has kind `.. -> UnliftedType`.
pub(super) const UNLIFTED_PRIM_TYCONS: &[(&str, u32)] = &[
    ("Array#", 1),
    ("MutableArray#", 2),
    ("SmallArray#", 1),
    ("SmallMutableArray#", 2),
    ("ByteArray#", 0),
    ("MutableByteArray#", 1),
    ("MutVar#", 2),
    ("TVar#", 2),
    ("MVar#", 2),
    ("IOPort#", 2),
    ("ThreadId#", 0),
    ("Weak#", 1),
    ("StableName#", 1),
    ("Compact#", 0),
    ("PromptTag#", 1),
    ("StackSnapshot#", 0),
];
