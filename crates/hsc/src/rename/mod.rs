//! The renamer: resolves every identifier to its binding site, applies operator
//! fixities, and computes the module's interface.
//!
//! Naming convention after renaming:
//! - a top-level entity of module `M` is `QName { qual: Some("M"), name }`, except
//!   that top-level binding sites keep their occurrence name;
//! - a local binder is `QName { qual: None, name: "x%N" }`, where `%` cannot occur in
//!   a Haskell identifier, so locals never clash with source names;
//! - built-in syntax (`()`, `[]`, `:`, tuples, `->`) is qualified with `Builtin`.

pub mod fixity;
pub mod iface;
mod quote;
mod unused;

use crate::fx::{FxHashMap as HashMap, FxHashSet as HashSet};
use std::collections::BTreeMap;

use crate::diagnostic::one_edit_apart;
use crate::syntax::ast::*;
use crate::syntax::extensions::{Extensions, SafeMode};
use fixity::{resolve, Tk};
use iface::{EntKind, Entity, GName, Iface, PatSynDef, Trust};

/// The module users import implicitly.
pub const PRELUDE: &str = "Prelude";
/// The module where the Prelude's definitions live.
pub const BASE: &str = "Base";
/// Pseudo-module qualifying built-in syntax.
pub const BUILTIN: &str = "Builtin";

/// Strips internal driver package/home suffixes (`_pkg_...`, `_home`) for user-facing messages.
pub(crate) fn display_module_name(name: &str) -> &str {
    let name = name.split_once("_pkg_").map_or(name, |(base, _)| base);
    name.strip_suffix("_home").unwrap_or(name)
}

#[derive(Debug, Clone)]
pub struct RnError {
    pub loc: Loc,
    pub msg: String,
}

#[derive(Debug)]
pub struct RnErrors(pub Vec<RnError>);

impl From<RnError> for RnErrors {
    fn from(err: RnError) -> Self {
        Self(vec![err])
    }
}

type RR<T> = Result<T, RnError>;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Ns {
    Value,
    Type,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum BindMode {
    /// Top-level binding site: the occurrence name is kept.
    Top,
    /// A new local binder with a fresh unique name.
    Fresh,
    /// A binder that was already introduced by a binding group.
    Existing,
}

pub fn is_builtin_con(name: &str) -> bool {
    name == "()" || name == "[]" || name == ":" || name.starts_with("(,") || name.starts_with("(#_")
}

pub fn is_builtin_tycon(name: &str) -> bool {
    name == "()" || name == "[]" || name == "->" || name == "~" || name == "~~" || name.starts_with("(,") || name.starts_with("(#,") || name.starts_with("(#|")
}

/// Constructor-like names (constructors, `:`, built-in syntax).
pub(crate) fn is_con_name(name: &str) -> bool {
    name.starts_with(':')
        || name.starts_with('(')
        || name.starts_with('[')
        || name.chars().next().is_some_and(|c| c.is_uppercase())
}

fn builtin(name: &str, loc: Loc) -> QName {
    let _ = loc;
    QName {
        qual: Some(BUILTIN.to_string()),
        name: name.to_string(),
    }
}

/// Incrementally maintained global rename tables shared immutably across modules in a session,
/// avoiding O(M^2) rebuilding and deep-cloning of fixities, NoFieldSelectors, and pattern synonyms.
pub struct RenameIndex {
    pub fixities: HashMap<GName, (Assoc, u8)>,
    pub no_selectors: HashSet<GName>,
    pub patsyns: HashMap<GName, PatSynDef>,
    pub deprecations: HashMap<(GName, bool), String>,
}

impl Default for RenameIndex {
    fn default() -> Self {
        let mut fixities = HashMap::default();
        fixities.insert(GName::new(BUILTIN, ":"), (Assoc::Right, 5));
        // The promoted cons in types (`x ': xs`, or `x : xs` with DataKinds) associates as `:` does.
        fixities.insert(GName::new(BUILTIN, "':"), (Assoc::Right, 5));
        Self {
            fixities,
            no_selectors: HashSet::default(),
            patsyns: HashMap::default(),
            deprecations: HashMap::default(),
        }
    }
}

impl RenameIndex {
    pub fn from_ifaces(ifaces: &BTreeMap<String, Iface>) -> Self {
        let mut idx = Self::default();
        for iface in ifaces.values() {
            idx.add_iface(iface, false);
        }
        idx
    }

    /// Incorporates `iface` into the index. When `replacing` is true (a full module replacing its
    /// `.hs-boot` interface), stale entries from `iface.module` are pruned first.
    pub fn add_iface(&mut self, iface: &Iface, replacing: bool) {
        if replacing {
            self.remove_module(&iface.module);
        }
        for (g, f) in &iface.fixities {
            self.fixities.insert(g.clone(), *f);
        }
        for g in &iface.no_selectors {
            self.no_selectors.insert(g.clone());
        }
        for (g, d) in &iface.patsyns {
            self.patsyns.insert(g.clone(), d.clone());
        }
        for (k, msg) in &iface.deprecations {
            self.deprecations.insert(k.clone(), msg.clone());
        }
    }

    pub fn remove_module(&mut self, module: &str) {
        self.fixities.retain(|g, _| g.module != module);
        self.no_selectors.retain(|g| g.module != module);
        self.patsyns.retain(|g, _| g.module != module);
        self.deprecations.retain(|(g, _), _| g.module != module);
    }
}

pub struct Renamer<'a> {
    module: String,
    /// Original source name of `module` before internal `_pkg_` disambiguation (equals `module` otherwise).
    real_module: String,
    ifaces: &'a BTreeMap<String, Iface>,
    imported: &'a RenameIndex,
    own_fixities: HashMap<GName, (Assoc, u8)>,
    /// RebindableSyntax: literals, negation, `if` and literal patterns use the names in scope.
    rebindable: bool,
    partial_type_signatures: bool,
    named_wildcards: bool,
    data_kinds: bool,
    reject_expr_tyapp: bool,
    report_unticked_promotions: bool,
    warnings: Vec<(Loc, String, crate::diagnostic::Warning)>,
    empty_data_decls: bool,
    /// Fixities declared for local operators (`where infixl 3 <!>`), by their unique local name.
    local_fixities: HashMap<String, (Assoc, u8)>,
    vals: HashMap<String, Vec<Entity>>,
    types: HashMap<String, Vec<Entity>>,
    qvals: HashMap<(String, String), Vec<Entity>>,
    qtypes: HashMap<(String, String), Vec<Entity>>,
    /// Top-level entities defined by this module, with their sub-entities.
    own: Vec<Entity>,
    /// Constructors of local `data instance` declarations, keyed by their data family's global name.
    family_subs: HashMap<GName, Vec<Entity>>,
    /// Stack of local scopes: occurrence name to unique name.
    locals: Vec<HashMap<String, String>>,
    counter: usize,
    /// Binders seen so far in the pattern group being renamed (for duplicate detection).
    pat_seen: Option<HashSet<String>>,
    /// The depth of quotations being renamed (see `value_ref`).
    in_quote: usize,
    /// Stack of quotation kinds currently entered: `true` for typed `[|| .. ||]`, `false` for
    /// untyped quotations (`[| .. |]`, `[e| .. |]`, `[d| .. |]`, `[p| .. |]`, `[t| .. |]`).
    quote_is_typed: Vec<bool>,
    /// True while resolving a Template Haskell name quote (`'x`, `''T`).
    in_name_quote: bool,
    /// The Template Haskell level: a quotation raises it, a splice lowers it.
    stage: i32,
    /// Locals bound inside a quotation, with the level of their binding: a nested quotation
    /// (under a splice) at that same level refers to them by name, not by their value. A
    /// top-level splice is level -1, so a quotation in it is level 0.
    quote_locals: HashMap<String, i32>,
    /// Top-level declarations of the host module's current declaration group when compiling an
    /// expression splice module (`HscSplice*`), visible inside quotations (`stage > 0`) and name
    /// quotes (`'x`, `''T`).
    host_scope: Option<&'a HostQuoteScope>,
    own_patsyns: HashMap<GName, PatSynDef>,
    duplicate_record_fields: bool,
    disambiguate_record_fields: bool,
    field_selectors: bool,
    static_min_local_depth: Option<usize>,
    own_no_selectors: HashSet<GName>,
    warn_duplicate_exports: bool,
    /// Optional `-Wunused-*` tracker; `None` when no unused warnings are enabled (zero overhead).
    unused: Option<Box<unused::UnusedTracker>>,
    /// Renaming a `.hs-boot` file: signatures declare values without bindings.
    boot: bool,
    /// Explicit Safe Haskell mode for this module.
    safe_mode: SafeMode,
    /// Whether full TemplateHaskell (not just TemplateHaskellQuotes) is active.
    template_haskell: bool,
    /// Set when a module with no explicit Safe Haskell mode uses an unsafe feature or import.
    inferred_unsafe: bool,
    /// ScopedTypeVariables is enabled in the module being renamed.
    scoped_type_variables: bool,
    /// Scoped type variables currently in scope (from signatures, patterns, class/instance heads).
    scoped_tyvars: Vec<String>,
    /// Top-level signature scoped type variables by binding occurrence name.
    top_sig_tyvars: HashMap<String, Vec<String>>,
}

/// Top-level entities and fixities of the host module's current declaration group, passed to
/// the renamer when compiling an expression splice module (`HscSplice*`). Under GHC's Template
/// Haskell staging rules, declarations in the same declaration group cannot be evaluated at
/// splice time (stage -1), but ARE in scope inside quotations (`stage > 0`) and name quotes
/// (`'x`, `''T`).
#[derive(Clone, Default)]
pub(crate) struct HostQuoteScope {
    pub module: String,
    pub vals: HashMap<String, Vec<Entity>>,
    pub types: HashMap<String, Vec<Entity>>,
    pub qvals: HashMap<(String, String), Vec<Entity>>,
    pub qtypes: HashMap<(String, String), Vec<Entity>>,
    pub fixities: HashMap<GName, (Assoc, u8)>,
    pub no_selectors: HashSet<GName>,
}

impl HostQuoteScope {
    fn add_entity(&mut self, e: Entity, unqualified: bool, qualifier: Option<&str>) {
        let is_value = e.kind.is_value();
        let occ = e.occ().to_string();
        if unqualified {
            let map = if is_value { &mut self.vals } else { &mut self.types };
            merge_entity(map.entry(occ.clone()).or_default(), e.clone());
        }
        if let Some(q) = qualifier {
            let map = if is_value { &mut self.qvals } else { &mut self.qtypes };
            merge_entity(map.entry((q.to_string(), occ)).or_default(), e);
        }
    }
}

/// Renames a module against the interfaces of its imports.
/// The prefix of a rewrite rule's binding name: `$rule%<index>%<activation>`, the activation
/// being `A` (always), `F<n>` (from phase n), `B<n>` (before phase n) or `N` (never).
pub const RULE_PREFIX: &str = "$rule%";

/// A rewrite rule as a top-level binding: its binders are the parameters (with their
/// signatures), its body the list of its two sides.
/// An activation as rule and inline marker names end: `A`, `F<n>`, `B<n>` or `N`.
fn activation_code(a: crate::syntax::ast::Activation) -> String {
    use crate::syntax::ast::Activation;
    match a {
        Activation::Always => "A".to_string(),
        Activation::From(n) => format!("F{n}"),
        Activation::Before(n) => format!("B{n}"),
        Activation::Never => "N".to_string(),
    }
}

/// INLINE markers encode LHS arity as `I<n>`. Plain `I` is for generated bindings
/// with no source equation, such as an instance dictionary builder.
pub(crate) fn inline_marker_name(
    id: usize, target: &str, inline: bool, act: crate::syntax::ast::Activation, arity: Option<usize>,
) -> String {
    let kind = match (inline, arity) {
        (true, Some(n)) => format!("I{n}"),
        (true, None) => "I".into(),
        (false, _) => "N".into(),
    };
    format!("{RULE_PREFIX}inl{id}%{target}%{kind}%{}", activation_code(act))
}

/// The marker target of a method still inside a parameterised dictionary.
pub(crate) fn inline_field_target(dict: &str, index: usize) -> String {
    format!("{dict}%inlineField{index}")
}

fn inline_binding(i: usize, target: &str, p: &crate::syntax::ast::InlinePragma, arity: usize) -> Decl {
    use crate::syntax::ast::{Body, Clause, Expr, Lit, Rhs};
    let body = Expr::Lit(Lit::Char('i'), p.loc);
    Decl::Fun {
        name: inline_marker_name(i, target, p.inline, p.activation, Some(arity)),
        clauses: vec![Clause { pats: Vec::new(), rhs: Rhs { body: Body::Plain(body), wheres: Vec::new() }, loc: p.loc, end: p.loc }],
        loc: p.loc,
    }
}

fn rule_binding(i: usize, r: crate::syntax::ast::Rule) -> Decl {
    use crate::syntax::ast::{Body, Clause, Expr, Pat, QName, Rhs, Type};
    let act = activation_code(r.activation);
    let mut pats = Vec::new();
    let mut wheres = Vec::new();
    for (v, ty) in r.binders {
        match ty {
            // A binder of a polymorphic (rank-2) type, as `g` of "and/build"
            // (`forall (g :: forall b. (Bool -> b -> b) -> b -> b) . and (build g) = ..`), cannot
            // be checked as a parameter: it is declared with its signature in a `where`, bound
            // to itself (`g = g`, of any type), and `extract_rules` takes `let g = g` for a
            // variable of the rule.
            Some(mut t @ Type::Forall { .. }) => {
                // Free type variables in a rule binder's rank-2 signature (such as `a` in
                // `forall (g :: forall b. (a -> b -> b) -> b -> b)`) are implicitly quantified
                // by the rule: bind them here so the local `where` signature checks.
                let mut free = Vec::new();
                t.extend_variable_scope(&mut free);
                if !free.is_empty() {
                    if let Type::Forall { binders, .. } = &mut t {
                        let extra = free.into_iter().map(|name| TyVarBind { name, kind: None, inferred: false });
                        binders.splice(0..0, extra);
                    }
                }
                wheres.push(Decl::Sig { names: vec![v.clone()], ty: t, loc: r.loc });
                let body = Expr::Var(QName::unqual(v.clone()), r.loc);
                wheres.push(Decl::Fun {
                    name: v,
                    clauses: vec![Clause { pats: Vec::new(), rhs: Rhs { body: Body::Plain(body), wheres: Vec::new() }, loc: r.loc, end: r.loc }],
                    loc: r.loc,
                });
            }
            Some(t) => pats.push(Pat::Sig(Box::new(Pat::Var(v, r.loc)), t, r.loc)),
            None => pats.push(Pat::Var(v, r.loc)),
        }
    }
    let body = Expr::List(vec![r.lhs, r.rhs], r.loc);
    Decl::Fun {
        name: format!("{RULE_PREFIX}{i}%{act}"),
        clauses: vec![Clause { pats, rhs: Rhs { body: Body::Plain(body), wheres }, loc: r.loc, end: r.loc }],
        loc: r.loc,
    }
}

pub fn rename_module(
    m: Module,
    ifaces: &BTreeMap<String, Iface>,
    extensions: &Extensions,
    boot: bool,
) -> Result<(Module, Iface), RnErrors> {
    let (module, iface, _) = rename_module_with_warnings(m, ifaces, extensions, boot)?;
    Ok((module, iface))
}

pub(crate) fn rename_module_with_warnings(
    m: Module,
    ifaces: &BTreeMap<String, Iface>,
    extensions: &Extensions,
    boot: bool,
) -> Result<(Module, Iface, Vec<(Loc, String, crate::diagnostic::Warning)>), RnErrors> {
    let index = RenameIndex::from_ifaces(ifaces);
    rename_module_with_index(m, ifaces, &index, extensions, boot, None)
}

pub(crate) fn rename_module_with_index(
    m: Module,
    ifaces: &BTreeMap<String, Iface>,
    index: &RenameIndex,
    extensions: &Extensions,
    boot: bool,
    real_module: Option<&str>,
) -> Result<(Module, Iface, Vec<(Loc, String, crate::diagnostic::Warning)>), RnErrors> {
    rename_module_with_index_full(m, ifaces, index, extensions, boot, &[], None, !boot, real_module)
}

pub(crate) fn rename_module_with_index_full(
    m: Module,
    ifaces: &BTreeMap<String, Iface>,
    index: &RenameIndex,
    extensions: &Extensions,
    boot: bool,
    extra_refs: &[(QName, bool)],
    entry_name: Option<&str>,
    emit_unused: bool,
    real_module: Option<&str>,
) -> Result<(Module, Iface, Vec<(Loc, String, crate::diagnostic::Warning)>), RnErrors> {
    rename_module_with_host_scope(m, ifaces, index, extensions, boot, extra_refs, entry_name, emit_unused, real_module, None)
}

#[allow(clippy::too_many_arguments)]
pub(crate) fn rename_module_with_host_scope(
    mut m: Module,
    ifaces: &BTreeMap<String, Iface>,
    index: &RenameIndex,
    extensions: &Extensions,
    boot: bool,
    extra_refs: &[(QName, bool)],
    entry_name: Option<&str>,
    emit_unused: bool,
    real_module: Option<&str>,
    host_scope: Option<&HostQuoteScope>,
) -> Result<(Module, Iface, Vec<(Loc, String, crate::diagnostic::Warning)>), RnErrors> {
    let duplicate_record_fields = extensions.is_on("DuplicateRecordFields");
    let field_selectors = extensions.is_on("FieldSelectors");
    if duplicate_record_fields || !field_selectors {
        name_record_fields(&mut m.decls, duplicate_record_fields, !field_selectors);
    }
    let unused = if emit_unused && !boot {
        unused::UnusedTracker::new(m.name.clone(), &extensions.warnings)
    } else {
        None
    };
    let real_module = real_module.unwrap_or(&m.name).to_string();
    let mut rn = Renamer {
        module: m.name.clone(),
        real_module,
        ifaces,
        imported: index,
        own_fixities: HashMap::default(),
        rebindable: extensions.is_on("RebindableSyntax"),
        partial_type_signatures: extensions.is_on("PartialTypeSignatures"),
        named_wildcards: extensions.is_on("NamedWildCards"),
        data_kinds: extensions.is_on("DataKinds"),
        reject_expr_tyapp: !extensions.is_on("TypeApplications") && extensions.is_on("TypeAbstractions"),
        report_unticked_promotions: extensions.warnings.level(crate::diagnostic::Warning::UntickedPromotedConstructors).is_some(),
        warnings: Vec::new(),
        empty_data_decls: extensions.is_on("EmptyDataDecls"),
        local_fixities: HashMap::default(),
        vals: HashMap::default(),
        types: HashMap::default(),
        qvals: HashMap::default(),
        qtypes: HashMap::default(),
        own: Vec::new(),
        family_subs: HashMap::default(),
        locals: Vec::new(),
        counter: 0,
        pat_seen: None,
        duplicate_record_fields,
        disambiguate_record_fields: extensions.is_on("DisambiguateRecordFields"),
        field_selectors,
        static_min_local_depth: None,
        own_no_selectors: HashSet::default(),
        warn_duplicate_exports: extensions.warnings.level(crate::diagnostic::Warning::DuplicateExports).is_some(),
        unused,
        boot,
        safe_mode: extensions.safe_mode,
        template_haskell: extensions.is_on("TemplateHaskell"),
        inferred_unsafe: extensions.safe_mode == SafeMode::None && extensions.has_unsafe_extensions(),
        in_quote: 0,
        quote_is_typed: Vec::new(),
        in_name_quote: false,
        stage: 0,
        quote_locals: HashMap::default(),
        host_scope,
        own_patsyns: HashMap::default(),
        scoped_type_variables: extensions.is_on("ScopedTypeVariables"),
        scoped_tyvars: Vec::new(),
        top_sig_tyvars: HashMap::default(),
    };
    rn.run(m, extensions.is_on("ImplicitPrelude"), extra_refs, entry_name)
}

impl<'a> Renamer<'a> {
    fn run(
        &mut self,
        m: Module,
        implicit_prelude: bool,
        extra_refs: &[(QName, bool)],
        entry_name: Option<&str>,
    ) -> Result<(Module, Iface, Vec<(Loc, String, crate::diagnostic::Warning)>), RnErrors> {
        if self.safe_mode == SafeMode::None && (m.has_rules || !m.rules.is_empty()) {
            self.inferred_unsafe = true;
        }
        // Imports, including the implicit Prelude import.
        let explicit_prelude = m.imports.iter().any(|i| i.module == PRELUDE);
        let mut imports = m.imports.clone();
        if implicit_prelude && !explicit_prelude && self.module != PRELUDE && self.real_module != PRELUDE {
            imports.insert(
                0,
                Import {
                    module: PRELUDE.to_string(),
                    package: None,
                    safe: false,
                    qualified: false,
                    alias: None,
                    hiding: false,
                    items: None,
                    item_locs: Vec::new(),
                    implicit: true,
                    loc: m.loc,
                },
            );
        }
        for imp in &imports {
            self.process_import(imp)?;
        }

        // Top-level entities of this module.
        check_group_signatures(&m.decls)?;
        self.collect_own(&m.decls)?;
        if let Some(u) = &mut self.unused {
            unused::register_top_decls(u, &m.decls);
            if let Some(entry) = entry_name {
                u.add_top_root((entry.to_string(), true));
            }
        }
        let mut previous_default: Option<Loc> = None;
        for decl in &m.decls {
            match decl {
                Decl::PatSynSig { names, loc, .. } => {
                    for name in names {
                        if !self.own.iter().any(|e| e.kind == EntKind::PatSyn && e.occ() == name) {
                            return Err(RnError {
                                loc: *loc,
                                msg: format!("The pattern synonym signature for ‘{name}’ lacks an accompanying binding"),
                            }.into());
                        }
                    }
                }
                Decl::Default { loc, .. } => {
                    if let Some(first) = previous_default.replace(*loc) {
                        return Err(RnError {
                            loc: *loc,
                            msg: format!("Multiple default declarations for class ‘Num’\nThe first declaration is at line {}, column {}.", first.line, first.col),
                        }.into());
                    }
                }
                _ => {}
            }
        }
        let own = self.own.clone();
        let module = self.module.clone();
        let real_module = (self.real_module != self.module).then(|| self.real_module.clone());
        for e in &own {
            self.add_entity(e.clone(), true, Some(&module));
            if let Some(real) = &real_module {
                self.add_entity(e.clone(), false, Some(real));
            }
            for s in &e.subs {
                if !self.field_selectors && s.kind == EntKind::Field {
                    self.own_no_selectors.insert(s.global.clone());
                }
                self.add_entity(s.clone(), true, Some(&module));
                if let Some(real) = &real_module {
                    self.add_entity(s.clone(), false, Some(real));
                }
            }
        }
        for decl in &m.decls {
            let Decl::RoleAnnotation { name, roles, loc } = decl else { continue };
            let local = if name.qual.is_none()
                || name.qual.as_deref() == Some(self.module.as_str())
                || name.qual.as_deref() == Some(self.real_module.as_str())
            {
                self.own
                    .iter()
                    .find(|entity| !entity.kind.is_value() && entity.global.name == name.name)
                    .cloned()
            } else {
                None
            };
            let Some(entity) = local else {
                return Err(RnError {
                    loc: *loc,
                    msg: format!(
                        "The role annotation for ‘{}’ needs a declaration in this module\nWrite the annotation in the module that declares the datatype or class.",
                        name.name
                    ),
                }.into());
            };
            let datatype = m.decls.iter().find_map(|decl| match decl {
                Decl::Data(data) if data.name == entity.global.name => Some(data),
                _ => None,
            });
            if entity.kind != EntKind::Class && datatype.is_none() {
                return Err(RnError {
                    loc: *loc,
                    msg: format!("A role annotation applies to a datatype or class. ‘{}’ is a type synonym or family.", name.name),
                }.into());
            }
            let arity = if entity.kind == EntKind::Class {
                m.decls.iter().find_map(|decl| match decl {
                    Decl::Class(class) if class.name == entity.global.name => Some(class.tyvars.len()),
                    _ => None,
                })
            } else {
                // GADT result kinds can add visible arguments through kind synonyms.
                datatype.filter(|data| {
                    !data.cons.is_empty() && data.cons.iter().all(|con| con.gadt_result.is_none())
                }).map(|data| data.tyvars.len())
            };
            if let Some(arity) = arity.filter(|arity| *arity != roles.len()) {
                return Err(RnError {
                    loc: *loc,
                    msg: format!(
                        "Wrong number of roles in the annotation for ‘{}’\nThe declaration expects {arity}. This annotation supplies {}.",
                        name.name,
                        roles.len()
                    ),
                }.into());
            }
        }
        // Fixities declared in this module (top-level and inside class bodies).
        for d in &m.decls {
            match d {
                Decl::Fixity { assoc, prec, ops, loc } => {
                    for op in ops {
                        if !self.defines_value_or_method(op) {
                            return Err(RnError {
                                loc: *loc,
                                msg: format!("The fixity signature for ‘{op}’ lacks an accompanying binding"),
                            }.into());
                        }
                        self.own_fixities
                            .insert(GName::new(self.module.clone(), op.clone()), (*assoc, *prec));
                    }
                }
                Decl::Class(cd) => {
                    for item in &cd.decls {
                        if let Decl::Fixity { assoc, prec, ops, loc } = item {
                            for op in ops {
                                let in_class = cd.decls.iter().any(|member| match member {
                                    Decl::Sig { names, .. } => names.iter().any(|n| n == op),
                                    Decl::TypeFamily { name, .. } => name == op,
                                    _ => false,
                                });
                                if !in_class {
                                    return Err(RnError {
                                        loc: *loc,
                                        msg: format!("The fixity signature for ‘{op}’ lacks an accompanying binding"),
                                    }.into());
                                }
                                self.own_fixities
                                    .insert(GName::new(self.module.clone(), op.clone()), (*assoc, *prec));
                            }
                        }
                    }
                }
                _ => {}
            }
        }

        // Pattern synonyms: each definition is renamed now, so that uses in patterns can expand
        // it; implicitly bidirectional ones and explicit builders become functions `$bP`.
        let mut builders = Vec::new();
        // Each after the synonyms its pattern uses (`pattern BinOpApp x op y = OpVal op `App` ..`
        // before `pattern OpVal ..`), so that their uses in it expand.
        let mut order: Vec<&Decl> = Vec::new();
        {
            let syns: Vec<&Decl> = m.decls.iter().filter(|d| matches!(d, Decl::PatSyn { .. })).collect();
            let name_of = |d: &Decl| if let Decl::PatSyn { name, .. } = d { name.clone() } else { String::new() };
            let mut pending: Vec<&Decl> = syns.clone();
            while !pending.is_empty() {
                let names: Vec<String> = pending.iter().map(|d| name_of(d)).collect();
                let ready = pending.iter().position(|d| {
                    let Decl::PatSyn { name, pat, .. } = d else { return true };
                    let mut used = Vec::new();
                    pat_con_names(pat, &mut used);
                    !used.iter().any(|u| u != name && names.contains(u))
                });
                // A cycle: the rest in the order written.
                let i = ready.unwrap_or(0);
                order.push(pending.remove(i));
            }
        }
        for d in order {
            if let Decl::PatSyn { name, args, pat, dir, loc, .. } = d {
                let sig = m.decls.iter().find_map(|s| match s {
                    Decl::PatSynSig { names, ty, .. } if names.iter().any(|n| n == name) => Some(ty.clone()),
                    _ => None,
                });
                let prev_owners = self.unused.as_mut().map(|u| {
                    u.suppress_binders += 1;
                    u.set_top_owners(vec![(name.clone(), true)])
                });
                let def_res = self.patsyn_definition(name, args, pat, dir, *loc);
                if let (Some(u), Some(prev)) = (&mut self.unused, prev_owners) {
                    u.suppress_binders -= 1;
                    u.set_top_owners(prev);
                }
                def_res?;
                if let Some(sig) = sig {
                    let prev_owners = self.unused.as_mut().map(|u| u.set_top_owners(vec![(name.clone(), true)]));
                    let tys = closed_arg_types(&sig);
                    let mut renamed = Vec::with_capacity(tys.len());
                    for t in tys {
                        renamed.push(match t {
                            Some(t) => self.ty(t).ok(),
                            None => None,
                        });
                    }
                    if let (Some(u), Some(prev)) = (&mut self.unused, prev_owners) {
                        u.set_top_owners(prev);
                    }
                    if let Some(def) = self.own_patsyns.get_mut(&GName::new(self.module.clone(), name)) {
                        def.arg_types = renamed;
                        let sig_vars = patsyn_sig_tyvars(&sig);
                        if !sig_vars.is_empty() {
                            wild_tyvars_in_pat(&mut def.pat, &sig_vars);
                        }
                    }
                }
                let defs = builder_decls(name, args, pat, dir, *loc)?;
                // A builder has the synonym's signature, with both of its contexts required.
                if !defs.is_empty() {
                    for d in &m.decls {
                        if let Decl::PatSynSig { names, ty, loc } = d {
                            if names.iter().any(|n| n == name) {
                                builders.push(Decl::Sig {
                                    names: vec![builder_name(name)],
                                    ty: merge_contexts(ty),
                                    loc: *loc,
                                });
                            }
                        }
                    }
                }
                builders.extend(defs);
            }
        }

        // Collect top-level signature scoped type variables before renaming bodies.
        if self.scoped_type_variables {
            for d in &m.decls {
                if let Decl::Sig { names, ty, .. } = d {
                    let mut vars = Vec::new();
                    collect_sig_scoped_tyvars(ty, &mut vars);
                    if !vars.is_empty() {
                        for n in names {
                            self.top_sig_tyvars.insert(n.clone(), vars.clone());
                        }
                    }
                }
            }
        }

        // Rename declarations.
        let mut decls = Vec::with_capacity(m.decls.len());
        let mut errors = Vec::new();
        let ordinary = m.decls.into_iter().filter(|d| !matches!(d, Decl::PatSyn { .. }));
        for d in ordinary {
            match self.rename_top_decl(d) {
                Ok(decl) => decls.push(decl),
                Err(err) => errors.push(err),
            }
        }
        if let Some(u) = &mut self.unused {
            u.suppress_binders += 1;
        }
        for d in builders {
            match self.rename_top_decl(d) {
                Ok(decl) => decls.push(decl),
                Err(err) => errors.push(err),
            }
        }
        if let Some(u) = &mut self.unused {
            u.suppress_binders -= 1;
        }
        if !errors.is_empty() {
            errors.sort_by_key(|e| e.loc);
            return Err(RnErrors(errors));
        }
        // Rewrite rules, as bindings `$rule%i%act binders = [lhs, rhs]` (the list makes the two
        // sides one type; see `tc::check_module`). A rule that does not rename is left out:
        // rules only make programs faster.
        if std::env::var_os("HSC_DEBUG_RULES").is_some() && !m.rules.is_empty() {
            eprintln!("rules: {} has {}", self.module, m.rules.len());
        }
        if let Some(u) = &mut self.unused {
            u.suppress_binders += 1;
        }
        for (i, r) in m.rules.into_iter().enumerate() {
            match self.rename_top_decl(rule_binding(i, r)) {
                Ok(d) => decls.push(d),
                Err(e) => {
                    if std::env::var_os("HSC_DEBUG_RULES").is_some() {
                        eprintln!("rule in {} not renamed: {}", self.module, e.msg);
                    }
                }
            }
        }
        if let Some(u) = &mut self.unused {
            u.suppress_binders -= 1;
        }

        // INLINE and NOINLINE pragmas on the module's globals, as marker bindings.
        let mut inline_sites = HashMap::default();
        for (i, p) in m.inlines.iter().enumerate() {
            let pragma = if p.inline { "INLINE" } else { "NOINLINE" };
            // A name the module defines wins even when an import makes it ambiguous
            // (`lookup` defined here and also in the implicit Prelude).
            let own_binding = p.name.qual.is_none()
                && self.own.iter().any(|e| e.kind == EntKind::Var && e.occ() == p.name.name);
            let q = if own_binding {
                Some(QName { qual: Some(self.module.clone()), name: p.name.name.clone() })
            } else {
                // Lookup without recording a usage reference: INLINE/NOINLINE does not mark a binding as used.
                self.lookup_global_val(&p.name).ok().map(|e| QName {
                    qual: Some(e.global.module),
                    name: e.global.name,
                })
            };
            let module = q.as_ref().and_then(|q| q.qual.as_deref()).filter(|m| *m == self.module);
            let (Some(q), Some(module)) = (&q, module) else {
                return Err(RnError {
                    loc: p.loc,
                    msg: format!("The {pragma} pragma for ‘{}’ lacks an accompanying binding", display_qname(&p.name)),
                }.into());
            };
            if let Some(first) = inline_sites.insert(q.name.clone(), p.loc) {
                return Err(RnError {
                    loc: p.loc,
                    msg: format!("Duplicate {pragma} pragma for ‘{}’\nThe earlier pragma is at line {}, column {}.", q.name, first.line, first.col),
                }.into());
            }
            let target = format!("{module}.{}", q.name);
            let arity = decls.iter().find_map(|d| match d {
                Decl::Fun { name, clauses, .. } if name == &q.name => clauses.first().map(Clause::value_arity),
                _ => None,
            }).unwrap_or(0);
            if let Some(u) = &mut self.unused {
                u.suppress_binders += 1;
            }
            let inl_res = self.rename_top_decl(inline_binding(i, &target, p, arity));
            if let Some(u) = &mut self.unused {
                u.suppress_binders -= 1;
            }
            if let Ok(d) = inl_res {
                decls.push(d);
            }
        }

        // Record references from Template Haskell splices / QuasiQuotes expanded prior to renaming.
        if self.unused.is_some() && !extra_refs.is_empty() {
            for (q, is_type) in extra_refs {
                if *is_type {
                    if let Ok(e) = self.lookup_global(q, Ns::Type) {
                        if let Some(u) = &mut self.unused {
                            u.record_global_ref(&e.global, false, q.qual.as_deref());
                        }
                    }
                } else {
                    if let Ok(e) = self.lookup_global(q, Ns::Value) {
                        if let Some(u) = &mut self.unused {
                            u.record_global_ref(&e.global, true, q.qual.as_deref());
                        }
                    } else if let Ok(e) = self.lookup_global(q, Ns::Type) {
                        if let Some(u) = &mut self.unused {
                            u.record_global_ref(&e.global, false, q.qual.as_deref());
                        }
                    }
                }
            }
        }

        // Some headers discard their result kind after parsing. Resolve those saved expressions
        // for diagnostics without changing the declarations checked below.
        let kind_annotations = m.kind_annotations.into_iter().filter_map(|kind| self.ty(kind).ok()).collect();
        if self.unused.as_ref().is_some_and(|u| u.warn_imports || u.warn_top_binds) {
            let prev_unticked = std::mem::replace(&mut self.report_unticked_promotions, false);
            for ty in m.erased_types {
                let _ = self.ty(ty);
            }
            self.report_unticked_promotions = prev_unticked;
        }

        // Constructors of local `data instance` declarations (standalone or associated) belong to
        // their data family even when the family is imported from another module (e.g. `U.Vector(BitVec)`).
        for d in decls.iter().flat_map(|d| match d {
            Decl::TypeInstance { .. } => std::slice::from_ref(d).iter(),
            Decl::Instance(id) => id.decls.iter(),
            _ => [].iter(),
        }) {
            if let Decl::TypeInstance { name: family, equation, .. } = d {
                let mut head = &equation.rhs;
                while let Type::App(f, _) = head {
                    head = f;
                }
                let Type::Con(rep, _) = head else { continue };
                if !rep.name.starts_with("R:") {
                    continue;
                }
                let Some(cons) = self.own.iter().find(|e| e.kind == EntKind::TyCon && e.occ() == rep.name).map(|e| e.subs.clone()) else {
                    continue;
                };
                let fam_mod = family.qual.as_deref().unwrap_or(&self.module);
                let entry = self.family_subs.entry(GName::new(fam_mod, &family.name)).or_default();
                for c in cons {
                    if !entry.iter().any(|o| o.global == c.global) {
                        entry.push(c);
                    }
                }
            }
        }

        // Exports.
        let mut warnings = std::mem::take(&mut self.warnings);
        let exports = self.compute_exports(m.exports.as_deref(), &m.export_locs, m.loc, &imports, &mut warnings)?;
        if let Some(u) = self.unused.take() {
            u.finish(&self.own, m.exports.is_some(), &exports, &mut warnings);
        }
        let mut fixities = BTreeMap::new();
        for (g, f) in self.own_fixities.iter() {
            if g.module == self.module {
                fixities.insert(g.clone(), *f);
            }
        }
        let patsyns = self
            .own_patsyns
            .iter()
            .filter(|(g, _)| g.module == self.module)
            .map(|(g, d)| (g.clone(), d.clone()))
            .collect();
        let mut no_selectors: Vec<GName> = self.own_no_selectors.iter().filter(|g| g.module == self.module).cloned().collect();
        no_selectors.sort();
        let is_ghc_prim = self.module == "GHC.Prim"
            || self.module.starts_with("GHC.Prim_pkg_")
            || self.module.ends_with(":GHC.Prim");
        let trust = if is_ghc_prim {
            Trust::Unsafe
        } else {
            match self.safe_mode {
                SafeMode::Safe => Trust::Safe,
                SafeMode::Trustworthy => Trust::Trustworthy,
                SafeMode::Unsafe => Trust::Unsafe,
                SafeMode::None => {
                    if self.inferred_unsafe {
                        Trust::Unsafe
                    } else {
                        Trust::SafeInferred
                    }
                }
            }
        };
        let mut deprecations = BTreeMap::new();
        for (names, msg, _) in &m.deprecations {
            for (ns_opt, name) in names {
                for e in self.own.iter().flat_map(|e| std::iter::once(e).chain(e.subs.iter())) {
                    if e.occ() == name {
                        let is_val = e.kind.is_value();
                        if ns_opt.is_none_or(|want_val| want_val == is_val) {
                            deprecations.insert((e.global.clone(), is_val), msg.clone());
                        }
                    }
                }
            }
        }
        let iface = Iface {
            module: self.module.clone(),
            exports,
            fixities,
            patsyns,
            no_selectors,
            trust,
            deprecations,
        };
        let mut visible_cons = std::collections::HashSet::new();
        for e in self.vals.values().flatten().chain(self.qvals.values().flatten()) {
            if e.kind == EntKind::Con {
                visible_cons.insert(format!("{}.{}", e.global.module, e.global.name));
            }
        }
        for e in &self.own {
            if e.kind == EntKind::Con {
                visible_cons.insert(format!("{}.{}", e.global.module, e.global.name));
            }
            for sub in &e.subs {
                if sub.kind == EntKind::Con {
                    visible_cons.insert(format!("{}.{}", sub.global.module, sub.global.name));
                }
            }
        }
        let module = Module {
            name: m.name,
            exports: m.exports,
            export_locs: m.export_locs,
            imports,
            decls,
            kind_annotations,
            erased_types: Vec::new(),
            loc: m.loc,
            // Rules are among the declarations now (`rule_binding`).
            rules: Vec::new(),
            has_rules: m.has_rules,
            inlines: Vec::new(),
            visible_cons: Some(visible_cons),
            deprecations: Vec::new(),
        };
        Ok((module, iface, warnings))
    }

    /// Whether a fixity declaration can refer to this name: a value, a constructor,
    /// a field or a method defined by this module.
    fn defines_value_or_method(&self, name: &str) -> bool {
        // Type-level operators (`->`, `~`) are built in; their fixity is fixed by GHC.
        if matches!(name, "->" | "~" | "~~") {
            return true;
        }
        // Type-level operators (type families, synonyms, classes) may also carry a fixity.
        self.own.iter().any(|e| {
            e.occ() == name || e.subs.iter().any(|s| s.kind.is_value() && s.occ() == name)
        })
    }

    // ----- scope construction ------------------------------------------------

    fn add_entity(&mut self, e: Entity, unqualified: bool, qualifier: Option<&str>) {
        let is_value = e.kind.is_value();
        let occ = e.occ().to_string();
        if unqualified {
            let map = if is_value { &mut self.vals } else { &mut self.types };
            merge_entity(map.entry(occ.clone()).or_default(), e.clone());
        }
        if let Some(q) = qualifier {
            let map = if is_value { &mut self.qvals } else { &mut self.qtypes };
            merge_entity(map.entry((q.to_string(), occ)).or_default(), e);
        }
    }

    fn process_import(&mut self, imp: &Import) -> RR<()> {
        let iface = self.ifaces.get(&imp.module).ok_or_else(|| RnError {
            loc: imp.loc,
            msg: format!(
                "Could not find module ‘{}’\n    It is not a module in the current program, or in any known package.",
                imp.module
            ),
        })?;
        if !iface.trust.is_safe_to_import() {
            if self.safe_mode == SafeMode::Safe || imp.safe {
                return Err(RnError {
                    loc: imp.loc,
                    msg: format!(
                        "{}: Can't be safely imported!\nThe module itself isn't safe.",
                        display_module_name(&imp.module)
                    ),
                });
            }
            if self.safe_mode == SafeMode::None {
                self.inferred_unsafe = true;
            }
        }
        let qualifier = imp.alias.clone().unwrap_or_else(|| imp.module.clone());
        let track_imports = self.unused.as_ref().is_some_and(|u| u.warn_imports);
        let mut explicit_item_entities: Option<Vec<(&IEItem, Loc, Option<Vec<Entity>>)>> = None;

        let selected: Vec<Entity> = match &imp.items {
            None => iface.exports.clone(),
            Some(items) if !imp.hiding => {
                let mut out = Vec::new();
                let mut tracked = track_imports.then(|| Vec::with_capacity(items.len()));
                for (idx, item) in items.iter().enumerate() {
                    let item_loc = imp.item_locs.get(idx).copied().unwrap_or(imp.loc);
                    // Built-in type operators (`type (~)`) are always in scope; nothing to import.
                    // A module may still define a value operator of the same spelling (`(~~)` in
                    // filemanip), which is imported as usual.
                    let name = item_name(item);
                    if is_builtin_tycon(&name) {
                        if matches!(name.as_str(), "~" | "~~") {
                            if let Ok(list) = self.select_import_item(&iface.exports, item, false) {
                                if let Some(t) = &mut tracked {
                                    t.push((item, item_loc, Some(list.clone())));
                                }
                                out.extend(list);
                                continue;
                            }
                        }
                        if let Some(t) = &mut tracked {
                            t.push((item, item_loc, None));
                        }
                        continue;
                    }
                    let found = self.select_import_item(&iface.exports, item, false);
                    match found {
                        Ok(list) => {
                            if let IEItem::Thing { name, subs: Subs::All | Subs::AllPlus(_) } = item {
                                if list.iter().all(|e| e.subs.is_empty()) {
                                    self.warnings.push((
                                        item_loc,
                                        format!(
                                            "The import item ‘{}(..)’ suggests that ‘{}’ has (in-scope) constructors or class methods, but it has none",
                                            name.name, name.name
                                        ),
                                        crate::diagnostic::Warning::DodgyImports,
                                    ));
                                }
                            }
                            if let Some(t) = &mut tracked {
                                t.push((item, item_loc, Some(list.clone())));
                            }
                            out.extend(list);
                        }
                        Err(missing) => {
                            return Err(RnError {
                                loc: imp.loc,
                                msg: format!(
                                    "Module ‘{}’ does not export ‘{}’",
                                    imp.module,
                                    missing
                                ),
                            })
                        }
                    }
                }
                explicit_item_entities = tracked;
                out
            }
            Some(items) => {
                let mut hidden: Vec<Entity> = Vec::new();
                for item in items {
                    if let Ok(list) = self.select_import_item(&iface.exports, item, true) {
                        hidden.extend(list);
                    }
                    // A bare capitalized name in a hiding list (`hiding (Key)`) hides both any
                    // type/class named `Key` and any value-namespace constructor or pattern
                    // synonym named `Key` (even if defined by another datatype/module, as in
                    // `Data.Aeson.Types` exporting both type `Key` and `JSONPathElement(Key)`).
                    if let IEItem::Thing { name, subs: Subs::None } = item {
                        hidden.extend(
                            iface
                                .exports
                                .iter()
                                .flat_map(|e| std::iter::once(e).chain(e.subs.iter()))
                                .filter(|e| e.kind.is_value() && e.occ() == name.name)
                                .cloned(),
                        );
                    }
                }
                // Hidden names are removed both from the exports and from their sub-entities,
                // so that hiding a method does not bring in its class's other methods. Hiding a
                // type by its bare name hides the type only: its constructors stay in scope, as
                // entities of their own (`hiding (T(..))` hides them too).
                let mut hidden_globals: HashSet<(GName, bool)> = HashSet::default();
                for h in &hidden {
                    hidden_globals.insert((h.global.clone(), h.kind.is_value()));
                    for s in &h.subs {
                        hidden_globals.insert((s.global.clone(), s.kind.is_value()));
                    }
                }
                // `hiding (C(..))` hides every method of the class, also those the module exports on
                // their own (Prelude's `null` is a Foldable method exported outside `Foldable(..)`).
                for item in items {
                    if let IEItem::Thing { name, subs: Subs::All } = item {
                        let class = iface.exports.iter().find(|e| e.kind == EntKind::Class && e.occ() == name.name);
                        if let Some(c) = class {
                            let defining = self.ifaces.get(&c.global.module).and_then(|i| {
                                i.exports.iter().find(|e| e.kind == EntKind::Class && e.global == c.global).cloned()
                            });
                            for s in defining.iter().flat_map(|d| d.subs.iter()) {
                                hidden_globals.insert((s.global.clone(), s.kind.is_value()));
                            }
                        }
                    }
                }
                let is_hidden = |ent: &Entity| hidden_globals.contains(&(ent.global.clone(), ent.kind.is_value()));
                let mut out: Vec<Entity> = Vec::new();
                for e in &iface.exports {
                    if is_hidden(e) {
                        if !e.kind.is_value() {
                            out.extend(e.subs.iter().filter(|s| s.kind.is_value() && !is_hidden(s)).cloned());
                        }
                        continue;
                    }
                    let mut kept = e.clone();
                    kept.subs.retain(|s| !is_hidden(s));
                    out.push(kept);
                }
                out
            }
        };

        if let Some(u) = &mut self.unused {
            u.record_import(imp, &qualifier, &selected, explicit_item_entities);
        }

        for e in selected {
            let mut all = vec![e.clone()];
            all.extend(e.subs.iter().cloned());
            if let Some(items) = &imp.items {
                // Sub-entities come in with `T(..)` or with `T(a, b)`.
                let _ = items;
            }
            for x in all {
                let qual = if imp.qualified { None } else { Some(qualifier.as_str()) };
                let unqual = !imp.qualified;
                self.add_entity(x.clone(), unqual, qual);
                if imp.qualified {
                    self.add_entity(x, false, Some(qualifier.as_str()));
                }
            }
        }
        Ok(())
    }

    fn collect_own(&mut self, decls: &[Decl]) -> RR<()> {
        self.own = collect_own_for(decls, &self.module, self.boot)?;
        Ok(())
    }
}

fn collect_own_for(decls: &[Decl], module: &str, boot: bool) -> RR<Vec<Entity>> {
        let module = module.to_string();
        let mut seen_vals: HashSet<String> = HashSet::default();
        let mut seen_types: HashSet<String> = HashSet::default();
        let mut own = Vec::new();

        let add_val = |name: &str, loc: Loc, seen: &mut HashSet<String>| -> RR<()> {
            if !seen.insert(name.to_string()) {
                return Err(RnError {
                    loc,
                    msg: format!("Multiple declarations of ‘{name}’"),
                });
            }
            Ok(())
        };

        for d in decls {
            match d {
                Decl::Fun { name, loc, .. } => {
                    add_val(name, *loc, &mut seen_vals)?;
                    own.push(entity(EntKind::Var, &module, name, vec![], vec![]));
                }
                Decl::PatBind { pat, loc, .. } => {
                    for (v, vl) in pat_vars(pat) {
                        let _ = loc;
                        add_val(&v, vl, &mut seen_vals)?;
                        own.push(entity(EntKind::Var, &module, &v, vec![], vec![]));
                    }
                }
                Decl::Foreign { import: true, name, loc, .. } => {
                    add_val(name, *loc, &mut seen_vals)?;
                    own.push(entity(EntKind::Var, &module, name, vec![], vec![]));
                }
                Decl::PatSyn { name, args, record, loc, .. } => {
                    add_val(name, *loc, &mut seen_vals)?;
                    let fields = if *record { args.clone() } else { Vec::new() };
                    own.push(entity(EntKind::PatSyn, &module, name, Vec::new(), fields));
                }
                Decl::Sig { names, loc, .. } if boot => {
                    for n in names {
                        add_val(n, *loc, &mut seen_vals)?;
                        own.push(entity(EntKind::Var, &module, n, vec![], vec![]));
                    }
                }
                Decl::Data(dd) => {
                    add_type(&mut seen_types, &dd.name, dd.loc)?;
                    let mut subs = Vec::new();
                    if dd.type_data {
                        for c in &dd.cons {
                            add_type(&mut seen_types, &c.name, c.loc)?;
                            let ent = entity(EntKind::TyCon, &module, &c.name, vec![], vec![]);
                            own.push(ent.clone());
                            subs.push(ent);
                        }
                        own.push(entity(EntKind::TyCon, &module, &dd.name, subs, vec![]));
                    } else {
                        let mut fields_seen: Vec<String> = Vec::new();
                        for c in &dd.cons {
                            add_val(&c.name, c.loc, &mut seen_vals)?;
                            let fields = match &c.fields {
                                ConFields::Record(groups) => groups
                                    .iter()
                                    .flat_map(|(names, _)| names.iter().cloned())
                                    .collect::<Vec<_>>(),
                                ConFields::Positional(_) => Vec::new(),
                            };
                            let mut constructor_fields = HashSet::default();
                            for f in &fields {
                                if !constructor_fields.insert(f) {
                                    let field = iface::field_label(f);
                                    return Err(RnError {
                                        loc: c.loc,
                                        msg: format!("Constructor ‘{}’ declares field ‘{field}’ more than once", c.name),
                                    });
                                }
                                if !fields_seen.contains(f) {
                                    fields_seen.push(f.clone());
                                    add_val(f, c.loc, &mut seen_vals)?;
                                    subs.push(entity(EntKind::Field, &module, f, vec![], vec![]));
                                }
                            }
                            subs.push(entity(EntKind::Con, &module, &c.name, vec![], fields));
                        }
                        own.push(entity(EntKind::TyCon, &module, &dd.name, subs, vec![]));
                    }
                }
                Decl::TypeSyn { name, loc, .. } => {
                    add_type(&mut seen_types, name, *loc)?;
                    own.push(entity(EntKind::TyCon, &module, name, vec![], vec![]));
                }
                Decl::TypeFamily { name, loc, .. } => {
                    add_type(&mut seen_types, name, *loc)?;
                    own.push(entity(EntKind::TyCon, &module, name, vec![], vec![]));
                }
                Decl::Class(cd) => {
                    check_group_signatures(&cd.decls)?;
                    add_type(&mut seen_types, &cd.name, cd.loc)?;
                    // Associated families are top-level type constructors of the module.
                    for cdecl in &cd.decls {
                        if let Decl::TypeFamily { name, loc, .. } = cdecl {
                            add_type(&mut seen_types, name, *loc)?;
                            own.push(entity(EntKind::TyCon, &module, name, vec![], vec![]));
                        }
                    }
                    // `C(..)` also names the associated families.
                    let mut subs: Vec<Entity> = cd
                        .decls
                        .iter()
                        .filter_map(|d| match d {
                            Decl::TypeFamily { name, .. } => Some(entity(EntKind::TyCon, &module, name, vec![], vec![])),
                            _ => None,
                        })
                        .collect();
                    for cdecl in &cd.decls {
                        if let Decl::Sig { names, loc, .. } = cdecl {
                            for n in names {
                                add_val(n, *loc, &mut seen_vals)?;
                                subs.push(entity(EntKind::Method, &module, n, vec![], vec![]));
                            }
                        }
                    }
                    own.push(entity(EntKind::Class, &module, &cd.name, subs, vec![]));
                }
                _ => {}
            }
        }
        // The constructors of a data instance (`R:` types, standalone or associated) also belong
        // to its family: `F(..)` names them, as in GHC.
        for d in decls.iter().flat_map(|d| match d {
            Decl::TypeInstance { .. } => std::slice::from_ref(d).iter(),
            Decl::Instance(id) => id.decls.iter(),
            _ => [].iter(),
        }) {
            if let Decl::TypeInstance { name: family, equation, .. } = d {
                let mut head = &equation.rhs;
                while let Type::App(f, _) = head {
                    head = f;
                }
                let Type::Con(rep, _) = head else { continue };
                if !rep.name.starts_with("R:") {
                    continue;
                }
                let Some(cons) = own.iter().find(|e| e.kind == EntKind::TyCon && e.occ() == rep.name).map(|e| e.subs.clone()) else {
                    continue;
                };
                if let Some(fam) = own.iter_mut().find(|e| e.kind == EntKind::TyCon && e.occ() == family.name) {
                    for c in cons {
                        if !fam.subs.contains(&c) {
                            fam.subs.push(c);
                        }
                    }
                }
            }
        }
        Ok(own)
}

impl<'a> Renamer<'a> {

    // ----- lookup -----------------------------------------------------------

    /// A record field named in a pattern, an expression or an update: the field itself, even where a
    /// local variable of the same name is in scope (a record wildcard binds such variables).
    fn field_ref(&mut self, f: &QName, loc: Loc) -> RR<QName> {
        match self.lookup_global(f, Ns::Value) {
            Ok(e) => {
                if let Some(u) = &mut self.unused {
                    u.record_global_ref(&e.global, true, f.qual.as_deref());
                }
                Ok(QName { qual: Some(e.global.module.clone()), name: e.global.name.clone() })
            }
            Err(cands) => {
                let fields: Vec<Entity> = cands.into_iter().filter(|e| e.kind == EntKind::Field).collect();
                match fields.as_slice() {
                    [one] => {
                        if let Some(u) = &mut self.unused {
                            u.record_global_ref(&one.global, true, f.qual.as_deref());
                        }
                        Ok(QName { qual: Some(one.global.module.clone()), name: one.global.name.clone() })
                    }
                    [] => self.value_ref(f, loc, false),
                    many => Err(self.ambiguous(f, many, loc)),
                }
            }
        }
    }

    /// Disambiguates a record update `e { f1 = v1, f2 = v2, ... }` when DuplicateRecordFields
    /// makes one or more field names ambiguous in isolation: if a unique data type owns a visible
    /// candidate for every updated field, resolve all fields to that type's selectors.
    fn disambiguate_rec_upd(&self, fields: &[(QName, Option<Expr>)]) -> Option<Vec<QName>> {
        let mut cands: Vec<Vec<Entity>> = Vec::with_capacity(fields.len());
        let mut any_ambiguous = false;
        for (f, _) in fields {
            let list: Vec<Entity> = match self.lookup_global(f, Ns::Value) {
                Ok(e) if e.kind == EntKind::Field => vec![e],
                Err(many) => many.into_iter().filter(|e| e.kind == EntKind::Field).collect(),
                _ => return None,
            };
            if list.is_empty() {
                return None;
            }
            if list.len() > 1 {
                any_ambiguous = true;
            }
            cands.push(list);
        }
        if !any_ambiguous {
            return None;
        }
        let mut matches: Vec<Vec<QName>> = Vec::new();
        let mut seen_tycons: HashSet<GName> = HashSet::default();
        let all_tycons = self
            .own
            .iter()
            .chain(self.ifaces.values().flat_map(|i| i.exports.iter()))
            .filter(|e| e.kind == EntKind::TyCon);
        for tc in all_tycons {
            if !seen_tycons.insert(tc.global.clone()) {
                continue;
            }
            let mut resolved = Vec::with_capacity(cands.len());
            let mut ok = true;
            for list in &cands {
                if let Some(chosen) = list.iter().find(|c| {
                    tc.subs.iter().any(|s| s.kind == EntKind::Field && s.global == c.global)
                }) {
                    resolved.push(QName {
                        qual: Some(chosen.global.module.clone()),
                        name: chosen.global.name.clone(),
                    });
                } else {
                    ok = false;
                    break;
                }
            }
            if ok {
                matches.push(resolved);
            }
        }
        if matches.is_empty() {
            return None;
        }
        if matches.len() == 1 {
            return matches.pop();
        }
        // Multiple datatypes have all updated fields: defer disambiguation to the typechecker,
        // which resolves the record type from the expression or expected type.
        let mut out = Vec::with_capacity(fields.len());
        for idx in 0..fields.len() {
            let mut keys: Vec<String> = Vec::new();
            for m in &matches {
                let q = &m[idx];
                let key = match &q.qual {
                    Some(mod_name) => format!("{mod_name}.{}", q.name),
                    None => q.name.clone(),
                };
                if !keys.contains(&key) {
                    keys.push(key);
                }
            }
            if keys.len() == 1 {
                out.push(matches[0][idx].clone());
            } else {
                out.push(QName {
                    qual: Some("%Ambig".to_string()),
                    name: keys.join("\x1f"),
                });
            }
        }
        Some(out)
    }

    /// Resolves the qualifier under which a record field reference should be attributed for
    /// `-Wunused-imports`: an explicit field qualifier wins; otherwise an unqualified field under
    /// a qualified constructor (`M.C { f = x }` / `M.C { .. }`) attributes to `M` when `M` brings
    /// the field into scope, falling back to unqualified (`None`).
    fn record_field_used_qual<'b>(
        &self,
        con_mod: &str,
        field_name: &str,
        label: &str,
        f_qual: Option<&'b str>,
        con_qual: Option<&'b str>,
    ) -> Option<&'b str> {
        if f_qual.is_some() {
            return f_qual;
        }
        con_qual.filter(|q| {
            self.qvals
                .get(&((*q).to_string(), label.to_string()))
                .is_some_and(|es| {
                    es.iter()
                        .any(|e| e.global.module == con_mod && e.global.name == field_name)
                })
        })
    }

    /// A field of a record construction or pattern: an unqualified name the constructor has is
    /// its field, in scope or not (DisambiguateRecordFields; `M.C { f = x }` with `M` qualified).
    fn con_field_ref(
        &mut self,
        con: &Entity,
        f: &QName,
        con_qual: Option<&str>,
        loc: Loc,
    ) -> RR<QName> {
        // A qualified name (`M.f`, a duplicate field of the module `M` names) is the
        // constructor's field when that is in scope under the qualifier.
        if let Some(x) = con.fields.iter().find(|x| iface::field_label(x) == f.name) {
            let global = QName { qual: Some(con.global.module.clone()), name: x.clone() };
            if f.qual.is_none()
                && !self.disambiguate_record_fields
                && self.vals.get(&f.name).is_some_and(|es| es.len() > 1)
            {
                return Err(RnError {
                    loc,
                    msg: format!(
                        "Ambiguous occurrence ‘{}’\nEnable DisambiguateRecordFields to disambiguate record fields.",
                        f.name
                    ),
                });
            }
            let visible = match &f.qual {
                None => true,
                Some(m) => {
                    self.qvals
                        .get(&(m.clone(), f.name.clone()))
                        .is_some_and(|es| es.iter().any(|e| e.global.module == con.global.module && e.global.name == *x))
                        || (self.use_host_scope()
                            && self.host_scope.is_some_and(|h| {
                                h.qvals
                                    .get(&(m.clone(), f.name.clone()))
                                    .is_some_and(|es| es.iter().any(|e| e.global.module == con.global.module && e.global.name == *x))
                            }))
                }
            };
            if visible {
                if self.unused.is_some() {
                    let used_qual = if self.unused.as_ref().is_some_and(|u| u.warn_imports) {
                        self.record_field_used_qual(
                            &con.global.module,
                            x,
                            &f.name,
                            f.qual.as_deref(),
                            con_qual,
                        )
                    } else {
                        None
                    };
                    if let Some(u) = &mut self.unused {
                        u.record_global_ref(&GName::new(&con.global.module, x), true, used_qual);
                    }
                }
                return Ok(global);
            }
        }
        self.field_ref(f, loc)
    }

    fn use_host_scope(&self) -> bool {
        self.host_scope.is_some() && (self.stage > 0 || self.in_name_quote)
    }

    fn in_untyped_quote(&self) -> bool {
        self.stage > 0 && self.quote_is_typed.last() == Some(&false)
    }

    fn package_of(&self, module: &str) -> String {
        if self.host_scope.is_some_and(|h| h.module == module) {
            return "main".into();
        }
        package_of_module(module, &self.module)
    }

    fn lookup_global(&self, q: &QName, ns: Ns) -> Result<Entity, Vec<Entity>> {
        let list = match (&q.qual, ns) {
            (None, Ns::Value) => self.vals.get(&q.name),
            (None, Ns::Type) => self.types.get(&q.name),
            (Some(m), Ns::Value) => self.qvals.get(&(m.clone(), q.name.clone())),
            (Some(m), Ns::Type) => self.qtypes.get(&(m.clone(), q.name.clone())),
        };
        if !self.use_host_scope() {
            return match list.map(|l| l.as_slice()) {
                None | Some([]) => Err(Vec::new()),
                Some([one]) => Ok(one.clone()),
                Some(many) => Err(many.to_vec()),
            };
        }
        let mut combined: Vec<Entity> = list.map(|l| l.to_vec()).unwrap_or_default();
        let shadowed_local = q.qual.is_none()
            && combined.iter().any(|e| e.global.module == LOCAL_IN_QUOTE);
        if !shadowed_local {
            if let Some(host) = self.host_scope {
                let extra = match (&q.qual, ns) {
                    (None, Ns::Value) => host.vals.get(&q.name),
                    (None, Ns::Type) => host.types.get(&q.name),
                    (Some(m), Ns::Value) => host.qvals.get(&(m.clone(), q.name.clone())),
                    (Some(m), Ns::Type) => host.qtypes.get(&(m.clone(), q.name.clone())),
                };
                if let Some(es) = extra {
                    for e in es {
                        merge_entity(&mut combined, e.clone());
                    }
                }
            }
        }
        match combined.as_slice() {
            [] => Err(Vec::new()),
            [one] => Ok(one.clone()),
            _ => Err(combined),
        }
    }

    /// Like `lookup_global(q, Ns::Value)`, but ignores record fields declared under `NoFieldSelectors`.
    fn lookup_global_val(&self, q: &QName) -> Result<Entity, Vec<Entity>> {
        let list = match &q.qual {
            None => self.vals.get(&q.name),
            Some(m) => self.qvals.get(&(m.clone(), q.name.clone())),
        };
        let mut combined: Vec<Entity> = list.map(|l| l.to_vec()).unwrap_or_default();
        if self.use_host_scope() {
            let shadowed_local = q.qual.is_none()
                && combined.iter().any(|e| e.global.module == LOCAL_IN_QUOTE);
            if !shadowed_local {
                if let Some(host) = self.host_scope {
                    let extra = match &q.qual {
                        None => host.vals.get(&q.name),
                        Some(m) => host.qvals.get(&(m.clone(), q.name.clone())),
                    };
                    if let Some(es) = extra {
                        for e in es {
                            merge_entity(&mut combined, e.clone());
                        }
                    }
                }
            }
        }
        let filtered: Vec<Entity> = combined
            .into_iter()
            .filter(|e| {
                !(e.kind == EntKind::Field
                    && (self.own_no_selectors.contains(&e.global)
                        || self.imported.no_selectors.contains(&e.global)
                        || self.host_scope.is_some_and(|h| h.no_selectors.contains(&e.global))))
            })
            .collect();
        match filtered.as_slice() {
            [] => Err(Vec::new()),
            [one] => Ok(one.clone()),
            _ => Err(filtered),
        }
    }

    fn lookup_local(&self, occ: &str) -> Option<String> {
        self.locals.iter().rev().find_map(|s| s.get(occ).cloned())
    }

    fn lookup_local_depth(&self, occ: &str) -> Option<(usize, String)> {
        self.locals
            .iter()
            .enumerate()
            .rev()
            .find_map(|(i, s)| s.get(occ).map(|u| (i, u.clone())))
    }

    fn fresh(&mut self, occ: &str) -> String {
        // Unique across modules: a pattern synonym's definition, renamed in its module, is
        // substituted into others, whose own local names must not capture its names.
        self.counter += 1;
        let n = self.counter as u64 + crate::core::module_name_base(&self.module, self.boot);
        let name = format!("{occ}%{n}");
        if self.in_quote > 0 {
            self.quote_locals.insert(name.clone(), self.stage);
        }
        name
    }

    fn ambiguous(&self, q: &QName, cands: &[Entity], loc: Loc) -> RnError {
        let names: Vec<String> = cands
            .iter()
            .map(|e| format!("‘{}.{}’", e.global.module, e.global.name))
            .collect();
        RnError {
            loc,
            msg: format!(
                "Ambiguous occurrence ‘{}’\nIt could refer to {}",
                q.name,
                names.join(" or ")
            ),
        }
    }

    fn unbound(&self, q: &QName, loc: Loc, ns: Ns, con: bool) -> RnError {
        let name = display_qname(q);
        let mut msg = match (ns, con) {
            (Ns::Type, _) => format!("Not in scope: type constructor or class ‘{name}’"),
            (Ns::Value, true) => format!("Data constructor not in scope: {name}"),
            (Ns::Value, false) => format!("Variable not in scope: {name}"),
        };
        let (plain, qualified) = match ns {
            Ns::Type => (&self.types, &self.qtypes),
            Ns::Value => (&self.vals, &self.qvals),
        };
        let eligible = |entities: &[Entity]| {
            entities.len() == 1 && (ns == Ns::Type
                || matches!(entities[0].kind, EntKind::Con | EntKind::PatSyn) == con)
        };
        let mut suggestions = Vec::new();
        if let Some(alias) = &q.qual {
            for ((module, occ), entities) in qualified {
                if module == alias && eligible(entities) && one_edit_apart(&q.name, occ) {
                    suggestions.push((1, format!("{alias}.{occ}")));
                }
            }
        } else {
            for ((alias, occ), entities) in qualified {
                if occ == &q.name && eligible(entities) {
                    suggestions.push((0, format!("{alias}.{occ}")));
                }
            }
            for (occ, entities) in plain {
                if eligible(entities) && one_edit_apart(&q.name, occ) {
                    suggestions.push((1, occ.clone()));
                }
            }
            if ns == Ns::Value && !con {
                for occ in self.locals.iter().flat_map(|scope| scope.keys()) {
                    if one_edit_apart(&q.name, occ) {
                        suggestions.push((1, occ.clone()));
                    }
                }
            }
        }
        suggestions.sort_unstable();
        suggestions.dedup();
        if !suggestions.is_empty() {
            let rendered: Vec<_> = suggestions.iter().take(3).map(|(_, n)| format!("‘{n}’")).collect();
            msg.push_str(&format!("\nPerhaps you meant {}.", rendered.join(" or ")));
        }
        RnError { loc, msg }
    }

    /// Resolves a variable or constructor in the value namespace.
    fn value_ref(&mut self, q: &QName, loc: Loc, con: bool) -> RR<QName> {
        self.value_ref_with_unbound(q, loc, con, false)
    }

    /// Resolves a variable or constructor in the value namespace. In quotations, an unqualified
    /// out-of-scope variable (or, when `allow_unbound_con` is set in an untyped quotation, an
    /// unqualified out-of-scope constructor) is deferred to the splice site as `UnboundVarE`,
    /// matching GHC's Template Haskell renamer.
    fn value_ref_with_unbound(
        &mut self,
        q: &QName,
        loc: Loc,
        con: bool,
        allow_unbound_con: bool,
    ) -> RR<QName> {
        let r = self.value_ref_in_scope(q, loc, con);
        if r.is_err() && self.stage > 0 && q.qual.is_none() {
            let allow = (!con && self.in_quote > 0)
                || (con && allow_unbound_con && self.in_untyped_quote());
            if allow && self.lookup_global_val(q).is_err_and(|c| c.is_empty()) {
                return Ok(QName { qual: Some(UNBOUND_IN_QUOTE.into()), name: q.name.clone() });
            }
        }
        r
    }

    fn value_ref_in_scope(&mut self, q: &QName, loc: Loc, con: bool) -> RR<QName> {
        // `%G:M.x` names the global `x` of module `M` directly (a Template Haskell `NameG`).
        if let Some(m) = q.qual.as_deref().and_then(|x| x.strip_prefix("%G:")) {
            if m == self.module {
                if let Some(u) = &mut self.unused {
                    u.record_top_ref((q.name.clone(), true));
                }
            }
            return Ok(QName { qual: Some(m.to_string()), name: q.name.clone() });
        }
        // `%Base.x` names a Base global directly, whatever the module imports (used by
        // desugarings the parser introduces).
        if q.qual.as_deref() == Some("%Base") {
            return Ok(QName {
                qual: Some(BASE.to_string()),
                name: q.name.clone(),
            });
        }
        if q.qual.is_none() {
            if con && is_builtin_con(&q.name) {
                return Ok(builtin(&q.name, loc));
            }
            if !con {
                if let Some((depth, u)) = self.lookup_local_depth(&q.name) {
                    if let Some(min_depth) = self.static_min_local_depth {
                        if depth < min_depth {
                            return Err(RnError {
                                loc,
                                msg: format!(
                                    "Static form cannot mention local variable ‘{}’",
                                    q.name
                                ),
                            });
                        }
                    }
                    if let Some(tracker) = &mut self.unused {
                        tracker.record_local_use(&u);
                    }
                    return Ok(QName::unqual(u));
                }
            }
        }
        match self.lookup_global_val(q) {
            Ok(e) => {
                self.check_deprecated(&e.global, true, loc);
                if let Some(tracker) = &mut self.unused {
                    tracker.record_global_ref(&e.global, true, q.qual.as_deref());
                }
                Ok(QName {
                    qual: Some(e.global.module.clone()),
                    name: e.global.name.clone(),
                })
            }
            Err(cands) if cands.is_empty() && !con && self.in_quote == 0 && q.qual.is_none() && q.name.starts_with('_') => {
                Ok(QName { qual: Some(EXPR_HOLE.into()), name: q.name.clone() })
            }
            Err(cands) if cands.is_empty() => Err(self.unbound(q, loc, Ns::Value, con)),
            Err(cands) => Err(self.ambiguous(q, &cands, loc)),
        }
    }

    fn check_deprecated(&mut self, global: &GName, is_value: bool, loc: Loc) {
        if self.in_quote > 0 || global.module == self.module {
            return;
        }
        if let Some(msg) = self.imported.deprecations.get(&(global.clone(), is_value)) {
            self.warnings.push((
                loc,
                format!(
                    "In the use of ‘{}’ (imported from {}):\nDeprecated: \"{}\"",
                    global.name, global.module, msg
                ),
                crate::diagnostic::Warning::Deprecations,
            ));
        }
    }

    fn lookup_entity(&self, q: &QName, loc: Loc) -> RR<Entity> {
        // A Template Haskell global name: the entity its module exports (or a part of one).
        if let Some(m) = q.qual.as_deref().and_then(|x| x.strip_prefix("%G:")) {
            let found = self.ifaces.get(m).and_then(|i| {
                i.exports.iter().flat_map(|e| std::iter::once(e).chain(e.subs.iter())).find(|e| e.global.name == q.name && e.global.module == m).cloned()
            }).or_else(|| {
                let pkg_prefix = format!("{m}_pkg_");
                let home_key = format!("{m}_home");
                self.ifaces.iter().find_map(|(k, i)| {
                    if k.starts_with(&pkg_prefix) || k == &home_key {
                        i.exports.iter().flat_map(|e| std::iter::once(e).chain(e.subs.iter())).find(|e| e.global.name == q.name).cloned()
                    } else {
                        None
                    }
                })
            });
            if let Some(e) = found {
                return Ok(e);
            }
            if m == self.module {
                if let Some(e) = self.vals.get(&q.name).and_then(|list| list.iter().find(|e| e.global.module == m).cloned()) {
                    return Ok(e);
                }
            }
            if self.use_host_scope() {
                if let Some(host) = self.host_scope {
                    if m == host.module {
                        if let Some(e) = host.vals.get(&q.name).and_then(|list| list.iter().find(|e| e.global.module == m).cloned()) {
                            return Ok(e);
                        }
                    }
                }
            }
        }
        match self.lookup_global(q, Ns::Value) {
            Ok(e) => Ok(e),
            Err(c) if c.is_empty() => Err(self.unbound(q, loc, Ns::Value, true)),
            Err(c) => Err(self.ambiguous(q, &c, loc)),
        }
    }

    fn tycon_ref(&mut self, q: &QName, loc: Loc, infix: bool) -> RR<QName> {
        if let Some(m) = q.qual.as_deref().and_then(|x| x.strip_prefix("%G:")) {
            if m == self.module {
                if let Some(u) = &mut self.unused {
                    u.record_top_ref((q.name.clone(), false));
                }
            }
            return Ok(QName { qual: Some(m.to_string()), name: q.name.clone() });
        }
        if q.qual.is_none() && is_builtin_tycon(&q.name) {
            return Ok(builtin(&q.name, loc));
        }
        // Implicit-parameter constraints `?x t` are named by the parameter.
        if q.name.starts_with('?') {
            return Ok(q.clone());
        }
        // DataKinds: an unticked `:` in a type is the promoted list cons (optics-core's
        // `Reverse (x : xs) acc`); no type can have that name.
        if q.qual.is_none() && q.name == ":" {
            return Ok(QName { qual: Some(BUILTIN.to_string()), name: "':".to_string() });
        }
        // A promoted data constructor (DataKinds) is looked up among the values; its global
        // name keeps the tick so that it is distinct from a type of the same name.
        if let Some(bare) = q.name.strip_prefix('\'') {
            let value_name = QName { qual: q.qual.clone(), name: bare.to_string() };
            let constructor = self.lookup_global(&value_name, Ns::Value);
            // GHC also permits ticked infix syntax and its wired-in representation constructors.
            if !self.data_kinds && !infix && !constructor.as_ref().is_ok_and(|e| self.wired_promotable_constructor(e)) {
                let name = display_qname(&value_name);
                return Err(RnError { loc, msg: format!("Promoting ‘{name}’ requires DataKinds") });
            }
            // The built-in promoted constructors (list cons and nil, tuples) are always in scope.
            if q.qual.is_none() && (bare == ":" || bare == "[]" || bare == "()" || bare.starts_with("(,")) {
                return Ok(QName { qual: Some(BUILTIN.to_string()), name: format!("'{bare}") });
            }
            if bare.starts_with(|c: char| c.is_uppercase() || c == ':') {
                return match constructor {
                    Ok(e) if e.kind == EntKind::Con => {
                        self.check_deprecated(&e.global, true, loc);
                        if let Some(tracker) = &mut self.unused {
                            tracker.record_global_ref(&e.global, true, q.qual.as_deref());
                        }
                        Ok(QName {
                            qual: Some(e.global.module.clone()),
                            name: format!("'{}", e.global.name),
                        })
                    }
                    Ok(e) if e.kind == EntKind::PatSyn => Err(RnError {
                        loc,
                        msg: format!("Pattern synonym ‘{bare}’ cannot be promoted to a type"),
                    }),
                    _ => Err(RnError {
                        loc,
                        msg: format!("Data constructor not in scope: {}", bare),
                    }),
                };
            }
            return Ok(q.clone());
        }
        match self.lookup_global(q, Ns::Type) {
            Ok(e) => {
                self.check_deprecated(&e.global, false, loc);
                if let Some(tracker) = &mut self.unused {
                    tracker.record_global_ref(&e.global, false, q.qual.as_deref());
                }
                Ok(QName {
                    qual: Some(e.global.module.clone()),
                    name: e.global.name.clone(),
                })
            }
            // With DataKinds, a constructor can also be promoted without a tick.
            Err(c) if c.is_empty() => match self.lookup_global(q, Ns::Value) {
                Ok(e) if e.kind == EntKind::Con && self.data_kinds => {
                    self.check_deprecated(&e.global, true, loc);
                    if let Some(tracker) = &mut self.unused {
                        tracker.record_global_ref(&e.global, true, q.qual.as_deref());
                    }
                    Ok(QName {
                        qual: Some(e.global.module.clone()),
                        name: format!("'{}", e.global.name),
                    })
                }
                Ok(e) if e.kind == EntKind::Con => {
                    let mut error = self.unbound(q, loc, Ns::Type, false);
                    let name = display_qname(q);
                    error.msg.push_str(&format!("\nEnable DataKinds to promote the data constructor ‘{name}’."));
                    Err(error)
                }
                Ok(e) if e.kind == EntKind::PatSyn && self.data_kinds => Err(RnError {
                    loc,
                    msg: format!("Pattern synonym ‘{}’ cannot be promoted to a type", q.name),
                }),
                _ => Err(self.unbound(q, loc, Ns::Type, false)),
            },
            Err(c) => Err(self.ambiguous(q, &c, loc)),
        }
    }

    fn wired_promotable_constructor(&self, constructor: &Entity) -> bool {
        if constructor.kind != EntKind::Con || constructor.global.module != "GHC.Types" {
            return false;
        }
        let types = self.ifaces.get("GHC.Types").map_or(self.own.as_slice(), |iface| iface.exports.as_slice());
        types.iter().any(|parent| {
            matches!(parent.occ(), "RuntimeRep" | "Levity" | "VecCount" | "VecElem" | "Multiplicity")
                && parent.subs.iter().any(|sub| sub.global == constructor.global)
        })
    }

    fn rename_type_name(&mut self, q: &QName, loc: Loc, infix: bool) -> RR<QName> {
        let resolved = self.tycon_ref(q, loc, infix)?;
        if self.report_unticked_promotions && !q.name.starts_with('\'') && resolved.name.starts_with('\'') {
            let name = display_qname(q);
            let prefix_operator = !infix && q.name.chars().next().is_some_and(crate::syntax::lexer::is_symbol);
            let spelling = if prefix_operator { format!("'({name})") } else { format!("'{name}") };
            self.warnings.push((
                loc,
                format!("Unticked promoted constructor ‘{name}’\nWrite ‘{spelling}’ to make the promotion explicit."),
                crate::diagnostic::Warning::UntickedPromotedConstructors,
            ));
        }
        Ok(resolved)
    }

    /// RebindableSyntax: a numeric literal as `fromInteger (n :: Integer)` or `fromRational
    /// (r :: Rational)` with the `fromInteger`/`fromRational` in scope (renamed already).
    fn rebound_literal(&mut self, l: Lit, loc: Loc) -> RR<Expr> {
        let integer = Type::Con(QName { qual: Some("GHC.Num.Integer".into()), name: "Integer".into() }, loc);
        let (fun, ty) = match &l {
            Lit::Frac(_) => (
                "fromRational",
                Type::App(Box::new(Type::Con(QName { qual: Some("GHC.Internal.Real".into()), name: "Ratio".into() }, loc)), Box::new(integer)),
            ),
            _ => ("fromInteger", integer),
        };
        let f = self.value_ref(&QName::unqual(fun), loc, false)?;
        Ok(Expr::App(Box::new(Expr::Var(f, loc)), Box::new(Expr::Sig(Box::new(Expr::Lit(l, loc)), ty, loc))))
    }

    /// RebindableSyntax / QualifiedDo: desugar `do` (or `M.do`) blocks directly to the in-scope
    /// (or `M.`-qualified) `(>>=)`, `(>>)`, and `fail` so arbitrary indexed/restricted monads work
    /// without requiring `GHC.Base.Monad`.
    fn desugar_do(&mut self, qual: Option<&str>, stmts: Vec<Stmt>, loc: Loc) -> RR<Expr> {
        let depth = self.locals.len();
        let res = self.desugar_do_iter(qual, stmts.into_iter(), loc);
        self.locals.truncate(depth);
        res
    }

    fn desugar_do_iter(&mut self, qual: Option<&str>, mut it: std::vec::IntoIter<Stmt>, loc: Loc) -> RR<Expr> {
        let Some(first) = it.next() else {
            return Err(RnError { loc, msg: "Empty 'do' block".into() });
        };
        if it.len() == 0 {
            return match first {
                Stmt::Expr { expr, .. } => self.expr(expr),
                Stmt::Bind { loc: sloc, .. } | Stmt::Let { loc: sloc, .. } => {
                    Err(RnError { loc: sloc, msg: "The last statement in a 'do' block must be an expression".into() })
                }
            };
        }
        let op_name = |name: &str| QName { qual: qual.map(str::to_string), name: name.to_string() };
        match first {
            Stmt::Expr { expr, loc: sloc } => {
                let seq = Expr::Var(self.value_ref(&op_name(">>"), sloc, false)?, sloc);
                let e1 = self.expr(expr)?;
                let e2 = self.desugar_do_iter(qual, it, loc)?;
                Ok(Expr::App(Box::new(Expr::App(Box::new(seq), Box::new(e1))), Box::new(e2)))
            }
            Stmt::Let { decls, loc: sloc } => {
                let let_depth = self.unused.as_ref().map_or(0, |u| u.pending_let_depth());
                self.push();
                let (decls, group) = self.local_decls(decls)?;
                if let (Some(u), Some(g)) = (&mut self.unused, group) {
                    u.push_pending_let(g);
                }
                let body = self.desugar_do_iter(qual, it, loc)?;
                if let Some(u) = &mut self.unused {
                    u.pop_pending_lets(let_depth);
                }
                Ok(Expr::Let(decls, Box::new(body), sloc))
            }
            Stmt::Bind { pat, expr, loc: sloc } => {
                let bind = Expr::Var(self.value_ref(&op_name(">>="), sloc, false)?, sloc);
                let e1 = self.expr(expr)?;
                self.push();
                let pat = self.pat(pat, BindMode::Fresh)?;
                let body = self.desugar_do_iter(qual, it, loc)?;
                let lam = if self.is_irrefutable_pat(&pat) {
                    Expr::Lam(vec![pat], Box::new(body), sloc)
                } else {
                    let fail_fn = Expr::Var(self.value_ref(&op_name("fail"), sloc, false)?, sloc);
                    let fail_call = Expr::App(
                        Box::new(fail_fn),
                        Box::new(Expr::Lit(Lit::Str("Pattern match failure in do expression".into()), sloc)),
                    );
                    let tmp = self.fresh("do");
                    Expr::Lam(
                        vec![Pat::Var(tmp.clone(), sloc)],
                        Box::new(Expr::Case(
                            Box::new(Expr::Var(QName::unqual(tmp), sloc)),
                            vec![
                                Alt { pat, rhs: Rhs { body: Body::Plain(body), wheres: Vec::new() }, loc: sloc },
                                Alt { pat: Pat::Wild(sloc), rhs: Rhs { body: Body::Plain(fail_call), wheres: Vec::new() }, loc: sloc },
                            ],
                            sloc,
                        )),
                        sloc,
                    )
                };
                Ok(Expr::App(Box::new(Expr::App(Box::new(bind), Box::new(e1))), Box::new(lam)))
            }
        }
    }

    fn is_irrefutable_pat(&self, p: &Pat) -> bool {
        match p {
            Pat::Var(..) | Pat::Wild(_) | Pat::Lazy(..) | Pat::TyArg(..) => true,
            Pat::As(_, inner, _)
            | Pat::Bang(inner, _)
            | Pat::Sig(inner, _, _)
            | Pat::PatSyn(_, inner, _, _)
            | Pat::View(_, inner, _) => self.is_irrefutable_pat(inner),
            Pat::Tuple(ps, _) => ps.iter().all(|p| self.is_irrefutable_pat(p)),
            Pat::Or(ps, _) => ps.iter().any(|p| self.is_irrefutable_pat(p)),
            Pat::Con(q, args, _) => self.is_single_con(q) && args.iter().all(|p| self.is_irrefutable_pat(p)),
            Pat::Rec { con, fields, .. } => {
                self.is_single_con(con)
                    && fields.iter().all(|(_, p)| p.as_ref().is_none_or(|p| self.is_irrefutable_pat(p)))
            }
            _ => false,
        }
    }

    /// True when the renamed constructor `q` is the sole data constructor of its data/newtype.
    fn is_single_con(&self, q: &QName) -> bool {
        if q.name == "()" || q.name.starts_with("(,") {
            return true;
        }
        let check_entities = |entities: &[Entity]| {
            entities.iter().any(|e| {
                e.kind == EntKind::TyCon
                    && e.subs.iter().any(|s| s.kind == EntKind::Con && s.global.name == q.name)
                    && e.subs.iter().filter(|s| s.kind == EntKind::Con).count() == 1
            })
        };
        match q.qual.as_deref() {
            None => check_entities(&self.own),
            Some(m) if m == self.module => check_entities(&self.own),
            Some(m) => self.ifaces.get(m).is_some_and(|i| check_entities(&i.exports)),
        }
    }

    /// Extracts the derived type (the last argument of the class head) from a renamed
    /// standalone deriving head `forall ... . ctx => Class a1 ... aN`.
    fn derived_head_target(mut ty: &Type) -> Option<&Type> {
        loop {
            match ty {
                Type::Forall { body, .. } | Type::Qual(_, body) | Type::Sig(body, _) => ty = body,
                _ => break,
            }
        }
        match ty {
            Type::App(_, arg) => Some(arg),
            _ => None,
        }
    }

    /// Records in-scope data constructors of imported type constructors referenced by
    /// `StandaloneDeriving` or `DerivingVia` as used for `-Wunused-imports`, matching GHC's
    /// requirement that those constructors be in scope.
    fn mark_derived_type_cons_used(&mut self, ty: &Type, recurse_args: bool) {
        if !self.unused.as_ref().is_some_and(|u| u.warn_imports) {
            return;
        }
        fn collect_tycons(ty: &Type, recurse_args: bool, own_mod: &str, out: &mut Vec<GName>) {
            match ty {
                Type::Con(q, _) => {
                    if let Some(m) = q.qual.as_deref() {
                        if m != BUILTIN && m != own_mod {
                            let g = GName::new(m, &q.name);
                            if !out.contains(&g) {
                                out.push(g);
                            }
                        }
                    }
                }
                Type::App(f, a) => {
                    collect_tycons(f, recurse_args, own_mod, out);
                    if recurse_args {
                        collect_tycons(a, true, own_mod, out);
                    }
                }
                Type::Sig(inner, _) => collect_tycons(inner, recurse_args, own_mod, out),
                Type::Forall { body, .. } | Type::Qual(_, body) => {
                    collect_tycons(body, recurse_args, own_mod, out);
                }
                Type::Fun(a, b) if recurse_args => {
                    collect_tycons(a, true, own_mod, out);
                    collect_tycons(b, true, own_mod, out);
                }
                Type::MultFun(_, a, b) if recurse_args => {
                    collect_tycons(a, true, own_mod, out);
                    collect_tycons(b, true, own_mod, out);
                }
                Type::List(t, _) if recurse_args => collect_tycons(t, true, own_mod, out),
                Type::Tuple(ts, _) if recurse_args => {
                    for t in ts {
                        collect_tycons(t, true, own_mod, out);
                    }
                }
                _ => {}
            }
        }
        let mut tycons = Vec::new();
        collect_tycons(ty, recurse_args, &self.module, &mut tycons);
        if tycons.is_empty() {
            return;
        }
        let mut cons: Vec<GName> = Vec::new();
        let mut push_cons = |entities: &[Entity], target: &GName| {
            for e in entities {
                if e.kind == EntKind::TyCon && &e.global == target {
                    for sub in &e.subs {
                        if sub.kind == EntKind::Con && !cons.contains(&sub.global) {
                            cons.push(sub.global.clone());
                        }
                    }
                }
            }
        };
        for target in &tycons {
            if let Some(es) = self.types.get(&target.name) {
                push_cons(es, target);
            }
            for ((_, name), es) in &self.qtypes {
                if name == &target.name {
                    push_cons(es, target);
                }
            }
            if let Some(iface) = self.ifaces.get(&target.module) {
                push_cons(&iface.exports, target);
            }
        }
        if let Some(u) = &mut self.unused {
            for con in &cons {
                u.record_in_scope_import_ref(con, true);
            }
        }
    }

    fn fixity_of(&self, q: &QName) -> (Assoc, u8) {
        let lookup = |m: &str, name: &str| {
            let g = GName::new(m.to_string(), name.to_string());
            self.own_fixities
                .get(&g)
                .or_else(|| self.imported.fixities.get(&g))
                .or_else(|| self.host_scope.and_then(|h| h.fixities.get(&g)))
                .copied()
        };
        match &q.qual {
            Some(m) => lookup(m, &q.name)
                .or_else(|| q.name.strip_prefix('\'').and_then(|bare| lookup(m, bare)))
                .unwrap_or((Assoc::Left, 9)),
            None => self
                .local_fixities
                .get(&q.name)
                .or_else(|| q.name.strip_prefix('\'').and_then(|bare| self.local_fixities.get(bare)))
                .copied()
                .unwrap_or((Assoc::Left, 9)),
        }
    }

    // ----- scopes -----------------------------------------------------------

    fn push(&mut self) {
        self.locals.push(HashMap::default());
    }

    /// The definition of the pattern synonym a resolved constructor name refers to, if any.
    /// A record update whose fields all belong to one bidirectional record pattern synonym, as
    /// `case e of P x1 .. xn -> P x1' .. xn'` (the updated fields replaced).
    fn patsyn_update(&mut self, e: &Expr, fields: &[(QName, Option<Expr>)], loc: Loc) -> RR<Option<Expr>> {
        let mut globals = Vec::with_capacity(fields.len());
        for (f, _) in fields {
            match self.field_ref(f, loc) {
                Ok(q) => globals.push(q),
                Err(_) => return Ok(None),
            }
        }
        let owner = self
            .own_patsyns
            .iter()
            .chain(self.imported.patsyns.iter().filter(|(g, _)| !self.own_patsyns.contains_key(*g)))
            .find(|(g, def)| {
                def.builder
                    && globals.iter().all(|q| q.qual.as_deref() == Some(g.module.as_str()) && def.names.iter().any(|n| *n == q.name))
            });
        let Some((g, def)) = owner.map(|(g, d)| (g.clone(), d.clone())) else { return Ok(None) };
        let vars: Vec<String> = def.names.iter().map(|n| self.fresh(n)).collect();
        let pats: Vec<Pat> = vars.iter().map(|v| Pat::Var(v.clone(), loc)).collect();
        let pat = Pat::As(self.fresh("$psupd"), Box::new(subst_pat(&def.pat, &def.params, &pats)), loc);
        let mut body = Expr::Var(QName { qual: Some(g.module.clone()), name: builder_name(&g.name) }, loc);
        for (i, name) in def.names.iter().enumerate() {
            let arg = match fields.iter().zip(&globals).find(|(_, q)| q.name == *name) {
                Some(((f, Some(v)), _)) => {
                    let _ = f;
                    self.expr(v.clone())?
                }
                Some(((f, None), _)) => self.expr(Expr::Var(QName::unqual(f.name.clone()), loc))?,
                None => Expr::Var(QName::unqual(vars[i].clone()), loc),
            };
            body = Expr::App(Box::new(body), Box::new(arg));
        }
        let alt = Alt { pat, rhs: Rhs { body: Body::Plain(body), wheres: Vec::new() }, loc };
        Ok(Some(Expr::Case(Box::new(e.clone()), vec![alt], loc)))
    }

    fn patsyn_of(&self, q: &QName) -> Option<PatSynDef> {
        let module = q.qual.clone()?;
        let g = GName::new(module, q.name.clone());
        self.own_patsyns
            .get(&g)
            .or_else(|| self.imported.patsyns.get(&g))
            .cloned()
    }

    /// Renames a pattern synonym's pattern with its arguments bound, and records it.
    fn patsyn_definition(
        &mut self,
        name: &str,
        args: &[String],
        pat: &Pat,
        dir: &PatSynDir,
        loc: Loc,
    ) -> RR<()> {
        let depth = self.locals.len();
        self.push();
        let renamed = self.pat_group(vec![pat.clone()], BindMode::Fresh)?.remove(0);
        let mut params = Vec::with_capacity(args.len());
        for a in args {
            match self.lookup_local(a) {
                Some(u) => params.push(u),
                None => {
                    self.locals.truncate(depth);
                    return Err(RnError {
                        loc,
                        msg: format!("Pattern synonym argument ‘{a}’ is not bound by the pattern"),
                    });
                }
            }
        }
        self.locals.truncate(depth);
        let def = PatSynDef {
            params,
            names: args.to_vec(),
            pat: renamed,
            builder: !matches!(dir, PatSynDir::Unidirectional),
            arg_types: Vec::new(),
        };
        self.own_patsyns.insert(GName::new(self.module.clone(), name), def);
        Ok(())
    }

    fn check_shadow(&mut self, occ: &str, loc: Loc, include_top: bool) {
        if self.in_quote > 0
            || occ.is_empty()
            || occ.starts_with('_')
            || occ.contains('%')
            || occ.starts_with('$')
        {
            return;
        }
        let scopes = if include_top {
            &self.locals[..]
        } else {
            &self.locals[..self.locals.len().saturating_sub(1)]
        };
        if scopes.iter().any(|s| s.contains_key(occ)) {
            self.warnings.push((
                loc,
                format!("This binding for ‘{occ}’ shadows the existing binding"),
                crate::diagnostic::Warning::NameShadowing,
            ));
        }
    }

    fn bind(&mut self, occ: &str, loc: Loc, mode: BindMode) -> RR<String> {
        if let Some(seen) = &mut self.pat_seen {
            if !seen.insert(occ.to_string()) {
                return Err(RnError {
                    loc,
                    msg: format!("Conflicting definitions for ‘{occ}’"),
                });
            }
        }
        match mode {
            BindMode::Top => Ok(occ.to_string()),
            BindMode::Fresh => {
                self.check_shadow(occ, loc, true);
                let u = self.fresh(occ);
                if self.locals.is_empty() {
                    self.push();
                }
                self.locals.last_mut().expect("scope").insert(occ.to_string(), u.clone());
                if self.in_quote == 0 {
                    if let Some(tracker) = &mut self.unused {
                        tracker.record_match_binder(u.clone(), occ, loc);
                    }
                }
                Ok(u)
            }
            BindMode::Existing => Ok(self
                .locals
                .last()
                .and_then(|s| s.get(occ).cloned())
                .unwrap_or_else(|| occ.to_string())),
        }
    }

    // ----- declarations -----------------------------------------------------

    /// A failed declaration may leave a partially renamed pattern, scope, or quotation.
    fn rename_top_decl(&mut self, decl: Decl) -> RR<Decl> {
        let depth = self.locals.len();
        let in_quote = self.in_quote;
        let saved_unused = self.unused.as_ref().map(|u| {
            (u.use_frame_depth(), u.pending_let_depth(), u.in_class_or_instance, u.suppress_binders)
        });
        let result = self.top_decl(decl).and_then(|decl| {
            if let Decl::TypeInstance { name, equation, .. } = &decl {
                let entities = self.own.iter().chain(self.ifaces.values().flat_map(|iface| &iface.exports));
                let mut classes = entities.filter(|entity| entity.kind == EntKind::Class);
                if let Some(class) = classes.find(|class| class.subs.iter().any(|sub| {
                    sub.kind == EntKind::TyCon && sub.global.name == name.name
                        && Some(sub.global.module.as_str()) == name.qual.as_deref()
                })) {
                    return Err(RnError {
                        loc: equation.loc,
                        msg: format!("The associated type ‘{}’ must be defined inside an instance of ‘{}’", name.name, class.occ()),
                    });
                }
            }
            Ok(decl)
        });
        if result.is_err() {
            self.locals.truncate(depth);
            self.pat_seen = None;
            self.in_quote = in_quote;
            if let (Some(u), Some((uf, pl, in_ci, sup))) = (&mut self.unused, saved_unused) {
                u.truncate_state(uf, pl);
                u.in_class_or_instance = in_ci;
                u.suppress_binders = sup;
                u.set_top_owners(Vec::new());
            }
        }
        result
    }

    fn top_decl(&mut self, d: Decl) -> RR<Decl> {
        let prev_owners = if self.in_quote == 0 {
            if let Some(u) = &mut self.unused {
                if u.warn_top_binds && !u.in_class_or_instance {
                    // In GHC (`warnUnusedTopBinds`), reachability pruning applies only to top-level
                    // value bindings (`Fun` / `PatBind`). References from type signatures and
                    // type/data/class/foreign declarations count directly as root uses.
                    let owners = match &d {
                        Decl::Fun { name, .. } => {
                            if name.starts_with("$rule%") {
                                Vec::new()
                            } else if let Some(ps) = name.strip_prefix("$b") {
                                vec![(ps.to_string(), true)]
                            } else {
                                vec![(name.clone(), true)]
                            }
                        }
                        Decl::PatBind { pat, .. } => {
                            let vars: Vec<_> =
                                pat_vars(pat).into_iter().map(|(v, _)| (v, true)).collect();
                            if vars.is_empty() {
                                vec![("$wild_patbind%".to_string(), true)]
                            } else {
                                vars
                            }
                        }
                        _ => Vec::new(),
                    };
                    Some(u.set_top_owners(owners))
                } else {
                    None
                }
            } else {
                None
            }
        } else {
            None
        };
        let res = self.top_decl_inner(d);
        if let (Some(u), Some(prev)) = (&mut self.unused, prev_owners) {
            u.set_top_owners(prev);
        }
        res
    }

    fn top_decl_inner(&mut self, d: Decl) -> RR<Decl> {
        Ok(match d {
            Decl::IPBind { loc, .. } => {
                return Err(RnError { loc, msg: "Implicit-parameter bindings are only allowed in a let or where".into() })
            }
            Decl::MultBind { loc, .. } => {
                return Err(RnError { loc, msg: "Multiplicity annotations on bindings are only allowed in a let or where".into() })
            }
            Decl::DefaultSig { loc, .. } => {
                return Err(RnError { loc, msg: "A default signature outside a class".into() })
            }
            // (The driver runs declaration splices before the module is renamed.)
            Decl::Splice(_, loc) => {
                return Err(RnError { loc, msg: "A declaration splice needs TemplateHaskell".into() })
            }
            // Pattern synonyms are resolved away before declarations are renamed.
            Decl::PatSyn { loc, .. } => {
                return Err(RnError { loc, msg: "internal: pattern synonym reached the declaration pass".into() })
            }
            Decl::PatSynSig { names, ty, loc } => {
                let prev_owners = self.unused.as_mut().map(|u| {
                    u.set_top_owners(names.iter().map(|n| (n.clone(), true)).collect())
                });
                let renamed = self.partial_signature(ty, self.named_wildcards);
                if let (Some(u), Some(prev)) = (&mut self.unused, prev_owners) {
                    u.set_top_owners(prev);
                }
                Decl::PatSynSig { names, ty: renamed?, loc }
            }
            Decl::Many(_) => return Err(RnError { loc: Loc::default(), msg: "internal: grouped declarations reached the renamer".into() }),
            Decl::Sig { names, ty, loc } => {
                for n in &names {
                    // Pattern synonym builders (`$bP`) are generated with their own signatures.
                    let generated = n.starts_with("$b");
                    if !self.boot && self.in_quote == 0 && !generated && !self.own.iter().any(|e| e.kind == EntKind::Var && e.occ() == n) {
                        return Err(RnError {
                            loc,
                            msg: format!("The type signature for ‘{n}’ lacks an accompanying binding"),
                        });
                    }
                }
                Decl::Sig {
                    names,
                    ty: self.partial_signature(ty, self.named_wildcards)?,
                    loc,
                }
            }
            Decl::Fixity { assoc, prec, ops, loc } => Decl::Fixity { assoc, prec, ops, loc },
            Decl::Fun { name, clauses, loc } => {
                check_arities(&name, &clauses, loc)?;
                let ty_mark = self.scoped_tyvars.len();
                if self.scoped_type_variables {
                    if let Some(vars) = self.top_sig_tyvars.get(&name).cloned() {
                        self.scoped_tyvars.extend(vars);
                    }
                }
                let clauses_res = clauses
                    .into_iter()
                    .map(|c| self.clause(c))
                    .collect::<RR<Vec<_>>>();
                self.scoped_tyvars.truncate(ty_mark);
                Decl::Fun {
                    name,
                    clauses: clauses_res?,
                    loc,
                }
            }
            Decl::PatBind { pat, rhs, loc } => {
                let ty_mark = self.scoped_tyvars.len();
                if self.scoped_type_variables {
                    for (v, _) in pat_vars(&pat) {
                        if let Some(vars) = self.top_sig_tyvars.get(&v).cloned() {
                            self.scoped_tyvars.extend(vars);
                        }
                    }
                }
                let res = (|| -> RR<_> {
                    let pat = self.pat_group(vec![pat], BindMode::Top)?.remove(0);
                    let rhs = self.rhs(rhs)?;
                    Ok((pat, rhs))
                })();
                self.scoped_tyvars.truncate(ty_mark);
                let (pat, rhs) = res?;
                Decl::PatBind { pat, rhs, loc }
            }
            Decl::Data(mut dd) => {
                check_type_binders(&dd.tyvars, dd.loc)?;
                if !dd.newtype && !self.boot && dd.cons.is_empty() && !self.empty_data_decls {
                    return Err(RnError {
                        loc: dd.loc,
                        msg: format!("Data type ‘{}’ has no constructors\nEnable EmptyDataDecls to permit this declaration.", dd.name),
                    });
                }
                if dd.newtype {
                    check_newtype(&dd)?;
                }
                dd.tyvars = self.tyvar_binds(std::mem::take(&mut dd.tyvars))?;
                dd.kind_sig = match dd.kind_sig.take() {
                    Some(k) => Some(self.ty(k)?),
                    None => None,
                };
                dd.context = self.types(dd.context)?;
                let parameter_scope = TyVarBind::declaration_scope(&dd.tyvars, &dd.erased_kind_variables);
                for constraint in &dd.context {
                    check_declaration_wildcards(constraint, "a datatype context")?;
                    check_type_variables(constraint, &parameter_scope, "Bind it in the datatype header.")?;
                }
                for c in &mut dd.cons {
                    c.exist = self.tyvar_binds(std::mem::take(&mut c.exist))?;
                    c.context = self.types(std::mem::take(&mut c.context))?;
                    c.gadt_result = match c.gadt_result.take() {
                        Some(t) => Some(self.ty(t)?),
                        None => None,
                    };
                    c.fields = match std::mem::replace(&mut c.fields, ConFields::Positional(vec![])) {
                        ConFields::Positional(fs) => ConFields::Positional(self.fields(fs)?),
                        ConFields::Record(groups) => ConFields::Record(
                            groups
                                .into_iter()
                                .map(|(names, f)| Ok((names, self.field(f)?)))
                                .collect::<RR<Vec<_>>>()?,
                        ),
                    };
                    check_constructor_binders(c, &parameter_scope)?;
                }
                for dv in &mut dd.deriving {
                    dv.classes = self.types(std::mem::take(&mut dv.classes))?;
                    dv.via = match dv.via.take() {
                        Some(t) => {
                            let t = self.ty(t)?;
                            self.mark_derived_type_cons_used(&t, true);
                            Some(t)
                        }
                        None => None,
                    };
                }
                Decl::Data(dd)
            }
            Decl::TypeSyn { name, tyvars, erased_kind_variables, rhs, loc } => {
                check_type_binders(&tyvars, loc)?;
                let tyvars = self.tyvar_binds(tyvars)?;
                let rhs = self.ty(rhs)?;
                let mut bound = TyVarBind::declaration_scope(&tyvars, &erased_kind_variables);
                // The outer result kind of a synonym can introduce implicit kind variables.
                if let Type::Sig(_, kind) = &rhs {
                    kind.extend_variable_scope(&mut bound);
                }
                check_declaration_wildcards(&rhs, "the right-hand side of a type synonym")?;
                check_type_variables(&rhs, &bound, "Bind it in the type synonym’s header or in an explicit ‘forall’.")?;
                Decl::TypeSyn { name, tyvars, erased_kind_variables, rhs, loc }
            }
            Decl::Class(mut cd) => {
                check_type_binders(&cd.tyvars, cd.loc)?;
                cd.tyvars = self.tyvar_binds(std::mem::take(&mut cd.tyvars))?;
                cd.context = self.types(cd.context)?;
                let class_mod = if self.in_quote > 0 { LOCAL_IN_QUOTE.to_string() } else { self.module.clone() };
                let class = QName { qual: Some(class_mod), name: cd.name.clone() };
                let prev_ci = self.unused.as_mut().map(|u| std::mem::replace(&mut u.in_class_or_instance, true));
                let ty_mark = self.scoped_tyvars.len();
                let mut method_sig_tyvars: HashMap<String, Vec<String>> = HashMap::default();
                if self.scoped_type_variables {
                    for b in &cd.tyvars {
                        if !b.name.starts_with('_') {
                            self.scoped_tyvars.push(b.name.clone());
                        }
                        if let Some(k) = &b.kind {
                            k.extend_variable_scope(&mut self.scoped_tyvars);
                        }
                    }
                    for d in &cd.decls {
                        if let Decl::Sig { names, ty, .. } | Decl::DefaultSig { names, ty, .. } = d {
                            let mut vars = Vec::new();
                            collect_sig_scoped_tyvars(ty, &mut vars);
                            if !vars.is_empty() {
                                for n in names {
                                    method_sig_tyvars.entry(n.clone()).or_default().extend(vars.clone());
                                }
                            }
                        }
                    }
                }
                let mut decls = Vec::new();
                let body_res = (|| -> RR<()> {
                    for d in std::mem::take(&mut cd.decls) {
                        decls.push(match d {
                            Decl::Sig { names, ty, loc } => Decl::Sig {
                                ty: self.complete_signature(ty, "a class method signature")?,
                                names,
                                loc,
                            },
                            Decl::DefaultSig { names, ty, loc } => Decl::DefaultSig {
                                ty: self.complete_signature(ty, "a default method signature")?,
                                names,
                                loc,
                            },
                            Decl::TypeInstance { name, equation, .. } if self.class_assoc(&class, &name.name).is_none() => {
                                return Err(RnError {
                                    loc: equation.loc,
                                    msg: format!("Class ‘{}’ has no associated type named ‘{}’", cd.name, name.name),
                                });
                            }
                            // Boot interfaces can describe a default without checking its body.
                            binding @ Decl::Fun { .. } if self.boot => binding,
                            Decl::Fun { name, clauses, loc } => {
                                let m_mark = self.scoped_tyvars.len();
                                if let Some(vars) = method_sig_tyvars.get(&name) {
                                    self.scoped_tyvars.extend(vars.iter().cloned());
                                }
                                let r = self.top_decl(Decl::Fun { name, clauses, loc });
                                self.scoped_tyvars.truncate(m_mark);
                                r?
                            }
                            other => self.top_decl(other)?,
                        });
                    }
                    Ok(())
                })();
                self.scoped_tyvars.truncate(ty_mark);
                if let (Some(u), Some(prev)) = (&mut self.unused, prev_ci) {
                    u.in_class_or_instance = prev;
                }
                body_res?;
                cd.decls = decls;
                Decl::Class(cd)
            }
            Decl::Instance(mut id) => {
                check_group_signatures(&id.decls)?;
                check_type_binders(&id.binders, id.loc)?;
                let methods_with_bindings: HashSet<_> = id.decls.iter().filter_map(|decl| match decl {
                    Decl::Fun { name, .. } => Some(name.as_str()),
                    _ => None,
                }).collect();
                for decl in &id.decls {
                    if let Decl::Sig { names, loc, .. } = decl {
                        for name in names {
                            if !methods_with_bindings.contains(name.as_str()) {
                                return Err(RnError {
                                    loc: *loc,
                                    msg: format!("The instance method signature for ‘{name}’ lacks an accompanying binding"),
                                });
                            }
                        }
                    }
                }
                id.binders = self.tyvar_binds(id.binders)?;
                id.context = self.types(id.context)?;
                id.head = self.ty(id.head)?;
                let class = instance_class(&id.head);
                let methods = class.as_ref().and_then(|g| self.class_methods(g));
                let prev_ci = self.unused.as_mut().map(|u| std::mem::replace(&mut u.in_class_or_instance, true));
                let ty_mark = self.scoped_tyvars.len();
                let mut method_sig_tyvars: HashMap<String, Vec<String>> = HashMap::default();
                if self.scoped_type_variables {
                    for b in &id.binders {
                        if !b.name.starts_with('_') {
                            self.scoped_tyvars.push(b.name.clone());
                        }
                        if let Some(k) = &b.kind {
                            k.extend_variable_scope(&mut self.scoped_tyvars);
                        }
                    }
                    for c in &id.context {
                        c.extend_variable_scope(&mut self.scoped_tyvars);
                    }
                    id.head.extend_variable_scope(&mut self.scoped_tyvars);
                    for d in &id.decls {
                        if let Decl::Sig { names, ty, .. } = d {
                            let mut vars = Vec::new();
                            collect_sig_scoped_tyvars(ty, &mut vars);
                            if !vars.is_empty() {
                                for n in names {
                                    method_sig_tyvars.insert(n.clone(), vars.clone());
                                }
                            }
                        }
                    }
                }
                let mut decls = Vec::new();
                let mut seen_methods: HashSet<String> = HashSet::default();
                let body_res = (|| -> RR<()> {
                    for d in std::mem::take(&mut id.decls) {
                        match &d {
                            Decl::Fun { name, loc, .. } => {
                                if !seen_methods.insert(name.clone()) {
                                    return Err(RnError {
                                        loc: *loc,
                                        msg: format!("Multiple declarations of ‘{name}’"),
                                    });
                                }
                                if let Some(ms) = &methods {
                                    if !ms.contains(name) {
                                        return Err(RnError {
                                            loc: *loc,
                                            msg: format!("‘{name}’ is not a (visible) method of the class"),
                                        });
                                    }
                                }
                                if self.unused.as_ref().is_some_and(|u| u.warn_imports) {
                                    if let Some(gm) = class.as_ref().and_then(|g| self.class_method_global(g, name)) {
                                        let used_qual = self.import_qual_for_global(&gm, name, true);
                                        if let Some(u) = &mut self.unused {
                                            u.record_import_only_ref(&gm, true, used_qual.as_deref());
                                        }
                                    }
                                }
                            }
                            Decl::PatBind { loc, .. } => {
                                return Err(RnError {
                                    loc: *loc,
                                    msg: "Pattern bindings are not allowed in instance declarations".into(),
                                });
                            }
                            _ => {}
                        }
                        // An associated type's equation names the family as the class does, whatever
                        // the imports (`type Item (Set a) = a` under `instance GHC.Exts.IsList`).
                        if let Decl::TypeInstance { name, equation, loc } = &d {
                            if name.qual.is_none() {
                                if let Some(g) = class.as_ref().and_then(|g| self.class_assoc(g, &name.name)) {
                                    if self.unused.is_some() {
                                        if let Some(m) = &g.qual {
                                            let gn = GName::new(m.clone(), g.name.clone());
                                            let used_qual = if self.unused.as_ref().is_some_and(|u| u.warn_imports) {
                                                self.import_qual_for_global(&gn, &name.name, false)
                                            } else {
                                                None
                                            };
                                            if let Some(u) = &mut self.unused {
                                                u.record_global_ref(&gn, false, used_qual.as_deref());
                                            }
                                        }
                                    }
                                    decls.push(Decl::TypeInstance { name: g, equation: self.type_equation(equation.clone())?, loc: *loc });
                                    continue;
                                }
                                if let Some(class) = class.as_ref().filter(|class| {
                                    methods.is_some() && class.qual.as_deref() == Some(self.module.as_str())
                                }) {
                                    return Err(RnError {
                                        loc: equation.loc,
                                        msg: format!("Class ‘{}’ has no associated type named ‘{}’", class.name, name.name),
                                    });
                                }
                            }
                        }
                        decls.push(match d {
                            Decl::Sig { names, ty, loc } => Decl::Sig {
                                ty: self.complete_signature(ty, "an instance method signature")?,
                                names,
                                loc,
                            },
                            Decl::Fun { name, clauses, loc } => {
                                let m_mark = self.scoped_tyvars.len();
                                if let Some(vars) = method_sig_tyvars.get(&name) {
                                    self.scoped_tyvars.extend(vars.iter().cloned());
                                }
                                let r = self.top_decl(Decl::Fun { name, clauses, loc });
                                self.scoped_tyvars.truncate(m_mark);
                                r?
                            }
                            other => self.top_decl(other)?,
                        });
                    }
                    Ok(())
                })();
                self.scoped_tyvars.truncate(ty_mark);
                if let (Some(u), Some(prev)) = (&mut self.unused, prev_ci) {
                    u.in_class_or_instance = prev;
                }
                body_res?;
                id.decls = decls;
                Decl::Instance(id)
            }
            Decl::Deriving(mut sd) => {
                sd.context = self.types(sd.context)?;
                sd.head = self.ty(sd.head)?;
                if let Some(u) = &mut self.unused {
                    unused::mark_derived_local_datatype(u, &sd.head, &self.own);
                }
                sd.via = match sd.via.take() {
                    Some(t) => Some(self.ty(t)?),
                    None => None,
                };
                if sd.strategy != Some(Strategy::Anyclass)
                    && self.unused.as_ref().is_some_and(|u| u.warn_imports)
                {
                    if let Some(target_ty) = Self::derived_head_target(&sd.head) {
                        self.mark_derived_type_cons_used(target_ty, false);
                    }
                    if let Some(via_ty) = &sd.via {
                        self.mark_derived_type_cons_used(via_ty, true);
                    }
                }
                Decl::Deriving(sd)
            }
            Decl::Default { types, loc } => Decl::Default {
                types: self.types(types)?,
                loc,
            },
            Decl::Foreign {
                import,
                prim,
                entity,
                name,
                ty,
                loc,
            } => {
                // A foreign export names a variable in scope (or a TH global/qualified name):
                // it becomes its global name.
                let name = if import {
                    name
                } else {
                    let q = if let Some(rest) = name.strip_prefix("%G:") {
                        match rest.rfind('.') {
                            Some(i) => QName { qual: Some(format!("%G:{}", &rest[..i])), name: rest[i + 1..].to_string() },
                            None => QName::unqual(name.clone()),
                        }
                    } else if let Some(i) = name.rfind('.').filter(|&i| {
                        i > 0 && name[..i].chars().next().is_some_and(char::is_uppercase) && i + 1 < name.len()
                    }) {
                        QName { qual: Some(name[..i].to_string()), name: name[i + 1..].to_string() }
                    } else {
                        QName::unqual(name)
                    };
                    let q = self.value_ref(&q, loc, false)?;
                    match q.qual {
                        Some(m) => format!("{m}.{}", q.name),
                        None => q.name,
                    }
                };
                Decl::Foreign {
                    import,
                    prim,
                    entity,
                    name,
                    ty: self.ty(ty)?,
                    loc,
                }
            }
            Decl::KindSig { name, kind, loc } => {
                if self.in_quote == 0 && !self.own.iter().any(|e| !e.kind.is_value() && e.occ() == name) {
                    return Err(RnError {
                        loc,
                        msg: format!("The standalone kind signature for ‘{name}’ lacks an accompanying declaration"),
                    });
                }
                Decl::KindSig {
                    name,
                    kind: self.complete_signature(kind, "a standalone kind signature")?,
                    loc,
                }
            }
            annotation @ Decl::RoleAnnotation { .. } => annotation,
            Decl::Complete { cons, tycon, loc } => {
                let mut renamed_cons = Vec::with_capacity(cons.len());
                for (q, cloc) in cons {
                    if q.qual.is_none() && is_builtin_con(&q.name) {
                        renamed_cons.push((builtin(&q.name, cloc), cloc));
                        continue;
                    }
                    match self.lookup_global_val(&q) {
                        Ok(e) if matches!(e.kind, EntKind::Con | EntKind::PatSyn) => {
                            if let Some(tracker) = &mut self.unused {
                                tracker.record_global_ref(&e.global, true, q.qual.as_deref());
                            }
                            renamed_cons.push((
                                QName {
                                    qual: Some(e.global.module.clone()),
                                    name: e.global.name.clone(),
                                },
                                cloc,
                            ));
                        }
                        Ok(_) => {
                            return Err(RnError {
                                loc: cloc,
                                msg: format!(
                                    "Not in scope: data constructor ‘{}’",
                                    display_qname(&q)
                                ),
                            });
                        }
                        Err(cands) if cands.is_empty() => {
                            return Err(self.unbound(&q, cloc, Ns::Value, true));
                        }
                        Err(cands) => {
                            return Err(self.ambiguous(&q, &cands, cloc));
                        }
                    }
                }
                let renamed_tycon = match tycon {
                    Some((tc, tloc)) => {
                        if tc.qual.is_none() && is_builtin_tycon(&tc.name) {
                            Some((builtin(&tc.name, tloc), tloc))
                        } else {
                            match self.lookup_global(&tc, Ns::Type) {
                                Ok(e) if e.kind == EntKind::TyCon => {
                                    if let Some(tracker) = &mut self.unused {
                                        tracker.record_global_ref(&e.global, false, tc.qual.as_deref());
                                    }
                                    Some((
                                        QName {
                                            qual: Some(e.global.module.clone()),
                                            name: e.global.name.clone(),
                                        },
                                        tloc,
                                    ))
                                }
                                Ok(_) => {
                                    return Err(RnError {
                                        loc: tloc,
                                        msg: format!(
                                            "‘{}’ is not a type constructor",
                                            display_qname(&tc)
                                        ),
                                    });
                                }
                                Err(cands) if cands.is_empty() => {
                                    return Err(self.unbound(&tc, tloc, Ns::Type, false));
                                }
                                Err(cands) => {
                                    return Err(self.ambiguous(&tc, &cands, tloc));
                                }
                            }
                        }
                    }
                    None => None,
                };
                Decl::Complete {
                    cons: renamed_cons,
                    tycon: renamed_tycon,
                    loc,
                }
            }
            Decl::TypeFamily {
                name,
                params,
                result_kind,
                equations,
                abstract_closed,
                data,
                injective,
                loc,
            } => {
                check_type_binders(&params, loc)?;
                let params = self.tyvar_binds(params)?;
                let result_kind = match result_kind {
                    Some(k) => Some(self.ty(k)?),
                    None => None,
                };
                if let Some(loc) = abstract_closed.filter(|_| !self.boot) {
                    return Err(RnError {
                        loc,
                        msg: format!("The ‘..’ in closed type family ‘{name}’ is only allowed in an hs-boot file"),
                    });
                }
                let equations = match equations {
                    Some(eqs) => Some(
                        eqs.into_iter()
                            .map(|e| self.type_equation(e))
                            .collect::<RR<Vec<_>>>()?,
                    ),
                    None => None,
                };
                Decl::TypeFamily {
                    name,
                    params,
                    result_kind,
                    equations,
                    abstract_closed,
                    data,
                    injective,
                    loc,
                }
            }
            Decl::TypeInstance { name, equation, loc } => {
                let qname = self.tycon_ref(&name, loc, false)?;
                Decl::TypeInstance {
                    name: qname,
                    equation: self.type_equation(equation)?,
                    loc,
                }
            }
        })
    }

    fn type_equation(&mut self, e: TypeEquation) -> RR<TypeEquation> {
        let TypeEquation { args, erased_kind_variables, rhs, loc } = e;
        let args = self.types(args)?;
        let rhs = self.ty(rhs)?;
        let mut bound = erased_kind_variables.clone();
        for pattern in &args {
            pattern.extend_variable_scope(&mut bound);
        }
        check_declaration_wildcards(&rhs, "the right-hand side of a type family equation")?;
        check_type_variables(&rhs, &bound, "Bind it on the left-hand side of this type family equation.")?;
        Ok(TypeEquation { args, erased_kind_variables, rhs, loc })
    }

    /// An associated family of a class, by its occurrence name: its global name.
    fn class_assoc(&self, g: &QName, occ: &str) -> Option<QName> {
        let module = g.qual.as_deref()?;
        let class = if module == self.module || module == LOCAL_IN_QUOTE {
            self.own.iter().rev().find(|e| e.kind == EntKind::Class && e.occ() == g.name)
        } else {
            self.ifaces
                .get(module)
                .into_iter()
                .chain(self.ifaces.values())
                .find_map(|i| {
                    i.exports
                        .iter()
                        .find(|e| e.kind == EntKind::Class && e.global.module == module && e.occ() == g.name)
                })
        }?;
        let sub = class.subs.iter().find(|s| s.kind == EntKind::TyCon && s.occ() == occ)?;
        Some(QName { qual: Some(sub.global.module.clone()), name: sub.global.name.clone() })
    }

    fn class_methods(&self, g: &QName) -> Option<Vec<String>> {
        let module = g.qual.as_deref()?;
        if module == self.module || module == LOCAL_IN_QUOTE {
            let class = self.own.iter().rev().find(|e| e.kind == EntKind::Class && e.occ() == g.name)?;
            return Some(class.subs.iter().filter(|s| s.kind.is_value()).map(|s| s.occ().to_string()).collect());
        }
        // The methods any module exports the class with: a re-export of the bare class
        // (`module P (C)`) does not hide the methods another import brings.
        let mut found = false;
        let mut out: Vec<String> = Vec::new();
        for i in self.ifaces.values() {
            for e in &i.exports {
                if e.kind == EntKind::Class && e.global.module == module && e.occ() == g.name {
                    found = true;
                    for s in e.subs.iter().filter(|s| s.kind.is_value()) {
                        if !out.iter().any(|o| o == s.occ()) {
                            out.push(s.occ().to_string());
                        }
                    }
                }
            }
        }
        found.then_some(out)
    }

    fn class_method_global(&self, g: &QName, occ: &str) -> Option<GName> {
        let module = g.qual.as_deref()?;
        if module == self.module || module == LOCAL_IN_QUOTE {
            let class = self.own.iter().rev().find(|e| e.kind == EntKind::Class && e.occ() == g.name)?;
            return class
                .subs
                .iter()
                .find(|s| s.kind.is_value() && s.occ() == occ)
                .map(|s| s.global.clone());
        }
        for i in self.ifaces.get(module).into_iter().chain(self.ifaces.values()) {
            for e in &i.exports {
                if e.kind == EntKind::Class && e.global.module == module && e.occ() == g.name {
                    if let Some(sub) = e.subs.iter().find(|s| s.kind.is_value() && s.occ() == occ) {
                        return Some(sub.global.clone());
                    }
                }
            }
        }
        None
    }

    /// Finds how an entity `global` is in scope for import attribution (unqualified if present
    /// in unqualified scope, otherwise the first matching qualifier).
    fn import_qual_for_global(&self, global: &GName, occ: &str, is_value: bool) -> Option<String> {
        let (unqual, qual) = if is_value {
            (&self.vals, &self.qvals)
        } else {
            (&self.types, &self.qtypes)
        };
        if unqual.get(occ).is_some_and(|es| es.iter().any(|e| e.global == *global)) {
            return None;
        }
        qual.iter()
            .find(|((_, o), es)| o == occ && es.iter().any(|e| e.global == *global))
            .map(|((q, _), _)| q.clone())
    }

    fn tyvar_binds(&mut self, binds: Vec<TyVarBind>) -> RR<Vec<TyVarBind>> {
        binds
            .into_iter()
            .map(|b| {
                Ok(TyVarBind {
                    name: b.name,
                    inferred: b.inferred,
                    kind: match b.kind {
                        Some(k) => Some(self.ty(k)?),
                        None => None,
                    },
                })
            })
            .collect()
    }

    fn fields(&mut self, fs: Vec<Field>) -> RR<Vec<Field>> {
        fs.into_iter().map(|f| self.field(f)).collect()
    }

    fn field(&mut self, f: Field) -> RR<Field> {
        Ok(Field {
            ty: self.ty(f.ty)?,
            strict: f.strict,
            mult: f.mult.map(|m| self.ty(m)).transpose()?,
        })
    }

    fn types(&mut self, ts: Vec<Type>) -> RR<Vec<Type>> {
        ts.into_iter().map(|t| self.ty(t)).collect()
    }

    fn clause(&mut self, c: Clause) -> RR<Clause> {
        let ty_mark = self.scoped_tyvars.len();
        self.push();
        let res = (|| -> RR<_> {
            let pats = self.pat_group(c.pats, BindMode::Fresh)?;
            let rhs = self.rhs(c.rhs)?;
            Ok((pats, rhs))
        })();
        self.locals.pop();
        self.scoped_tyvars.truncate(ty_mark);
        let (pats, rhs) = res?;
        Ok(Clause {
            pats,
            rhs,
            loc: c.loc,
            end: c.end,
        })
    }

    /// Right-hand side. Where-bindings scope over guards and bodies.
    fn rhs(&mut self, rhs: Rhs) -> RR<Rhs> {
        let depth = self.locals.len();
        let let_depth = self.unused.as_ref().map_or(0, |u| u.pending_let_depth());
        self.push();
        let (wheres, group) = self.local_decls(rhs.wheres)?;
        if let (Some(u), Some(g)) = (&mut self.unused, group) {
            u.push_pending_let(g);
        }
        let body = match rhs.body {
            Body::Plain(e) => Body::Plain(self.expr(e)?),
            Body::Guarded(alts) => {
                let mut out = Vec::with_capacity(alts.len());
                for (conds, e) in alts {
                    let d = self.locals.len();
                    let ty_mark = self.scoped_tyvars.len();
                    let guard_let_depth = self.unused.as_ref().map_or(0, |u| u.pending_let_depth());
                    let res = (|| -> RR<_> {
                        let conds = self.stmts_into_scope(conds)?;
                        let e = self.expr(e)?;
                        Ok((conds, e))
                    })();
                    if let Some(u) = &mut self.unused {
                        u.pop_pending_lets(guard_let_depth);
                    }
                    self.locals.truncate(d);
                    self.scoped_tyvars.truncate(ty_mark);
                    out.push(res?);
                }
                Body::Guarded(out)
            }
        };
        if let Some(u) = &mut self.unused {
            u.pop_pending_lets(let_depth);
        }
        self.locals.truncate(depth);
        Ok(Rhs { body, wheres })
    }

    /// Binds and renames a local declaration group in the current (already pushed) scope.
    fn local_decls(&mut self, mut decls: Vec<Decl>) -> RR<(Vec<Decl>, Option<unused::LocalGroup>)> {
        check_group_signatures(&decls)?;
        let mut seen: HashSet<String> = HashSet::default();
        if self.locals.is_empty() {
            self.push();
        }
        let track_local = self.in_quote == 0
            && self.unused.as_ref().is_some_and(|u| u.warn_local_binds && u.suppress_binders == 0);
        let mut wildcard_vars: Option<HashSet<String>> = track_local.then(HashSet::default);
        // `T{..}` binds the fields it does not name: spelled out, so that they are in scope in
        // the whole group.
        for d in decls.iter_mut() {
            match d {
                Decl::PatBind { pat, .. } => self.expand_wildcards(pat, wildcard_vars.as_mut()),
                Decl::MultBind { decl, .. } => {
                    if let Decl::PatBind { pat, .. } = decl.as_mut() {
                        self.expand_wildcards(pat, wildcard_vars.as_mut());
                    }
                }
                _ => {}
            }
        }
        let mut group_uniques: HashSet<String> = HashSet::default();
        for d in &decls {
            let inner = match d {
                Decl::MultBind { decl, .. } => decl.as_ref(),
                other => other,
            };
            match inner {
                Decl::Fun { name, loc, .. } => {
                    if !seen.insert(name.clone()) {
                        return Err(RnError {
                            loc: *loc,
                            msg: format!("Conflicting definitions for ‘{name}’"),
                        });
                    }
                    self.check_shadow(name, *loc, false);
                    let u = self.fresh(name);
                    if track_local {
                        group_uniques.insert(u.clone());
                    }
                    self.locals.last_mut().expect("scope").insert(name.clone(), u);
                }
                Decl::PatBind { pat, .. } => {
                    for (v, loc) in pat_vars(pat) {
                        if !seen.insert(v.clone()) {
                            return Err(RnError {
                                loc,
                                msg: format!("Conflicting definitions for ‘{v}’"),
                            });
                        }
                        self.check_shadow(&v, loc, false);
                        let u = self.fresh(&v);
                        if track_local {
                            group_uniques.insert(u.clone());
                        }
                        self.locals.last_mut().expect("scope").insert(v, u);
                    }
                }
                _ => {}
            }
        }
        // The group's fixity declarations, for its operators.
        for d in &decls {
            if let Decl::Fixity { assoc, prec, ops, loc } = d {
                for op in ops {
                    match self.locals.last().and_then(|l| l.get(op)).cloned() {
                        Some(u) => {
                            self.local_fixities.insert(u, (*assoc, *prec));
                        }
                        None => {
                            return Err(RnError {
                                loc: *loc,
                                msg: format!("The fixity signature for ‘{op}’ lacks an accompanying binding"),
                            })
                        }
                    }
                }
            }
        }
        // Collect local signature scoped type variables before renaming bindings.
        let mut local_sig_tyvars: HashMap<String, Vec<String>> = HashMap::default();
        if self.scoped_type_variables {
            for d in &decls {
                if let Decl::Sig { names, ty, .. } = d {
                    let mut vars = Vec::new();
                    collect_sig_scoped_tyvars(ty, &mut vars);
                    if !vars.is_empty() {
                        for n in names {
                            local_sig_tyvars.insert(n.clone(), vars.clone());
                        }
                    }
                }
            }
        }
        let mut out = Vec::with_capacity(decls.len());
        let mut local_bindings: Vec<unused::LocalBinding> = Vec::new();
        let mut extra_roots: Vec<String> = Vec::new();
        for d in decls {
            out.push(self.rename_local_decl(
                d,
                track_local,
                wildcard_vars.as_ref(),
                &group_uniques,
                &local_sig_tyvars,
                &mut local_bindings,
                &mut extra_roots,
            )?);
        }
        let group = (!local_bindings.is_empty()).then_some(unused::LocalGroup {
            bindings: local_bindings,
            extra_roots,
        });
        Ok((out, group))
    }

    fn rename_local_decl(
        &mut self,
        d: Decl,
        track_local: bool,
        wildcard_vars: Option<&HashSet<String>>,
        group_uniques: &HashSet<String>,
        local_sig_tyvars: &HashMap<String, Vec<String>>,
        local_bindings: &mut Vec<unused::LocalBinding>,
        extra_roots: &mut Vec<String>,
    ) -> RR<Decl> {
        let extract_intra_uses = |rhs_uses: &HashSet<String>| {
            let mut intra = Vec::new();
            if rhs_uses.len() <= group_uniques.len() {
                for u in rhs_uses {
                    if group_uniques.contains(u) {
                        intra.push(u.clone());
                    }
                }
            } else {
                for u in group_uniques {
                    if rhs_uses.contains(u) {
                        intra.push(u.clone());
                    }
                }
            }
            intra
        };
        Ok(match d {
            Decl::IPBind { name, expr, loc } => {
                if track_local {
                    if let Some(tracker) = &mut self.unused {
                        tracker.push_use_frame();
                    }
                }
                let expr = self.expr(expr)?;
                if track_local {
                    if let Some(tracker) = &mut self.unused {
                        let rhs_uses = tracker.pop_use_frame();
                        extra_roots.extend(extract_intra_uses(&rhs_uses));
                        tracker.propagate_uses_owned(rhs_uses);
                    }
                }
                Decl::IPBind { name, expr, loc }
            }
            Decl::Fun { name, clauses, loc } => {
                check_arities(&name, &clauses, loc)?;
                let u = self.lookup_local(&name).expect("bound above");
                if track_local {
                    if let Some(tracker) = &mut self.unused {
                        tracker.push_use_frame();
                    }
                }
                let ty_mark = self.scoped_tyvars.len();
                if let Some(vars) = local_sig_tyvars.get(&name) {
                    self.scoped_tyvars.extend(vars.iter().cloned());
                }
                let clauses_res = clauses
                    .into_iter()
                    .map(|c| self.clause(c))
                    .collect::<RR<Vec<_>>>();
                self.scoped_tyvars.truncate(ty_mark);
                let clauses = clauses_res?;
                if track_local {
                    if let Some(tracker) = &mut self.unused {
                        let rhs_uses = tracker.pop_use_frame();
                        let intra_uses = extract_intra_uses(&rhs_uses);
                        tracker.propagate_uses_owned(rhs_uses);
                        local_bindings.push(unused::LocalBinding {
                            binders: vec![(u.clone(), name, loc, false)],
                            rhs_uses: intra_uses,
                        });
                    }
                }
                Decl::Fun {
                    name: u,
                    clauses,
                    loc,
                }
            }
            Decl::PatBind { pat, rhs, loc } => {
                let binders = if track_local {
                    pat_vars(&pat)
                        .into_iter()
                        .filter_map(|(v, vl)| {
                            let u = self.locals.last().and_then(|s| s.get(&v)).cloned()?;
                            let ignored = wildcard_vars.is_some_and(|wv| wv.contains(&v));
                            Some((u, v, vl, ignored))
                        })
                        .collect()
                } else {
                    Vec::new()
                };
                if track_local {
                    if let Some(tracker) = &mut self.unused {
                        tracker.push_use_frame();
                    }
                }
                let ty_mark = self.scoped_tyvars.len();
                for (v, _) in pat_vars(&pat) {
                    if let Some(vars) = local_sig_tyvars.get(&v) {
                        self.scoped_tyvars.extend(vars.iter().cloned());
                    }
                }
                let res = (|| -> RR<_> {
                    let pat = self.pat_group(vec![pat], BindMode::Existing)?.remove(0);
                    let rhs = self.rhs(rhs)?;
                    Ok((pat, rhs))
                })();
                self.scoped_tyvars.truncate(ty_mark);
                let (pat, rhs) = res?;
                if track_local {
                    if let Some(tracker) = &mut self.unused {
                        let rhs_uses = tracker.pop_use_frame();
                        if !binders.is_empty() {
                            let intra_uses = extract_intra_uses(&rhs_uses);
                            local_bindings.push(unused::LocalBinding {
                                binders,
                                rhs_uses: intra_uses,
                            });
                        }
                        tracker.propagate_uses_owned(rhs_uses);
                    }
                }
                Decl::PatBind { pat, rhs, loc }
            }
            Decl::MultBind { mult, decl, loc } => Decl::MultBind {
                mult: self.ty(mult)?,
                decl: Box::new(self.rename_local_decl(
                    *decl,
                    track_local,
                    wildcard_vars,
                    group_uniques,
                    local_sig_tyvars,
                    local_bindings,
                    extra_roots,
                )?),
                loc,
            },
            Decl::Sig { names, ty, loc } => {
                let mut us = Vec::new();
                for n in names {
                    match self.locals.last().and_then(|scope| scope.get(&n)) {
                        Some(u) => us.push(u.clone()),
                        None => {
                            return Err(RnError {
                                loc,
                                msg: format!("The type signature for ‘{n}’ lacks an accompanying binding"),
                            })
                        }
                    }
                }
                Decl::Sig {
                    names: us,
                    ty: self.partial_signature(ty, false)?,
                    loc,
                }
            }
            Decl::Fixity { assoc, prec, ops, loc } => Decl::Fixity { assoc, prec, ops, loc },
            other => {
                return Err(RnError {
                    loc: decl_loc(&other),
                    msg: "Illegal declaration in a local binding group".into(),
                })
            }
        })
    }

    // ----- statements -------------------------------------------------------

    /// Renames statements, leaving the scopes they introduce pushed.
    fn stmts_into_scope(&mut self, stmts: Vec<Stmt>) -> RR<Vec<Stmt>> {
        let mut out = Vec::with_capacity(stmts.len());
        for s in stmts {
            out.push(match s {
                Stmt::Bind { pat, expr, loc } => {
                    let expr = self.expr(expr)?;
                    self.push();
                    let pat = self.pat_group(vec![pat], BindMode::Fresh)?.remove(0);
                    Stmt::Bind { pat, expr, loc }
                }
                Stmt::Let { decls, loc } => {
                    self.push();
                    let (decls, group) = self.local_decls(decls)?;
                    if let (Some(u), Some(g)) = (&mut self.unused, group) {
                        u.push_pending_let(g);
                    }
                    Stmt::Let { decls, loc }
                }
                Stmt::Expr { expr, loc } => Stmt::Expr {
                    expr: self.expr(expr)?,
                    loc,
                },
            });
        }
        Ok(out)
    }

    fn stmts_scoped(&mut self, stmts: Vec<Stmt>) -> RR<Vec<Stmt>> {
        let depth = self.locals.len();
        let ty_mark = self.scoped_tyvars.len();
        let let_depth = self.unused.as_ref().map_or(0, |u| u.pending_let_depth());
        let out = self.stmts_into_scope(stmts);
        if let Some(u) = &mut self.unused {
            u.pop_pending_lets(let_depth);
        }
        self.locals.truncate(depth);
        self.scoped_tyvars.truncate(ty_mark);
        out
    }

    fn alt(&mut self, a: Alt) -> RR<Alt> {
        let depth = self.locals.len();
        let ty_mark = self.scoped_tyvars.len();
        self.push();
        let res = (|| -> RR<_> {
            let pat = self.pat_group(vec![a.pat], BindMode::Fresh)?.remove(0);
            let rhs = self.rhs(a.rhs)?;
            Ok((pat, rhs))
        })();
        self.locals.truncate(depth);
        self.scoped_tyvars.truncate(ty_mark);
        let (pat, rhs) = res?;
        Ok(Alt {
            pat,
            rhs,
            loc: a.loc,
        })
    }

    // ----- expressions ------------------------------------------------------

    fn expr(&mut self, e: Expr) -> RR<Expr> {
        Ok(match e {
            Expr::IPVar(name, loc) => Expr::IPVar(name, loc),
            Expr::NameQuote(is_type, q, loc) => {
                // `'f`, `'C`, `''T`: the TH `Name` of the global the name refers to, built by
                // `mkNameG_v`, `mkNameG_d` or `mkNameG_tc` from its package, module and name.
                let prev_name_quote = self.in_name_quote;
                self.in_name_quote = true;
                let res = (|| -> RR<(&'static str, Option<(String, String)>)> {
                    let global = q.qual.as_deref().and_then(|x| x.strip_prefix("%G:")).map(str::to_string);
                    if let (true, Some(m)) = (is_type, global) {
                        // A global name the compiler wrote (the reify table of a splice).
                        if m == self.module {
                            if let Some(u) = &mut self.unused {
                                u.record_top_ref((q.name.clone(), false));
                            }
                        }
                        Ok(("mkNameG_tc", Some((m, q.name.clone()))))
                    } else if is_type && q.qual.is_none() && matches!(q.name.as_str(), "~" | "->" | "[]") {
                        // The built-in type operators and the list type: GHC names them in GHC.Types.
                        Ok(("mkNameG_tc", Some(("GHC.Types".to_string(), q.name.clone()))))
                    } else if q.qual.is_none() && (q.name == "()" || q.name.starts_with("(,")) {
                        // Unit and the tuple types/constructors, in GHC.Tuple.
                        Ok((if is_type { "mkNameG_tc" } else { "mkNameG_d" }, Some(("GHC.Tuple".to_string(), q.name.clone()))))
                    } else if is_type {
                        match self.lookup_global(&q, Ns::Type) {
                            Ok(e) => {
                                if let Some(u) = &mut self.unused {
                                    u.record_global_ref(&e.global, false, q.qual.as_deref());
                                }
                                Ok(("mkNameG_tc", Some((e.global.module.clone(), e.global.name.clone()))))
                            }
                            Err(c) if c.is_empty() && self.data_kinds => match self.lookup_global(&q, Ns::Value) {
                                Ok(e) if e.kind == EntKind::Con => {
                                    if let Some(u) = &mut self.unused {
                                        u.record_global_ref(&e.global, true, q.qual.as_deref());
                                    }
                                    Ok(("mkNameG_d", Some((e.global.module.clone(), e.global.name.clone()))))
                                }
                                _ => Err(self.unbound(&q, loc, Ns::Type, false)),
                            },
                            Err(c) if c.is_empty() => Err(self.unbound(&q, loc, Ns::Type, false)),
                            Err(c) => Err(self.ambiguous(&q, &c, loc)),
                        }
                    } else {
                        let con = q.name.starts_with(|c: char| c.is_uppercase() || c == ':') || q.name == "[]";
                        if !con && q.qual.is_none() {
                            if let Some(local_u) = self.lookup_local(&q.name) {
                                if let Some(u) = &mut self.unused {
                                    u.record_local_use(&local_u);
                                }
                                Ok(("mkName", None))
                            } else {
                                let r = self.value_ref_in_scope(&q, loc, con)?;
                                Ok((if con { "mkNameG_d" } else { "mkNameG_v" }, Some((r.qual.clone().unwrap_or_else(|| self.module.clone()), r.name.clone()))))
                            }
                        } else {
                            let r = self.value_ref_in_scope(&q, loc, con)?;
                            Ok((if con { "mkNameG_d" } else { "mkNameG_v" }, Some((r.qual.clone().unwrap_or_else(|| self.module.clone()), r.name.clone()))))
                        }
                    }
                })();
                self.in_name_quote = prev_name_quote;
                let (fun, resolved) = res?;
                let th = |n: &str| Expr::Var(QName { qual: Some("GHC.Internal.TH.Syntax".into()), name: n.into() }, loc);
                let lit = |s: String| Expr::Lit(Lit::Str(s), loc);
                match resolved {
                    None => Expr::App(Box::new(th(fun)), Box::new(lit(q.name.clone()))),
                    Some((module, name)) => {
                        let module = if module == "Builtin" { "GHC.Types".to_string() } else { module };
                        let pkg = self.package_of(&module);
                        let f = Expr::App(Box::new(th(fun)), Box::new(lit(pkg)));
                        let f = Expr::App(Box::new(f), Box::new(lit(module)));
                        Expr::App(Box::new(f), Box::new(lit(name)))
                    }
                }
            }
            Expr::Splice(typed, e, loc) => {
                if self.stage <= 0 && !self.template_haskell {
                    return Err(RnError {
                        loc,
                        msg: "Syntax error on splice: TemplateHaskell is required".into(),
                    });
                }
                self.stage -= 1;
                let e = self.expr(*e);
                self.stage += 1;
                Expr::Splice(typed, Box::new(e?), loc)
            }
            Expr::QuoteType(t, loc) => {
                self.in_quote += 1;
                self.stage += 1;
                self.quote_is_typed.push(false);
                let renamed = self.ty(t);
                self.quote_is_typed.pop();
                self.stage -= 1;
                self.in_quote -= 1;
                self.quote_type(&renamed?, loc)?
            }
            Expr::QuotePat(p, loc) => {
                let depth = self.locals.len();
                self.push();
                self.in_quote += 1;
                self.stage += 1;
                self.quote_is_typed.push(false);
                let renamed = self.pat(*p, BindMode::Fresh);
                self.quote_is_typed.pop();
                self.stage -= 1;
                self.in_quote -= 1;
                self.locals.truncate(depth);
                self.quote_pat(&renamed?, loc)?
            }
            Expr::QuoteDecls(decls, loc) => {
                let saved_own = self.own.clone();
                let saved_vals = self.vals.clone();
                let saved_types = self.types.clone();
                let saved_fixities = self.own_fixities.clone();
                let saved_local_fixities = self.local_fixities.clone();
                let depth = self.locals.len();
                let saved_in_quote = self.in_quote;
                let saved_stage = self.stage;
                let saved_quote_typed_len = self.quote_is_typed.len();
                let res = (|| -> RR<Vec<Decl>> {
                    let qown = collect_own_for(&decls, LOCAL_IN_QUOTE, false)?;
                    self.push();
                    for e in &qown {
                        self.own.push(e.clone());
                        if e.kind.is_value() {
                            self.vals.insert(e.occ().to_string(), vec![e.clone()]);
                            if e.kind == EntKind::Var {
                                self.locals.last_mut().expect("scope").insert(e.occ().to_string(), e.occ().to_string());
                            }
                        } else {
                            self.types.insert(e.occ().to_string(), vec![e.clone()]);
                        }
                        for sub in &e.subs {
                            if sub.kind.is_value() {
                                self.vals.insert(sub.occ().to_string(), vec![sub.clone()]);
                                if matches!(sub.kind, EntKind::Field | EntKind::Method) {
                                    self.locals.last_mut().expect("scope").insert(sub.occ().to_string(), sub.occ().to_string());
                                }
                            } else {
                                self.types.insert(sub.occ().to_string(), vec![sub.clone()]);
                            }
                        }
                    }
                    for d in &decls {
                        match d {
                            Decl::Fixity { assoc, prec, ops, .. } => {
                                for op in ops {
                                    self.own_fixities.insert(GName::new(LOCAL_IN_QUOTE, op.clone()), (*assoc, *prec));
                                    self.local_fixities.insert(op.clone(), (*assoc, *prec));
                                }
                            }
                            Decl::Class(cd) => {
                                for item in &cd.decls {
                                    if let Decl::Fixity { assoc, prec, ops, .. } = item {
                                        for op in ops {
                                            self.own_fixities.insert(GName::new(LOCAL_IN_QUOTE, op.clone()), (*assoc, *prec));
                                            self.local_fixities.insert(op.clone(), (*assoc, *prec));
                                        }
                                    }
                                }
                            }
                            _ => {}
                        }
                    }
                    self.in_quote += 1;
                    self.stage += 1;
                    self.quote_is_typed.push(false);
                    let mut out = Vec::with_capacity(decls.len());
                    for d in decls {
                        out.push(self.top_decl(d)?);
                    }
                    Ok(out)
                })();
                self.own = saved_own;
                self.vals = saved_vals;
                self.types = saved_types;
                self.own_fixities = saved_fixities;
                self.local_fixities = saved_local_fixities;
                self.locals.truncate(depth);
                self.in_quote = saved_in_quote;
                self.stage = saved_stage;
                self.quote_is_typed.truncate(saved_quote_typed_len);
                let renamed = res?;
                self.quote_decls(&renamed, loc)?
            }
            Expr::Quote(kind, body, loc) => {
                // The names in a quoted expression are resolved as in any expression; the
                // quotation is then the code that builds its syntax (`quote.rs`).
                match (kind, body) {
                    ('e' | 'T', Some(b)) => {
                        self.in_quote += 1;
                        self.stage += 1;
                        self.quote_is_typed.push(kind == 'T');
                        let renamed = self.expr(*b);
                        let level = self.stage;
                        self.quote_is_typed.pop();
                        self.stage -= 1;
                        self.in_quote -= 1;
                        let renamed = renamed?;
                        let built = self.quote_exp(&renamed, loc, level)?;
                        if kind == 'T' {
                            let coerce = Expr::Var(QName { qual: Some("GHC.Internal.TH.Syntax".into()), name: "unsafeCodeCoerce".into() }, loc);
                            Expr::App(Box::new(coerce), Box::new(built))
                        } else {
                            built
                        }
                    }
                    (kind, body) => {
                        let body = match body {
                            Some(b) => Some(Box::new(self.expr(*b)?)),
                            None => None,
                        };
                        Expr::Quote(kind, body, loc)
                    }
                }
            }
            Expr::Var(q, loc) if q.qual.as_deref() == Some("%ThisModule") => Expr::Lit(Lit::Str(self.module.clone()), loc),
            Expr::Var(q, loc) => match self.value_ref(&q, loc, false) {
                Ok(v) => Expr::Var(v, loc),
                Err(err) => {
                    // GHC Proposal #281: calling an imported `forall a -> ...` function does not
                    // require `RequiredTypeArguments` in the caller module; non-type-argument term
                    // uses of `SCOPED_TYVAR` are still rejected by the typechecker.
                    if q.qual.is_none()
                        && self.in_quote == 0
                        && self.scoped_tyvars.iter().any(|tv| tv == &q.name)
                        && self.lookup_global_val(&q).is_err_and(|c| c.is_empty())
                    {
                        Expr::Var(
                            QName { qual: Some(SCOPED_TYVAR.into()), name: q.name },
                            loc,
                        )
                    } else {
                        return Err(err);
                    }
                }
            },
            Expr::Con(q, loc) => {
                let cq = match self.value_ref_with_unbound(&q, loc, true, true) {
                    Ok(cq) => cq,
                    Err(val_err) => {
                        // GHC Proposal #281: type constructors may be passed as visible type
                        // arguments even when `RequiredTypeArguments` is only enabled at the
                        // callee's declaration; non-type-argument uses are rejected in `tc/expr.rs`.
                        if self.in_quote == 0
                            && self.lookup_global_val(&q).is_err_and(|c| c.is_empty())
                        {
                            if let Ok(tq) = self.rename_type_name(&q, loc, false) {
                                let qual = format!("{TYPE_CON_REF}{}", tq.qual.unwrap_or_default());
                                return Ok(Expr::Con(QName { qual: Some(qual), name: tq.name }, loc));
                            }
                        }
                        return Err(val_err);
                    }
                };
                match self.patsyn_of(&cq) {
                    Some(def) if def.builder => Expr::Var(
                        QName {
                            qual: cq.qual.clone(),
                            name: builder_name(&cq.name),
                        },
                        loc,
                    ),
                    Some(_) => {
                        return Err(RnError {
                            loc,
                            msg: format!(
                                "non-bidirectional pattern synonym ‘{}’ used in an expression",
                                cq.name
                            ),
                        })
                    }
                    None => Expr::Con(cq, loc),
                }
            }
            Expr::Lit(l @ (Lit::Int(_) | Lit::Frac(_)), loc) if self.rebindable => self.rebound_literal(l, loc)?,
            Expr::Lit(l, loc) => Expr::Lit(l, loc),
            Expr::App(f, a) => {
                let is_static_body = {
                    let mut cur = f.as_ref();
                    let mut nargs = 0usize;
                    while let Expr::App(inner, _) = cur {
                        nargs += 1;
                        cur = inner.as_ref();
                    }
                    nargs == 5
                        && matches!(
                            cur,
                            Expr::Var(q, _)
                                if q.qual.as_deref() == Some("%G:GHC.Internal.StaticPtr")
                                    && q.name == "mkStaticPtr#"
                        )
                };
                let rf = self.expr(*f)?;
                let ra = if is_static_body {
                    let prev = self.static_min_local_depth;
                    self.static_min_local_depth = Some(self.locals.len());
                    let res = self.expr(*a);
                    self.static_min_local_depth = prev;
                    res?
                } else {
                    self.expr(*a)?
                };
                Expr::App(Box::new(rf), Box::new(ra))
            }
            Expr::TyApp(e, t, loc) => {
                if self.reject_expr_tyapp {
                    let is_synthetic_field_or_label = matches!(
                        (e.as_ref(), &t),
                        (Expr::Var(q, _), Type::Lit(Lit::Str(_), _))
                            if (q.name == "getField"
                                && matches!(q.qual.as_deref(), None | Some("%G:GHC.Internal.Records")))
                                || (q.name == "fromLabel"
                                    && matches!(q.qual.as_deref(), None | Some("%G:GHC.Internal.OverloadedLabels")))
                    );
                    if !is_synthetic_field_or_label {
                        return Err(RnError {
                            loc,
                            msg: "Type applications require TypeApplications".into(),
                        });
                    }
                }
                Expr::TyApp(Box::new(self.expr(*e)?), self.ty(t)?, loc)
            }
            Expr::EmbType(t, loc) => Expr::EmbType(self.ty(t)?, loc),
            Expr::OpChain(items, loc) => self.op_chain(items, loc)?,
            Expr::Lam(pats, body, loc) => {
                let depth = self.locals.len();
                let ty_mark = self.scoped_tyvars.len();
                self.push();
                let res = (|| -> RR<_> {
                    let pats = self.pat_group(pats, BindMode::Fresh)?;
                    let body = self.expr(*body)?;
                    Ok((pats, body))
                })();
                self.locals.truncate(depth);
                self.scoped_tyvars.truncate(ty_mark);
                let (pats, body) = res?;
                Expr::Lam(pats, Box::new(body), loc)
            }
            Expr::Let(decls, body, loc) => {
                let depth = self.locals.len();
                let let_depth = self.unused.as_ref().map_or(0, |u| u.pending_let_depth());
                self.push();
                let (decls, group) = self.local_decls(decls)?;
                if let (Some(u), Some(g)) = (&mut self.unused, group) {
                    u.push_pending_let(g);
                }
                let body = self.expr(*body)?;
                if let Some(u) = &mut self.unused {
                    u.pop_pending_lets(let_depth);
                }
                self.locals.truncate(depth);
                Expr::Let(decls, Box::new(body), loc)
            }
            // RebindableSyntax: `if c then t else e` is `ifThenElse c t e`.
            Expr::If(c, t, e, loc) if self.rebindable => {
                let f = Expr::Var(self.value_ref(&QName::unqual("ifThenElse"), loc, false)?, loc);
                let (c, t, e) = (self.expr(*c)?, self.expr(*t)?, self.expr(*e)?);
                [c, t, e].into_iter().fold(f, |acc, x| Expr::App(Box::new(acc), Box::new(x)))
            }
            Expr::If(c, t, e, loc) => Expr::If(
                Box::new(self.expr(*c)?),
                Box::new(self.expr(*t)?),
                Box::new(self.expr(*e)?),
                loc,
            ),
            Expr::MultiIf(alts, loc) => {
                let mut out = Vec::with_capacity(alts.len());
                for (conds, e) in alts {
                    let depth = self.locals.len();
                    let ty_mark = self.scoped_tyvars.len();
                    let let_depth = self.unused.as_ref().map_or(0, |u| u.pending_let_depth());
                    let res = (|| -> RR<_> {
                        let conds = self.stmts_into_scope(conds)?;
                        let e = self.expr(e)?;
                        Ok((conds, e))
                    })();
                    if let Some(u) = &mut self.unused {
                        u.pop_pending_lets(let_depth);
                    }
                    self.locals.truncate(depth);
                    self.scoped_tyvars.truncate(ty_mark);
                    out.push(res?);
                }
                Expr::MultiIf(out, loc)
            }
            Expr::Case(scrut, alts, loc) => {
                let scrut = self.expr(*scrut)?;
                let alts = alts.into_iter().map(|a| self.alt(a)).collect::<RR<Vec<_>>>()?;
                Expr::Case(Box::new(scrut), alts, loc)
            }
            Expr::LamCase(alts, loc) => {
                let alts = alts.into_iter().map(|a| self.alt(a)).collect::<RR<Vec<_>>>()?;
                Expr::LamCase(alts, loc)
            }
            Expr::QDo(qual, stmts, loc) if self.in_quote == 0 => {
                self.desugar_do(Some(&qual), stmts, loc)?
            }
            Expr::QDo(qual, stmts, loc) => Expr::QDo(qual, self.stmts_scoped(stmts)?, loc),
            Expr::Do(stmts, loc) if self.rebindable && self.in_quote == 0 => {
                self.desugar_do(None, stmts, loc)?
            }
            Expr::Do(stmts, loc) => Expr::Do(self.stmts_scoped(stmts)?, loc),
            Expr::Tuple(elems, loc) => {
                let mut out = Vec::with_capacity(elems.len());
                for el in elems {
                    out.push(match el {
                        Some(x) => Some(self.expr(x)?),
                        None => None,
                    });
                }
                Expr::Tuple(out, loc)
            }
            Expr::List(elems, loc) => Expr::List(
                elems
                    .into_iter()
                    .map(|x| self.expr(x))
                    .collect::<RR<Vec<_>>>()?,
                loc,
            ),
            Expr::ArithSeq { from, then, to, loc } => Expr::ArithSeq {
                from: Box::new(self.expr(*from)?),
                then: match then {
                    Some(t) => Some(Box::new(self.expr(*t)?)),
                    None => None,
                },
                to: match to {
                    Some(t) => Some(Box::new(self.expr(*t)?)),
                    None => None,
                },
                loc,
            },
            Expr::ListComp(e, branches, loc) => {
                let depth = self.locals.len();
                let let_depth = self.unused.as_ref().map_or(0, |u| u.pending_let_depth());
                let mut out_branches = Vec::with_capacity(branches.len());
                for b in branches {
                    out_branches.push(self.stmts_into_scope(b)?);
                }
                let e = self.expr(*e)?;
                if let Some(u) = &mut self.unused {
                    u.pop_pending_lets(let_depth);
                }
                self.locals.truncate(depth);
                Expr::ListComp(Box::new(e), out_branches, loc)
            }
            Expr::LeftSection(e, op, loc) => {
                let e = self.expr(*e)?;
                let op = self.op_name(&op, loc)?;
                let op = self.builder_op(op);
                Expr::LeftSection(Box::new(e), op, loc)
            }
            Expr::RightSection(op, e, loc) => {
                let op = self.op_name(&op, loc)?;
                let op = self.builder_op(op);
                let e = self.expr(*e)?;
                Expr::RightSection(op, Box::new(e), loc)
            }
            Expr::RecCon {
                con,
                fields,
                dotdot,
                loc,
            } => {
                check_record_fields(&fields, loc)?;
                // A record pattern synonym builds by its builder, its fields in the synonym's order.
                let con_q = self.value_ref(&con, loc, true)?;
                if let Some(def) = self.patsyn_of(&con_q).filter(|d| d.builder) {
                    let mut f = Expr::Var(QName { qual: con_q.qual.clone(), name: builder_name(&con_q.name) }, loc);
                    for p in &def.params {
                        let occ = p.split('%').next().unwrap_or(p).to_string();
                        let value = fields.iter().find(|(q, _)| q.name == occ).map(|(_, v)| v.clone());
                        let arg = match value {
                            Some(Some(x)) => self.expr(x)?,
                            Some(None) => self.expr(Expr::Var(QName::unqual(occ.clone()), loc))?,
                            None if dotdot && self.lookup_local(&occ).is_some() => {
                                self.expr(Expr::Var(QName::unqual(occ.clone()), loc))?
                            }
                            None => self.expr(Expr::App(
                                Box::new(Expr::Var(QName { qual: Some("%Base".into()), name: "error".into() }, loc)),
                                Box::new(Expr::Lit(Lit::Str(format!("Missing field in record construction {occ}")), loc)),
                            ))?,
                        };
                        f = Expr::App(Box::new(f), Box::new(arg));
                    }
                    return Ok(f);
                }
                let entity = self.lookup_entity(&con, loc)?;
                let mut out = Vec::new();
                let mut given: HashSet<String> = HashSet::default();
                for (f, v) in fields {
                    given.insert(f.name.clone());
                    let fq = self.con_field_ref(&entity, &f, con.qual.as_deref(), loc)?;
                    let v = match v {
                        Some(x) => Some(self.expr(x)?),
                        None => Some(self.expr(Expr::Var(QName::unqual(f.name.clone()), loc))?),
                    };
                    out.push((fq, v));
                }
                if dotdot {
                    for f in &entity.fields {
                        let label = iface::field_label(f).to_string();
                        if !given.contains(&label) && self.lookup_local(&label).is_some() {
                            if self.unused.is_some() {
                                let used_qual =
                                    if self.unused.as_ref().is_some_and(|u| u.warn_imports) {
                                        self.record_field_used_qual(
                                            &entity.global.module,
                                            f,
                                            &label,
                                            None,
                                            con.qual.as_deref(),
                                        )
                                    } else {
                                        None
                                    };
                                if let Some(u) = &mut self.unused {
                                    u.record_global_ref(
                                        &GName::new(&entity.global.module, f),
                                        true,
                                        used_qual,
                                    );
                                }
                            }
                            let fq = QName { qual: Some(entity.global.module.clone()), name: f.clone() };
                            let v = self.expr(Expr::Var(QName::unqual(label), loc))?;
                            out.push((fq, Some(v)));
                        }
                    }
                }
                Expr::RecCon {
                    con: con_q,
                    fields: out,
                    dotdot: false,
                    loc,
                }
            }
            Expr::RecUpd(e, fields, loc) => {
                check_record_fields(&fields, loc)?;
                let e = self.expr(*e)?;
                // An update of a record pattern synonym's fields (`lbi { installedPkgs = i }`
                // with `pattern LocalBuildInfo {..}`): a match on the synonym and its builder.
                if let Some(upd) = self.patsyn_update(&e, &fields, loc)? {
                    return Ok(upd);
                }
                let disambiguated = self.disambiguate_rec_upd(&fields);
                let mut out = Vec::with_capacity(fields.len());
                for (idx, (f, v)) in fields.into_iter().enumerate() {
                    // A field name in an update is the field itself, even where a local variable of
                    // the same name (a record wildcard's, say) is in scope.
                    let fq = match disambiguated.as_ref().and_then(|ds| ds.get(idx)) {
                        Some(q) => {
                            if let (Some(u), Some(m)) = (&mut self.unused, &q.qual) {
                                if m == "%Ambig" {
                                    for cand in q.name.split('\x1f') {
                                        if let Some((cm, cn)) = cand.rsplit_once('.') {
                                            u.record_global_ref(&GName::new(cm, cn), true, f.qual.as_deref());
                                        }
                                    }
                                } else {
                                    u.record_global_ref(&GName::new(m, &q.name), true, f.qual.as_deref());
                                }
                            }
                            q.clone()
                        }
                        None => self.field_ref(&f, loc)?,
                    };
                    let v = match v {
                        Some(x) => Some(self.expr(x)?),
                        None => Some(self.expr(Expr::Var(QName::unqual(f.name.clone()), loc))?),
                    };
                    out.push((fq, v));
                }
                Expr::RecUpd(Box::new(e), out, loc)
            }
            Expr::Sig(e, t, loc) => {
                let t = self.partial_signature(t, false)?;
                let ty_mark = self.scoped_tyvars.len();
                if self.scoped_type_variables {
                    collect_sig_scoped_tyvars(&t, &mut self.scoped_tyvars);
                }
                let res = self.expr(*e);
                self.scoped_tyvars.truncate(ty_mark);
                Expr::Sig(Box::new(res?), t, loc)
            }
            Expr::Wild(loc) => Expr::Wild(loc),
            Expr::AsPat(_, _, loc)
            | Expr::LazyPat(_, loc)
            | Expr::BangPat(_, loc)
            | Expr::ViewPat(_, _, loc)
            | Expr::OrPat(_, loc) => {
                return Err(RnError {
                    loc,
                    msg: "Pattern syntax in expression context".into(),
                })
            }
        })
    }

    fn op_name(&mut self, q: &QName, loc: Loc) -> RR<QName> {
        if is_con_name(&q.name) {
            self.value_ref_with_unbound(q, loc, true, true)
        } else {
            self.value_ref(q, loc, false)
        }
    }

    /// A bidirectional pattern synonym used as an operator (`` x `P` y ``) is its builder.
    fn builder_op(&self, op: QName) -> QName {
        match self.patsyn_of(&op) {
            Some(def) if def.builder => QName { qual: op.qual.clone(), name: builder_name(&op.name) },
            _ => op,
        }
    }

    fn op_expr(op: QName, loc: Loc) -> Expr {
        if is_con_name(&op.name) {
            Expr::Con(op, loc)
        } else {
            Expr::Var(op, loc)
        }
    }

    fn op_chain(&mut self, items: Vec<OpItem>, loc: Loc) -> RR<Expr> {
        let mut toks: Vec<Tk<Expr, QName>> = Vec::with_capacity(items.len());
        for it in items {
            match it {
                OpItem::Operand(e) => toks.push(Tk::Operand(self.expr(e)?)),
                OpItem::Neg(l) => toks.push(Tk::Neg(l)),
                OpItem::Op(q, l) => {
                    let qn = self.op_name(&q, l)?;
                    let (assoc, prec) = self.fixity_of(&qn);
                    let qn = self.builder_op(qn);
                    toks.push(Tk::Op {
                        op: qn,
                        name: q.name.clone(),
                        assoc,
                        prec,
                        loc: l,
                    });
                }
            }
        }
        let bin = |op: QName, l: Loc, a: Expr, b: Expr| {
            Expr::App(
                Box::new(Expr::App(Box::new(Self::op_expr(op, l)), Box::new(a))),
                Box::new(b),
            )
        };
        // RebindableSyntax: the `negate` in scope.
        let negate = if self.rebindable && toks.iter().any(|t| matches!(t, fixity::Tk::Neg(_))) {
            self.value_ref(&QName::unqual("negate"), loc, false)?
        } else {
            QName { qual: Some(BASE.to_string()), name: "negate".into() }
        };
        let neg = |l: Loc, e: Expr| Expr::App(Box::new(Expr::Var(negate.clone(), l)), Box::new(e));
        resolve(toks, &bin, &neg).map_err(|e| RnError {
            loc: if e.loc == Loc::default() { loc } else { e.loc },
            msg: e.msg,
        })
    }

    // ----- patterns ---------------------------------------------------------

    /// Renames a group of patterns that bind variables together (arguments, one
    /// statement, one alternative). Duplicate binders within the group are errors.
    fn pat_group(&mut self, pats: Vec<Pat>, mode: BindMode) -> RR<Vec<Pat>> {
        let saved = self.pat_seen.replace(HashSet::default());
        let mut out = Vec::with_capacity(pats.len());
        let mut result = Ok(());
        for p in pats {
            match self.pat(p, mode) {
                Ok(p) => out.push(p),
                Err(e) => {
                    result = Err(e);
                    break;
                }
            }
        }
        self.pat_seen = saved;
        result.map(|_| out)
    }

    fn pat(&mut self, p: Pat, mode: BindMode) -> RR<Pat> {
        Ok(match p {
            Pat::Var(occ, loc) => Pat::Var(self.bind(&occ, loc, mode)?, loc),
            Pat::Wild(loc) => Pat::Wild(loc),
            // RebindableSyntax: a numeric literal pattern is `((== lit) -> True)` with the names in
            // scope (basement's `scaleEnum 0 _`, its own `fromInteger`).
            Pat::Lit(l @ (Lit::Int(_) | Lit::Frac(_)), loc) if self.rebindable => {
                let lit = Expr::Lit(l, loc);
                self.pat(rebound_literal_pat(lit, loc), mode)?
            }
            Pat::NegLit(l @ (Lit::Int(_) | Lit::Frac(_)), loc) if self.rebindable => {
                let lit = Expr::App(Box::new(Expr::Var(QName::unqual("negate"), loc)), Box::new(Expr::Lit(l, loc)));
                self.pat(rebound_literal_pat(lit, loc), mode)?
            }
            Pat::Lit(l, loc) => Pat::Lit(l, loc),
            Pat::NegLit(l, loc) => Pat::NegLit(l, loc),
            Pat::Con(q, args, loc) => {
                let cq = self.value_ref(&q, loc, true)?;
                let mut out = Vec::with_capacity(args.len());
                for a in args {
                    out.push(self.pat(a, mode)?);
                }
                if let Some(def) = self.patsyn_of(&cq) {
                    let val_out: Vec<Pat> = out.into_iter().filter(|p| !matches!(p, Pat::TyArg(..))).collect();
                    if val_out.len() != def.params.len() {
                        return Err(RnError {
                            loc,
                            msg: format!(
                                "The pattern synonym ‘{}’ should have {} arguments, but has been given {}",
                                cq.name,
                                def.params.len(),
                                val_out.len()
                            ),
                        });
                    }
                    let irref_args = val_out.iter().all(is_syntactically_irrefutable);
                    let out = typed_args(val_out, &def.arg_types, loc);
                    return Ok(Pat::PatSyn(cq, Box::new(subst_pat(&def.pat, &def.params, &out)), irref_args, loc));
                }
                Pat::Con(cq, out, loc)
            }
            Pat::Rec {
                con,
                fields,
                dotdot,
                loc,
            } => {
                check_record_fields(&fields, loc)?;
                // `P{}` or `P{f = p}` on a pattern synonym: its prefix form, the named parameters
                // given and the others wildcards.
                let cq = self.value_ref(&con, loc, true)?;
                if let Some(def) = self.patsyn_of(&cq) {
                    let mut args: Vec<(Pat, bool)> = def.params.iter().map(|_| (Pat::Wild(loc), false)).collect();
                    for (f, p) in fields {
                        let i = def.names.iter().position(|x| *x == f.name).ok_or_else(|| RnError {
                            loc,
                            msg: format!("Pattern synonym ‘{}’ does not have field ‘{}’", cq.name, f.name),
                        })?;
                        args[i] = (
                            match p {
                                Some(p) => p,
                                None => Pat::Var(f.name.clone(), loc),
                            },
                            false,
                        );
                    }
                    if dotdot {
                        for (i, x) in def.names.iter().enumerate() {
                            if matches!(args[i].0, Pat::Wild(_)) {
                                args[i] = (Pat::Var(x.clone(), loc), true);
                            }
                        }
                    }
                    let mut out = Vec::with_capacity(args.len());
                    for (a, from_dotdot) in args {
                        if from_dotdot {
                            if let Some(u) = &mut self.unused {
                                u.suppress_binders += 1;
                            }
                        }
                        let renamed = self.pat(a, mode);
                        if from_dotdot {
                            if let Some(u) = &mut self.unused {
                                u.suppress_binders -= 1;
                            }
                        }
                        out.push(renamed?);
                    }
                    let irref_args = out.iter().all(is_syntactically_irrefutable);
                    let out = typed_args(out, &def.arg_types, loc);
                    return Ok(Pat::PatSyn(cq, Box::new(subst_pat(&def.pat, &def.params, &out)), irref_args, loc));
                }
                let entity = self.lookup_entity(&con, loc)?;
                let mut out = Vec::new();
                let mut given: HashSet<String> = HashSet::default();
                for (f, p) in fields {
                    given.insert(f.name.clone());
                    let fq = self.con_field_ref(&entity, &f, con.qual.as_deref(), loc)?;
                    let p = match p {
                        Some(p) => Some(self.pat(p, mode)?),
                        None => Some(Pat::Var(self.bind(&f.name, loc, mode)?, loc)),
                    };
                    out.push((fq, p));
                }
                if dotdot {
                    if let Some(u) = &mut self.unused {
                        u.suppress_binders += 1;
                    }
                    let res = (|| -> RR<()> {
                        for f in &entity.fields {
                            let label = iface::field_label(f).to_string();
                            if !given.contains(&label) {
                                if self.unused.is_some() {
                                    let used_qual =
                                        if self.unused.as_ref().is_some_and(|u| u.warn_imports) {
                                            self.record_field_used_qual(
                                                &entity.global.module,
                                                f,
                                                &label,
                                                None,
                                                con.qual.as_deref(),
                                            )
                                        } else {
                                            None
                                        };
                                    if let Some(u) = &mut self.unused {
                                        u.record_global_ref(
                                            &GName::new(&entity.global.module, f),
                                            true,
                                            used_qual,
                                        );
                                    }
                                }
                                let fq = QName { qual: Some(entity.global.module.clone()), name: f.clone() };
                                let v = Pat::Var(self.bind(&label, loc, mode)?, loc);
                                out.push((fq, Some(v)));
                            }
                        }
                        Ok(())
                    })();
                    if let Some(u) = &mut self.unused {
                        u.suppress_binders -= 1;
                    }
                    res?;
                }
                Pat::Rec {
                    con: cq,
                    fields: out,
                    dotdot: false,
                    loc,
                }
            }
            Pat::Tuple(ps, loc) => Pat::Tuple(self.pats(ps, mode)?, loc),
            Pat::List(ps, loc) => Pat::List(self.pats(ps, mode)?, loc),
            Pat::As(occ, p, loc) => {
                let name = self.bind(&occ, loc, mode)?;
                Pat::As(name, Box::new(self.pat(*p, mode)?), loc)
            }
            Pat::Lazy(p, loc) => Pat::Lazy(Box::new(self.pat(*p, mode)?), loc),
            Pat::Bang(p, loc) => Pat::Bang(Box::new(self.pat(*p, mode)?), loc),
            Pat::Sig(p, t, loc) => {
                let p = self.pat(*p, mode)?;
                let t = self.partial_signature(t, false)?;
                if self.scoped_type_variables {
                    t.extend_variable_scope(&mut self.scoped_tyvars);
                }
                Pat::Sig(Box::new(p), t, loc)
            }
            Pat::View(e, p, loc) => Pat::View(Box::new(self.expr(*e)?), Box::new(self.pat(*p, mode)?), loc),
            Pat::Or(ps, loc) => {
                let mut out = Vec::with_capacity(ps.len());
                for p in ps {
                    let rp = self.pat(p, mode)?;
                    let mut bound = Vec::new();
                    collect_pat_vars(&rp, &mut bound);
                    if !bound.is_empty() {
                        let names: Vec<_> = bound.iter().map(|(v, _)| v.as_str()).collect();
                        return Err(RnError {
                            loc,
                            msg: format!("Or-patterns cannot bind variables: {}", names.join(", ")),
                        });
                    }
                    out.push(rp);
                }
                Pat::Or(out, loc)
            }
            Pat::Splice(e, loc) => {
                if self.stage <= 0 {
                    return Err(RnError { loc, msg: "A pattern splice needs TemplateHaskell".into() });
                }
                self.stage -= 1;
                let e = self.expr(*e);
                self.stage += 1;
                Pat::Splice(Box::new(e?), loc)
            }
            Pat::TyArg(t, loc) => {
                let t = self.ty(t)?;
                t.extend_variable_scope(&mut self.scoped_tyvars);
                Pat::TyArg(t, loc)
            }
            Pat::EmbType(t, loc) => {
                let t = self.ty(t)?;
                t.extend_variable_scope(&mut self.scoped_tyvars);
                Pat::EmbType(t, loc)
            }
            Pat::PatSyn(q, inner, irref, loc) => {
                Pat::PatSyn(q, Box::new(self.pat(*inner, mode)?), irref, loc)
            }
            Pat::OpChain(items, loc) => {
                let mut toks: Vec<Tk<Pat, QName>> = Vec::with_capacity(items.len());
                for it in items {
                    match it {
                        PatOpItem::Operand(p) => toks.push(Tk::Operand(self.pat(p, mode)?)),
                        PatOpItem::Op(q, l) => {
                            let qn = self.value_ref(&q, l, true)?;
                            let (assoc, prec) = self.fixity_of(&qn);
                            toks.push(Tk::Op {
                                op: qn,
                                name: q.name.clone(),
                                assoc,
                                prec,
                                loc: l,
                            });
                        }
                    }
                }
                let bin = |op: QName, l: Loc, a: Pat, b: Pat| Pat::Con(op, vec![a, b], l);
                let neg = |_: Loc, p: Pat| p;
                let resolved = resolve(toks, &bin, &neg).map_err(|e| RnError {
                    loc: if e.loc == Loc::default() { loc } else { e.loc },
                    msg: e.msg,
                })?;
                // Infix uses of pattern synonyms (`x :<| xs`) are expanded like prefix ones.
                self.expand_infix_patsyns(resolved)
            }
        })
    }

    /// Expands the pattern synonyms at the binary nodes of a resolved infix pattern.
    fn expand_infix_patsyns(&self, p: Pat) -> Pat {
        match p {
            Pat::Con(q, args, loc) if args.len() == 2 => {
                let args: Vec<Pat> = args.into_iter().map(|a| self.expand_infix_patsyns(a)).collect();
                match self.patsyn_of(&q) {
                    Some(def) if def.params.len() == 2 => {
                        let irref_args = args.iter().all(is_syntactically_irrefutable);
                        Pat::PatSyn(q, Box::new(subst_pat(&def.pat, &def.params, &typed_args(args, &def.arg_types, loc))), irref_args, loc)
                    }
                    _ => Pat::Con(q, args, loc),
                }
            }
            other => other,
        }
    }

    fn pats(&mut self, ps: Vec<Pat>, mode: BindMode) -> RR<Vec<Pat>> {
        ps.into_iter().map(|p| self.pat(p, mode)).collect()
    }

    // ----- types ------------------------------------------------------------

    fn partial_signature(&mut self, ty: Type, named: bool) -> RR<Type> {
        if !self.partial_type_signatures {
            if let Some((name, loc)) = ty.first_wildcard(named) {
                return Err(RnError {
                    loc,
                    msg: format!("Found type wildcard ‘{name}’\nEnable PartialTypeSignatures to use an inferred type here."),
                });
            }
        }
        self.ty(ty)
    }

    fn complete_signature(&mut self, ty: Type, context: &str) -> RR<Type> {
        if let Some((_, loc)) = ty.first_wildcard(false) {
            return Err(RnError { loc, msg: format!("Wildcard ‘_’ is not allowed in {context}") });
        }
        self.ty(ty)
    }

    fn ty(&mut self, t: Type) -> RR<Type> {
        Ok(match t {
            Type::Var(v, loc) => Type::Var(v, loc),
            Type::Con(q, loc) => Type::Con(self.rename_type_name(&q, loc, false)?, loc),
            Type::App(f, a) => Type::App(Box::new(self.ty(*f)?), Box::new(self.ty(*a)?)),
            Type::Fun(a, b) => Type::Fun(Box::new(self.ty(*a)?), Box::new(self.ty(*b)?)),
            Type::MultFun(m, a, b) => Type::MultFun(Box::new(self.ty(*m)?), Box::new(self.ty(*a)?), Box::new(self.ty(*b)?)),
            Type::List(t, loc) => Type::List(Box::new(self.ty(*t)?), loc),
            Type::Tuple(ts, loc) => Type::Tuple(self.types(ts)?, loc),
            Type::Forall { binders, body, parenthesized, visible } => Type::Forall {
                binders: self.tyvar_binds(binders)?, body: Box::new(self.ty(*body)?), parenthesized, visible,
            },
            Type::Qual(ctx, body) => Type::Qual(self.types(ctx)?, Box::new(self.ty(*body)?)),
            Type::Sig(t, k) => Type::Sig(Box::new(self.ty(*t)?), Box::new(self.ty(*k)?)),
            Type::OpChain(items, loc) => {
                let mut toks: Vec<Tk<Type, QName>> = Vec::with_capacity(items.len());
                for it in items {
                    match it {
                        TypeOpItem::Operand(t) => toks.push(Tk::Operand(self.ty(t)?)),
                        TypeOpItem::Op(q, l) => {
                            let qn = self.rename_type_name(&q, l, true)?;
                            let (assoc, prec) = self.fixity_of(&qn);
                            toks.push(Tk::Op {
                                op: qn,
                                name: q.name.clone(),
                                assoc,
                                prec,
                                loc: l,
                            });
                        }
                    }
                }
                let bin = |op: QName, l: Loc, a: Type, b: Type| {
                    Type::App(
                        Box::new(Type::App(Box::new(Type::Con(op, l)), Box::new(a))),
                        Box::new(b),
                    )
                };
                let neg = |_: Loc, t: Type| t;
                resolve(toks, &bin, &neg).map_err(|e| RnError {
                    loc: if e.loc == Loc::default() { loc } else { e.loc },
                    msg: e.msg,
                })?
            }
            Type::Lit(l, loc) => {
                if let Lit::Str(s) = &l {
                    if let Some(u) = &mut self.unused {
                        u.record_field_label_ref(s);
                    }
                }
                Type::Lit(l, loc)
            }
            Type::Wild(loc) => Type::Wild(loc),
            Type::Splice(e, loc) => {
                if self.stage <= 0 && !self.template_haskell {
                    return Err(RnError {
                        loc,
                        msg: "A type splice needs TemplateHaskell".into(),
                    });
                }
                self.stage -= 1;
                let e = self.expr(*e);
                self.stage += 1;
                Type::Splice(Box::new(e?), loc)
            }
        })
    }

    // ----- exports ----------------------------------------------------------

    /// All the children of a type or class (its constructors, fields or methods), as its defining
    /// module (or any other) exports them, beyond the ones an import brought into scope.
    fn all_children(&self, e: &Entity) -> Vec<Entity> {
        let mut out = e.subs.clone();
        let push_unique = |out: &mut Vec<Entity>, c: &Entity| {
            if !out.iter().any(|o| o.global == c.global && o.kind.is_value() == c.kind.is_value()) {
                out.push(c.clone());
            }
        };
        for x in self.own.iter().filter(|x| !x.kind.is_value() && x.global == e.global) {
            for c in &x.subs {
                push_unique(&mut out, c);
            }
        }
        if let Some(extra) = self.family_subs.get(&e.global) {
            for c in extra {
                push_unique(&mut out, c);
            }
        }
        let defining = self.ifaces.get(&e.global.module).into_iter();
        for iface in defining.chain(self.ifaces.values()) {
            for x in iface.exports.iter().filter(|x| !x.kind.is_value() && x.global == e.global) {
                for c in &x.subs {
                    push_unique(&mut out, c);
                }
            }
        }
        out
    }

    /// All subordinates of `t` that `exports` makes available: both those already nested in
    /// `t.subs` and any subordinate exported separately at top level in `exports`.
    fn exported_subs(&self, t: &Entity, exports: &[Entity]) -> Vec<Entity> {
        let mut available = t.subs.clone();
        let known = self.all_children(t);
        for v in exports {
            if known.iter().any(|c| c.global == v.global && c.kind.is_value() == v.kind.is_value())
                && !available.iter().any(|a| a.global == v.global && a.kind.is_value() == v.kind.is_value())
            {
                available.push(v.clone());
            }
        }
        available
    }

    /// Chooses the entities an import item denotes from `exports`, matching separately-exported
    /// subordinates of a type or class (e.g. `import M (C(m))` / `import M (C(..))` when `M`
    /// exports `C` and `m` separately) and rejecting unknown or non-member sub-items.
    fn select_import_item(&self, exports: &[Entity], item: &IEItem, hiding: bool) -> Result<Vec<Entity>, String> {
        match item {
            IEItem::Var(q) | IEItem::Pattern(q) => {
                // A value may be exported on its own or as a method, field or constructor of a
                // type or class exported with its sub-entities.
                let found: Vec<Entity> = exports
                    .iter()
                    .flat_map(|e| std::iter::once(e).chain(e.subs.iter()))
                    .filter(|e| e.kind.is_value() && e.occ() == q.name)
                    .cloned()
                    .collect();
                if found.is_empty() {
                    // Constructors and types are also reachable by a bare name in hiding lists.
                    let types: Vec<Entity> = exports
                        .iter()
                        .filter(|e| !e.kind.is_value() && e.occ() == q.name)
                        .cloned()
                        .collect();
                    if types.is_empty() {
                        Err(item_name(item))
                    } else {
                        Ok(types)
                    }
                } else {
                    Ok(found)
                }
            }
            IEItem::Thing { name, subs } => {
                // A type is exported on its own, or as the associated type of an exported class
                // (`Item` of `IsList(..)`), and can be imported by its name either way.
                let t = exports.iter().find(|e| !e.kind.is_value() && e.occ() == name.name).or_else(|| {
                    exports.iter().flat_map(|e| e.subs.iter()).find(|e| !e.kind.is_value() && e.occ() == name.name)
                });
                let Some(t) = t else {
                    // No type of this name: a bare constructor or pattern synonym (`import M (Just)`).
                    if matches!(subs, Subs::None) {
                        return self.select_import_item(exports, &IEItem::Var(name.clone()), hiding);
                    }
                    return Err(item_name(item));
                };
                // The type or class, with the sub-entities the item names (none for a bare `C`).
                let mut kept = t.clone();
                kept.subs = match subs {
                    Subs::None => Vec::new(),
                    Subs::All | Subs::AllPlus(_) => self.exported_subs(t, exports),
                    Subs::Some(names) => {
                        let available = self.exported_subs(t, exports);
                        if !hiding {
                            for n in names {
                                if !available.iter().any(|s| s.occ() == n) {
                                    return Err(format!("{}({n})", name.name));
                                }
                            }
                        }
                        available
                            .into_iter()
                            .filter(|s| names.iter().any(|n| n == s.occ()))
                            .collect()
                    }
                };
                Ok(vec![kept])
            }
            IEItem::Module(_) => Ok(Vec::new()),
        }
    }

    /// Record wildcards (of constructors and record pattern synonyms) as named field puns.
    /// Records wildcard-expanded binder names in `wildcard_vars` so `-Wunused-local-binds`
    /// never warns on them.
    fn expand_wildcards(&mut self, p: &mut Pat, mut wildcard_vars: Option<&mut HashSet<String>>) {
        match p {
            Pat::Rec { con, fields, dotdot, loc } => {
                for (_, sub) in fields.iter_mut() {
                    if let Some(s) = sub {
                        self.expand_wildcards(s, wildcard_vars.as_deref_mut());
                    }
                }
                if !*dotdot {
                    return;
                }
                let loc = *loc;
                let labels: Vec<String> = match self.value_ref(con, loc, true).ok().and_then(|q| self.patsyn_of(&q)) {
                    Some(def) => def.names.clone(),
                    None => {
                        let Ok(entity) = self.lookup_entity(con, loc) else { return };
                        entity.fields.iter().map(|f| iface::field_label(f).to_string()).collect()
                    }
                };
                for label in labels {
                    if !fields.iter().any(|(q, _)| q.name == label) {
                        if let Some(wv) = wildcard_vars.as_deref_mut() {
                            wv.insert(label.clone());
                        }
                        fields.push((QName::unqual(label), None));
                    }
                }
                *dotdot = false;
            }
            Pat::View(_, inner, _)
            | Pat::As(_, inner, _)
            | Pat::Lazy(inner, _)
            | Pat::Bang(inner, _)
            | Pat::Sig(inner, _, _)
            | Pat::PatSyn(_, inner, _, _) => {
                self.expand_wildcards(inner, wildcard_vars)
            }
            Pat::Con(_, ps, _) | Pat::Tuple(ps, _) | Pat::List(ps, _) | Pat::Or(ps, _) => {
                for x in ps {
                    self.expand_wildcards(x, wildcard_vars.as_deref_mut());
                }
            }
            Pat::OpChain(items, _) => {
                for it in items {
                    if let PatOpItem::Operand(x) = it {
                        self.expand_wildcards(x, wildcard_vars.as_deref_mut());
                    }
                }
            }
            _ => {}
        }
    }

    /// The children `T (..)` exports: those of T in scope, however they were imported
    /// (`import M (C, m)` brings class C and its method m in separately).
    fn children_in_scope(&self, e: &Entity) -> Vec<Entity> {
        let mut out = e.subs.clone();
        for c in self.all_children(e) {
            if out.iter().any(|o| o.global == c.global) {
                continue;
            }
            let has = |l: &Vec<Entity>| l.iter().any(|x| x.global == c.global);
            let (unqualified, qualified) = if c.kind.is_value() {
                (&self.vals, &self.qvals)
            } else {
                (&self.types, &self.qtypes)
            };
            let scoped = unqualified.get(c.occ()).is_some_and(has)
                || qualified.iter().any(|((_, occ), l)| occ == c.occ() && has(l));
            if scoped {
                out.push(c);
            }
        }
        out
    }

    fn export_named_children(
        &self, parent: &Entity, names: &[String], loc: Loc, out: &mut Vec<Entity>, errors: &mut Vec<RnError>,
    ) {
        let available = self.children_in_scope(parent);
        let patterns: Vec<_> = names.iter()
            .filter_map(|name| self.lookup_global(&QName::unqual(name.clone()), Ns::Value).ok())
            .filter(|entity| entity.kind == EntKind::PatSyn)
            .collect();
        let is_pattern_field = |child: &Entity| {
            available
                .iter()
                .chain(&patterns)
                .chain(self.own.iter())
                .chain(self.vals.values().flatten())
                .chain(self.qvals.values().flatten())
                .any(|pattern| {
                    pattern.kind == EntKind::PatSyn
                        && pattern.global.module == child.global.module
                        && pattern.fields.contains(&child.global.name)
                })
        };
        for name in names {
            let mut children = available.iter().filter(|child| child.occ() == name).peekable();
            if children.peek().is_some() {
                for child in children {
                    if !out.iter().any(|previous| previous.global == child.global && previous.kind == child.kind) {
                        out.push(child.clone());
                    }
                }
                continue;
            }

            // A pattern synonym can be bundled with a type that did not declare it,
            // together with the selectors of its record fields.
            let q = QName::unqual(name.clone());
            match self.lookup_global(&q, Ns::Value) {
                Ok(child) if child.kind == EntKind::PatSyn || is_pattern_field(&child) => {
                    if !out.iter().any(|previous| previous.global == child.global && previous.kind == child.kind) {
                        out.push(child);
                    }
                }
                Ok(_) => errors.push(RnError {
                    loc,
                    msg: format!(
                        "‘{}’ does not own ‘{name}’\nExport ‘{name}’ on its own or with its declaring type or class.",
                        parent.occ(),
                    ),
                }),
                Err(candidates) if candidates.is_empty() => {
                    let con = name.starts_with(|c: char| c.is_uppercase() || c == ':');
                    let mut error = self.unbound(&q, loc, Ns::Value, con);
                    error.msg.push_str(&format!("\nIn the export of ‘{}’.", parent.occ()));
                    errors.push(error);
                }
                Err(candidates) => errors.push(self.ambiguous(&q, &candidates, loc)),
            }
        }
    }

    fn compute_exports(
        &mut self, items: Option<&[IEItem]>, export_locs: &[Loc], module_loc: Loc, imports: &[Import],
        warnings: &mut Vec<(Loc, String, crate::diagnostic::Warning)>,
    ) -> Result<Vec<Entity>, RnErrors> {
        use crate::diagnostic::Warning;
        let Some(items) = items else {
            return Ok(self.own.clone());
        };
        #[derive(Clone, Copy, PartialEq, Eq, Hash)]
        enum Namespace {
            Type,
            Value,
            Field,
        }
        #[derive(Clone, Copy)]
        enum ExportStyle {
            Single,
            Grouped,
            Implicit,
        }
        let track_imports = self.unused.as_ref().is_some_and(|u| u.warn_imports);
        let mut export_refs: Vec<(GName, bool, Option<String>)> = Vec::new();
        let mut module_reexports: Vec<(String, Vec<(GName, bool)>)> = Vec::new();
        let mut out: Vec<Entity> = Vec::new();
        let mut errors = Vec::new();
        let mut exported = HashMap::<(String, Namespace), (GName, Loc)>::default();
        let mut conflicts = HashSet::default();
        let mut exported_fields = HashSet::default();
        let mut export_sites = HashMap::<(GName, bool), [Option<Loc>; 3]>::default();
        let mut exported_modules = HashSet::default();
        let warn_repeated_children = |wildcard: &[Entity], names: &[String], loc, warnings: &mut Vec<_>| {
            if !self.warn_duplicate_exports {
                return;
            }
            let mut seen: HashSet<&str> = wildcard.iter().map(Entity::occ).collect();
            for name in names {
                if !seen.insert(name) {
                    warnings.push((
                        loc,
                        format!("‘{name}’ appears more than once in this export item"),
                        Warning::DuplicateExports,
                    ));
                }
            }
        };
        // A module can export a type or class more than once (`module System.Random, Uniform(..)`
        // where `System.Random` exported bare `Uniform` without its methods). Merge their
        // sub-entities into one entry so `select_item` sees all exported children.
        let mut push_export = |out: &mut Vec<Entity>, errors: &mut Vec<RnError>, warnings: &mut Vec<_>,
                               e: Entity, item: &IEItem, loc: Loc| {
            let covered = std::iter::once((&e, true)).chain(e.subs.iter().map(|child| (child, false)));
            for (entity, root) in covered {
                if self.warn_duplicate_exports {
                    let style = match item {
                        IEItem::Var(_) | IEItem::Pattern(_) | IEItem::Thing { subs: Subs::None, .. } => ExportStyle::Single,
                        IEItem::Thing { subs, .. } if root
                            || matches!(subs, Subs::Some(_))
                            || matches!(subs, Subs::AllPlus(names) if names.iter().any(|name| name == entity.occ())) => ExportStyle::Grouped,
                        _ => ExportStyle::Implicit,
                    };
                    let sites = export_sites.entry((entity.global.clone(), entity.kind.is_value())).or_default();
                    // A direct export can duplicate any earlier occurrence. Members of
                    // grouped exports warn when both items name the entity explicitly.
                    let first = match style {
                        ExportStyle::Single => sites.iter().flatten().min().copied(),
                        ExportStyle::Grouped => sites[..2].iter().flatten().min().copied(),
                        ExportStyle::Implicit => sites[ExportStyle::Single as usize],
                    };
                    if let Some(first) = first {
                        warnings.push((
                            loc,
                            format!(
                                "‘{}’ is exported more than once\nThe earlier export is at line {}, column {}.",
                                entity.occ(), first.line, first.col,
                            ),
                            Warning::DuplicateExports,
                        ));
                    }
                    sites[style as usize].get_or_insert(loc);
                }
                let namespace = match entity.kind {
                    EntKind::Field if self.duplicate_record_fields => continue,
                    EntKind::Field => Namespace::Field,
                    kind if kind.is_value() => Namespace::Value,
                    _ => Namespace::Type,
                };
                let name = entity.occ();
                if namespace == Namespace::Field && !exported_fields.insert(entity.global.clone()) {
                    continue;
                }
                let (first, first_loc) = exported.entry((name.to_string(), namespace))
                    .or_insert_with(|| (entity.global.clone(), loc));
                // A single module re-export can bring several fields with the same label.
                if namespace == Namespace::Field && *first_loc == loc {
                    continue;
                }
                if *first != entity.global && conflicts.insert((entity.global.clone(), namespace)) {
                    let earlier = format!("The earlier export is at line {}, column {}.", first_loc.line, first_loc.col);
                    let msg = if namespace == Namespace::Field {
                        format!("Duplicate record field ‘{name}’ in the export list\n{earlier}\nEnable DuplicateRecordFields to export both fields.")
                    } else {
                        let namespace = if namespace == Namespace::Value { "value" } else { "type" };
                        format!(
                            "Conflicting exports for {namespace} ‘{name}’\nBoth ‘{}.{name}’ and ‘{}.{name}’ would be exported as ‘{name}’.\n{earlier}",
                            first.module, entity.global.module,
                        )
                    };
                    errors.push(RnError { loc, msg });
                }
            }
            if let Some(existing) = out.iter_mut().find(|x| x.global == e.global && x.kind.is_value() == e.kind.is_value()) {
                for s in e.subs {
                    if !existing.subs.iter().any(|o| o.global == s.global) {
                        existing.subs.push(s);
                    }
                }
            } else {
                out.push(e);
            }
        };
        // The exported types and classes with all their children, so that a child exported on its
        // own (`StateT(StateT), runStateT`) is still one of its parent's (imported by `StateT(..)`).
        let mut parents: Vec<(GName, Vec<Entity>)> = Vec::new();
        for (index, item) in items.iter().enumerate() {
            let loc = export_locs.get(index).copied().unwrap_or(module_loc);
            match item {
                IEItem::Var(q)
                    if q.qual.is_none() && is_builtin_tycon(&q.name) && self.lookup_global_val(q).is_err() => {}
                IEItem::Var(q) | IEItem::Pattern(q) => {
                    let e = self.lookup_global_val(q).map_err(|c| {
                        if c.is_empty() {
                            self.unbound(q, loc, Ns::Value, matches!(item, IEItem::Pattern(_)))
                        } else {
                            self.ambiguous(q, &c, loc)
                        }
                    });
                    match e {
                        Ok(e) => {
                            if track_imports {
                                export_refs.push((e.global.clone(), e.kind.is_value(), q.qual.clone()));
                            }
                            push_export(&mut out, &mut errors, warnings, e, item, loc);
                        }
                        Err(error) => errors.push(error),
                    }
                }
                IEItem::Thing { name, .. } if name.qual.is_none() && is_builtin_tycon(&name.name) => {
                    // Built-in syntax and operators have no defining entity to export.
                }
                IEItem::Thing { name, subs } => {
                    let e = self.lookup_global(name, Ns::Type).map_err(|c| {
                        if c.is_empty() {
                            self.unbound(name, loc, Ns::Type, false)
                        } else {
                            self.ambiguous(name, &c, loc)
                        }
                    });
                    let e = match e {
                        Ok(e) => e,
                        Err(error) => {
                            errors.push(error);
                            continue;
                        }
                    };
                    parents.push((e.global.clone(), self.all_children(&e)));
                    let mut with_subs = e.clone();
                    with_subs.subs = match subs {
                        Subs::None => Vec::new(),
                        Subs::All => {
                            let all = self.children_in_scope(&e);
                            if all.is_empty() {
                                warnings.push((
                                    loc,
                                    format!(
                                        "The export item ‘{}(..)’ suggests that ‘{}’ has (in-scope) constructors or class methods, but it has none",
                                        e.occ(),
                                        e.occ()
                                    ),
                                    Warning::DodgyExports,
                                ));
                            }
                            all
                        }
                        Subs::AllPlus(extra) => {
                            let mut all = self.children_in_scope(&e);
                            warn_repeated_children(&all, extra, loc, warnings);
                            self.export_named_children(&e, extra, loc, &mut all, &mut errors);
                            all
                        }
                        Subs::Some(names) => {
                            warn_repeated_children(&[], names, loc, warnings);
                            let mut some = Vec::new();
                            self.export_named_children(&e, names, loc, &mut some, &mut errors);
                            some
                        }
                    };
                    if track_imports {
                        export_refs.push((with_subs.global.clone(), with_subs.kind.is_value(), name.qual.clone()));
                        for sub in &with_subs.subs {
                            let qual = name.qual.clone().or_else(|| {
                                self.import_qual_for_global(&sub.global, sub.occ(), sub.kind.is_value())
                            });
                            export_refs.push((sub.global.clone(), sub.kind.is_value(), qual));
                        }
                    }
                    push_export(&mut out, &mut errors, warnings, with_subs, item, loc);
                }
                IEItem::Module(m) => {
                    if *m != self.module && *m != self.real_module && !imports.iter().any(|import| {
                        import.alias.as_deref().unwrap_or(&import.module) == m
                    }) {
                        errors.push(RnError {
                            loc,
                            msg: format!("The export ‘module {m}’ does not name an imported module\nImport the module or use the alias in its import declaration."),
                        });
                        continue;
                    }
                    if self.warn_duplicate_exports && !exported_modules.insert(m) {
                        warnings.push((loc, format!("Module ‘{m}’ is exported more than once"), Warning::DuplicateExports));
                    }
                    if *m == self.module || *m == self.real_module {
                        for e in &self.own {
                            push_export(&mut out, &mut errors, warnings, e.clone(), item, loc);
                        }
                    }
                    {
                        let mut reexported: Vec<(GName, bool)> = Vec::new();
                        // `module M` exports the entities in scope both unqualified and as `M.x`
                        // (the module's own name too, when an import has it as its alias).
                        for (map, unqual) in [(&self.qvals, &self.vals), (&self.qtypes, &self.types)] {
                            for ((q, _occ), list) in map {
                                if q == m {
                                    for e in list {
                                        let unqualified = unqual
                                            .get(e.occ())
                                            .is_some_and(|l| l.iter().any(|x| x.global == e.global));
                                        if !unqualified {
                                            continue;
                                        }
                                        if track_imports {
                                            reexported.push((e.global.clone(), e.kind.is_value()));
                                            for sub in &e.subs {
                                                reexported.push((sub.global.clone(), sub.kind.is_value()));
                                            }
                                        }
                                        // A type and a constructor can share a global name; they
                                        // are different entities.
                                        push_export(&mut out, &mut errors, warnings, e.clone(), item, loc);
                                    }
                                }
                            }
                        }
                        if track_imports {
                            module_reexports.push((m.clone(), reexported));
                        }
                    }
                }
            }
        }
        if !errors.is_empty() {
            errors.sort_by(|a, b| (a.loc, &a.msg).cmp(&(b.loc, &b.msg)));
            return Err(RnErrors(errors));
        }
        if let Some(u) = &mut self.unused {
            for (g, is_val, qual) in export_refs {
                u.record_import_only_ref(&g, is_val, qual.as_deref());
            }
            for (m, reexported) in module_reexports {
                u.record_module_reexport(&m, &reexported);
            }
        }
        let alone: Vec<Entity> = out.clone();
        for e in alone.iter().filter(|e| !e.kind.is_value()) {
            if !parents.iter().any(|(p, _)| *p == e.global) {
                parents.push((e.global.clone(), self.all_children(e)));
            }
        }
        for (parent, children) in &parents {
            for v in &alone {
                if children.iter().any(|c| c.global == v.global && c.kind.is_value() == v.kind.is_value()) {
                    if let Some(t) = out.iter_mut().find(|t| t.global == *parent && !t.kind.is_value()) {
                        if !t.subs.iter().any(|c| c.global == v.global && c.kind.is_value() == v.kind.is_value()) {
                            t.subs.push(v.clone());
                        }
                    }
                }
            }
        }
        Ok(out)
    }
}

/// A binding group can give a name one signature of each kind.
fn check_group_signatures(decls: &[Decl]) -> RR<()> {
    let mut seen = HashMap::default();
    for decl in decls {
        let (kind, names, loc): (&str, &[String], &Loc) = match decl {
            Decl::Sig { names, loc, .. } => ("type signature", names, loc),
            Decl::DefaultSig { names, loc, .. } => ("default signature", names, loc),
            Decl::Fixity { ops, loc, .. } => ("fixity declaration", ops, loc),
            Decl::KindSig { name, loc, .. } => ("standalone kind signature", std::slice::from_ref(name), loc),
            Decl::RoleAnnotation { name, loc, .. } => ("role annotation", std::slice::from_ref(&name.name), loc),
            Decl::PatSynSig { names, loc, .. } => ("pattern synonym signature", names, loc),
            _ => continue,
        };
        for name in names {
            if let Some(first) = seen.insert((kind, name), loc) {
                return Err(RnError {
                    loc: *loc,
                    msg: format!("Duplicate {kind}s for ‘{name}’\nThe first declaration is at line {}, column {}.", first.line, first.col),
                });
            }
        }
    }
    Ok(())
}

fn check_record_fields<T>(fields: &[(QName, Option<T>)], loc: Loc) -> RR<()> {
    let mut seen = HashSet::default();
    for (field, _) in fields {
        if !seen.insert(field.name.as_str()) {
            return Err(RnError { loc, msg: format!("Field ‘{}’ is specified more than once in this record", field.name) });
        }
    }
    Ok(())
}

fn check_type_variables(ty: &Type, bound: &[String], hint: &str) -> RR<()> {
    if let Some((name, loc)) = ty.first_unbound_variable(|name, _| bound.iter().any(|v| v == name)) {
        return Err(RnError { loc, msg: format!("Not in scope: type variable ‘{name}’\n{hint}") });
    }
    Ok(())
}

fn check_declaration_wildcards(ty: &Type, context: &str) -> RR<()> {
    if let Some((_, loc)) = ty.first_wildcard(false) {
        return Err(RnError { loc, msg: format!("Wildcard ‘_’ is not allowed in {context}") });
    }
    Ok(())
}

fn check_constructor_binders(constructor: &ConDecl, datatype_scope: &[String]) -> RR<()> {
    let gadt = constructor.gadt_result.is_some();
    let hint = if gadt {
        format!("Bind it in the ‘forall’ for constructor ‘{}’.", constructor.name)
    } else {
        format!("Bind it in the datatype header or in the ‘forall’ for constructor ‘{}’.", constructor.name)
    };
    let check = |ty: &Type, bound: &[String]| {
        check_declaration_wildcards(ty, "a constructor declaration")?;
        if !gadt || constructor.gadt_forall {
            check_type_variables(ty, bound, &hint)?;
        }
        Ok(())
    };
    let mut bound = if gadt { Vec::new() } else { datatype_scope.to_vec() };
    for binder in &constructor.exist {
        if let Some(kind) = &binder.kind {
            check(kind, &bound)?;
        }
        bound.push(binder.name.clone());
    }
    for constraint in &constructor.context {
        check(constraint, &bound)?;
    }
    match &constructor.fields {
        ConFields::Positional(fields) => {
            for field in fields {
                check(&field.ty, &bound)?;
            }
        }
        ConFields::Record(groups) => {
            for (_, field) in groups {
                check(&field.ty, &bound)?;
            }
        }
    }
    if let Some(result) = &constructor.gadt_result {
        check(result, &bound)?;
    }
    Ok(())
}

fn check_type_binders(binders: &[TyVarBind], loc: Loc) -> RR<()> {
    let mut names = HashSet::default();
    for binder in binders {
        if !names.insert(binder.name.as_str()) {
            return Err(RnError { loc, msg: format!("Type variable ‘{}’ is bound more than once", binder.name) });
        }
    }
    Ok(())
}

fn check_newtype(decl: &DataDecl) -> RR<()> {
    let [con] = decl.cons.as_slice() else {
        return Err(RnError {
            loc: decl.loc,
            msg: format!("Newtype ‘{}’ must have exactly one constructor, but has {}", decl.name, decl.cons.len()),
        });
    };
    let (count, strict) = match &con.fields {
        ConFields::Positional(fields) => (fields.len(), fields.iter().any(|field| field.strict)),
        ConFields::Record(groups) => (
            groups.iter().map(|(names, _)| names.len()).sum(),
            groups.iter().any(|(_, field)| field.strict),
        ),
    };
    if count != 1 {
        return Err(RnError {
            loc: con.loc,
            msg: format!("Newtype constructor ‘{}’ must have exactly one field, but has {count}", con.name),
        });
    }
    if strict {
        return Err(RnError {
            loc: con.loc,
            msg: format!("Newtype constructor ‘{}’ cannot have a strictness annotation on its field", con.name),
        });
    }
    Ok(())
}

/// GHC's rules for the equations of one function: a variable binding takes exactly one
/// equation, and all equations must have the same number of arguments.
fn check_arities(name: &str, clauses: &[Clause], loc: Loc) -> RR<()> {
    if clauses.len() > 1 && clauses[0].value_arity() == 0 {
        return Err(RnError {
            loc: clauses[1].loc,
            msg: format!("Conflicting definitions for ‘{name}’"),
        });
    }
    if let Some(first) = clauses.first() {
        let n = first.value_arity();
        if let Some(bad) = clauses.iter().find(|c| c.value_arity() != n) {
            let unit = if n == 1 { "argument" } else { "arguments" };
            return Err(RnError {
                loc: bad.loc,
                msg: format!(
                    "Equations for ‘{name}’ have different numbers of arguments\nThe equation on line {} takes {n} {unit}. This equation takes {}.",
                    first.loc.line, bad.value_arity()
                ),
            });
        }
    }
    let _ = loc;
    Ok(())
}

/// DuplicateRecordFields / NoFieldSelectors: give record fields an internal name per type
/// (`f%T`) when either several datatypes declare `f` under `DuplicateRecordFields` or
/// `NoFieldSelectors` is active (so the field does not collide with top-level value bindings
/// of the same name while duplicate fields across types without `DuplicateRecordFields` still
/// collide). Programs still refer to the field by label `f` (see `field_label`).
fn name_record_fields(decls: &mut [Decl], duplicate_record_fields: bool, no_field_selectors: bool) {
    fn record_fields(dd: &DataDecl) -> HashSet<String> {
        dd.cons
            .iter()
            .flat_map(|c| match &c.fields {
                ConFields::Record(groups) => groups.iter().flat_map(|(ns, _)| ns.iter().cloned()).collect::<Vec<_>>(),
                ConFields::Positional(_) => Vec::new(),
            })
            .collect()
    }
    fn count(decls: &[Decl], out: &mut HashMap<String, usize>) {
        for d in decls {
            match d {
                Decl::Data(dd) => {
                    for f in record_fields(dd) {
                        *out.entry(f).or_default() += 1;
                    }
                }
                Decl::Many(ds) => count(ds, out),
                _ => {}
            }
        }
    }
    fn rename(
        decls: &mut [Decl],
        dup: &HashMap<String, usize>,
        duplicate_record_fields: bool,
        no_field_selectors: bool,
    ) {
        for d in decls {
            match d {
                Decl::Data(dd) => {
                    let ty = dd.name.clone();
                    for c in &mut dd.cons {
                        if let ConFields::Record(groups) = &mut c.fields {
                            for (ns, _) in groups.iter_mut() {
                                for n in ns.iter_mut() {
                                    let k = dup.get(n.as_str()).copied().unwrap_or(0);
                                    let mangle = (duplicate_record_fields && k > 1)
                                        || (no_field_selectors && k == 1);
                                    if mangle && !n.contains('%') {
                                        *n = format!("{n}%{ty}");
                                    }
                                }
                            }
                        }
                    }
                }
                Decl::Many(ds) => rename(ds, dup, duplicate_record_fields, no_field_selectors),
                _ => {}
            }
        }
    }
    let mut counts = HashMap::default();
    count(decls, &mut counts);
    if no_field_selectors || counts.values().any(|&n| n > 1) {
        rename(decls, &counts, duplicate_record_fields, no_field_selectors);
    }
}

/// The qualifier the renamer gives a variable a quotation uses but does not have in scope.
pub(crate) const UNBOUND_IN_QUOTE: &str = "%unbound";
pub(crate) const LOCAL_IN_QUOTE: &str = "%quote";

/// A named expression hole survives renaming so the type checker can report its expected type.
pub(crate) const EXPR_HOLE: &str = "%hole";
/// Pseudo-module for a scoped type variable referenced in term position (`RequiredTypeArguments`).
pub(crate) const SCOPED_TYVAR: &str = "%TyVar";
/// Pseudo-module prefix for a type constructor referenced in term position (`RequiredTypeArguments`).
pub(crate) const TYPE_CON_REF: &str = "%TyCon:";

/// Collects the type variables brought into scope by an outer invisible `forall` signature.
fn collect_sig_scoped_tyvars(ty: &Type, out: &mut Vec<String>) {
    if let Type::Forall { binders, parenthesized: false, visible: false, .. } = ty {
        for b in binders {
            if !b.name.starts_with('_') {
                out.push(b.name.clone());
            }
            if let Some(k) = &b.kind {
                k.extend_variable_scope(out);
            }
        }
    }
}

/// Builds a top-level entity.
fn entity(kind: EntKind, module: &str, name: &str, subs: Vec<Entity>, fields: Vec<String>) -> Entity {
    Entity {
        kind,
        global: GName::new(module, name),
        subs,
        fields,
    }
}

fn add_type(seen: &mut HashSet<String>, name: &str, loc: Loc) -> RR<()> {
    if !seen.insert(name.to_string()) {
        return Err(RnError {
            loc,
            msg: format!("Multiple declarations of ‘{name}’"),
        });
    }
    Ok(())
}

fn item_name(item: &IEItem) -> String {
    match item {
        IEItem::Var(q) | IEItem::Pattern(q) => q.name.clone(),
        IEItem::Thing { name, .. } => name.name.clone(),
        IEItem::Module(m) => m.clone(),
    }
}

pub fn display_qname(q: &QName) -> String {
    match &q.qual {
        Some(m) => format!("{m}.{}", q.name),
        None => q.name.clone(),
    }
}

/// Variables bound by a pattern, with their locations.
pub fn pat_vars(p: &Pat) -> Vec<(String, Loc)> {
    let mut out = Vec::new();
    collect_pat_vars(p, &mut out);
    out
}

fn collect_pat_vars(p: &Pat, out: &mut Vec<(String, Loc)>) {
    match p {
        Pat::Var(v, l) => out.push((v.clone(), *l)),
        Pat::Wild(_) | Pat::Lit(..) | Pat::NegLit(..) | Pat::Splice(..) | Pat::View(..) | Pat::TyArg(..) | Pat::EmbType(..) => {
            if let Pat::View(_, inner, _) = p {
                collect_pat_vars(inner, out);
            }
        }
        Pat::Con(_, args, _) => args.iter().for_each(|a| collect_pat_vars(a, out)),
        Pat::Rec { fields, loc, .. } => {
            for (f, sub) in fields {
                match sub {
                    Some(s) => collect_pat_vars(s, out),
                    None => out.push((f.name.clone(), *loc)),
                }
            }
        }
        Pat::Tuple(ps, _) | Pat::List(ps, _) | Pat::Or(ps, _) => ps.iter().for_each(|a| collect_pat_vars(a, out)),
        Pat::As(v, inner, l) => {
            out.push((v.clone(), *l));
            collect_pat_vars(inner, out);
        }
        Pat::Lazy(inner, _) | Pat::Bang(inner, _) | Pat::Sig(inner, _, _) | Pat::PatSyn(_, inner, _, _) => {
            collect_pat_vars(inner, out)
        }
        Pat::OpChain(items, _) => {
            for it in items {
                if let PatOpItem::Operand(p) = it {
                    collect_pat_vars(p, out);
                }
            }
        }
    }
}

/// True when a pattern argument to a pattern synonym imposes no additional refutability
/// (variables, wildcards, lazy patterns, type args, or wrappers around them).
fn is_syntactically_irrefutable(p: &Pat) -> bool {
    match p {
        Pat::Wild(_) | Pat::Var(..) | Pat::Lazy(..) | Pat::TyArg(..) | Pat::EmbType(..) => true,
        Pat::As(_, inner, _)
        | Pat::Bang(inner, _)
        | Pat::Sig(inner, _, _)
        | Pat::PatSyn(_, inner, _, _) => is_syntactically_irrefutable(inner),
        _ => false,
    }
}

fn decl_loc(d: &Decl) -> Loc {
    match d {
        Decl::PatSyn { loc, .. } | Decl::PatSynSig { loc, .. } | Decl::IPBind { loc, .. } | Decl::DefaultSig { loc, .. } => *loc,
        Decl::Splice(_, loc) => *loc,
        Decl::Many(ds) => ds.first().map(decl_loc).unwrap_or_default(),
        Decl::Sig { loc, .. }
        | Decl::Fixity { loc, .. }
        | Decl::Fun { loc, .. }
        | Decl::PatBind { loc, .. }
        | Decl::MultBind { loc, .. }
        | Decl::TypeSyn { loc, .. }
        | Decl::Default { loc, .. }
        | Decl::Foreign { loc, .. }
        | Decl::KindSig { loc, .. }
        | Decl::RoleAnnotation { loc, .. }
        | Decl::Complete { loc, .. }
        | Decl::TypeFamily { loc, .. }
        | Decl::TypeInstance { loc, .. } => *loc,
        Decl::Data(dd) => dd.loc,
        Decl::Class(cd) => cd.loc,
        Decl::Instance(id) => id.loc,
        Decl::Deriving(sd) => sd.loc,
    }
}

/// The class name at the head of an instance type, if it is a constructor application.
fn instance_class(head: &Type) -> Option<QName> {
    let mut t = head;
    loop {
        match t {
            Type::App(f, _) => t = f,
            Type::Con(q, _) => return Some(q.clone()),
            _ => return None,
        }
    }
}

/// The global name of a pattern synonym's builder function.
/// The type of a pattern synonym's builder: `forall vs. req => forall ws. prov => t` becomes
/// `forall vs ws. (req, prov) => t`, dropping empty contexts.
fn merge_contexts(t: &Type) -> Type {
    let mut binds: Vec<TyVarBind> = Vec::new();
    let mut ctx: Vec<Type> = Vec::new();
    let mut cur = t;
    loop {
        match cur {
            Type::Forall { binders: bs, body, .. } => {
                binds.extend(bs.iter().cloned());
                cur = body;
            }
            Type::Qual(cs, body) => {
                ctx.extend(cs.iter().cloned());
                cur = body;
            }
            _ => break,
        }
    }
    ctx.retain(|c| !matches!(c, Type::Con(q, _) if q.name == "()") && !matches!(c, Type::Tuple(v, _) if v.is_empty()));
    let body = if ctx.is_empty() { cur.clone() } else { Type::Qual(ctx, Box::new(cur.clone())) };
    if binds.is_empty() {
        body
    } else {
        Type::Forall { binders: binds, body: Box::new(body), parenthesized: false, visible: false }
    }
}

/// Adds an entity to the ones a name has in scope. The same entity imported again (through
/// another module) brings the children that import has: a type exported abstractly by one module
/// and with its constructors by another has them in scope.
fn merge_entity(list: &mut Vec<Entity>, e: Entity) {
    match list.iter_mut().find(|x| x.global == e.global) {
        Some(x) => {
            for s in e.subs {
                if !x.subs.iter().any(|y| y.global == s.global && y.kind.is_value() == s.kind.is_value()) {
                    x.subs.push(s);
                }
            }
        }
        None => list.push(e),
    }
}

pub fn builder_name(synonym: &str) -> String {
    format!("$b{synonym}")
}

/// The functions that build a pattern synonym's values (before renaming).
fn builder_decls(name: &str, args: &[String], pat: &Pat, dir: &PatSynDir, loc: Loc) -> RR<Vec<Decl>> {
    let fname = builder_name(name);
    match dir {
        PatSynDir::Unidirectional => Ok(Vec::new()),
        PatSynDir::Implicit => {
            let body = pat_to_expr(pat).ok_or_else(|| RnError {
                loc,
                msg: format!("The right-hand side of the implicitly bidirectional pattern synonym ‘{name}’ is not invertible"),
            })?;
            let clause = Clause {
                pats: args.iter().map(|a| Pat::Var(a.clone(), loc)).collect(),
                rhs: Rhs { body: Body::Plain(body), wheres: Vec::new() },
                loc,
                end: loc,
            };
            Ok(vec![Decl::Fun { name: fname, clauses: vec![clause], loc }])
        }
        PatSynDir::Explicit(decls) => {
            let mut funs = Vec::new();
            for d in decls {
                match d {
                    Decl::PatBind { pat: Pat::Con(_, pats, _), rhs, loc } => funs.push(Decl::Fun {
                        name: fname.clone(),
                        clauses: vec![Clause { pats: pats.clone(), rhs: rhs.clone(), loc: *loc, end: *loc }],
                        loc: *loc,
                    }),
                    // An infix builder `x :<| xs = ..`: the operands are its arguments.
                    Decl::PatBind { pat: Pat::OpChain(items, _), rhs, loc }
                        if items.len() == 3 && matches!(&items[1], PatOpItem::Op(q, _) if q.name == *name) =>
                    {
                        let pats: Vec<Pat> = [&items[0], &items[2]]
                            .iter()
                            .filter_map(|it| match it {
                                PatOpItem::Operand(p) => Some(p.clone()),
                                _ => None,
                            })
                            .collect();
                        funs.push(Decl::Fun {
                            name: fname.clone(),
                            clauses: vec![Clause { pats, rhs: rhs.clone(), loc: *loc, end: *loc }],
                            loc: *loc,
                        })
                    }
                    other => {
                        return Err(RnError {
                            loc: decl_loc(other),
                            msg: "The builder of a pattern synonym must define it by its constructor syntax".into(),
                        })
                    }
                }
            }
            Ok(crate::syntax::parser::group_binds(funs))
        }
    }
}

/// The expression that builds the value a pattern describes, if the pattern is invertible.
fn pat_to_expr(p: &Pat) -> Option<Expr> {
    Some(match p {
        Pat::Var(v, loc) => Expr::Var(QName::unqual(v.clone()), *loc),
        Pat::Lit(l, loc) => Expr::Lit(l.clone(), *loc),
        Pat::NegLit(l, loc) => Expr::App(
            Box::new(Expr::Var(QName { qual: Some("%Base".into()), name: "negate".into() }, *loc)),
            Box::new(Expr::Lit(l.clone(), *loc)),
        ),
        Pat::Con(q, args, loc) => {
            let mut e = Expr::Con(q.clone(), *loc);
            for a in args {
                match a {
                    Pat::TyArg(t, tloc) => e = Expr::TyApp(Box::new(e), t.clone(), *tloc),
                    _ => e = Expr::App(Box::new(e), Box::new(pat_to_expr(a)?)),
                }
            }
            e
        }
        Pat::Tuple(ps, loc) => Expr::Tuple(ps.iter().map(|x| pat_to_expr(x).map(Some)).collect::<Option<_>>()?, *loc),
        Pat::List(ps, loc) => Expr::List(ps.iter().map(pat_to_expr).collect::<Option<_>>()?, *loc),
        Pat::Sig(q, t, loc) => Expr::Sig(Box::new(pat_to_expr(q)?), t.clone(), *loc),
        Pat::Bang(q, _) | Pat::Lazy(q, _) => pat_to_expr(q)?,
        Pat::Splice(e, loc) => Expr::Splice(false, Box::new(e.as_ref().clone()), *loc),
        Pat::OpChain(items, loc) => Expr::OpChain(
            items
                .iter()
                .map(|it| match it {
                    PatOpItem::Operand(x) => pat_to_expr(x).map(OpItem::Operand),
                    PatOpItem::Op(q, l) => Some(OpItem::Op(q.clone(), *l)),
                })
                .collect::<Option<_>>()?,
            *loc,
        ),
        // A record pattern is a record construction (a pun stays a pun).
        Pat::Rec { con, fields, dotdot, loc } => Expr::RecCon {
            con: con.clone(),
            fields: fields
                .iter()
                .map(|(f, p)| match p {
                    Some(p) => pat_to_expr(p).map(|e| (f.clone(), Some(e))),
                    None => Some((f.clone(), None)),
                })
                .collect::<Option<_>>()?,
            dotdot: *dotdot,
            loc: *loc,
        },
        Pat::Wild(_) | Pat::As(..) | Pat::View(..) | Pat::Or(..) | Pat::TyArg(..) | Pat::EmbType(..) => return None,
        Pat::PatSyn(_, inner, _, _) => pat_to_expr(inner)?,
    })
}

/// A pattern matching what both `arg` (a pattern synonym's argument) and `q` match: `x@q` for a
/// variable, `q` for a wildcard; an as-pattern, bang or signature stays around the rest (a lazy
/// pattern does not: `q` must still be matched).
/// Any other argument pattern `p` is matched beside `q` through a view pattern:
/// `(\v -> (v, v)) -> (p, q)`.
fn conjoin(arg: &Pat, q: Pat, loc: Loc) -> Pat {
    match arg {
        Pat::Var(x, _) => Pat::As(x.clone(), Box::new(q), loc),
        Pat::Wild(_) => q,
        Pat::As(x, inner, _) => Pat::As(x.clone(), Box::new(conjoin(inner, q, loc)), loc),
        Pat::Bang(inner, l) => Pat::Bang(Box::new(conjoin(inner, q, loc)), *l),
        Pat::Sig(inner, t, l) => Pat::Sig(Box::new(conjoin(inner, q, loc)), t.clone(), *l),
        Pat::PatSyn(c, inner, irref, l) => Pat::PatSyn(c.clone(), Box::new(conjoin(inner, q, loc)), *irref, *l),
        _ => {
            let v = "patsyn%dup".to_string();
            let var = || Expr::Var(QName::unqual(v.clone()), loc);
            let dup = Expr::Lam(vec![Pat::Var(v.clone(), loc)], Box::new(Expr::Tuple(vec![Some(var()), Some(var())], loc)), loc);
            // The synonym's own pattern first, as GHC matches it before the argument's.
            Pat::View(Box::new(dup), Box::new(Pat::Tuple(vec![q, arg.clone()], loc)), loc)
        }
    }
}

/// Substitutes the argument patterns of a pattern synonym use for its parameters.
fn subst_pat(p: &Pat, params: &[String], args: &[Pat]) -> Pat {
    let s = |q: &Pat| subst_pat(q, params, args);
    match p {
        Pat::Var(v, loc) => match params.iter().position(|x| x == v) {
            Some(i) => args[i].clone(),
            None => Pat::Var(v.clone(), *loc),
        },
        Pat::Wild(_) | Pat::Lit(..) | Pat::NegLit(..) | Pat::OpChain(..) | Pat::Splice(..) | Pat::TyArg(..) | Pat::EmbType(..) => p.clone(),
        Pat::Con(q, ps, loc) => Pat::Con(q.clone(), ps.iter().map(s).collect(), *loc),
        Pat::Rec { con, fields, dotdot, loc } => Pat::Rec {
            con: con.clone(),
            fields: fields.iter().map(|(n, fp)| (n.clone(), fp.as_ref().map(s))).collect(),
            dotdot: *dotdot,
            loc: *loc,
        },
        Pat::Tuple(ps, loc) => Pat::Tuple(ps.iter().map(s).collect(), *loc),
        Pat::List(ps, loc) => Pat::List(ps.iter().map(s).collect(), *loc),
        Pat::Or(ps, loc) => Pat::Or(ps.iter().map(s).collect(), *loc),
        // A parameter bound by an as-pattern (`p@C{..}`): the argument pattern matches the
        // whole value too (ghc-lib-parser's `mi_mod_info@IfaceModInfo{..}`).
        Pat::As(v, q, loc) => match params.iter().position(|x| x == v) {
            Some(i) => conjoin(&args[i], s(q), *loc),
            None => Pat::As(v.clone(), Box::new(s(q)), *loc),
        },
        Pat::Lazy(q, loc) => Pat::Lazy(Box::new(s(q)), *loc),
        Pat::Bang(q, loc) => Pat::Bang(Box::new(s(q)), *loc),
        Pat::Sig(q, t, loc) => Pat::Sig(Box::new(s(q)), t.clone(), *loc),
        Pat::View(e, q, loc) => Pat::View(e.clone(), Box::new(s(q)), *loc),
        Pat::PatSyn(c, q, irref, loc) => Pat::PatSyn(c.clone(), Box::new(s(q)), *irref, *loc),
    }
}

/// The package a module belongs to, for Template Haskell names: the vendored GHC packages by
/// their module prefixes, `main` for the module being compiled and others.
fn package_of_module(module: &str, current: &str) -> String {
    const PRIM: &[&str] = &["GHC.Types", "GHC.Classes", "GHC.CString", "GHC.Prim", "GHC.Tuple", "GHC.Magic", "GHC.PrimopWrappers"];
    if module == current {
        return "main".into();
    }
    if module.starts_with("GHC.Internal.") {
        "ghc-internal".into()
    } else if PRIM.iter().any(|p| module == *p || module.starts_with(&format!("{p}."))) {
        "ghc-prim".into()
    } else if module.starts_with("GHC.Num.") {
        "ghc-bignum".into()
    } else {
        "base".into()
    }
}

/// The argument types of a pattern synonym's signature that mention no type variable.
fn closed_arg_types(sig: &Type) -> Vec<Option<Type>> {
    let mut t = sig;
    loop {
        match t {
            Type::Forall { body, .. } => t = body,
            Type::Qual(_, b) => t = b,
            _ => break,
        }
    }
    fn has_free_var<'a>(t: &'a Type, bound: &mut Vec<&'a str>) -> bool {
        match t {
            Type::Var(v, _) => !bound.contains(&v.as_str()),
            Type::Con(..) | Type::Lit(..) => false,
            Type::App(f, a) | Type::Fun(f, a) | Type::Sig(f, a) => {
                has_free_var(f, bound) || has_free_var(a, bound)
            }
            Type::MultFun(m, f, a) => {
                has_free_var(m, bound) || has_free_var(f, bound) || has_free_var(a, bound)
            }
            Type::List(e, _) => has_free_var(e, bound),
            Type::Tuple(ts, _) => ts.iter().any(|x| has_free_var(x, bound)),
            Type::Forall { binders, body, .. } => {
                let saved = bound.len();
                let mut free = false;
                for b in binders {
                    if let Some(k) = &b.kind {
                        if has_free_var(k, bound) {
                            free = true;
                            break;
                        }
                    }
                    bound.push(b.name.as_str());
                }
                if !free {
                    free = has_free_var(body, bound);
                }
                bound.truncate(saved);
                free
            }
            Type::Qual(ctx, b) => {
                ctx.iter().any(|c| has_free_var(c, bound)) || has_free_var(b, bound)
            }
            Type::OpChain(items, _) => items.iter().any(|i| match i {
                TypeOpItem::Operand(x) => has_free_var(x, bound),
                TypeOpItem::Op(..) => false,
            }),
            Type::Wild(_) | Type::Splice(..) => true,
        }
    }
    let mut out = Vec::new();
    let mut bound = Vec::new();
    while let Type::Fun(a, r) | Type::MultFun(_, a, r) = t {
        bound.clear();
        out.push(if has_free_var(a, &mut bound) { None } else { Some((**a).clone()) });
        t = r;
    }
    out
}

/// Collects the type variables explicitly quantified by a pattern synonym signature's leading
/// universal/existential `forall` binders.
fn patsyn_sig_tyvars(sig: &Type) -> Vec<String> {
    let mut vars = Vec::new();
    let mut t = sig;
    loop {
        match t {
            Type::Forall { binders, body, .. } => {
                for b in binders {
                    if !vars.contains(&b.name) {
                        vars.push(b.name.clone());
                    }
                }
                t = body;
            }
            Type::Qual(_, b) => t = b,
            _ => break,
        }
    }
    vars
}

fn wild_tyvars_in_type(t: &mut Type, vars: &[String], bound: &mut Vec<String>) {
    match t {
        Type::Var(v, loc) => {
            if !bound.contains(v) && vars.contains(v) {
                *t = Type::Wild(*loc);
            }
        }
        Type::Con(..) | Type::Lit(..) | Type::Wild(_) => {}
        Type::App(f, a) | Type::Fun(f, a) | Type::Sig(f, a) => {
            wild_tyvars_in_type(f, vars, bound);
            wild_tyvars_in_type(a, vars, bound);
        }
        Type::MultFun(m, f, a) => {
            wild_tyvars_in_type(m, vars, bound);
            wild_tyvars_in_type(f, vars, bound);
            wild_tyvars_in_type(a, vars, bound);
        }
        Type::List(e, _) => wild_tyvars_in_type(e, vars, bound),
        Type::Tuple(ts, _) => ts.iter_mut().for_each(|x| wild_tyvars_in_type(x, vars, bound)),
        Type::Forall { binders, body, .. } => {
            let saved = bound.len();
            for b in binders {
                if let Some(k) = &mut b.kind {
                    wild_tyvars_in_type(k, vars, bound);
                }
                bound.push(b.name.clone());
            }
            wild_tyvars_in_type(body, vars, bound);
            bound.truncate(saved);
        }
        Type::Qual(ctx, b) => {
            ctx.iter_mut().for_each(|c| wild_tyvars_in_type(c, vars, bound));
            wild_tyvars_in_type(b, vars, bound);
        }
        Type::OpChain(items, _) => {
            for i in items {
                if let TypeOpItem::Operand(x) = i {
                    wild_tyvars_in_type(x, vars, bound);
                }
            }
        }
        Type::Splice(e, _) => wild_tyvars_in_expr(e, vars),
    }
}

fn wild_tyvars_in_expr(e: &mut Expr, vars: &[String]) {
    match e {
        Expr::App(f, a) | Expr::ViewPat(f, a, _) => {
            wild_tyvars_in_expr(f, vars);
            wild_tyvars_in_expr(a, vars);
        }
        Expr::OrPat(alts, _) => {
            for a in alts {
                wild_tyvars_in_expr(a, vars);
            }
        }
        Expr::TyApp(f, t, _) | Expr::Sig(f, t, _) => {
            wild_tyvars_in_expr(f, vars);
            wild_tyvars_in_type(t, vars, &mut Vec::new());
        }
        Expr::Lam(ps, body, _) => {
            ps.iter_mut().for_each(|p| wild_tyvars_in_pat(p, vars));
            wild_tyvars_in_expr(body, vars);
        }
        Expr::Case(s, alts, _) => {
            wild_tyvars_in_expr(s, vars);
            for a in alts {
                wild_tyvars_in_pat(&mut a.pat, vars);
                match &mut a.rhs.body {
                    Body::Plain(x) => wild_tyvars_in_expr(x, vars),
                    Body::Guarded(gs) => {
                        for (stmts, x) in gs {
                            wild_tyvars_in_stmts(stmts, vars);
                            wild_tyvars_in_expr(x, vars);
                        }
                    }
                }
            }
        }
        Expr::LamCase(alts, _) => {
            for a in alts {
                wild_tyvars_in_pat(&mut a.pat, vars);
                match &mut a.rhs.body {
                    Body::Plain(x) => wild_tyvars_in_expr(x, vars),
                    Body::Guarded(gs) => {
                        for (stmts, x) in gs {
                            wild_tyvars_in_stmts(stmts, vars);
                            wild_tyvars_in_expr(x, vars);
                        }
                    }
                }
            }
        }
        Expr::If(c, t, f, _) => {
            wild_tyvars_in_expr(c, vars);
            wild_tyvars_in_expr(t, vars);
            wild_tyvars_in_expr(f, vars);
        }
        Expr::MultiIf(gs, _) => {
            for (stmts, x) in gs {
                wild_tyvars_in_stmts(stmts, vars);
                wild_tyvars_in_expr(x, vars);
            }
        }
        Expr::Do(stmts, _) | Expr::QDo(_, stmts, _) => wild_tyvars_in_stmts(stmts, vars),
        Expr::Tuple(xs, _) => xs.iter_mut().flatten().for_each(|x| wild_tyvars_in_expr(x, vars)),
        Expr::List(xs, _) => xs.iter_mut().for_each(|x| wild_tyvars_in_expr(x, vars)),
        Expr::ArithSeq { from, then, to, .. } => {
            wild_tyvars_in_expr(from, vars);
            if let Some(x) = then { wild_tyvars_in_expr(x, vars); }
            if let Some(x) = to { wild_tyvars_in_expr(x, vars); }
        }
        Expr::ListComp(body, branches, _) => {
            wild_tyvars_in_expr(body, vars);
            branches.iter_mut().for_each(|ss| wild_tyvars_in_stmts(ss, vars));
        }
        Expr::LeftSection(x, _, _) | Expr::RightSection(_, x, _) => wild_tyvars_in_expr(x, vars),
        Expr::RecCon { fields, .. } => {
            for (_, v) in fields {
                if let Some(x) = v { wild_tyvars_in_expr(x, vars); }
            }
        }
        Expr::RecUpd(r, fields, _) => {
            wild_tyvars_in_expr(r, vars);
            for (_, v) in fields {
                if let Some(x) = v { wild_tyvars_in_expr(x, vars); }
            }
        }
        Expr::Let(_, body, _) => wild_tyvars_in_expr(body, vars),
        _ => {}
    }
}

fn wild_tyvars_in_stmts(stmts: &mut [Stmt], vars: &[String]) {
    for s in stmts {
        match s {
            Stmt::Bind { pat, expr, .. } => {
                wild_tyvars_in_pat(pat, vars);
                wild_tyvars_in_expr(expr, vars);
            }
            Stmt::Expr { expr, .. } => wild_tyvars_in_expr(expr, vars),
            Stmt::Let { .. } => {}
        }
    }
}

fn wild_tyvars_in_pat(p: &mut Pat, vars: &[String]) {
    match p {
        Pat::Con(_, ps, _) | Pat::Tuple(ps, _) | Pat::List(ps, _) | Pat::Or(ps, _) => {
            ps.iter_mut().for_each(|x| wild_tyvars_in_pat(x, vars));
        }
        Pat::Rec { fields, .. } => {
            for (_, fp) in fields {
                if let Some(x) = fp { wild_tyvars_in_pat(x, vars); }
            }
        }
        Pat::As(_, x, _) | Pat::Lazy(x, _) | Pat::Bang(x, _) | Pat::PatSyn(_, x, _, _) => wild_tyvars_in_pat(x, vars),
        Pat::Sig(x, t, _) => {
            wild_tyvars_in_pat(x, vars);
            wild_tyvars_in_type(t, vars, &mut Vec::new());
        }
        Pat::TyArg(t, _) => wild_tyvars_in_type(t, vars, &mut Vec::new()),
        Pat::View(e, x, _) => {
            wild_tyvars_in_expr(e, vars);
            wild_tyvars_in_pat(x, vars);
        }
        Pat::OpChain(items, _) => {
            for it in items {
                if let crate::syntax::ast::PatOpItem::Operand(x) = it {
                    wild_tyvars_in_pat(x, vars);
                }
            }
        }
        _ => {}
    }
}

/// The arguments of a pattern synonym use, with the types its signature gives them.
fn typed_args(args: Vec<Pat>, tys: &[Option<Type>], loc: Loc) -> Vec<Pat> {
    args.into_iter()
        .enumerate()
        .map(|(i, a)| match tys.get(i).cloned().flatten() {
            Some(t) => Pat::Sig(Box::new(a), t, loc),
            None => a,
        })
        .collect()
}

/// The constructor names (unqualified) a pattern mentions.
fn pat_con_names(p: &Pat, out: &mut Vec<String>) {
    match p {
        Pat::Con(q, ps, _) => {
            out.push(q.name.clone());
            ps.iter().for_each(|x| pat_con_names(x, out));
        }
        Pat::Rec { con, fields, .. } => {
            out.push(con.name.clone());
            fields.iter().filter_map(|(_, x)| x.as_ref()).for_each(|x| pat_con_names(x, out));
        }
        Pat::Tuple(ps, _) | Pat::List(ps, _) | Pat::Or(ps, _) => ps.iter().for_each(|x| pat_con_names(x, out)),
        Pat::As(_, x, _) | Pat::Lazy(x, _) | Pat::Bang(x, _) | Pat::Sig(x, _, _) | Pat::View(_, x, _) => pat_con_names(x, out),
        Pat::PatSyn(q, x, _, _) => {
            out.push(q.name.clone());
            pat_con_names(x, out);
        }
        Pat::OpChain(items, _) => {
            for it in items {
                match it {
                    crate::syntax::ast::PatOpItem::Operand(x) => pat_con_names(x, out),
                    crate::syntax::ast::PatOpItem::Op(q, _) => out.push(q.name.clone()),
                }
            }
        }
        _ => {}
    }
}

/// A literal pattern under RebindableSyntax: the view `(\x -> x == lit) -> True`, before renaming
/// (so that `==` and the literal are the ones in scope).
fn rebound_literal_pat(lit: Expr, loc: Loc) -> Pat {
    let x = "rebind%x".to_string();
    let eq = Expr::OpChain(
        vec![OpItem::Operand(Expr::Var(QName::unqual(x.clone()), loc)), OpItem::Op(QName::unqual("=="), loc), OpItem::Operand(lit)],
        loc,
    );
    let test = Expr::Lam(vec![Pat::Var(x, loc)], Box::new(eq), loc);
    let true_con = QName { qual: Some("%G:GHC.Types".into()), name: "True".into() };
    Pat::View(Box::new(test), Box::new(Pat::Con(true_con, Vec::new(), loc)), loc)
}

/// Collects the top-level entities and fixities of a host module's declaration group so that
/// quotations and name quotes inside an expression splice module (`HscSplice*`) can resolve
/// same-module declarations under GHC's Template Haskell staging rules.
pub(crate) fn host_quote_scope(
    module: &str,
    real_module: &str,
    decls: &[Decl],
    extensions: &crate::syntax::extensions::Extensions,
) -> HostQuoteScope {
    let mut scope = HostQuoteScope {
        module: module.to_string(),
        ..HostQuoteScope::default()
    };
    let mut flat_decls = Vec::new();
    fn flatten_decls(ds: &[Decl], out: &mut Vec<Decl>) {
        for d in ds {
            match d {
                Decl::Many(inner) => flatten_decls(inner, out),
                other => out.push(other.clone()),
            }
        }
    }
    flatten_decls(decls, &mut flat_decls);
    let duplicate_record_fields = extensions.is_on("DuplicateRecordFields");
    let field_selectors = extensions.is_on("FieldSelectors");
    if duplicate_record_fields || !field_selectors {
        name_record_fields(&mut flat_decls, duplicate_record_fields, !field_selectors);
    }
    let extra_qual = (real_module != module).then_some(real_module);
    if let Ok(own) = collect_own_for(&flat_decls, module, false) {
        for e in &own {
            scope.add_entity(e.clone(), true, Some(module));
            if let Some(real) = extra_qual {
                scope.add_entity(e.clone(), false, Some(real));
            }
            for s in &e.subs {
                if !field_selectors && s.kind == EntKind::Field {
                    scope.no_selectors.insert(s.global.clone());
                }
                scope.add_entity(s.clone(), true, Some(module));
                if let Some(real) = extra_qual {
                    scope.add_entity(s.clone(), false, Some(real));
                }
            }
        }
    }
    for d in &flat_decls {
        match d {
            Decl::Fixity { assoc, prec, ops, .. } => {
                for op in ops {
                    scope.fixities.insert(GName::new(module, op.clone()), (*assoc, *prec));
                }
            }
            Decl::Class(cd) => {
                for item in &cd.decls {
                    if let Decl::Fixity { assoc, prec, ops, .. } = item {
                        for op in ops {
                            scope.fixities.insert(GName::new(module, op.clone()), (*assoc, *prec));
                        }
                    }
                }
            }
            _ => {}
        }
    }
    scope
}

fn scope_renamer<'a>(
    m: &Module,
    decls: &[Decl],
    extensions: &crate::syntax::extensions::Extensions,
    ifaces: &'a BTreeMap<String, Iface>,
    empty_index: &'a RenameIndex,
) -> Renamer<'a> {
    let mut rn = Renamer {
        module: m.name.clone(),
        real_module: m.name.clone(),
        ifaces,
        imported: empty_index,
        own_fixities: HashMap::default(),
        rebindable: false,
        partial_type_signatures: false,
        named_wildcards: false,
        data_kinds: extensions.is_on("DataKinds"),
        reject_expr_tyapp: !extensions.is_on("TypeApplications") && extensions.is_on("TypeAbstractions"),
        report_unticked_promotions: false,
        warnings: Vec::new(),
        empty_data_decls: true,
        local_fixities: HashMap::default(),
        vals: HashMap::default(),
        types: HashMap::default(),
        qvals: HashMap::default(),
        qtypes: HashMap::default(),
        own: Vec::new(),
        family_subs: HashMap::default(),
        locals: Vec::new(),
        counter: 0,
        pat_seen: None,
        duplicate_record_fields: extensions.is_on("DuplicateRecordFields"),
        disambiguate_record_fields: extensions.is_on("DisambiguateRecordFields"),
        field_selectors: extensions.is_on("FieldSelectors"),
        static_min_local_depth: None,
        own_no_selectors: HashSet::default(),
        warn_duplicate_exports: false,
        boot: false,
        safe_mode: SafeMode::None,
        template_haskell: true,
        inferred_unsafe: false,
        in_quote: 0,
        quote_is_typed: Vec::new(),
        in_name_quote: false,
        stage: 0,
        quote_locals: HashMap::default(),
        host_scope: None,
        own_patsyns: HashMap::default(),
        unused: None,
        scoped_type_variables: extensions.is_on("ScopedTypeVariables"),
        scoped_tyvars: Vec::new(),
        top_sig_tyvars: HashMap::default(),
    };
    let explicit_prelude = m.imports.iter().any(|i| i.module == PRELUDE);
    let mut imports = m.imports.clone();
    if extensions.is_on("ImplicitPrelude") && !explicit_prelude && rn.module != PRELUDE {
        imports.insert(
            0,
            Import {
                module: PRELUDE.to_string(),
                package: None,
                safe: false,
                qualified: false,
                alias: None,
                hiding: false,
                items: None,
                item_locs: Vec::new(),
                implicit: true,
                loc: m.loc,
            },
        );
    }
    for imp in &imports {
        let _ = rn.process_import(imp);
    }
    let mut flat_decls = Vec::new();
    fn flatten_decls(ds: &[Decl], out: &mut Vec<Decl>) {
        for d in ds {
            match d {
                Decl::Many(inner) => flatten_decls(inner, out),
                other => out.push(other.clone()),
            }
        }
    }
    flatten_decls(decls, &mut flat_decls);
    if rn.duplicate_record_fields || !rn.field_selectors {
        name_record_fields(&mut flat_decls, rn.duplicate_record_fields, !rn.field_selectors);
    }
    if let Ok(own) = collect_own_for(&flat_decls, &rn.module, false) {
        for e in &own {
            rn.add_entity(e.clone(), true, Some(&rn.module.clone()));
            for s in &e.subs {
                rn.add_entity(s.clone(), true, Some(&rn.module.clone()));
            }
        }
    }
    rn
}

/// Record field labels of every unambiguous constructor and record pattern synonym in scope,
/// keyed by `(qualifier, occurrence)` so `th::take_splices` can track variables bound by
/// `RecordWildCards` (`Con {..}`) at expression/pattern splice sites.
pub fn record_fields_in_scope(
    m: &Module,
    decls: &[Decl],
    extensions: &crate::syntax::extensions::Extensions,
    ifaces: &BTreeMap<String, Iface>,
) -> HashMap<(Option<String>, String), Vec<String>> {
    let empty_index = RenameIndex::default();
    let rn = scope_renamer(m, decls, extensions, ifaces, &empty_index);
    let mut out: HashMap<(Option<String>, String), Vec<String>> = HashMap::default();
    let mut record = |key: (Option<String>, String), ents: &[Entity]| {
        if ents.len() != 1 {
            return;
        }
        let e = &ents[0];
        if matches!(e.kind, EntKind::Con | EntKind::PatSyn) && !e.fields.is_empty() {
            let labels: Vec<String> = e.fields.iter().map(|f| iface::field_label(f).to_string()).collect();
            out.entry((Some(format!("%G:{}", e.global.module)), e.global.name.clone()))
                .or_insert_with(|| labels.clone());
            out.insert(key, labels);
        }
    };
    for (occ, ents) in &rn.vals {
        record((None, occ.clone()), ents);
    }
    for ((q, occ), ents) in &rn.qvals {
        record((Some(q.clone()), occ.clone()), ents);
    }
    out
}

/// Encodes every unambiguous global name in scope (from `m`'s imports and `decls`) as
/// newline-separated `tag\tkey\tpkg\tmod\tocc` lines for `lookupTypeName` / `lookupValueName`.
pub fn splice_scope(
    m: &Module,
    decls: &[Decl],
    extensions: &crate::syntax::extensions::Extensions,
    ifaces: &BTreeMap<String, Iface>,
) -> String {
    let empty_index = RenameIndex::default();
    let rn = scope_renamer(m, decls, extensions, ifaces, &empty_index);
    let mut lines: Vec<String> = Vec::new();
    let push_entry = |lines: &mut Vec<String>, key: &str, ents: &[Entity], current: &str| {
        if ents.len() != 1 {
            return;
        }
        let e = &ents[0];
        let tag = match e.kind {
            EntKind::TyCon | EntKind::Class => 'T',
            EntKind::Con => 'D',
            EntKind::Var | EntKind::Field | EntKind::Method | EntKind::PatSyn => 'V',
        };
        let module = if e.global.module == BUILTIN { "GHC.Types" } else { &e.global.module };
        let pkg = package_of_module(module, current);
        let occ = iface::field_label(&e.global.name);
        lines.push(format!("{tag}\t{key}\t{pkg}\t{module}\t{occ}"));
    };
    for (occ, ents) in &rn.types {
        push_entry(&mut lines, occ, ents, &rn.module);
    }
    for ((q, occ), ents) in &rn.qtypes {
        push_entry(&mut lines, &format!("{q}.{occ}"), ents, &rn.module);
    }
    for (occ, ents) in &rn.vals {
        push_entry(&mut lines, occ, ents, &rn.module);
    }
    for ((q, occ), ents) in &rn.qvals {
        push_entry(&mut lines, &format!("{q}.{occ}"), ents, &rn.module);
    }
    lines.sort();
    lines.join("\n")
}

#[cfg(test)]
mod safe_haskell_rename_tests {
    use super::*;

    fn mk_ifaces() -> BTreeMap<String, Iface> {
        let mut ifaces = BTreeMap::new();
        for (name, trust) in [
            ("Prelude", Trust::Safe),
            ("SafeMod", Trust::Safe),
            ("TrustworthyMod", Trust::Trustworthy),
            ("InferredSafeMod", Trust::SafeInferred),
            ("UnsafeMod", Trust::Unsafe),
        ] {
            ifaces.insert(name.to_string(), Iface { module: name.to_string(), trust, ..Iface::default() });
        }
        ifaces
    }

    #[test]
    fn safe_module_accepts_safe_trustworthy_inferred_and_rejects_unsafe() {
        let ifaces = mk_ifaces();
        let index = RenameIndex::default();

        let ok_src = "{-# LANGUAGE Safe #-}\nmodule M where\nimport SafeMod\nimport TrustworthyMod\nimport InferredSafeMod\nx = ()\n";
        let (m, exts) = crate::syntax::parse_module_source(ok_src, &[]).unwrap();
        let (_, iface, _) = rename_module_with_index(m, &ifaces, &index, &exts, false, None).unwrap();
        assert_eq!(iface.trust, Trust::Safe);

        let bad_src = "{-# LANGUAGE Safe #-}\nmodule M where\nimport UnsafeMod\nx = ()\n";
        let (m, exts) = crate::syntax::parse_module_source(bad_src, &[]).unwrap();
        let errs = rename_module_with_index(m, &ifaces, &index, &exts, false, None).unwrap_err();
        assert!(errs.0.iter().any(|e| e.msg.contains("Can't be safely imported!")), "got: {:?}", errs.0);
    }

    #[test]
    fn safe_inference_tracks_imports_rules_and_extensions() {
        let ifaces = mk_ifaces();
        let index = RenameIndex::default();

        let safe_inferred = "{-# LANGUAGE Haskell2010 #-}\nmodule M where\nimport SafeMod\nx = ()\n";
        let (m, exts) = crate::syntax::parse_module_source(safe_inferred, &[]).unwrap();
        let (_, iface, _) = rename_module_with_index(m, &ifaces, &index, &exts, false, None).unwrap();
        assert_eq!(iface.trust, Trust::SafeInferred);

        let unsafe_imp = "{-# LANGUAGE Haskell2010 #-}\nmodule M where\nimport UnsafeMod\nx = ()\n";
        let (m, exts) = crate::syntax::parse_module_source(unsafe_imp, &[]).unwrap();
        let (_, iface, _) = rename_module_with_index(m, &ifaces, &index, &exts, false, None).unwrap();
        assert_eq!(iface.trust, Trust::Unsafe);

        let unsafe_rules = "{-# LANGUAGE Haskell2010 #-}\nmodule M where\nx = ()\n{-# RULES \"r\" x = x #-}\n";
        let (m, exts) = crate::syntax::parse_module_source(unsafe_rules, &[]).unwrap();
        let (_, iface, _) = rename_module_with_index(m, &ifaces, &index, &exts, false, None).unwrap();
        assert_eq!(iface.trust, Trust::Unsafe);

        let unsafe_gnd = "{-# LANGUAGE Haskell2010, GeneralizedNewtypeDeriving #-}\nmodule M where\nx = ()\n";
        let (m, exts) = crate::syntax::parse_module_source(unsafe_gnd, &[]).unwrap();
        let (_, iface, _) = rename_module_with_index(m, &ifaces, &index, &exts, false, None).unwrap();
        assert_eq!(iface.trust, Trust::Unsafe);

        let ghc_prim = "{-# LANGUAGE Haskell2010, NoImplicitPrelude #-}\nmodule GHC.Prim where\n";
        let (m, exts) = crate::syntax::parse_module_source(ghc_prim, &[]).unwrap();
        let (_, iface, _) = rename_module_with_index(m, &ifaces, &index, &exts, false, None).unwrap();
        assert_eq!(iface.trust, Trust::Unsafe);
    }

    #[test]
    fn import_safe_requires_safe_haskell_enabled() {
        let src = "module M where\nimport safe Prelude\n";
        let err = crate::syntax::parse_module_source(src, &[]).unwrap_err();
        let rendered = err.render(std::path::Path::new("M.hs"), src);
        assert!(rendered.contains("safe import can't be used as Safe Haskell isn't on!"), "got: {rendered}");

        let (m, _) = crate::syntax::parse_module_source("{-# LANGUAGE Safe #-}\nmodule M where\nimport safe Prelude\n", &[]).unwrap();
        assert!(m.imports[0].safe);
    }

    #[test]
    fn import_safe_enforces_safety_in_trustworthy_and_unsafe_modes() {
        let ifaces = mk_ifaces();
        let index = RenameIndex::default();

        for mode in ["Trustworthy", "Unsafe"] {
            let ok_plain = format!("{{-# LANGUAGE {mode} #-}}\nmodule M where\nimport UnsafeMod\nx = ()\n");
            let (m, exts) = crate::syntax::parse_module_source(&ok_plain, &[]).unwrap();
            rename_module_with_index(m, &ifaces, &index, &exts, false, None).unwrap();

            let ok_safe = format!("{{-# LANGUAGE {mode} #-}}\nmodule M where\nimport safe SafeMod\nx = ()\n");
            let (m, exts) = crate::syntax::parse_module_source(&ok_safe, &[]).unwrap();
            rename_module_with_index(m, &ifaces, &index, &exts, false, None).unwrap();

            let bad_safe = format!("{{-# LANGUAGE {mode} #-}}\nmodule M where\nimport safe UnsafeMod\nx = ()\n");
            let (m, exts) = crate::syntax::parse_module_source(&bad_safe, &[]).unwrap();
            let errs = rename_module_with_index(m, &ifaces, &index, &exts, false, None).unwrap_err();
            assert!(
                errs.0.iter().any(|e| e.msg.contains("Can't be safely imported!")),
                "mode={mode}: {:?}",
                errs.0
            );
        }
    }

    #[test]
    fn import_safety_error_strips_internal_package_suffix() {
        let mut ifaces = mk_ifaces();
        ifaces.insert(
            "Data.Unsafe_pkg_abc12345".into(),
            Iface {
                module: "Data.Unsafe_pkg_abc12345".into(),
                exports: Vec::new(),
                fixities: BTreeMap::new(),
                patsyns: BTreeMap::new(),
                no_selectors: Vec::new(),
                trust: Trust::Unsafe,
                deprecations: BTreeMap::new(),
            },
        );
        let index = RenameIndex::default();
        let (mut m, exts) = crate::syntax::parse_module_source(
            "{-# LANGUAGE Safe #-}\nmodule M where\nimport Data.Unsafe\nx = ()\n",
            &[],
        )
        .unwrap();
        m.imports[0].module = "Data.Unsafe_pkg_abc12345".into();
        let errs = rename_module_with_index(m, &ifaces, &index, &exts, false, None).unwrap_err();
        assert!(errs.0[0].msg.starts_with("Data.Unsafe: Can't be safely imported!"), "got: {}", errs.0[0].msg);
    }

    #[test]
    fn complete_pragma_scope_validation() {
        let ifaces = BTreeMap::new();
        let index = RenameIndex::default();

        // Valid COMPLETE pragmas (constructors, pattern synonyms, with and without `:: TyCon`).
        let ok_src = "{-# LANGUAGE NoImplicitPrelude, PatternSynonyms #-}\n\
                      module M where\n\
                      data NumTag = PPos | PZero | PNeg\n\
                      pattern PNonNeg = PPos\n\
                      {-# COMPLETE PPos, PZero, PNeg :: NumTag #-}\n\
                      {-# COMPLETE PNonNeg, PZero, PNeg #-}\n";
        let (m, exts) = crate::syntax::parse_module_source(ok_src, &[]).unwrap();
        rename_module_with_index(m, &ifaces, &index, &exts, false, None).expect("valid COMPLETE should rename");

        // Unbound constructor / pattern synonym.
        let bad_con = "{-# LANGUAGE NoImplicitPrelude #-}\n\
                       module M where\n\
                       data NumTag = PNeg\n\
                       {-# COMPLETE PNeg, NoSuchPat :: NumTag #-}\n";
        let (m, exts) = crate::syntax::parse_module_source(bad_con, &[]).unwrap();
        let errs = rename_module_with_index(m, &ifaces, &index, &exts, false, None).unwrap_err();
        assert!(errs.0.iter().any(|e| e.msg.contains("NoSuchPat")), "got: {:?}", errs.0);

        // Type constructor name (not a data constructor / pattern synonym) in constructor list.
        let bad_val = "{-# LANGUAGE NoImplicitPrelude #-}\n\
                       module M where\n\
                       data NumTag = PNeg\n\
                       data Other = MkOther\n\
                       {-# COMPLETE Other :: NumTag #-}\n";
        let (m, exts) = crate::syntax::parse_module_source(bad_val, &[]).unwrap();
        let errs = rename_module_with_index(m, &ifaces, &index, &exts, false, None).unwrap_err();
        assert!(errs.0.iter().any(|e| e.msg.contains("Other")), "got: {:?}", errs.0);

        // Unbound type constructor in `:: TyCon`.
        let bad_ty = "{-# LANGUAGE NoImplicitPrelude #-}\n\
                      module M where\n\
                      data NumTag = PNeg\n\
                      {-# COMPLETE PNeg :: NoSuchTy #-}\n";
        let (m, exts) = crate::syntax::parse_module_source(bad_ty, &[]).unwrap();
        let errs = rename_module_with_index(m, &ifaces, &index, &exts, false, None).unwrap_err();
        assert!(errs.0.iter().any(|e| e.msg.contains("NoSuchTy")), "got: {:?}", errs.0);

        // Type class used as result type constructor in `:: Class`.
        let bad_cls = "{-# LANGUAGE NoImplicitPrelude #-}\n\
                       module M where\n\
                       data NumTag = PNeg\n\
                       class C a\n\
                       {-# COMPLETE PNeg :: C #-}\n";
        let (m, exts) = crate::syntax::parse_module_source(bad_cls, &[]).unwrap();
        let errs = rename_module_with_index(m, &ifaces, &index, &exts, false, None).unwrap_err();
        assert!(errs.0.iter().any(|e| e.msg.contains("not a type constructor")), "got: {:?}", errs.0);
    }

    #[test]
    fn type_abstractions_without_type_applications_gates_expr_tyapp() {
        let ifaces = BTreeMap::new();
        let index = RenameIndex::default();

        // TypeAbstractions alone allows `@t` in equations, lambdas, and constructor patterns.
        let ok_src = "{-# LANGUAGE NoImplicitPrelude, TypeAbstractions #-}\n\
                      module M where\n\
                      data Box a = Box a\n\
                      f :: a -> a\n\
                      f @t x = x :: t\n\
                      g :: Box a -> a\n\
                      g (Box @t x) = x :: t\n";
        let (m, exts) = crate::syntax::parse_module_source(ok_src, &[]).unwrap();
        rename_module_with_index(m, &ifaces, &index, &exts, false, None).expect("TypeAbstractions binders rename");

        // TypeAbstractions alone rejects expression-level `@T` type application.
        let bad_expr = "{-# LANGUAGE NoImplicitPrelude, NoTypeApplications, TypeAbstractions #-}\n\
                        module M where\n\
                        data T = T\n\
                        f :: a -> a\n\
                        f @t x = x :: t\n\
                        g = f @T T\n";
        let (m, exts) = crate::syntax::parse_module_source(bad_expr, &[]).unwrap();
        let errs = rename_module_with_index(m, &ifaces, &index, &exts, false, None).unwrap_err();
        assert!(errs.0.iter().any(|e| e.msg.contains("TypeApplications")), "got: {:?}", errs.0);

        // Enabling both TypeAbstractions and TypeApplications allows both.
        let both_src = "{-# LANGUAGE NoImplicitPrelude, TypeAbstractions, TypeApplications #-}\n\
                        module M where\n\
                        data T = T\n\
                        f :: a -> a\n\
                        f @t x = x :: t\n\
                        g = f @T T\n";
        let (m, exts) = crate::syntax::parse_module_source(both_src, &[]).unwrap();
        rename_module_with_index(m, &ifaces, &index, &exts, false, None).expect("both extensions rename");
    }

    #[test]
    fn class_body_fixity_registered_and_exported() {
        let mut ifaces = BTreeMap::new();
        let mut index = RenameIndex::default();

        // Class-body fixities for both a method and an associated type operator.
        let container_src = r#"{-# LANGUAGE NoImplicitPrelude, MultiParamTypeClasses, FunctionalDependencies, TypeFamilies, TypeOperators #-}
module Container (Mul(..), Combine(..)) where
class Mul a b c | a b -> c where
  infixl 7 <>
  (<>) :: a -> b -> c
class Combine a where
  infixr 5 :+:
  type (:+:) a b
  combine :: a -> a
"#;
        let (m, exts) = crate::syntax::parse_module_source(container_src, &[]).unwrap();
        let (_rm, iface, _warns) =
            rename_module_with_index(m, &ifaces, &index, &exts, false, None).expect("Container should rename");
        assert_eq!(
            iface.fixities.get(&GName::new("Container", "<>")),
            Some(&(Assoc::Left, 7)),
            "class-body method fixity must be exported in iface.fixities"
        );
        assert_eq!(
            iface.fixities.get(&GName::new("Container", ":+:")),
            Some(&(Assoc::Right, 5)),
            "class-body associated type fixity must be exported in iface.fixities"
        );

        // Downstream module importing Container: `x * x <> oc` must parse as `(x * x) <> oc`.
        index.add_iface(&iface, false);
        ifaces.insert("Container".into(), iface);
        let util_src = r#"{-# LANGUAGE NoImplicitPrelude #-}
module Util where
import Container
infixl 7 *
(*) :: a -> a -> a
(*) x _ = x
x2 x oc = x * x <> oc
"#;
        let (m, exts) = crate::syntax::parse_module_source(util_src, &[]).unwrap();
        let (rm, _uiface, _warns) =
            rename_module_with_index(m, &ifaces, &index, &exts, false, None).expect("Util should rename");
        let x2_body = rm
            .decls
            .iter()
            .find_map(|d| match d {
                Decl::Fun { name, clauses, .. } if name == "x2" => match &clauses[0].rhs.body {
                    Body::Plain(e) => Some(e),
                    _ => None,
                },
                _ => None,
            })
            .expect("x2 binding");
        assert!(
            matches!(
                x2_body,
                Expr::App(f, _)
                    if matches!(
                        f.as_ref(),
                        Expr::App(op, _)
                            if matches!(
                                op.as_ref(),
                                Expr::Var(q, _) if q.qual.as_deref() == Some("Container") && q.name == "<>"
                            )
                    )
            ),
            "expected `(x * x) <> oc` with outer operator Container.<>, got: {x2_body:?}"
        );

        // Class-body fixity for an operator not declared in that class must fail.
        let bad_src = r#"{-# LANGUAGE NoImplicitPrelude #-}
module Bad where
(+++) :: a -> a -> a
(+++) x _ = x
class C a where
  infixl 6 +++
  m :: a -> a
"#;
        let (m, exts) = crate::syntax::parse_module_source(bad_src, &[]).unwrap();
        let errs = rename_module_with_index(m, &ifaces, &index, &exts, false, None).unwrap_err();
        assert!(
            errs.0.iter().any(|e| e.msg.contains("lacks an accompanying binding")),
            "expected missing-binding error, got: {:?}",
            errs.0
        );
    }

    #[test]
    fn reexport_separate_subitems_and_reject_non_members() {
        let mut ifaces = BTreeMap::new();
        let mut index = RenameIndex::default();

        let def_src = r#"{-# LANGUAGE NoImplicitPrelude #-}
module Def (MonadTrans(..), Box(..), otherFn) where
class MonadTrans t where
  lift :: a -> t a
data Box a = MkBox { unBox :: a }
otherFn :: a -> a
otherFn x = x
"#;
        let (m, exts) = crate::syntax::parse_module_source(def_src, &[]).unwrap();
        let (_rm, def_iface, _) =
            rename_module_with_index(m, &ifaces, &index, &exts, false, None).expect("Def should rename");
        index.add_iface(&def_iface, false);
        ifaces.insert("Def".into(), def_iface);

        // Re-export class/type and their subordinates separately via explicit export items.
        let re_direct_src = r#"{-# LANGUAGE NoImplicitPrelude, PatternSynonyms #-}
module ReDirect (MonadTrans, lift, Box, pattern MkBox, unBox, otherFn) where
import Def (MonadTrans(..), Box(..), otherFn)
"#;
        let (m, exts) = crate::syntax::parse_module_source(re_direct_src, &[]).unwrap();
        let (_rm, re_direct_iface, _) =
            rename_module_with_index(m, &ifaces, &index, &exts, false, None).expect("ReDirect should rename");
        index.add_iface(&re_direct_iface, false);
        ifaces.insert("ReDirect".into(), re_direct_iface);

        // Re-export via `module X` where `X` imported class/type and subordinates separately.
        let re_mod_src = r#"{-# LANGUAGE NoImplicitPrelude, PatternSynonyms #-}
module ReMod (module X) where
import Def as X (MonadTrans, lift, Box, pattern MkBox, unBox, otherFn)
"#;
        let (m, exts) = crate::syntax::parse_module_source(re_mod_src, &[]).unwrap();
        let (_rm, re_mod_iface, _) =
            rename_module_with_index(m, &ifaces, &index, &exts, false, None).expect("ReMod should rename");
        index.add_iface(&re_mod_iface, false);
        ifaces.insert("ReMod".into(), re_mod_iface);

        // Synthetic flat interface where `MonadTrans` and `Box` have empty `subs` and their
        // method/constructor/field are top-level exports, directly exercising `select_import_item`.
        let re_flat_iface = Iface {
            module: "ReFlat".into(),
            exports: vec![
                entity(EntKind::Class, "Def", "MonadTrans", vec![], vec![]),
                entity(EntKind::Method, "Def", "lift", vec![], vec![]),
                entity(EntKind::TyCon, "Def", "Box", vec![], vec![]),
                entity(EntKind::Con, "Def", "MkBox", vec![], vec!["unBox".into()]),
                entity(EntKind::Field, "Def", "unBox", vec![], vec![]),
                entity(EntKind::Var, "Def", "otherFn", vec![], vec![]),
            ],
            ..Iface::default()
        };
        index.add_iface(&re_flat_iface, false);
        ifaces.insert("ReFlat".into(), re_flat_iface);

        for mod_name in ["ReDirect", "ReMod", "ReFlat"] {
            let explicit_use = format!(
                "{{-# LANGUAGE NoImplicitPrelude #-}}\n\
                 module UseExplicit where\n\
                 import {mod_name} (MonadTrans(lift), Box(MkBox, unBox))\n\
                 f :: MonadTrans t => a -> t a\n\
                 f = lift\n\
                 g :: a -> a\n\
                 g x = unBox (MkBox x)\n"
            );
            let (m, exts) = crate::syntax::parse_module_source(&explicit_use, &[]).unwrap();
            rename_module_with_index(m, &ifaces, &index, &exts, false, None)
                .unwrap_or_else(|e| panic!("explicit sub-item import from {mod_name} failed: {:?}", e.0));

            let wildcard_use = format!(
                "{{-# LANGUAGE NoImplicitPrelude #-}}\n\
                 module UseWildcard where\n\
                 import {mod_name} (MonadTrans(..), Box(..))\n\
                 f :: MonadTrans t => a -> t a\n\
                 f = lift\n\
                 g :: a -> a\n\
                 g x = unBox (MkBox x)\n"
            );
            let (m, exts) = crate::syntax::parse_module_source(&wildcard_use, &[]).unwrap();
            rename_module_with_index(m, &ifaces, &index, &exts, false, None)
                .unwrap_or_else(|e| panic!("wildcard sub-item import from {mod_name} failed: {:?}", e.0));
        }

        // Non-member value exported by the module must still be rejected as a sub-item of `MonadTrans`.
        let bad_non_member = r#"{-# LANGUAGE NoImplicitPrelude #-}
module Bad1 where
import ReFlat (MonadTrans(otherFn))
"#;
        let (m, exts) = crate::syntax::parse_module_source(bad_non_member, &[]).unwrap();
        let errs = rename_module_with_index(m, &ifaces, &index, &exts, false, None).unwrap_err();
        assert!(
            errs.0.iter().any(|e| e.msg.contains("MonadTrans(otherFn)")),
            "expected MonadTrans(otherFn) export error, got: {:?}",
            errs.0
        );

        // Missing member not exported at all must also error rather than silently dropping it.
        let bad_missing = r#"{-# LANGUAGE NoImplicitPrelude #-}
module Bad2 where
import ReFlat (MonadTrans(noSuchMethod))
"#;
        let (m, exts) = crate::syntax::parse_module_source(bad_missing, &[]).unwrap();
        let errs = rename_module_with_index(m, &ifaces, &index, &exts, false, None).unwrap_err();
        assert!(
            errs.0.iter().any(|e| e.msg.contains("MonadTrans(noSuchMethod)")),
            "expected MonadTrans(noSuchMethod) export error, got: {:?}",
            errs.0
        );

        // Member of a different class/type must be rejected under `Box(...)`.
        let bad_wrong_parent = r#"{-# LANGUAGE NoImplicitPrelude #-}
module Bad3 where
import ReFlat (Box(lift))
"#;
        let (m, exts) = crate::syntax::parse_module_source(bad_wrong_parent, &[]).unwrap();
        let errs = rename_module_with_index(m, &ifaces, &index, &exts, false, None).unwrap_err();
        assert!(
            errs.0.iter().any(|e| e.msg.contains("Box(lift)")),
            "expected Box(lift) export error, got: {:?}",
            errs.0
        );
    }

    #[test]
    fn required_type_argument_callsites_work_without_extension_in_caller() {
        let mut ifaces = BTreeMap::new();
        let mut index = RenameIndex::default();

        let defs_src = r#"{-# LANGUAGE NoImplicitPrelude, RequiredTypeArguments, MultiParamTypeClasses #-}
module Defs (T_a(T_A), T_ds(T_DS), rawReply, ShowParenthesis(..), CssShow(..)) where
data T_a = T_A
data T_ds = T_DS
rawReply :: forall a -> a -> a
rawReply _ x = x
class ShowParenthesis p t where
  left :: forall pp -> forall tt -> t -> t
class CssShow a where
  toCss :: a -> a
"#;
        let (m, exts) = crate::syntax::parse_module_source(defs_src, &[]).unwrap();
        let (_rm, defs_iface, _) =
            rename_module_with_index(m, &ifaces, &index, &exts, false, None).expect("Defs should rename");
        index.add_iface(&defs_iface, false);
        ifaces.insert("Defs".into(), defs_iface);

        // Caller does NOT enable RequiredTypeArguments (mirrors danecheck Dane.hs and css-parser MediaQuery.hs).
        let caller_src = r#"{-# LANGUAGE NoImplicitPrelude, ScopedTypeVariables, LambdaCase, MultiParamTypeClasses, FlexibleContexts #-}
module Caller where
import Defs (T_a(T_A), T_ds, rawReply, ShowParenthesis(..), CssShow(..))
data Not p a = Not a | AsIs a
callCon :: T_a -> T_a
callCon x = rawReply T_a x
callConNoDatacon :: T_ds -> T_ds
callConNoDatacon x = rawReply T_ds x
instance (ShowParenthesis p a, CssShow a) => CssShow (Not p a) where
  toCss = \case
    Not x -> Not (left p a (toCss x))
    AsIs x -> AsIs (left p a (toCss x))
"#;
        let (m, exts) = crate::syntax::parse_module_source(caller_src, &[]).unwrap();
        assert!(!exts.is_on("RequiredTypeArguments"));
        rename_module_with_index(m, &ifaces, &index, &exts, false, None)
            .unwrap_or_else(|e| panic!("Caller without RequiredTypeArguments failed to rename: {:?}", e.0));

        // Unknown names not in type or value scope still report out-of-scope errors.
        let bad_src = r#"{-# LANGUAGE NoImplicitPrelude, ScopedTypeVariables #-}
module BadCaller where
import Defs (rawReply)
badCon x = rawReply NoSuchType x
badVar x = rawReply noSuchVar x
"#;
        let (m, exts) = crate::syntax::parse_module_source(bad_src, &[]).unwrap();
        let errs = rename_module_with_index(m, &ifaces, &index, &exts, false, None).unwrap_err();
        assert!(errs.0.iter().any(|e| e.msg.contains("NoSuchType")), "{:?}", errs.0);
        assert!(errs.0.iter().any(|e| e.msg.contains("noSuchVar")), "{:?}", errs.0);
    }

    fn find_decl_expr<'a>(m: &'a Module, target: &str) -> &'a Expr {
        for d in &m.decls {
            match d {
                Decl::Fun { name, clauses, .. } if name == target => {
                    if let Body::Plain(e) = &clauses[0].rhs.body {
                        return e;
                    }
                }
                Decl::PatBind { pat: Pat::Var(name, _), rhs, .. } if name == target => {
                    if let Body::Plain(e) = &rhs.body {
                        return e;
                    }
                }
                _ => {}
            }
        }
        panic!("missing decl {target}");
    }

    fn expr_has_var(e: &Expr, qual: &str, name: &str) -> bool {
        match e {
            Expr::Var(q, _) => q.qual.as_deref() == Some(qual) && q.name == name,
            Expr::App(f, a) => expr_has_var(f, qual, name) || expr_has_var(a, qual, name),
            Expr::List(xs, _) => xs.iter().any(|x| expr_has_var(x, qual, name)),
            _ => false,
        }
    }

    fn expr_has_str(e: &Expr, s: &str) -> bool {
        match e {
            Expr::Lit(Lit::Str(lit), _) => lit == s,
            Expr::App(f, a) => expr_has_str(f, s) || expr_has_str(a, s),
            Expr::List(xs, _) => xs.iter().any(|x| expr_has_str(x, s)),
            _ => false,
        }
    }

    #[test]
    fn th_quote_unbound_constructors_match_ghc() {
        let mut ifaces: BTreeMap<String, Iface> = BTreeMap::new();
        let mut index = RenameIndex::default();
        for m in ["A", "B"] {
            let iface = Iface {
                module: m.into(),
                exports: vec![entity(EntKind::Con, m, "AmbigCon", vec![], vec![])],
                ..Iface::default()
            };
            index.add_iface(&iface, false);
            ifaces.insert(m.into(), iface);
        }

        // Unqualified out-of-scope constructors in untyped expression/declaration quotes become
        // `unboundVarE (mkName ...)`, matching GHC (e.g. yesod-core's `WithParentArgs`).
        let ok_src = r#"{-# LANGUAGE NoImplicitPrelude, TemplateHaskell #-}
module OkQuotes where
qBare = [e| WithParentArgs |]
qApp = [| WithParentArgs () |]
qInfix = [e| 1 :+ 2 |]
qLeftSec = [e| (1 :+) |]
qRightSec = [e| (:+ 2) |]
qBacktick = [e| 1 `WithParentArgs` 2 |]
qDecl = [d| f = WithParentArgs |]
qTypedVar = [|| localVar ||]
"#;
        let (m, exts) = crate::syntax::parse_module_source(ok_src, &[]).unwrap();
        let (renamed, _, _) = rename_module_with_index(m, &ifaces, &index, &exts, false, None)
            .unwrap_or_else(|e| panic!("untyped TH quote unbound constructors should succeed: {:?}", e.0));
        for decl_name in ["qBare", "qApp", "qInfix", "qLeftSec", "qRightSec", "qBacktick", "qDecl"] {
            let e = find_decl_expr(&renamed, decl_name);
            assert!(
                expr_has_var(e, "GHC.Internal.TH.Lib", "unboundVarE"),
                "{decl_name} should emit unboundVarE, got: {e:?}"
            );
        }
        let bare = find_decl_expr(&renamed, "qBare");
        assert!(!expr_has_var(bare, "GHC.Internal.TH.Lib", "conE"), "qBare should not emit conE: {bare:?}");
        assert!(expr_has_str(bare, "WithParentArgs"), "qBare should keep constructor name: {bare:?}");

        // Typed quote constructors, qualified constructors, record construction, patterns, and
        // ambiguous constructors must still be rejected.
        let rejected = [
            (
                "typed quote",
                "{-# LANGUAGE NoImplicitPrelude, TemplateHaskell #-}\nmodule BadTyped where\nx = [|| WithParentArgs ||]\n",
                "Data constructor not in scope: WithParentArgs",
            ),
            (
                "qualified constructor",
                "{-# LANGUAGE NoImplicitPrelude, TemplateHaskell #-}\nmodule BadQual where\nx = [e| M.WithParentArgs |]\n",
                "Data constructor not in scope: M.WithParentArgs",
            ),
            (
                "record construction",
                "{-# LANGUAGE NoImplicitPrelude, TemplateHaskell #-}\nmodule BadRec where\nx = [e| WithParentArgs { foo = () } |]\n",
                "Data constructor not in scope: WithParentArgs",
            ),
            (
                "pattern quote",
                "{-# LANGUAGE NoImplicitPrelude, TemplateHaskell #-}\nmodule BadPatQuote where\nx = [p| WithParentArgs y |]\n",
                "Data constructor not in scope: WithParentArgs",
            ),
            (
                "case pattern in expr quote",
                "{-# LANGUAGE NoImplicitPrelude, TemplateHaskell #-}\nmodule BadCasePat where\nx = [e| case () of WithParentArgs y -> y |]\n",
                "Data constructor not in scope: WithParentArgs",
            ),
            (
                "ambiguous constructor",
                "{-# LANGUAGE NoImplicitPrelude, TemplateHaskell #-}\nmodule BadAmbig where\nimport A\nimport B\nx = [e| AmbigCon |]\n",
                "Ambiguous occurrence ‘AmbigCon’",
            ),
        ];
        for (label, src, expected) in rejected {
            let (m, exts) = crate::syntax::parse_module_source(src, &[]).unwrap();
            let errs = rename_module_with_index(m, &ifaces, &index, &exts, false, None).unwrap_err();
            assert!(
                errs.0.iter().any(|e| e.msg.contains(expected)),
                "{label}: expected {expected:?}, got: {:?}",
                errs.0
            );
        }
    }

    #[test]
    fn th_host_quote_scope_resolves_same_module_decls_in_quotes_only() {
        let ifaces: BTreeMap<String, Iface> = BTreeMap::new();
        let index = RenameIndex::default();

        let host_src = r#"{-# LANGUAGE NoImplicitPrelude, DataKinds, GADTs, TemplateHaskell #-}
module Hell where
data Term a where
  Term :: a -> Term a
data List a = NilL | ConsL a (List a)
data Rec = MkRec { recFld :: () }
typed :: a -> a
typed x = x
"#;
        let (host_m, host_exts) = crate::syntax::parse_module_source(host_src, &[]).unwrap();
        let host_scope = host_quote_scope("Hell", "Hell", &host_m.decls, &host_exts);

        // Inside an expression splice module (`HscSplice0`), quotations and name quotes see the
        // host module's declaration group and resolve names to `main`/`Hell`.
        let splice_ok = r#"{-# LANGUAGE NoImplicitPrelude, DataKinds, TemplateHaskell #-}
module HscSplice0 where
qExpr = [| \f -> Term (typed (f :: List ('ConsL () 'NilL))) |]
qRec = [| MkRec { recFld = () } |]
nCon = 'Term
nVal = 'typed
nTy = ''List
qShadow = [d|
  data Term = Term
  f = Term
  |]
"#;
        let (m, exts) = crate::syntax::parse_module_source(splice_ok, &[]).unwrap();
        let (renamed, _, _) = rename_module_with_host_scope(
            m,
            &ifaces,
            &index,
            &exts,
            false,
            &[],
            None,
            false,
            None,
            Some(&host_scope),
        )
        .unwrap_or_else(|e| panic!("host quote scope should resolve same-module decls: {:?}", e.0));

        let q_expr = find_decl_expr(&renamed, "qExpr");
        assert!(expr_has_var(q_expr, "GHC.Internal.TH.Lib", "conE"), "Term should resolve as ConE: {q_expr:?}");
        assert!(!expr_has_var(q_expr, "GHC.Internal.TH.Lib", "unboundVarE"), "host decls should not be unbound: {q_expr:?}");
        assert!(expr_has_var(q_expr, "GHC.Internal.TH.Lib", "promotedT"), "promoted constructors should resolve: {q_expr:?}");
        assert!(expr_has_str(q_expr, "main") && expr_has_str(q_expr, "Hell"), "host names should carry main/Hell: {q_expr:?}");

        for n in ["nCon", "nVal", "nTy"] {
            let e = find_decl_expr(&renamed, n);
            assert!(expr_has_str(e, "main") && expr_has_str(e, "Hell"), "{n} should resolve to main/Hell: {e:?}");
        }

        let q_shadow = find_decl_expr(&renamed, "qShadow");
        assert!(!expr_has_str(q_shadow, "Hell"), "local [d| .. |] decl must shadow host decl: {q_shadow:?}");

        // Outside quotations (stage 0), host declaration-group values/constructors remain out of scope.
        for (src, expected) in [
            (
                "{-# LANGUAGE NoImplicitPrelude, TemplateHaskell #-}\nmodule HscSplice1 where\nbad = Term\n",
                "Data constructor not in scope: Term",
            ),
            (
                "{-# LANGUAGE NoImplicitPrelude, TemplateHaskell #-}\nmodule HscSplice2 where\nbad = typed\n",
                "Variable not in scope: typed",
            ),
        ] {
            let (m, exts) = crate::syntax::parse_module_source(src, &[]).unwrap();
            let errs = rename_module_with_host_scope(
                m,
                &ifaces,
                &index,
                &exts,
                false,
                &[],
                None,
                false,
                None,
                Some(&host_scope),
            )
            .unwrap_err();
            assert!(
                errs.0.iter().any(|e| e.msg.contains(expected)),
                "expected {expected:?} at stage 0, got: {:?}",
                errs.0
            );
        }
    }
}
