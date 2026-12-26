//! Derived instances (`deriving` clauses). The instances are generated as renamed
//! syntax and then checked like hand-written instances. The shapes follow GHC's stock
//! deriving, including the `Show` output format.

use super::{Checker, TR};
use super::types::Ty;
use crate::syntax::ast::{
    Alt, Body, Clause, ConDecl, ConFields, DataDecl, Decl, Expr, InstDecl, Lit, Loc, Pat, QName, Rhs,
    Strategy, Type,
};

const BASE: &str = "Base";

/// The module that defines a Prelude name: the wired-in types of GHC.Types, or Base.
fn defining_module(name: &str) -> &'static str {
    match name {
        "True" | "False" | "Bool" | "Char" | "Int" | "Word" | "Float" | "Double" | "Ordering" | "LT" | "EQ" | "GT"
        | "I#" | "W#" | "C#" | "D#" | "F#" => {
            "GHC.Types"
        }
        "Eq" | "Ord" | "==" | "/=" | "<" | "<=" | ">" | ">=" | "compare" | "max" | "min" | "&&" | "||" | "not" | "compareInt#" => {
            "GHC.Classes"
        }
        _ => BASE,
    }
}

fn base_var(name: &str, loc: Loc) -> Expr {
    Expr::Var(
        QName {
            qual: Some(defining_module(name).into()),
            name: name.into(),
        },
        loc,
    )
}

fn base_con(name: &str, loc: Loc) -> Expr {
    Expr::Con(
        QName {
            qual: Some(defining_module(name).into()),
            name: name.into(),
        },
        loc,
    )
}

fn local(name: &str, loc: Loc) -> Expr {
    Expr::Var(QName::unqual(name), loc)
}

fn app(f: Expr, args: Vec<Expr>) -> Expr {
    args.into_iter().fold(f, |acc, a| Expr::App(Box::new(acc), Box::new(a)))
}

fn int(n: i64, loc: Loc) -> Expr {
    Expr::Lit(Lit::Int(n.to_string()), loc)
}

fn text(s: &str, loc: Loc) -> Expr {
    Expr::Lit(Lit::Str(s.to_string()), loc)
}

fn ch(c: char, loc: Loc) -> Expr {
    Expr::Lit(Lit::Char(c), loc)
}

/// `f . g . h` as nested compositions of Base's `.`.
fn compose(parts: Vec<Expr>, loc: Loc) -> Expr {
    let mut it = parts.into_iter().rev();
    let last = it.next().expect("at least one part");
    it.fold(last, |acc, p| app(base_var(".", loc), vec![p, acc]))
}

fn con_pat(module: &str, con: &str, args: Vec<Pat>, loc: Loc) -> Pat {
    Pat::Con(
        QName {
            qual: Some(module.into()),
            name: con.into(),
        },
        args,
        loc,
    )
}

fn con_expr(module: &str, con: &str, loc: Loc) -> Expr {
    Expr::Con(
        QName {
            qual: Some(module.into()),
            name: con.into(),
        },
        loc,
    )
}

fn clause(pats: Vec<Pat>, body: Expr, loc: Loc) -> Clause {
    Clause {
        pats,
        rhs: Rhs {
            body: Body::Plain(body),
            wheres: Vec::new(),
        },
        loc,
        end: loc,
    }
}

fn fun(name: &str, clauses: Vec<Clause>, loc: Loc) -> Decl {
    Decl::Fun {
        name: name.into(),
        clauses,
        loc,
    }
}

/// Field names of a constructor (empty for positional constructors).
/// The field labels of a record constructor, as the source names them.
fn field_names(c: &ConDecl) -> Vec<String> {
    match &c.fields {
        ConFields::Record(groups) => groups
            .iter()
            .flat_map(|(ns, _)| ns.iter().map(|n| crate::rename::iface::field_label(n).to_string()))
            .collect(),
        ConFields::Positional(_) => Vec::new(),
    }
}

fn arity(c: &ConDecl) -> usize {
    match &c.fields {
        ConFields::Positional(fs) => fs.len(),
        ConFields::Record(groups) => groups.iter().map(|(ns, _)| ns.len()).sum(),
    }
}

fn is_operator(name: &str) -> bool {
    !name.chars().next().is_some_and(|c| c.is_alphabetic() || c == '_')
}

/// Fresh variable names for `n` pattern positions.
fn fresh_vars(checker: &mut Checker, base: &str, n: usize) -> Vec<String> {
    (0..n).map(|_| checker.fresh_name(base)).collect()
}

/// Instances for the `deriving` clauses of a data declaration.
pub fn derive_instances(checker: &mut Checker, dd: &DataDecl) -> TR<Vec<Decl>> {
    let mut out = Vec::new();
    let data_key = format!("{}.{}", checker.module, dd.name);
    let gadt_arity = dd
        .cons
        .iter()
        .filter_map(|c| c.gadt_result.as_ref())
        .map(|r| spine(r).1.len())
        .max()
        .unwrap_or(0);
    let data_arity = checker
        .kinds
        .tycons
        .get(&data_key)
        .map(|dk| super::kinds::split_arrows(dk).0.len())
        .unwrap_or(dd.tyvars.len())
        .max(dd.tyvars.len())
        .max(gadt_arity);
    for d in &dd.deriving {
        for cls in &d.classes {
            let res: TR<Option<Decl>> = (|| {
                let mut inner_cls = cls;
                loop {
                    match inner_cls {
                        Type::Sig(t, _) | Type::Forall { body: t, .. } => inner_cls = t,
                        _ => break,
                    }
                }
                let mut extra_args = Vec::new();
                let mut head_cls = inner_cls;
                while let Type::App(f, a) = head_cls {
                    extra_args.push(a.as_ref().clone());
                    head_cls = f;
                }
                extra_args.reverse();
                let class_qname = match head_cls {
                    Type::Con(q, _) => q.clone(),
                    _ => {
                        return Err(super::TcError {
                            loc: dd.loc,
                            msg: "Cannot derive instance for non-class type".into(),
                        });
                    }
                };
                let name = class_qname.name.clone();
                let cls_key = resolve_class_key(checker, &class_qname);
                if checker.env.synonyms.contains_key(&cls_key) {
                    return Err(super::TcError {
                        loc: dd.loc,
                        msg: format!("Cannot derive instance for type synonym ‘{}’", name),
                    });
                }
                if matches!(name.as_str(), "~" | "~~" | "Coercible") {
                    return Err(super::TcError {
                        loc: dd.loc,
                        msg: format!("Cannot derive instance for ‘{}’", name),
                    });
                }
                // Typeable instances are built directly by the constraint solver for every type
                // constructor; explicit stock/default `deriving Typeable` clauses are no-ops.
                if is_typeable_qname(&checker.module, &class_qname)
                    && matches!(d.strategy, None | Some(Strategy::Stock))
                    && d.via.is_none()
                {
                    return Ok(None);
                }
                // Determine class parameter arity and how many trailing type parameters of `dd`
                // must be eta-dropped (e.g. 1 for Functor/Eq1/Monad, 2 for Bifunctor).
                let mut kind_drop = None;
                if let Some(ck) = checker.kinds.tycons.get(&cls_key) {
                    let (params, res) = super::kinds::split_arrows(ck);
                    if !matches!(
                        res,
                        super::kinds::Kind::Meta(_) | super::kinds::Kind::Gen(_) | super::kinds::Kind::Bound(_)
                    ) && extra_args.len() + 1 != params.len()
                    {
                        return Err(super::TcError {
                            loc: dd.loc,
                            msg: format!("Cannot derive instance for ‘{}’: wrong number of class arguments", name),
                        });
                    }
                    if let Some(target_param) = params.get(extra_args.len()) {
                        kind_drop = Some(super::kinds::split_arrows(target_param).0.len());
                    }
                }
                let stock_drop = if matches!(name.as_str(), "Functor" | "Foldable" | "Traversable" | "Generic1") {
                    1
                } else {
                    0
                };
                let drop_count = kind_drop.unwrap_or(stock_drop);
                if drop_count > data_arity {
                    return Err(super::TcError {
                        loc: dd.loc,
                        msg: format!("Cannot derive ‘{}’ for ‘{}’: too few type parameters", name, dd.name),
                    });
                }
                // Newtype deriving is handled by the dictionary alias in the checker.
                // Generic, Data and Lift are derived the stock way for newtypes too, and when
                // both DeriveAnyClass and GeneralizedNewtypeDeriving are enabled, unannotated
                // non-stock classes default to DeriveAnyClass (matching GHC).
                let skip_newtype =
                    stock_or_anyclass_for_newtype(checker.newtype_deriving, checker.derive_anyclass, &name, dd);
                if d.via.is_some() {
                    return Ok(None);
                }
                let use_newtype = d.strategy == Some(Strategy::Newtype)
                    || (dd.newtype && !skip_newtype && d.strategy.is_none());
                if use_newtype {
                    if !dd.newtype {
                        return Err(super::TcError {
                            loc: dd.loc,
                            msg: format!("Cannot use ‘newtype’ deriving strategy for non-newtype ‘{}’", dd.name),
                        });
                    }
                    if drop_count > 0 && !newtype_eta_reducible(checker, dd, drop_count) {
                        return Err(super::TcError {
                            loc: dd.loc,
                            msg: format!(
                                "Cannot make a derived instance of ‘{} {}’ via GeneralizedNewtypeDeriving: last type parameter cannot be eta-reduced",
                                name, dd.name
                            ),
                        });
                    }
                    return Ok(None);
                }
                if d.strategy == Some(Strategy::Stock) && !is_stock_class(&name) {
                    return Err(super::TcError {
                        loc: dd.loc,
                        msg: format!("Cannot derive stock instance for ‘{}’", name),
                    });
                }
                if dd.cons.is_empty()
                    && !checker.empty_data_deriving
                    && d.strategy != Some(Strategy::Anyclass)
                    && d.via.is_none()
                    && checker.module != "Builtin"
                {
                    return Err(super::TcError {
                        loc: dd.loc,
                        msg: format!(
                            "Can't make a derived instance of ‘{} {}’: ‘{}’ has no data constructors; enable EmptyDataDeriving",
                            name, dd.name, dd.name
                        ),
                    });
                }
                if name == "Lift"
                    && !checker.derive_lift
                    && d.strategy != Some(Strategy::Anyclass)
                    && d.via.is_none()
                {
                    return Err(super::TcError {
                        loc: dd.loc,
                        msg: format!(
                            "Can't make a derived instance of ‘Lift {}’: enable DeriveLift",
                            dd.name
                        ),
                    });
                }
                let derived = match name.as_str() {
                    _ if d.strategy == Some(Strategy::Anyclass) => None,
                    "Eq" => Some(derive_eq(checker, dd)),
                    "Ord" => Some(derive_ord(checker, dd)),
                    "Show" => Some(derive_show(checker, dd)),
                    "Enum" => Some(derive_enum(checker, dd)?),
                    "Bounded" => Some(derive_bounded(checker, dd)?),
                    "Ix" => Some(derive_ix(checker, dd, &class_qname)?),
                    "Read" => Some(derive_read(checker, dd)),
                    "Functor" => Some(derive_functor(checker, dd)?),
                    "Foldable" => Some(derive_foldable(checker, dd)?),
                    "Traversable" => Some(derive_traversable(checker, dd)?),
                    "Lift" => Some(derive_lift(checker, dd)),
                    "Data" => Some(derive_data(checker, dd)),
                    "Generic" => Some(derive_generic(checker, dd, false)),
                    "Generic1" => Some(derive_generic(checker, dd, true)),
                    _ => None,
                };
                if derived.is_none() && d.strategy.is_none() && !checker.derive_anyclass && checker.module != "Builtin" {
                    return Err(super::TcError {
                        loc: dd.loc,
                        msg: format!(
                            "Can't make a derived instance of ‘{} {}’: ‘{}’ is not a stock derivable class",
                            name, dd.name, name
                        ),
                    });
                }
                let inferred_anyclass = d.strategy.is_none() && checker.derive_anyclass
                    && derived.is_none()
                    && !matches!(
                        (name.as_str(), class_qname.qual.as_deref()),
                        ("Ix", Some("GHC.Internal.Ix")) | ("Typeable", Some("GHC.Internal.Data.Typeable.Internal"))
                    );
                let origin = if d.strategy == Some(Strategy::Anyclass) || inferred_anyclass {
                    DERIVED_ANYCLASS_MARK
                } else {
                    DERIVED_MARK
                };
                let mut inst = instance(checker, dd, &class_qname, &extra_args, derived.unwrap_or_default(), drop_count, data_arity);
                if let Decl::Instance(id) = &mut inst {
                    id.overlap = Some(origin.into());
                }
                Ok(Some(inst))
            })();
            match res {
                Ok(Some(inst)) => out.push(inst),
                Ok(None) => {}
                Err(err) => checker.record_error(err),
            }
        }
    }
    Ok(out)
}

/// Resolves a class QName to its qualified key in `checker.env` / `checker.kinds`.
fn resolve_class_key(checker: &Checker, q: &QName) -> String {
    let raw = match &q.qual {
        Some(m) => format!("{m}.{}", q.name),
        None => format!("{}.{}", checker.module, q.name),
    };
    let resolved = checker.resolve_type(&raw);
    if checker.env.classes.contains_key(&resolved)
        || checker.kinds.tycons.contains_key(&resolved)
        || checker.env.synonyms.contains_key(&resolved)
    {
        return resolved;
    }
    raw
}

/// Whether `q` names the built-in `Typeable` class (`GHC.Internal.Data.Typeable.Internal.Typeable`),
/// whose instances are solved directly by the compiler rather than generated via deriving.
pub(super) fn is_typeable_qname(module: &str, q: &QName) -> bool {
    match &q.qual {
        Some(m) => m == "GHC.Internal.Data.Typeable.Internal" && q.name == "Typeable",
        None => module == "GHC.Internal.Data.Typeable.Internal" && q.name == "Typeable",
    }
}

/// Marks generated instances, so that a missing class is not an error for them.
pub const DERIVED_MARK: &str = "derived";
pub(super) const DERIVED_ANYCLASS_MARK: &str = "derived anyclass";

pub fn is_derived(instance: &InstDecl) -> bool {
    matches!(instance.overlap.as_deref(), Some(DERIVED_MARK | DERIVED_ANYCLASS_MARK))
}

/// Whether a newtype derives a class the stock way when no strategy is given. With
/// GeneralizedNewtypeDeriving, GHC derives every class through the representation except those
/// whose stock instance differs (Read, Show) or cannot be coerced (Traversable), and the
/// generic-programming classes. When GeneralizedNewtypeDeriving is disabled, newtypes never
/// implicitly use GND.
pub fn stock_for_newtype(newtype_deriving: bool, name: &str, dd: &DataDecl) -> bool {
    if !newtype_deriving {
        return true;
    }
    if matches!(name, "Generic" | "Generic1" | "Data" | "Lift") {
        return true;
    }
    // A constructor class needs the representation to end in the last parameter (`g p`); a
    // newtype of the parameter itself (`Par1 p = Par1 p`) is derived the stock way.
    matches!(name, "Read" | "Show" | "Traversable") || (is_stock(name) && !eta_reducible(dd, name))
}

/// Whether an unannotated `deriving` clause on a `newtype` should NOT use
/// `GeneralizedNewtypeDeriving` (i.e. it uses `stock` or `anyclass` instead).
///
/// Per GHC's default deriving strategy rules, when both `DeriveAnyClass` and
/// `GeneralizedNewtypeDeriving` are enabled, unannotated non-stock classes default to
/// `DeriveAnyClass` rather than `newtype` deriving (emitting `-Wderiving-defaults` in GHC).
/// Stock-derivable classes retain the existing `stock_for_newtype` rules.
pub(super) fn stock_or_anyclass_for_newtype(
    newtype_deriving: bool,
    derive_anyclass: bool,
    name: &str,
    dd: &DataDecl,
) -> bool {
    if derive_anyclass && !is_stock_class(name) {
        return true;
    }
    stock_for_newtype(newtype_deriving, name, dd)
}

/// Desugars built-in syntactic type applications (`[a]`, `a -> b`, `(a, b)`) into explicit
/// `Type::App` chains at the top level, peeling `Type::Sig`.
pub(super) fn desugar_top_app(t: &Type) -> Type {
    match t {
        Type::Sig(inner, _) => desugar_top_app(inner),
        Type::List(e, l) => Type::App(
            Box::new(Type::Con(QName { qual: Some("Builtin".into()), name: "[]".into() }, *l)),
            e.clone(),
        ),
        Type::Fun(a, r) => {
            let arrow = Type::Con(QName { qual: Some("Builtin".into()), name: "->".into() }, Loc::default());
            Type::App(Box::new(Type::App(Box::new(arrow), a.clone())), r.clone())
        }
        Type::MultFun(m, a, r) => {
            let fun = Type::Con(QName { qual: Some("GHC.Prim".into()), name: "FUN".into() }, Loc::default());
            Type::App(Box::new(Type::App(Box::new(Type::App(Box::new(fun), m.clone())), a.clone())), r.clone())
        }
        Type::Tuple(ts, l) if ts.len() >= 2 => {
            let con = Type::Con(
                QName { qual: Some("Builtin".into()), name: format!("({})", ",".repeat(ts.len() - 1)) },
                *l,
            );
            ts.iter().fold(con, |acc, x| Type::App(Box::new(acc), Box::new(x.clone())))
        }
        other => other.clone(),
    }
}

/// Whether a newtype's representation can be eta-reduced by `drop_count` trailing parameters.
fn newtype_eta_reducible(checker: &Checker, dd: &DataDecl, drop_count: usize) -> bool {
    let Some(c) = dd.cons.first() else { return false };
    let trailing: Vec<String> = if let Some(res) = &c.gadt_result {
        let (_, args) = spine(res);
        if args.len() < drop_count {
            return false;
        }
        let mut names = Vec::with_capacity(drop_count);
        for a in args.iter().rev().take(drop_count) {
            let mut cur = *a;
            while let Type::Sig(inner, _) = cur {
                cur = inner;
            }
            match cur {
                Type::Var(v, _) => names.push(v.clone()),
                _ => return false,
            }
        }
        names
    } else {
        if dd.tyvars.len() < drop_count {
            return false;
        }
        dd.tyvars.iter().rev().take(drop_count).map(|tv| tv.name.clone()).collect()
    };
    let Some(field) = field_types(c).into_iter().next() else { return false };
    let mut rep = expand_synonyms(checker, &field, 0);
    for tv_name in &trailing {
        let cur = desugar_top_app(&rep);
        match cur {
            Type::App(g, a) => {
                let mut arg = a.as_ref();
                while let Type::Sig(inner, _) = arg {
                    arg = inner;
                }
                if matches!(arg, Type::Var(v, _) if v == tv_name) && !mentions(&g, tv_name) {
                    rep = *g;
                } else {
                    return false;
                }
            }
            _ => return false,
        }
    }
    true
}

/// Whether a newtype's representation can stand for it at a constructor class: its field is
/// `g p` with `p` the last parameter, which `g` does not mention. Other classes always can.
fn eta_reducible(dd: &DataDecl, name: &str) -> bool {
    if !matches!(name, "Functor" | "Foldable" | "Traversable") {
        return true;
    }
    let Some(last) = dd.tyvars.last() else { return false };
    let field = dd.cons.first().and_then(|c| field_types(c).into_iter().next());
    match field.map(|f| desugar_top_app(&f)) {
        Some(Type::App(g, a)) => {
            let mut arg = a.as_ref();
            while let Type::Sig(inner, _) = arg {
                arg = inner;
            }
            matches!(arg, Type::Var(v, _) if *v == last.name) && !mentions(&g, &last.name)
        }
        _ => false,
    }
}

/// Classes with a stock derivation (used by `stock_for_newtype` and standalone deriving).
pub fn is_stock(name: &str) -> bool {
    matches!(
        name,
        "Eq" | "Ord" | "Show" | "Enum" | "Bounded" | "Ix" | "Read" | "Functor" | "Foldable" | "Traversable"
    )
}

/// All classes that support the `stock` deriving strategy (including generic/data/lift).
fn is_stock_class(name: &str) -> bool {
    is_stock(name) || matches!(name, "Generic" | "Generic1" | "Data" | "Lift")
}

/// Field types of constructor `c` with any GADT result type variables renamed to match
/// `tyvar_names` (e.g. `InjL :: sym1 a -> (sym1 :+: sym2) a` on `data (sym1 :+: sym2) sig`
/// maps `a -> sig`).
fn gadt_field_types(tyvar_names: &[String], loc: Loc, c: &ConDecl) -> Vec<Type> {
    let raw = field_types(c);
    let Some(res) = &c.gadt_result else {
        return raw;
    };
    let (_, args) = spine(res);
    if args.len() != tyvar_names.len() {
        return raw;
    }
    let mut counts: std::collections::HashMap<&str, usize> = std::collections::HashMap::new();
    for a in &args {
        let mut inner = *a;
        while let Type::Sig(t, _) = inner {
            inner = t;
        }
        if let Type::Var(v, _) = inner {
            *counts.entry(v.as_str()).or_insert(0) += 1;
        }
    }
    let mut pairs: Vec<(&str, Type)> = Vec::new();
    for (a, tv) in args.iter().zip(tyvar_names.iter()) {
        let mut inner = *a;
        while let Type::Sig(t, _) = inner {
            inner = t;
        }
        if let Type::Var(v, _) = inner {
            if v != tv && counts.get(v.as_str()).copied() == Some(1) {
                pairs.push((v.as_str(), Type::Var(tv.clone(), loc)));
            }
        }
    }
    if pairs.is_empty() {
        return raw;
    }
    let map: Vec<(&str, &Type)> = pairs.iter().map(|(k, v)| (*k, v)).collect();
    raw.iter().map(|t| subst_ast_type(t, &map)).collect()
}

/// The type variable in the last parameter position for constructor `c`.
/// For a GADT constructor (`C :: ... -> T ... arg`), returns `Some(v)` only if `arg` is a
/// bare type variable `v`; if `arg` is a non-variable type (e.g. `Int` or `f a`), returns
/// `None` so no fields are mapped/folded/traversed (matching GHC).
fn con_last_param(dd: &DataDecl, c: &ConDecl) -> Option<String> {
    if let Some(res) = &c.gadt_result {
        let (_, args) = spine(res);
        let mut last_arg = *args.last()?;
        while let Type::Sig(inner, _) = last_arg {
            last_arg = inner;
        }
        return match last_arg {
            Type::Var(v, _) => Some(v.clone()),
            _ => None,
        };
    }
    dd.tyvars.last().map(|t| t.name.clone())
}

/// The initial context of a derived instance (refined in `reduce_derived_contexts` once all
/// module instances are registered): a field whose type is headed by a type variable (`f p`)
/// needs the class at that type; any other field needs the class at the variables it mentions
/// (`Tree a` needs `C a`). For constructor classes the variable applied to the last parameter
/// is the one needed.
fn field_context(
    checker: &Checker,
    class: &QName,
    dd: &DataDecl,
    all_tvs: &[String],
    loc: Loc,
    last: Option<&str>,
) -> Vec<Type> {
    let mut out: Vec<Type> = Vec::new();
    let kept: Vec<&str> = if last.is_some() {
        all_tvs[..all_tvs.len().saturating_sub(1)].iter().map(|s| s.as_str()).collect()
    } else {
        all_tvs.iter().map(|s| s.as_str()).collect()
    };
    let self_key = format!("{}.{}", checker.module, dd.name);
    let class_key = resolve_class_key(checker, class);
    for c in &dd.cons {
        if last.is_some() && con_last_param(dd, c).is_none() {
            continue;
        }
        let fields = gadt_field_types(all_tvs, dd.loc, c);
        for t in &fields {
            let mut visited = std::collections::HashSet::new();
            visited.insert(self_key.clone());
            collect_needs(checker, &class_key, t, last, &mut visited, &mut |need: &Type| {
                // Only add constraints mentioning the derived datatype's own parameters
                // (never an existential variable from a nested datatype).
                let mut vs = Vec::new();
                type_vars(need, &mut vs);
                if vs.is_empty() || vs.iter().any(|v| !kept.iter().any(|k| k == v)) {
                    return;
                }
                let item = Type::App(Box::new(Type::Con(class.clone(), loc)), Box::new(need.clone()));
                if !out.contains(&item) {
                    out.push(item);
                }
            });
        }
    }
    out
}

/// Substitutes type variables in surface syntax (used when following a nested datatype's fields
/// during derived context inference).
fn subst_ast_type(t: &Type, map: &[(&str, &Type)]) -> Type {
    match t {
        Type::Var(v, _) => map
            .iter()
            .find(|(k, _)| *k == v.as_str())
            .map(|(_, r)| (*r).clone())
            .unwrap_or_else(|| t.clone()),
        Type::App(f, a) => Type::App(Box::new(subst_ast_type(f, map)), Box::new(subst_ast_type(a, map))),
        Type::Fun(a, b) => Type::Fun(Box::new(subst_ast_type(a, map)), Box::new(subst_ast_type(b, map))),
        Type::MultFun(m, a, b) => Type::MultFun(
            Box::new(subst_ast_type(m, map)),
            Box::new(subst_ast_type(a, map)),
            Box::new(subst_ast_type(b, map)),
        ),
        Type::List(e, l) => Type::List(Box::new(subst_ast_type(e, map)), *l),
        Type::Tuple(ts, l) => Type::Tuple(ts.iter().map(|x| subst_ast_type(x, map)).collect(), *l),
        Type::Sig(x, k) => Type::Sig(Box::new(subst_ast_type(x, map)), k.clone()),
        _ => t.clone(),
    }
}

/// A derived `Generic1` instance needs `Functor f` for each composition `f :.: ..` whose outer
/// functor is headed by a type variable (the conversions map over it).
fn generic1_context(
    checker: &Checker,
    dd: &DataDecl,
    all_tvs: &[String],
    loc: Loc,
    last: Option<&str>,
) -> Vec<Type> {
    fn walk(r: &FieldRep, loc: Loc, out: &mut Vec<Type>) {
        if let FieldRep::Comp(f, inner) = r {
            if matches!(spine(f).0, Type::Var(..)) {
                let functor = QName { qual: Some("GHC.Internal.Base".into()), name: "Functor".into() };
                let item = Type::App(Box::new(Type::Con(functor, loc)), Box::new(f.clone()));
                if !out.contains(&item) {
                    out.push(item);
                }
            }
            walk(inner, loc, out);
        }
    }
    let mut out = Vec::new();
    for c in &dd.cons {
        for t in gadt_field_types(all_tvs, dd.loc, c) {
            walk(&field_rep(checker, &t, last), loc, &mut out);
        }
    }
    out
}

/// The types a derived instance needs the class at, for one field type.
fn collect_needs(
    checker: &Checker,
    class_key: &str,
    t: &Type,
    last: Option<&str>,
    visited: &mut std::collections::HashSet<String>,
    add: &mut dyn FnMut(&Type),
) {
    let mut vars = Vec::new();
    type_vars(t, &mut vars);
    if vars.is_empty() {
        return;
    }
    let expanded = expand_synonyms(checker, t, 0);
    // Lists and tuples are instances of the class at their elements: a list needs what its
    // element needs (`[a]` needs `Show a`), a tuple what each component needs.
    match &expanded {
        Type::Sig(inner, _) => return collect_needs(checker, class_key, inner, last, visited, add),
        Type::List(e, _) => return collect_needs(checker, class_key, e, last, visited, add),
        // A function field (`s -> m (a, s)`): what its argument and result need.
        Type::Fun(a, b) | Type::MultFun(_, a, b) => {
            collect_needs(checker, class_key, a, last, visited, add);
            return collect_needs(checker, class_key, b, last, visited, add);
        }
        Type::Tuple(ts, _) => {
            for x in ts {
                collect_needs(checker, class_key, x, last, visited, add);
            }
            return;
        }
        _ => {}
    }
    let (head, args) = spine(&expanded);
    match (last, head) {
        // Constructor classes: the head variable applied to the last parameter.
        (Some(l), Type::Var(..)) => {
            if let Some(last_arg) = args.last().filter(|a| mentions(a, l)) {
                add(&strip_last(&expanded));
                // The argument is itself a field of the class's kind (`f (g p)` needs `g`).
                collect_needs(checker, class_key, last_arg, last, visited, add);
            }
        }
        (Some(l), Type::Con(q, _)) => {
            // A nested/mutually recursive datatype (`data MLView m a = ConsML a (ML m a)` where
            // `newtype ML m a = ML (m (MLView m a))`) passes its functor requirements through:
            // inspect its fields (guarding against cycles) so `MLView` inherits `Functor m`.
            if args.last().is_some_and(|a| mentions(a, l)) {
                let key = checker.resolve_type(&super::expr::qkey(q));
                // Another module's type with an instance that has a context (ordered-containers'
                // `Ord k => Traversable (OMap k)`): the field needs that instance, whose context
                // the derived instance's is reduced to (see `reduce_derived_contexts`).
                let foreign = !key.starts_with(&format!("{}.", checker.module));
                let has_instance = foreign
                    && checker.env.instances.for_class(class_key).any(|i| {
                        checker.is_instance_visible(i)
                            && !i.ctx.is_empty()
                            && i.head.last().is_some_and(|h| matches!(h.split_apps().0, super::types::Ty::Con(c) if *c == key))
                    });
                if has_instance {
                    add(&strip_last(&expanded));
                } else if let Some((_, inner_dd)) = checker.env.data_decls.get(&key) {
                    if args.len() == inner_dd.tyvars.len() && visited.insert(key) {
                        let map: Vec<(&str, &Type)> = inner_dd
                            .tyvars
                            .iter()
                            .zip(args.iter())
                            .map(|(tv, a)| (tv.name.as_str(), *a))
                            .collect();
                        for c in &inner_dd.cons {
                            for ft in field_types(c) {
                                let sub = subst_ast_type(&ft, &map);
                                collect_needs(checker, class_key, &sub, last, visited, add);
                            }
                        }
                    }
                } else if !visited.contains(&key) {
                    // Forward-declared or opaque type constructor applied to the last parameter:
                    // add the constraint on `T a1 .. a_{k-1}` (e.g. `Functor (P x)` in
                    // `data C x a = C (V (P x a))` when `P` is declared later in the module).
                    add(&strip_last(&expanded));
                }
            }
            for a in args {
                if mentions(a, l) {
                    collect_needs(checker, class_key, a, last, visited, add);
                }
            }
        }
        (Some(l), _) => {
            for a in args {
                if mentions(a, l) {
                    collect_needs(checker, class_key, a, last, visited, add);
                }
            }
        }
        // Ordinary classes: a variable-headed field needs the class at the field itself.
        (None, Type::Var(v, _)) if v.is_empty() => {}
        (None, Type::Var(..)) => add(&expanded),
        (None, _) => {
            if let Type::Var(..) = expanded {
                add(&expanded);
            } else {
                for a in args {
                    collect_needs(checker, class_key, a, last, visited, add);
                }
            }
        }
    }
}

/// The head of a type application and its arguments.
fn spine(t: &Type) -> (&Type, Vec<&Type>) {
    let mut args = Vec::new();
    let mut h = t;
    while let Type::App(f, a) = h {
        args.push(a.as_ref());
        h = f;
    }
    args.reverse();
    (h, args)
}

/// The type applied to everything but its last argument.
fn strip_last(t: &Type) -> Type {
    match t {
        Type::App(f, _) => (**f).clone(),
        other => other.clone(),
    }
}

/// The variables quantified by a GADT constructor, in signature order.
pub(crate) fn con_free_vars(c: &crate::syntax::ast::ConDecl) -> Vec<String> {
    let mut vs = Vec::new();
    for tv in &c.exist {
        if !vs.contains(&tv.name) {
            vs.push(tv.name.clone());
        }
    }
    for p in &c.context {
        type_vars(p, &mut vs);
    }
    match &c.fields {
        ConFields::Positional(fs) => {
            for f in fs {
                type_vars(&f.ty, &mut vs);
                if let Some(m) = &f.mult {
                    type_vars(m, &mut vs);
                }
            }
        }
        ConFields::Record(groups) => {
            for (_, f) in groups {
                type_vars(&f.ty, &mut vs);
                if let Some(m) = &f.mult {
                    type_vars(m, &mut vs);
                }
            }
        }
    }
    if let Some(res) = &c.gadt_result {
        type_vars(res, &mut vs);
    }
    vs
}

/// The type variables mentioned by a type, in order of first occurrence.
pub fn type_vars(t: &Type, out: &mut Vec<String>) {
    match t {
        Type::Var(v, _) => {
            if !out.contains(v) {
                out.push(v.clone());
            }
        }
        Type::Sig(t, _) => type_vars(t, out),
        Type::App(f, a) | Type::Fun(f, a) => {
            type_vars(f, out);
            type_vars(a, out);
        }
        Type::MultFun(m, f, a) => {
            type_vars(f, out);
            type_vars(m, out);
            type_vars(a, out);
        }
        Type::List(e, _) => type_vars(e, out),
        Type::Tuple(ts, _) => ts.iter().for_each(|x| type_vars(x, out)),
        Type::Qual(cs, b) => {
            cs.iter().for_each(|x| type_vars(x, out));
            type_vars(b, out);
        }
        _ => {}
    }
}

/// Builds the instance declaration with an initial context guess (refined by
/// `reduce_derived_contexts` once all module instances are registered).
fn instance(
    checker: &Checker,
    dd: &DataDecl,
    class: &QName,
    extra_args: &[Type],
    decls: Vec<Decl>,
    drop_count: usize,
    data_arity: usize,
) -> Decl {
    let module = checker.module.as_str();
    let loc = dd.loc;
    let all_tvs: Vec<String> = (0..data_arity)
        .map(|i| dd.tyvars.get(i).map(|tv| tv.name.clone()).unwrap_or_else(|| format!("d%{i}")))
        .collect();
    let kept: &[String] = &all_tvs[..all_tvs.len().saturating_sub(drop_count)];
    let head_ty = kept.iter().fold(
        Type::Con(
            QName {
                qual: Some(module.to_string()),
                name: dd.name.clone(),
            },
            loc,
        ),
        |acc, tv| Type::App(Box::new(acc), Box::new(Type::Var(tv.clone(), loc))),
    );
    let cls_app = extra_args.iter().fold(
        Type::Con(class.clone(), loc),
        |acc, a| Type::App(Box::new(acc), Box::new(a.clone())),
    );
    let head = Type::App(Box::new(cls_app), Box::new(head_ty));
    let last = if drop_count == 1 { all_tvs.last().map(|s| s.as_str()) } else { None };
    // A Generic instance needs nothing of its fields' types.
    let mut context = match class.name.as_str() {
        "Generic" => Vec::new(),
        "Generic1" => generic1_context(checker, dd, &all_tvs, loc, last),
        _ if !extra_args.is_empty() || drop_count > 1 => Vec::new(),
        _ => field_context(checker, class, dd, &all_tvs, loc, last),
    };
    // `Data` has `Typeable` as its superclass: each type parameter must be Typeable, as GHC infers.
    if class.name == "Data" {
        for tv in kept {
            let typeable = QName { qual: Some("GHC.Internal.Data.Typeable.Internal".into()), name: "Typeable".into() };
            let item = Type::App(Box::new(Type::Con(typeable, loc)), Box::new(Type::Var(tv.clone(), loc)));
            if !context.contains(&item) {
                context.push(item);
            }
        }
    }
    Decl::Instance(InstDecl {
        overlap: None,
        binders: Vec::new(),
        context,
        head,
        unboxed_head: false,
        decls,
        inlines: Vec::new(),
        loc,
    })
}

/// `(==)`: constructor by constructor, fields compared with `==`.
fn derive_eq(checker: &mut Checker, dd: &DataDecl) -> Vec<Decl> {
    let loc = dd.loc;
    let module = checker.module.clone();
    let mut clauses = Vec::new();
    for c in &dd.cons {
        let n = arity(c);
        let a = fresh_vars(checker, "a", n);
        let b = fresh_vars(checker, "b", n);
        let pa = con_pat(&module, &c.name, a.iter().map(|v| Pat::Var(v.clone(), loc)).collect(), loc);
        let pb = con_pat(&module, &c.name, b.iter().map(|v| Pat::Var(v.clone(), loc)).collect(), loc);
        let mut body: Option<Expr> = None;
        let tys = expanded_field_types(checker, c);
        for (k, (x, y)) in a.iter().zip(&b).enumerate().rev() {
            // Unboxed fields compare with the primitive operations, as GHC derives them.
            let prim = tys.get(k).and_then(prim_ops).map(|(eq, _)| eq);
            let eq = match prim {
                Some(p) => app(
                    Expr::Var(QName { qual: Some("GHC.Types".into()), name: "isTrue#".into() }, loc),
                    vec![app(
                        Expr::Var(QName { qual: Some("GHC.Prim".into()), name: p.into() }, loc),
                        vec![local(x, loc), local(y, loc)],
                    )],
                ),
                None => app(base_var("==", loc), vec![local(x, loc), local(y, loc)]),
            };
            body = Some(match body {
                None => eq,
                Some(rest) => app(base_var("&&", loc), vec![eq, rest]),
            });
        }
        let body = body.unwrap_or_else(|| base_con("True", loc));
        clauses.push(clause(vec![pa, pb], body, loc));
    }
    if dd.cons.len() != 1 {
        clauses.push(clause(
            vec![Pat::Wild(loc), Pat::Wild(loc)],
            if dd.cons.is_empty() { base_con("True", loc) } else { base_con("False", loc) },
            loc,
        ));
    }
    vec![fun("==", clauses, loc)]
}

/// The constructor index of an expression, as an `Int` expression.
/// The constructor index of a value, as a boxed `Int`.
fn tag_of(dd: &DataDecl, module: &str, e: Expr, loc: Loc) -> Expr {
    let boxed = Expr::Con(QName { qual: Some("GHC.Types".into()), name: "I#".into() }, loc);
    app(boxed, vec![tag_of_prim(dd, module, e, loc)])
}

/// The constructor index of a value, as an `Int#`.
fn tag_of_prim(dd: &DataDecl, module: &str, e: Expr, loc: Loc) -> Expr {
    let alts: Vec<Alt> = dd
        .cons
        .iter()
        .enumerate()
        .map(|(i, c)| Alt {
            pat: con_pat(module, &c.name, (0..arity(c)).map(|_| Pat::Wild(loc)).collect(), loc),
            rhs: Rhs {
                // A primitive literal: the tag is compared without needing `Num`.
                body: Body::Plain(Expr::Lit(
                    Lit::Prim(crate::syntax::token::PrimLit::Int(i.to_string())),
                    loc,
                )),
                wheres: Vec::new(),
            },
            loc,
        })
        .collect();
    Expr::Case(Box::new(e), alts, loc)
}

/// `compare`: by constructor index, then field by field.
fn derive_ord(checker: &mut Checker, dd: &DataDecl) -> Vec<Decl> {
    let loc = dd.loc;
    let module = checker.module.clone();
    let x = checker.fresh_name("x");
    let y = checker.fresh_name("y");
    // The tag of `y`, found once before the case on `x`: a case on it in every alternative made
    // the instance quadratic in the number of constructors (SPDX's LicenseId has about 600).
    // `compare` evaluates both arguments in every alternative, so only the order changes.
    let tag_y = checker.fresh_name("tag");
    let mut alts: Vec<Alt> = Vec::new();
    for (index, c) in dd.cons.iter().enumerate() {
        let n = arity(c);
        let a = fresh_vars(checker, "a", n);
        let b = fresh_vars(checker, "b", n);
        let inner = if n == 0 {
            base_con("EQ", loc)
        } else {
            let ftys = expanded_field_types(checker, c);
            let mut cmps: Vec<Expr> = a
                .iter()
                .zip(&b)
                .enumerate()
                .map(|(k, (p, q))| match ftys.get(k).and_then(prim_ops) {
                    Some((eq, lt)) => {
                        // Unboxed fields: equal, less or greater by the primitive operations.
                        let prim = |name: &str| Expr::Var(QName { qual: Some("GHC.Prim".into()), name: name.into() }, loc);
                        let test = |op: &str| {
                            app(
                                Expr::Var(QName { qual: Some("GHC.Types".into()), name: "isTrue#".into() }, loc),
                                vec![app(prim(op), vec![local(p, loc), local(q, loc)])],
                            )
                        };
                        Expr::If(
                            Box::new(test(eq)),
                            Box::new(con_expr("GHC.Types", "EQ", loc)),
                            Box::new(Expr::If(
                                Box::new(test(lt)),
                                Box::new(con_expr("GHC.Types", "LT", loc)),
                                Box::new(con_expr("GHC.Types", "GT", loc)),
                                loc,
                            )),
                            loc,
                        )
                    }
                    None => app(base_var("compare", loc), vec![local(p, loc), local(q, loc)]),
                })
                .collect();
            let mut acc = cmps.pop().expect("at least one field");
            while let Some(prev) = cmps.pop() {
                // case prev of EQ -> acc; r -> r
                let r = checker.fresh_name("r");
                acc = Expr::Case(
                    Box::new(prev),
                    vec![
                        Alt {
                            pat: Pat::Con(QName { qual: Some(defining_module("EQ").into()), name: "EQ".into() }, vec![], loc),
                            rhs: Rhs { body: Body::Plain(acc), wheres: Vec::new() },
                            loc,
                        },
                        Alt {
                            pat: Pat::Var(r.clone(), loc),
                            rhs: Rhs { body: Body::Plain(local(&r, loc)), wheres: Vec::new() },
                            loc,
                        },
                    ],
                    loc,
                );
            }
            acc
        };
        let pat_y = con_pat(&module, &c.name, b.iter().map(|v| Pat::Var(v.clone(), loc)).collect(), loc);
        let pat_x = con_pat(&module, &c.name, a.iter().map(|v| Pat::Var(v.clone(), loc)).collect(), loc);
        // Inner case on y: same constructor compares fields; any other constructor compares tags.
        let same_tag_cmp = Expr::Case(
            Box::new(local(&y, loc)),
            vec![
                Alt {
                    pat: pat_y,
                    rhs: Rhs { body: Body::Plain(inner), wheres: Vec::new() },
                    loc,
                },
                Alt {
                    pat: Pat::Wild(loc),
                    rhs: Rhs {
                        body: Body::Plain(app(
                            base_var("compareInt#", loc),
                            vec![
                                Expr::Lit(Lit::Prim(crate::syntax::token::PrimLit::Int(index.to_string())), loc),
                                // One constructor: `y`'s tag is 0 too (no binding of it).
                                if dd.cons.len() > 1 {
                                    local(&tag_y, loc)
                                } else {
                                    Expr::Lit(Lit::Prim(crate::syntax::token::PrimLit::Int("0".into())), loc)
                                },
                            ],
                        )),
                        wheres: Vec::new(),
                    },
                    loc,
                },
            ],
            loc,
        );
        alts.push(Alt {
            pat: pat_x,
            rhs: Rhs { body: Body::Plain(same_tag_cmp), wheres: Vec::new() },
            loc,
        });
    }
    let body = if dd.cons.is_empty() {
        base_con("EQ", loc)
    } else {
        Expr::Case(Box::new(local(&x, loc)), alts, loc)
    };
    let body = if dd.cons.len() > 1 {
        Expr::Case(
            Box::new(tag_of_prim(dd, &module, local(&y, loc), loc)),
            vec![Alt { pat: Pat::Bang(Box::new(Pat::Var(tag_y, loc)), loc), rhs: Rhs { body: Body::Plain(body), wheres: Vec::new() }, loc }],
            loc,
        )
    } else {
        body
    };
    vec![fun("compare", vec![clause(vec![Pat::Var(x, loc), Pat::Var(y, loc)], body, loc)], loc)]
}

/// `showsPrec`, in GHC's format: prefix constructors parenthesised at precedence 11,
/// records with `{f = v, ...}`, infix constructors at their (default) precedence.
fn derive_show(checker: &mut Checker, dd: &DataDecl) -> Vec<Decl> {
    let loc = dd.loc;
    let module = checker.module.clone();
    let mut clauses = Vec::new();
    for c in &dd.cons {
        let n = arity(c);
        let d = checker.fresh_name("d");
        let a = fresh_vars(checker, "a", n);
        let pat = con_pat(&module, &c.name, a.iter().map(|v| Pat::Var(v.clone(), loc)).collect(), loc);
        let show_arg = |v: &String, prec: i64| app(base_var("showsPrec", loc), vec![int(prec, loc), local(v, loc)]);
        // An unboxed field is shown as its boxed value and a `#`, as GHC does.
        // (Through synonyms: happy's `type Happy_Int = Int#`.) Word# and Double# take `##`.
        let ftys: Vec<Option<(&str, &str)>> = field_types(c)
            .iter()
            .map(|t| {
                let mut tvs: Vec<String> = dd.tyvars.iter().map(|tv| tv.name.clone()).collect();
                match checker.convert_type(t, &mut tvs).ok()? {
                    super::types::Ty::Con(name) => match name.as_str() {
                        "GHC.Prim.Int#" => Some(("I#", "#")),
                        "GHC.Prim.Word#" => Some(("W#", "##")),
                        "GHC.Prim.Char#" => Some(("C#", "#")),
                        "GHC.Prim.Double#" => Some(("D#", "##")),
                        "GHC.Prim.Float#" => Some(("F#", "#")),
                        _ => None,
                    },
                    _ => None,
                }
            })
            .collect();
        let shown_field = |i: usize, prec: i64| -> Expr {
            let v = &a[i];
            match ftys.get(i).copied().flatten() {
                Some((con, hashes)) => compose(
                    vec![
                        // At precedence 0, as GHC shows them (`Reduce -2#`).
                        app(base_var("showsPrec", loc), vec![int(0, loc), app(base_con(con, loc), vec![local(v, loc)])]),
                        app(base_var("showString", loc), vec![text(hashes, loc)]),
                    ],
                    loc,
                ),
                None => show_arg(v, prec),
            }
        };
        let shows_str = |s: &str| app(base_var("showString", loc), vec![text(s, loc)]);
        let body = if n == 0 {
            let name = display_name(&c.name);
            shows_str(&name)
        } else if c.infix && n == 2 && field_names(c).is_empty() {
            // Infix constructor at the default precedence 9.
            let prec = 9;
            let parts = vec![
                shown_field(0, prec + 1),
                app(base_var("showString", loc), vec![text(&format!(" {} ", infix_name(&c.name)), loc)]),
                shown_field(1, prec + 1),
            ];
            app(
                base_var("showParen", loc),
                vec![
                    app(base_var(">", loc), vec![local(&d, loc), int(prec, loc)]),
                    compose(parts, loc),
                ],
            )
        } else {
            let names = field_names(c);
            let mut parts: Vec<Expr> = Vec::new();
            if names.is_empty() {
                parts.push(shows_str(&format!("{} ", display_name(&c.name))));
                for i in 0..a.len() {
                    if i > 0 {
                        parts.push(app(base_var("showChar", loc), vec![ch(' ', loc)]));
                    }
                    parts.push(shown_field(i, 11));
                }
            } else {
                parts.push(shows_str(&format!("{} {{", display_name(&c.name))));
                for (i, f) in names.iter().enumerate() {
                    let label = if i == 0 {
                        format!("{} = ", display_name(f))
                    } else {
                        format!(", {} = ", display_name(f))
                    };
                    parts.push(shows_str(&label));
                    parts.push(shown_field(i, 0));
                }
                parts.push(app(base_var("showChar", loc), vec![ch('}', loc)]));
            }
            let needs_parens = if names.is_empty() { n > 0 } else { true };
            if needs_parens {
                app(
                    base_var("showParen", loc),
                    vec![
                        app(base_var(">=", loc), vec![local(&d, loc), int(11, loc)]),
                        compose(parts, loc),
                    ],
                )
            } else {
                compose(parts, loc)
            }
        };
        clauses.push(clause(vec![Pat::Var(d, loc), pat], body, loc));
    }
    if dd.cons.is_empty() {
        let z = checker.fresh_name("z");
        clauses.push(clause(
            vec![Pat::Wild(loc), Pat::Var(z.clone(), loc)],
            Expr::Case(Box::new(local(&z, loc)), Vec::new(), loc),
            loc,
        ));
    }
    vec![fun("showsPrec", clauses, loc)]
}

/// Operator constructors are shown in parentheses when used prefix.
fn display_name(name: &str) -> String {
    // The unit and tuple constructors are written as themselves: `()`, `(,)`.
    if name.starts_with("(") {
        return name.to_string();
    }
    if is_operator(name) {
        format!("({name})")
    } else {
        name.to_string()
    }
}

/// `Enum` for enumerations: the constructor index is the enumeration index.
fn derive_enum(checker: &mut Checker, dd: &DataDecl) -> TR<Vec<Decl>> {
    let loc = dd.loc;
    let module = checker.module.clone();
    let n = dd.cons.len();
    if n == 0 || dd.cons.iter().any(|c| arity(c) > 0) {
        return Err(super::TcError {
            loc,
            msg: format!(
                "Can't make a derived instance of ‘Enum {}’: ‘{}’ must be an enumeration type",
                dd.name, dd.name
            ),
        });
    }
    let first = con_expr(&module, &dd.cons[0].name, loc);
    let last = con_expr(&module, &dd.cons[n - 1].name, loc);
    let x = checker.fresh_name("x");
    let to_alts: Vec<Alt> = dd
        .cons
        .iter()
        .enumerate()
        .map(|(i, c)| Alt {
            pat: Pat::Lit(Lit::Int(i.to_string()), loc),
            rhs: Rhs { body: Body::Plain(con_expr(&module, &c.name, loc)), wheres: Vec::new() },
            loc,
        })
        .chain(std::iter::once(Alt {
            pat: Pat::Wild(loc),
            rhs: Rhs {
                body: Body::Plain(app(
                    base_var("error", loc),
                    vec![text("toEnum: bad argument", loc)],
                )),
                wheres: Vec::new(),
            },
            loc,
        }))
        .collect();
    let to_enum = fun(
        "toEnum",
        vec![clause(vec![Pat::Var(x.clone(), loc)], Expr::Case(Box::new(local(&x, loc)), to_alts, loc), loc)],
        loc,
    );
    let y = checker.fresh_name("y");
    let from_enum = fun(
        "fromEnum",
        vec![clause(vec![Pat::Var(y.clone(), loc)], tag_of(dd, &module, local(&y, loc), loc), loc)],
        loc,
    );
    let enum_from = fun(
        "enumFrom",
        vec![clause(
            vec![Pat::Var("e%".into(), loc)],
            app(base_var("enumFromTo", loc), vec![local("e%", loc), last.clone()]),
            loc,
        )],
        loc,
    );
    let enum_from_then = fun(
        "enumFromThen",
        vec![clause(
            vec![Pat::Var("a%".into(), loc), Pat::Var("b%".into(), loc)],
            app(
                base_var("enumFromThenTo", loc),
                vec![
                    local("a%", loc),
                    local("b%", loc),
                    Expr::If(
                        Box::new(app(
                            base_var(">=", loc),
                            vec![
                                tag_of(dd, &module, local("b%", loc), loc),
                                tag_of(dd, &module, local("a%", loc), loc),
                            ],
                        )),
                        Box::new(last),
                        Box::new(first),
                        loc,
                    ),
                ],
            ),
            loc,
        )],
        loc,
    );
    Ok(vec![to_enum, from_enum, enum_from, enum_from_then])
}

/// `Bounded`: first and last constructor for enumerations; the single constructor's
/// bounds for a product.
fn derive_bounded(checker: &mut Checker, dd: &DataDecl) -> TR<Vec<Decl>> {
    let loc = dd.loc;
    let module = checker.module.clone();
    if dd.cons.is_empty() {
        return Err(super::TcError {
            loc,
            msg: format!(
                "Can't make a derived instance of ‘Bounded {}’: ‘{}’ has no constructors",
                dd.name, dd.name
            ),
        });
    }
    if dd.cons.iter().all(|c| arity(c) == 0) {
        let first = con_expr(&module, &dd.cons[0].name, loc);
        let last = con_expr(&module, &dd.cons[dd.cons.len() - 1].name, loc);
        return Ok(vec![
            fun("minBound", vec![clause(vec![], first, loc)], loc),
            fun("maxBound", vec![clause(vec![], last, loc)], loc),
        ]);
    }
    if dd.cons.len() == 1 {
        let c = &dd.cons[0];
        let n = arity(c);
        let mk = |bound: &str| {
            app(
                con_expr(&module, &c.name, loc),
                (0..n).map(|_| base_var(bound, loc)).collect(),
            )
        };
        return Ok(vec![
            fun("minBound", vec![clause(vec![], mk("minBound"), loc)], loc),
            fun("maxBound", vec![clause(vec![], mk("maxBound"), loc)], loc),
        ]);
    }
    Err(super::TcError {
        loc,
        msg: format!(
            "Can't make a derived instance of ‘Bounded {}’: ‘{}’ must be an enumeration type or have a single constructor",
            dd.name, dd.name
        ),
    })
}

/// `Ix`: enumerations (via constructor tags) and single-constructor product types (lexicographic).
fn derive_ix(checker: &mut Checker, dd: &DataDecl, class_qname: &QName) -> TR<Vec<Decl>> {
    use crate::syntax::ast::Stmt;
    let loc = dd.loc;
    let module = checker.module.clone();
    let ix_mod = class_qname.qual.as_deref().unwrap_or("GHC.Internal.Ix");
    let ix_var = |m: &str| {
        Expr::Var(
            QName {
                qual: Some(ix_mod.to_string()),
                name: m.to_string(),
            },
            loc,
        )
    };
    if dd.cons.is_empty() {
        return Err(super::TcError {
            loc,
            msg: format!(
                "Can't make a derived instance of ‘Ix {}’: ‘{}’ has no constructors",
                dd.name, dd.name
            ),
        });
    }
    // Single nullary constructor (including GADT constructors like `T :: T Int`):
    // matching the constructor brings any GADT equality constraints into scope.
    if dd.cons.len() == 1 && arity(&dd.cons[0]) == 0 {
        let c = &dd.cons[0];
        let cp = || con_pat(&module, &c.name, Vec::new(), loc);
        let ce = con_expr(&module, &c.name, loc);
        let range_fn = fun(
            "range",
            vec![clause(vec![Pat::Tuple(vec![cp(), cp()], loc)], Expr::List(vec![ce], loc), loc)],
            loc,
        );
        let unsafe_index_fn = fun(
            "unsafeIndex",
            vec![clause(vec![Pat::Tuple(vec![cp(), cp()], loc), cp()], int(0, loc), loc)],
            loc,
        );
        let in_range_fn = fun(
            "inRange",
            vec![clause(vec![Pat::Tuple(vec![cp(), cp()], loc), cp()], base_con("True", loc), loc)],
            loc,
        );
        return Ok(vec![range_fn, unsafe_index_fn, in_range_fn]);
    }
    if dd.cons.iter().all(|c| arity(c) == 0) {
        let l = checker.fresh_name("l");
        let u = checker.fresh_name("u");
        let tag = checker.fresh_name("tag");
        let to_alts: Vec<Alt> = dd
            .cons
            .iter()
            .enumerate()
            .map(|(i, c)| Alt {
                pat: Pat::Lit(Lit::Int(i.to_string()), loc),
                rhs: Rhs { body: Body::Plain(con_expr(&module, &c.name, loc)), wheres: Vec::new() },
                loc,
            })
            .chain(std::iter::once(Alt {
                pat: Pat::Wild(loc),
                rhs: Rhs {
                    body: Body::Plain(app(base_var("error", loc), vec![text("Ix.range: bad tag", loc)])),
                    wheres: Vec::new(),
                },
                loc,
            }))
            .collect();
        let range_body = Expr::ListComp(
            Box::new(Expr::Case(Box::new(local(&tag, loc)), to_alts, loc)),
            vec![vec![Stmt::Bind {
                pat: Pat::Var(tag, loc),
                expr: app(
                    base_var("enumFromTo", loc),
                    vec![
                        tag_of(dd, &module, local(&l, loc), loc),
                        tag_of(dd, &module, local(&u, loc), loc),
                    ],
                ),
                loc,
            }]],
            loc,
        );
        let range_fn = fun(
            "range",
            vec![clause(vec![Pat::Tuple(vec![Pat::Var(l, loc), Pat::Var(u, loc)], loc)], range_body, loc)],
            loc,
        );

        let l2 = checker.fresh_name("l");
        let i2 = checker.fresh_name("i");
        let sub_prim = Expr::Var(QName { qual: Some("GHC.Prim".into()), name: "-#".into() }, loc);
        let boxed_i = Expr::Con(QName { qual: Some("GHC.Types".into()), name: "I#".into() }, loc);
        let unsafe_index_body = app(
            boxed_i,
            vec![app(
                sub_prim,
                vec![
                    tag_of_prim(dd, &module, local(&i2, loc), loc),
                    tag_of_prim(dd, &module, local(&l2, loc), loc),
                ],
            )],
        );
        let unsafe_index_fn = fun(
            "unsafeIndex",
            vec![clause(
                vec![Pat::Tuple(vec![Pat::Var(l2, loc), Pat::Wild(loc)], loc), Pat::Var(i2, loc)],
                unsafe_index_body,
                loc,
            )],
            loc,
        );

        let l3 = checker.fresh_name("l");
        let u3 = checker.fresh_name("u");
        let i3 = checker.fresh_name("i");
        let ti = checker.fresh_name("ti");
        let le_prim = Expr::Var(QName { qual: Some("GHC.Prim".into()), name: "<=#".into() }, loc);
        let is_true = Expr::Var(QName { qual: Some("GHC.Types".into()), name: "isTrue#".into() }, loc);
        let in_range_check = app(
            base_var("&&", loc),
            vec![
                app(
                    is_true.clone(),
                    vec![app(le_prim.clone(), vec![tag_of_prim(dd, &module, local(&l3, loc), loc), local(&ti, loc)])],
                ),
                app(
                    is_true,
                    vec![app(le_prim, vec![local(&ti, loc), tag_of_prim(dd, &module, local(&u3, loc), loc)])],
                ),
            ],
        );
        let in_range_body = Expr::Case(
            Box::new(tag_of_prim(dd, &module, local(&i3, loc), loc)),
            vec![Alt {
                pat: Pat::Bang(Box::new(Pat::Var(ti, loc)), loc),
                rhs: Rhs { body: Body::Plain(in_range_check), wheres: Vec::new() },
                loc,
            }],
            loc,
        );
        let in_range_fn = fun(
            "inRange",
            vec![clause(
                vec![Pat::Tuple(vec![Pat::Var(l3, loc), Pat::Var(u3, loc)], loc), Pat::Var(i3, loc)],
                in_range_body,
                loc,
            )],
            loc,
        );
        return Ok(vec![range_fn, unsafe_index_fn, in_range_fn]);
    }
    if dd.cons.len() == 1 {
        let c = &dd.cons[0];
        let n = arity(c);
        let ls = fresh_vars(checker, "l", n);
        let us = fresh_vars(checker, "u", n);
        let xs = fresh_vars(checker, "x", n);
        let pl = con_pat(&module, &c.name, ls.iter().map(|v| Pat::Var(v.clone(), loc)).collect(), loc);
        let pu = con_pat(&module, &c.name, us.iter().map(|v| Pat::Var(v.clone(), loc)).collect(), loc);
        let quals: Vec<Stmt> = (0..n)
            .map(|k| Stmt::Bind {
                pat: Pat::Var(xs[k].clone(), loc),
                expr: app(
                    ix_var("range"),
                    vec![Expr::Tuple(vec![Some(local(&ls[k], loc)), Some(local(&us[k], loc))], loc)],
                ),
                loc,
            })
            .collect();
        let range_elem = app(
            con_expr(&module, &c.name, loc),
            xs.iter().map(|v| local(v, loc)).collect(),
        );
        let range_fn = fun(
            "range",
            vec![clause(
                vec![Pat::Tuple(vec![pl, pu], loc)],
                Expr::ListComp(Box::new(range_elem), vec![quals], loc),
                loc,
            )],
            loc,
        );

        let ls2 = fresh_vars(checker, "l", n);
        let us2 = fresh_vars(checker, "u", n);
        let is2 = fresh_vars(checker, "i", n);
        let pl2 = con_pat(&module, &c.name, ls2.iter().map(|v| Pat::Var(v.clone(), loc)).collect(), loc);
        let pu2 = con_pat(&module, &c.name, us2.iter().map(|v| Pat::Var(v.clone(), loc)).collect(), loc);
        let pi2 = con_pat(&module, &c.name, is2.iter().map(|v| Pat::Var(v.clone(), loc)).collect(), loc);
        let mut idx_acc = app(
            ix_var("unsafeIndex"),
            vec![
                Expr::Tuple(vec![Some(local(&ls2[0], loc)), Some(local(&us2[0], loc))], loc),
                local(&is2[0], loc),
            ],
        );
        for k in 1..n {
            let pair = Expr::Tuple(vec![Some(local(&ls2[k], loc)), Some(local(&us2[k], loc))], loc);
            let sz = app(ix_var("unsafeRangeSize"), vec![pair.clone()]);
            let idx_k = app(ix_var("unsafeIndex"), vec![pair, local(&is2[k], loc)]);
            idx_acc = app(base_var("+", loc), vec![app(base_var("*", loc), vec![idx_acc, sz]), idx_k]);
        }
        let unsafe_index_fn = fun(
            "unsafeIndex",
            vec![clause(vec![Pat::Tuple(vec![pl2, pu2], loc), pi2], idx_acc, loc)],
            loc,
        );

        let ls3 = fresh_vars(checker, "l", n);
        let us3 = fresh_vars(checker, "u", n);
        let is3 = fresh_vars(checker, "i", n);
        let pl3 = con_pat(&module, &c.name, ls3.iter().map(|v| Pat::Var(v.clone(), loc)).collect(), loc);
        let pu3 = con_pat(&module, &c.name, us3.iter().map(|v| Pat::Var(v.clone(), loc)).collect(), loc);
        let pi3 = con_pat(&module, &c.name, is3.iter().map(|v| Pat::Var(v.clone(), loc)).collect(), loc);
        let mut cond: Option<Expr> = None;
        for k in (0..n).rev() {
            let pair = Expr::Tuple(vec![Some(local(&ls3[k], loc)), Some(local(&us3[k], loc))], loc);
            let check = app(ix_var("inRange"), vec![pair, local(&is3[k], loc)]);
            cond = Some(match cond {
                None => check,
                Some(rest) => app(base_var("&&", loc), vec![check, rest]),
            });
        }
        let in_range_fn = fun(
            "inRange",
            vec![clause(
                vec![Pat::Tuple(vec![pl3, pu3], loc), pi3],
                cond.unwrap_or_else(|| base_con("True", loc)),
                loc,
            )],
            loc,
        );
        return Ok(vec![range_fn, unsafe_index_fn, in_range_fn]);
    }
    Err(super::TcError {
        loc,
        msg: format!(
            "Can't make a derived instance of ‘Ix {}’: ‘{}’ must be an enumeration type or have a single constructor",
            dd.name, dd.name
        ),
    })
}

/// A balanced binary tree over items, as GHC builds the sums and products of a representation: the
/// first half on the left.
fn balanced<T: Clone>(items: &[T], leaf: &dyn Fn(&T) -> Type, node: &dyn Fn(Type, Type) -> Type, empty: Type) -> Type {
    match items.len() {
        0 => empty,
        1 => leaf(&items[0]),
        n => {
            let (l, r) = items.split_at(n / 2);
            node(balanced(l, leaf, node, empty.clone()), balanced(r, leaf, node, empty))
        }
    }
}

/// The injections (L1/R1, false for left) of constructor `i` of `n` in a balanced sum.
fn sum_path(n: usize, i: usize) -> Vec<bool> {
    if n <= 1 {
        return Vec::new();
    }
    let l = n / 2;
    let mut out = Vec::new();
    if i < l {
        out.push(false);
        out.extend(sum_path(l, i));
    } else {
        out.push(true);
        out.extend(sum_path(n - l, i - l));
    }
    out
}

/// How a field is represented by Generic1, relative to the last type parameter `v`: `v` itself
/// (`Par1`), a type not mentioning it (`Rec0`), `f v` (`Rec1 f`), or `f t` where `t` mentions it
/// (`f :.: rep t`, built with `fmap`).
#[derive(Clone)]
enum FieldRep {
    Par,
    /// A field of an unlifted type (`Int#`): `UInt` and friends, with their constructor and field.
    Unlifted(&'static str, &'static str),
    Rec0(Type),
    Rec1(Type),
    Comp(Type, Box<FieldRep>),
}

fn field_rep(checker: &Checker, t: &Type, last: Option<&str>) -> FieldRep {
    let expanded = expand_synonyms(checker, t, 0);
    let mut t = &expanded;
    while let Type::Sig(inner, _) = t {
        t = inner;
    }
    if let Type::Con(q, _) = t {
        let unlifted = match q.name.as_str() {
            "Addr#" => Some(("UAddr", "uAddr#")),
            "Char#" => Some(("UChar", "uChar#")),
            "Double#" => Some(("UDouble", "uDouble#")),
            "Float#" => Some(("UFloat", "uFloat#")),
            "Int#" => Some(("UInt", "uInt#")),
            "Word#" => Some(("UWord", "uWord#")),
            _ => None,
        };
        if let Some((con, sel)) = unlifted {
            return FieldRep::Unlifted(con, sel);
        }
    }
    let Some(v) = last else { return FieldRep::Rec0(t.clone()) };
    if matches!(t, Type::Var(x, _) if x == v) {
        return FieldRep::Par;
    }
    if !mentions(t, v) {
        return FieldRep::Rec0(t.clone());
    }
    // The built-in syntax: `[t]` is `[] t`, `(x, .., t)` is `(,..) x .. t`.
    let desugared;
    let t = match t {
        Type::List(e, l) => {
            desugared = Type::App(Box::new(Type::Con(QName { qual: Some("Builtin".into()), name: "[]".into() }, *l)), e.clone());
            &desugared
        }
        Type::Fun(a, r) => {
            let arrow = Type::Con(QName { qual: Some("Builtin".into()), name: "->".into() }, Loc::default());
            desugared = Type::App(Box::new(Type::App(Box::new(arrow), a.clone())), r.clone());
            &desugared
        }
        Type::Tuple(ts, l) if ts.len() >= 2 => {
            let con = Type::Con(QName { qual: Some("Builtin".into()), name: format!("({})", ",".repeat(ts.len() - 1)) }, *l);
            desugared = ts.iter().fold(con, |acc, x| Type::App(Box::new(acc), Box::new(x.clone())));
            &desugared
        }
        _ => t,
    };
    if let Type::App(f, a) = t {
        if !mentions(f, v) {
            if matches!(a.as_ref(), Type::Var(x, _) if x == v) {
                return FieldRep::Rec1((**f).clone());
            }
            return FieldRep::Comp((**f).clone(), Box::new(field_rep(checker, a, last)));
        }
    }
    // A shape Generic1 cannot represent (the parameter under a function arrow, say): as a constant.
    FieldRep::Rec0(t.clone())
}

/// `Generic` and `Generic1` (DeriveGeneric): `Rep`/`Rep1` with GHC's metadata (`MetaData`,
/// `MetaCons`, `MetaSel`), balanced sums of constructors and products of fields, and the conversions
/// `from`/`to` (`from1`/`to1`).
fn derive_generic(checker: &mut Checker, dd: &DataDecl, one: bool) -> Vec<Decl> {
    let loc = dd.loc;
    let module = checker.module.clone();
    const G: &str = "GHC.Internal.Generics";
    let gty = |n: &str| Type::Con(QName { qual: Some(G.into()), name: n.into() }, loc);
    let prom = |m: &str, n: &str| Type::Con(QName { qual: Some(m.into()), name: format!("'{n}") }, loc);
    let sym = |s: &str| Type::Lit(Lit::Str(s.to_string()), loc);
    let tapp = |f: Type, args: Vec<Type>| args.into_iter().fold(f, |acc, a| Type::App(Box::new(acc), Box::new(a)));
    const PRIM: &[&str] = &["GHC.Types", "GHC.Classes", "GHC.CString", "GHC.Prim", "GHC.Tuple", "GHC.Magic", "GHC.PrimopWrappers"];
    let pkg = if module.starts_with("GHC.Internal.") {
        "ghc-internal"
    } else if PRIM.iter().any(|p| module == *p || module.starts_with(&format!("{p}."))) {
        "ghc-prim"
    } else if module.starts_with("GHC.Num.") {
        "ghc-bignum"
    } else {
        "main"
    };
    let bool_ty = |b: bool| prom("GHC.Types", if b { "True" } else { "False" });
    let tyvar_names: Vec<String> = dd.tyvars.iter().map(|t| t.name.clone()).collect();
    let last: Option<String> = if one { tyvar_names.last().cloned() } else { None };
    fn rep_ty(r: &FieldRep, gty: &dyn Fn(&str) -> Type, tapp: &dyn Fn(Type, Vec<Type>) -> Type) -> Type {
        match r {
            FieldRep::Par => gty("Par1"),
            FieldRep::Unlifted(con, _) => gty(con),
            FieldRep::Rec0(t) => tapp(gty("Rec0"), vec![t.clone()]),
            FieldRep::Rec1(f) => tapp(gty("Rec1"), vec![f.clone()]),
            FieldRep::Comp(f, inner) => tapp(gty(":.:"), vec![f.clone(), rep_ty(inner, gty, tapp)]),
        }
    }
    // Rep
    let con_rep = |c: &ConDecl| -> Type {
        let names = field_names(c);
        let fields = gadt_field_types(&tyvar_names, dd.loc, c);
        let stricts: Vec<bool> = match &c.fields {
            ConFields::Positional(fs) => fs.iter().map(|f| f.strict).collect(),
            ConFields::Record(groups) => groups.iter().flat_map(|(ns, f)| ns.iter().map(move |_| f.strict)).collect(),
        };
        let sels: Vec<(Option<String>, FieldRep, bool)> = fields
            .iter()
            .enumerate()
            .map(|(i, t)| (names.get(i).cloned(), field_rep(checker, t, last.as_deref()), stricts.get(i).copied().unwrap_or(false)))
            .collect();
        let leaf = |(name, r, strict): &(Option<String>, FieldRep, bool)| -> Type {
            let sel_name = match name {
                Some(n) => tapp(prom("GHC.Internal.Maybe", "Just"), vec![sym(n)]),
                None => prom("GHC.Internal.Maybe", "Nothing"),
            };
            let meta = tapp(
                prom(G, "MetaSel"),
                vec![
                    sel_name,
                    prom(G, "NoSourceUnpackedness"),
                    prom(G, if *strict { "SourceStrict" } else { "NoSourceStrictness" }),
                    prom(G, if *strict { "DecidedStrict" } else { "DecidedLazy" }),
                ],
            );
            tapp(gty("S1"), vec![meta, rep_ty(r, &gty, &tapp)])
        };
        let node = |a: Type, b: Type| tapp(gty(":*:"), vec![a, b]);
        let prod = balanced(&sels, &leaf, &node, gty("U1"));
        let symbolic = is_operator(&c.name) && !c.name.starts_with('[') && !c.name.starts_with('(');
        let fixity = if c.infix || symbolic {
            // `:` is infixr 5; other operator constructors are taken as infixl 9.
            let (assoc, prec) = if c.name == ":" { ("RightAssociative", "5") } else { ("LeftAssociative", "9") };
            tapp(prom(G, "InfixI"), vec![prom(G, assoc), Type::Lit(Lit::Int(prec.into()), loc)])
        } else {
            prom(G, "PrefixI")
        };
        let record = matches!(c.fields, ConFields::Record(_));
        let meta = tapp(prom(G, "MetaCons"), vec![sym(&c.name), fixity, bool_ty(record)]);
        tapp(gty("C1"), vec![meta, prod])
    };
    let sum = balanced(&dd.cons, &con_rep, &|a, b| tapp(gty(":+:"), vec![a, b]), gty("V1"));
    // The built-in types are named as GHC names them (GHC.Types.List, GHC.Tuple.Tuple2).
    let (dname, dmodule, dpkg) = if module == "Builtin" {
        let n = if dd.name == "[]" {
            "List".to_string()
        } else if dd.name == "()" {
            "Unit".to_string()
        } else {
            format!("Tuple{}", dd.name.matches(',').count() + 1)
        };
        let m = if dd.name == "[]" { "GHC.Types" } else { "GHC.Tuple" };
        (n, m.to_string(), "ghc-prim")
    } else {
        (dd.name.clone(), module.clone(), pkg)
    };
    let meta = tapp(prom(G, "MetaData"), vec![sym(&dname), sym(&dmodule), sym(dpkg), bool_ty(dd.newtype)]);
    let rep = tapp(gty("D1"), vec![meta, sum]);
    let kept = if one { &dd.tyvars[..dd.tyvars.len().saturating_sub(1)] } else { &dd.tyvars[..] };
    let head = kept.iter().fold(
        Type::Con(QName { qual: Some(module.clone()), name: dd.name.clone() }, loc),
        |acc, tv| Type::App(Box::new(acc), Box::new(Type::Var(tv.name.clone(), loc))),
    );
    let rep_inst = Decl::TypeInstance {
        name: QName { qual: Some(G.into()), name: if one { "Rep1" } else { "Rep" }.into() },
        equation: crate::syntax::ast::TypeEquation { args: vec![head], erased_kind_variables: Vec::new(), rhs: rep, loc },
        loc,
    };
    // The conversions.
    let gcon = |n: &str| QName { qual: Some(G.into()), name: n.into() };
    let gvar = |n: &str| Expr::Var(QName { qual: Some(G.into()), name: n.into() }, loc);
    let fmap = || base_var("fmap", loc);
    // The representation of a field value, and back.
    fn wrap(r: &FieldRep, e: Expr, checker: &mut Checker, loc: Loc, gcon: &dyn Fn(&str) -> QName, fmap: &dyn Fn() -> Expr) -> Expr {
        match r {
            FieldRep::Par => app(Expr::Con(gcon("Par1"), loc), vec![e]),
            FieldRep::Unlifted(con, _) => app(Expr::Con(gcon(con), loc), vec![e]),
            FieldRep::Rec0(_) => app(Expr::Con(gcon("K1"), loc), vec![e]),
            FieldRep::Rec1(_) => app(Expr::Con(gcon("Rec1"), loc), vec![e]),
            FieldRep::Comp(_, inner) => {
                let z = checker.fresh_name("gz");
                let body = wrap(inner, local(&z, loc), checker, loc, gcon, fmap);
                let f = Expr::Lam(vec![Pat::Var(z, loc)], Box::new(body), loc);
                app(Expr::Con(gcon("Comp1"), loc), vec![app(fmap(), vec![f, e])])
            }
        }
    }
    fn unwrap(r: &FieldRep, e: Expr, checker: &mut Checker, loc: Loc, gvar: &dyn Fn(&str) -> Expr, fmap: &dyn Fn() -> Expr) -> Expr {
        match r {
            FieldRep::Par => app(gvar("unPar1"), vec![e]),
            FieldRep::Unlifted(_, sel) => app(gvar(sel), vec![e]),
            FieldRep::Rec0(_) => app(gvar("unK1"), vec![e]),
            FieldRep::Rec1(_) => app(gvar("unRec1"), vec![e]),
            FieldRep::Comp(_, inner) => {
                let z = checker.fresh_name("gz");
                let body = unwrap(inner, local(&z, loc), checker, loc, gvar, fmap);
                let f = Expr::Lam(vec![Pat::Var(z, loc)], Box::new(body), loc);
                app(fmap(), vec![f, app(gvar("unComp1"), vec![e])])
            }
        }
    }
    // The product of the fields' representations: M1 r :*: ..; and its pattern, binding each r.
    fn prod_expr(items: &[Expr], loc: Loc, gcon: &dyn Fn(&str) -> QName) -> Expr {
        match items.len() {
            0 => Expr::Con(gcon("U1"), loc),
            1 => app(Expr::Con(gcon("M1"), loc), vec![items[0].clone()]),
            k => {
                let (l, r) = items.split_at(k / 2);
                app(Expr::Con(gcon(":*:"), loc), vec![prod_expr(l, loc, gcon), prod_expr(r, loc, gcon)])
            }
        }
    }
    fn prod_pat(vars: &[String], loc: Loc, gcon: &dyn Fn(&str) -> QName) -> Pat {
        match vars.len() {
            0 => Pat::Con(gcon("U1"), vec![], loc),
            1 => Pat::Con(gcon("M1"), vec![Pat::Var(vars[0].clone(), loc)], loc),
            k => {
                let (l, r) = vars.split_at(k / 2);
                Pat::Con(gcon(":*:"), vec![prod_pat(l, loc, gcon), prod_pat(r, loc, gcon)], loc)
            }
        }
    }
    let n = dd.cons.len();
    let mut from_alts = Vec::new();
    let mut to_alts = Vec::new();
    for (i, c) in dd.cons.iter().enumerate() {
        let reps: Vec<FieldRep> = gadt_field_types(&tyvar_names, dd.loc, c).iter().map(|t| field_rep(checker, t, last.as_deref())).collect();
        let vars = fresh_vars(checker, "g", reps.len());
        let reprs = fresh_vars(checker, "gr", reps.len());
        let wrapped: Vec<Expr> = reps.iter().zip(&vars).map(|(r, v)| wrap(r, local(v, loc), checker, loc, &gcon, &fmap)).collect();
        let path = sum_path(n, i);
        let mut e = app(Expr::Con(gcon("M1"), loc), vec![prod_expr(&wrapped, loc, &gcon)]);
        let mut p = Pat::Con(gcon("M1"), vec![prod_pat(&reprs, loc, &gcon)], loc);
        for right in path.iter().rev() {
            let inj = if *right { "R1" } else { "L1" };
            e = app(Expr::Con(gcon(inj), loc), vec![e]);
            p = Pat::Con(gcon(inj), vec![p], loc);
        }
        let con_p = con_pat(&module, &c.name, vars.iter().map(|v| Pat::Var(v.clone(), loc)).collect(), loc);
        let args: Vec<Expr> = reps.iter().zip(&reprs).map(|(r, v)| unwrap(r, local(v, loc), checker, loc, &gvar, &fmap)).collect();
        let con_e = app(con_expr(&module, &c.name, loc), args);
        from_alts.push(crate::syntax::ast::Alt { pat: con_p, rhs: Rhs { body: Body::Plain(e), wheres: Vec::new() }, loc });
        to_alts.push(crate::syntax::ast::Alt { pat: p, rhs: Rhs { body: Body::Plain(con_e), wheres: Vec::new() }, loc });
    }
    let x = checker.fresh_name("gx");
    let r = checker.fresh_name("gr");
    let (from_name, to_name) = if one { ("from1", "to1") } else { ("from", "to") };
    let mut out = vec![rep_inst];
    if n == 0 {
        // No constructors: both directions are the empty case.
        let empty = |v: &str| Expr::Case(Box::new(local(v, loc)), Vec::new(), loc);
        out.push(fun(from_name, vec![clause(vec![Pat::Var(x.clone(), loc)], app(Expr::Con(gcon("M1"), loc), vec![empty(&x)]), loc)], loc));
        out.push(fun(to_name, vec![clause(vec![Pat::Con(gcon("M1"), vec![Pat::Var(r.clone(), loc)], loc)], empty(&r), loc)], loc));
        return out;
    }
    let from_body = app(Expr::Con(gcon("M1"), loc), vec![Expr::Case(Box::new(local(&x, loc)), from_alts, loc)]);
    let to_body = Expr::Case(Box::new(local(&r, loc)), to_alts, loc);
    out.push(fun(from_name, vec![clause(vec![Pat::Var(x, loc)], from_body, loc)], loc));
    out.push(fun(to_name, vec![clause(vec![Pat::Con(gcon("M1"), vec![Pat::Var(r, loc)], loc)], to_body, loc)], loc));
    out
}

/// `Data` (DeriveDataTypeable): `gfoldl` and `gunfold` over the fields, `toConstr` and `dataTypeOf`
/// from a `DataType` with one `Constr` per constructor, as GHC derives them.
fn derive_data(checker: &mut Checker, dd: &DataDecl) -> Vec<Decl> {
    let loc = dd.loc;
    let module = checker.module.clone();
    let dd_var = |n: &str| Expr::Var(QName { qual: Some("GHC.Internal.Data.Data".into()), name: n.into() }, loc);
    let dd_con = |n: &str| Expr::Con(QName { qual: Some("GHC.Internal.Data.Data".into()), name: n.into() }, loc);
    let list = |items: Vec<Expr>| Expr::List(items, loc);
    // let ty = mkDataType "M.T" [c1, ..]; ci = mkConstr ty "Ci" [fields] Prefix in body
    let ty_name = checker.fresh_name("ty");
    let con_names: Vec<String> = dd.cons.iter().map(|_| checker.fresh_name("con")).collect();
    let with_tables = |body: Expr| -> Expr {
        let mut decls = vec![fun(
            &ty_name,
            vec![clause(
                vec![],
                app(
                    dd_var("mkDataType"),
                    vec![text(&format!("{module}.{}", dd.name), loc), list(con_names.iter().map(|c| local(c, loc)).collect())],
                ),
                loc,
            )],
            loc,
        )];
        for (c, cn) in dd.cons.iter().zip(&con_names) {
            let fields = list(field_names(c).iter().map(|f| text(f, loc)).collect());
            let fixity = if c.infix || is_operator(&c.name) { dd_con("Infix") } else { dd_con("Prefix") };
            decls.push(fun(
                cn,
                vec![clause(vec![], app(dd_var("mkConstr"), vec![local(&ty_name, loc), text(&c.name, loc), fields, fixity]), loc)],
                loc,
            ));
        }
        Expr::Let(decls, Box::new(body), loc)
    };
    let k = checker.fresh_name("k");
    let z = checker.fresh_name("z");
    // gfoldl k z (C x1 .. xn) = (z C `k` x1) .. `k` xn
    let mut gfoldl = Vec::new();
    for c in &dd.cons {
        let xs = fresh_vars(checker, "x", arity(c));
        let pat = con_pat(&module, &c.name, xs.iter().map(|v| Pat::Var(v.clone(), loc)).collect(), loc);
        let body = xs.iter().fold(app(local(&z, loc), vec![con_expr(&module, &c.name, loc)]), |acc, x| {
            app(local(&k, loc), vec![acc, local(x, loc)])
        });
        gfoldl.push(clause(vec![Pat::Var(k.clone(), loc), Pat::Var(z.clone(), loc), pat], body, loc));
    }
    // gunfold k z c = case constrIndex c of 1 -> k (.. (z C1)); ..
    let cvar = checker.fresh_name("c");
    let alts: Vec<crate::syntax::ast::Alt> = dd
        .cons
        .iter()
        .enumerate()
        .map(|(i, c)| {
            let body = (0..arity(c)).fold(app(local(&z, loc), vec![con_expr(&module, &c.name, loc)]), |acc, _| app(local(&k, loc), vec![acc]));
            let pat = if i + 1 == dd.cons.len() { Pat::Wild(loc) } else { Pat::Lit(Lit::Int((i + 1).to_string()), loc) };
            crate::syntax::ast::Alt { pat, rhs: Rhs { body: Body::Plain(body), wheres: Vec::new() }, loc }
        })
        .collect();
    let gunfold_body = Expr::Case(Box::new(app(dd_var("constrIndex"), vec![local(&cvar, loc)])), alts, loc);
    let gunfold = clause(vec![Pat::Var(k.clone(), loc), Pat::Var(z.clone(), loc), Pat::Var(cvar.clone(), loc)], gunfold_body, loc);
    // toConstr x = case x of C1 {} -> con1; ..
    let xv = checker.fresh_name("x");
    let to_alts: Vec<crate::syntax::ast::Alt> = dd
        .cons
        .iter()
        .zip(&con_names)
        .map(|(c, cn)| crate::syntax::ast::Alt {
            pat: con_pat(&module, &c.name, (0..arity(c)).map(|_| Pat::Wild(loc)).collect(), loc),
            rhs: Rhs { body: Body::Plain(local(cn, loc)), wheres: Vec::new() },
            loc,
        })
        .collect();
    let to_constr = with_tables(Expr::Case(Box::new(local(&xv, loc)), to_alts, loc));
    let data_type_of = with_tables(local(&ty_name, loc));
    let mut out = Vec::new();
    if !dd.cons.is_empty() {
        out.push(fun("gfoldl", gfoldl, loc));
        out.push(fun("gunfold", vec![gunfold], loc));
        out.push(fun("toConstr", vec![clause(vec![Pat::Var(xv, loc)], to_constr, loc)], loc));
    }
    out.push(fun("dataTypeOf", vec![clause(vec![Pat::Wild(loc)], data_type_of, loc)], loc));
    out
}

/// `Lift` (DeriveLift): Template Haskell cannot run yet, so the methods are errors.
/// `lift (C x1 .. xn) = conE 'C `appE` lift x1 .. `appE` lift xn`, and `liftTyped` its
/// coercion, as GHC derives them.
fn derive_lift(checker: &mut Checker, dd: &DataDecl) -> Vec<Decl> {
    let loc = dd.loc;
    let module = checker.module.clone();
    let q = |m: &str, n: &str| Expr::Var(QName { qual: Some(m.into()), name: n.into() }, loc);
    let mut clauses = Vec::new();
    for c in &dd.cons {
        let xs = fresh_vars(checker, "x", arity(c));
        let pat = con_pat(&module, &c.name, xs.iter().map(|v| Pat::Var(v.clone(), loc)).collect(), loc);
        let name = app(
            q("GHC.Internal.TH.Syntax", "mkNameG_d"),
            vec![text("main", loc), text(&module, loc), text(&c.name, loc)],
        );
        let mut body = app(q("GHC.Internal.TH.Lib", "conE"), vec![name]);
        for x in &xs {
            let lifted = app(q("GHC.Internal.TH.Lift", "lift"), vec![local(x, loc)]);
            body = app(q("GHC.Internal.TH.Lib", "appE"), vec![body, lifted]);
        }
        clauses.push(clause(vec![pat], body, loc));
    }
    // A type without constructors has no values to lift.
    if clauses.is_empty() {
        let body = app(q("GHC.Internal.Err", "errorWithoutStackTrace"), vec![text("Void lift", loc)]);
        clauses.push(clause(vec![Pat::Wild(loc)], body, loc));
    }
    let y = checker.fresh_name("y");
    let typed = app(
        q("GHC.Internal.TH.Syntax", "unsafeCodeCoerce"),
        vec![app(q("GHC.Internal.TH.Lift", "lift"), vec![local(&y, loc)])],
    );
    vec![
        fun("lift", clauses, loc),
        fun("liftTyped", vec![clause(vec![Pat::Var(y, loc)], typed, loc)], loc),
    ]
}

/// `readsPrec`: each constructor is read by a list comprehension over `lex` tokens and
/// `readsPrec 11` for its arguments; the alternatives are concatenated.
fn derive_read(checker: &mut Checker, dd: &DataDecl) -> Vec<Decl> {
    use crate::syntax::ast::Stmt;
    let loc = dd.loc;
    let d = checker.fresh_name("d");
    let s = checker.fresh_name("s");
    let module = checker.module.clone();
    let mut alts: Vec<Expr> = Vec::new();
    for c in &dd.cons {
        let n = arity(c);
        let names = field_names(c);
        let is_record = !names.is_empty();
        let args = fresh_vars(checker, "a", n);
        // Each alternative is `readParen cond (\r -> [ (value, rest) | quals ]) s`, so that
        // records (precedence 11) and nullary constructors get their own parenthesis rule.
        let r = checker.fresh_name("r");
        let mut quals: Vec<Stmt> = Vec::new();
        let mut cur = r.clone();
        let infix = c.infix && n == 2 && !is_record;
        if infix {
            // `a op b` at precedence 9: operands are read at precedence 10.
            read_value(checker, &mut quals, &mut cur, &args[0], 10, loc);
            if is_operator(&c.name) {
                read_token(checker, &mut quals, &mut cur, &c.name, loc);
            } else {
                read_token(checker, &mut quals, &mut cur, "`", loc);
                read_token(checker, &mut quals, &mut cur, &c.name, loc);
                read_token(checker, &mut quals, &mut cur, "`", loc);
            }
            read_value(checker, &mut quals, &mut cur, &args[1], 10, loc);
        } else if is_record {
            read_con_name(checker, &mut quals, &mut cur, &c.name, loc);
            read_token(checker, &mut quals, &mut cur, "{", loc);
            for (i, (fname, a)) in names.iter().zip(&args).enumerate() {
                if i > 0 {
                    read_token(checker, &mut quals, &mut cur, ",", loc);
                }
                read_con_name(checker, &mut quals, &mut cur, fname, loc);
                read_token(checker, &mut quals, &mut cur, "=", loc);
                read_value(checker, &mut quals, &mut cur, a, 0, loc);
            }
            read_token(checker, &mut quals, &mut cur, "}", loc);
        } else {
            read_con_name(checker, &mut quals, &mut cur, &c.name, loc);
            for a in &args {
                read_value(checker, &mut quals, &mut cur, a, 11, loc);
            }
        }
        let value = args
            .iter()
            .fold(con_expr(&module, &c.name, loc), |acc, a| app(acc, vec![local(a, loc)]));
        let body = Expr::Tuple(vec![Some(value), Some(local(&cur, loc))], loc);
        let lc = Expr::ListComp(Box::new(body), vec![quals], loc);
        let cond = if infix {
            app(base_var(">", loc), vec![local(&d, loc), int(9, loc)])
        } else if is_record {
            app(base_var(">", loc), vec![local(&d, loc), int(11, loc)])
        } else if n > 0 {
            app(base_var(">", loc), vec![local(&d, loc), int(10, loc)])
        } else {
            app(base_var("not", loc), vec![base_var("otherwise", loc)])
        };
        let lam = Expr::Lam(vec![Pat::Var(r, loc)], Box::new(lc), loc);
        alts.push(app(
            base_var("readParen", loc),
            vec![cond, lam, local(&s, loc)],
        ));
    }
    let all = alts
        .into_iter()
        .rev()
        .fold(Expr::List(vec![], loc), |acc, alt| app(base_var("++", loc), vec![alt, acc]));
    vec![fun(
        "readsPrec",
        vec![clause(vec![Pat::Var(d, loc), Pat::Var(s, loc)], all, loc)],
        loc,
    )]
}

/// Adds a generator that consumes the lexeme `tok` from the input `cur`.
fn read_token(checker: &mut Checker, quals: &mut Vec<crate::syntax::ast::Stmt>, cur: &mut String, tok: &str, loc: Loc) {
    use crate::syntax::ast::Stmt;
    let next = checker.fresh_name("s");
    quals.push(Stmt::Bind {
        pat: Pat::Tuple(
            vec![Pat::Lit(Lit::Str(tok.to_string()), loc), Pat::Var(next.clone(), loc)],
            loc,
        ),
        expr: app(base_var("lex", loc), vec![local(cur, loc)]),
        loc,
    });
    *cur = next;
}

/// Consumes a constructor or field name as written by `show`: operators are parenthesised,
/// and MagicHash identifiers (`T1#`, `MkT#`, `runT#`) are split at their trailing `#` run
/// because `Prelude.lex` lexes `#` as a separate symbol token.
fn read_con_name(
    checker: &mut Checker,
    quals: &mut Vec<crate::syntax::ast::Stmt>,
    cur: &mut String,
    name: &str,
    loc: Loc,
) {
    if is_operator(name) {
        read_token(checker, quals, cur, "(", loc);
        read_token(checker, quals, cur, name, loc);
        read_token(checker, quals, cur, ")", loc);
    } else {
        let base = name.trim_end_matches('#');
        if !base.is_empty() && base.len() < name.len() {
            read_token(checker, quals, cur, base, loc);
            read_token(checker, quals, cur, &name[base.len()..], loc);
        } else {
            read_token(checker, quals, cur, name, loc);
        }
    }
}

/// An infix constructor as `show` writes it: operators bare, identifiers in backticks.
fn infix_name(name: &str) -> String {
    if is_operator(name) {
        name.to_string()
    } else {
        format!("`{name}`")
    }
}

/// Adds a generator that reads one value of type `var`'s type at precedence `prec`.
fn read_value(
    checker: &mut Checker,
    quals: &mut Vec<crate::syntax::ast::Stmt>,
    cur: &mut String,
    var: &str,
    prec: i64,
    loc: Loc,
) {
    use crate::syntax::ast::Stmt;
    let next = checker.fresh_name("s");
    quals.push(Stmt::Bind {
        pat: Pat::Tuple(vec![Pat::Var(var.to_string(), loc), Pat::Var(next.clone(), loc)], loc),
        expr: app(base_var("readsPrec", loc), vec![int(prec, loc), local(cur, loc)]),
        loc,
    });
    *cur = next;
}

// ----- constructor classes: Functor, Foldable, Traversable --------------------------

/// The equality and less-than primitives of an unboxed field type.
fn prim_ops(t: &Type) -> Option<(&'static str, &'static str)> {
    match t {
        Type::Sig(inner, _) => prim_ops(inner),
        Type::Con(q, _) => match q.name.as_str() {
            "Int#" => Some(("==#", "<#")),
            "Int8#" => Some(("eqInt8#", "ltInt8#")),
            "Int16#" => Some(("eqInt16#", "ltInt16#")),
            "Int32#" => Some(("eqInt32#", "ltInt32#")),
            "Int64#" => Some(("eqInt64#", "ltInt64#")),
            "Word#" => Some(("eqWord#", "ltWord#")),
            "Word8#" => Some(("eqWord8#", "ltWord8#")),
            "Word16#" => Some(("eqWord16#", "ltWord16#")),
            "Word32#" => Some(("eqWord32#", "ltWord32#")),
            "Word64#" => Some(("eqWord64#", "ltWord64#")),
            "Char#" => Some(("eqChar#", "ltChar#")),
            "Addr#" => Some(("eqAddr#", "ltAddr#")),
            "Double#" => Some(("==##", "<##")),
            "Float#" => Some(("eqFloat#", "ltFloat#")),
            _ => None,
        },
        _ => None,
    }
}

/// The field types of a constructor, in order.
pub(super) fn field_types(c: &ConDecl) -> Vec<Type> {
    match &c.fields {
        ConFields::Positional(fs) => fs.iter().map(|f| f.ty.clone()).collect(),
        ConFields::Record(groups) => groups
            .iter()
            .flat_map(|(ns, f)| ns.iter().map(move |_| f.ty.clone()))
            .collect(),
    }
}

/// A constructor's field types with type synonyms expanded, for the derivations that follow a
/// field's structure (Functor, Foldable, Traversable): `[LFormula a]` with
/// `type LFormula a = Located String (Formula a)` maps inside the `Located`.
fn expanded_field_types(checker: &Checker, c: &ConDecl) -> Vec<Type> {
    field_types(c).iter().map(|t| expand_synonyms(checker, t, 0)).collect()
}

pub(super) fn expand_synonyms(checker: &Checker, t: &Type, depth: usize) -> Type {
    if depth > 50 {
        return t.clone();
    }
    let mut head = t;
    let mut args: Vec<&Type> = Vec::new();
    while let Type::App(f, x) = head {
        args.push(x);
        head = f;
    }
    args.reverse();
    if let Type::Con(q, _) = head {
        let key = checker.resolve_type(&super::expr::qkey(q));
        if let Some(syn) = checker.env.synonyms.get(&key) {
            let n = syn.nparams as usize;
            if args.len() >= n {
                let params: Vec<Type> = args[..n].iter().map(|a| (*a).clone()).collect();
                if let Some(rhs) = ty_to_ast(&syn.rhs, &params) {
                    let whole = args[n..].iter().fold(rhs, |acc, a| Type::App(Box::new(acc), Box::new((*a).clone())));
                    return expand_synonyms(checker, &whole, depth + 1);
                }
            }
        }
    }
    let go = |x: &Type| Box::new(expand_synonyms(checker, x, depth + 1));
    match t {
        Type::App(f, x) => Type::App(go(f), go(x)),
        Type::Fun(a, b) => Type::Fun(go(a), go(b)),
        Type::MultFun(m, a, b) => Type::MultFun(go(m), go(a), go(b)),
        Type::List(e, l) => Type::List(go(e), *l),
        Type::Tuple(ts, l) => Type::Tuple(ts.iter().map(|x| expand_synonyms(checker, x, depth + 1)).collect(), *l),
        Type::Sig(x, k) => Type::Sig(go(x), k.clone()),
        _ => t.clone(),
    }
}

/// A checked type (a synonym's right-hand side) as syntax, its parameters `Gen(i)` being
/// `params[i]`. None for what syntax cannot say here (unification variables).
fn ty_to_ast(t: &Ty, params: &[Type]) -> Option<Type> {
    let loc = Loc::default();
    let (head, args) = t.split_apps();
    let args: Vec<Type> = args.into_iter().map(|a| ty_to_ast(a, params)).collect::<Option<_>>()?;
    let con = match head {
        Ty::Gen(i) => params.get(*i as usize)?.clone(),
        Ty::Con(c) if c == super::types::ARROW && args.len() == 2 => {
            return Some(Type::Fun(Box::new(args[0].clone()), Box::new(args[1].clone())));
        }
        Ty::Con(c) if c == super::types::FUN && args.len() == 3 => {
            return Some(Type::MultFun(
                Box::new(args[0].clone()),
                Box::new(args[1].clone()),
                Box::new(args[2].clone()),
            ));
        }
        Ty::Con(c) if c == super::types::LIST && args.len() == 1 => return Some(Type::List(Box::new(args[0].clone()), loc)),
        Ty::Con(c) if c.starts_with("Builtin.(,") && c.len() - "Builtin.()".len() + 1 == args.len() => {
            return Some(Type::Tuple(args, loc));
        }
        Ty::Con(c) => {
            let q = match global_split(c) {
                Some((m, n)) => QName { qual: Some(m.to_string()), name: n.to_string() },
                None => QName::unqual(c.clone()),
            };
            Type::Con(q, loc)
        }
        _ => return None,
    };
    Some(args.into_iter().fold(con, |acc, a| Type::App(Box::new(acc), Box::new(a))))
}

/// A global name's module and occurrence (`GHC.Types.Int`, `GHC.Base.:|`).
fn global_split(c: &str) -> Option<(&str, &str)> {
    let mut start = 0;
    while let Some(dot) = c[start..].find('.').map(|i| i + start) {
        let rest = &c[dot + 1..];
        // The occurrence: what follows the last dot that a module component's capital follows.
        if !rest.starts_with(|ch: char| ch.is_ascii_uppercase()) || !rest.contains('.') {
            return if dot > 0 && !rest.is_empty() { Some((&c[..dot], rest)) } else { None };
        }
        start = dot + 1;
    }
    None
}

/// Whether a type mentions a type variable.
pub(super) fn mentions(t: &Type, v: &str) -> bool {
    match t {
        Type::Var(n, _) => n == v,
        Type::App(f, a) | Type::Fun(f, a) => mentions(f, v) || mentions(a, v),
        Type::MultFun(m, f, a) => mentions(m, v) || mentions(f, v) || mentions(a, v),
        Type::List(e, _) => mentions(e, v),
        Type::Tuple(ts, _) => ts.iter().any(|x| mentions(x, v)),
        Type::Sig(x, _) => mentions(x, v),
        Type::Forall { binders: bs, body, .. } => !bs.iter().any(|b| b.name == v) && mentions(body, v),
        Type::Qual(ctx, body) => ctx.iter().any(|c| mentions(c, v)) || mentions(body, v),
        _ => false,
    }
}

fn pat_con(module: &str, c: &ConDecl, vars: Vec<String>, loc: Loc) -> Pat {
    con_pat(module, &c.name, vars.into_iter().map(|v| Pat::Var(v, loc)).collect(), loc)
}

/// Extracts element types from a fully-applied prefix tuple constructor (e.g. `(,) a b`).
fn prefix_tuple_args(t: &Type) -> Option<Vec<Type>> {
    let (head, args) = spine(t);
    let Type::Con(q, _) = head else { return None };
    let n = &q.name;
    if n.starts_with('(')
        && n.ends_with(')')
        && n.len() >= 3
        && n[1..n.len() - 1].bytes().all(|b| b == b',')
        && args.len() == n.len() - 1
    {
        return Some(args.into_iter().cloned().collect());
    }
    None
}

/// The argument of `m` for a field of type `t`: a function mapping `t[a]` to `t[b]` through
/// `f`, or `Ok(None)` when the field does not mention the last parameter.
fn map_fn(checker: &mut Checker, t: &Type, last: &str, f: &str, loc: Loc) -> TR<Option<Expr>> {
    if !mentions(t, last) {
        return Ok(None);
    }
    if let Some(ts) = prefix_tuple_args(t) {
        return map_fn(checker, &Type::Tuple(ts, loc), last, f, loc);
    }
    match t {
        Type::Sig(inner, _) => map_fn(checker, inner, last, f, loc),
        Type::Var(n, _) if n == last => Ok(Some(local(f, loc))),
        // A polymorphic field (`forall m. Monad m => StateT s m a`): mapped at each instance;
        // the constructor's argument is checked at the polymorphic type again.
        Type::Forall { body, .. } | Type::Qual(_, body) => map_fn(checker, body, last, f, loc),
        Type::App(g, arg) => {
            if mentions(g, last) {
                return Err(super::TcError {
                    loc,
                    msg: format!(
                        "Can't make a derived instance of ‘Functor’: type parameter ‘{}’ cannot be used in this position",
                        last
                    ),
                });
            }
            let Some(inner) = map_fn(checker, arg, last, f, loc)? else {
                return Ok(None);
            };
            Ok(Some(app(base_var("fmap", loc), vec![inner])))
        }
        Type::List(e, _) => {
            let Some(inner) = map_fn(checker, e, last, f, loc)? else {
                return Ok(None);
            };
            Ok(Some(app(base_var("fmap", loc), vec![inner])))
        }
        Type::Tuple(ts, _) => {
            let names = fresh_vars(checker, "t", ts.len());
            let mut comps = Vec::new();
            for (ty, n) in ts.iter().zip(&names) {
                comps.push(match map_fn(checker, ty, last, f, loc)? {
                    Some(m) => app(m, vec![local(n, loc)]),
                    None => local(n, loc),
                });
            }
            let pat = Pat::Tuple(names.iter().map(|n| Pat::Var(n.clone(), loc)).collect(), loc);
            Ok(Some(Expr::Lam(vec![pat], Box::new(Expr::Tuple(comps.into_iter().map(Some).collect(), loc)), loc)))
        }
        // A function: its argument mapped back (`co_map_fn`), its result forward. The parameter
        // in an argument's argument (`(a -> f b) -> f t`, profunctors' `Baz`) is covariant again.
        Type::Fun(a, b) | Type::MultFun(_, a, b) => {
            let g = checker.fresh_name("g");
            let x = checker.fresh_name("x");
            let arg = match co_map_fn(checker, a, last, f, loc)? {
                Some(c) => app(c, vec![local(&x, loc)]),
                None => local(&x, loc),
            };
            let call = app(local(&g, loc), vec![arg]);
            let body = match map_fn(checker, b, last, f, loc)? {
                Some(m) => app(m, vec![call]),
                None => call,
            };
            Ok(Some(Expr::Lam(vec![Pat::Var(g, loc)], Box::new(Expr::Lam(vec![Pat::Var(x, loc)], Box::new(body), loc)), loc)))
        }
        _ => Err(super::TcError {
            loc,
            msg: format!(
                "Can't make a derived instance of ‘Functor’: unsupported occurrence of type parameter ‘{}’",
                last
            ),
        }),
    }
}

/// The contravariant counterpart of `map_fn`: for a type in which the last parameter occurs only
/// contravariantly (an argument of a function), a function from `t[b]` back to `t[a]` through
/// `f :: a -> b`; `Ok(None)` when the type does not mention the parameter.
fn co_map_fn(checker: &mut Checker, t: &Type, last: &str, f: &str, loc: Loc) -> TR<Option<Expr>> {
    if !mentions(t, last) {
        return Ok(None);
    }
    if let Some(ts) = prefix_tuple_args(t) {
        return co_map_fn(checker, &Type::Tuple(ts, loc), last, f, loc);
    }
    match t {
        Type::Sig(inner, _) => co_map_fn(checker, inner, last, f, loc),
        Type::Var(n, _) if n == last => Err(super::TcError {
            loc,
            msg: format!(
                "Can't make a derived instance of ‘Functor’: type parameter ‘{}’ occurs contravariantly",
                last
            ),
        }),
        Type::Forall { body, .. } | Type::Qual(_, body) => co_map_fn(checker, body, last, f, loc),
        // `h :: A[b] -> B[b]` becomes `\x -> co_B (h (map_A x)) :: A[a] -> B[a]`.
        Type::Fun(a, b) | Type::MultFun(_, a, b) => {
            let h = checker.fresh_name("h");
            let x = checker.fresh_name("x");
            let arg = match map_fn(checker, a, last, f, loc)? {
                Some(m) => app(m, vec![local(&x, loc)]),
                None => local(&x, loc),
            };
            let call = app(local(&h, loc), vec![arg]);
            let body = match co_map_fn(checker, b, last, f, loc)? {
                Some(c) => app(c, vec![call]),
                None => call,
            };
            Ok(Some(Expr::Lam(vec![Pat::Var(h, loc)], Box::new(Expr::Lam(vec![Pat::Var(x, loc)], Box::new(body), loc)), loc)))
        }
        Type::App(g, arg) => {
            if mentions(g, last) {
                return Err(super::TcError {
                    loc,
                    msg: format!(
                        "Can't make a derived instance of ‘Functor’: type parameter ‘{}’ cannot be used in this position",
                        last
                    ),
                });
            }
            let Some(inner) = co_map_fn(checker, arg, last, f, loc)? else {
                return Ok(None);
            };
            Ok(Some(app(base_var("fmap", loc), vec![inner])))
        }
        Type::List(e, _) => {
            let Some(inner) = co_map_fn(checker, e, last, f, loc)? else {
                return Ok(None);
            };
            Ok(Some(app(base_var("fmap", loc), vec![inner])))
        }
        Type::Tuple(ts, _) => {
            let names = fresh_vars(checker, "t", ts.len());
            let mut comps = Vec::new();
            for (ty, n) in ts.iter().zip(&names) {
                comps.push(match co_map_fn(checker, ty, last, f, loc)? {
                    Some(m) => app(m, vec![local(n, loc)]),
                    None => local(n, loc),
                });
            }
            let pat = Pat::Tuple(names.iter().map(|n| Pat::Var(n.clone(), loc)).collect(), loc);
            Ok(Some(Expr::Lam(vec![pat], Box::new(Expr::Tuple(comps.into_iter().map(Some).collect(), loc)), loc)))
        }
        _ => Err(super::TcError {
            loc,
            msg: format!(
                "Can't make a derived instance of ‘Functor’: type parameter ‘{}’ occurs contravariantly",
                last
            ),
        }),
    }
}

fn derive_functor(checker: &mut Checker, dd: &DataDecl) -> TR<Vec<Decl>> {
    let loc = dd.loc;
    let module = checker.module.clone();
    let mut clauses = Vec::new();
    for c in &dd.cons {
        let f = checker.fresh_name("f");
        let ftys = expanded_field_types(checker, c);
        let xs = fresh_vars(checker, "x", ftys.len());
        let last = con_last_param(dd, c);
        let mut args = Vec::new();
        for (t, x) in ftys.iter().zip(&xs) {
            args.push(match last.as_deref() {
                Some(l) => match map_fn(checker, t, l, &f, loc)? {
                    Some(m) => app(m, vec![local(x, loc)]),
                    None => local(x, loc),
                },
                None => local(x, loc),
            });
        }
        let body = args.into_iter().fold(con_expr(&module, &c.name, loc), |acc, a| app(acc, vec![a]));
        clauses.push(clause(vec![Pat::Var(f, loc), pat_con(&module, c, xs, loc)], body, loc));
    }
    if dd.cons.is_empty() {
        let z = checker.fresh_name("z");
        clauses.push(clause(
            vec![Pat::Wild(loc), Pat::Var(z.clone(), loc)],
            Expr::Case(Box::new(local(&z, loc)), Vec::new(), loc),
            loc,
        ));
    }
    Ok(vec![fun("fmap", clauses, loc)])
}

/// `foldr`-style folding of a field of type `t` into an accumulator.
fn fold_expr(checker: &mut Checker, t: &Type, last: &str, f: &str, x: Expr, acc: Expr, loc: Loc) -> TR<Expr> {
    if !mentions(t, last) {
        return Ok(acc);
    }
    if let Some(ts) = prefix_tuple_args(t) {
        return fold_expr(checker, &Type::Tuple(ts, loc), last, f, x, acc, loc);
    }
    match t {
        Type::Sig(inner, _) => fold_expr(checker, inner, last, f, x, acc, loc),
        Type::Forall { body, .. } | Type::Qual(_, body) => fold_expr(checker, body, last, f, x, acc, loc),
        Type::Var(n, _) if n == last => Ok(app(local(f, loc), vec![x, acc])),
        Type::App(g, arg) => {
            if mentions(g, last) {
                return Err(super::TcError {
                    loc,
                    msg: format!(
                        "Can't make a derived instance of ‘Foldable’: type parameter ‘{}’ cannot be used in this position",
                        last
                    ),
                });
            }
            fold_inner(checker, arg, last, f, x, acc, loc)
        }
        Type::List(e, _) => fold_inner(checker, e, last, f, x, acc, loc),
        // A tuple: its components folded right to left (`(\(t1, t2) -> f1 t1 (f2 t2 acc)) x`).
        Type::Tuple(ts, _) => {
            let names = fresh_vars(checker, "t", ts.len());
            let mut body = acc;
            for (ty, n) in ts.iter().zip(&names).rev() {
                body = fold_expr(checker, ty, last, f, local(n, loc), body, loc)?;
            }
            let pat = Pat::Tuple(names.iter().map(|n| Pat::Var(n.clone(), loc)).collect(), loc);
            Ok(app(Expr::Lam(vec![pat], Box::new(body), loc), vec![x]))
        }
        _ => Err(super::TcError {
            loc,
            msg: format!(
                "Can't make a derived instance of ‘Foldable’: type parameter ‘{}’ cannot be used in this position",
                last
            ),
        }),
    }
}

fn fold_inner(checker: &mut Checker, arg: &Type, last: &str, f: &str, x: Expr, acc: Expr, loc: Loc) -> TR<Expr> {
    let y = checker.fresh_name("y");
    let a2 = checker.fresh_name("acc");
    let step = fold_expr(checker, arg, last, f, local(&y, loc), local(&a2, loc), loc)?;
    let lam = Expr::Lam(vec![Pat::Var(y, loc), Pat::Var(a2, loc)], Box::new(step), loc);
    // The class method (`Base.foldr` is the list function of GHC.Base).
    let foldr = Expr::Var(QName { qual: Some("GHC.Internal.Data.Foldable".into()), name: "foldr".into() }, loc);
    Ok(app(foldr, vec![lam, acc, x]))
}

fn derive_foldable(checker: &mut Checker, dd: &DataDecl) -> TR<Vec<Decl>> {
    let loc = dd.loc;
    let module = checker.module.clone();
    let mut clauses = Vec::new();
    for c in &dd.cons {
        let f = checker.fresh_name("f");
        let z = checker.fresh_name("z");
        let ftys = expanded_field_types(checker, c);
        let xs = fresh_vars(checker, "x", ftys.len());
        let last = con_last_param(dd, c);
        let mut acc = local(&z, loc);
        if let Some(l) = last.as_deref() {
            for (t, x) in ftys.iter().zip(&xs).rev() {
                acc = fold_expr(checker, t, l, &f, local(x, loc), acc, loc)?;
            }
        }
        clauses.push(clause(
            vec![Pat::Var(f, loc), Pat::Var(z, loc), pat_con(&module, c, xs, loc)],
            acc,
            loc,
        ));
    }
    if dd.cons.is_empty() {
        clauses.push(clause(vec![Pat::Wild(loc), Pat::Var("z%".into(), loc), Pat::Wild(loc)], local("z%", loc), loc));
    }
    Ok(vec![fun("foldr", clauses, loc)])
}

/// `traverse` of a field of type `t`: an applicative action producing the new field.
fn trav_expr(checker: &mut Checker, t: &Type, last: &str, f: &str, x: Expr, loc: Loc) -> TR<Expr> {
    if !mentions(t, last) {
        return Ok(app(base_var("pure", loc), vec![x]));
    }
    if let Some(ts) = prefix_tuple_args(t) {
        return trav_expr(checker, &Type::Tuple(ts, loc), last, f, x, loc);
    }
    match t {
        Type::Sig(inner, _) => trav_expr(checker, inner, last, f, x, loc),
        Type::Forall { body, .. } | Type::Qual(_, body) => trav_expr(checker, body, last, f, x, loc),
        Type::Var(n, _) if n == last => Ok(app(local(f, loc), vec![x])),
        Type::App(g, arg) => {
            if mentions(g, last) {
                return Err(super::TcError {
                    loc,
                    msg: format!(
                        "Can't make a derived instance of ‘Traversable’: type parameter ‘{}’ cannot be used in this position",
                        last
                    ),
                });
            }
            trav_inner(checker, arg, last, f, x, loc)
        }
        Type::List(e, _) => trav_inner(checker, e, last, f, x, loc),
        // A tuple: its components traversed in order, rebuilt as a tuple
        // (`(\(t1, t2) -> pure (\a1 a2 -> (a1, a2)) <*> .. <*> ..) x`).
        Type::Tuple(ts, _) => {
            let names = fresh_vars(checker, "t", ts.len());
            let outs = fresh_vars(checker, "a", ts.len());
            let rebuild = Expr::Lam(
                outs.iter().map(|o| Pat::Var(o.clone(), loc)).collect(),
                Box::new(Expr::Tuple(outs.iter().map(|o| Some(local(o, loc))).collect(), loc)),
                loc,
            );
            let mut action = app(base_var("pure", loc), vec![rebuild]);
            for (ty, n) in ts.iter().zip(&names) {
                let step = trav_expr(checker, ty, last, f, local(n, loc), loc)?;
                action = app(base_var("<*>", loc), vec![action, step]);
            }
            let pat = Pat::Tuple(names.iter().map(|n| Pat::Var(n.clone(), loc)).collect(), loc);
            Ok(app(Expr::Lam(vec![pat], Box::new(action), loc), vec![x]))
        }
        _ => Err(super::TcError {
            loc,
            msg: format!(
                "Can't make a derived instance of ‘Traversable’: type parameter ‘{}’ cannot be used in this position",
                last
            ),
        }),
    }
}

fn trav_inner(checker: &mut Checker, arg: &Type, last: &str, f: &str, x: Expr, loc: Loc) -> TR<Expr> {
    let y = checker.fresh_name("y");
    let step = trav_expr(checker, arg, last, f, local(&y, loc), loc)?;
    let lam = Expr::Lam(vec![Pat::Var(y, loc)], Box::new(step), loc);
    Ok(app(base_var("traverse", loc), vec![lam, x]))
}

fn derive_traversable(checker: &mut Checker, dd: &DataDecl) -> TR<Vec<Decl>> {
    let loc = dd.loc;
    let module = checker.module.clone();
    let mut clauses = Vec::new();
    for c in &dd.cons {
        let f = checker.fresh_name("f");
        let ftys = expanded_field_types(checker, c);
        let xs = fresh_vars(checker, "x", ftys.len());
        let last = con_last_param(dd, c);
        let mut action = app(base_var("pure", loc), vec![con_expr(&module, &c.name, loc)]);
        for (t, x) in ftys.iter().zip(&xs) {
            let a = match last.as_deref() {
                Some(l) => trav_expr(checker, t, l, &f, local(x, loc), loc)?,
                None => app(base_var("pure", loc), vec![local(x, loc)]),
            };
            action = app(base_var("<*>", loc), vec![action, a]);
        }
        clauses.push(clause(vec![Pat::Var(f, loc), pat_con(&module, c, xs, loc)], action, loc));
    }
    if dd.cons.is_empty() {
        let z = checker.fresh_name("z");
        clauses.push(clause(
            vec![Pat::Wild(loc), Pat::Var(z.clone(), loc)],
            app(base_var("pure", loc), vec![Expr::Case(Box::new(local(&z, loc)), Vec::new(), loc)]),
            loc,
        ));
    }
    Ok(vec![fun("traverse", clauses, loc)])
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::syntax::ast::{Field, TyVarBind};

    fn dummy_newtype(name: &str, tyvars: Vec<&str>, field_ty: Type) -> DataDecl {
        let loc = Loc::default();
        DataDecl {
            newtype: true,
            type_data: false,
            context: Vec::new(),
            name: name.into(),
            tyvars: tyvars
                .into_iter()
                .map(|n| TyVarBind { name: n.into(), kind: None, inferred: false })
                .collect(),
            kind_sig: None,
            erased_kind_variables: Vec::new(),
            cons: vec![ConDecl {
                name: name.into(),
                exist: Vec::new(),
                context: Vec::new(),
                fields: ConFields::Positional(vec![Field { ty: field_ty, strict: false, mult: None }]),
                gadt_result: None,
                gadt_forall: false,
                infix: false,
                loc,
            }],
            deriving: Vec::new(),
            loc,
        }
    }

    #[test]
    fn derive_anyclass_beats_gnd_for_non_stock_classes() {
        let loc = Loc::default();
        let w = dummy_newtype("W", vec![], Type::Con(QName::unqual("Int"), loc));
        // Both GND and DeriveAnyClass enabled: non-stock classes skip GND (default to DeriveAnyClass).
        assert!(stock_or_anyclass_for_newtype(true, true, "Tag", &w));
        assert!(stock_or_anyclass_for_newtype(true, true, "Num", &w));
        // Only GND enabled: non-stock classes use GND.
        assert!(!stock_or_anyclass_for_newtype(true, false, "Tag", &w));
        assert!(!stock_or_anyclass_for_newtype(true, false, "Num", &w));
        // Neither or only DeriveAnyClass: never implicitly use GND.
        assert!(stock_or_anyclass_for_newtype(false, false, "Tag", &w));
        assert!(stock_or_anyclass_for_newtype(false, true, "Tag", &w));
        // Stock classes retain GND/stock rules even when both extensions are enabled.
        for cls in ["Eq", "Ord", "Enum", "Bounded", "Ix"] {
            assert!(!stock_or_anyclass_for_newtype(true, true, cls, &w), "{cls} should use GND");
            assert!(stock_or_anyclass_for_newtype(false, true, cls, &w), "{cls} should use stock without GND");
        }
        for cls in ["Show", "Read", "Traversable", "Generic", "Generic1", "Data", "Lift"] {
            assert!(stock_or_anyclass_for_newtype(true, true, cls, &w), "{cls} should stay stock");
        }
        // Eta-reducible vs non-eta-reducible Functor/Foldable.
        let eta_ok = dummy_newtype(
            "Wrap",
            vec!["a"],
            Type::App(Box::new(Type::Con(QName::unqual("Maybe"), loc)), Box::new(Type::Var("a".into(), loc))),
        );
        let eta_no = dummy_newtype("Id", vec!["a"], Type::Var("a".into(), loc));
        assert!(!stock_or_anyclass_for_newtype(true, true, "Functor", &eta_ok));
        assert!(stock_or_anyclass_for_newtype(true, true, "Functor", &eta_no));
    }
}
