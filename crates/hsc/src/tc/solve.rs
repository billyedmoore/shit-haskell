//! Constraint solving: givens (with superclasses), instances, and defaulting.

use std::collections::HashSet;
use std::rc::Rc;

use super::env::InstInfo;
use super::types::{subst_bound, subst_bound_pred, subst_gen, Pred, Ty};
use super::{select_field, Checker, Given, TcError, Wanted, TR};
use crate::core::Core;
use crate::syntax::ast::Role;

/// Classes whose presence makes a type variable defaultable.
const NUMERIC_CLASSES: &[&str] = &[
    "Base.Num",
    "Base.Real",
    "Base.Integral",
    "Base.Fractional",
    "Base.Floating",
    "Base.RealFrac",
    "Base.RealFloat",
];

/// Candidate types for defaulting, in order.
const DEFAULT_CANDIDATES: &[&str] = &["GHC.Num.Integer.Integer", "GHC.Types.Double"];

/// Whether a class is one of the standard numeric classes, under the mini Prelude's names or the
/// real base's (`GHC.Internal.Num.Num` and the like).
fn is_numeric_class(class: &str) -> bool {
    if NUMERIC_CLASSES.contains(&class) {
        return true;
    }
    let unqualified = class.rsplit('.').next().unwrap_or(class);
    class.starts_with("GHC.Internal.")
        && matches!(
            unqualified,
            "Num" | "Real" | "Integral" | "Fractional" | "Floating" | "RealFrac" | "RealFloat"
        )
}

/// Additional interactive/standard classes that trigger defaulting under `ExtendedDefaultRules`.
fn is_extended_default_class(class: &str) -> bool {
    if is_numeric_class(class) {
        return true;
    }
    let unqualified = class.rsplit('.').next().unwrap_or(class);
    let is_std = class.starts_with("GHC.Internal.")
        || class.starts_with("GHC.Classes.")
        || class.starts_with("GHC.Show.")
        || class.starts_with("Base.");
    is_std && matches!(unqualified, "Show" | "Eq" | "Ord" | "Foldable" | "Traversable")
}

/// The class of equality constraints `a ~ b` (the builtin type operator `~`). Their evidence is
/// a unit value; a wanted one is solved by unification and a given one refines rigid variables.
pub const EQ_CLASS: &str = "Builtin.~";

/// Whether a predicate class is an equality constraint (`~` or the heterogeneous `~~`).
pub fn is_eq_class(class: &str) -> bool {
    class == EQ_CLASS || class == "Builtin.~~"
}

fn pred_eq_ignoring_kind_sigs(a: &Pred, b: &Pred) -> bool {
    a.class == b.class
        && a.args.len() == b.args.len()
        && a.args
            .iter()
            .zip(&b.args)
            .all(|(x, y)| super::families::eq_ignoring_kind_sigs(x, y))
}

/// Pushes subgoals onto the LIFO solver work stack so equality constraints run first
/// (in left-to-right order), followed by non-equality constraints in left-to-right order.
fn push_subgoals(work: &mut Vec<Wanted>, subs: Vec<Wanted>) {
    let mut eqs = Vec::new();
    let mut non_eqs = Vec::new();
    for w in subs {
        if is_eq_class(&w.pred.class) {
            eqs.push(w);
        } else {
            non_eqs.push(w);
        }
    }
    for w in non_eqs.into_iter().rev() {
        work.push(w);
    }
    for w in eqs.into_iter().rev() {
        work.push(w);
    }
}

/// The class of `dataToTag#` (GHC.Magic), whose instances the compiler builds.
pub const DATA_TO_TAG_CLASS: &str = "GHC.Magic.DataToTag";

/// The class of `withDict`: `WithDict cls meth`, solved by the compiler (GHC.Magic.Dict).
pub const WITH_DICT_CLASS: &str = "GHC.Magic.Dict.WithDict";

/// The pseudo-class of a quantified constraint (`forall x. ctx => C t`): its one argument is the
/// polymorphic type `Ty::Forall(xs, ctx, C t)`. Its evidence is a function from the dictionaries of
/// `ctx` to the dictionary of `C t`.
pub const QUANTIFIED_CLASS: &str = "%quantified";

/// The name of the placeholder for an instance variable only its context mentions.
const UNBOUND_PREFIX: &str = "%unbound";

/// The class `Typeable`, whose instances the compiler builds.
pub const TYPEABLE_CLASS: &str = "GHC.Internal.Data.Typeable.Internal.Typeable";

/// The class `HasField` (`GHC.Records`), whose instances the compiler builds for record fields.
pub const HAS_FIELD_CLASS: &str = "GHC.Internal.Records.HasField";

/// The class `Unsatisfiable` (`GHC.TypeError` / `GHC.Internal.TypeError`), whose given
/// entails any wanted constraint (GHC Proposal #433).
pub const UNSATISFIABLE_CLASS: &str = "GHC.Internal.TypeError.Unsatisfiable";
const UNSATISFIABLE_CLASS_ALT: &str = "GHC.TypeError.Unsatisfiable";

pub fn is_unsatisfiable_class(class: &str) -> bool {
    class == UNSATISFIABLE_CLASS || class == UNSATISFIABLE_CLASS_ALT
}

impl Checker {
    /// Automatic evidence for `HasField "field" (T args) a` when `T` is a data/newtype with a
    /// record field labelled `field`. Returns `Ok(None)` if `r` is not yet known or does not have
    /// such a field (allowing manual `HasField` instances or deferral).
    fn has_field_evidence(&mut self, pred: &Pred) -> TR<Option<Core>> {
        if pred.class != HAS_FIELD_CLASS || pred.args.len() != 3 {
            return Ok(None);
        }
        let x = self.normalize(&self.metas.zonk(&pred.args[0]));
        let label = match &x {
            Ty::Con(c) if c.starts_with("#\"") => {
                c[1..].trim_matches('"').replace("\\\"", "\"").replace("\\\\", "\\")
            }
            _ => return Ok(None),
        };
        let r = self.normalize(&self.metas.zonk(&pred.args[1]));
        let tycon = match r.split_apps().0 {
            Ty::Con(c) => c.clone(),
            _ => return Ok(None),
        };
        let con_names: Vec<String> = match self.env.tycons.get(&tycon) {
            Some(tc) => tc.cons.clone(),
            None => return Ok(None),
        };
        let mut matching: Vec<(super::env::DataCon, usize)> = Vec::new();
        for cname in &con_names {
            if let Some(dc) = self.env.datacons.get(cname) {
                if let Some(idx) = dc.fields.iter().position(|f| {
                    let unqual = f.rsplit('.').next().unwrap_or(f);
                    crate::rename::iface::field_label(unqual) == label
                }) {
                    matching.push((dc.clone(), idx));
                }
            }
        }
        if matching.is_empty() {
            return Ok(None);
        }
        let dict_con = match self.class(HAS_FIELD_CLASS) {
            Some(c) => c.dict_con.clone(),
            None => return Ok(None),
        };
        // Unify the record type and field type using the first matching constructor's scheme.
        let (first_dc, first_idx) = &matching[0];
        if !first_dc.scheme.preds.is_empty() {
            // Existential / GADT-constrained fields cannot be projected via automatic HasField.
            return Ok(None);
        }
        let (inst_ty, _, _) = self.metas.instantiate(&first_dc.scheme, self.level);
        let mut arg_tys = Vec::with_capacity(first_dc.arity);
        let mut cur = inst_ty;
        for _ in 0..first_dc.arity {
            let Some((a, b)) = cur.as_fun() else {
                return Ok(None);
            };
            arg_tys.push(a.clone());
            cur = b.clone();
        }
        let Some(field_ty) = arg_tys.get(*first_idx).cloned() else {
            return Ok(None);
        };
        self.unify_at(&cur, &r)?;
        self.unify_at(&field_ty, &pred.args[2])?;
        let x_var = self.fresh_name("hf");
        let selector = if first_dc.newtype && matching.len() == 1 && con_names.len() == 1 {
            // Newtype constructors are erased at runtime.
            Core::Lam(x_var.clone(), Box::new(Core::Var(x_var)))
        } else {
            let scrut = self.fresh_name("hfs");
            let mut alts = Vec::with_capacity(matching.len() + 1);
            for (dc, idx) in &matching {
                let vars: Vec<String> = (0..dc.arity).map(|_| self.fresh_name("hff")).collect();
                let picked = vars[*idx].clone();
                alts.push(crate::core::Alt::Con(dc.name.clone(), vars, Core::Var(picked)));
            }
            if matching.len() < con_names.len() {
                alts.push(crate::core::Alt::Default(Core::Fail(format!(
                    "No match in record selector {label}"
                ))));
            }
            Core::Lam(x_var.clone(), Box::new(Core::Case(Box::new(Core::Var(x_var)), scrut, alts)))
        };
        Ok(Some(Core::Con(dict_con, vec![selector])))
    }

    /// The evidence for `DataToTag t`: a function from a value to the position of its
    /// constructor (a newtype is erased, so its only constructor is position 0).
    fn data_to_tag_evidence(&mut self, pred: &Pred) -> Option<Core> {
        let tycon = match pred.args[0].split_apps().0 {
            Ty::Con(c) => c.clone(),
            _ => return None,
        };
        let mut cons: Vec<(usize, String, usize, bool)> = self
            .env
            .datacons
            .values()
            .filter(|d| d.tycon == tycon)
            .map(|d| (d.tag, d.name.clone(), d.arity, d.newtype))
            .collect();
        if cons.is_empty() {
            return None;
        }
        cons.sort();
        let dict_con = self.class(DATA_TO_TAG_CLASS)?.dict_con.clone();
        let x = self.fresh_name("dtt");
        let body = if cons.iter().any(|c| c.3) {
            Core::Lit(crate::core::Lit::Int(0))
        } else {
            let scrut = self.fresh_name("dtt");
            let mut alts: Vec<crate::core::Alt> = Vec::new();
            for (tag, name, arity, _) in &cons {
                let vars: Vec<String> = (0..*arity).map(|_| self.fresh_name("dttf")).collect();
                alts.push(crate::core::Alt::Con(name.clone(), vars, Core::Lit(crate::core::Lit::Int(*tag as i64))));
            }
            Core::Case(Box::new(Core::Var(x.clone())), scrut, alts)
        };
        Some(Core::Con(dict_con, vec![Core::Lam(x, Box::new(body))]))
    }

    /// Whether `t` is `Type` (`TYPE ('BoxedRep 'Lifted)`), represented directly by `TrType`.
    fn is_lifted_type_ty(t: &Ty) -> bool {
        match t {
            Ty::Con(c) => matches!(c.as_str(), "GHC.Types.Type" | "Data.Kind.Type"),
            Ty::App(f, a)
                if matches!(f.as_ref(), Ty::Con(c) if matches!(c.as_str(), "GHC.Prim.TYPE" | "GHC.Types.TYPE")) =>
            {
                match a.as_ref() {
                    Ty::Con(c) => matches!(c.as_str(), "GHC.Types.LiftedRep" | "GHC.Types.'LiftedRep"),
                    Ty::App(b, l) => {
                        matches!(b.as_ref(), Ty::Con(c) if c == "GHC.Types.'BoxedRep")
                            && matches!(l.as_ref(), Ty::Con(c) if c == "GHC.Types.'Lifted")
                    }
                    _ => false,
                }
            }
            _ => false,
        }
    }

    fn core_list(items: Vec<Core>) -> Core {
        items.into_iter().rev().fold(Core::Con("Builtin.[]".into(), vec![]), |acc, x| {
            Core::Con("Builtin.:".into(), vec![x, acc])
        })
    }

    fn kind_rep_star_core() -> Core {
        Core::Con(
            "GHC.Types.KindRepTYPE".into(),
            vec![Core::Con(
                "GHC.Types.BoxedRep".into(),
                vec![Core::Con("GHC.Types.Lifted".into(), vec![])],
            )],
        )
    }

    fn runtime_rep_core(k: &super::kinds::Kind) -> Option<Core> {
        use super::kinds::Kind;
        match k {
            Kind::Con(n) => match n.as_str() {
                "GHC.Types.LiftedRep" | "GHC.Types.'LiftedRep" => Some(Core::Con(
                    "GHC.Types.BoxedRep".into(),
                    vec![Core::Con("GHC.Types.Lifted".into(), vec![])],
                )),
                "GHC.Types.UnliftedRep" => Some(Core::Con(
                    "GHC.Types.BoxedRep".into(),
                    vec![Core::Con("GHC.Types.Unlifted".into(), vec![])],
                )),
                "GHC.Types.ZeroBitRep" => {
                    Some(Core::Con("GHC.Types.TupleRep".into(), vec![Core::Con("Builtin.[]".into(), vec![])]))
                }
                "GHC.Types.'IntRep" => Some(Core::Con("GHC.Types.IntRep".into(), vec![])),
                "GHC.Types.'Int8Rep" => Some(Core::Con("GHC.Types.Int8Rep".into(), vec![])),
                "GHC.Types.'Int16Rep" => Some(Core::Con("GHC.Types.Int16Rep".into(), vec![])),
                "GHC.Types.'Int32Rep" => Some(Core::Con("GHC.Types.Int32Rep".into(), vec![])),
                "GHC.Types.'Int64Rep" => Some(Core::Con("GHC.Types.Int64Rep".into(), vec![])),
                "GHC.Types.'WordRep" => Some(Core::Con("GHC.Types.WordRep".into(), vec![])),
                "GHC.Types.'Word8Rep" => Some(Core::Con("GHC.Types.Word8Rep".into(), vec![])),
                "GHC.Types.'Word16Rep" => Some(Core::Con("GHC.Types.Word16Rep".into(), vec![])),
                "GHC.Types.'Word32Rep" => Some(Core::Con("GHC.Types.Word32Rep".into(), vec![])),
                "GHC.Types.'Word64Rep" => Some(Core::Con("GHC.Types.Word64Rep".into(), vec![])),
                "GHC.Types.'AddrRep" => Some(Core::Con("GHC.Types.AddrRep".into(), vec![])),
                "GHC.Types.'FloatRep" => Some(Core::Con("GHC.Types.FloatRep".into(), vec![])),
                "GHC.Types.'DoubleRep" => Some(Core::Con("GHC.Types.DoubleRep".into(), vec![])),
                _ => None,
            },
            Kind::App(f, a) if matches!(f.as_ref(), Kind::Con(n) if n == "GHC.Types.'BoxedRep") => {
                match a.as_ref() {
                    Kind::Con(n) if n == "GHC.Types.'Lifted" => Some(Core::Con(
                        "GHC.Types.BoxedRep".into(),
                        vec![Core::Con("GHC.Types.Lifted".into(), vec![])],
                    )),
                    Kind::Con(n) if n == "GHC.Types.'Unlifted" => Some(Core::Con(
                        "GHC.Types.BoxedRep".into(),
                        vec![Core::Con("GHC.Types.Unlifted".into(), vec![])],
                    )),
                    _ => None,
                }
            }
            Kind::App(f, a)
                if matches!(f.as_ref(), Kind::Con(n) if matches!(n.as_str(), "GHC.Types.'TupleRep" | "GHC.Types.'SumRep")) =>
            {
                let con = if matches!(f.as_ref(), Kind::Con(n) if n == "GHC.Types.'TupleRep") {
                    "GHC.Types.TupleRep"
                } else {
                    "GHC.Types.SumRep"
                };
                let mut cur = a.as_ref();
                let mut elems = Vec::new();
                loop {
                    match cur {
                        Kind::Con(n) if n == "Builtin.'[]" => break,
                        Kind::App(cons_h, tl) => {
                            if let Kind::App(cons, hd) = cons_h.as_ref() {
                                if matches!(cons.as_ref(), Kind::Con(n) if n == "Builtin.':") {
                                    elems.push(Self::runtime_rep_core(hd)?);
                                    cur = tl.as_ref();
                                    continue;
                                }
                            }
                            return None;
                        }
                        _ => return None,
                    }
                }
                Some(Core::Con(con.into(), vec![Self::core_list(elems)]))
            }
            _ => None,
        }
    }

    fn typeable_con_kind(&mut self, c: &str, fallback_arity: usize) -> super::kinds::Kind {
        if let Some(k) = self.lookup_tycon_kind(c) {
            return k;
        }
        let mut k = super::kinds::Kind::Star;
        for _ in 0..fallback_arity {
            k = super::kinds::arr(super::kinds::Kind::Star, k);
        }
        k
    }

    fn tycon_core(&mut self, c: &str, visiting: &mut std::collections::HashSet<String>) -> Core {
        let (modl, name, arity) = self.typeable_tycon(c);
        let (n_kinds, krep) = if visiting.insert(c.to_string()) {
            let con_kind = self.typeable_con_kind(c, arity);
            let nk = super::kinds::count_gens(&con_kind);
            let kr = self.kind_to_kind_rep_core(&con_kind, visiting);
            visiting.remove(c);
            (nk, kr)
        } else {
            (0, Self::kind_rep_star_core())
        };
        let mk = Core::Var("GHC.Internal.Data.Typeable.Internal.mkTypeableTyCon#".into());
        let m = Core::Lit(crate::core::Lit::Str(modl));
        let n = Core::Lit(crate::core::Lit::Str(name));
        let nk_lit = Core::Lit(crate::core::Lit::Int(n_kinds as i64));
        Core::App(
            Box::new(Core::App(
                Box::new(Core::App(Box::new(Core::App(Box::new(mk), Box::new(m))), Box::new(n))),
                Box::new(nk_lit),
            )),
            Box::new(krep),
        )
    }

    fn kind_to_kind_rep_core(&mut self, k: &super::kinds::Kind, visiting: &mut std::collections::HashSet<String>) -> Core {
        use super::kinds::{arr, count_gens, split_apps, Kind};
        match k {
            Kind::Star => Self::kind_rep_star_core(),
            Kind::Gen(g) => Core::Con("GHC.Types.KindRepVar".into(), vec![Core::Lit(crate::core::Lit::Int(*g as i64))]),
            Kind::Arr(a, b) => {
                let ra = self.kind_to_kind_rep_core(a, visiting);
                let rb = self.kind_to_kind_rep_core(b, visiting);
                Core::Con("GHC.Types.KindRepFun".into(), vec![ra, rb])
            }
            Kind::Forall(_, body) => self.kind_to_kind_rep_core(body, visiting),
            Kind::Meta(_) | Kind::Bound(_) => Self::kind_rep_star_core(),
            Kind::Con(c) if c == "GHC.Types.Constraint" => {
                let tc_con = self.tycon_core("GHC.Prim.CONSTRAINT", visiting);
                let tc_boxed = self.tycon_core("GHC.Types.'BoxedRep", visiting);
                let tc_lifted = self.tycon_core("GHC.Types.'Lifted", visiting);
                let lifted_rep = Core::Con(
                    "GHC.Types.KindRepTyConApp".into(),
                    vec![
                        tc_boxed,
                        Self::core_list(vec![Core::Con(
                            "GHC.Types.KindRepTyConApp".into(),
                            vec![tc_lifted, Core::Con("Builtin.[]".into(), vec![])],
                        )]),
                    ],
                );
                Core::Con("GHC.Types.KindRepTyConApp".into(), vec![tc_con, Self::core_list(vec![lifted_rep])])
            }
            Kind::App(f, r) if matches!(f.as_ref(), Kind::Con(n) if n == "GHC.Prim.TYPE") => {
                if let Some(rr) = Self::runtime_rep_core(r) {
                    return Core::Con("GHC.Types.KindRepTYPE".into(), vec![rr]);
                }
                let tc = self.tycon_core("GHC.Prim.TYPE", visiting);
                let rr = self.kind_to_kind_rep_core(r, visiting);
                Core::Con("GHC.Types.KindRepTyConApp".into(), vec![tc, Self::core_list(vec![rr])])
            }
            Kind::Con(_) | Kind::App(..) => {
                let (head, kargs) = split_apps(k);
                if let Kind::Con(c) = head {
                    if let Some(text) = c.strip_prefix('#') {
                        if kargs.is_empty() {
                            let (sort, body) = if text.starts_with('"') {
                                ("GHC.Types.TypeLitSymbol", text.trim_matches('"').to_string())
                            } else if text.starts_with('\'') {
                                ("GHC.Types.TypeLitChar", text.trim_matches('\'').to_string())
                            } else {
                                ("GHC.Types.TypeLitNat", text.to_string())
                            };
                            return Core::Con(
                                "GHC.Types.KindRepTypeLitD".into(),
                                vec![Core::Con(sort.into(), vec![]), Core::Lit(crate::core::Lit::Str(body))],
                            );
                        }
                    }
                    if (c == super::types::ARROW || c == "GHC.Types.->") && kargs.len() == 2 {
                        let ra = self.kind_to_kind_rep_core(kargs[0], visiting);
                        let rb = self.kind_to_kind_rep_core(kargs[1], visiting);
                        return Core::Con("GHC.Types.KindRepFun".into(), vec![ra, rb]);
                    }
                    let tc = self.tycon_core(c, visiting);
                    let c_kind = self.typeable_con_kind(c, kargs.len());
                    let n_kinds_c = count_gens(&c_kind);
                    let mut rep_args: Vec<Core> = Vec::with_capacity(n_kinds_c + kargs.len());
                    if n_kinds_c > 0 {
                        let mut c_metas = Vec::new();
                        let mut fk = self.kinds.instantiate(&c_kind, &mut c_metas);
                        while c_metas.len() < n_kinds_c {
                            c_metas.push(self.kinds.fresh());
                        }
                        for ka in &kargs {
                            let k_of_ka = self.kind_of_kind(ka);
                            fk = self.kinds.instantiate_forall(&fk);
                            let r = self.kinds.fresh();
                            let _ = self.kinds.unify(&fk, &arr(k_of_ka, r.clone()));
                            fk = r;
                        }
                        for cm in &c_metas {
                            let z = self.kinds.zonk(cm);
                            rep_args.push(self.kind_to_kind_rep_core(&z, visiting));
                        }
                    }
                    for ka in kargs {
                        rep_args.push(self.kind_to_kind_rep_core(ka, visiting));
                    }
                    return Core::Con("GHC.Types.KindRepTyConApp".into(), vec![tc, Self::core_list(rep_args)]);
                }
                let mut acc = self.kind_to_kind_rep_core(head, visiting);
                for ka in kargs {
                    let ra = self.kind_to_kind_rep_core(ka, visiting);
                    acc = Core::Con("GHC.Types.KindRepApp".into(), vec![acc, ra]);
                }
                acc
            }
        }
    }

    fn build_typeable_con_core(&mut self, c: &str, con_kind: &super::kinds::Kind, kind_args: Vec<Core>) -> Core {
        let (modl, name, _) = self.typeable_tycon(c);
        let n_kinds = super::kinds::count_gens(con_kind);
        let mut visiting = std::collections::HashSet::new();
        visiting.insert(c.to_string());
        let krep = self.kind_to_kind_rep_core(con_kind, &mut visiting);
        let mk = Core::Var("GHC.Internal.Data.Typeable.Internal.mkTypeablePolyCon#".into());
        let m = Core::Lit(crate::core::Lit::Str(modl));
        let n = Core::Lit(crate::core::Lit::Str(name));
        let nk = Core::Lit(crate::core::Lit::Int(n_kinds as i64));
        let kvs = Self::core_list(kind_args);
        Core::App(
            Box::new(Core::App(
                Box::new(Core::App(
                    Box::new(Core::App(Box::new(Core::App(Box::new(mk), Box::new(m))), Box::new(n))),
                    Box::new(nk),
                )),
                Box::new(krep),
            )),
            Box::new(kvs),
        )
    }

    fn find_meta_in_arg_kind(&self, target: u32, cur_k: &super::kinds::Kind, cur_some_tr: Core) -> Option<Core> {
        use super::kinds::Kind;
        match self.kinds.zonk(cur_k) {
            Kind::Meta(m) if m == target => Some(cur_some_tr),
            Kind::Arr(a, b) => {
                let left = Core::App(
                    Box::new(Core::Var("GHC.Internal.Data.Typeable.Internal.trFunArg#".into())),
                    Box::new(cur_some_tr.clone()),
                );
                if let Some(found) = self.find_meta_in_arg_kind(target, &a, left) {
                    return Some(found);
                }
                let right = Core::App(
                    Box::new(Core::Var("GHC.Internal.Data.Typeable.Internal.trFunRes#".into())),
                    Box::new(cur_some_tr),
                );
                self.find_meta_in_arg_kind(target, &b, right)
            }
            Kind::App(f, a) => {
                let left = Core::App(
                    Box::new(Core::Var("GHC.Internal.Data.Typeable.Internal.trAppFun#".into())),
                    Box::new(cur_some_tr.clone()),
                );
                if let Some(found) = self.find_meta_in_arg_kind(target, &f, left) {
                    return Some(found);
                }
                let right = Core::App(
                    Box::new(Core::Var("GHC.Internal.Data.Typeable.Internal.trAppArg#".into())),
                    Box::new(cur_some_tr),
                );
                self.find_meta_in_arg_kind(target, &a, right)
            }
            _ => None,
        }
    }

    fn kind_to_some_typerep_core(
        &mut self,
        k: &super::kinds::Kind,
        arg_kinds: &[super::kinds::Kind],
        arg_reps: &[Core],
        class: &str,
        work: &mut Vec<Wanted>,
        loc: crate::syntax::ast::Loc,
    ) -> Core {
        use super::kinds::{has_meta, kind_to_ty, Kind};
        let zk = self.kinds.zonk(k);
        if !has_meta(&zk) {
            let ty = kind_to_ty(&zk);
            let ev = self.fresh_name("tya");
            work.push(Wanted { pred: Pred { class: TYPEABLE_CLASS.into(), args: vec![ty] }, ev: ev.clone(), loc, origin: super::WantedOrigin::Typeable });
            let tr = self.typeable_rep_of(&ev, class);
            return Core::App(
                Box::new(Core::Var("GHC.Internal.Data.Typeable.Internal.mkSomeTypeRep#".into())),
                Box::new(tr),
            );
        }
        match zk {
            Kind::Meta(m) => {
                for (ak, ar) in arg_kinds.iter().zip(arg_reps.iter()) {
                    let base = Core::App(
                        Box::new(Core::Var("GHC.Internal.Data.Typeable.Internal.trKindOf#".into())),
                        Box::new(ar.clone()),
                    );
                    if let Some(found) = self.find_meta_in_arg_kind(m, ak, base) {
                        return found;
                    }
                }
                Core::App(
                    Box::new(Core::Var("GHC.Internal.Data.Typeable.Internal.mkSomeTypeRep#".into())),
                    Box::new(Core::Var("GHC.Internal.Data.Typeable.Internal.mkTrType".into())),
                )
            }
            Kind::Arr(a, b) => {
                let ra = self.kind_to_some_typerep_core(&a, arg_kinds, arg_reps, class, work, loc);
                let rb = self.kind_to_some_typerep_core(&b, arg_kinds, arg_reps, class, work, loc);
                Core::App(
                    Box::new(Core::App(
                        Box::new(Core::Var("GHC.Internal.Data.Typeable.Internal.mkSomeTrFun#".into())),
                        Box::new(ra),
                    )),
                    Box::new(rb),
                )
            }
            Kind::App(f, a) => {
                let rf = self.kind_to_some_typerep_core(&f, arg_kinds, arg_reps, class, work, loc);
                let ra = self.kind_to_some_typerep_core(&a, arg_kinds, arg_reps, class, work, loc);
                Core::App(
                    Box::new(Core::App(
                        Box::new(Core::Var("GHC.Internal.Data.Typeable.Internal.mkSomeTrApp#".into())),
                        Box::new(rf),
                    )),
                    Box::new(ra),
                )
            }
            Kind::Forall(_, body) => self.kind_to_some_typerep_core(&body, arg_kinds, arg_reps, class, work, loc),
            _ => Core::App(
                Box::new(Core::Var("GHC.Internal.Data.Typeable.Internal.mkSomeTypeRep#".into())),
                Box::new(Core::Var("GHC.Internal.Data.Typeable.Internal.mkTrType".into())),
            ),
        }
    }

    /// The evidence for `Typeable t` from the structure of `t`: a constructor's representation
    /// comes from its name, kind representation, and kind arguments, and an application's from
    /// its parts (whose evidence is wanted).
    /// Returns `None` when `t` is not yet known (a unification variable) or a given applies.
    fn typeable_evidence(
        &mut self,
        pred: &Pred,
        ev_name: &str,
        work: &mut Vec<Wanted>,
        loc: crate::syntax::ast::Loc,
    ) -> TR<Option<Core>> {
        let class = match self.class(TYPEABLE_CLASS) {
            Some(c) => c.dict_con.clone(),
            None => return Ok(None),
        };
        if let Some(ev) = self.find_given(pred) {
            return Ok(Some(ev));
        }
        let raw_t = self.metas.zonk(&pred.args[0]);
        if let Some((_, k)) = raw_t.as_kind_sig() {
            if !self.typeable_kind_hints.contains_key(ev_name) {
                if let Some(kind) = self.ty_to_kind(k) {
                    self.typeable_kind_hints.insert(ev_name.to_string(), kind);
                }
            }
        }
        let t = raw_t.strip_kind_sig().clone();
        if Self::is_lifted_type_ty(&t) {
            let rep = Core::Var("GHC.Internal.Data.Typeable.Internal.mkTrType".into());
            return Ok(Some(Core::Con(class, vec![rep])));
        }
        let (head, args) = t.split_apps();
        let head = head.clone();
        let args: Vec<Ty> = args.into_iter().cloned().collect();
        let wanted_rep = |this: &mut Self, ty: Ty, work: &mut Vec<Wanted>| -> Core {
            let ev = this.fresh_name("tya");
            work.push(Wanted { pred: Pred { class: TYPEABLE_CLASS.into(), args: vec![ty] }, ev: ev.clone(), loc, origin: super::WantedOrigin::Typeable });
            this.typeable_rep_of(&ev, &class)
        };
        if let Ty::App(f, x) = &t {
            let f_pred = Pred { class: TYPEABLE_CLASS.into(), args: vec![(**f).clone()] };
            if self.find_given(&f_pred).is_some() {
                let rf = wanted_rep(self, (**f).clone(), work);
                let rx = wanted_rep(self, (**x).clone(), work);
                let app = Core::Var("GHC.Internal.Data.Typeable.Internal.mkTrApp".into());
                let rep = Core::App(Box::new(Core::App(Box::new(app), Box::new(rf))), Box::new(rx));
                return Ok(Some(Core::Con(class, vec![rep])));
            }
        }
        let rep = match &head {
            // A function type: its own representation.
            Ty::Con(c) if c == super::types::ARROW && args.len() == 2 => {
                let mk = Core::Var("GHC.Internal.Data.Typeable.Internal.mkTrFun".into());
                let many = Core::Var("GHC.Internal.Data.Typeable.Internal.trMany".into());
                let ra = wanted_rep(self, args[0].clone(), work);
                let rb = wanted_rep(self, args[1].clone(), work);
                Core::App(Box::new(Core::App(Box::new(Core::App(Box::new(mk), Box::new(many))), Box::new(ra))), Box::new(rb))
            }
            Ty::Con(c) if c == super::types::FUN && args.len() == 3 => {
                let mk = Core::Var("GHC.Internal.Data.Typeable.Internal.mkTrFun".into());
                let rm = wanted_rep(self, args[0].clone(), work);
                let ra = wanted_rep(self, args[1].clone(), work);
                let rb = wanted_rep(self, args[2].clone(), work);
                Core::App(Box::new(Core::App(Box::new(Core::App(Box::new(mk), Box::new(rm))), Box::new(ra))), Box::new(rb))
            }
            // An arrow applied to fewer than two arguments: FUN's representation applied to them.
            Ty::Con(c) if c == super::types::ARROW => {
                let mut rep = Core::Var("GHC.Internal.Data.Typeable.Internal.trArrow#".into());
                for a in args {
                    let ra = wanted_rep(self, a, work);
                    let app = Core::Var("GHC.Internal.Data.Typeable.Internal.mkTrApp".into());
                    rep = Core::App(Box::new(Core::App(Box::new(app), Box::new(rep))), Box::new(ra));
                }
                rep
            }
            // A type-level literal (`3`, `"s"`, `'c'`).
            Ty::Con(c) if c.starts_with('#') && args.is_empty() => {
                let text = &c[1..];
                let sort = if text.starts_with('"') { 1 } else if text.starts_with('\'') { 2 } else { 0 };
                let s = Core::Lit(crate::core::Lit::Str(text.to_string()));
                let mk = Core::Var("GHC.Internal.Data.Typeable.Internal.mkTypeableLit#".into());
                Core::App(Box::new(Core::App(Box::new(mk), Box::new(Core::Lit(crate::core::Lit::Int(sort))))), Box::new(s))
            }
            Ty::Con(c) => {
                // An unreduced type family application (`N t0`, `Elem c`, ...) is not a
                // generative TyCon: wait until its arguments instantiate so it reduces.
                // Data families are generative; `GHC.Types.Any` is a 0-ary closed family
                // that has its own Typeable representation.
                if c != "GHC.Types.Any" && self.env.families.get(c).is_some_and(|f| !f.data) {
                    return Ok(None);
                }
                let arity = self.typeable_tycon(c).2;
                let con_kind = self.typeable_con_kind(c, arity.max(args.len()));
                let n_kinds = super::kinds::count_gens(&con_kind);
                if n_kinds == 0 {
                    // Monomorphic constructor: keep top-level sharing when applied to arguments.
                    let (param_kinds, _) = super::kinds::split_arrows(&con_kind);
                    let mut rep = if !args.is_empty() && param_kinds.len() >= args.len() {
                        wanted_rep(self, Ty::Con(c.clone()), work)
                    } else {
                        self.build_typeable_con_core(c, &con_kind, Vec::new())
                    };
                    for (i, a) in args.into_iter().enumerate() {
                        let ev = self.fresh_name("tya");
                        if let Some(pk) = param_kinds.get(i) {
                            self.typeable_kind_hints.insert(ev.clone(), pk.clone());
                        }
                        work.push(Wanted {
                            pred: Pred { class: TYPEABLE_CLASS.into(), args: vec![a] },
                            ev: ev.clone(),
                            loc,
                            origin: super::WantedOrigin::Typeable,
                        });
                        let ra = self.typeable_rep_of(&ev, &class);
                        let app = Core::Var("GHC.Internal.Data.Typeable.Internal.mkTrApp".into());
                        rep = Core::App(Box::new(Core::App(Box::new(app), Box::new(rep))), Box::new(ra));
                    }
                    rep
                } else {
                    // Poly-kinded constructor: infer kind arguments from applied type arguments
                    // (and any explicit kind signature hint), extracting runtime kinds from
                    // argument `TypeRep`s when a kind variable is polymorphic.
                    let mut k_metas = Vec::new();
                    let mut fk = self.kinds.instantiate(&con_kind, &mut k_metas);
                    while k_metas.len() < n_kinds {
                        k_metas.push(self.kinds.fresh());
                    }
                    let mut skol_kinds = std::collections::HashMap::new();
                    let mut arg_kinds = Vec::with_capacity(args.len());
                    for a in &args {
                        let ka = self.infer_ty_kind(a, &mut skol_kinds);
                        arg_kinds.push(ka.clone());
                        fk = self.kinds.instantiate_forall(&fk);
                        let res = self.kinds.fresh();
                        let _ = self.kinds.unify(&fk, &super::kinds::arr(ka, res.clone()));
                        fk = res;
                    }
                    if let Some(hint) = self.typeable_kind_hints.get(ev_name).cloned() {
                        let _ = self.kinds.unify(&fk, &hint);
                    }
                    let mut arg_reps = Vec::with_capacity(args.len());
                    for (a, ak) in args.iter().zip(&arg_kinds) {
                        let ev = self.fresh_name("tya");
                        let zak = self.kinds.zonk(ak);
                        self.typeable_kind_hints.insert(ev.clone(), zak);
                        work.push(Wanted {
                            pred: Pred { class: TYPEABLE_CLASS.into(), args: vec![a.clone()] },
                            ev: ev.clone(),
                            loc,
                            origin: super::WantedOrigin::Typeable,
                        });
                        arg_reps.push(self.typeable_rep_of(&ev, &class));
                    }
                    let mut kind_arg_cores = Vec::with_capacity(n_kinds);
                    for km in &k_metas {
                        let core = self.kind_to_some_typerep_core(km, &arg_kinds, &arg_reps, &class, work, loc);
                        kind_arg_cores.push(core);
                    }
                    let mut rep = self.build_typeable_con_core(c, &con_kind, kind_arg_cores);
                    for ra in arg_reps {
                        let app = Core::Var("GHC.Internal.Data.Typeable.Internal.mkTrApp".into());
                        rep = Core::App(Box::new(Core::App(Box::new(app), Box::new(rep))), Box::new(ra));
                    }
                    rep
                }
            }
            // A variable applied to arguments: the variable's representation (a given) applied.
            _ if !args.is_empty() => {
                let (f, x) = match &t {
                    Ty::App(f, x) => ((**f).clone(), (**x).clone()),
                    _ => return Ok(None),
                };
                let rf = wanted_rep(self, f, work);
                let rx = wanted_rep(self, x, work);
                let app = Core::Var("GHC.Internal.Data.Typeable.Internal.mkTrApp".into());
                Core::App(Box::new(Core::App(Box::new(app), Box::new(rf))), Box::new(rx))
            }
            // A variable of kind Symbol, Nat or Char with a `KnownSymbol`/`KnownNat`/`KnownChar`
            // given (and no Typeable one): its representation is built from the literal's value.
            Ty::Skol(..) if args.is_empty() && self.find_given(pred).is_none() => {
                let known = [
                    ("GHC.Internal.TypeLits.KnownSymbol", "typeSymbolTypeRep"),
                    ("GHC.Internal.TypeNats.KnownNat", "typeNatTypeRep"),
                    ("GHC.Internal.TypeLits.KnownChar", "typeCharTypeRep"),
                ];
                let found = known.iter().find_map(|(c, f)| {
                    let want = Pred { class: (*c).into(), args: vec![t.clone()] };
                    self.find_given(&want).map(|ev| (*f, ev))
                });
                match found {
                    Some((f, ev)) => {
                        let mk = Core::Var(format!("GHC.Internal.Data.Typeable.Internal.{f}"));
                        Core::App(Box::new(mk), Box::new(ev))
                    }
                    None => return Ok(None),
                }
            }
            _ => return Ok(None),
        };
        Ok(Some(Core::Con(class, vec![rep])))
    }

    /// The module, name and number of parameters of a type constructor, as its `TyCon` has them
    /// (the built-in syntax named as GHC names it).
    fn typeable_tycon(&self, c: &str) -> (String, String, usize) {
        if c == super::types::LIST {
            return ("GHC.Types".into(), "List".into(), 1);
        }
        if c == "Builtin.'[]" {
            return ("GHC.Types".into(), "'[]".into(), 0);
        }
        if c == "Builtin.':" {
            return ("GHC.Types".into(), "':".into(), 2);
        }
        if c == "Builtin.'()" {
            return ("GHC.Tuple".into(), "'()".into(), 0);
        }
        if let Some(inner) = c.strip_prefix("Builtin.'(").and_then(|r| r.strip_suffix(')')) {
            if !inner.is_empty() && inner.chars().all(|ch| ch == ',') {
                let n = inner.len() + 1;
                return ("GHC.Tuple".into(), format!("'({inner})"), n);
            }
        }
        if matches!(c, "GHC.Types.TYPE" | "GHC.Prim.TYPE") {
            return ("GHC.Prim".into(), "TYPE".into(), 1);
        }
        if matches!(c, "GHC.Types.CONSTRAINT" | "GHC.Prim.CONSTRAINT") {
            return ("GHC.Prim".into(), "CONSTRAINT".into(), 1);
        }
        if let Some(inner) = c.strip_prefix("Builtin.(").and_then(|r| r.strip_suffix(')')) {
            if inner.is_empty() {
                return ("GHC.Tuple".into(), "Unit".into(), 0);
            }
            if inner.chars().all(|ch| ch == ',') {
                let n = inner.len() + 1;
                return ("GHC.Tuple".into(), format!("Tuple{n}"), n);
            }
        }
        let arity = self.env.tycons.get(c).map_or(0, |i| i.arity);
        match c.rfind('.') {
            Some(i) if i > 0 && i + 1 < c.len() => (c[..i].to_string(), c[i + 1..].to_string(), arity),
            _ => ("Builtin".to_string(), c.to_string(), arity),
        }
    }

    /// The call stack of a call to `fname` at `loc`: its frame pushed onto `base`.
    fn push_call_frame(&self, fname: &str, loc: crate::syntax::ast::Loc, base: Core) -> Core {
        let pkg = if self.module.starts_with("GHC.Internal.") { "ghc-internal" } else { "main" };
        let lit = |s: &str| Core::Lit(crate::core::Lit::Str(s.to_string()));
        let int = |n: u32| Core::Lit(crate::core::Lit::Int(i64::from(n)));
        let srcloc = Core::Con(
            "GHC.Internal.Stack.Types.SrcLoc".into(),
            vec![
                lit(pkg),
                lit(&self.module),
                lit(&self.source_name),
                int(loc.line),
                int(loc.col),
                int(loc.line),
                int(loc.col + fname.chars().count() as u32),
            ],
        );
        let frame = Core::Con("Builtin.(,)".into(), vec![lit(fname), srcloc]);
        Core::App(
            Box::new(Core::App(
                Box::new(Core::Var("GHC.Internal.Stack.Types.pushCallStack".into())),
                Box::new(frame),
            )),
            Box::new(base),
        )
    }

    /// The `typeRep#` field of a Typeable dictionary variable.
    fn typeable_rep_of(&mut self, dict: &str, class: &str) -> Core {
        super::select_field(Core::Var(dict.to_string()), class, 1, 0, &mut || self.fresh_name("trv"))
    }

    /// The evidence for `WithDict cls meth`: a dictionary whose method takes a value of the
    /// class's single method and a continuation expecting the class dictionary.
    fn with_dict_evidence(&mut self, pred: &Pred) -> TR<Core> {
        let (head, cargs) = pred.args[0].split_apps();
        let cname = match head {
            Ty::Con(c) => c.clone(),
            _ => return self.err("withDict: the constraint must be a class"),
        };
        let cargs: Vec<Ty> = cargs.into_iter().cloned().collect();
        let info = match self.class(&cname).cloned() {
            Some(info) => info,
            None => return self.err(format!("withDict: ‘{cname}’ is not a class")),
        };
        fn mentions_gen_from(t: &Ty, min: u32) -> bool {
            match t {
                Ty::Gen(i) => *i >= min,
                Ty::App(f, a) => mentions_gen_from(f, min) || mentions_gen_from(a, min),
                Ty::Qual(ps, b) | Ty::Forall(_, ps, b) => {
                    ps.iter().any(|p| p.args.iter().any(|a| mentions_gen_from(a, min))) || mentions_gen_from(b, min)
                }
                Ty::ForallVis(_, b) => mentions_gen_from(b, min),
                _ => false,
            }
        }
        if !info.supers.is_empty()
            || info.methods.len() != 1
            || info.methods[0].1.preds.len() != 1
            || mentions_gen_from(&info.methods[0].1.ty, info.nparams)
        {
            return self.err(format!("withDict: ‘{cname}’ must have a single method and no superclasses"));
        }
        let meth_ty = super::types::subst_gen(&info.methods[0].1.ty, &cargs);
        self.unify_at(&pred.args[1], &meth_ty)?;
        let m = self.fresh_name("wdm");
        let k = self.fresh_name("wdk");
        let dict = Core::Con(info.dict_con.clone(), vec![Core::Var(m.clone())]);
        let body = Core::App(Box::new(Core::Var(k.clone())), Box::new(dict));
        let fun = Core::Lam(m, Box::new(Core::Lam(k, Box::new(body))));
        let wd = match self.class(WITH_DICT_CLASS) {
            Some(c) => c.dict_con.clone(),
            None => return self.err("withDict: GHC.Magic.Dict is not loaded"),
        };
        Ok(Core::Con(wd, vec![fun]))
    }

    /// Adds a given constraint. An equality given `a ~ b` refines the rigid variables it
    /// mentions, for the rest of the enclosing scope.
    pub fn add_given(&mut self, mut g: Given) {
        // A constraint variable known to be a class (`c b` in an instance for `c := ParsecPretty`)
        // is given as that class, so that its superclasses are given too.
        if g.pred.class == super::convert::CONSTRAINT_VAR {
            g.pred = self.metas_zonk_pred(&g.pred);
            // A tuple of constraints (`Dict (Show a, Eq a)` matched) gives each of them: its
            // evidence is the tuple of their dictionaries.
            if let Some(parts) = constraint_tuple_parts(&g.pred) {
                let n = parts.len();
                for (i, part) in parts.into_iter().enumerate() {
                    let ev = super::select_field(g.ev.clone(), &Ty::tuple_con(n), n, i, &mut || self.fresh_name("ct"));
                    self.add_given(Given { pred: part, ev });
                }
                return;
            }
        }
        let mut added_fam_eq = false;
        if is_eq_class(&g.pred.class) && g.pred.args.len() == 2 {
            let (a, b) = (g.pred.args[0].clone(), g.pred.args[1].clone());
            if self.refine_given_eq(&a, &b) {
                self.decompose_given_eq(&a, &b);
                if self.family_app(&a).is_some() || self.family_app(&b).is_some() {
                    added_fam_eq = true;
                }
            }
        }
        // The superclass equalities and `Coercible` constraints of a class given (transitively):
        // an equality equating a rigid variable to an application that mentions it
        // (`b ~ (Body b) GhcPs`) is kept as that variable's form; any other superclass equality
        // (`is ~ '[i]` of `HasSingleIndex is i`) refines rigid variables just like a direct
        // equality given; and a superclass `Coercible` (`LiftedCoercible f g x y => Coercible (f x) (g y)`)
        // is added directly as a given so `check_coercible`, `defer_under`, and `coercible_partner`
        // all see it in scope.
        let mut supers: Vec<Pred> = Vec::new();
        self.expand_pred_superclasses(&g.pred, &mut supers, 0);
        for sp in supers.into_iter().skip(1) {
            if sp.class == "GHC.Types.Coercible" && sp.args.len() == 2 {
                let args: Vec<Ty> = sp.args.iter().map(|t| self.metas.zonk(t)).collect();
                let pred = Pred { class: sp.class, args };
                if !self.givens.iter().any(|eg| pred_eq_ignoring_kind_sigs(&eg.pred, &pred)) {
                    let ev = Core::Con("Builtin.()".into(), vec![]);
                    self.givens.push(Given { pred, ev });
                }
                continue;
            }
            if !is_eq_class(&sp.class) || sp.args.len() != 2 {
                continue;
            }
            let args: Vec<Ty> = sp.args.iter().map(|t| self.metas.zonk(t)).collect();
            let mut skol_form = false;
            for (v, other) in [(&args[0], &args[1]), (&args[1], &args[0])] {
                if let Ty::Skol(id, name) = v {
                    if matches!(other, Ty::App(..)) && skol_occurs(*id, other) {
                        self.skol_apps.insert(*id, (name.clone(), other.clone()));
                        skol_form = true;
                    }
                }
            }
            if !skol_form && self.refine_given_eq(&args[0], &args[1]) {
                self.decompose_given_eq(&args[0], &args[1]);
                // One equating a family application (`Anno (GRHS GhcPs (LocatedA (Body b
                // GhcPs))) ~ EpAnnCO` of `AnnoBody b`) is given, for that application to reduce.
                if self.family_app(&args[0]).is_some() || self.family_app(&args[1]).is_some() {
                    let ev = Core::Con("Builtin.()".into(), vec![]);
                    self.givens.push(Given { pred: Pred { class: sp.class.clone(), args }, ev });
                    added_fam_eq = true;
                }
            }
        }
        let family = self.env.families.contains_key(&g.pred.class);
        // A constraint family that reduces gives what it reduces to (its evidence is their tuple).
        if family {
            if let Some(parts) = self.constraint_family_parts(&g.pred.class, &g.pred.args) {
                let n = parts.len();
                for (i, part) in parts.into_iter().enumerate() {
                    let ev = if n == 1 { g.ev.clone() } else { super::select_field(g.ev.clone(), &Ty::tuple_con(n), n, i, &mut || self.fresh_name("cg")) };
                    self.add_given(Given { pred: part, ev });
                }
            }
        }
        self.givens.push(g);
        if added_fam_eq {
            self.propagate_family_eq_givens();
        }
        if family {
            self.refine_family_givens();
        }
    }

    /// Rewrites arguments of in-scope family equality givens using other equality givens so
    /// transitive chains (`Extend l (f t) (Map f r) .! l ~ f t` together with
    /// `Extend l (f t) (Map f r) ~ Map f (Extend l t r)`) yield `Map f (Extend l t r) .! l ~ f t`
    /// within the current given scope.
    fn propagate_family_eq_givens(&mut self) {
        let mut derived: Vec<(Ty, Ty)> = Vec::new();
        for g in &self.givens {
            if !is_eq_class(&g.pred.class) || g.pred.args.len() != 2 {
                continue;
            }
            let x = self.metas.zonk(&g.pred.args[0]);
            let y = self.metas.zonk(&g.pred.args[1]);
            if self.family_app(&x).is_none() && self.family_app(&y).is_none() {
                continue;
            }
            let nx = self.normalize_eq_side(&x);
            let ny = self.normalize_eq_side(&y);
            if (nx == x && ny == y) || nx == ny {
                continue;
            }
            let exists = self.givens.iter().any(|eg| {
                is_eq_class(&eg.pred.class)
                    && eg.pred.args.len() == 2
                    && ((eg.pred.args[0] == nx && eg.pred.args[1] == ny)
                        || (eg.pred.args[0] == ny && eg.pred.args[1] == nx))
            }) || derived.iter().any(|(a, b)| (*a == nx && *b == ny) || (*a == ny && *b == nx));
            if !exists {
                derived.push((nx, ny));
                if derived.len() >= 16 {
                    break;
                }
            }
        }
        for (a, b) in derived {
            self.givens.push(Given {
                pred: Pred { class: EQ_CLASS.into(), args: vec![a, b] },
                ev: Core::Con("Builtin.()".into(), vec![]),
            });
        }
    }

    /// Decomposes a given equality between applications of the same generative constructor
    /// (`(i -> Curry xs (Curry ys i)) ~ (i -> Curry ks i)`) so inner family equalities become
    /// direct givens for normalization.
    fn decompose_given_eq(&mut self, a: &Ty, b: &Ty) {
        fn go(tc: &mut Checker, a: &Ty, b: &Ty, depth: usize) {
            if depth > 16 {
                return;
            }
            let za = tc.normalize(&tc.metas.zonk(a));
            let zb = tc.normalize(&tc.metas.zonk(b));
            let (h1, a1) = za.split_apps();
            let (h2, a2) = zb.split_apps();
            if let (Ty::Con(c1), Ty::Con(c2)) = (h1, h2) {
                if c1 == c2
                    && a1.len() == a2.len()
                    && !a1.is_empty()
                    && (!tc.env.families.contains_key(c1) || tc.is_data_family(c1))
                {
                    let pairs: Vec<(Ty, Ty)> = a1.into_iter().zip(a2).map(|(x, y)| (x.clone(), y.clone())).collect();
                    for (x, y) in pairs {
                        if x != y {
                            if tc.refine_given_eq(&x, &y) {
                                if tc.family_app(&x).is_some() || tc.family_app(&y).is_some() {
                                    tc.givens.push(Given {
                                        pred: Pred { class: EQ_CLASS.into(), args: vec![x.clone(), y.clone()] },
                                        ev: Core::Con("Builtin.()".into(), vec![]),
                                    });
                                }
                                go(tc, &x, &y, depth + 1);
                            }
                        }
                    }
                }
            }
        }
        go(self, a, b, 0);
    }

    /// Refines rigid variables from a given equality `a ~ b`, flattening self-mentioning family
    /// applications under a constructor head (`ys ~ (Head ys ': Tail ys)` becomes `ys ~ (s0 ': s1)`,
    /// after which `Head ys` reduces to `s0` and `Tail ys` to `s1`). Returns `false` when the
    /// equality is inconsistent and was rolled back.
    fn refine_given_eq(&mut self, a: &Ty, b: &Ty) -> bool {
        let za0 = self.normalize(&self.metas.zonk(a));
        let zb0 = self.normalize(&self.metas.zonk(b));
        let saved_skol_kinds = self.skol_kinds.clone();
        for (lhs, rhs) in [(&za0, &zb0), (&zb0, &za0)] {
            if let Ty::Skol(id, _) = lhs {
                if !self.skol_kinds.contains_key(id) {
                    if let Some(k) = self.kind_name_of(rhs) {
                        self.skol_kinds.insert(*id, k);
                    }
                }
            }
        }
        let metas_cp = self.metas.checkpoint();
        let saved_binds = self.metas.skol_binds.clone();
        let saved_skol_kind_tys = self.skol_kind_tys.clone();
        if self.metas.unify_refine(&za0, &zb0).is_ok() {
            if self.metas.skol_binds.len() != saved_binds.len() {
                if self.attach_skol_kind_sigs().is_ok() {
                    self.metas.commit(metas_cp);
                    return true;
                }
                self.metas.rollback(metas_cp);
                self.metas.skol_binds = saved_binds;
                self.skol_kinds = saved_skol_kinds;
                self.skol_kind_tys = saved_skol_kind_tys;
                return false;
            }
            self.metas.commit(metas_cp);
        } else {
            self.metas.rollback(metas_cp);
            self.metas.skol_binds = saved_binds;
            self.skol_kinds = saved_skol_kinds;
            self.skol_kind_tys = saved_skol_kind_tys;
            return false;
        }
        let za = self.normalize(&self.metas.zonk(&za0));
        let zb = self.normalize(&self.metas.zonk(&zb0));
        for (v, rhs) in [(&za, &zb), (&zb, &za)] {
            let Ty::Skol(id, _) = v else { continue };
            let (Ty::Con(head), args) = rhs.split_apps() else { continue };
            if args.is_empty() || self.env.families.contains_key(head) || !skol_occurs(*id, rhs) {
                continue;
            }
            let mut fsks: Vec<(Ty, Ty)> = Vec::new();
            let flat = self.flatten_skol_fams(rhs, *id, &mut fsks);
            if !fsks.is_empty() && !skol_occurs(*id, &flat) {
                let metas_cp = self.metas.checkpoint();
                let saved_binds = self.metas.skol_binds.clone();
                let saved_skol_kind_tys = self.skol_kind_tys.clone();
                if self.metas.unify_refine(v, &flat).is_ok() && self.attach_skol_kind_sigs().is_ok() {
                    self.metas.commit(metas_cp);
                    for (orig, fsk) in fsks {
                        let reduced = self.normalize(&self.metas.zonk(&orig));
                        if reduced != fsk {
                            self.givens.push(Given {
                                pred: Pred { class: EQ_CLASS.into(), args: vec![orig, fsk] },
                                ev: Core::Con("Builtin.()".into(), vec![]),
                            });
                        }
                    }
                    return true;
                }
                self.metas.rollback(metas_cp);
                self.metas.skol_binds = saved_binds;
                self.skol_kinds = saved_skol_kinds;
                self.skol_kind_tys = saved_skol_kind_tys;
                return false;
            }
        }
        true
    }

    /// Replaces maximal type-family applications inside `t` that mention skolem `id` with fresh
    /// skolems, recording each `(original, fresh)` pair.
    fn flatten_skol_fams(&mut self, t: &Ty, id: u32, out: &mut Vec<(Ty, Ty)>) -> Ty {
        if self.family_app(t).is_some() && skol_occurs(id, t) {
            if let Some((_, existing)) = out.iter().find(|(orig, _)| orig == t) {
                return existing.clone();
            }
            let fsk = self.metas.fresh_skolem("fsk");
            out.push((t.clone(), fsk.clone()));
            return fsk;
        }
        match t {
            Ty::App(f, a) => {
                let f2 = self.flatten_skol_fams(f, id, out);
                let a2 = self.flatten_skol_fams(a, id, out);
                Ty::app(f2, a2)
            }
            _ => t.clone(),
        }
    }

    /// Whether the current givens are contradictory (`TypeError ...`, `Unsatisfiable ...`,
    /// or an equality between two demonstrably distinct constructors such as `'[] ~ (x ': xs)`),
    /// making wanted equalities in this scope vacuously satisfied.
    pub(super) fn has_insoluble_given(&self) -> bool {
        if self.find_unsatisfiable_given().is_some() {
            return true;
        }
        self.givens.iter().any(|g| {
            if g.pred.class == "TypeError" || g.pred.class.ends_with(".TypeError") {
                return true;
            }
            if is_eq_class(&g.pred.class) && g.pred.args.len() == 2 {
                let a = self.normalize(&self.metas.zonk(&g.pred.args[0]));
                let b = self.normalize(&self.metas.zonk(&g.pred.args[1]));
                return self.types_apart(&a, &b);
            }
            false
        })
    }

    /// Whether two normalized types have incompatible rigid structure.
    fn types_apart(&self, a: &Ty, b: &Ty) -> bool {
        let (ha, aargs) = a.split_apps();
        let (hb, bargs) = b.split_apps();
        match (ha, hb) {
            (Ty::Con(ca), Ty::Con(cb))
                if !self.env.families.contains_key(ca) && !self.env.families.contains_key(cb) =>
            {
                ca != cb
                    || aargs.len() != bargs.len()
                    || aargs.iter().zip(bargs).any(|(x, y)| self.types_apart(x, y))
            }
            _ => false,
        }
    }

    /// Constraint-family givens (including those reached as superclasses of a given, such as
    /// `SameShapeAs xs ys` of `AllZip c xs ys`) that now reduce (`If (s == System) (a ~ B, ..) ()`
    /// once a GADT match has refined `s`): the equalities they reduce to refine the types in scope.
    pub fn refine_family_givens(&mut self) {
        for _ in 0..8 {
            let before = self.metas.skol_binds.len();
            let mut avail: Vec<Pred> = Vec::new();
            for g in self.givens.iter().rev() {
                self.superclass_closure(&g.pred, &mut avail, 0);
            }
            for p in avail {
                if !self.env.families.contains_key(&p.class) {
                    continue;
                }
                let applied = Ty::apps(Ty::con(&p.class), p.args.iter().map(|t| self.metas.zonk(t)).collect());
                let reduced = self.normalize(&applied);
                if reduced == applied {
                    continue;
                }
                for part in super::convert::ty_to_preds(&reduced) {
                    if is_eq_class(&part.class) && part.args.len() == 2 {
                        self.refine_given_eq(&part.args[0], &part.args[1]);
                    }
                }
            }
            if self.metas.skol_binds.len() == before {
                break;
            }
        }
    }

    /// Solves what can be solved. Returns evidence bindings and the residual wanteds
    /// that still mention unsolved unification variables.
    pub fn solve(&mut self, wanteds: Vec<Wanted>) -> TR<(Vec<(String, Core)>, Vec<Wanted>)> {
        self.solve_constraints(wanteds, false)
    }

    /// Leaves missing constraints for a caller that knows the context to report.
    pub(super) fn solve_allowing_unsolved(&mut self, wanteds: Vec<Wanted>) -> TR<(Vec<(String, Core)>, Vec<Wanted>)> {
        self.solve_constraints(wanteds, true)
    }

    fn solve_constraints(&mut self, wanteds: Vec<Wanted>, keep_unsolved: bool) -> TR<(Vec<(String, Core)>, Vec<Wanted>)> {
        let mut errs = Vec::new();
        self.retry_deferred_collecting(&mut errs);
        let mut binds = Vec::new();
        let mut pending = wanteds;
        // Constraints set aside on unknown types are tried again when solving others (a fundep
        // improvement, an equality) has made their types known.
        for _round in 0..64 {
            let before: Vec<Pred> = pending.iter().map(|w| self.metas_zonk_pred(&w.pred)).collect();
            let (b, residual) = self.solve_round(std::mem::take(&mut pending), keep_unsolved, &mut errs);
            binds.extend(b);
            self.retry_deferred_collecting(&mut errs);
            let progressed = residual.len() != before.len()
                || residual.iter().zip(&before).any(|(w, p)| self.metas_zonk_pred(&w.pred) != *p);
            pending = residual;
            if pending.is_empty() || !progressed {
                break;
            }
        }
        // GHC Proposal #433: an in-scope `Unsatisfiable msg` given entails any remaining wanted
        // constraint (even with ambiguous unification variables or missing instances).
        if !pending.is_empty() && !self.givens.is_empty() {
            if let Some((unsat_cls, unsat_ev)) = self.find_unsatisfiable_given() {
                for w in std::mem::take(&mut pending) {
                    let pred = self.metas_zonk_pred(&w.pred);
                    let ev = self.unsatisfiable_evidence(&unsat_cls, &unsat_ev, &pred);
                    binds.push((w.ev, ev));
                }
            }
        }
        if !errs.is_empty() {
            let mut it = errs.into_iter();
            let first = it.next().unwrap();
            for e in it {
                self.record_error(e);
            }
            return Err(first);
        }
        Ok((binds, pending))
    }

    /// One pass of the solver over a list of wanteds.
    fn solve_round(
        &mut self, wanteds: Vec<Wanted>, keep_unsolved: bool, errs: &mut Vec<super::TcError>,
    ) -> (Vec<(String, Core)>, Vec<Wanted>) {
        let mut work = wanteds;
        let mut binds = Vec::new();
        let mut residual = Vec::new();
        let mut unsat_given: Option<Option<(String, Core)>> = None;
        // The wanteds this round solves from an instance or a quantified given, by evidence: one
        // met again (a cycle, `Eq (Fix p a)` needing `Eq (p (Fix p a) a)` needing itself through
        // `Eq2 p`) is the same dictionary, recursively, as GHC builds it.
        let mut solving: Vec<(Pred, String)> = Vec::new();
        let mut ancestor_of: std::collections::HashMap<String, String> = std::collections::HashMap::new();
        let mut active_preds: std::collections::HashMap<String, Pred> = std::collections::HashMap::new();
        let mut depths: std::collections::HashMap<String, usize> = std::collections::HashMap::new();
        let mut steps: usize = 0;
        const MAX_REDUCTION_DEPTH: usize = 250;
        const MAX_REDUCTION_STEPS: usize = 50_000;
        while let Some(w) = work.pop() {
            let depth = depths.get(&w.ev).copied().unwrap_or(0);
            steps += 1;
            if let Err(e) = self.improve(&w.pred) {
                if let Some((unsat_cls, unsat_ev)) =
                    unsat_given.get_or_insert_with(|| self.find_unsatisfiable_given()).clone()
                {
                    let pred = self.metas_zonk_pred(&w.pred);
                    let ev = self.unsatisfiable_evidence(&unsat_cls, &unsat_ev, &pred);
                    binds.push((w.ev.clone(), ev));
                    continue;
                }
                errs.push(e);
                binds.push((w.ev.clone(), Core::Fail("unsolved constraint".into())));
                continue;
            }
            let mut pred = self.metas_zonk_pred(&w.pred);
            // An application a rigid variable equals (`Body b GhcPs` for `b`) is that variable.
            if !self.skol_apps.is_empty() {
                pred.args = pred.args.iter().map(|a| self.contract_skol_apps(a)).collect();
            }
            if depth >= MAX_REDUCTION_DEPTH || steps > MAX_REDUCTION_STEPS {
                errs.push(super::TcError {
                    loc: w.loc,
                    msg: format!(
                        "Reduction stack overflow; size = {depth}\nWhen simplifying the following type: {}",
                        self.show_pred(&pred)
                    ),
                });
                break;
            }
            if let Some((_, ev)) = solving.iter().find(|(p, _)| pred_eq_ignoring_kind_sigs(p, &pred)) {
                binds.push((w.ev.clone(), Core::Var(ev.clone())));
                continue;
            }
            // Direct recursive cycle to an ancestor goal (even when the predicate still contains
            // unification variables, e.g. `optics-core`'s self-recursive `TypeInferenceLoop`).
            let mut anc = ancestor_of.get(&w.ev);
            let mut cycle_ev = None;
            while let Some(a) = anc {
                if let Some(ap) = active_preds.get(a) {
                    if pred_eq_ignoring_kind_sigs(&self.metas_zonk_pred(ap), &pred) {
                        cycle_ev = Some(a.clone());
                        break;
                    }
                }
                anc = ancestor_of.get(a);
            }
            if let Some(ev) = cycle_ev {
                binds.push((w.ev.clone(), Core::Var(ev)));
                continue;
            }
            // A wanted tuple of constraints: each is wanted, the evidence is their tuple.
            if let Some(parts) = constraint_tuple_parts(&pred) {
                let n = parts.len();
                let mut evs = Vec::with_capacity(n);
                let mut sub_wanteds = Vec::with_capacity(n);
                for part in parts {
                    let ev = self.fresh_name("ctw");
                    depths.insert(ev.clone(), depth + 1);
                    ancestor_of.insert(ev.clone(), w.ev.clone());
                    evs.push(Core::Var(ev.clone()));
                    sub_wanteds.push(Wanted { pred: part, ev, loc: w.loc, origin: w.origin.clone() });
                }
                push_subgoals(&mut work, sub_wanteds);
                binds.push((w.ev.clone(), Core::Con(Ty::tuple_con(n), evs)));
                continue;
            }
            if is_eq_class(&pred.class) && pred.args.len() == 2 {
                let saved_loc = self.loc;
                if w.loc.line != 0 {
                    self.loc = w.loc;
                }
                if let Err(e) = self.unify_at(&pred.args[0], &pred.args[1]) {
                    if !self.has_insoluble_given() {
                        errs.push(e);
                    }
                }
                self.loc = saved_loc;
                binds.push((w.ev.clone(), Core::Con("Builtin.()".into(), vec![])));
                continue;
            }
            // A constraint family (`type family C a :: Constraint`) that reduces to no class
            // constraints holds; its evidence is unused.
            if self.env.families.contains_key(&pred.class) {
                // Its evidence is the tuple of the dictionaries of what it reduces to (a given of
                // it provides them: `KnownConstructor con` gives `KnownNat (GhcDiagnosticCode con)`).
                if let Some(parts) = self.constraint_family_parts(&pred.class, &pred.args) {
                    let mut evs = Vec::with_capacity(parts.len());
                    let mut sub_wanteds = Vec::with_capacity(parts.len());
                    for p in parts {
                        let ev = self.fresh_name("cf");
                        depths.insert(ev.clone(), depth + 1);
                        ancestor_of.insert(ev.clone(), w.ev.clone());
                        evs.push(Core::Var(ev.clone()));
                        sub_wanteds.push(Wanted { pred: p, ev, loc: w.loc, origin: w.origin.clone() });
                    }
                    push_subgoals(&mut work, sub_wanteds);
                    let n = evs.len();
                    let ev = match n {
                        0 => Core::Con("Builtin.()".into(), vec![]),
                        1 => evs.pop().unwrap_or(Core::Con("Builtin.()".into(), vec![])),
                        _ => Core::Con(Ty::tuple_con(n), evs),
                    };
                    binds.push((w.ev.clone(), ev));
                    continue;
                }
                // A stuck constraint family may still be provided directly by a given (`Extra k p`),
                // whose dictionary must be forwarded rather than replaced by unit.
                if let Some(ev) = self.find_given(&pred) {
                    binds.push((w.ev.clone(), ev));
                    continue;
                }
                if pred.class == "TypeError" || pred.class.ends_with(".TypeError") {
                    if self.has_insoluble_given() {
                        binds.push((w.ev.clone(), Core::Fail("TypeError".into())));
                        continue;
                    }
                    if keep_unsolved {
                        residual.push(Wanted { pred, ..w });
                        continue;
                    }
                    let msg = format!("Custom type error: {}", self.show_pred(&pred));
                    errs.push(super::TcError { loc: w.loc, msg });
                    binds.push((w.ev.clone(), Core::Fail("TypeError".into())));
                    continue;
                }
                if keep_unsolved {
                    residual.push(Wanted { pred, ..w });
                    continue;
                }
                // A stuck family constraint is taken to hold: its evidence is never inspected,
                // and GHC's own proof (from the pattern that provides it) is not reproduced here.
                if !self.pred_has_metas(&pred) {
                    binds.push((w.ev.clone(), Core::Con("Builtin.()".into(), vec![])));
                    continue;
                }
            }
            // DataToTag is solved by the compiler for every data type: the tag of a value's constructor.
            if pred.class == DATA_TO_TAG_CLASS && pred.args.len() == 1 {
                if let Some(ev) = self.data_to_tag_evidence(&pred) {
                    binds.push((w.ev.clone(), ev));
                    continue;
                }
            }
            // Typeable is solved by the compiler: a representation built from the type's structure.
            if pred.class == TYPEABLE_CLASS && pred.args.len() == 1 {
                match self.typeable_evidence(&pred, &w.ev, &mut work, w.loc) {
                    Ok(Some(ev)) => {
                        binds.push((w.ev.clone(), ev));
                        continue;
                    }
                    Ok(None) => {}
                    Err(e) => {
                        if let Some((unsat_cls, unsat_ev)) =
                            unsat_given.get_or_insert_with(|| self.find_unsatisfiable_given()).clone()
                        {
                            let ev = self.unsatisfiable_evidence(&unsat_cls, &unsat_ev, &pred);
                            binds.push((w.ev.clone(), ev));
                            continue;
                        }
                        errs.push(e);
                        binds.push((w.ev.clone(), Core::Fail("unsolved constraint".into())));
                        continue;
                    }
                }
            }
            // `withDict @C m k`: the compiler solves `WithDict C meth` for a single-method class.
            if pred.class == WITH_DICT_CLASS && pred.args.len() == 2 {
                match self.with_dict_evidence(&pred) {
                    Ok(ev) => binds.push((w.ev.clone(), ev)),
                    Err(e) => {
                        if let Some((unsat_cls, unsat_ev)) =
                            unsat_given.get_or_insert_with(|| self.find_unsatisfiable_given()).clone()
                        {
                            let ev = self.unsatisfiable_evidence(&unsat_cls, &unsat_ev, &pred);
                            binds.push((w.ev.clone(), ev));
                        } else {
                            errs.push(e);
                            binds.push((w.ev.clone(), Core::Fail("unsolved constraint".into())));
                        }
                    }
                }
                continue;
            }
            // Representational equality: check newtype unwrapping, type constructor roles,
            // and given Coercible/equality constraints. When a side is still a bare unification
            // variable (`let jsval = coerce obj`), keep the constraint residual so the
            // monomorphism restriction keeps the binding monomorphic.
            if pred.class == "GHC.Types.Coercible" {
                if pred.args.len() == 2 {
                    self.coercions.push((pred.args[0].clone(), pred.args[1].clone()));
                    let a_meta = matches!(self.metas.prune(&pred.args[0]), Ty::Meta(_));
                    let b_meta = matches!(self.metas.prune(&pred.args[1]), Ty::Meta(_));
                    match self.check_coercible(&pred.args[0], &pred.args[1]) {
                        CoerceResult::Solved => {
                            if a_meta || b_meta {
                                residual.push(Wanted { pred, ..w });
                            } else {
                                binds.push((w.ev.clone(), Core::Con("Builtin.()".into(), vec![])));
                            }
                            continue;
                        }
                        CoerceResult::Defer => {
                            residual.push(Wanted { pred, ..w });
                            continue;
                        }
                        CoerceResult::Fail(msg) => {
                            let rev_pred = Pred {
                                class: pred.class.clone(),
                                args: vec![pred.args[1].clone(), pred.args[0].clone()],
                            };
                            if let Some((_, ctx)) = self
                                .find_quantified_given(&pred)
                                .or_else(|| self.find_quantified_given(&rev_pred))
                            {
                                active_preds.insert(w.ev.clone(), pred.clone());
                                if !self.pred_has_metas(&pred) {
                                    solving.push((pred.clone(), w.ev.clone()));
                                }
                                let mut sub_wanteds = Vec::with_capacity(ctx.len());
                                for p in ctx {
                                    let e = self.fresh_name("qd");
                                    depths.insert(e.clone(), depth + 1);
                                    ancestor_of.insert(e.clone(), w.ev.clone());
                                    sub_wanteds.push(Wanted { pred: p, ev: e, loc: w.loc, origin: w.origin.clone() });
                                }
                                push_subgoals(&mut work, sub_wanteds);
                                binds.push((w.ev.clone(), Core::Con("Builtin.()".into(), vec![])));
                                continue;
                            }
                            if unsat_given.get_or_insert_with(|| self.find_unsatisfiable_given()).is_some() {
                                binds.push((w.ev.clone(), Core::Con("Builtin.()".into(), vec![])));
                                continue;
                            }
                            errs.push(TcError { loc: w.loc, msg });
                            binds.push((w.ev.clone(), Core::Fail("unsolved constraint".into())));
                            continue;
                        }
                    }
                }
                binds.push((w.ev.clone(), Core::Con("Builtin.()".into(), vec![])));
                continue;
            }
            if pred.class.starts_with('?') {
                // An implicit parameter is solved by the innermost binding of that name. A call
                // of a HasCallStack function pushes its frame onto the enclosing stack, which is
                // the empty stack when there is none.
                let site = if pred.class == "?callStack" { self.callsites.get(&w.ev).cloned() } else { None };
                let given = self.givens.iter().rev().find(|g| g.pred.class == pred.class).cloned();
                match given {
                    Some(g) => {
                        if let Err(e) = self.unify_at(&g.pred.args[0], &pred.args[0]) {
                            if let Some((unsat_cls, unsat_ev)) =
                                unsat_given.get_or_insert_with(|| self.find_unsatisfiable_given()).clone()
                            {
                                let ev = self.unsatisfiable_evidence(&unsat_cls, &unsat_ev, &pred);
                                binds.push((w.ev.clone(), ev));
                                continue;
                            }
                            errs.push(e);
                            binds.push((w.ev.clone(), Core::Fail("unsolved constraint".into())));
                            continue;
                        }
                        let ev = match site {
                            Some((f, l)) => self.push_call_frame(&f, l, g.ev.clone()),
                            None => g.ev.clone(),
                        };
                        binds.push((w.ev.clone(), ev));
                    }
                    // Any implicit parameter of type CallStack with no binding is the empty stack,
                    // as in GHC (basement's `?callstack`).
                    None if (pred.class == "?callStack"
                        || matches!(self.metas.zonk(&pred.args[0]), Ty::Con(c) if c == "GHC.Internal.Stack.Types.CallStack"))
                        && self.env.values.contains_key("GHC.Internal.Stack.Types.emptyCallStack") =>
                    {
                        if let Err(e) = self.unify_at(&Ty::con("GHC.Internal.Stack.Types.CallStack"), &pred.args[0]) {
                            if let Some((unsat_cls, unsat_ev)) =
                                unsat_given.get_or_insert_with(|| self.find_unsatisfiable_given()).clone()
                            {
                                let ev = self.unsatisfiable_evidence(&unsat_cls, &unsat_ev, &pred);
                                binds.push((w.ev.clone(), ev));
                                continue;
                            }
                            errs.push(e);
                            binds.push((w.ev.clone(), Core::Fail("unsolved constraint".into())));
                            continue;
                        }
                        let empty = Core::Var("GHC.Internal.Stack.Types.emptyCallStack".into());
                        let ev = match site {
                            Some((f, l)) => self.push_call_frame(&f, l, empty),
                            None => empty,
                        };
                        binds.push((w.ev.clone(), ev));
                    }
                    // `HasExceptionContext` (the `SomeException` constructor's) with no binding:
                    // the empty context, as GHC defaults it.
                    None if pred.class == "?exceptionContext"
                        && self.env.values.contains_key("GHC.Internal.Exception.Context.emptyExceptionContext") =>
                    {
                        if let Err(e) = self.unify_at(&Ty::con("GHC.Internal.Exception.Context.ExceptionContext"), &pred.args[0]) {
                            if let Some((unsat_cls, unsat_ev)) =
                                unsat_given.get_or_insert_with(|| self.find_unsatisfiable_given()).clone()
                            {
                                let ev = self.unsatisfiable_evidence(&unsat_cls, &unsat_ev, &pred);
                                binds.push((w.ev.clone(), ev));
                                continue;
                            }
                            errs.push(e);
                            binds.push((w.ev.clone(), Core::Fail("unsolved constraint".into())));
                            continue;
                        }
                        binds.push((w.ev.clone(), Core::Var("GHC.Internal.Exception.Context.emptyExceptionContext".into())));
                    }
                    None => residual.push(Wanted { pred, ..w }),
                }
                continue;
            }
            // A wanted quantified constraint: its head is solved under rigid variables, with its
            // context as givens.
            if pred.class == QUANTIFIED_CLASS {
                // A head applying a constraint variable not yet known (`forall a. c (T a)` with `c`
                // decided later by a functional dependency) waits.
                if let Ty::Forall(_, _, head) = self.metas.zonk(&pred.args[0]) {
                    if matches!(head.split_apps().0, Ty::Meta(_)) {
                        residual.push(Wanted { pred, ..w });
                        continue;
                    }
                }
                // An implication whose context's types are not known yet (see
                // `Checker::defer_under`) waits for them, unless its head fixes them through a
                // functional dependency (`IP name a0 => IP name a`: `a0 := a`).
                if self.quantified_waits(&pred) {
                    if let Err(e) = self.improve_quantified(&pred) {
                        if let Some((unsat_cls, unsat_ev)) =
                            unsat_given.get_or_insert_with(|| self.find_unsatisfiable_given()).clone()
                        {
                            let ev = self.unsatisfiable_evidence(&unsat_cls, &unsat_ev, &pred);
                            binds.push((w.ev.clone(), ev));
                            continue;
                        }
                        errs.push(e);
                        binds.push((w.ev.clone(), Core::Fail("unsolved constraint".into())));
                        continue;
                    }
                }
                let pred = self.metas_zonk_pred(&pred);
                if self.quantified_waits(&pred) {
                    if let Some(ev) = self.try_solve_waiting_coercible_implication(&pred) {
                        binds.push((w.ev.clone(), ev));
                        continue;
                    }
                    residual.push(Wanted { pred, ..w });
                    continue;
                }
                match self.solve_quantified(&pred, w.loc, keep_unsolved) {
                    Ok(Some(ev)) => binds.push((w.ev.clone(), ev)),
                    Ok(None) => residual.push(Wanted { pred, ..w }),
                    Err(e) => {
                        if let Some((unsat_cls, unsat_ev)) =
                            unsat_given.get_or_insert_with(|| self.find_unsatisfiable_given()).clone()
                        {
                            let ev = self.unsatisfiable_evidence(&unsat_cls, &unsat_ev, &pred);
                            binds.push((w.ev.clone(), ev));
                        } else {
                            errs.push(e);
                            binds.push((w.ev.clone(), Core::Fail("unsolved constraint".into())));
                        }
                    }
                }
                continue;
            }
            if let Some(ev) = self.find_given(&pred) {
                binds.push((w.ev.clone(), ev));
                continue;
            }
            // `withTypeable (typeRepKind tr) ...` introduces `Typeable ?m` for an unconstrained
            // kind variable because `TypeRep (a :: k)` erases `k`. When a rigid kind variable
            // `Typeable k` is wanted in that scope, unify `?m` with `k` and forward its dictionary.
            if pred.class == TYPEABLE_CLASS
                && pred.args.len() == 1
                && matches!(self.metas.prune(&pred.args[0]), Ty::Skol(..))
            {
                let open_given = self.givens.iter().rev().find_map(|g| {
                    if g.pred.class == TYPEABLE_CLASS && g.pred.args.len() == 1 {
                        if let Ty::Meta(m) = self.metas.prune(&g.pred.args[0]) {
                            return Some((m, g.ev.clone()));
                        }
                    }
                    None
                });
                if let Some((m, ev)) = open_given {
                    if self.unify_at(&Ty::Meta(m), &pred.args[0]).is_ok() {
                        binds.push((w.ev.clone(), ev));
                        continue;
                    }
                }
            }
            // KnownNat, KnownSymbol and KnownChar at a literal type: the compiler builds the dictionary.
            if let Some(ev) = self.known_literal_evidence(&pred) {
                binds.push((w.ev.clone(), ev));
                continue;
            }
            // HasField "field" (T args) a for record types: the compiler builds the selector dictionary.
            if pred.class == HAS_FIELD_CLASS && pred.args.len() == 3 {
                match self.has_field_evidence(&pred) {
                    Ok(Some(ev)) => {
                        binds.push((w.ev.clone(), ev));
                        continue;
                    }
                    Ok(None) => {}
                    Err(e) => {
                        if let Some((unsat_cls, unsat_ev)) =
                            unsat_given.get_or_insert_with(|| self.find_unsatisfiable_given()).clone()
                        {
                            let ev = self.unsatisfiable_evidence(&unsat_cls, &unsat_ev, &pred);
                            binds.push((w.ev.clone(), ev));
                            continue;
                        }
                        errs.push(e);
                        binds.push((w.ev.clone(), Core::Fail("unsolved constraint".into())));
                        continue;
                    }
                }
            }
            // A quantified given whose head (or a superclass of it) matches: a local instance.
            if let Some((ev, ctx)) = self.find_quantified_given(&pred) {
                active_preds.insert(w.ev.clone(), pred.clone());
                if !self.pred_has_metas(&pred) {
                    solving.push((pred.clone(), w.ev.clone()));
                }
                let mut core = ev;
                let mut evs = Vec::new();
                let mut sub_wanteds = Vec::with_capacity(ctx.len());
                for p in ctx {
                    let e = self.fresh_name("qd");
                    depths.insert(e.clone(), depth + 1);
                    ancestor_of.insert(e.clone(), w.ev.clone());
                    evs.push(e.clone());
                    sub_wanteds.push(Wanted { pred: p, ev: e, loc: w.loc, origin: w.origin.clone() });
                }
                push_subgoals(&mut work, sub_wanteds);
                // The context's dictionaries go to the given; the superclass selection follows.
                core = core_apply_base(core, &evs);
                binds.push((w.ev.clone(), core));
                continue;
            }
            match self.find_instance_checked(&pred) {
                InstLookup::Found { dict: inst_dict, ctx, unsafe_overlap_with } => {
                    // GHC Note [Instance and Given overlap]: if an in-scope given (or one of its
                    // superclasses) could match a wanted once its unification variables are known,
                    // do not commit to a top-level instance yet — even an `INCOHERENT` one
                    // (polysemy's `subsume_ = hoistSem $ hoist subsume_ . subsumeUnion` checks
                    // `hoist subsume_` before `subsumeUnion` fixes `?r1 := r`, and random-fu's
                    // `res = resolutionOf2 x` has `HasResolution r0` beside given `HasResolution r`).
                    if !self.givens.is_empty() && self.pred_has_metas(&pred) && self.given_could_match(&pred) {
                        residual.push(Wanted { pred, ..w });
                        continue;
                    }
                    if let Some(other_mod) = unsafe_overlap_with {
                        match self.safe_mode {
                            crate::syntax::extensions::SafeMode::Safe => {
                                let pred_str = self.show_pred(&pred);
                                let arising = w.origin.describe();
                                let shown_mod = crate::rename::display_module_name(&other_mod);
                                let msg = format!(
                                    "Unsafe overlapping instances for ‘{pred_str}’ {arising}\n  The matching instance is compiled in a Safe module and as such can only\n  overlap instances from the same module, however it overlaps an instance\n  defined in ‘{shown_mod}’."
                                );
                                errs.push(super::TcError { loc: w.loc, msg });
                                binds.push((w.ev.clone(), Core::Fail("unsafe overlapping instance".into())));
                                continue;
                            }
                            crate::syntax::extensions::SafeMode::None => {
                                if !self.speculative {
                                    self.inferred_unsafe = true;
                                }
                            }
                            crate::syntax::extensions::SafeMode::Trustworthy
                            | crate::syntax::extensions::SafeMode::Unsafe => {}
                        }
                    }
                    let ctx = self.instantiate_unbound(ctx);
                    active_preds.insert(w.ev.clone(), pred.clone());
                    if !self.pred_has_metas(&pred) {
                        solving.push((pred.clone(), w.ev.clone()));
                    }
                    let mut args = Vec::with_capacity(ctx.len());
                    let mut sub_wanteds = Vec::with_capacity(ctx.len());
                    for cp in ctx {
                        let ev = self.fresh_name("d");
                        depths.insert(ev.clone(), depth + 1);
                        ancestor_of.insert(ev.clone(), w.ev.clone());
                        args.push(Core::Var(ev.clone()));
                        sub_wanteds.push(Wanted {
                            pred: cp,
                            ev,
                            loc: w.loc,
                            origin: w.origin.clone(),
                        });
                    }
                    push_subgoals(&mut work, sub_wanteds);
                    let core = args
                        .into_iter()
                        .fold(Core::Var(inst_dict), |f, a| Core::App(Box::new(f), Box::new(a)));
                    binds.push((w.ev.clone(), core));
                }
                InstLookup::Overlapping(heads) => {
                    if keep_unsolved || self.pred_has_metas(&pred) {
                        residual.push(Wanted { pred, ..w });
                    } else if let Some((unsat_cls, unsat_ev)) =
                        unsat_given.get_or_insert_with(|| self.find_unsatisfiable_given()).clone()
                    {
                        let ev = self.unsatisfiable_evidence(&unsat_cls, &unsat_ev, &pred);
                        binds.push((w.ev.clone(), ev));
                    } else {
                        let pred_str = self.show_pred(&pred);
                        let arising = w.origin.describe();
                        let matching = heads.iter().map(|h| format!("  instance {h}")).collect::<Vec<_>>().join("\n");
                        let msg = format!(
                            "Overlapping instances for ‘{pred_str}’ {arising}\nMatching instances:\n{matching}"
                        );
                        errs.push(super::TcError { loc: w.loc, msg });
                        binds.push((w.ev.clone(), Core::Fail("overlapping instance".into())));
                    }
                }
                InstLookup::NotFound => {
                    if keep_unsolved || self.pred_has_metas(&pred) {
                        residual.push(Wanted { pred, ..w });
                    } else if let Some((unsat_cls, unsat_ev)) =
                        unsat_given.get_or_insert_with(|| self.find_unsatisfiable_given()).clone()
                    {
                        let ev = self.unsatisfiable_evidence(&unsat_cls, &unsat_ev, &pred);
                        binds.push((w.ev.clone(), ev));
                    } else {
                        let pred_str = self.show_pred(&pred);
                        let arising = w.origin.describe();
                        let msg = if !self.givens.is_empty() && pred_has_skolems(&self.metas, &pred) {
                            format!("Could not deduce ‘{pred_str}’ {arising}")
                        } else {
                            format!("No instance for ‘{pred_str}’ {arising}")
                        };
                        errs.push(super::TcError { loc: w.loc, msg });
                        binds.push((w.ev.clone(), Core::Fail("unsolved constraint".into())));
                    }
                }
            }
        }
        (binds, residual)
    }

    /// Best-effort improvement unification for derived equalities: unifies family-free terms
    /// directly and decomposes matching injective type constructors.
    fn unify_derived(&mut self, a: &Ty, b: &Ty) {
        let a = self.normalize(&self.metas.zonk(a));
        let b = self.normalize(&self.metas.zonk(b));
        if super::families::eq_ignoring_kind_sigs(&a, &b) {
            return;
        }
        if !self.has_family(&a) && !self.has_family(&b) {
            let _ = self.metas.unify(&a, &b);
            return;
        }
        let (ha, aa) = a.split_apps();
        let (hb, bb) = b.split_apps();
        if let (Ty::Con(ca), Ty::Con(cb)) = (ha, hb) {
            if ca == cb
                && aa.len() == bb.len()
                && !self.env.families.contains_key(ca)
                && !self.env.synonyms.contains_key(ca)
            {
                let pairs: Vec<(Ty, Ty)> = aa.into_iter().cloned().zip(bb.into_iter().cloned()).collect();
                for (x, y) in pairs {
                    self.unify_derived(&x, &y);
                }
            }
        }
    }

    /// Functional-dependency improvement: when the determining arguments of a predicate match an
    /// instance, the determined arguments are unified with the instance's.
    /// Whether `improve` can make any progress for a predicate of class `cls`
    /// (i.e., `cls` has functional dependencies, or a transitive superclass has
    /// functional dependencies or is an equality constraint).
    fn class_can_improve(&self, cls: &str) -> bool {
        fn go<'a>(tc: &'a Checker, cls: &'a str, seen: &mut HashSet<&'a str>, depth: usize) -> bool {
            if depth > 20 || !seen.insert(cls) {
                return false;
            }
            if depth > 0 && is_eq_class(cls) {
                return true;
            }
            let Some(info) = tc.class(cls) else { return false };
            if !info.fundeps.is_empty() {
                return true;
            }
            info.supers.iter().any(|sup| go(tc, &sup.class, seen, depth + 1))
        }
        let mut seen = HashSet::new();
        go(self, cls, &mut seen, 0)
    }

    pub(super) fn improve_pending_wanteds(&mut self) -> TR<()> {
        if self.wanted.is_empty() {
            return Ok(());
        }
        let pending: Vec<Pred> = self
            .wanted
            .iter()
            .filter(|w| self.class_can_improve(&w.pred.class))
            .map(|w| w.pred.clone())
            .collect();
        for p in &pending {
            self.improve(p)?;
        }
        Ok(())
    }

    pub fn improve(&mut self, p: &Pred) -> TR<()> {
        self.improve_own(p)?;
        // The superclasses' dependencies improve it too (megaparsec's `MonadParsecDbg e s m`, whose
        // superclass `MonadParsec e s m` has `m -> e s`): their arguments are the predicate's.
        let mut supers = Vec::new();
        self.superclass_closure(p, &mut supers, 0);
        let mut interacted_deferred = false;
        for q in supers.into_iter().skip(1) {
            if is_eq_class(&q.class) && q.args.len() == 2 {
                let a = self.normalize(&self.metas.zonk(&q.args[0]));
                let b = self.normalize(&self.metas.zonk(&q.args[1]));
                if (self.has_metas(&a) || self.has_metas(&b)) && !self.has_family(&a) && !self.has_family(&b) {
                    let _ = self.metas.unify(&a, &b);
                } else if let Some((m, other)) = match (&a, &b) {
                    // An unknown equal to a family application (`i ~ RIndex r rs` of vinyl's
                    // `RecElem`): the unknown is that application.
                    (Ty::Meta(m), o) | (o, Ty::Meta(m)) if !self.occurs_meta(*m, o) => Some((*m, o.clone())),
                    _ => None,
                } {
                    let _ = self.metas.unify(&Ty::Meta(m), &other);
                } else if !self.deferred_eqs.is_empty() && (self.has_family(&a) || self.has_family(&b)) {
                    // Derived superclass family equality (e.g. `MLKEM ?p` has superclass
                    // `DecapsulationKey ?p ~ MLKEMDecapsulationKey ?p`): interact with deferred
                    // equalities mentioning the same stuck family application (e.g.
                    // `DecapsulationKey ?p ~ MLKEMDecapsulationKey MLKEM512` => `?p := MLKEM512`).
                    let mut rules: Vec<(&Ty, &Ty)> = Vec::new();
                    if self.is_stuck_family_app(&a) && !ty_contains(&b, &a) {
                        rules.push((&a, &b));
                    }
                    if self.is_stuck_family_app(&b) && !ty_contains(&a, &b) {
                        rules.push((&b, &a));
                    }
                    if !rules.is_empty() {
                        let deferred = self.deferred_eqs.clone();
                        for eq in deferred {
                            let lhs = self.normalize(&self.metas.zonk(&eq.lhs));
                            let rhs = self.normalize(&self.metas.zonk(&eq.rhs));
                            for &(from, to) in &rules {
                                let lhs2 = ty_replace(&lhs, from, to);
                                let rhs2 = ty_replace(&rhs, from, to);
                                if lhs2 != lhs || rhs2 != rhs {
                                    self.unify_derived(&lhs2, &rhs2);
                                    interacted_deferred = true;
                                }
                            }
                        }
                    }
                }
            } else if self.class(&q.class).is_some_and(|i| !i.fundeps.is_empty()) {
                self.improve_own(&q)?;
            }
        }
        if interacted_deferred {
            self.retry_deferred()?;
        }
        Ok(())
    }

    /// Functional-dependency improvement inside an implication `ctx => head` (no variables of its
    /// own): a context predicate of the head's class that agrees with it on the determining
    /// arguments agrees on the determined ones (th-desugar's `bindIP`, `IP name a0 => IP name a`;
    /// fused-effects' `reify`, `Reifies Skolem a0 => Reifies Skolem a`).
    fn improve_quantified(&mut self, pred: &Pred) -> TR<()> {
        let Ty::Forall(ids, ctx, head) = self.metas.zonk(&pred.args[0]) else { return Ok(()) };
        if !ids.is_empty() {
            return Ok(());
        }
        let (h, hargs) = head.split_apps();
        let Ty::Con(class) = h else { return Ok(()) };
        if class == "GHC.Types.Coercible" && hargs.len() == 2 {
            let mut ms = Vec::new();
            self.metas.free_metas(hargs[0], &mut ms);
            self.metas.free_metas(hargs[1], &mut ms);
            if !ms.is_empty() {
                let mut given_pairs = self.collect_given_coercible_pairs(true).0;
                let mut record_ctx_pred = |sp: &Pred| {
                    let is_nom = is_eq_class(&sp.class);
                    let is_coerc = sp.class == "GHC.Types.Coercible";
                    if !(is_nom || is_coerc) || sp.args.len() != 2 {
                        return;
                    }
                    let ga = strip_kind_sigs(&self.normalize(&sp.args[0]));
                    let gb = strip_kind_sigs(&self.normalize(&sp.args[1]));
                    if let Some(existing) = given_pairs
                        .iter_mut()
                        .find(|(ea, eb, _)| (*ea == ga && *eb == gb) || (*ea == gb && *eb == ga))
                    {
                        if is_nom {
                            existing.2 = true;
                        }
                    } else {
                        given_pairs.push((ga, gb, is_nom));
                    }
                };
                for c in ctx.iter() {
                    if (c.class == "GHC.Types.Coercible" || is_eq_class(&c.class)) && c.args.len() == 2 {
                        record_ctx_pred(c);
                        continue;
                    }
                    if c.class == super::convert::CONSTRAINT_VAR
                        || self.class(&c.class).is_some_and(|ci| !ci.supers.is_empty())
                    {
                        let mut supers = Vec::new();
                        self.expand_pred_superclasses(c, &mut supers, 0);
                        for sp in &supers {
                            record_ctx_pred(sp);
                        }
                    }
                }
                let pa = strip_kind_sigs(&self.normalize(hargs[0]));
                let pb = strip_kind_sigs(&self.normalize(hargs[1]));
                if !matches!(pa, Ty::Meta(_)) && !matches!(pb, Ty::Meta(_)) {
                    for m in ms {
                        if matches!(self.metas.prune(&Ty::Meta(m)), Ty::Meta(x) if x == m) {
                            if let Some(t) = self.coercible_partner_in_pair(&pa, &pb, m, true, &given_pairs) {
                                self.metas.set_subst(m, Some(t));
                            }
                        }
                    }
                }
            }
            return Ok(());
        }
        let fundeps = match self.class(class) {
            Some(info) if !info.fundeps.is_empty() => info.fundeps.clone(),
            _ => return Ok(()),
        };
        let hargs: Vec<Ty> = hargs.into_iter().map(|t| self.normalize(t)).collect();
        for c in ctx.iter() {
            if c.class != *class || c.args.len() != hargs.len() {
                continue;
            }
            for (from, to) in &fundeps {
                let cargs: Vec<Ty> = c.args.iter().map(|t| self.normalize(&self.metas.zonk(t))).collect();
                if from.iter().all(|&i| cargs[i] == hargs[i]) {
                    for &j in to {
                        self.unify_at(&cargs[j], &hargs[j])?;
                    }
                }
            }
        }
        Ok(())
    }

    fn is_stuck_family_app(&self, t: &Ty) -> bool {
        matches!(t.split_apps().0, Ty::Con(c) if self.env.families.contains_key(c))
    }

    /// Improvement by the dependencies of the predicate's own class.
    fn improve_own(&mut self, p: &Pred) -> TR<()> {
        let fundeps = match self.class(&p.class) {
            Some(info) if !info.fundeps.is_empty() => info.fundeps.clone(),
            _ => return Ok(()),
        };
        let norm = |tc: &Checker, t: &Ty| {
            if tc.env.families.is_empty() {
                tc.metas.zonk(t)
            } else {
                tc.normalize(t)
            }
        };
        let mut available: Vec<Pred> = Vec::new();
        for g in self.givens.iter().rev() {
            self.superclass_closure(&g.pred, &mut available, 0);
        }
        // Pass 1: given FD improvements across ALL fundeps first. A class with multiple
        // fundeps (e.g. `AppliesTo r f x | r x -> f, f r -> x`) may have a given matching
        // a later fundep that determines the unknowns of an earlier fundep; firing a
        // polymorphic instance on the earlier fundep before checking all givens would
        // prematurely commit to the instance (`f ~ (x -> r)`) instead of the given.
        for (from, to) in &fundeps {
            // A given whose determining arguments are the wanted's fixes the others (`MonadReader r m`
            // given and `MonadReader ?r m` wanted: `?r := r`).
            // The givens' superclasses count too (`RegexOptions r c e` of a given `RegexMaker r c e s`).
            let zonked: Vec<Ty> = p.args.iter().map(|t| norm(self, t)).collect();
            let given_match: Option<Vec<Ty>> = available.iter().find_map(|g| {
                if g.class != p.class || g.args.len() != zonked.len() {
                    return None;
                }
                let gz: Vec<Ty> = g.args.iter().map(|t| norm(self, t)).collect();
                from.iter().all(|&i| gz[i] == zonked[i]).then_some(gz)
            });
            if let Some(gz) = given_match {
                for &j in to {
                    self.unify_at(&p.args[j], &gz[j])?;
                }
            }
        }
        // Pass 2: instance FD improvements, skipped whenever a given already matches `from`
        // (including after Pass 1) or when `from` still contains metas and a given could
        // unify with the wanted.
        for (from, to) in &fundeps {
            let zonked: Vec<Ty> = p.args.iter().map(|t| norm(self, t)).collect();
            let from_has_metas = from.iter().any(|&i| self.has_metas(&zonked[i]));
            let covered_by_given = available.iter().any(|g| {
                if g.class != p.class || g.args.len() != zonked.len() {
                    return false;
                }
                let gz: Vec<Ty> = g.args.iter().map(|t| norm(self, t)).collect();
                from.iter().all(|&i| gz[i] == zonked[i])
                    || (from_has_metas && gz.iter().zip(&zonked).all(|(a, b)| self.could_unify(a, b)))
            });
            if covered_by_given {
                continue;
            }
            let collect_matches = |target_args: &[Ty], out: &mut Vec<(usize, Vec<Option<Ty>>)>| {
                let head0 = from.contains(&0).then(|| target_args.first()).flatten();
                for idx in self.env.instances.for_class_head_indices(&p.class, head0) {
                    let inst = &self.env.instances[idx];
                    if !self.is_instance_visible(inst) || inst.head.len() != p.args.len() {
                        continue;
                    }
                    let kind_ok = inst.kinds.iter().zip(target_args).all(|(k, t)| match k {
                        Some(want_k) => self.inst_kind_ok(want_k, t),
                        None => true,
                    });
                    if !kind_ok {
                        continue;
                    }
                    let mut sub: Vec<Option<Ty>> = vec![None; inst.nvars as usize];
                    let ok = from.iter().all(|&i| self.match_ty(&inst.head[i], &target_args[i], &mut sub));
                    if ok && self.inst_ctx_kind_ok(inst, &sub) && self.inst_var_kinds_ok(inst, &sub) {
                        out.push((idx, sub));
                    }
                }
            };
            let mut matches: Vec<(usize, Vec<Option<Ty>>)> = Vec::new();
            collect_matches(&zonked, &mut matches);
            if matches.is_empty() {
                let fam_zonked: Vec<Ty> = zonked.iter().map(|t| self.family_form(t)).collect();
                if fam_zonked != zonked {
                    collect_matches(&fam_zonked, &mut matches);
                }
            }
            let rigid_vars: std::cell::OnceCell<Vec<Ty>> = std::cell::OnceCell::new();
            let rigid = |t: &Ty| super::types::subst_gen(t, rigid_vars.get_or_init(|| (0..64).map(|i| Ty::Con(format!("%rigid{i}"))).collect()));
            let more_general_from = |a: &InstInfo, b: &InstInfo| -> bool {
                let mut sub: Vec<Option<Ty>> = vec![None; a.nvars as usize];
                from.iter().all(|&i| self.match_ty(&a.head[i], &rigid(&b.head[i]), &mut sub))
                    && from.iter().all(|&i| self.inst_kind_at_least_as_general(a, b, i))
                    && self.var_kinds_at_least_as_general(a, &sub, b)
            };
            // Only improve when there is a single most-specific matching instance: if two
            // incomparable instances match (e.g. `KnownNat n => Reifies n Integer` and
            // `KnownSymbol n => Reifies n String` on an unconstrained variable), do not guess.
            let best: Vec<usize> = (0..matches.len())
                .filter(|&i| {
                    let ia = &self.env.instances[matches[i].0];
                    (0..matches.len()).all(|j| {
                        if j == i {
                            return true;
                        }
                        let ib = &self.env.instances[matches[j].0];
                        !more_general_from(ia, ib) || more_general_from(ib, ia)
                    })
                })
                .collect();
            if best.len() == 1 {
                let (idx, sub) = matches.swap_remove(best[0]);
                let heads: Vec<Ty> = to.iter().map(|&j| self.env.instances[idx].head[j].clone()).collect();
                let args: Vec<Ty> = sub.into_iter().map(|x| x.unwrap_or_else(|| self.meta())).collect();
                for (&j, h) in to.iter().zip(&heads) {
                    let target = subst_gen(h, &args);
                    self.unify_at(&p.args[j], &target)?;
                }
            }
        }
        Ok(())
    }

    /// A predicate and its superclasses, transitively (instantiated at its arguments).
    pub(super) fn superclass_closure(&self, p: &Pred, out: &mut Vec<Pred>, depth: usize) {
        if depth > 20 || out.contains(p) {
            return;
        }
        out.push(p.clone());
        if let Some(info) = self.class(&p.class) {
            for sup in info.supers.clone() {
                let q = super::types::subst_gen_pred(&sup, &p.args);
                self.superclass_closure(&q, out, depth + 1);
            }
        }
    }

    /// Expands `p` and its transitive superclasses, resolving solved constraint variables
    /// and splitting constraint tuples so `Coercible` / equality superclasses reachable
    /// through higher-order constraint classes (e.g. `LiftedCoercible`) are always visible.
    fn expand_pred_superclasses(&self, p: &Pred, out: &mut Vec<Pred>, depth: usize) {
        if depth > 20 {
            return;
        }
        let cur = if p.class == super::convert::CONSTRAINT_VAR {
            self.metas_zonk_pred(p)
        } else {
            p.clone()
        };
        if let Some(parts) = constraint_tuple_parts(&cur) {
            for part in parts {
                self.expand_pred_superclasses(&part, out, depth + 1);
            }
            return;
        }
        if out.contains(&cur) {
            return;
        }
        out.push(cur.clone());
        if let Some(info) = self.class(&cur.class) {
            for sup in info.supers.clone() {
                let q = super::types::subst_gen_pred(&sup, &cur.args);
                self.expand_pred_superclasses(&q, out, depth + 1);
            }
        }
    }

    fn quantified_head_has_coercible_or_eq(&self, p: &Pred) -> bool {
        self.quantified_head_has_coercible_or_eq_rec(p, 0)
    }

    fn quantified_head_has_coercible_or_eq_rec(&self, p: &Pred, depth: usize) -> bool {
        if depth > 6 || p.class != QUANTIFIED_CLASS || p.args.len() != 1 {
            return false;
        }
        let mut cur = self.metas.zonk(&p.args[0]);
        loop {
            match cur {
                Ty::Forall(_, _, head) | Ty::Qual(_, head) => cur = (*head).clone(),
                _ => break,
            }
        }
        let (Ty::Con(class), args) = cur.split_apps() else {
            return false;
        };
        let head_pred = Pred {
            class: class.clone(),
            args: args.into_iter().cloned().collect(),
        };
        let mut supers = Vec::new();
        self.expand_pred_superclasses(&head_pred, &mut supers, 0);
        supers.iter().any(|sp| {
            ((sp.class == "GHC.Types.Coercible" || is_eq_class(&sp.class)) && sp.args.len() == 2)
                || (sp.class == QUANTIFIED_CLASS && self.quantified_head_has_coercible_or_eq_rec(sp, depth + 1))
        })
    }

    /// Whether `p` is, or transitively has a superclass that is, `Coercible` or a nominal
    /// equality (`~` / `~~`), including quantified constraints and after resolving a constraint variable.
    pub(super) fn pred_has_coercible_or_eq_super(&self, p: &Pred) -> bool {
        if (p.class == "GHC.Types.Coercible" || is_eq_class(&p.class)) && p.args.len() == 2 {
            return true;
        }
        let mut supers = Vec::new();
        self.expand_pred_superclasses(p, &mut supers, 0);
        supers.iter().any(|sp| {
            ((sp.class == "GHC.Types.Coercible" || is_eq_class(&sp.class)) && sp.args.len() == 2)
                || self.quantified_head_has_coercible_or_eq(sp)
        })
    }

    /// Whether any in-scope given (directly or via superclass closure / solved constraint var)
    /// is a `Coercible` or nominal equality constraint mentioning an unsolved meta.
    pub(super) fn has_open_coercible_or_eq_given(&self) -> bool {
        for g in &self.givens {
            if (g.pred.class == "GHC.Types.Coercible" || is_eq_class(&g.pred.class))
                && g.pred.args.len() == 2
            {
                if g.pred.args.iter().any(|a| self.has_metas(a)) {
                    return true;
                }
                continue;
            }
            if g.pred.class == QUANTIFIED_CLASS {
                if self.quantified_head_has_coercible_or_eq(&g.pred)
                    && g.pred.args.iter().any(|a| self.has_metas(a))
                {
                    return true;
                }
                continue;
            }
            if g.pred.class == super::convert::CONSTRAINT_VAR
                || self.class(&g.pred.class).is_some_and(|c| !c.supers.is_empty())
            {
                let mut supers = Vec::new();
                self.expand_pred_superclasses(&g.pred, &mut supers, 0);
                if supers.iter().any(|sp| {
                    (((sp.class == "GHC.Types.Coercible" || is_eq_class(&sp.class))
                        && sp.args.len() == 2)
                        || self.quantified_head_has_coercible_or_eq(sp))
                        && sp.args.iter().any(|a| self.has_metas(a))
                }) {
                    return true;
                }
            }
        }
        false
    }

    /// Collects all in-scope given `Coercible` and/or nominal equality (`~`/`~~`) pairs
    /// `(lhs, rhs, is_nominal)` (normalized with kind signatures stripped), searching both
    /// direct givens and their transitive superclass closures (including constraint variables
    /// solved since `add_given` ran). Also returns whether any matching given still mentions
    /// an unsolved metavariable.
    fn collect_given_coercible_pairs(&self, include_coercible: bool) -> (Vec<(Ty, Ty, bool)>, bool) {
        let mut pairs: Vec<(Ty, Ty, bool)> = Vec::new();
        let mut has_open = false;
        let mut record = |sp: &Pred| {
            let is_nom = is_eq_class(&sp.class);
            let is_coerc = include_coercible && sp.class == "GHC.Types.Coercible";
            if !(is_nom || is_coerc) || sp.args.len() != 2 {
                return;
            }
            if sp.args.iter().any(|a| self.has_metas(a)) {
                has_open = true;
            }
            let ga = strip_kind_sigs(&self.normalize(&sp.args[0]));
            let gb = strip_kind_sigs(&self.normalize(&sp.args[1]));
            if let Some(existing) = pairs
                .iter_mut()
                .find(|(ea, eb, _)| (*ea == ga && *eb == gb) || (*ea == gb && *eb == ga))
            {
                if is_nom {
                    existing.2 = true;
                }
            } else {
                pairs.push((ga, gb, is_nom));
            }
        };
        for g in self.givens.iter().rev() {
            if (g.pred.class == "GHC.Types.Coercible" || is_eq_class(&g.pred.class))
                && g.pred.args.len() == 2
            {
                record(&g.pred);
                continue;
            }
            if g.pred.class == super::convert::CONSTRAINT_VAR
                || self.class(&g.pred.class).is_some_and(|c| !c.supers.is_empty())
            {
                let mut supers = Vec::new();
                self.expand_pred_superclasses(&g.pred, &mut supers, 0);
                for sp in &supers {
                    record(sp);
                }
            }
        }
        (pairs, has_open)
    }

    /// Extracts any `QuantCoercibleRule`s from a quantified constraint predicate `gpred`.
    fn record_quant_coercible_rule(
        &self,
        gpred: &Pred,
        rules: &mut Vec<QuantCoercibleRule>,
        has_open: &mut bool,
    ) {
        let Some(arg0) = gpred.args.first() else { return };
        let mut cur = self.metas.zonk(arg0);
        let mut ctx_g: Vec<Pred> = Vec::new();
        let mut nvars: usize = 0;
        loop {
            match cur {
                Ty::Forall(ids, ctx, head) => {
                    let gens: Vec<Ty> = (0..ids.len()).map(|k| Ty::Gen((nvars + k) as u32)).collect();
                    nvars += ids.len();
                    for p in &ctx {
                        ctx_g.push(super::types::subst_bound_pred(p, &ids, &gens));
                    }
                    cur = super::types::subst_bound(&head, &ids, &gens);
                }
                Ty::Qual(ctx, head) => {
                    ctx_g.extend(ctx);
                    cur = (*head).clone();
                }
                _ => break,
            }
        }
        let (h, hargs) = cur.split_apps();
        let head_pred = match h {
            Ty::Con(class) => Pred {
                class: class.clone(),
                args: hargs.into_iter().cloned().collect(),
            },
            _ => self.metas_zonk_pred(&Pred {
                class: super::convert::CONSTRAINT_VAR.into(),
                args: vec![cur.clone()],
            }),
        };
        let mut head_supers = Vec::new();
        self.expand_pred_superclasses(&head_pred, &mut head_supers, 0);
        for sp in &head_supers {
            let is_nom = is_eq_class(&sp.class);
            let is_coerc = sp.class == "GHC.Types.Coercible";
            if !(is_nom || is_coerc) || sp.args.len() != 2 {
                continue;
            }
            if sp.args.iter().any(|a| self.has_metas(a))
                || ctx_g.iter().any(|p| p.args.iter().any(|a| self.has_metas(a)))
            {
                *has_open = true;
            }
            let lhs = strip_kind_sigs(&self.normalize(&sp.args[0]));
            let rhs = strip_kind_sigs(&self.normalize(&sp.args[1]));
            if lhs == rhs {
                continue;
            }
            let rule = QuantCoercibleRule {
                nvars,
                lhs,
                rhs,
                ctx: ctx_g.clone(),
                is_nominal: is_nom,
            };
            if !rules.contains(&rule) {
                rules.push(rule);
            }
        }
    }

    /// Collects all in-scope quantified `Coercible` and nominal equality (`~`/`~~`) rules
    /// (both direct quantified givens and quantified superclasses of given class constraints,
    /// e.g. `forall a b. Coercible a b => Coercible (m a) (m b)` from `MonadGet m`).
    fn collect_given_quant_coercible_rules(&self) -> (Vec<QuantCoercibleRule>, bool) {
        let mut rules: Vec<QuantCoercibleRule> = Vec::new();
        let mut has_open = false;
        for (gpred, _) in self.quantified_givens() {
            self.record_quant_coercible_rule(&gpred, &mut rules, &mut has_open);
        }
        (rules, has_open)
    }

    /// Extends local `given_pairs` and `quant_rules` from a predicate introduced by a higher-rank
    /// `forall` / qualified type (e.g. `MonadGet m` inside `forall m. MonadGet m => m a`).
    fn extend_local_coercible_givens(
        &self,
        pred: &Pred,
        given_pairs: &mut Vec<(Ty, Ty, bool)>,
        quant_rules: &mut Vec<QuantCoercibleRule>,
        has_open: &mut bool,
    ) {
        let mut supers = Vec::new();
        self.expand_pred_superclasses(pred, &mut supers, 0);
        for sp in &supers {
            if sp.class == QUANTIFIED_CLASS {
                self.record_quant_coercible_rule(sp, quant_rules, has_open);
                continue;
            }
            let is_nom = is_eq_class(&sp.class);
            let is_coerc = sp.class == "GHC.Types.Coercible";
            if !(is_nom || is_coerc) || sp.args.len() != 2 {
                continue;
            }
            if sp.args.iter().any(|a| self.has_metas(a)) {
                *has_open = true;
            }
            let ga = strip_kind_sigs(&self.normalize(&sp.args[0]));
            let gb = strip_kind_sigs(&self.normalize(&sp.args[1]));
            if let Some(existing) = given_pairs
                .iter_mut()
                .find(|(ea, eb, _)| (*ea == ga && *eb == gb) || (*ea == gb && *eb == ga))
            {
                if is_nom {
                    existing.2 = true;
                }
            } else {
                given_pairs.push((ga, gb, is_nom));
            }
        }
    }

    /// A predicate with solved variables substituted and type families reduced.
    pub fn metas_zonk_pred(&self, p: &Pred) -> Pred {
        let out = if self.env.families.is_empty() {
            self.metas.zonk_pred(p)
        } else {
            Pred { class: p.class.clone(), args: p.args.iter().map(|t| self.normalize(t)).collect() }
        };
        // A constraint variable solved to a concrete constraint (`c a` with `c := Pretty`,
        // `b ~ b`, a constraint family, or a quantified constraint) becomes that predicate.
        if out.class == super::convert::CONSTRAINT_VAR && out.args.len() == 1 {
            match &out.args[0] {
                Ty::Forall(..) => {
                    return Pred { class: QUANTIFIED_CLASS.into(), args: vec![out.args[0].clone()] };
                }
                Ty::Qual(ps, b) => {
                    return Pred {
                        class: QUANTIFIED_CLASS.into(),
                        args: vec![Ty::Forall(Vec::new(), ps.clone(), b.clone())],
                    };
                }
                _ => {
                    let (head, cargs) = out.args[0].split_apps();
                    if let Ty::Con(c) = head {
                        if self.env.classes.contains_key(c) || is_eq_class(c) || self.env.families.contains_key(c) {
                            return Pred { class: c.clone(), args: cargs.into_iter().cloned().collect() };
                        }
                    }
                }
            }
        }
        out
    }

    pub fn pred_has_metas(&self, p: &Pred) -> bool {
        let mut out = Vec::new();
        for a in &p.args {
            self.metas.free_metas(a, &mut out);
        }
        !out.is_empty()
    }

    /// Solves a wanted quantified constraint: the evidence is `\ctx-dicts -> evidence of the head`,
    /// the head solved with fresh rigid variables and the context as givens.
    /// Whether a wanted implication (no variables of its own) has a context with types not known
    /// yet: it is solved once they are.
    /// So does one whose head's type is not known yet while its context might solve it (see
    /// `check_qual_arg_body`).
    pub(super) fn quantified_waits(&self, pred: &Pred) -> bool {
        match self.metas.zonk(&pred.args[0]) {
            Ty::Forall(ids, ctx, head) if ids.is_empty() => {
                if ctx.iter().any(|p| p.args.iter().any(|a| self.has_metas(a))) {
                    return true;
                }
                // Until the head's type is known: a given that no longer matches it may still
                // solve part of it (`Read [t1]` needs `Read t1`).
                let (Ty::Con(class), args) = head.split_apps() else { return false };
                if class == "GHC.Types.Coercible" && self.has_open_coercible_or_eq_given() {
                    return true;
                }
                let want = Pred { class: class.clone(), args: args.into_iter().cloned().collect() };
                self.pred_has_metas(&want) && ctx.iter().any(|g| g.class == want.class)
            }
            _ => false,
        }
    }

    /// If `pred` is an implication `ctx => Coercible a b` (no quantified variables) whose head
    /// has no metas and is already provable by `check_coercible` under `ctx` (even when some
    /// unused predicate in `ctx`, such as `Coercible (Map Key v0) (KeyMap v0)`, still mentions
    /// an unconstrained meta), discharge it immediately.
    fn try_solve_waiting_coercible_implication(&mut self, pred: &Pred) -> Option<Core> {
        let Ty::Forall(ids, ctx, head) = self.metas.zonk(&pred.args[0]) else {
            return None;
        };
        if !ids.is_empty() {
            return None;
        }
        let (Ty::Con(class), args) = head.split_apps() else {
            return None;
        };
        if class != "GHC.Types.Coercible" || args.len() != 2 {
            return None;
        }
        if self.has_metas(args[0]) || self.has_metas(args[1]) {
            return None;
        }
        let mark = self.givens.len();
        let saved_skol_binds = self.metas.skol_binds.clone();
        let saved_skol_apps = self.skol_apps.clone();
        let saved_skol_kinds = self.skol_kinds.clone();
        let saved_skol_kind_tys = self.skol_kind_tys.clone();
        let params: Vec<String> = ctx.iter().map(|_| self.fresh_name("qg")).collect();
        for (p, d) in ctx.iter().zip(&params) {
            self.add_given(Given { pred: self.metas_zonk_pred(p), ev: Core::Var(d.clone()) });
        }
        let solved = matches!(self.check_coercible(args[0], args[1]), CoerceResult::Solved);
        self.givens.truncate(mark);
        self.metas.skol_binds = saved_skol_binds;
        self.skol_apps = saved_skol_apps;
        self.skol_kinds = saved_skol_kinds;
        self.skol_kind_tys = saved_skol_kind_tys;
        if !solved {
            return None;
        }
        let body = Core::Con("Builtin.()".into(), vec![]);
        Some(params.into_iter().rev().fold(body, |b, p| Core::Lam(p, Box::new(b))))
    }

    /// Whether a given might solve a wanted once the wanted's unknowns are known.
    pub(super) fn pred_could_unify(&self, given: &Pred, want: &Pred) -> bool {
        given.class == want.class
            && given.args.len() == want.args.len()
            && given.args.iter().zip(&want.args).all(|(a, b)| self.could_unify(&self.metas.zonk(a), &self.metas.zonk(b)))
    }

    /// Releases implications `ctx => C t0` that wait only because `t0` is unknown (see
    /// `check_qual_arg_body`): each becomes the plain wanted `C t0`, its evidence the
    /// implication's ignoring the context's dictionaries, to be defaulted or generalised as
    /// before. With `Some(level)`, only those whose unknowns are all deeper than `level`
    /// (generalised by the binding group being finished).
    pub(super) fn release_waiting(&mut self, residual: Vec<Wanted>, level: Option<u32>) -> (Vec<(String, Core)>, Vec<Wanted>) {
        let mut binds = Vec::new();
        let mut out = Vec::new();
        for w in residual {
            if w.pred.class == QUANTIFIED_CLASS {
                if let Ty::Forall(ids, ctx, head) = self.metas.zonk(&w.pred.args[0]) {
                    let (h, hargs) = head.split_apps();
                    let ctx_known = ctx.iter().all(|p| !p.args.iter().any(|a| self.has_metas(a)));
                    let mut ms = Vec::new();
                    for a in &hargs {
                        self.metas.free_metas(a, &mut ms);
                    }
                    let deep = match level {
                        Some(l) => ms.iter().all(|m| self.metas.levels[*m as usize] > l),
                        None => true,
                    };
                    if let (true, Ty::Con(class), true, false, true) = (ids.is_empty(), h, ctx_known, ms.is_empty(), deep) {
                        let ev = self.fresh_name("rw");
                        let mut core = Core::Var(ev.clone());
                        for _ in 0..ctx.len() {
                            core = Core::Lam(self.fresh_name("rwd"), Box::new(core));
                        }
                        binds.push((w.ev.clone(), core));
                        let pred = Pred { class: class.clone(), args: hargs.into_iter().cloned().collect() };
                        out.push(Wanted { pred, ev, ..w });
                        continue;
                    }
                }
            }
            out.push(w);
        }
        (binds, out)
    }

    fn solve_quantified(&mut self, pred: &Pred, loc: crate::syntax::ast::Loc, keep_unsolved: bool) -> TR<Option<Core>> {
        self.with_application_scope(|tc| tc.solve_quantified_body(pred, loc, keep_unsolved))
    }

    fn solve_quantified_body(&mut self, pred: &Pred, loc: crate::syntax::ast::Loc, keep_unsolved: bool) -> TR<Option<Core>> {
        let Ty::Forall(ids, ctx, head) = self.metas.zonk(&pred.args[0]) else {
            return self.err("internal: malformed quantified constraint");
        };
        let cp = self.metas.checkpoint();
        let sk = self.metas.skolemise_bound(&ids);
        let ctx: Vec<Pred> = ctx.iter().map(|p| super::types::subst_bound_pred(p, &ids, &sk)).collect();
        let head = super::types::subst_bound(&head, &ids, &sk);
        let (h, hargs) = head.split_apps();
        let head_pred = match h {
            Ty::Con(class) => Pred { class: class.clone(), args: hargs.into_iter().cloned().collect() },
            // `forall a. c (T a)` with `c` a constraint variable.
            _ => self.metas_zonk_pred(&Pred { class: super::convert::CONSTRAINT_VAR.into(), args: vec![head.clone()] }),
        };
        let params: Vec<String> = ctx.iter().map(|_| self.fresh_name("qg")).collect();
        let mark = self.givens.len();
        let saved_skol_binds = self.metas.skol_binds.clone();
        let saved_skol_apps = self.skol_apps.clone();
        let saved_skol_kinds = self.skol_kinds.clone();
        let saved_skol_kind_tys = self.skol_kind_tys.clone();
        for (p, d) in ctx.iter().zip(&params) {
            self.add_given(Given { pred: p.clone(), ev: Core::Var(d.clone()) });
        }
        let ev = self.fresh_name("qh");
        let r = self.solve(vec![Wanted { pred: head_pred.clone(), ev: ev.clone(), loc, origin: super::WantedOrigin::Other }]);
        self.givens.truncate(mark);
        self.metas.skol_binds = saved_skol_binds;
        self.skol_apps = saved_skol_apps;
        self.skol_kinds = saved_skol_kinds;
        self.skol_kind_tys = saved_skol_kind_tys;
        let (binds, residual) = match r {
            Ok(res) => res,
            Err(e) => {
                self.metas.rollback(cp);
                return Err(e);
            }
        };
        if !residual.is_empty() {
            if keep_unsolved || self.pred_has_metas(pred) {
                self.metas.rollback(cp);
                return Ok(None);
            }
            self.metas.rollback(cp);
            let msg = format!("Could not deduce ‘{}’ for a quantified constraint", self.show_pred(&head_pred));
            return Err(super::TcError { loc, msg });
        }
        self.metas.commit(cp);
        let body = Core::Let(binds, Box::new(Core::Var(ev)));
        Ok(Some(params.into_iter().rev().fold(body, |acc, d| Core::Lam(d, Box::new(acc)))))
    }

    /// A quantified given that provides a predicate: the given's evidence with the superclass
    /// selections to apply after its context's dictionaries (see `core_apply_base`), and that
    /// context instantiated for the match.
    /// The quantified constraints the givens hold, directly or as superclasses (`Eq1 f` holds
    /// `forall a. Eq a => Eq (f a)`), with their evidence.
    fn quantified_givens(&self) -> Vec<(Pred, Core)> {
        fn walk(c: &Checker, have: &Pred, ev: &Core, depth: usize, out: &mut Vec<(Pred, Core)>) {
            let have = if have.class == super::convert::CONSTRAINT_VAR {
                c.metas_zonk_pred(have)
            } else {
                have.clone()
            };
            if have.class == QUANTIFIED_CLASS {
                out.push((have, ev.clone()));
                return;
            }
            if depth > 16 {
                return;
            }
            if let Some(parts) = constraint_tuple_parts(&have) {
                let n = parts.len();
                for (i, part) in parts.into_iter().enumerate() {
                    let mut counter = 0usize;
                    let mut fresh = || {
                        counter += 1;
                        format!("qt%{depth}_{i}_{counter}")
                    };
                    let sel = select_field(ev.clone(), &Ty::tuple_con(n), n, i, &mut fresh);
                    walk(c, &part, &sel, depth + 1, out);
                }
                return;
            }
            let Some(info) = c.class(&have.class) else { return };
            let nsupers = info.nsupers();
            for (i, sup) in info.supers.iter().enumerate() {
                let sup_pred = super::types::subst_gen_pred(sup, &have.args);
                let mut counter = 0usize;
                let mut fresh = || {
                    counter += 1;
                    format!("qg%{depth}_{counter}")
                };
                let sel = select_field(ev.clone(), &info.dict_con, nsupers + info.methods.len(), i, &mut fresh);
                walk(c, &sup_pred, &sel, depth + 1, out);
            }
        }
        let mut out = Vec::new();
        for g in self.givens.iter().rev() {
            walk(self, &g.pred, &g.ev, 0, &mut out);
        }
        // A quantified given whose head has a quantified superclass (`forall a. Eq a => Eq1 (p a)`,
        // Eq1's being `forall b. Eq b => Eq (f b)`) holds that one too, under both contexts:
        // `forall a b. (Eq a, Eq b) => Eq (p a b)`.
        let mut next = 0;
        let mut tag = 0usize;
        while next < out.len() && out.len() < 64 {
            let (gpred, gev) = out[next].clone();
            next += 1;
            let Ty::Forall(ids, ctx, head) = self.metas.zonk(&gpred.args[0]) else { continue };
            let (h, hargs) = head.split_apps();
            let Ty::Con(hclass) = h else { continue };
            let head_pred = Pred { class: hclass.clone(), args: hargs.into_iter().cloned().collect() };
            // The head's dictionary, from the given applied to its context's dictionaries.
            tag += 1;
            let ds: Vec<String> = (0..ctx.len()).map(|k| format!("qx%{tag}_{k}")).collect();
            let applied = ds.iter().fold(gev.clone(), |f, d| Core::App(Box::new(f), Box::new(Core::Var(d.clone()))));
            let mut found: Vec<(Ty, Vec<Pred>, Core)> = Vec::new();
            self.quantified_supers(&head_pred, &applied, 0, &mut found);
            for (inner, inner_ev_body, _) in found.into_iter().map(|(t, _, e)| (t, e, ())) {
                let Ty::Forall(ids2, ctx2, head2) = inner else { continue };
                // The inner variables are renamed apart from the outer ones.
                let base = 1_000_000 * (tag as u32 + 1);
                let fresh2: Vec<u32> = ids2.iter().map(|i| base + i).collect();
                let renamed: Vec<Ty> = fresh2.iter().map(|i| Ty::Bound(*i)).collect();
                let ctx2: Vec<Pred> = ctx2.iter().map(|p| super::types::subst_bound_pred(p, &ids2, &renamed)).collect();
                let head2 = super::types::subst_bound(&head2, &ids2, &renamed);
                let es: Vec<String> = (0..ctx2.len()).map(|k| format!("qy%{tag}_{k}")).collect();
                let body = es.iter().fold(inner_ev_body, |f, e| Core::App(Box::new(f), Box::new(Core::Var(e.clone()))));
                let ev = ds.iter().chain(es.iter()).rev().fold(body, |acc, v| Core::Lam(v.clone(), Box::new(acc)));
                let mut all_ids = ids.clone();
                all_ids.extend(fresh2);
                let mut all_ctx = ctx.clone();
                all_ctx.extend(ctx2);
                let q = Pred { class: QUANTIFIED_CLASS.into(), args: vec![Ty::Forall(all_ids, all_ctx, std::rc::Rc::new(head2))] };
                out.push((q, ev));
            }
        }
        out
    }

    /// The quantified superclasses of a predicate (through its ordinary superclasses too), each
    /// with its evidence selected from `ev`, the predicate's dictionary.
    fn quantified_supers(&self, have: &Pred, ev: &Core, depth: usize, out: &mut Vec<(Ty, Vec<Pred>, Core)>) {
        if depth > 6 {
            return;
        }
        let Some(info) = self.class(&have.class) else { return };
        let nsupers = info.nsupers();
        for (i, sup) in info.supers.iter().enumerate() {
            let sup_pred = super::types::subst_gen_pred(sup, &have.args);
            let mut counter = 0usize;
            let mut fresh = || {
                counter += 1;
                format!("qz%{depth}_{i}_{counter}")
            };
            let sel = select_field(ev.clone(), &info.dict_con, nsupers + info.methods.len(), i, &mut fresh);
            if sup_pred.class == QUANTIFIED_CLASS {
                out.push((sup_pred.args[0].clone(), Vec::new(), sel));
            } else {
                self.quantified_supers(&sup_pred, &sel, depth + 1, out);
            }
        }
    }

    fn find_quantified_given(&self, want: &Pred) -> Option<(Core, Vec<Pred>)> {
        let fam_want: std::cell::OnceCell<Option<Pred>> = std::cell::OnceCell::new();
        let mut best: Option<((bool, usize, usize, usize), Core, Vec<Pred>)> = None;
        for (gpred, gev) in self.quantified_givens() {
            let Ty::Forall(ids, ctx, head) = self.metas.zonk(&gpred.args[0]) else { continue };
            let gens: Vec<Ty> = (0..ids.len()).map(|k| Ty::Gen(k as u32)).collect();
            let head = super::types::subst_bound(&head, &ids, &gens);
            let (h, hargs) = head.split_apps();
            // A head applying a constraint variable (`forall a. c (T a)`) is a `%constraint` one.
            let have = match h {
                Ty::Con(class) => Pred { class: class.clone(), args: hargs.into_iter().cloned().collect() },
                _ => Pred { class: super::convert::CONSTRAINT_VAR.into(), args: vec![head.clone()] },
            };
            let mut path: Vec<(String, usize, usize)> = Vec::new();
            let matched = self.quantified_match(&have, want, ids.len(), &mut path, 0).or_else(|| {
                path.clear();
                let fw = fam_want.get_or_init(|| {
                    let zonked: Vec<Ty> = want.args.iter().map(|t| self.metas.zonk(t)).collect();
                    let fam_args: Vec<Ty> = zonked.iter().map(|t| self.family_form(t)).collect();
                    (fam_args != zonked).then(|| Pred { class: want.class.clone(), args: fam_args })
                });
                fw.as_ref().and_then(|fw| self.quantified_match(&have, fw, ids.len(), &mut path, 0))
            });
            if let Some(sub) = matched {
                let inst: Vec<Ty> = sub.into_iter().map(|s| s.unwrap_or(Ty::con("Builtin.()"))).collect();
                let ctx: Vec<Pred> = ctx
                    .iter()
                    .map(|p| super::types::subst_gen_pred(&super::types::subst_bound_pred(p, &ids, &gens), &inst))
                    .collect();
                // Prefer a quantified given whose instantiated context is already entailed by the
                // current givens, and prefer direct head matches (`path.is_empty()`) over
                // superclass matches (e.g. `forall a. Eq a => Eq (l a)` over
                // `forall a. Ord a => Ord (l a)` when solving `Eq (l a)` under `Eq a`).
                let missing = ctx
                    .iter()
                    .filter(|p| self.find_given(&self.metas_zonk_pred(p)).is_none())
                    .count();
                let score = (missing > 0, path.len(), missing, ctx.len());
                if best.as_ref().is_some_and(|(best_score, _, _)| score >= *best_score) {
                    continue;
                }
                // The evidence: the given applied to the context (done by the caller), then the
                // superclass selections of the path, outermost first.
                let mut core = Core::Var(QUANTIFIED_BASE.into());
                let mut counter = 0usize;
                for (con, n, i) in path {
                    let mut fresh = || {
                        counter += 1;
                        format!("qs%{counter}")
                    };
                    core = select_field(core, &con, n, i, &mut fresh);
                }
                best = Some((score, core_with_base(core, gev.clone()), ctx));
                if score == (false, 0, 0, 0) {
                    break;
                }
            }
        }
        best.map(|(_, ev, ctx)| (ev, ctx))
    }

    /// Matches a pattern predicate (its quantified variables are `Gen`s) or one of its superclasses
    /// against a wanted one; records the superclass path taken.
    fn quantified_match(&self, have: &Pred, want: &Pred, nvars: usize, path: &mut Vec<(String, usize, usize)>, depth: usize) -> Option<Vec<Option<Ty>>> {
        if have.class == want.class && have.args.len() == want.args.len() {
            let mut sub: Vec<Option<Ty>> = vec![None; nvars];
            if have.args.iter().zip(&want.args).all(|(p, t)| self.match_ty(p, &self.metas.zonk(t), &mut sub)) {
                return Some(sub);
            }
        }
        if depth > 8 {
            return None;
        }
        let info = self.class(&have.class)?;
        let n = info.nsupers() + info.methods.len();
        for (i, sup) in info.supers.iter().enumerate() {
            let sup_pred = super::types::subst_gen_pred(sup, &have.args);
            path.push((info.dict_con.clone(), n, i));
            if let Some(sub) = self.quantified_match(&sup_pred, want, nvars, path, depth + 1) {
                return Some(sub);
            }
            path.pop();
        }
        None
    }

    /// The dictionary of `KnownNat 5`, `KnownSymbol "x"` or `KnownChar 'c'`: the class's one method
    /// is the literal's value (`SNat`, `SSymbol` and `SChar` are newtypes of it).
    pub(super) fn known_literal_evidence(&self, pred: &Pred) -> Option<Core> {
        if pred.args.len() != 1 {
            return None;
        }
        let Ty::Con(lit) = self.metas.zonk(&pred.args[0]) else { return None };
        let text = lit.strip_prefix('#')?;
        let value = match pred.class.as_str() {
            "GHC.Internal.TypeNats.KnownNat" if text.chars().all(|c| c.is_ascii_digit()) => Core::App(
                Box::new(Core::Var("GHC.Num.Integer.integerToNatural".into())),
                Box::new(Core::Lit(crate::core::Lit::Integer(text.to_string()))),
            ),
            "GHC.Internal.TypeLits.KnownSymbol" if text.starts_with('"') => {
                let s: String = text.trim_matches('"').replace("\\\"", "\"").replace("\\\\", "\\");
                Core::Lit(crate::core::Lit::Str(s))
            }
            "GHC.Internal.TypeLits.KnownChar" if text.starts_with('\'') => {
                Core::Lit(crate::core::Lit::Char(text.trim_matches('\'').chars().next()?))
            }
            _ => return None,
        };
        let dict_con = self.class(&pred.class)?.dict_con.clone();
        Some(Core::Con(dict_con, vec![value]))
    }

    /// Searches the givens and their superclass closures for an exact match.
    pub fn find_given(&self, want: &Pred) -> Option<Core> {
        for g in self.givens.iter().rev() {
            if let Some(core) = self.search_closure(&g.pred, &g.ev, want, 0) {
                return Some(core);
            }
        }
        // GHC Proposal #433: any in-scope `Unsatisfiable msg` given entails `Unsatisfiable msg'`
        // for any `msg'` (including an unconstrained unification variable from `GHC.unsatisfiable`).
        if is_unsatisfiable_class(&want.class) {
            if let Some((_, ev)) = self.find_unsatisfiable_given() {
                return Some(ev);
            }
        }
        None
    }

    /// Finds an in-scope `Unsatisfiable msg` given (directly or via constraint tuples,
    /// constraint families, or superclasses), returning its class name and dictionary evidence.
    pub(super) fn find_unsatisfiable_given(&self) -> Option<(String, Core)> {
        if self.givens.is_empty() {
            return None;
        }
        // Fast path: direct `Unsatisfiable` given.
        for g in self.givens.iter().rev() {
            if is_unsatisfiable_class(&g.pred.class) {
                return Some((g.pred.class.clone(), g.ev.clone()));
            }
        }
        // O(1) gate: if `Unsatisfiable` is not defined in the environment, no superclass or
        // constraint family can reach it.
        if !self.env.classes.contains_key(UNSATISFIABLE_CLASS)
            && !self.env.classes.contains_key(UNSATISFIABLE_CLASS_ALT)
        {
            return None;
        }
        let mut seen = Vec::new();
        for g in self.givens.iter().rev() {
            if self.has_unsatisfiable_closure(&g.pred, 0, &mut seen) {
                if let Some(found) = self.search_unsatisfiable_closure(&g.pred, &g.ev, 0) {
                    return Some(found);
                }
            }
        }
        None
    }

    fn has_unsatisfiable_closure(&self, have: &Pred, depth: usize, seen: &mut Vec<Pred>) -> bool {
        if is_unsatisfiable_class(&have.class) {
            return true;
        }
        if depth > 16 {
            return false;
        }
        let owned;
        let cur: &Pred = if have.class == super::convert::CONSTRAINT_VAR
            || self.env.families.contains_key(&have.class)
        {
            owned = self.metas_zonk_pred(have);
            if is_unsatisfiable_class(&owned.class) {
                return true;
            }
            &owned
        } else {
            have
        };
        if seen.contains(cur) {
            return false;
        }
        seen.push(cur.clone());
        if let Some(parts) = constraint_tuple_parts(cur) {
            return parts.iter().any(|part| self.has_unsatisfiable_closure(part, depth + 1, seen));
        }
        if self.env.families.contains_key(&cur.class) {
            return self
                .constraint_family_parts(&cur.class, &cur.args)
                .is_some_and(|parts| parts.iter().any(|part| self.has_unsatisfiable_closure(part, depth + 1, seen)));
        }
        let Some(info) = self.class(&cur.class) else { return false };
        if info.supers.is_empty() {
            return false;
        }
        let args: Vec<Ty> = cur.args.iter().map(|a| self.metas.zonk(a)).collect();
        info.supers.iter().any(|sup| {
            let sup_pred = super::types::subst_gen_pred(sup, &args);
            self.has_unsatisfiable_closure(&sup_pred, depth + 1, seen)
        })
    }

    fn search_unsatisfiable_closure(&self, have: &Pred, ev: &Core, depth: usize) -> Option<(String, Core)> {
        if is_unsatisfiable_class(&have.class) {
            return Some((have.class.clone(), ev.clone()));
        }
        if depth > 16 {
            return None;
        }
        let owned;
        let cur: &Pred = if have.class == super::convert::CONSTRAINT_VAR
            || self.env.families.contains_key(&have.class)
        {
            owned = self.metas_zonk_pred(have);
            if is_unsatisfiable_class(&owned.class) {
                return Some((owned.class.clone(), ev.clone()));
            }
            &owned
        } else {
            have
        };
        if let Some(parts) = constraint_tuple_parts(cur) {
            let n = parts.len();
            for (i, part) in parts.into_iter().enumerate() {
                let mut counter = 0usize;
                let mut fresh = || {
                    counter += 1;
                    format!("ust%{depth}_{i}_{counter}")
                };
                let sel = select_field(ev.clone(), &Ty::tuple_con(n), n, i, &mut fresh);
                if let Some(found) = self.search_unsatisfiable_closure(&part, &sel, depth + 1) {
                    return Some(found);
                }
            }
            return None;
        }
        if self.env.families.contains_key(&cur.class) {
            if let Some(parts) = self.constraint_family_parts(&cur.class, &cur.args) {
                let n = parts.len();
                for (i, part) in parts.into_iter().enumerate() {
                    let sel = if n == 1 {
                        ev.clone()
                    } else {
                        let mut counter = 0usize;
                        let mut fresh = || {
                            counter += 1;
                            format!("usf%{depth}_{i}_{counter}")
                        };
                        select_field(ev.clone(), &Ty::tuple_con(n), n, i, &mut fresh)
                    };
                    if let Some(found) = self.search_unsatisfiable_closure(&part, &sel, depth + 1) {
                        return Some(found);
                    }
                }
            }
            return None;
        }
        let info = self.class(&cur.class)?;
        if info.supers.is_empty() {
            return None;
        }
        let nsupers = info.nsupers();
        let nfields = nsupers + info.methods.len();
        let dict_con = info.dict_con.clone();
        let args: Vec<Ty> = cur.args.iter().map(|a| self.metas.zonk(a)).collect();
        for (i, sup) in info.supers.iter().enumerate() {
            let sup_pred = super::types::subst_gen_pred(sup, &args);
            let mut counter = 0usize;
            let mut fresh = || {
                counter += 1;
                format!("us%{depth}_{counter}")
            };
            let sel = select_field(ev.clone(), &dict_con, nfields, i, &mut fresh);
            if let Some(found) = self.search_unsatisfiable_closure(&sup_pred, &sel, depth + 1) {
                return Some(found);
            }
        }
        None
    }

    /// Builds Core evidence for any wanted constraint from an in-scope `Unsatisfiable msg`
    /// dictionary (GHC Proposal #433): reuses the dictionary for `Unsatisfiable`, unit for
    /// equalities/coercions, and projects `unsatisfiableLifted` for any other constraint.
    fn unsatisfiable_evidence(&mut self, unsat_cls: &str, unsat_ev: &Core, want: &Pred) -> Core {
        if is_unsatisfiable_class(&want.class) {
            return unsat_ev.clone();
        }
        if is_eq_class(&want.class) || want.class == "GHC.Types.Coercible" {
            return Core::Con("Builtin.()".into(), vec![]);
        }
        if let Some((dict_con, nfields, method_idx)) = self.class(unsat_cls).and_then(|info| {
            if info.methods.is_empty() {
                None
            } else {
                let nsupers = info.nsupers();
                Some((info.dict_con.clone(), nsupers + info.methods.len(), nsupers))
            }
        }) {
            return select_field(unsat_ev.clone(), &dict_con, nfields, method_idx, &mut || {
                self.fresh_name("us")
            });
        }
        Core::Fail("unsatisfiable constraint".into())
    }

    fn search_closure(&self, have: &Pred, ev: &Core, want: &Pred, depth: usize) -> Option<Core> {
        let have_z = self.metas_zonk_pred(have);
        if pred_eq_ignoring_kind_sigs(&have_z, want) {
            return Some(ev.clone());
        }
        if depth > 16 {
            return None;
        }
        // A constraint tuple (`(c a, d a)`) gives each of its elements.
        if let Some(parts) = constraint_tuple_parts(&have_z) {
            let n = parts.len();
            for (i, part) in parts.into_iter().enumerate() {
                let mut counter = 0usize;
                let mut fresh = || {
                    counter += 1;
                    format!("st%{depth}_{i}_{counter}")
                };
                let sel = select_field(ev.clone(), &Ty::tuple_con(n), n, i, &mut fresh);
                if let Some(core) = self.search_closure(&part, &sel, want, depth + 1) {
                    return Some(core);
                }
            }
            return None;
        }
        // A constraint type family (`AllF c (x ': xs)` -> `(c x, All c xs)`) reduces after GADT
        // refinement even when it arrived as a superclass of a given class (`All c xs`).
        if self.env.families.contains_key(&have_z.class) {
            if let Some(parts) = self.constraint_family_parts(&have_z.class, &have_z.args) {
                let n = parts.len();
                for (i, part) in parts.into_iter().enumerate() {
                    let sel = if n == 1 {
                        ev.clone()
                    } else {
                        let mut counter = 0usize;
                        let mut fresh = || {
                            counter += 1;
                            format!("sf%{depth}_{i}_{counter}")
                        };
                        select_field(ev.clone(), &Ty::tuple_con(n), n, i, &mut fresh)
                    };
                    if let Some(core) = self.search_closure(&part, &sel, want, depth + 1) {
                        return Some(core);
                    }
                }
            }
            return None;
        }
        let info = self.class(&have_z.class)?;
        let nsupers = info.nsupers();
        for (i, sup) in info.supers.iter().enumerate() {
            let sup_pred = super::types::subst_gen_pred(sup, &have_z.args);
            let dict_con = info.dict_con.clone();
            let mut counter = 0usize;
            let mut fresh = || {
                counter += 1;
                format!("s%{depth}_{counter}")
            };
            let sel = select_field(ev.clone(), &dict_con, nsupers + info.methods.len(), i, &mut fresh);
            if let Some(core) = self.search_closure(&sup_pred, &sel, want, depth + 1) {
                return Some(core);
            }
        }
        None
    }

    /// Coarse kind of a zonked type for telling apart `Nat`, `Symbol`, `Char` and ordinary types
    /// when matching instances constrained by `KnownNat`, `KnownSymbol` or `KnownChar`.
    fn known_kind(&self, t: &Ty) -> Option<u8> {
        const NAT: u8 = 1;
        const SYMBOL: u8 = 2;
        const CHAR: u8 = 3;
        const OTHER: u8 = 4;
        let t = self.metas.zonk(t);
        let (head, args) = t.split_apps();
        match head {
            Ty::Con(c) => {
                if let Some(text) = c.strip_prefix('#') {
                    if !text.is_empty() && text.chars().all(|ch| ch.is_ascii_digit()) {
                        return Some(NAT);
                    }
                    if text.starts_with('"') {
                        return Some(SYMBOL);
                    }
                    if text.starts_with('\'') {
                        return Some(CHAR);
                    }
                }
                if self.env.families.contains_key(c) {
                    return None;
                }
                if c.rsplit_once('.').is_some_and(|(_, occ)| occ.starts_with('\'')) {
                    return Some(OTHER);
                }
                if self.env.tycons.contains_key(c)
                    || c == super::types::LIST
                    || c == super::types::ARROW
                    || c == super::types::FUN
                    || c.starts_with("Builtin.(")
                    || c.starts_with("GHC.Prim.")
                {
                    return Some(OTHER);
                }
                None
            }
            Ty::Skol(..) if args.is_empty() => {
                // Check if givens pin this skolem to Nat, Symbol, or Char.
                let mut avail = Vec::new();
                for g in self.givens.iter().rev() {
                    self.superclass_closure(&g.pred, &mut avail, 0);
                }
                for p in &avail {
                    if p.args.len() == 1 && self.metas.zonk(&p.args[0]) == t {
                        match p.class.as_str() {
                            "GHC.Internal.TypeNats.KnownNat" => return Some(NAT),
                            "GHC.Internal.TypeLits.KnownSymbol" => return Some(SYMBOL),
                            "GHC.Internal.TypeLits.KnownChar" => return Some(CHAR),
                            _ => {}
                        }
                    }
                }
                None
            }
            _ => None,
        }
    }

    /// Whether a type matches an instance head's annotated representation or structural kind.
    fn inst_kind_ok(&self, want: &str, t: &Ty) -> bool {
        if let Some(k) = want.strip_prefix("kind:") {
            self.kind_name_of(t).is_none_or(|have| super::families::same_kind(&have, k))
        } else {
            match self.type_rep_of(t) {
                TypeRep::Concrete(have) => want == have,
                TypeRep::Incompatible => false,
                TypeRep::Unknown => true,
            }
        }
    }

    /// Whether the types matched to an instance's variables have the kinds it fixes for them
    /// (`InstInfo::var_kinds`).
    fn inst_var_kinds_ok(&self, inst: &InstInfo, sub: &[Option<Ty>]) -> bool {
        inst.var_kinds.iter().zip(sub).all(|(k, t)| match (k, t) {
            (Some(k), Some(t)) => self.var_kind_name(t).is_none_or(|have| super::families::same_kind(&have, k)),
            _ => true,
        })
    }

    /// The kind of a type matched to an instance variable, in `InstInfo::var_kinds` notation,
    /// when it is certain: literals, rigid variables of known kind, and constructors whose
    /// declared kind is known (applied to some of their arguments). `None` otherwise.
    pub(super) fn var_kind_name(&self, t: &Ty) -> Option<String> {
        use super::kinds::Kind;
        let t = self.metas.zonk(t);
        if let Some((inner, k)) = t.as_kind_sig() {
            let tag = self.ty_to_kind_tag(k);
            if tag != "_" {
                return Some(normalize_lifted_kind_tag(&tag));
            }
            return self.var_kind_name(inner);
        }
        let (head, args) = t.split_apps();
        match head {
            Ty::Skol(..) => self.kind_name_of(&t).map(|tag| normalize_lifted_kind_tag(&tag)),
            Ty::Con(c) if c.starts_with('#') => self.kind_name_of(&t),
            Ty::Con(c) if c == super::types::ARROW => (args.len() == 2).then(|| "Type".into()),
            Ty::Con(c) if c == super::types::FUN => (args.len() == 3).then(|| "Type".into()),
            // Built-in promoted constructors (`'[]`, `':`, `'()`, `'(,)`, ...).
            Ty::Con(c) if super::families::promoted_builtin_kind_tag(c, args.len()).is_some() => {
                super::families::promoted_builtin_kind_tag(c, args.len())
            }
            // A promoted constructor (`'True :: Bool`, `'Nothing :: Maybe _`, `'Just x :: Maybe _`).
            Ty::Con(c) if c.rsplit_once('.').is_some_and(|(_, occ)| occ.starts_with('\'')) => {
                let (m, occ) = c.rsplit_once('.')?;
                let dc = self.env.datacons.get(&format!("{m}.{}", &occ[1..]))?;
                if args.len() > dc.arity {
                    return None;
                }
                let mut ty = &dc.scheme.ty;
                while let Ty::Forall(_, _, b) | Ty::Qual(_, b) = ty {
                    ty = b;
                }
                let mut consumed = 0usize;
                while consumed < dc.arity {
                    if let Some((_, res)) = ty.as_fun() {
                        ty = res;
                        consumed += 1;
                    } else {
                        break;
                    }
                }
                let k = self.ty_to_kind_tag(ty);
                if k == "_" {
                    return None;
                }
                Some(format!("{}{k}", "->:".repeat(consumed.saturating_sub(args.len()))))
            }
            Ty::Con(c) if c == super::types::LIST => match args.len() {
                0 => Some("->:Type".into()),
                1 => Some("Type".into()),
                _ => None,
            },
            // Tuples are also constraint tuples.
            Ty::Con(c) if c.starts_with("Builtin.(") => None,
            Ty::Con(c) if !self.env.synonyms.contains_key(c) => {
                if self.env.families.contains_key(c) {
                    return self.infer_applied_tycon_kind_tag(c, &args);
                }
                let mut k = self.kinds.tycons.get(c)?.clone();
                for _ in 0..args.len() {
                    k = match k {
                        Kind::Arr(_, r) => (*r).clone(),
                        _ => return None,
                    };
                }
                self.kind_to_tag(&k)
            }
            _ => None,
        }
    }

    /// Whether instance `a`'s head kind constraint at parameter `i` is no more specific than `b`'s.
    fn inst_kind_at_least_as_general(&self, a: &InstInfo, b: &InstInfo, i: usize) -> bool {
        let Some(Some(wa)) = a.kinds.get(i) else { return true };
        if let Some(Some(wb)) = b.kinds.get(i) {
            return match (wa.strip_prefix("kind:"), wb.strip_prefix("kind:")) {
                (Some(ka), Some(kb)) => super::families::kind_at_least_as_general(ka, kb),
                (None, None) => wa == wb,
                _ => false,
            };
        }
        let Some(bh) = b.head.get(i) else { return false };
        if let Some(ka) = wa.strip_prefix("kind:") {
            if self.kind_name_of(bh).is_some_and(|kb| super::families::kind_at_least_as_general(ka, &kb)) {
                return true;
            }
            let (bhead, bargs) = bh.split_apps();
            if let Ty::Gen(j) = bhead {
                if let Some(Some(mut vk)) = b.var_kinds.get(*j as usize).map(|o| o.as_deref()) {
                    for _ in 0..bargs.len() {
                        let Some(rest) = vk.strip_prefix("->:") else { return false };
                        vk = rest;
                    }
                    return super::families::kind_at_least_as_general(ka, vk);
                }
            }
            return false;
        }
        if let Some(rb) = self.rep_of_type(bh) {
            return rb == *wa;
        }
        // `b`'s head may be a variable (or variable application like `f a`) whose kind is fixed
        // in `b.var_kinds`.
        let (bhead, bargs) = bh.split_apps();
        if let Ty::Gen(j) = bhead {
            if let Some(Some(mut vk)) = b.var_kinds.get(*j as usize).map(|o| o.as_deref()) {
                for _ in 0..bargs.len() {
                    let Some(rest) = vk.strip_prefix("->:") else { return false };
                    vk = rest;
                }
                if let Some(rb) = runtime_rep_of_kind_tag(vk) {
                    return rb == *wa;
                }
            }
        }
        false
    }

    fn kinds_at_least_as_general(&self, a: &InstInfo, b: &InstInfo) -> bool {
        (0..a.kinds.len()).all(|i| self.inst_kind_at_least_as_general(a, b, i))
    }

    /// After `a`'s head matched `b`'s (with `b`'s variables rigid as `%rigid{j}`, giving
    /// `sub`), whether `a`'s variable kinds are no more specific than `b`'s: `ty :> sub` for
    /// any kind is more general than `(sym :: Symbol) :> sub`, not the other way round.
    fn var_kinds_at_least_as_general(&self, a: &InstInfo, sub: &[Option<Ty>], b: &InstInfo) -> bool {
        a.var_kinds.iter().zip(sub).all(|(k, t)| match (k, t) {
            (Some(k), Some(t)) => match t {
                Ty::Con(c) if c.starts_with("%rigid") => {
                    let j: Option<usize> = c["%rigid".len()..].parse().ok();
                    match j.and_then(|j| b.var_kinds.get(j)) {
                        Some(Some(kb)) => super::families::kind_at_least_as_general(k, kb),
                        // b's variable has no fixed kind: a is more specific, unless b has no kinds at all.
                        Some(None) => false,
                        None => true,
                    }
                }
                t => self.var_kind_name(t).is_none_or(|have| super::families::kind_at_least_as_general(k, &have)),
            },
            _ => true,
        })
    }

    /// Whether an instance's `KnownNat`/`KnownSymbol`/`KnownChar` context constraints are kind-
    /// compatible with the types matched to its head variables.
    fn inst_ctx_kind_ok(&self, inst: &InstInfo, sub: &[Option<Ty>]) -> bool {
        const NAT: u8 = 1;
        const SYMBOL: u8 = 2;
        const CHAR: u8 = 3;
        for p in &inst.ctx {
            if p.args.len() != 1 {
                continue;
            }
            let req = match p.class.as_str() {
                "GHC.Internal.TypeNats.KnownNat" => NAT,
                "GHC.Internal.TypeLits.KnownSymbol" => SYMBOL,
                "GHC.Internal.TypeLits.KnownChar" => CHAR,
                _ => continue,
            };
            if let Ty::Gen(v) = p.args[0] {
                if let Some(Some(bound)) = sub.get(v as usize) {
                    if let Some(actual) = self.known_kind(bound) {
                        if actual != req {
                            return false;
                        }
                    }
                }
            }
        }
        true
    }

    /// The placeholders `find_instance` leaves for an instance's context-only variables, replaced by
    /// fresh unification variables (one per variable).
    fn instantiate_unbound(&mut self, ctx: Vec<Pred>) -> Vec<Pred> {
        fn has(t: &Ty) -> bool {
            match t {
                Ty::Con(c) => c.starts_with(UNBOUND_PREFIX),
                Ty::App(f, x) => has(f) || has(x),
                _ => false,
            }
        }
        if !ctx.iter().any(|p| p.args.iter().any(has)) {
            return ctx;
        }
        let mut fresh: std::collections::HashMap<String, Ty> = std::collections::HashMap::new();
        fn replace(t: &Ty, fresh: &mut std::collections::HashMap<String, Ty>, meta: &mut dyn FnMut() -> Ty) -> Ty {
            match t {
                Ty::Con(c) if c.starts_with(UNBOUND_PREFIX) => fresh.entry(c.clone()).or_insert_with(meta).clone(),
                Ty::App(f, x) => Ty::app(replace(f, fresh, meta), replace(x, fresh, meta)),
                other => other.clone(),
            }
        }
        ctx.into_iter()
            .map(|p| Pred {
                class: p.class,
                args: p.args.iter().map(|a| replace(a, &mut fresh, &mut || self.meta())).collect(),
            })
            .collect()
    }

    /// The runtime representation of a zonked type's kind, as an annotation names it (`Int#` is
    /// "IntRep", a data type "BoxedRep Lifted"); None when not known here.
    pub(super) fn rep_of_type(&self, t: &Ty) -> Option<String> {
        match self.type_rep_of(t) {
            TypeRep::Concrete(rep) => Some(rep),
            TypeRep::Incompatible | TypeRep::Unknown => None,
        }
    }

    /// Rejects pattern binders whose type has a representation-polymorphic `TYPE r` kind
    /// (GHC-55287: a representation-polymorphic binder does not have a fixed RuntimeRep).
    pub(super) fn check_fixed_runtime_rep_binder(&mut self, ty: &Ty, loc: super::Loc) -> TR<()> {
        let t = self.metas.zonk(ty);
        let (head, args) = t.split_apps();
        if !args.is_empty() {
            return Ok(());
        }
        let Ty::Skol(id, _) = head else {
            return Ok(());
        };
        let Some(k_ty) = self.skol_kind_tys.get(id).cloned() else {
            return Ok(());
        };
        let k_norm = self.normalize(&self.metas.zonk(&k_ty));
        let (k_head, k_args) = k_norm.split_apps();
        let is_type_con = matches!(
            k_head,
            Ty::Con(c)
                if matches!(
                    c.as_str(),
                    "GHC.Prim.TYPE"
                        | "GHC.Types.TYPE"
                        | "GHC.Exts.TYPE"
                        | "GHC.Internal.Types.TYPE"
                        | "GHC.Internal.Prim.TYPE"
                )
        );
        if !is_type_con || k_args.len() != 1 {
            return Ok(());
        }
        let k_tag = self.ty_to_kind_tag(&k_norm);
        if runtime_rep_of_kind_tag(&k_tag).is_some() {
            return Ok(());
        }
        if matches!(self.skol_rep_from_givens(&t), Some(TypeRep::Concrete(_))) {
            return Ok(());
        }
        let shown = self.show(&t);
        Err(super::TcError {
            loc,
            msg: format!(
                "A representation-polymorphic type is not allowed here:\n  Binder has type ‘{shown}’ with non-fixed runtime representation"
            ),
        })
    }

    /// Rejects instantiating a lifted `Type`-kinded type variable with an unlifted type
    /// (`Int#`, `(# Int# | Double# #)`, `UnliftedType`, etc.) (`[GHC-18872]`).
    pub(super) fn check_lifted_instantiations(&mut self) {
        let checks = std::mem::take(&mut self.lifted_checks);
        for (ty, loc) in checks {
            let t = self.metas.zonk(&ty);
            let stripped = t.strip_kind_sig();
            let (head, _args) = stripped.split_apps();
            let is_unlifted_sum = matches!(head, Ty::Con(c) if c.starts_with("Builtin.(#|"));
            let rep = self.type_rep_of(&t);
            let is_unlifted_rep = matches!(
                rep,
                TypeRep::Concrete(ref r) if r != "BoxedRep Lifted"
            );
            let is_incompatible_kind = matches!(rep, TypeRep::Incompatible);
            if is_unlifted_sum || is_unlifted_rep || is_incompatible_kind {
                let shown = self.show(&t);
                let msg = if is_incompatible_kind && !is_unlifted_sum {
                    format!(
                        "Expected a type of kind ‘Type’, but ‘{shown}’ does not have kind ‘Type’"
                    )
                } else {
                    format!(
                        "Couldn't match a lifted type with an unlifted type:\n  Expected a lifted type (kind ‘Type’), got unlifted ‘{shown}’"
                    )
                };
                self.record_error(super::TcError { loc, msg });
            }
        }
    }

    /// Classifies a type's `RuntimeRep` for matching `TYPE <rep>`-indexed instance heads:
    /// concrete rep (`"BoxedRep Lifted"`, `"BoxedRep Unlifted"`, `"IntRep"`, ...), known
    /// incompatible (levity-polymorphic `TYPE r` or non-`TYPE` kind), or open/unknown.
    fn type_rep_of(&self, t: &Ty) -> TypeRep {
        let t = self.metas.zonk(t);
        if let Some((_, k_ty)) = t.as_kind_sig() {
            let tag = self.ty_to_kind_tag(k_ty);
            return match runtime_rep_of_kind_tag(&tag) {
                Some(rep) => TypeRep::Concrete(rep),
                None => TypeRep::Incompatible,
            };
        }
        if matches!(t, Ty::Qual(..) | Ty::Forall(..) | Ty::ForallVis(..)) {
            return TypeRep::Concrete("BoxedRep Lifted".into());
        }
        let (head, args) = t.split_apps();
        match head {
            Ty::Skol(id, _) => {
                if let Some(mut tag) = self.skol_kinds.get(id).map(String::as_str) {
                    for _ in 0..args.len() {
                        match tag.strip_prefix("->:") {
                            Some(rest) => tag = rest,
                            None => return TypeRep::Incompatible,
                        }
                    }
                    return match runtime_rep_of_kind_tag(tag) {
                        Some(rep) => TypeRep::Concrete(rep),
                        None => TypeRep::Incompatible,
                    };
                }
                if args.is_empty() {
                    if let Some(rep) = self.skol_rep_from_givens(&t) {
                        return rep;
                    }
                }
                // Unannotated rigid type variables in Haskell default to lifted `Type`
                // (`TYPE ('BoxedRep 'Lifted)`), e.g. `data Box = forall a. Box a` or
                // `f :: a -> IO Closure`.
                TypeRep::Concrete("BoxedRep Lifted".into())
            }
            Ty::Con(c) => {
                if c.starts_with('#') {
                    return TypeRep::Incompatible;
                }
                if c.rsplit_once('.').is_some_and(|(_, occ)| occ.starts_with('\'')) {
                    return TypeRep::Incompatible;
                }
                // `GHC.Types.Any` is declared as `type family Any :: k where {}`, so it lives in
                // `env.families` with poly-kind `Gen(0)`. Without an explicit kind signature
                // (e.g. `ghc-heap`'s `data Box = Box Any`), it is instantiated at lifted `Type`.
                if c == "GHC.Types.Any" {
                    return TypeRep::Concrete("BoxedRep Lifted".into());
                }
                if c.starts_with("Builtin.(#") {
                    return TypeRep::Incompatible;
                }
                if let Some(prim) = c.strip_prefix("GHC.Prim.") {
                    if let Some(rep) = prim_runtime_rep(prim, args.len()) {
                        return rep;
                    }
                }
                if let Some(ck) = self.kinds.tycons.get(c) {
                    let mut k = ck.clone();
                    let mut peeled = true;
                    for _ in 0..args.len() {
                        while let super::kinds::Kind::Forall(_, body) = k {
                            k = (*body).clone();
                        }
                        match k {
                            super::kinds::Kind::Arr(_, r) => k = (*r).clone(),
                            _ => {
                                peeled = false;
                                break;
                            }
                        }
                    }
                    while let super::kinds::Kind::Forall(_, body) = k {
                        k = (*body).clone();
                    }
                    if peeled {
                        if let Some(rep) = super::kinds::runtime_rep_of_kind(&k) {
                            return TypeRep::Concrete(rep);
                        }
                        return match k {
                            super::kinds::Kind::Gen(_)
                            | super::kinds::Kind::Meta(_)
                            | super::kinds::Kind::Bound(_) => TypeRep::Unknown,
                            super::kinds::Kind::App(ref f, ref r)
                                if matches!(f.as_ref(), super::kinds::Kind::Con(n) if n == "GHC.Prim.TYPE" || n == "GHC.Types.TYPE")
                                    && kind_is_open(r) =>
                            {
                                TypeRep::Unknown
                            }
                            _ => TypeRep::Incompatible,
                        };
                    }
                    return TypeRep::Unknown;
                }
                if self.env.families.contains_key(c) {
                    return TypeRep::Unknown;
                }
                if self.env.classes.contains_key(c) {
                    return TypeRep::Incompatible;
                }
                let known = c == super::types::LIST
                    || c == super::types::ARROW
                    || c == super::types::FUN
                    || c.starts_with("Builtin.(")
                    || self.env.tycons.contains_key(c);
                if known {
                    TypeRep::Concrete("BoxedRep Lifted".into())
                } else {
                    TypeRep::Unknown
                }
            }
            _ => TypeRep::Unknown,
        }
    }

    /// Infers a skolem's `TypeRep` from in-scope given constraints when the skolem has no
    /// explicit entry in `skol_kinds`.
    fn skol_rep_from_givens(&self, t: &Ty) -> Option<TypeRep> {
        let mut avail = Vec::new();
        for g in self.givens.iter().rev() {
            self.superclass_closure(&g.pred, &mut avail, 0);
        }
        for p in &avail {
            for (i, arg) in p.args.iter().enumerate() {
                if self.metas.zonk(arg) != *t {
                    continue;
                }
                match p.class.as_str() {
                    "GHC.Internal.TypeNats.KnownNat"
                    | "GHC.Internal.TypeLits.KnownSymbol"
                    | "GHC.Internal.TypeLits.KnownChar" => return Some(TypeRep::Incompatible),
                    _ => {}
                }
                if let Some(ck) = self.kinds.tycons.get(&p.class) {
                    let (params, _) = super::kinds::split_arrows(ck);
                    if let Some(pk) = params.get(i) {
                        if let Some(rep) = super::kinds::runtime_rep_of_kind(pk) {
                            return Some(TypeRep::Concrete(rep));
                        }
                        if matches!(pk, super::kinds::Kind::Con(_) | super::kinds::Kind::Arr(..)) {
                            return Some(TypeRep::Incompatible);
                        }
                    }
                }
            }
        }
        None
    }

    /// Finds an instance for a predicate, returning its dictionary name and instantiated context.
    pub fn find_instance(&self, want: &Pred) -> Option<(String, Vec<Pred>)> {
        match self.find_instance_checked(want) {
            InstLookup::Found { dict, ctx, .. } => Some((dict, ctx)),
            InstLookup::NotFound | InstLookup::Overlapping(_) => None,
        }
    }

    /// Finds an instance for a predicate, enforcing GHC's overlap pragma rules (`[GHC-43085]`)
    /// and also reporting the defining module of an overlapped instance when the chosen instance
    /// was compiled in a Safe (or SafeInferred) module and overlaps a non-overlappable instance
    /// from a different module (`[GHC-36705]`).
    pub(super) fn find_instance_checked(&self, want: &Pred) -> InstLookup {
        // Matching never changes the substitution. Resolve the wanted once, rather than
        // traversing its types again for every candidate (large derived Generic types in
        // particular). Kind annotations inspect these same resolved arguments.
        let zonked: Vec<Ty> = want.args.iter().map(|t| self.metas.zonk(t)).collect();
        let mut matches: Vec<(&InstInfo, Vec<Option<Ty>>)> = Vec::new();
        for inst in self.env.instances.for_class_head(&want.class, zonked.first()) {
            if !self.is_instance_visible(inst) || inst.head.len() != want.args.len() {
                continue;
            }
            // An instance for a kind (`(a :: TYPE 'IntRep)`, `(p :: Constraint)`) is for types of
            // that representation or kind.
            let kind_ok = inst.kinds.iter().zip(&zonked).all(|(k, t)| match k {
                Some(want_k) => self.inst_kind_ok(want_k, t),
                None => true,
            });
            if !kind_ok {
                continue;
            }
            let mut sub: Vec<Option<Ty>> = vec![None; inst.nvars as usize];
            let ok = self.match_head(&inst.head, &zonked, &mut sub);
            if ok && self.inst_ctx_kind_ok(inst, &sub) && self.inst_var_kinds_ok(inst, &sub) {
                matches.push((inst, sub));
            }
        }
        // A data instance's representation (`R:Vector136_1`, what `Vector Bit` reduces to) also
        // has the instances of its family application (`instance Eq (Vector a)`).
        if matches.is_empty() {
            let args: Vec<Ty> = zonked.iter().map(|t| self.family_form(t)).collect();
            if args != zonked {
                return self.find_instance_checked(&Pred { class: want.class.clone(), args });
            }
            return InstLookup::NotFound;
        }
        let rigid_vars: std::cell::OnceCell<Vec<Ty>> = std::cell::OnceCell::new();
        let rigid = |t: &Ty| super::types::subst_gen(t, rigid_vars.get_or_init(|| (0..64).map(|i| Ty::Con(format!("%rigid{i}"))).collect()));
        let more_general = |a: &InstInfo, b: &InstInfo| -> bool {
            // a's head matches b's (with b's variables rigid): a is at least as general as b.
            let mut sub: Vec<Option<Ty>> = vec![None; a.nvars as usize];
            let b_rigid: Vec<Ty> = b.head.iter().map(&rigid).collect();
            self.match_head(&a.head, &b_rigid, &mut sub)
                && self.kinds_at_least_as_general(a, b)
                && self.var_kinds_at_least_as_general(a, &sub, b)
        };
        let strictly_more_specific = |spec: &InstInfo, gen: &InstInfo| -> bool {
            more_general(gen, spec) && !more_general(spec, gen)
        };
        let best = if matches.len() == 1 {
            Some(0)
        } else {
            // GHC overlap resolution: eliminate any instance `gen` if there is a strictly more
            // specific matching instance `spec` and either `gen` allows being overlapped or
            // `spec` allows overlapping.
            let surviving: Vec<usize> = (0..matches.len())
                .filter(|&i| {
                    let gen = matches[i].0;
                    !(0..matches.len()).any(|j| {
                        if j == i {
                            return false;
                        }
                        let spec = matches[j].0;
                        strictly_more_specific(spec, gen)
                            && (gen.overlap.is_overlappable() || spec.overlap.is_overlapping())
                    })
                })
                .collect();
            if surviving.len() == 1 {
                Some(surviving[0])
            } else {
                // `INCOHERENT` instances are discarded when a unique non-incoherent instance
                // remains; if all remaining instances are `INCOHERENT`, pick the first.
                let non_incoherent: Vec<usize> = surviving
                    .iter()
                    .copied()
                    .filter(|&i| !matches[i].0.overlap.is_incoherent())
                    .collect();
                if non_incoherent.len() == 1 {
                    Some(non_incoherent[0])
                } else if non_incoherent.is_empty() {
                    surviving.first().copied()
                } else {
                    let heads = non_incoherent
                        .iter()
                        .map(|&i| {
                            let inst = matches[i].0;
                            self.show_pred(&Pred { class: inst.class.clone(), args: inst.head.clone() })
                        })
                        .collect();
                    return InstLookup::Overlapping(heads);
                }
            }
        };
        // An instance more specific than the chosen one that does not match yet but could once
        // the wanted's unknowns are known: the choice waits, as GHC's does (language-c99-util's
        // `Wrap t0 UnaryExpr` would otherwise take the general instance forever).
        if let Some(i) = best {
            let chosen = matches[i].0;
            if zonked.iter().any(|t| self.has_metas(t)) && !chosen.overlap.is_incoherent() {
                let block_head0 = zonked.first().filter(|t| self.family_app(t).is_none());
                let blocked = self.env.instances.for_class_head(&want.class, block_head0).any(|inst| {
                    self.is_instance_visible(inst)
                        && inst.head.len() == zonked.len()
                        && !std::ptr::eq(inst, chosen)
                        && !inst.overlap.is_incoherent()
                        && {
                            let mut sub: Vec<Option<Ty>> = vec![None; inst.nvars as usize];
                            inst.head.iter().zip(&zonked).all(|(pat, t)| self.could_match(pat, t, &mut sub))
                        }
                        && !matches.iter().any(|(m, _)| std::ptr::eq(*m, inst))
                        && inst.kinds.iter().zip(&zonked).all(|(k, t)| k.as_ref().is_none_or(|k| self.inst_kind_ok(k, t)))
                        && more_general(chosen, inst)
                        && !more_general(inst, chosen)
                });
                if blocked {
                    return InstLookup::NotFound;
                }
            }
        }
        if let Some(i) = best {
            let chosen = matches[i].0;
            let unsafe_overlap_with = if matches.len() > 1 && chosen.is_safe_compiled {
                let chosen_mod = chosen.defining_module();
                matches.iter().enumerate().find_map(|(j, (other, _))| {
                    if j == i || other.overlap.is_overlappable() {
                        return None;
                    }
                    let other_mod = other.defining_module();
                    if other_mod != chosen_mod {
                        Some(other_mod.unwrap_or("<unknown>").to_string())
                    } else {
                        None
                    }
                })
            } else {
                None
            };
            let (inst, sub) = matches.swap_remove(i);
            {
                // A variable only the context mentions (`coh` of `(coh ~ F o) => C o`) is a
                // placeholder here; the solver gives it a fresh unification variable.
                let args: Vec<Ty> = sub
                    .into_iter()
                    .enumerate()
                    .map(|(i, s)| s.unwrap_or_else(|| Ty::Con(format!("{UNBOUND_PREFIX}{i}"))))
                    .collect();
                let ctx = inst
                    .ctx
                    .iter()
                    .map(|p| Pred {
                        class: p.class.clone(),
                        args: p.args.iter().map(|t| subst_gen(t, &args)).collect(),
                    })
                    .collect();
                return InstLookup::Found { dict: inst.dict.clone(), ctx, unsafe_overlap_with };
            }
        }
        InstLookup::NotFound
    }

    /// Whether a given (or any of its superclasses) could become equal to `want` once the
    /// unknowns of both are known.
    fn given_could_match(&self, want: &Pred) -> bool {
        fn go(tc: &Checker, have: &Pred, want: &Pred, depth: usize, seen: &mut Vec<Pred>) -> bool {
            if tc.pred_could_unify(have, want) {
                return true;
            }
            if depth >= 8 || seen.contains(have) {
                return false;
            }
            seen.push(have.clone());
            let Some(info) = tc.class(&have.class) else { return false };
            for sup in &info.supers {
                if sup.class == QUANTIFIED_CLASS {
                    continue;
                }
                let sp = super::types::subst_gen_pred(sup, &have.args);
                if go(tc, &sp, want, depth + 1, seen) {
                    return true;
                }
            }
            false
        }
        let mut seen = Vec::new();
        self.givens.iter().any(|g| go(self, &g.pred, want, 0, &mut seen))
    }

    fn could_unify(&self, a: &Ty, b: &Ty) -> bool {
        let a = a.strip_kind_sig();
        let b = b.strip_kind_sig();
        if matches!(a, Ty::Meta(_)) || matches!(b, Ty::Meta(_)) || self.family_app(a).is_some() || self.family_app(b).is_some() {
            return true;
        }
        match (a, b) {
            (Ty::Con(x), Ty::Con(y)) => x == y,
            (Ty::App(f1, a1), Ty::App(f2, a2)) => self.could_unify(f1, f2) && self.could_unify(a1, a2),
            _ => a == b,
        }
    }

    /// Whether an instance head pattern could match a zonked type once its unknowns are known
    /// (they, and family applications, may become anything).
    fn could_match(&self, pat: &Ty, t: &Ty, sub: &mut Vec<Option<Ty>>) -> bool {
        let t = self.metas.prune(t);
        if matches!(t.strip_kind_sig(), Ty::Meta(_))
            || self.family_app(t.strip_kind_sig()).is_some()
            || self.family_app(pat.strip_kind_sig()).is_some()
        {
            return true;
        }
        if let Ty::Gen(i) = pat {
            let i = *i as usize;
            return match &sub[i] {
                Some(prev) => prev.strip_kind_sig() == t.strip_kind_sig() || self.has_metas(prev) || self.has_metas(&t),
                None => {
                    sub[i] = Some(t);
                    true
                }
            };
        }
        match (pat.as_kind_sig(), t.as_kind_sig()) {
            (Some((p, kp)), Some((a, ka))) => self.could_match(p, a, sub) && self.could_match(kp, ka, sub),
            (Some((p, _)), None) => self.could_match(p, &t, sub),
            (None, Some((a, _))) => self.could_match(pat, a, sub),
            (None, None) => match (pat, &t) {
                (Ty::Con(a), Ty::Con(b)) => a == b,
                (Ty::App(f1, a1), Ty::App(f2, a2)) => self.could_match(f1, f2, sub) && self.could_match(a1, a2, sub),
                (Ty::Con(a), Ty::App(f, m))
                    if a == super::types::ARROW
                        && matches!(self.metas.prune(f), Ty::Con(fc) if fc == super::types::FUN) =>
                {
                    self.could_match(&Ty::con(super::types::MULT_MANY), m, sub)
                }
                (Ty::App(f, m), Ty::Con(b))
                    if b == super::types::ARROW && matches!(f.as_ref(), Ty::Con(fc) if fc == super::types::FUN) =>
                {
                    self.could_match(m, &Ty::con(super::types::MULT_MANY), sub)
                }
                (Ty::Skol(..), _) => pat == &t,
                _ => false,
            },
        }
    }

    fn contains_family(&self, t: &Ty) -> bool {
        if self.env.families.is_empty() {
            return false;
        }
        if self.family_app(t.strip_kind_sig()).is_some() {
            return true;
        }
        match t {
            Ty::App(f, a) => self.contains_family(f) || self.contains_family(a),
            Ty::Forall(_, _, body) | Ty::ForallVis(_, body) => self.contains_family(body),
            _ => false,
        }
    }

    /// Matches an instance head against zonked wanted arguments. Head arguments containing
    /// type family applications (allowed under UndecidableInstances, e.g. `HasParams
    /// (TNotificationMessage m) (MessageParams m)`) are matched after non-family arguments
    /// bind their variables, substituting and normalizing the family pattern first.
    fn match_head(&self, head: &[Ty], args: &[Ty], sub: &mut Vec<Option<Ty>>) -> bool {
        if self.env.families.is_empty() || !head.iter().any(|p| self.contains_family(p)) {
            return head.iter().zip(args).all(|(pat, t)| self.match_ty(pat, t, sub));
        }
        let mut deferred: Vec<usize> = Vec::new();
        for (i, (pat, t)) in head.iter().zip(args).enumerate() {
            if self.contains_family(pat) {
                deferred.push(i);
            } else if !self.match_ty(pat, t, sub) {
                return false;
            }
        }
        for i in deferred {
            let pat = &head[i];
            let t = &args[i];
            let mut try_sub = sub.clone();
            if self.match_ty(pat, t, &mut try_sub) {
                *sub = try_sub;
                continue;
            }
            let partial: Vec<Ty> = sub
                .iter()
                .enumerate()
                .map(|(j, s)| s.clone().unwrap_or(Ty::Gen(j as u32)))
                .collect();
            let reduced = self.normalize(&subst_gen(pat, &partial));
            let norm_t = self.normalize(t);
            if !self.match_ty(&reduced, &norm_t, sub) {
                return false;
            }
        }
        true
    }

    /// One-way matching of an instance head pattern against a zonked type.
    fn match_ty(&self, pat: &Ty, t: &Ty, sub: &mut Vec<Option<Ty>>) -> bool {
        if let Ty::Gen(i) = pat {
            let i = *i as usize;
            return match &sub[i] {
                Some(prev) => prev.strip_kind_sig() == t.strip_kind_sig(),
                None => {
                    sub[i] = Some(t.clone());
                    true
                }
            };
        }
        match (pat.as_kind_sig(), t.as_kind_sig()) {
            (Some((p, kp)), Some((a, ka))) => self.match_ty(p, a, sub) && self.match_ty(kp, ka, sub),
            (Some((p, _)), None) => self.match_ty(p, t, sub),
            (None, Some((a, _))) => self.match_ty(pat, a, sub),
            (None, None) => match (pat, t) {
                (Ty::Con(a), Ty::Con(b)) => a == b,
                (Ty::App(f1, a1), Ty::App(f2, a2)) => self.match_ty(f1, f2, sub) && self.match_ty(a1, a2, sub),
                (Ty::Con(a), Ty::App(f, m))
                    if a == super::types::ARROW
                        && matches!(self.metas.prune(f), Ty::Con(fc) if fc == super::types::FUN) =>
                {
                    self.metas.prune(m).is_mult_many()
                }
                (Ty::App(f, m), Ty::Con(b))
                    if b == super::types::ARROW && matches!(f.as_ref(), Ty::Con(fc) if fc == super::types::FUN) =>
                {
                    self.match_ty(m, &Ty::con(super::types::MULT_MANY), sub)
                }
                // A rigid or locally-bound variable (in a quantified given's head) matches only itself.
                (Ty::Skol(..) | Ty::Bound(_), _) => pat == t,
                _ => false,
            },
        }
    }

    /// Defaulting for residual constraints on unconstrained type variables. Only applies
    /// when at least one class is numeric and a candidate type satisfies every constraint.
    /// Every defaultable variable is fixed in one pass; the rest is re-solved until stable.
    /// The predicate defaulting sees for a wanted: an implication waiting for its head's type
    /// (see `quantified_waits`) is seen as its head.
    pub(super) fn defaulting_view(&self, p: &Pred) -> Pred {
        let p = self.metas_zonk_pred(p);
        if p.class == QUANTIFIED_CLASS {
            if let Some(Ty::Forall(ids, _, head)) = p.args.first() {
                if let (true, (Ty::Con(class), args)) = (ids.is_empty(), head.split_apps()) {
                    return Pred { class: class.clone(), args: args.into_iter().cloned().collect() };
                }
            }
        }
        p
    }

    pub fn default_residual(&mut self, residual: Vec<Wanted>) -> TR<Vec<Wanted>> {
        let (released, mut residual) = self.release_waiting(residual, None);
        self.top_binds_from_evidence(released);
        loop {
            if residual.is_empty() {
                break;
            }
            let mut candidates: Vec<u32> = Vec::new();
            for w in &residual {
                let p = self.defaulting_view(&w.pred);
                for a in &p.args {
                    if let Ty::Meta(m) = self.metas.prune(a) {
                        if !candidates.contains(&m) {
                            candidates.push(m);
                        }
                    }
                }
            }
            let mut progress = false;
            // First resolve any unification variable fixed by a nominal position inside a
            // `Coercible` constraint (e.g. `MinPQueue k0 a` vs `MaxPQueue k a` -> `k0 := Down k`)
            // before falling back to representational partners or numeric/string defaulting.
            for &m in &candidates {
                if !matches!(self.metas.prune(&Ty::Meta(m)), Ty::Meta(x) if x == m) {
                    continue;
                }
                if let Some(t) = self.coercible_partner_nominal(m) {
                    self.metas.set_subst(m, Some(t));
                    progress = true;
                }
            }
            if progress {
                let (binds, rest) = self.solve(std::mem::take(&mut residual))?;
                self.top_binds_from_evidence(binds);
                residual = rest;
                continue;
            }
            for m in candidates {
                // Re-check: an earlier default may already have fixed this variable.
                if !matches!(self.metas.prune(&Ty::Meta(m)), Ty::Meta(x) if x == m) {
                    continue;
                }
                let preds_on_m: Vec<Pred> = residual
                    .iter()
                    .map(|w| self.defaulting_view(&w.pred))
                    .filter(|p| p.args.iter().any(|a| matches!(self.metas.prune(a), Ty::Meta(x) if x == m)))
                    .collect();
                // A variable that a coercion relates to a type is that type, as the nominal
                // role of a parameter (`coerce Set.intersection :: ModuleSet -> ...`, Set's
                // parameter being nominal) makes it in GHC.
                if let Some(t) = self.coercible_partner(m) {
                    self.metas.set_subst(m, Some(t));
                    progress = true;
                    continue;
                }
                // A type that only `Typeable` constrains is a kind argument this checker does not
                // track (kinds are not inferred for signatures); it is taken as unit.
                if preds_on_m.iter().all(|p| p.class == TYPEABLE_CLASS) && !preds_on_m.is_empty() {
                    self.metas.set_subst(m, Some(Ty::con("Builtin.()")));
                    progress = true;
                    continue;
                }
                // OverloadedStrings: a type that `IsString` constrains defaults to `String`, as GHC
                // defaults it (`putQ "text"` in a splice).
                let string_like = self.overloaded_strings && preds_on_m.iter().any(|p| p.class == "GHC.Internal.Data.String.IsString");
                let extended_like = self.extended_default_rules
                    && preds_on_m.iter().any(|p| is_extended_default_class(&p.class));
                if !string_like && !extended_like && !preds_on_m.iter().any(|p| is_numeric_class(&p.class)) {
                    continue;
                }
                let cands: Vec<Ty> = if let Some(defaults) = &self.numeric_defaults {
                    defaults.clone()
                } else if self.extended_default_rules {
                    let mut v = vec![Ty::con("Builtin.()"), Ty::con(super::types::LIST)];
                    if self.overloaded_strings {
                        v.push(Ty::app(Ty::con(super::types::LIST), Ty::con("GHC.Types.Char")));
                    }
                    v.extend(DEFAULT_CANDIDATES.iter().map(|c| Ty::con(c)));
                    v
                } else if string_like {
                    vec![Ty::app(Ty::con(super::types::LIST), Ty::con("GHC.Types.Char"))]
                } else {
                    DEFAULT_CANDIDATES.iter().map(|c| Ty::con(c)).collect()
                };
                for cand_ty in cands {
                    // Typeable holds at every candidate (its evidence is built, not declared).
                    let ok = preds_on_m.iter().all(|p| {
                        if p.class == TYPEABLE_CLASS {
                            return true;
                        }
                        let args: Vec<Ty> = p
                            .args
                            .iter()
                            .map(|a| if matches!(self.metas.prune(a), Ty::Meta(x) if x == m) { cand_ty.clone() } else { a.clone() })
                            .collect();
                        self.find_instance(&Pred {
                            class: p.class.clone(),
                            args,
                        })
                        .is_some()
                    });
                    if ok {
                        let loc = residual
                            .iter()
                            .find(|w| {
                                self.defaulting_view(&w.pred)
                                    .args
                                    .iter()
                                    .any(|a| matches!(self.metas.prune(a), Ty::Meta(x) if x == m))
                            })
                            .map(|w| w.loc)
                            .unwrap_or_default();
                        self.warnings.push((
                            loc,
                            format!("Defaulting type variable to type ‘{}’", self.show(&cand_ty)),
                            crate::diagnostic::Warning::TypeDefaults,
                        ));
                        self.metas.set_subst(m, Some(cand_ty));
                        progress = true;
                        break;
                    }
                }
            }
            if !progress {
                break;
            }
            let (binds, rest) = self.solve(std::mem::take(&mut residual))?;
            self.top_binds_from_evidence(binds);
            residual = rest;
        }
        // Any remaining `Coercible` constraint whose variable was kept open for the monomorphism
        // restriction is re-checked after defaulting and discharged if still valid/deferred.
        let mut kept = Vec::with_capacity(residual.len());
        let mut coerce_binds = Vec::new();
        for w in residual {
            if w.pred.class == "GHC.Types.Coercible" {
                if w.pred.args.len() == 2 {
                    match self.check_coercible(&w.pred.args[0], &w.pred.args[1]) {
                        CoerceResult::Fail(msg) => return Err(TcError { loc: w.loc, msg }),
                        CoerceResult::Defer
                            if !self.has_metas(&w.pred.args[0])
                                && !self.has_metas(&w.pred.args[1])
                                && !self.has_open_coercible_given() =>
                        {
                            return Err(TcError {
                                loc: w.loc,
                                msg: format!("Could not deduce ‘{}’", self.show_pred(&w.pred)),
                            });
                        }
                        _ => {}
                    }
                }
                coerce_binds.push((w.ev, Core::Con("Builtin.()".into(), vec![])));
            } else {
                kept.push(w);
            }
        }
        if !coerce_binds.is_empty() {
            self.top_binds_from_evidence(coerce_binds);
        }
        Ok(kept)
    }

    /// The type opposite unification variable `m` at a **nominal** position inside an in-scope
    /// coercion (e.g. `MinPQueue k0 a` vs `MaxPQueue k a` -> `MinPQueue (Down k) a` -> `Down k`).
    /// Nominal positions strictly require nominal equality `m ~N t`, so they must be resolved
    /// before any representational position (`k0 -> ...` vs `k -> ...`) defaults `m := k`.
    pub(super) fn coercible_partner_nominal(&mut self, m: u32) -> Option<Ty> {
        self.coercible_partner_inner(m, true)
    }

    /// The type opposite unification variable `m` in a coercion, preferring nominal positions
    /// over representational ones. Coercions without variables left are dropped.
    pub(super) fn coercible_partner(&mut self, m: u32) -> Option<Ty> {
        self.coercible_partner_inner(m, true)
            .or_else(|| self.coercible_partner_inner(m, false))
    }

    fn coercible_partner_in_pair(
        &self,
        pa: &Ty,
        pb: &Ty,
        m: u32,
        nominal_only: bool,
        given_pairs: &[(Ty, Ty, bool)],
    ) -> Option<Ty> {
        let mut best: Option<Ty> = None;
        self.coercible_partner_walk_pair(pa, pb, m, nominal_only, 0, given_pairs, &mut best);
        best
    }

    #[allow(clippy::too_many_arguments)]
    fn coercible_partner_walk_pair(
        &self,
        pa: &Ty,
        pb: &Ty,
        m: u32,
        nominal_only: bool,
        depth: usize,
        given_pairs: &[(Ty, Ty, bool)],
        best: &mut Option<Ty>,
    ) -> bool {
        // Through a newtype, its representation (containers' `coerce intersections`, from
        // `NonEmpty (Set t) -> Set t` to `NonEmpty (Intersection a) -> Intersection a`: `t` is
        // `a` under `Set`, or pqueue's `coerce mapMaybeWithKey`, where `k0` is `Down k` under
        // `MinPQueue` even though `k0` also appears representationally against `k` under `->`).
        fn has_bound(t: &Ty) -> bool {
            match t {
                Ty::Bound(_) => true,
                Ty::App(f, x) => has_bound(f) || has_bound(x),
                Ty::Forall(_, ps, b) | Ty::Qual(ps, b) => {
                    has_bound(b) || ps.iter().any(|p| p.args.iter().any(has_bound))
                }
                Ty::ForallVis(_, b) => has_bound(b),
                _ => false,
            }
        }
        /// Records a candidate partner, preferring non-meta types over bare unsolved metas.
        /// Returns `true` once a concrete/non-meta partner has been found.
        fn pick_partner(best: &mut Option<Ty>, cand: Ty) -> bool {
            let is_meta = matches!(cand, Ty::Meta(_));
            match best {
                None => {
                    *best = Some(cand);
                    !is_meta
                }
                Some(Ty::Meta(_)) if !is_meta => {
                    *best = Some(cand);
                    true
                }
                _ => false,
            }
        }
        #[allow(clippy::too_many_arguments)]
        fn walk(
            c: &Checker,
            a: &Ty,
            b: &Ty,
            m: u32,
            ctx_role: Role,
            nominal_only: bool,
            depth: usize,
            given_pairs: &[(Ty, Ty, bool)],
            best: &mut Option<Ty>,
        ) -> bool {
            let a = strip_kind_sigs(&c.metas.prune(a));
            let b = strip_kind_sigs(&c.metas.prune(b));
            match (&a, &b) {
                (Ty::Meta(x), Ty::Meta(y)) if x == y => return false,
                (Ty::Meta(x), _) if *x == m && !c.occurs_meta(m, &b) => {
                    if !nominal_only || ctx_role == Role::Nominal {
                        return pick_partner(best, b);
                    }
                    return false;
                }
                (_, Ty::Meta(y)) if *y == m && !c.occurs_meta(m, &a) => {
                    if !nominal_only || ctx_role == Role::Nominal {
                        return pick_partner(best, a);
                    }
                    return false;
                }
                (Ty::Meta(_), _) | (_, Ty::Meta(_)) => return false,
                _ => {}
            }
            if let (Ty::Forall(i1, p1, b1), Ty::Forall(i2, p2, b2)) = (&a, &b) {
                if i1.len() == i2.len() {
                    let mut sub_best = None;
                    if p1.len() == p2.len() {
                        for (q1, q2) in p1.iter().zip(p2.iter()) {
                            if q1.class == q2.class && q1.args.len() == q2.args.len() {
                                for (x1, x2) in q1.args.iter().zip(q2.args.iter()) {
                                    if walk(c, x1, x2, m, Role::Nominal, nominal_only, depth, given_pairs, &mut sub_best) {
                                        break;
                                    }
                                }
                            }
                        }
                    }
                    if let Some(r) = sub_best.take().filter(|r| !has_bound(r)) {
                        if pick_partner(best, r) {
                            return true;
                        }
                    }
                    walk(c, b1, b2, m, ctx_role, nominal_only, depth, given_pairs, &mut sub_best);
                    if let Some(r) = sub_best.filter(|r| !has_bound(r)) {
                        return pick_partner(best, r);
                    }
                }
                return false;
            }
            if let (Ty::ForallVis(_, b1), Ty::ForallVis(_, b2)) = (&a, &b) {
                let mut sub_best = None;
                walk(c, b1, b2, m, ctx_role, nominal_only, depth, given_pairs, &mut sub_best);
                if let Some(r) = sub_best.filter(|r| !has_bound(r)) {
                    return pick_partner(best, r);
                }
                return false;
            }
            if let (Ty::Qual(p1, b1), Ty::Qual(p2, b2)) = (&a, &b) {
                if p1.len() == p2.len() {
                    for (q1, q2) in p1.iter().zip(p2.iter()) {
                        if q1.class == q2.class && q1.args.len() == q2.args.len() {
                            for (x1, x2) in q1.args.iter().zip(q2.args.iter()) {
                                if walk(c, x1, x2, m, Role::Nominal, nominal_only, depth, given_pairs, best) {
                                    return true;
                                }
                            }
                        }
                    }
                }
                return walk(c, b1, b2, m, ctx_role, nominal_only, depth, given_pairs, best);
            }
            // Same-head application decomposition honouring parameter roles.
            let (ha, args_a) = a.split_apps();
            let (hb, args_b) = b.split_apps();
            let stuck_type_fam = |h: &Ty| matches!(h, Ty::Con(name) if c.env.families.get(name).is_some_and(|f| !f.data));
            if !stuck_type_fam(ha) && !stuck_type_fam(hb) && ha == hb && args_a.len() == args_b.len() && !args_a.is_empty() {
                match ha {
                    Ty::Con(name) => {
                        let is_newtype = c
                            .env
                            .tycons
                            .get(name)
                            .and_then(|t| t.cons.first())
                            .and_then(|con| c.env.datacons.get(con))
                            .is_some_and(|d| d.newtype);
                        // Under a representational context, an unwrappable newtype is unwrapped
                        // to its representation rather than decomposed argument-wise; if it
                        // cannot be unwrapped (e.g. abstract/constrained newtype or depth cap),
                        // decompose by its parameter roles instead of falling through to AppCo's
                        // nominal argument rule. Under a nominal context, a newtype constructor
                        // is injective and nominal (`Down k0 ~N Down k`).
                        let can_unwrap = is_newtype
                            && ctx_role != Role::Nominal
                            && depth < 8
                            && (c.newtype_unwrap_general(&a).is_some()
                                || c.newtype_unwrap_general(&b).is_some());
                        if ctx_role == Role::Nominal || !can_unwrap {
                            for (i, (xa, xb)) in args_a.iter().zip(args_b.iter()).enumerate() {
                                let sub_role = if ctx_role == Role::Nominal {
                                    Role::Nominal
                                } else {
                                    match c.tycon_param_role(name, i, &mut HashSet::new()) {
                                        Role::Phantom => continue,
                                        Role::Nominal => Role::Nominal,
                                        Role::Representational | Role::Infer => Role::Representational,
                                    }
                                };
                                if walk(c, xa, xb, m, sub_role, nominal_only, depth, given_pairs, best) {
                                    return true;
                                }
                            }
                            return false;
                        }
                    }
                    Ty::Skol(..) | Ty::Bound(_) => {
                        for (xa, xb) in args_a.iter().zip(args_b.iter()) {
                            if walk(c, xa, xb, m, Role::Nominal, nominal_only, depth, given_pairs, best) {
                                return true;
                            }
                        }
                        return false;
                    }
                    _ => {}
                }
            }
            // Unwrap newtypes on either or both sides (only allowed in representational context).
            if ctx_role != Role::Nominal && depth < 8 {
                match (c.newtype_unwrap_general(&a), c.newtype_unwrap_general(&b)) {
                    (Some(ua), Some(ub)) => {
                        return walk(c, &ua, &ub, m, ctx_role, nominal_only, depth + 1, given_pairs, best);
                    }
                    (Some(u), None) => {
                        return walk(c, &u, &b, m, ctx_role, nominal_only, depth + 1, given_pairs, best);
                    }
                    (None, Some(u)) => {
                        return walk(c, &a, &u, m, ctx_role, nominal_only, depth + 1, given_pairs, best);
                    }
                    (None, None) => {}
                }
            }
            // Application congruence (`AppCo`): `Coercible (f1 x1) (f2 x2)` with `Coercible f1 f2`
            // requires nominal equality `x1 ~N x2`.
            if let (Ty::App(f1, x1), Ty::App(f2, x2)) = (&a, &b) {
                let head_ok = if ctx_role == Role::Nominal {
                    matches!(c.check_nominal_eq(f1, f2), CoerceResult::Solved)
                } else {
                    matches!(c.check_coercible(f1, f2), CoerceResult::Solved)
                };
                if head_ok && walk(c, x1, x2, m, Role::Nominal, nominal_only, depth, given_pairs, best) {
                    return true;
                }
            }
            // Step across a given `Coercible x y` or nominal equality `x ~ y`
            // (e.g. autodocodec's `HashMapCodec` gives `Coercible b (HashMap k v)` beside
            // `coerce :: Parser (HashMap ?k ?v) -> Parser b`).
            if depth < 8 {
                for (ga, gb, is_nom) in given_pairs {
                    if ctx_role == Role::Nominal && !*is_nom {
                        continue;
                    }
                    for (lhs, rhs) in [(ga, gb), (gb, ga)] {
                        if *lhs == b && *rhs != b {
                            if walk(c, &a, rhs, m, ctx_role, nominal_only, depth + 1, given_pairs, best) {
                                return true;
                            }
                        } else if *lhs == a && *rhs != a {
                            if walk(c, rhs, &b, m, ctx_role, nominal_only, depth + 1, given_pairs, best) {
                                return true;
                            }
                        }
                    }
                }
            }
            false
        }
        walk(self, pa, pb, m, Role::Representational, nominal_only, depth, given_pairs, best)
    }

    fn coercible_partner_inner(&mut self, m: u32, nominal_only: bool) -> Option<Ty> {
        let pairs = std::mem::take(&mut self.coercions);
        let kept: Vec<(Ty, Ty)> = pairs.into_iter().filter(|(a, b)| self.has_metas(a) || self.has_metas(b)).collect();
        let (given_pairs, _) = self.collect_given_coercible_pairs(true);
        let mut best: Option<Ty> = None;
        // Only pairs where neither top-level side is a bare unification variable (a bare variable
        // against a type is ambiguous in GHC), except when stepping across a given `Coercible`.
        for (a, b) in &kept {
            let pa = strip_kind_sigs(&self.normalize(a));
            let pb = strip_kind_sigs(&self.normalize(b));
            if !matches!(pa, Ty::Meta(_)) && !matches!(pb, Ty::Meta(_)) {
                if self.coercible_partner_walk_pair(&pa, &pb, m, nominal_only, 0, &given_pairs, &mut best) {
                    break;
                }
                continue;
            }
            if !nominal_only {
                for (ga, gb, _) in &given_pairs {
                    for (lhs, rhs) in [(ga, gb), (gb, ga)] {
                        if *lhs == pb && matches!(pa, Ty::Meta(x) if x == m) {
                            if self.coercible_partner_walk_pair(&pa, rhs, m, false, 1, &given_pairs, &mut best) {
                                break;
                            }
                        } else if *lhs == pa && matches!(pb, Ty::Meta(x) if x == m) {
                            if self.coercible_partner_walk_pair(rhs, &pb, m, false, 1, &given_pairs, &mut best) {
                                break;
                            }
                        }
                    }
                    if best.as_ref().is_some_and(|t| !matches!(t, Ty::Meta(_))) {
                        break;
                    }
                }
                if best.as_ref().is_some_and(|t| !matches!(t, Ty::Meta(_))) {
                    break;
                }
            }
        }
        self.coercions = kept;
        best
    }

    fn coerce_fail(&self, a: &Ty, b: &Ty) -> CoerceResult {
        let (sa, sb) = self.show_type_pair(a, b);
        CoerceResult::Fail(format!(
            "Couldn't match representation of type ‘{sa}’ with that of ‘{sb}’ arising from a use of ‘coerce’"
        ))
    }

    /// Returns the role of parameter `idx` of `tycon`, honouring explicit `type role`
    /// annotations and inferring roles from constructor definitions when unannotated.
    /// Returns the resolved roles (explicit annotation or inferred) for all parameters of `tycon`.
    pub fn resolved_tycon_roles(&self, tycon: &str, arity: usize) -> Vec<Role> {
        let mut visiting = HashSet::new();
        (0..arity)
            .map(|i| self.tycon_param_role(tycon, i, &mut visiting))
            .collect()
    }

    fn tycon_param_role(
        &self,
        tycon: &str,
        idx: usize,
        visiting: &mut HashSet<(String, usize)>,
    ) -> Role {
        if let Some(roles) = self.env.tycon_roles.get(tycon) {
            if let Some(&r) = roles.get(idx) {
                if r != Role::Infer {
                    return r;
                }
            }
        }
        // Built-in tuples, unboxed tuples, and unboxed sums are representational in all parameters.
        if tycon.starts_with("Builtin.(")
            || tycon.starts_with("GHC.Tuple.")
            || tycon.starts_with("GHC.Prim.(#")
            || tycon.starts_with("GHC.Types.Tuple")
        {
            return Role::Representational;
        }
        // Type and data families have nominal parameters.
        if self.env.families.contains_key(tycon) {
            return Role::Nominal;
        }
        let key = (tycon.to_string(), idx);
        if !visiting.insert(key.clone()) {
            // Least fixed point for recursive occurrences: Phantom < Representational < Nominal.
            return Role::Phantom;
        }
        let role = self.infer_tycon_param_role(tycon, idx, visiting);
        visiting.remove(&key);
        role
    }

    pub(super) fn infer_tycon_param_role(
        &self,
        tycon: &str,
        idx: usize,
        visiting: &mut HashSet<(String, usize)>,
    ) -> Role {
        let Some(tc) = self.env.tycons.get(tycon) else {
            return Role::Representational;
        };
        if tc.is_boot_abstract {
            return Role::Representational;
        }
        if tc.cons.is_empty() {
            return Role::Phantom;
        }
        let mut role = Role::Phantom;
        for con_name in &tc.cons {
            let Some(dc) = self.env.datacons.get(con_name) else {
                role = role_lub(role, Role::Representational);
                continue;
            };
            let mut fields = Vec::new();
            let mut cur = &dc.scheme.ty;
            while let Some((arg, rest)) = cur.as_fun() {
                fields.push(arg);
                cur = rest;
            }
            let (_, res_args) = cur.strip_kind_sig().split_apps();
            let target_gen = match res_args.get(idx).map(|t| t.strip_kind_sig()) {
                Some(Ty::Gen(g)) => {
                    let count = res_args
                        .iter()
                        .filter(|a| matches!(a.strip_kind_sig(), Ty::Gen(g2) if g2 == g))
                        .count();
                    if count > 1 {
                        return Role::Nominal;
                    }
                    *g
                }
                Some(_) => return Role::Nominal,
                None => {
                    role = role_lub(role, Role::Representational);
                    continue;
                }
            };
            for pred in &dc.scheme.preds {
                if pred.args.iter().any(|a| ty_mentions_gen(a, target_gen)) {
                    if pred.class == "GHC.Types.Coercible" {
                        role = role_lub(role, Role::Representational);
                    } else {
                        return Role::Nominal;
                    }
                }
            }
            for field in fields {
                let r = self.infer_role_in_ty(field, target_gen, Role::Representational, visiting);
                role = role_lub(role, r);
                if role == Role::Nominal {
                    return Role::Nominal;
                }
            }
        }
        role
    }

    fn infer_role_in_ty(
        &self,
        t: &Ty,
        target: u32,
        ctx_role: Role,
        visiting: &mut HashSet<(String, usize)>,
    ) -> Role {
        if ctx_role == Role::Phantom {
            return Role::Phantom;
        }
        let t = t.strip_kind_sig();
        match t {
            Ty::Gen(g) if *g == target => ctx_role,
            Ty::Gen(_) | Ty::Con(_) | Ty::Meta(_) | Ty::Skol(..) | Ty::Bound(_) => Role::Phantom,
            Ty::Qual(ps, body) | Ty::Forall(_, ps, body) => {
                let mut r = self.infer_role_in_ty(body, target, ctx_role, visiting);
                for p in ps {
                    if p.args.iter().any(|a| ty_mentions_gen(a, target)) {
                        let pr = if p.class == "GHC.Types.Coercible" {
                            role_compose(ctx_role, Role::Representational)
                        } else {
                            Role::Nominal
                        };
                        r = role_lub(r, pr);
                    }
                }
                r
            }
            Ty::ForallVis(_, body) => self.infer_role_in_ty(body, target, ctx_role, visiting),
            Ty::App(..) => {
                let (head, args) = t.split_apps();
                let head = head.strip_kind_sig();
                let mut r = self.infer_role_in_ty(head, target, ctx_role, visiting);
                match head {
                    Ty::Con(name) => {
                        for (i, arg) in args.iter().enumerate() {
                            let param_role = self.tycon_param_role(name, i, visiting);
                            let sub_ctx = role_compose(ctx_role, param_role);
                            r = role_lub(r, self.infer_role_in_ty(arg, target, sub_ctx, visiting));
                            if r == Role::Nominal {
                                return Role::Nominal;
                            }
                        }
                    }
                    _ => {
                        // Arguments applied to a type variable head are always Nominal.
                        for arg in args {
                            r = role_lub(r, self.infer_role_in_ty(arg, target, Role::Nominal, visiting));
                            if r == Role::Nominal {
                                return Role::Nominal;
                            }
                        }
                    }
                }
                r
            }
        }
    }

    /// Unwraps a newtype application, supporting poly-kinded/GADT newtypes (whose `scheme.nvars`
    /// may include extra kind variables) and over-applied newtypes.
    fn newtype_unwrap_general(&self, t: &Ty) -> Option<Ty> {
        let t = strip_kind_sigs(&self.normalize(t));
        let (head, args) = t.split_apps();
        let Ty::Con(name) = head else { return None };
        let con = self.env.tycons.get(name)?.cons.first()?;
        if let Some(vis) = &self.visible_cons {
            if !vis.contains(con) {
                return None;
            }
        }
        let d = self.env.datacons.get(con)?;
        if !d.newtype || !d.scheme.preds.is_empty() {
            return None;
        }
        let (field, res) = d.scheme.ty.as_fun()?;
        let (_, res_args) = res.strip_kind_sig().split_apps();
        let mut eff_field = field;
        let eff_res_args = if args.len() < res_args.len() {
            // GHC eta-reduced newtype coercion (`mkNewTypeCo`):
            // e.g. `newtype Wrap1 f a = Wrap1 (f a)` applied as `Wrap1 Maybe`
            // unwraps to `Maybe` when each omitted trailing parameter `g` appears
            // only as the matching trailing argument of `field` and not in earlier
            // `res_args` or the remaining prefix of `field`.
            let mut f = field.strip_kind_sig();
            for k in (args.len()..res_args.len()).rev() {
                let Ty::Gen(g) = res_args[k].strip_kind_sig() else {
                    return None;
                };
                if res_args[..k].iter().any(|ra| ty_mentions_gen(ra, *g)) {
                    return None;
                }
                let Ty::App(fh, fa) = f else {
                    return None;
                };
                if !matches!(fa.strip_kind_sig(), Ty::Gen(fg) if fg == g) {
                    return None;
                }
                if ty_mentions_gen(fh, *g) {
                    return None;
                }
                f = fh.strip_kind_sig();
            }
            eff_field = f;
            &res_args[..args.len()]
        } else {
            &res_args[..]
        };
        let mut sub: Vec<Ty> = (0..d.scheme.nvars).map(Ty::Gen).collect();
        for (ra, a) in eff_res_args.iter().zip(args.iter()) {
            match ra.strip_kind_sig() {
                Ty::Gen(g) if (*g as usize) < sub.len() => sub[*g as usize] = (*a).clone(),
                other => {
                    if other != a.strip_kind_sig() {
                        return None;
                    }
                }
            }
        }
        let base = subst_gen(eff_field, &sub);
        let extra: Vec<Ty> = args[eff_res_args.len()..].iter().map(|a| (*a).clone()).collect();
        let unwrapped = strip_kind_sigs(&self.normalize(&Ty::apps(base, extra)));
        if unwrapped == t {
            None
        } else {
            Some(unwrapped)
        }
    }

    /// Checks nominal equality (`a ~ b`) without unwrapping newtypes.
    fn check_nominal_eq(&self, a: &Ty, b: &Ty) -> CoerceResult {
        let (given_eqs, _) = self.collect_given_coercible_pairs(false);
        let (quant_rules, _) = self.collect_given_quant_coercible_rules();
        self.check_nominal_eq_rec(a, b, 0, &mut Vec::new(), &given_eqs, &quant_rules)
    }

    fn check_nominal_eq_rec(
        &self,
        a: &Ty,
        b: &Ty,
        depth: usize,
        visited: &mut Vec<(Ty, Ty)>,
        given_pairs: &[(Ty, Ty, bool)],
        quant_rules: &[QuantCoercibleRule],
    ) -> CoerceResult {
        let a = strip_kind_sigs(&self.normalize(a));
        let b = strip_kind_sigs(&self.normalize(b));
        if a == b {
            return CoerceResult::Solved;
        }
        if depth > 24 {
            return CoerceResult::Defer;
        }
        if visited.iter().any(|(va, vb)| (*va == a && *vb == b) || (*va == b && *vb == a)) {
            return self.coerce_fail(&a, &b);
        }
        for (ga, gb, is_nom) in given_pairs {
            if *is_nom && ((*ga == a && *gb == b) || (*ga == b && *gb == a)) {
                return CoerceResult::Solved;
            }
        }
        if matches!(a, Ty::Meta(_)) || matches!(b, Ty::Meta(_)) {
            return CoerceResult::Defer;
        }
        visited.push((a.clone(), b.clone()));
        let res = self.check_nominal_eq_step(&a, &b, depth, visited, given_pairs, quant_rules);
        visited.pop();
        res
    }

    fn check_nominal_eq_step(
        &self,
        a: &Ty,
        b: &Ty,
        depth: usize,
        visited: &mut Vec<(Ty, Ty)>,
        given_pairs: &[(Ty, Ty, bool)],
        quant_rules: &[QuantCoercibleRule],
    ) -> CoerceResult {
        let (ha, args_a) = a.split_apps();
        let (hb, args_b) = b.split_apps();
        if matches!(ha, Ty::Meta(_)) || matches!(hb, Ty::Meta(_)) {
            return CoerceResult::Defer;
        }
        let stuck_fam = |h: &Ty| matches!(h, Ty::Con(c) if self.env.families.get(c).is_some_and(|f| !f.data));
        if !stuck_fam(ha) && !stuck_fam(hb) {
            if ha == hb && args_a.len() == args_b.len() && !args_a.is_empty() {
                let mut deferred = false;
                let mut ok = true;
                for (xa, xb) in args_a.iter().zip(args_b.iter()) {
                    match self.check_nominal_eq_rec(xa, xb, depth + 1, visited, given_pairs, quant_rules) {
                        CoerceResult::Solved => {}
                        CoerceResult::Defer => deferred = true,
                        CoerceResult::Fail(_) => {
                            ok = false;
                            break;
                        }
                    }
                }
                if ok {
                    return if deferred { CoerceResult::Defer } else { CoerceResult::Solved };
                }
            } else if let (Ty::Forall(i1, p1, b1), Ty::Forall(i2, p2, b2)) = (a, b) {
                if i1.len() == i2.len() && p1.len() == p2.len() {
                    let canon: Vec<Ty> = (0..i1.len() as u32)
                        .map(|k| Ty::Bound(2_000_000 + (depth as u32) * 64 + k))
                        .collect();
                    let mut deferred = false;
                    let mut ok = true;
                    for (q1, q2) in p1.iter().zip(p2.iter()) {
                        let q1 = subst_bound_pred(q1, i1, &canon);
                        let q2 = subst_bound_pred(q2, i2, &canon);
                        if q1.class != q2.class || q1.args.len() != q2.args.len() {
                            ok = false;
                            break;
                        }
                        for (x1, x2) in q1.args.iter().zip(q2.args.iter()) {
                            match self.check_nominal_eq_rec(x1, x2, depth + 1, visited, given_pairs, quant_rules) {
                                CoerceResult::Solved => {}
                                CoerceResult::Defer => deferred = true,
                                CoerceResult::Fail(_) => {
                                    ok = false;
                                    break;
                                }
                            }
                        }
                        if !ok {
                            break;
                        }
                    }
                    if ok {
                        let nb1 = subst_bound(b1, i1, &canon);
                        let nb2 = subst_bound(b2, i2, &canon);
                        let body_res = if p1.is_empty() {
                            self.check_nominal_eq_rec(&nb1, &nb2, depth + 1, visited, given_pairs, quant_rules)
                        } else {
                            let mut local_pairs = given_pairs.to_vec();
                            let mut local_rules = quant_rules.to_vec();
                            let mut local_open = false;
                            for q1 in p1 {
                                let q1 = subst_bound_pred(q1, i1, &canon);
                                self.extend_local_coercible_givens(&q1, &mut local_pairs, &mut local_rules, &mut local_open);
                            }
                            self.check_nominal_eq_rec(&nb1, &nb2, depth + 1, visited, &local_pairs, &local_rules)
                        };
                        match body_res {
                            CoerceResult::Solved => {
                                return if deferred { CoerceResult::Defer } else { CoerceResult::Solved };
                            }
                            CoerceResult::Defer => return CoerceResult::Defer,
                            CoerceResult::Fail(_) => {}
                        }
                    }
                }
            } else if let (Ty::ForallVis(i1, b1), Ty::ForallVis(i2, b2)) = (a, b) {
                let canon = [Ty::Bound(2_000_000 + (depth as u32) * 64)];
                let nb1 = subst_bound(b1, &[*i1], &canon);
                let nb2 = subst_bound(b2, &[*i2], &canon);
                match self.check_nominal_eq_rec(&nb1, &nb2, depth + 1, visited, given_pairs, quant_rules) {
                    CoerceResult::Solved => return CoerceResult::Solved,
                    CoerceResult::Defer => return CoerceResult::Defer,
                    CoerceResult::Fail(_) => {}
                }
            } else if let (Ty::Qual(p1, b1), Ty::Qual(p2, b2)) = (a, b) {
                if p1.len() == p2.len() {
                    let mut deferred = false;
                    let mut ok = true;
                    for (q1, q2) in p1.iter().zip(p2.iter()) {
                        if q1.class != q2.class || q1.args.len() != q2.args.len() {
                            ok = false;
                            break;
                        }
                        for (x1, x2) in q1.args.iter().zip(q2.args.iter()) {
                            match self.check_nominal_eq_rec(x1, x2, depth + 1, visited, given_pairs, quant_rules) {
                                CoerceResult::Solved => {}
                                CoerceResult::Defer => deferred = true,
                                CoerceResult::Fail(_) => {
                                    ok = false;
                                    break;
                                }
                            }
                        }
                        if !ok {
                            break;
                        }
                    }
                    if ok {
                        let body_res = if p1.is_empty() {
                            self.check_nominal_eq_rec(b1, b2, depth + 1, visited, given_pairs, quant_rules)
                        } else {
                            let mut local_pairs = given_pairs.to_vec();
                            let mut local_rules = quant_rules.to_vec();
                            let mut local_open = false;
                            for q1 in p1 {
                                self.extend_local_coercible_givens(q1, &mut local_pairs, &mut local_rules, &mut local_open);
                            }
                            self.check_nominal_eq_rec(b1, b2, depth + 1, visited, &local_pairs, &local_rules)
                        };
                        match body_res {
                            CoerceResult::Solved => {
                                return if deferred { CoerceResult::Defer } else { CoerceResult::Solved };
                            }
                            CoerceResult::Defer => return CoerceResult::Defer,
                            CoerceResult::Fail(_) => {}
                        }
                    }
                }
            }
        }
        // Application congruence for nominal equality (`fa ~ fb` and `xa ~ xb` => `fa xa ~ fb xb`).
        if let (Ty::App(fa, xa), Ty::App(fb, xb)) = (a, b) {
            let arg_res = self.check_nominal_eq_rec(xa, xb, depth + 1, visited, given_pairs, quant_rules);
            if !matches!(arg_res, CoerceResult::Fail(_)) {
                let fn_res = self.check_nominal_eq_rec(fa, fb, depth + 1, visited, given_pairs, quant_rules);
                match (fn_res, arg_res) {
                    (CoerceResult::Solved, CoerceResult::Solved) => return CoerceResult::Solved,
                    (CoerceResult::Solved | CoerceResult::Defer, CoerceResult::Solved | CoerceResult::Defer) => {
                        return CoerceResult::Defer;
                    }
                    _ => {}
                }
            }
        }
        // Quantified nominal equality rules (`forall a. ... => F a ~ G a`).
        let mut quant_deferred = false;
        for rule in quant_rules {
            if !rule.is_nominal {
                continue;
            }
            for (rlhs, rrhs) in [(&rule.lhs, &rule.rhs), (&rule.rhs, &rule.lhs)] {
                let mut sub: Vec<Option<Ty>> = vec![None; rule.nvars];
                if self.match_ty(rlhs, a, &mut sub) && self.match_ty(rrhs, b, &mut sub) {
                    let unbound_in_ctx = (0..rule.nvars).any(|i| {
                        sub[i].is_none()
                            && rule
                                .ctx
                                .iter()
                                .any(|p| p.args.iter().any(|arg| ty_mentions_gen(arg, i as u32)))
                    });
                    if unbound_in_ctx {
                        continue;
                    }
                    let inst: Vec<Ty> = sub
                        .into_iter()
                        .map(|s| s.unwrap_or_else(|| Ty::con("Builtin.()")))
                        .collect();
                    match self.check_quant_rule_ctx(
                        &rule.ctx,
                        &inst,
                        depth,
                        0,
                        &mut Vec::new(),
                        given_pairs,
                        quant_rules,
                        false,
                    ) {
                        CoerceResult::Solved => return CoerceResult::Solved,
                        CoerceResult::Defer => quant_deferred = true,
                        CoerceResult::Fail(_) => {}
                    }
                } else if (self.has_metas(a) || self.has_metas(b))
                    && self.could_match_pat(rlhs, a)
                    && self.could_match_pat(rrhs, b)
                {
                    quant_deferred = true;
                }
            }
        }
        // Transitivity across given nominal equalities (`~` / `~~`), including rewriting
        // an application head spine prefix (`f ~ g => f x ~ g x`).
        for (ga, gb, is_nom) in given_pairs {
            if !*is_nom || ga == gb {
                continue;
            }
            for (lhs, rhs) in [(ga, gb), (gb, ga)] {
                if let Some(a2) = rewrite_app_prefix(a, lhs, rhs) {
                    if a2 != *a {
                        match self.check_nominal_eq_rec(&a2, b, depth + 1, visited, given_pairs, quant_rules) {
                            res @ (CoerceResult::Solved | CoerceResult::Defer) => return res,
                            CoerceResult::Fail(_) => {}
                        }
                    }
                } else if let Some(b2) = rewrite_app_prefix(b, lhs, rhs) {
                    if b2 != *b {
                        match self.check_nominal_eq_rec(a, &b2, depth + 1, visited, given_pairs, quant_rules) {
                            res @ (CoerceResult::Solved | CoerceResult::Defer) => return res,
                            CoerceResult::Fail(_) => {}
                        }
                    }
                }
            }
        }
        // One-sided transitivity across quantified nominal equality rules.
        if depth < 8 {
            for rule in quant_rules {
                if !rule.is_nominal {
                    continue;
                }
                for (rlhs, rrhs) in [(&rule.lhs, &rule.rhs), (&rule.rhs, &rule.lhs)] {
                    if matches!(rlhs.strip_kind_sig(), Ty::Gen(_)) {
                        continue;
                    }
                    if let Some((a2, inst)) =
                        self.rewrite_quant_app_prefix(a, rlhs, rrhs, rule.nvars, &rule.ctx)
                    {
                        if a2 != *a {
                            match self.check_quant_rule_ctx(
                                &rule.ctx,
                                &inst,
                                depth,
                                0,
                                &mut Vec::new(),
                                given_pairs,
                                quant_rules,
                                false,
                            ) {
                                CoerceResult::Solved => {
                                    match self.check_nominal_eq_rec(&a2, b, depth + 1, visited, given_pairs, quant_rules) {
                                        res @ (CoerceResult::Solved | CoerceResult::Defer) => return res,
                                        CoerceResult::Fail(_) => {}
                                    }
                                }
                                CoerceResult::Defer => quant_deferred = true,
                                CoerceResult::Fail(_) => {}
                            }
                        }
                    }
                    if let Some((b2, inst)) =
                        self.rewrite_quant_app_prefix(b, rlhs, rrhs, rule.nvars, &rule.ctx)
                    {
                        if b2 != *b {
                            match self.check_quant_rule_ctx(
                                &rule.ctx,
                                &inst,
                                depth,
                                0,
                                &mut Vec::new(),
                                given_pairs,
                                quant_rules,
                                false,
                            ) {
                                CoerceResult::Solved => {
                                    match self.check_nominal_eq_rec(a, &b2, depth + 1, visited, given_pairs, quant_rules) {
                                        res @ (CoerceResult::Solved | CoerceResult::Defer) => return res,
                                        CoerceResult::Fail(_) => {}
                                    }
                                }
                                CoerceResult::Defer => quant_deferred = true,
                                CoerceResult::Fail(_) => {}
                            }
                        }
                    }
                }
            }
        }
        if stuck_fam(ha) || stuck_fam(hb) || quant_deferred {
            return CoerceResult::Defer;
        }
        self.coerce_fail(a, b)
    }

    /// Checks representational equality (`Coercible a b`) honouring role annotations,
    /// inferred datatype roles, newtype unwrapping, and given `Coercible`/equality constraints
    /// (including quantified constraints and superclasses of given class constraints).
    pub(super) fn has_open_coercible_given(&self) -> bool {
        self.collect_given_coercible_pairs(true).1 || self.collect_given_quant_coercible_rules().1
    }

    pub(super) fn check_coercible(&self, a: &Ty, b: &Ty) -> CoerceResult {
        let (given_pairs, has_open_given) = self.collect_given_coercible_pairs(true);
        let (quant_rules, has_open_quant) = self.collect_given_quant_coercible_rules();
        self.check_coercible_rec(
            a,
            b,
            0,
            0,
            &mut Vec::new(),
            &given_pairs,
            &quant_rules,
            has_open_given || has_open_quant,
        )
    }

    #[allow(clippy::too_many_arguments)]
    fn check_quant_rule_ctx(
        &self,
        ctx: &[Pred],
        inst: &[Ty],
        depth: usize,
        tycon_depth: usize,
        visited: &mut Vec<(Ty, Ty, usize)>,
        given_pairs: &[(Ty, Ty, bool)],
        quant_rules: &[QuantCoercibleRule],
        has_open_given: bool,
    ) -> CoerceResult {
        let mut work: Vec<Pred> = ctx
            .iter()
            .map(|p| self.metas_zonk_pred(&super::types::subst_gen_pred(p, inst)))
            .collect();
        let mut deferred = false;
        let mut steps = 0usize;
        while let Some(q) = work.pop() {
            steps += 1;
            if steps > 32 {
                return CoerceResult::Fail(String::new());
            }
            let q = self.metas_zonk_pred(&q);
            if let Some(parts) = constraint_tuple_parts(&q) {
                work.extend(parts);
                continue;
            }
            if q.class == "GHC.Types.Coercible" && q.args.len() == 2 {
                match self.check_coercible_rec(
                    &q.args[0],
                    &q.args[1],
                    depth + 1,
                    tycon_depth,
                    visited,
                    given_pairs,
                    quant_rules,
                    has_open_given,
                ) {
                    CoerceResult::Solved => continue,
                    CoerceResult::Defer => {
                        deferred = true;
                        continue;
                    }
                    fail @ CoerceResult::Fail(_) => return fail,
                }
            }
            if is_eq_class(&q.class) && q.args.len() == 2 {
                match self.check_nominal_eq_rec(
                    &q.args[0],
                    &q.args[1],
                    depth + 1,
                    &mut Vec::new(),
                    given_pairs,
                    quant_rules,
                ) {
                    CoerceResult::Solved => continue,
                    CoerceResult::Defer => {
                        deferred = true;
                        continue;
                    }
                    fail @ CoerceResult::Fail(_) => return fail,
                }
            }
            if self.find_given(&q).is_some() {
                continue;
            }
            if let Some((_, sub_ctx)) = self.find_instance(&q) {
                work.extend(sub_ctx);
                continue;
            }
            if self.pred_has_metas(&q) {
                deferred = true;
                continue;
            }
            return CoerceResult::Fail(String::new());
        }
        if deferred {
            CoerceResult::Defer
        } else {
            CoerceResult::Solved
        }
    }

    /// Whether pattern `pat` (using `Ty::Gen` variables) could match `t` once unsolved
    /// metavariables inside `t` are instantiated.
    fn could_match_pat(&self, pat: &Ty, t: &Ty) -> bool {
        let pruned = self.metas.prune(t);
        let t = pruned.strip_kind_sig();
        if matches!(t, Ty::Meta(_)) {
            return true;
        }
        let pat = pat.strip_kind_sig();
        match (pat, t) {
            (Ty::Gen(_), _) => true,
            (Ty::Con(a), Ty::Con(b)) => a == b,
            (Ty::App(f1, a1), Ty::App(f2, a2)) => {
                self.could_match_pat(f1, f2) && self.could_match_pat(a1, a2)
            }
            (Ty::Skol(..) | Ty::Bound(_), _) => pat == t,
            _ => false,
        }
    }

    /// Matches `rlhs` against `t` or a function-spine prefix of `t` (e.g. `f a` inside `f Int Age`).
    /// When the match binds every quantified variable referenced by `rrhs` or `ctx`, returns
    /// `(rewritten_t, inst)`.
    fn rewrite_quant_app_prefix(
        &self,
        t: &Ty,
        rlhs: &Ty,
        rrhs: &Ty,
        nvars: usize,
        ctx: &[Pred],
    ) -> Option<(Ty, Vec<Ty>)> {
        let mut sub: Vec<Option<Ty>> = vec![None; nvars];
        if self.match_ty(rlhs, t, &mut sub) {
            let missing = (0..nvars).any(|i| {
                sub[i].is_none()
                    && (ty_mentions_gen(rrhs, i as u32)
                        || ctx.iter().any(|p| p.args.iter().any(|arg| ty_mentions_gen(arg, i as u32))))
            });
            if !missing {
                let inst: Vec<Ty> = sub
                    .into_iter()
                    .map(|s| s.unwrap_or_else(|| Ty::con("Builtin.()")))
                    .collect();
                let replaced = strip_kind_sigs(&self.normalize(&subst_gen(rrhs, &inst)));
                return Some((replaced, inst));
            }
        }
        if let Ty::App(f, x) = t {
            if let Some((f2, inst)) = self.rewrite_quant_app_prefix(f, rlhs, rrhs, nvars, ctx) {
                return Some((Ty::app(f2, (**x).clone()), inst));
            }
        }
        None
    }

    #[allow(clippy::too_many_arguments)]
    fn check_coercible_rec(
        &self,
        a: &Ty,
        b: &Ty,
        depth: usize,
        tycon_depth: usize,
        visited: &mut Vec<(Ty, Ty, usize)>,
        given_pairs: &[(Ty, Ty, bool)],
        quant_rules: &[QuantCoercibleRule],
        has_open_given: bool,
    ) -> CoerceResult {
        let a = strip_kind_sigs(&self.normalize(a));
        let b = strip_kind_sigs(&self.normalize(b));
        if a == b {
            return CoerceResult::Solved;
        }
        if depth > 24 {
            return CoerceResult::Defer;
        }
        if let Some(&(_, _, prev_tc_depth)) = visited
            .iter()
            .find(|(va, vb, _)| (*va == a && *vb == b) || (*va == b && *vb == a))
        {
            return if tycon_depth > prev_tc_depth {
                CoerceResult::Solved
            } else {
                self.coerce_fail(&a, &b)
            };
        }
        // Direct symmetric match against given `Coercible` or nominal equality constraints
        // (including superclasses of given classes such as `LiftedCoercible`).
        for (ga, gb, _) in given_pairs {
            if (*ga == a && *gb == b) || (*ga == b && *gb == a) {
                return CoerceResult::Solved;
            }
        }
        if matches!(a, Ty::Meta(_)) || matches!(b, Ty::Meta(_)) {
            return CoerceResult::Defer;
        }
        visited.push((a.clone(), b.clone(), tycon_depth));
        let res = self.check_coercible_step(&a, &b, depth, tycon_depth, visited, given_pairs, quant_rules, has_open_given);
        visited.pop();
        res
    }

    #[allow(clippy::too_many_arguments)]
    fn check_coercible_step(
        &self,
        a: &Ty,
        b: &Ty,
        depth: usize,
        tycon_depth: usize,
        visited: &mut Vec<(Ty, Ty, usize)>,
        given_pairs: &[(Ty, Ty, bool)],
        quant_rules: &[QuantCoercibleRule],
        has_open_given: bool,
    ) -> CoerceResult {
        let (ha, args_a) = a.split_apps();
        let (hb, args_b) = b.split_apps();
        if matches!(ha, Ty::Meta(_)) || matches!(hb, Ty::Meta(_)) {
            return CoerceResult::Defer;
        }
        // Try unwrapping newtypes on either side.
        if let Some(ua) = self.newtype_unwrap_general(a) {
            match self.check_coercible_rec(&ua, b, depth + 1, tycon_depth, visited, given_pairs, quant_rules, has_open_given) {
                res @ (CoerceResult::Solved | CoerceResult::Defer) => return res,
                CoerceResult::Fail(_) => {}
            }
        }
        if let Some(ub) = self.newtype_unwrap_general(b) {
            match self.check_coercible_rec(a, &ub, depth + 1, tycon_depth, visited, given_pairs, quant_rules, has_open_given) {
                res @ (CoerceResult::Solved | CoerceResult::Defer) => return res,
                CoerceResult::Fail(_) => {}
            }
        }
        // Same-head decomposition according to parameter roles (skip stuck non-data families).
        let stuck_fam = |h: &Ty| matches!(h, Ty::Con(c) if self.env.families.get(c).is_some_and(|f| !f.data));
        if !stuck_fam(ha) && !stuck_fam(hb) {
            if ha == hb && args_a.len() == args_b.len() && !args_a.is_empty() {
                match ha {
                    Ty::Con(name) => {
                        let mut deferred = false;
                        let mut ok = true;
                        for (i, (xa, xb)) in args_a.iter().zip(args_b.iter()).enumerate() {
                            let role = self.tycon_param_role(name, i, &mut HashSet::new());
                            let sub = match role {
                                Role::Phantom => CoerceResult::Solved,
                                Role::Nominal => self.check_nominal_eq_rec(xa, xb, 0, &mut Vec::new(), given_pairs, quant_rules),
                                Role::Representational | Role::Infer => {
                                    self.check_coercible_rec(xa, xb, depth + 1, tycon_depth + 1, visited, given_pairs, quant_rules, has_open_given)
                                }
                            };
                            match sub {
                                CoerceResult::Solved => {}
                                CoerceResult::Defer => deferred = true,
                                CoerceResult::Fail(_) => {
                                    ok = false;
                                    break;
                                }
                            }
                        }
                        if ok {
                            return if deferred { CoerceResult::Defer } else { CoerceResult::Solved };
                        }
                    }
                    Ty::Skol(..) | Ty::Bound(_) => {
                        let mut deferred = false;
                        let mut ok = true;
                        for (xa, xb) in args_a.iter().zip(args_b.iter()) {
                            match self.check_nominal_eq_rec(xa, xb, 0, &mut Vec::new(), given_pairs, quant_rules) {
                                CoerceResult::Solved => {}
                                CoerceResult::Defer => deferred = true,
                                CoerceResult::Fail(_) => {
                                    ok = false;
                                    break;
                                }
                            }
                        }
                        if ok {
                            return if deferred { CoerceResult::Defer } else { CoerceResult::Solved };
                        }
                    }
                    _ => {}
                }
            } else if let (Ty::Forall(i1, p1, b1), Ty::Forall(i2, p2, b2)) = (a, b) {
                if i1.len() == i2.len() && p1.len() == p2.len() {
                    let canon: Vec<Ty> = (0..i1.len() as u32)
                        .map(|k| Ty::Bound(1_000_000 + (depth as u32) * 64 + k))
                        .collect();
                    let mut deferred = false;
                    let mut ok = true;
                    for (q1, q2) in p1.iter().zip(p2.iter()) {
                        let q1 = subst_bound_pred(q1, i1, &canon);
                        let q2 = subst_bound_pred(q2, i2, &canon);
                        if q1.class != q2.class || q1.args.len() != q2.args.len() {
                            ok = false;
                            break;
                        }
                        for (x1, x2) in q1.args.iter().zip(q2.args.iter()) {
                            match self.check_nominal_eq_rec(x1, x2, 0, &mut Vec::new(), given_pairs, quant_rules) {
                                CoerceResult::Solved => {}
                                CoerceResult::Defer => deferred = true,
                                CoerceResult::Fail(_) => {
                                    ok = false;
                                    break;
                                }
                            }
                        }
                        if !ok {
                            break;
                        }
                    }
                    if ok {
                        let nb1 = subst_bound(b1, i1, &canon);
                        let nb2 = subst_bound(b2, i2, &canon);
                        let body_res = if p1.is_empty() {
                            self.check_coercible_rec(&nb1, &nb2, depth + 1, tycon_depth + 1, visited, given_pairs, quant_rules, has_open_given)
                        } else {
                            let mut local_pairs = given_pairs.to_vec();
                            let mut local_rules = quant_rules.to_vec();
                            let mut local_open = has_open_given;
                            for q1 in p1 {
                                let q1 = subst_bound_pred(q1, i1, &canon);
                                self.extend_local_coercible_givens(&q1, &mut local_pairs, &mut local_rules, &mut local_open);
                            }
                            self.check_coercible_rec(&nb1, &nb2, depth + 1, tycon_depth + 1, visited, &local_pairs, &local_rules, local_open)
                        };
                        match body_res {
                            CoerceResult::Solved => {
                                return if deferred { CoerceResult::Defer } else { CoerceResult::Solved };
                            }
                            CoerceResult::Defer => return CoerceResult::Defer,
                            CoerceResult::Fail(_) => {}
                        }
                    }
                }
            } else if let (Ty::ForallVis(i1, b1), Ty::ForallVis(i2, b2)) = (a, b) {
                let canon = [Ty::Bound(1_000_000 + (depth as u32) * 64)];
                let nb1 = subst_bound(b1, &[*i1], &canon);
                let nb2 = subst_bound(b2, &[*i2], &canon);
                match self.check_coercible_rec(&nb1, &nb2, depth + 1, tycon_depth + 1, visited, given_pairs, quant_rules, has_open_given) {
                    CoerceResult::Solved => return CoerceResult::Solved,
                    CoerceResult::Defer => return CoerceResult::Defer,
                    CoerceResult::Fail(_) => {}
                }
            } else if let (Ty::Qual(p1, b1), Ty::Qual(p2, b2)) = (a, b) {
                if p1.len() == p2.len() {
                    let mut deferred = false;
                    let mut ok = true;
                    for (q1, q2) in p1.iter().zip(p2.iter()) {
                        if q1.class != q2.class || q1.args.len() != q2.args.len() {
                            ok = false;
                            break;
                        }
                        for (x1, x2) in q1.args.iter().zip(q2.args.iter()) {
                            match self.check_nominal_eq_rec(x1, x2, 0, &mut Vec::new(), given_pairs, quant_rules) {
                                CoerceResult::Solved => {}
                                CoerceResult::Defer => deferred = true,
                                CoerceResult::Fail(_) => {
                                    ok = false;
                                    break;
                                }
                            }
                        }
                        if !ok {
                            break;
                        }
                    }
                    if ok {
                        let body_res = if p1.is_empty() {
                            self.check_coercible_rec(b1, b2, depth + 1, tycon_depth + 1, visited, given_pairs, quant_rules, has_open_given)
                        } else {
                            let mut local_pairs = given_pairs.to_vec();
                            let mut local_rules = quant_rules.to_vec();
                            let mut local_open = has_open_given;
                            for q1 in p1 {
                                self.extend_local_coercible_givens(q1, &mut local_pairs, &mut local_rules, &mut local_open);
                            }
                            self.check_coercible_rec(b1, b2, depth + 1, tycon_depth + 1, visited, &local_pairs, &local_rules, local_open)
                        };
                        match body_res {
                            CoerceResult::Solved => {
                                return if deferred { CoerceResult::Defer } else { CoerceResult::Solved };
                            }
                            CoerceResult::Defer => return CoerceResult::Defer,
                            CoerceResult::Fail(_) => {}
                        }
                    }
                }
            }
        }
        // Application congruence (`AppCo`): `Coercible (fa xa) (fb xb)` holds whenever
        // `Coercible fa fb` and nominal equality `xa ~ xb`. Because `fa`/`fb`'s parameter
        // role is unknown (e.g. higher-kinded type variables `f :: k -> *`, `g :: k -> *`,
        // or saturated higher-kinded type families like `Rep a`), the argument must be
        // nominally equal rather than merely `Coercible`.
        if let (Ty::App(fa, xa), Ty::App(fb, xb)) = (a, b) {
            let arg_res = self.check_nominal_eq_rec(xa, xb, 0, &mut Vec::new(), given_pairs, quant_rules);
            if !matches!(arg_res, CoerceResult::Fail(_)) {
                let fn_res = self.check_coercible_rec(fa, fb, depth + 1, tycon_depth, visited, given_pairs, quant_rules, has_open_given);
                match (fn_res, arg_res) {
                    (CoerceResult::Solved, CoerceResult::Solved) => return CoerceResult::Solved,
                    (CoerceResult::Solved | CoerceResult::Defer, CoerceResult::Solved | CoerceResult::Defer) => {
                        return CoerceResult::Defer;
                    }
                    _ => {}
                }
            }
        }
        // Quantified `Coercible` / equality rules (e.g. `MonadGet m`'s superclass
        // `forall a b. Coercible a b => Coercible (m a) (m b)`).
        let mut quant_deferred = false;
        for rule in quant_rules {
            for (rlhs, rrhs) in [(&rule.lhs, &rule.rhs), (&rule.rhs, &rule.lhs)] {
                let mut sub: Vec<Option<Ty>> = vec![None; rule.nvars];
                if self.match_ty(rlhs, a, &mut sub) && self.match_ty(rrhs, b, &mut sub) {
                    let unbound_in_ctx = (0..rule.nvars).any(|i| {
                        sub[i].is_none()
                            && rule
                                .ctx
                                .iter()
                                .any(|p| p.args.iter().any(|arg| ty_mentions_gen(arg, i as u32)))
                    });
                    if unbound_in_ctx {
                        continue;
                    }
                    let inst: Vec<Ty> = sub
                        .into_iter()
                        .map(|s| s.unwrap_or_else(|| Ty::con("Builtin.()")))
                        .collect();
                    match self.check_quant_rule_ctx(
                        &rule.ctx,
                        &inst,
                        depth,
                        tycon_depth,
                        visited,
                        given_pairs,
                        quant_rules,
                        has_open_given,
                    ) {
                        CoerceResult::Solved => return CoerceResult::Solved,
                        CoerceResult::Defer => quant_deferred = true,
                        CoerceResult::Fail(_) => {}
                    }
                } else if (self.has_metas(a) || self.has_metas(b))
                    && self.could_match_pat(rlhs, a)
                    && self.could_match_pat(rrhs, b)
                {
                    quant_deferred = true;
                }
            }
        }
        // Transitivity across given `Coercible` and nominal equality (`~` / `~~`) constraints,
        // including rewriting an application head spine prefix (`Coercible f Id => f Int ~R Int`,
        // `Coercible f Maybe => f Age ~R Maybe Int`).
        for (ga, gb, _) in given_pairs {
            if ga == gb {
                continue;
            }
            for (lhs, rhs) in [(ga, gb), (gb, ga)] {
                if let Some(a2) = rewrite_app_prefix(a, lhs, rhs) {
                    if a2 != *a {
                        match self.check_coercible_rec(&a2, b, depth + 1, tycon_depth, visited, given_pairs, quant_rules, has_open_given) {
                            res @ (CoerceResult::Solved | CoerceResult::Defer) => return res,
                            CoerceResult::Fail(_) => {}
                        }
                    }
                }
                if let Some(b2) = rewrite_app_prefix(b, lhs, rhs) {
                    if b2 != *b {
                        match self.check_coercible_rec(a, &b2, depth + 1, tycon_depth, visited, given_pairs, quant_rules, has_open_given) {
                            res @ (CoerceResult::Solved | CoerceResult::Defer) => return res,
                            CoerceResult::Fail(_) => {}
                        }
                    }
                }
            }
        }
        // One-sided transitivity across quantified `Coercible`/equality rules (e.g. chaining
        // `forall a. Coercible (f a) (g a)` with `forall a. Coercible (g a) (h a)`).
        if depth < 8 {
            for rule in quant_rules {
                for (rlhs, rrhs) in [(&rule.lhs, &rule.rhs), (&rule.rhs, &rule.lhs)] {
                    if matches!(rlhs.strip_kind_sig(), Ty::Gen(_)) {
                        continue;
                    }
                    if let Some((a2, inst)) =
                        self.rewrite_quant_app_prefix(a, rlhs, rrhs, rule.nvars, &rule.ctx)
                    {
                        if a2 != *a {
                            match self.check_quant_rule_ctx(
                                &rule.ctx,
                                &inst,
                                depth,
                                tycon_depth,
                                visited,
                                given_pairs,
                                quant_rules,
                                has_open_given,
                            ) {
                                CoerceResult::Solved => {
                                    match self.check_coercible_rec(
                                        &a2,
                                        b,
                                        depth + 1,
                                        tycon_depth,
                                        visited,
                                        given_pairs,
                                        quant_rules,
                                        has_open_given,
                                    ) {
                                        res @ (CoerceResult::Solved | CoerceResult::Defer) => return res,
                                        CoerceResult::Fail(_) => {}
                                    }
                                }
                                CoerceResult::Defer => quant_deferred = true,
                                CoerceResult::Fail(_) => {}
                            }
                        }
                    }
                    if let Some((b2, inst)) =
                        self.rewrite_quant_app_prefix(b, rlhs, rrhs, rule.nvars, &rule.ctx)
                    {
                        if b2 != *b {
                            match self.check_quant_rule_ctx(
                                &rule.ctx,
                                &inst,
                                depth,
                                tycon_depth,
                                visited,
                                given_pairs,
                                quant_rules,
                                has_open_given,
                            ) {
                                CoerceResult::Solved => {
                                    match self.check_coercible_rec(
                                        a,
                                        &b2,
                                        depth + 1,
                                        tycon_depth,
                                        visited,
                                        given_pairs,
                                        quant_rules,
                                        has_open_given,
                                    ) {
                                        res @ (CoerceResult::Solved | CoerceResult::Defer) => return res,
                                        CoerceResult::Fail(_) => {}
                                    }
                                }
                                CoerceResult::Defer => quant_deferred = true,
                                CoerceResult::Fail(_) => {}
                            }
                        }
                    }
                }
            }
        }
        if stuck_fam(ha) || stuck_fam(hb) || has_open_given || quant_deferred {
            return CoerceResult::Defer;
        }
        self.coerce_fail(a, b)
    }

    pub(super) fn occurs_meta(&self, m: u32, t: &Ty) -> bool {
        match self.metas.prune(t) {
            Ty::Meta(x) => x == m,
            Ty::App(f, x) => self.occurs_meta(m, &f) || self.occurs_meta(m, &x),
            Ty::Qual(preds, body) | Ty::Forall(_, preds, body) =>
                self.occurs_meta(m, &body) || preds.iter().flat_map(|p| &p.args).any(|arg| self.occurs_meta(m, arg)),
            Ty::ForallVis(_, body) => self.occurs_meta(m, &body),
            _ => false,
        }
    }

    /// Evidence bindings produced at top level are kept as global bindings.
    /// The evidence of a module's top-level constraints, as top-level bindings named after the
    /// module (not by this compilation's counter, which a cached module's names would clash with);
    /// the module's bindings are renamed to match.
    pub fn top_binds_from_evidence(&mut self, binds: Vec<(String, Core)>) {
        if binds.is_empty() {
            return;
        }
        let map: std::collections::HashMap<String, String> =
            binds.iter().map(|(n, _)| (n.clone(), format!("{}.ev%{n}", self.module))).collect();
        for b in self.out.iter_mut() {
            crate::core::rename_vars(&mut b.body, &map);
        }
        for (name, mut body) in binds {
            crate::core::rename_vars(&mut body, &map);
            self.out.push(crate::core::TopBind { name: map[&name].clone(), body });
        }
    }

    /// Reports the first unresolved constraint as an ambiguity error.
    pub fn ambiguity_error<T>(&self, w: &Wanted) -> TR<T> {
        let p = self.metas_zonk_pred(&w.pred);
        let mut metas = Vec::new();
        for a in &p.args {
            self.metas.free_metas(a, &mut metas);
        }
        let arising = w.origin.describe();
        let (pred_str, vars) = super::types::show_pred_and_metas(&self.metas, &p, &metas);
        let msg = match vars.as_slice() {
            [] => match self.find_instance_checked(&p) {
                InstLookup::Overlapping(heads) => {
                    let matching = heads.iter().map(|h| format!("  instance {h}")).collect::<Vec<_>>().join("\n");
                    format!("Overlapping instances for ‘{pred_str}’ {arising}\nMatching instances:\n{matching}")
                }
                _ => format!("No instance for ‘{pred_str}’ {arising}"),
            },
            [tv] => format!(
                "Ambiguous type variable ‘{tv}’ {arising}\n  prevents the constraint ‘({pred_str})’ from being solved."
            ),
            _ => {
                let tvs: Vec<String> = vars.iter().map(|v| format!("‘{v}’")).collect();
                format!(
                    "Ambiguous type variables {} {arising}\n  prevents the constraint ‘({pred_str})’ from being solved.",
                    tvs.join(", ")
                )
            }
        };
        Err(super::TcError { loc: w.loc, msg })
    }

    /// A given with no Core evidence available yet, used for skolemised signatures.
    pub fn given(&mut self, pred: Pred, ev: Core) {
        self.add_given(Given { pred, ev });
    }
}

/// Outcome of looking up an instance for a wanted predicate.
pub(super) enum InstLookup {
    NotFound,
    Found {
        dict: String,
        ctx: Vec<Pred>,
        unsafe_overlap_with: Option<String>,
    },
    Overlapping(Vec<String>),
}

/// The placeholder for a quantified given's evidence applied to its context, inside the superclass
/// selections built by `find_quantified_given`.
const QUANTIFIED_BASE: &str = "%qbase";

/// The selections over the placeholder, with the given's evidence recorded beside them.
fn core_with_base(sel: Core, given: Core) -> Core {
    Core::Let(vec![(QUANTIFIED_BASE.into(), given)], Box::new(sel))
}

/// Applies the given's evidence (recorded by `core_with_base`) to the context dictionaries.
fn core_apply_base(core: Core, ctx_evs: &[String]) -> Core {
    match core {
        Core::Let(mut bs, body) if bs.len() == 1 && bs[0].0 == QUANTIFIED_BASE => {
            let (name, given) = bs.remove(0);
            let applied = ctx_evs.iter().fold(given, |f, e| Core::App(Box::new(f), Box::new(Core::Var(e.clone()))));
            Core::Let(vec![(name, applied)], body)
        }
        other => other,
    }
}

/// The parts of a constraint that is a tuple of constraints (`%constraint ((Show a, Eq a))`,
/// direct `(Show a, Eq a)`, or `()`), each as a predicate.
fn constraint_tuple_parts(p: &Pred) -> Option<Vec<Pred>> {
    let (c, args): (&str, Vec<&Ty>) = if p.class == super::convert::CONSTRAINT_VAR && p.args.len() == 1 {
        let (head, args) = p.args[0].split_apps();
        let Ty::Con(c) = head else { return None };
        (c.as_str(), args)
    } else {
        (p.class.as_str(), p.args.iter().collect())
    };
    let n = if c == "Builtin.()" { 0 } else { super::types::tuple_arity(c)? };
    if n != args.len() {
        return None;
    }
    Some(
        args.into_iter()
            .map(|a| match a.split_apps() {
                (Ty::Con(cls), cargs) if super::types::tuple_arity(cls).is_none() && cls != "Builtin.()" => {
                    Pred { class: cls.clone(), args: cargs.into_iter().cloned().collect() }
                }
                _ => Pred { class: super::convert::CONSTRAINT_VAR.into(), args: vec![a.clone()] },
            })
            .collect(),
    )
}

impl Checker {
    /// A type with each application a rigid variable equals (see `skol_apps`) replaced by it.
    pub(super) fn contract_skol_apps(&self, t: &Ty) -> Ty {
        // Substitution is constant during this walk. Resolve each pattern once,
        // rather than again at every node (and retain the map's matching order).
        let apps: Vec<_> = self.skol_apps.iter().map(|(id, (name, app))| (*id, name, self.metas.zonk(app))).collect();
        fn walk(t: &Ty, apps: &[(u32, &String, Ty)]) -> Ty {
            // Innermost first: `Body (Body b GhcPs) GhcPs` becomes `b`.
            let t = match t {
                Ty::App(f, x) => Ty::app(walk(f, apps), walk(x, apps)),
                other => other.clone(),
            };
            for (id, name, app) in apps {
                if *app == t {
                    return Ty::Skol(*id, (*name).clone());
                }
            }
            t
        }
        if apps.is_empty() {
            t.clone()
        } else {
            walk(t, &apps)
        }
    }
}

fn pred_has_skolems(m: &super::types::Metas, p: &Pred) -> bool {
    fn ty_has_skolems(m: &super::types::Metas, t: &Ty) -> bool {
        match m.prune(t) {
            Ty::Skol(..) => true,
            Ty::App(f, a) => ty_has_skolems(m, &f) || ty_has_skolems(m, &a),
            Ty::Qual(ps, b) | Ty::Forall(_, ps, b) => {
                ty_has_skolems(m, &b) || ps.iter().any(|p| pred_has_skolems(m, p))
            }
            Ty::ForallVis(_, b) => ty_has_skolems(m, &b),
            _ => false,
        }
    }
    p.args.iter().any(|a| ty_has_skolems(m, a))
}

fn skol_occurs(id: u32, t: &Ty) -> bool {
    match t {
        Ty::Skol(j, _) => *j == id,
        Ty::App(f, x) => skol_occurs(id, f) || skol_occurs(id, x),
        Ty::Qual(preds, body) | Ty::Forall(_, preds, body) =>
            skol_occurs(id, body) || preds.iter().flat_map(|p| &p.args).any(|arg| skol_occurs(id, arg)),
        Ty::ForallVis(_, body) => skol_occurs(id, body),
        _ => false,
    }
}

fn ty_contains(haystack: &Ty, needle: &Ty) -> bool {
    if haystack == needle {
        return true;
    }
    match haystack {
        Ty::App(f, a) => ty_contains(f, needle) || ty_contains(a, needle),
        Ty::Forall(_, preds, body) | Ty::Qual(preds, body) => {
            ty_contains(body, needle)
                || preds.iter().flat_map(|p| &p.args).any(|arg| ty_contains(arg, needle))
        }
        Ty::ForallVis(_, body) => ty_contains(body, needle),
        _ => false,
    }
}

fn ty_replace(t: &Ty, from: &Ty, to: &Ty) -> Ty {
    if t == from {
        return to.clone();
    }
    match t {
        Ty::App(f, a) => {
            let f2 = ty_replace(f, from, to);
            let a2 = ty_replace(a, from, to);
            if f2 == **f && a2 == **a {
                t.clone()
            } else {
                Ty::App(std::rc::Rc::new(f2), std::rc::Rc::new(a2))
            }
        }
        Ty::Qual(preds, body) => {
            let preds2: Vec<Pred> = preds
                .iter()
                .map(|p| Pred {
                    class: p.class.clone(),
                    args: p.args.iter().map(|a| ty_replace(a, from, to)).collect(),
                })
                .collect();
            let body2 = ty_replace(body, from, to);
            Ty::Qual(preds2, std::rc::Rc::new(body2))
        }
        Ty::Forall(ids, preds, body) => {
            let preds2: Vec<Pred> = preds
                .iter()
                .map(|p| Pred {
                    class: p.class.clone(),
                    args: p.args.iter().map(|a| ty_replace(a, from, to)).collect(),
                })
                .collect();
            let body2 = ty_replace(body, from, to);
            Ty::Forall(ids.clone(), preds2, std::rc::Rc::new(body2))
        }
        Ty::ForallVis(id, body) => Ty::ForallVis(*id, std::rc::Rc::new(ty_replace(body, from, to))),
        _ => t.clone(),
    }
}

pub(super) enum CoerceResult {
    Solved,
    Defer,
    Fail(String),
}

#[derive(Clone, PartialEq)]
struct QuantCoercibleRule {
    nvars: usize,
    lhs: Ty,
    rhs: Ty,
    ctx: Vec<Pred>,
    is_nominal: bool,
}

fn strip_kind_sigs(t: &Ty) -> Ty {
    let t = t.strip_kind_sig();
    if let Some((Some(m), a, b)) = t.as_fun_mult_opt() {
        if m.is_mult_many() {
            return Ty::fun(strip_kind_sigs(a), strip_kind_sigs(b));
        }
    }
    match t {
        Ty::App(f, x) => Ty::app(strip_kind_sigs(f), strip_kind_sigs(x)),
        Ty::Qual(ps, b) => Ty::Qual(
            ps.iter()
                .map(|p| Pred {
                    class: p.class.clone(),
                    args: p.args.iter().map(strip_kind_sigs).collect(),
                })
                .collect(),
            Rc::new(strip_kind_sigs(b)),
        ),
        Ty::Forall(ids, ps, b) => Ty::Forall(
            ids.clone(),
            ps.iter()
                .map(|p| Pred {
                    class: p.class.clone(),
                    args: p.args.iter().map(strip_kind_sigs).collect(),
                })
                .collect(),
            Rc::new(strip_kind_sigs(b)),
        ),
        Ty::ForallVis(id, b) => Ty::ForallVis(*id, Rc::new(strip_kind_sigs(b))),
        _ => t.clone(),
    }
}

/// Rewrites `t` if `lhs` equals `t` or a function-spine prefix of `t` (e.g. `f` inside `f x y`),
/// leaving all argument positions untouched (reflexive nominal equality on arguments).
fn rewrite_app_prefix(t: &Ty, lhs: &Ty, rhs: &Ty) -> Option<Ty> {
    if t == lhs {
        return Some(rhs.clone());
    }
    if let Ty::App(f, x) = t {
        if let Some(f2) = rewrite_app_prefix(f, lhs, rhs) {
            return Some(Ty::app(f2, (**x).clone()));
        }
    }
    None
}

fn ty_mentions_gen(t: &Ty, target: u32) -> bool {
    match t.strip_kind_sig() {
        Ty::Gen(g) => *g == target,
        Ty::App(f, x) => ty_mentions_gen(f, target) || ty_mentions_gen(x, target),
        Ty::Qual(ps, b) | Ty::Forall(_, ps, b) => {
            ty_mentions_gen(b, target) || ps.iter().any(|p| p.args.iter().any(|a| ty_mentions_gen(a, target)))
        }
        Ty::ForallVis(_, b) => ty_mentions_gen(b, target),
        _ => false,
    }
}

fn role_lub(a: Role, b: Role) -> Role {
    match (a, b) {
        (Role::Nominal, _) | (_, Role::Nominal) => Role::Nominal,
        (Role::Representational, _) | (_, Role::Representational) => Role::Representational,
        _ => Role::Phantom,
    }
}

fn role_compose(outer: Role, inner: Role) -> Role {
    match outer {
        Role::Phantom => Role::Phantom,
        Role::Nominal => Role::Nominal,
        Role::Representational | Role::Infer => inner,
    }
}

enum TypeRep {
    /// Concrete `RuntimeRep` (e.g. `"BoxedRep Lifted"`, `"BoxedRep Unlifted"`, `"IntRep"`).
    Concrete(String),
    /// Known to be representation-polymorphic (`a :: TYPE r`, `a :: k`) or a non-`TYPE` kind
    /// (`Symbol`, `Nat`, `Char`, `Constraint`, arrow kind, promoted data constructor): cannot
    /// match any concrete `TYPE <rep>` instance head.
    Incompatible,
    /// Open / unknown (unsolved `Ty::Meta`, poly-kinded stuck type family, `Ty::Gen`, ...).
    Unknown,
}

fn kind_is_open(k: &super::kinds::Kind) -> bool {
    use super::kinds::Kind;
    match k {
        Kind::Gen(_) | Kind::Meta(_) | Kind::Bound(_) => true,
        Kind::App(f, a) | Kind::Arr(f, a) => kind_is_open(f) || kind_is_open(a),
        Kind::Forall(_, body) => kind_is_open(body),
        _ => false,
    }
}

fn split_tag_app(s: &str) -> Option<Vec<&str>> {
    let inner = s.strip_prefix("@(")?.strip_suffix(')')?;
    let mut parts = Vec::new();
    let mut depth = 0usize;
    let mut start = 0usize;
    for (i, ch) in inner.char_indices() {
        match ch {
            '(' => depth += 1,
            ')' => depth = depth.saturating_sub(1),
            ' ' if depth == 0 => {
                if i > start {
                    parts.push(&inner[start..i]);
                }
                start = i + 1;
            }
            _ => {}
        }
    }
    if start < inner.len() {
        parts.push(&inner[start..]);
    }
    (!parts.is_empty()).then_some(parts)
}

/// Extracts the canonical runtime representation name (`"BoxedRep Lifted"`, `"BoxedRep Unlifted"`,
/// `"IntRep"`, ...) from a `skol_kinds` / `kind_name_of` structural kind tag, or `None` if the tag
/// is polymorphic (`"_"`, `"@(GHC.Prim.TYPE _)"`) or not a `TYPE` kind.
fn runtime_rep_of_kind_tag(tag: &str) -> Option<String> {
    match tag {
        "Type"
        | "*"
        | "★"
        | "GHC.Types.Type"
        | "Data.Kind.Type"
        | "GHC.Types.*"
        | "Builtin.Type"
        | "Builtin.*"
        | "GHC.Exts.Type"
        | "GHC.Internal.Types.Type"
        | "GHC.Internal.Types.*" => return Some("BoxedRep Lifted".into()),
        "GHC.Types.UnliftedType" => return Some("BoxedRep Unlifted".into()),
        "GHC.Types.ZeroBitType" => return Some("ZeroBitRep".into()),
        _ => {}
    }
    let parts = split_tag_app(tag)?;
    if parts.len() != 2 || !matches!(parts[0], "GHC.Prim.TYPE" | "GHC.Types.TYPE") {
        return None;
    }
    let rep = parts[1];
    if rep == "_" {
        return None;
    }
    if let Some(rparts) = split_tag_app(rep) {
        if rparts.len() == 2 {
            let head = super::types::unqualify(rparts[0]).trim_start_matches('\'');
            if head == "BoxedRep" {
                let lev = rparts[1];
                if lev == "_" || lev.starts_with("@(") {
                    return None;
                }
                return Some(format!("BoxedRep {}", super::types::unqualify(lev).trim_start_matches('\'')));
            }
            if head == "TupleRep" && rparts[1] == "Builtin.'[]" {
                return Some("ZeroBitRep".into());
            }
        }
        return None;
    }
    let bare = super::types::unqualify(rep).trim_start_matches('\'');
    Some(match bare {
        "LiftedRep" => "BoxedRep Lifted".to_string(),
        "UnliftedRep" => "BoxedRep Unlifted".to_string(),
        "ZeroBitRep" => "ZeroBitRep".to_string(),
        other => other.to_string(),
    })
}

/// Normalizes a `TYPE ('BoxedRep 'Lifted)` / `TYPE LiftedRep` kind tag (or arrow ending in one)
/// to `"Type"` so it matches `InstInfo::var_kinds` entries produced from `Kind::Star`.
fn normalize_lifted_kind_tag(tag: &str) -> String {
    if let Some(tail) = tag.strip_prefix("->:") {
        format!("->:{}", normalize_lifted_kind_tag(tail))
    } else if runtime_rep_of_kind_tag(tag).as_deref() == Some("BoxedRep Lifted") {
        "Type".into()
    } else if let Some(parts) = split_tag_app(tag) {
        let norm: Vec<String> = parts.into_iter().map(normalize_lifted_kind_tag).collect();
        format!("@({})", norm.join(" "))
    } else {
        tag.to_string()
    }
}

/// Runtime representation of wired-in `GHC.Prim.*` primitive type constructors (when saturated).
fn prim_runtime_rep(prim: &str, nargs: usize) -> Option<TypeRep> {
    let (arity, rep) = match prim {
        "Int#" => (0, "IntRep"),
        "Int8#" => (0, "Int8Rep"),
        "Int16#" => (0, "Int16Rep"),
        "Int32#" => (0, "Int32Rep"),
        "Int64#" => (0, "Int64Rep"),
        "Word#" | "Char#" => (0, "WordRep"),
        "Word8#" => (0, "Word8Rep"),
        "Word16#" => (0, "Word16Rep"),
        "Word32#" => (0, "Word32Rep"),
        "Word64#" => (0, "Word64Rep"),
        "Double#" => (0, "DoubleRep"),
        "Float#" => (0, "FloatRep"),
        "Addr#" => (0, "AddrRep"),
        "StablePtr#" => (1, "AddrRep"),
        "ByteArray#" | "ThreadId#" | "Compact#" | "StackSnapshot#" | "BCO" => (0, "BoxedRep Unlifted"),
        "Array#" | "SmallArray#" | "MutableByteArray#" | "Weak#" | "StableName#" | "PromptTag#" => {
            (1, "BoxedRep Unlifted")
        }
        "MutableArray#" | "SmallMutableArray#" | "MutVar#" | "MVar#" | "TVar#" | "IOPort#" => {
            (2, "BoxedRep Unlifted")
        }
        "State#" | "Proxy#" => (1, "ZeroBitRep"),
        _ => return None,
    };
    if nargs == arity {
        Some(TypeRep::Concrete(rep.into()))
    } else {
        Some(TypeRep::Incompatible)
    }
}

#[cfg(test)]
mod application_contraction_tests {
    use super::*;

    #[test]
    fn nested_applications_contract_after_substitution_and_refresh_on_the_next_call() {
        let mut tc = Checker::new();
        let b = tc.metas.fresh_skolem("b");
        let Ty::Skol(id, _) = &b else { unreachable!() };
        let id = *id;
        let phase = tc.meta();
        let body = |x: Ty, p: Ty| Ty::apps(Ty::con("Body"), vec![x, p]);
        tc.skol_apps.insert(id, ("b".into(), body(b.clone(), phase.clone())));
        let nested = body(body(b.clone(), Ty::con("Parsed")), Ty::con("Parsed"));
        assert_eq!(tc.contract_skol_apps(&nested), nested);
        tc.metas.unify(&phase, &Ty::con("Parsed")).unwrap();
        assert_eq!(tc.contract_skol_apps(&nested), b);
        // The pass must compare after contracting children, not just match the root.
        let wrapped = Ty::list(nested);
        assert_eq!(tc.contract_skol_apps(&wrapped), Ty::list(b));
        tc.skol_apps.clear();
        assert_eq!(tc.contract_skol_apps(&wrapped), wrapped);
    }

    #[test]
    fn has_heap_rep_dispatches_any_skolems_primitives_and_unlifted_data_without_overlap() {
        let mut tc = Checker::new();
        // Register GHC.Types.Any as a closed type family (matching GHC.Types).
        tc.env.families.insert(
            "GHC.Types.Any".into(),
            super::super::env::FamilyInfo {
                arity: 0,
                data: false,
                closed: true,
                equations: Vec::new(),
                injective: Vec::new(),
                assoc_params: None,
                assoc_class: None,
            },
        );
        // Register a lifted data type and an unlifted data type.
        tc.kinds.tycons.insert("M.Box".into(), super::super::kinds::Kind::Star);
        tc.kinds.tycons.insert(
            "M.MyUnlifted".into(),
            super::super::kinds::canonical_kind_con("GHC.Types.UnliftedType"),
        );

        let class = "GHC.Exts.Heap.HasHeapRep";
        let reps = [
            ("lifted", "BoxedRep Lifted", Some("Type".to_string())),
            ("unlifted", "BoxedRep Unlifted", None),
            ("int", "IntRep", None),
            ("word", "WordRep", None),
            ("int64", "Int64Rep", None),
            ("word64", "Word64Rep", None),
            ("addr", "AddrRep", None),
            ("float", "FloatRep", None),
            ("double", "DoubleRep", None),
        ];
        for (tag, rep, vk) in reps {
            tc.env.instances.push(InstInfo {
                class: class.into(),
                nvars: 1,
                ctx: Vec::new(),
                head: vec![Ty::Gen(0)],
                dict: format!("GHC.Exts.Heap.$fHasHeapRep_{tag}"),
                kinds: vec![Some(rep.into())],
                var_kinds: vec![vk],
                is_safe_compiled: false,
                overlap: super::super::env::OverlapMode::None,
                is_orphan: false,
            });
        }

        let lookup = |tc: &Checker, ty: Ty| -> Option<String> {
            match tc.find_instance_checked(&Pred { class: class.into(), args: vec![ty] }) {
                InstLookup::Found { dict, .. } => Some(dict),
                _ => None,
            }
        };

        // `Any` (type family in `env.families`) resolves uniquely to the lifted instance.
        assert_eq!(lookup(&tc, Ty::con("GHC.Types.Any")).as_deref(), Some("GHC.Exts.Heap.$fHasHeapRep_lifted"));
        // Concrete lifted and unlifted types resolve uniquely.
        assert_eq!(lookup(&tc, Ty::con("M.Box")).as_deref(), Some("GHC.Exts.Heap.$fHasHeapRep_lifted"));
        assert_eq!(lookup(&tc, Ty::con("M.MyUnlifted")).as_deref(), Some("GHC.Exts.Heap.$fHasHeapRep_unlifted"));
        assert_eq!(lookup(&tc, Ty::con("GHC.Prim.ByteArray#")).as_deref(), Some("GHC.Exts.Heap.$fHasHeapRep_unlifted"));
        assert_eq!(
            lookup(&tc, Ty::app(Ty::con("GHC.Prim.Array#"), Ty::con("M.Box"))).as_deref(),
            Some("GHC.Exts.Heap.$fHasHeapRep_unlifted")
        );
        assert_eq!(lookup(&tc, Ty::con("GHC.Prim.Int#")).as_deref(), Some("GHC.Exts.Heap.$fHasHeapRep_int"));
        assert_eq!(lookup(&tc, Ty::con("GHC.Prim.Word#")).as_deref(), Some("GHC.Exts.Heap.$fHasHeapRep_word"));
        assert_eq!(lookup(&tc, Ty::con("GHC.Prim.Int64#")).as_deref(), Some("GHC.Exts.Heap.$fHasHeapRep_int64"));
        assert_eq!(lookup(&tc, Ty::con("GHC.Prim.Word64#")).as_deref(), Some("GHC.Exts.Heap.$fHasHeapRep_word64"));
        assert_eq!(lookup(&tc, Ty::con("GHC.Prim.Addr#")).as_deref(), Some("GHC.Exts.Heap.$fHasHeapRep_addr"));
        assert_eq!(lookup(&tc, Ty::con("GHC.Prim.Float#")).as_deref(), Some("GHC.Exts.Heap.$fHasHeapRep_float"));
        assert_eq!(lookup(&tc, Ty::con("GHC.Prim.Double#")).as_deref(), Some("GHC.Exts.Heap.$fHasHeapRep_double"));

        // Unannotated existential/polymorphic skolem resolves to lifted.
        let sk_lifted = tc.metas.fresh_skolem("a");
        assert_eq!(lookup(&tc, sk_lifted).as_deref(), Some("GHC.Exts.Heap.$fHasHeapRep_lifted"));

        // Annotated `forall (a :: TYPE ('BoxedRep 'Lifted))` skolem resolves to lifted.
        let sk_ann_lifted = tc.metas.fresh_skolem("al");
        if let Ty::Skol(id, _) = &sk_ann_lifted {
            tc.skol_kinds.insert(*id, "@(GHC.Prim.TYPE @(GHC.Types.'BoxedRep GHC.Types.'Lifted))".into());
        }
        assert_eq!(lookup(&tc, sk_ann_lifted).as_deref(), Some("GHC.Exts.Heap.$fHasHeapRep_lifted"));

        // Annotated `forall (a :: UnliftedType)` skolem resolves to unlifted.
        let sk_unlifted = tc.metas.fresh_skolem("u");
        if let Ty::Skol(id, _) = &sk_unlifted {
            tc.skol_kinds.insert(*id, "@(GHC.Prim.TYPE @(GHC.Types.'BoxedRep GHC.Types.'Unlifted))".into());
        }
        assert_eq!(lookup(&tc, sk_unlifted).as_deref(), Some("GHC.Exts.Heap.$fHasHeapRep_unlifted"));

        // Levity-polymorphic `forall r (a :: TYPE r)` matches no concrete instance (`NotFound`).
        let sk_poly = tc.metas.fresh_skolem("p");
        if let Ty::Skol(id, _) = &sk_poly {
            tc.skol_kinds.insert(*id, "@(GHC.Prim.TYPE _)".into());
        }
        assert!(matches!(
            tc.find_instance_checked(&Pred { class: class.into(), args: vec![sk_poly] }),
            InstLookup::NotFound
        ));
    }

    #[test]
    fn find_quantified_given_prefers_direct_entailed_over_superclass() {
        let mut tc = Checker::new();
        tc.env.classes.insert(
            "M.Eq".into(),
            super::super::env::ClassInfo {
                name: "M.Eq".into(),
                nparams: 1,
                supers: Vec::new(),
                methods: Vec::new(),
                defaults: Default::default(),
                default_schemes: Default::default(),
                dict_con: "M.C:Eq".into(),
                fundeps: Vec::new(),
                minimal: crate::syntax::ast::Minimal::All(Vec::new()),
            },
        );
        tc.env.classes.insert(
            "M.Ord".into(),
            super::super::env::ClassInfo {
                name: "M.Ord".into(),
                nparams: 1,
                supers: vec![Pred { class: "M.Eq".into(), args: vec![Ty::Gen(0)] }],
                methods: Vec::new(),
                defaults: Default::default(),
                default_schemes: Default::default(),
                dict_con: "M.C:Ord".into(),
                fundeps: Vec::new(),
                minimal: crate::syntax::ast::Minimal::All(Vec::new()),
            },
        );

        let l = tc.metas.fresh_skolem("l");
        let a = tc.metas.fresh_skolem("a");
        let q_eq = Ty::Forall(
            vec![0],
            vec![Pred { class: "M.Eq".into(), args: vec![Ty::Bound(0)] }],
            Rc::new(Ty::app(Ty::con("M.Eq"), Ty::app(l.clone(), Ty::Bound(0)))),
        );
        let q_ord = Ty::Forall(
            vec![0],
            vec![Pred { class: "M.Ord".into(), args: vec![Ty::Bound(0)] }],
            Rc::new(Ty::app(Ty::con("M.Ord"), Ty::app(l.clone(), Ty::Bound(0)))),
        );

        // Push `forall a. Eq a => Eq (l a)` before `forall a. Ord a => Ord (l a)`, matching
        // `instance (forall a. Eq a => Eq (l a), forall a. Ord a => Ord (l a)) => Ord (Pattern l)`:
        // `quantified_givens` walks `self.givens` in reverse, visiting `q_ord` before `q_eq`.
        tc.givens.push(Given {
            pred: Pred { class: QUANTIFIED_CLASS.into(), args: vec![q_eq] },
            ev: Core::Var("dQEq".into()),
        });
        tc.givens.push(Given {
            pred: Pred { class: QUANTIFIED_CLASS.into(), args: vec![q_ord.clone()] },
            ev: Core::Var("dQOrd".into()),
        });
        tc.givens.push(Given {
            pred: Pred { class: "M.Eq".into(), args: vec![a.clone()] },
            ev: Core::Var("dEqA".into()),
        });

        let want = Pred { class: "M.Eq".into(), args: vec![Ty::app(l.clone(), a.clone())] };
        let (ev, ctx) = tc.find_quantified_given(&want).expect("expected quantified given match");
        assert_eq!(ctx, vec![Pred { class: "M.Eq".into(), args: vec![a.clone()] }]);
        assert!(matches!(
            ev,
            Core::Let(ref bs, ref body)
                if bs.len() == 1
                    && bs[0].0 == QUANTIFIED_BASE
                    && matches!(bs[0].1, Core::Var(ref name) if name == "dQEq")
                    && matches!(body.as_ref(), Core::Var(ref name) if name == QUANTIFIED_BASE)
        ));

        // When only `forall a. Ord a => Ord (l a)` is in scope, superclass projection still works.
        tc.givens.clear();
        tc.givens.push(Given {
            pred: Pred { class: QUANTIFIED_CLASS.into(), args: vec![q_ord] },
            ev: Core::Var("dQOrd".into()),
        });
        tc.givens.push(Given {
            pred: Pred { class: "M.Ord".into(), args: vec![a.clone()] },
            ev: Core::Var("dOrdA".into()),
        });
        let (_ev2, ctx2) = tc.find_quantified_given(&want).expect("expected superclass quantified given match");
        assert_eq!(ctx2, vec![Pred { class: "M.Ord".into(), args: vec![a] }]);
    }

    #[test]
    fn given_could_match_walks_superclasses() {
        let mut tc = Checker::new();
        tc.env.classes.insert(
            "M.Subsume".into(),
            super::super::env::ClassInfo {
                name: "M.Subsume".into(),
                nparams: 2,
                supers: Vec::new(),
                methods: Vec::new(),
                defaults: Default::default(),
                default_schemes: Default::default(),
                dict_con: "M.C:Subsume".into(),
                fundeps: Vec::new(),
                minimal: crate::syntax::ast::Minimal::All(Vec::new()),
            },
        );
        tc.env.classes.insert(
            "M.SubWrap".into(),
            super::super::env::ClassInfo {
                name: "M.SubWrap".into(),
                nparams: 2,
                supers: vec![Pred {
                    class: "M.Subsume".into(),
                    args: vec![Ty::Gen(0), Ty::Gen(1)],
                }],
                methods: Vec::new(),
                defaults: Default::default(),
                default_schemes: Default::default(),
                dict_con: "M.C:SubWrap".into(),
                fundeps: Vec::new(),
                minimal: crate::syntax::ast::Minimal::All(Vec::new()),
            },
        );
        let r = tc.metas.fresh_skolem("r");
        let r2 = tc.metas.fresh_skolem("r'");
        let m = tc.meta();
        tc.givens.push(Given {
            pred: Pred { class: "M.SubWrap".into(), args: vec![r, r2.clone()] },
            ev: Core::Var("dSubWrap".into()),
        });
        assert!(tc.given_could_match(&Pred {
            class: "M.Subsume".into(),
            args: vec![m.clone(), r2],
        }));
        assert!(!tc.given_could_match(&Pred {
            class: "M.Subsume".into(),
            args: vec![m, Ty::con("M.Concrete")],
        }));
    }

    #[test]
    fn improve_quantified_resolves_nominal_coercible_partner_through_abstract_newtype() {
        let mut tc = Checker::new();
        tc.env.tycon_roles.insert("M.HashMap".into(), vec![Role::Nominal, Role::Representational]);
        tc.env.tycon_roles.insert("M.AbsParser".into(), vec![Role::Representational]);
        tc.env.tycons.insert(
            "M.AbsParser".into(),
            super::super::env::TyConInfo {
                arity: 1,
                cons: vec!["M.MkAbsParser".into()],
                is_boot_abstract: false,
            },
        );
        // A constrained newtype so `newtype_unwrap_general` returns `None`, forcing same-head
        // parameter-role decomposition instead of AppCo's nominal argument rule.
        tc.env.datacons.insert(
            "M.MkAbsParser".into(),
            super::super::env::DataCon {
                name: "M.MkAbsParser".into(),
                tycon: "M.AbsParser".into(),
                tag: 0,
                arity: 1,
                scheme: super::super::types::Scheme {
                    nvars: 1,
                    names: vec!["a".into()],
                    visible: Vec::new(),
                    preds: vec![Pred { class: "M.Dummy".into(), args: vec![Ty::Gen(0)] }],
                    ty: Ty::fun(Ty::Gen(0), Ty::app(Ty::con("M.AbsParser"), Ty::Gen(0))),
                    lifted_vars: Vec::new(),
                },
                fields: Vec::new(),
                newtype: true,
                strict: vec![false],
                field_mults: Vec::new(),
            },
        );

        let a = tc.metas.fresh_skolem("a");
        let k = tc.metas.fresh_skolem("k");
        let v = tc.metas.fresh_skolem("v");
        let mk = tc.meta();
        let hm_kv = Ty::apps(Ty::con("M.HashMap"), vec![k.clone(), v.clone()]);
        let hm_mv = Ty::apps(Ty::con("M.HashMap"), vec![mk.clone(), v]);
        let lhs = Ty::app(Ty::con("M.AbsParser"), hm_mv);
        let rhs = Ty::app(Ty::con("M.AbsParser"), a.clone());
        let ctx = vec![Pred {
            class: "GHC.Types.Coercible".into(),
            args: vec![a, hm_kv],
        }];
        let head = Ty::apps(Ty::con("GHC.Types.Coercible"), vec![lhs, rhs]);
        let pred = Pred {
            class: QUANTIFIED_CLASS.into(),
            args: vec![Ty::Forall(Vec::new(), ctx, Rc::new(head))],
        };
        tc.improve_quantified(&pred).expect("improve_quantified failed");
        assert_eq!(tc.metas.prune(&mk), k);
    }

    #[test]
    fn polykinded_applied_data_kind_instance_lookup_and_overlap() {
        let mut tc = Checker::new();
        // Mirror `Data.Kind.Type = TYPE ('BoxedRep 'Lifted)` expansion inside `LoT0 :: LoT Type`.
        let lifted_type = Ty::app(
            Ty::con("GHC.Types.TYPE"),
            Ty::app(Ty::con("GHC.Types.'BoxedRep"), Ty::con("GHC.Types.'Lifted")),
        );
        tc.env.datacons.insert(
            "M.LoT0".into(),
            super::super::env::DataCon {
                name: "M.LoT0".into(),
                tycon: "M.LoT".into(),
                tag: 0,
                arity: 0,
                scheme: super::super::types::Scheme {
                    nvars: 0,
                    names: Vec::new(),
                    visible: Vec::new(),
                    preds: Vec::new(),
                    ty: Ty::app(Ty::con("M.LoT"), lifted_type),
                    lifted_vars: Vec::new(),
                },
                fields: Vec::new(),
                newtype: false,
                strict: Vec::new(),
                field_mults: Vec::new(),
            },
        );
        tc.env.datacons.insert(
            "M.:&&:".into(),
            super::super::env::DataCon {
                name: "M.:&&:".into(),
                tycon: "M.LoT".into(),
                tag: 1,
                arity: 2,
                scheme: super::super::types::Scheme {
                    nvars: 2,
                    names: vec!["k".into(), "ks".into()],
                    visible: Vec::new(),
                    preds: Vec::new(),
                    ty: Ty::fun(
                        Ty::Gen(0),
                        Ty::fun(
                            Ty::app(Ty::con("M.LoT"), Ty::Gen(1)),
                            Ty::app(Ty::con("M.LoT"), Ty::fun(Ty::Gen(0), Ty::Gen(1))),
                        ),
                    ),
                    lifted_vars: Vec::new(),
                },
                fields: Vec::new(),
                newtype: false,
                strict: vec![false, false],
                field_mults: Vec::new(),
            },
        );

        let class = "M.SForLoT";
        tc.env.instances.push(InstInfo {
            class: class.into(),
            nvars: 1,
            ctx: Vec::new(),
            head: vec![Ty::Gen(0)],
            dict: "M.$fSForLoT_nil".into(),
            kinds: vec![None],
            var_kinds: vec![Some("@(M.LoT Type)".into())],
            is_safe_compiled: false,
            overlap: super::super::env::OverlapMode::None,
            is_orphan: false,
        });
        tc.env.instances.push(InstInfo {
            class: class.into(),
            nvars: 1,
            ctx: Vec::new(),
            head: vec![Ty::Gen(0)],
            dict: "M.$fSForLoT_cons".into(),
            kinds: vec![None],
            var_kinds: vec![Some("@(M.LoT ->:_)".into())],
            is_safe_compiled: false,
            overlap: super::super::env::OverlapMode::None,
            is_orphan: false,
        });

        let lookup = |tc: &Checker, cls: &str, ty: Ty| -> Option<String> {
            match tc.find_instance_checked(&Pred { class: cls.into(), args: vec![ty] }) {
                InstLookup::Found { dict, .. } => Some(dict),
                _ => None,
            }
        };

        assert_eq!(lookup(&tc, class, Ty::con("M.'LoT0")).as_deref(), Some("M.$fSForLoT_nil"));
        let cons_ty = Ty::apps(Ty::con("M.':&&:"), vec![Ty::con("GHC.Types.Int"), Ty::con("M.'LoT0")]);
        assert_eq!(lookup(&tc, class, cons_ty.clone()).as_deref(), Some("M.$fSForLoT_cons"));

        // Skolem with nested `TYPE ('BoxedRep 'Lifted)` inside `@(M.LoT ...)` normalizes to `@(M.LoT Type)`.
        let sk_nil = tc.metas.fresh_skolem("l0");
        if let Ty::Skol(id, _) = &sk_nil {
            tc.skol_kinds.insert(*id, "@(M.LoT @(GHC.Prim.TYPE @(GHC.Types.'BoxedRep GHC.Types.'Lifted)))".into());
        }
        assert_eq!(lookup(&tc, class, sk_nil).as_deref(), Some("M.$fSForLoT_nil"));

        // Overlapping polykinded instances: `@(M.LoT Type)` is strictly more specific than `@(M.LoT _)`.
        let tag_cls = "M.TagLoT";
        tc.env.instances.push(InstInfo {
            class: tag_cls.into(),
            nvars: 1,
            ctx: Vec::new(),
            head: vec![Ty::Gen(0)],
            dict: "M.$fTagLoT_poly".into(),
            kinds: vec![None],
            var_kinds: vec![Some("@(M.LoT _)".into())],
            is_safe_compiled: false,
            overlap: super::super::env::OverlapMode::Overlappable,
            is_orphan: false,
        });
        tc.env.instances.push(InstInfo {
            class: tag_cls.into(),
            nvars: 1,
            ctx: Vec::new(),
            head: vec![Ty::Gen(0)],
            dict: "M.$fTagLoT_type".into(),
            kinds: vec![None],
            var_kinds: vec![Some("@(M.LoT Type)".into())],
            is_safe_compiled: false,
            overlap: super::super::env::OverlapMode::Overlapping,
            is_orphan: false,
        });
        assert_eq!(lookup(&tc, tag_cls, Ty::con("M.'LoT0")).as_deref(), Some("M.$fTagLoT_type"));
        assert_eq!(lookup(&tc, tag_cls, cons_ty).as_deref(), Some("M.$fTagLoT_poly"));
    }

    #[test]
    fn unsatisfiable_given_solves_ambiguous_and_arbitrary_wanteds() {
        let mut tc = Checker::new();
        tc.env.classes.insert(
            UNSATISFIABLE_CLASS.into(),
            super::super::env::ClassInfo {
                name: UNSATISFIABLE_CLASS.into(),
                nparams: 1,
                supers: Vec::new(),
                methods: vec![(
                    "GHC.Internal.TypeError.unsatisfiableLifted".into(),
                    super::super::types::Scheme {
                        nvars: 2,
                        names: vec!["msg".into(), "a".into()],
                        visible: Vec::new(),
                        preds: vec![Pred {
                            class: UNSATISFIABLE_CLASS.into(),
                            args: vec![Ty::Gen(0)],
                        }],
                        ty: Ty::Gen(1),
                        lifted_vars: Vec::new(),
                    },
                )],
                defaults: Default::default(),
                default_schemes: Default::default(),
                dict_con: "GHC.Internal.TypeError.D:Unsatisfiable".into(),
                fundeps: Vec::new(),
                minimal: crate::syntax::ast::Minimal::All(Vec::new()),
            },
        );
        tc.givens.push(Given {
            pred: Pred {
                class: UNSATISFIABLE_CLASS.into(),
                args: vec![Ty::con("M.Msg1")],
            },
            ev: Core::Var("dUnsat".into()),
        });

        assert!(tc.has_insoluble_given());

        let loc = crate::syntax::ast::Loc { line: 1, col: 1 };
        let m_msg = tc.meta();
        let a = tc.metas.fresh_skolem("a");
        let m_ambig = tc.meta();
        let wanteds = vec![
            Wanted {
                pred: Pred { class: UNSATISFIABLE_CLASS.into(), args: vec![m_msg.clone()] },
                ev: "w_unsat".into(),
                loc,
                origin: super::super::WantedOrigin::Other,
            },
            Wanted {
                pred: Pred { class: "M.Show".into(), args: vec![a] },
                ev: "w_show_skol".into(),
                loc,
                origin: super::super::WantedOrigin::Other,
            },
            Wanted {
                pred: Pred { class: "M.Show".into(), args: vec![m_ambig] },
                ev: "w_show_meta".into(),
                loc,
                origin: super::super::WantedOrigin::Other,
            },
        ];
        let (binds, residual) = tc.solve(wanteds).expect("expected Unsatisfiable given to solve all wanteds");
        assert!(residual.is_empty(), "expected no residual wanteds, got {residual:?}");
        // Must not force `m_msg` to unify with `M.Msg1`.
        assert!(matches!(tc.metas.prune(&m_msg), Ty::Meta(_)));

        let by_name: std::collections::HashMap<String, Core> = binds.into_iter().collect();
        assert_eq!(by_name.get("w_unsat"), Some(&Core::Var("dUnsat".into())));
        for key in ["w_show_skol", "w_show_meta"] {
            assert!(
                matches!(
                    by_name.get(key),
                    Some(Core::Case(scrut, _, alts))
                        if matches!(scrut.as_ref(), Core::Var(v) if v == "dUnsat")
                            && alts.len() == 1
                            && matches!(&alts[0], crate::core::Alt::Con(c, vs, _) if c == "GHC.Internal.TypeError.D:Unsatisfiable" && vs.len() == 1)
                ),
                "expected {key} to project unsatisfiableLifted from dUnsat, got {:?}",
                by_name.get(key)
            );
        }

        // Without an `Unsatisfiable` given in scope, solving behaves normally (rejects missing instances
        // and leaves ambiguous `Unsatisfiable ?m` residual).
        tc.givens.clear();
        assert!(!tc.has_insoluble_given());
        assert!(tc.find_unsatisfiable_given().is_none());
        let missing = vec![Wanted {
            pred: Pred { class: "M.Show".into(), args: vec![Ty::con("M.Concrete")] },
            ev: "w_missing".into(),
            loc,
            origin: super::super::WantedOrigin::Other,
        }];
        assert!(tc.solve(missing).is_err());

        let m_msg2 = tc.meta();
        let (_, residual2) = tc
            .solve(vec![Wanted {
                pred: Pred { class: UNSATISFIABLE_CLASS.into(), args: vec![m_msg2] },
                ev: "w_unsat2".into(),
                loc,
                origin: super::super::WantedOrigin::Other,
            }])
            .expect("ambiguous Unsatisfiable without given should stay residual");
        assert_eq!(residual2.len(), 1);
    }
}
