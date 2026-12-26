//! Template Haskell quotations: `[| e |]` (renamed first) is rebuilt as the code that builds
//! its syntax with the `GHC.Internal.TH.Lib` combinators, of type `Quote m => m Exp`. Global
//! names become `mkNameG_*` names of their module; variables the quotation binds become
//! `mkName` names; variables of the enclosing code are lifted (`lift x`); a splice inside the
//! quotation is its expression.

use std::collections::HashSet;

use super::{RnError, Renamer, RR};
use crate::syntax::ast::*;

const LIB: &str = "GHC.Internal.TH.Lib";
const SYN: &str = "GHC.Internal.TH.Syntax";

struct Q<'r, 'a> {
    rn: &'r Renamer<'a>,
    /// The variables bound inside the quotation (renamed names).
    bound: HashSet<String>,
    loc: Loc,
    /// Binders are named by their source name (the renamed `x%12` is `x`).
    source_binders: bool,
    /// The representation types of the data instances a declaration quotation declares (the
    /// parser's `R:` data types): quoted as `DataInstD`/`NewtypeInstD` with their equations.
    data_reps: Vec<DataDecl>,
}

fn app(f: Expr, a: Expr) -> Expr {
    Expr::App(Box::new(f), Box::new(a))
}

impl<'a> Renamer<'a> {
    /// The code building the syntax of a renamed quoted expression.
    pub(super) fn quote_exp(&self, e: &Expr, loc: Loc, level: i32) -> RR<Expr> {
        let mut bound = HashSet::new();
        bound_in_expr(e, &mut bound);
        // Variables an enclosing quotation binds at this level (`[| \proxy -> $(f [| proxy |]) |]`).
        bound.extend(self.quote_locals.iter().filter(|(_, &l)| l == level).map(|(n, _)| n.clone()));
        let q = Q { rn: self, bound, loc, source_binders: false, data_reps: Vec::new() };
        q.exp(e)
    }

    /// The code building a quoted type (`[t| .. |]`), of type `Quote m => m Type`.
    pub(super) fn quote_type(&self, t: &Type, loc: Loc) -> RR<Expr> {
        Q { rn: self, bound: HashSet::new(), loc, source_binders: false, data_reps: Vec::new() }.ty(t)
    }

    /// The code building a quoted pattern (`[p| .. |]`): its variables are named as written, so
    /// that the code a splice puts around it can use them (as GHC's are).
    pub(super) fn quote_pat(&self, p: &Pat, loc: Loc) -> RR<Expr> {
        Q { rn: self, bound: HashSet::new(), loc, source_binders: true, data_reps: Vec::new() }.pat(p)
    }

    /// The code building a quoted declaration list (`[d| .. |]`), of type `Quote m => m [Dec]`.
    pub(super) fn quote_decls(&self, ds: &[Decl], loc: Loc) -> RR<Expr> {
        let mut bound = HashSet::new();
        bound_in_decls(ds, &mut bound);
        let data_reps = ds
            .iter()
            .filter_map(|d| match d {
                Decl::Data(dd) if is_data_rep(&dd.name) => Some(dd.clone()),
                _ => None,
            })
            .collect();
        let q = Q { rn: self, bound, loc, source_binders: false, data_reps };
        let built = q.top_decs(ds)?;
        let seq = Expr::Var(QName { qual: Some("GHC.Internal.Base".into()), name: "sequence".into() }, loc);
        Ok(app(seq, q.list(built)))
    }
}

impl Q<'_, '_> {
    fn lib(&self, n: &str) -> Expr {
        Expr::Var(QName { qual: Some(LIB.into()), name: n.into() }, self.loc)
    }

    fn syn(&self, n: &str) -> Expr {
        Expr::Var(QName { qual: Some(SYN.into()), name: n.into() }, self.loc)
    }

    fn str(&self, s: &str) -> Expr {
        Expr::Lit(Lit::Str(s.to_string()), self.loc)
    }

    fn list(&self, xs: Vec<Expr>) -> Expr {
        Expr::List(xs, self.loc)
    }

    fn just(&self, x: Expr) -> Expr {
        app(Expr::Con(QName { qual: Some("GHC.Internal.Maybe".into()), name: "Just".into() }, self.loc), x)
    }

    fn nothing(&self) -> Expr {
        Expr::Con(QName { qual: Some("GHC.Internal.Maybe".into()), name: "Nothing".into() }, self.loc)
    }

    fn err<T>(&self, what: &str) -> RR<T> {
        Err(RnError { loc: self.loc, msg: format!("{what} in a Template Haskell quotation is not supported yet") })
    }

    // ----- names -----

    /// The `Name` of a renamed reference: a local bound in the quotation is `mkName`, a global
    /// is `mkNameG_v`/`_d`/`_tc` of its package and module.
    fn syn_con(&self, n: &str) -> Expr {
        Expr::Con(QName { qual: Some(SYN.into()), name: n.into() }, self.loc)
    }

    fn name(&self, q: &QName, kind: &str) -> Expr {
        match &q.qual {
            None => app(self.syn("mkName"), self.str(&q.name)),
            Some(module) if module == super::LOCAL_IN_QUOTE || module == super::UNBOUND_IN_QUOTE => {
                app(self.syn("mkName"), self.str(&q.name))
            }
            Some(module) => {
                let module = if module == "Builtin" { "GHC.Types".to_string() } else { module.clone() };
                let pkg = self.rn.package_of(&module);
                let f = app(app(self.syn(kind), self.str(&pkg)), self.str(&module));
                app(f, self.str(&q.name))
            }
        }
    }

    fn source_name(&self, n: &str) -> Expr {
        app(self.syn("mkName"), self.str(n))
    }

    fn binder(&self, n: &str) -> Expr {
        let n = if self.source_binders { n.split('%').next().unwrap_or(n) } else { n };
        app(self.syn("mkName"), self.str(n))
    }

    // ----- expressions -----

    fn exp(&self, e: &Expr) -> RR<Expr> {
        let loc = self.loc;
        Ok(match e {
            Expr::Var(q, _) if q.qual.as_deref() == Some(super::UNBOUND_IN_QUOTE) => {
                app(self.lib("unboundVarE"), app(self.syn("mkName"), self.str(&q.name)))
            }
            Expr::Wild(_) => app(self.lib("unboundVarE"), app(self.syn("mkName"), self.str("_"))),
            Expr::Var(q, _) => match &q.qual {
                // A variable of the enclosing code: its value, lifted.
                None if !self.bound.contains(&q.name) => {
                    app(Expr::Var(QName { qual: Some("GHC.Internal.TH.Lift".into()), name: "lift".into() }, loc), e.clone())
                }
                _ => app(self.lib("varE"), self.name(q, "mkNameG_v")),
            },
            Expr::Con(q, _) if q.qual.as_deref() == Some(super::UNBOUND_IN_QUOTE) => {
                app(self.lib("unboundVarE"), app(self.syn("mkName"), self.str(&q.name)))
            }
            Expr::Con(q, _) => app(self.lib("conE"), self.name(q, "mkNameG_d")),
            Expr::Lit(l, _) => app(self.lib("litE"), self.lit(l)?),
            Expr::App(f, a) => app(app(self.lib("appE"), self.exp(f)?), self.exp(a)?),
            Expr::TyApp(f, t, _) => app(app(self.lib("appTypeE"), self.exp(f)?), self.ty(t)?),
            Expr::Lam(ps, body, _) => {
                let ps = ps.iter().map(|p| self.pat(p)).collect::<RR<Vec<_>>>()?;
                app(app(self.lib("lamE"), self.list(ps)), self.exp(body)?)
            }
            Expr::Let(ds, body, _) => app(app(self.lib("letE"), self.list(self.decs(ds)?)), self.exp(body)?),
            Expr::If(c, t, f, _) => app(app(app(self.lib("condE"), self.exp(c)?), self.exp(t)?), self.exp(f)?),
            Expr::MultiIf(alts, _) => {
                let gs = alts.iter().map(|(g, e)| self.guarded(g, e)).collect::<RR<Vec<_>>>()?;
                app(self.lib("multiIfE"), self.list(gs))
            }
            Expr::Case(s, alts, _) => {
                let ms = alts.iter().map(|a| self.alt(a)).collect::<RR<Vec<_>>>()?;
                app(app(self.lib("caseE"), self.exp(s)?), self.list(ms))
            }
            Expr::LamCase(alts, _) => {
                let ms = alts.iter().map(|a| self.alt(a)).collect::<RR<Vec<_>>>()?;
                app(self.lib("lamCaseE"), self.list(ms))
            }
            Expr::Do(ss, _) => app(app(self.lib("doE"), self.nothing()), self.list(self.stmts(ss)?)),
            Expr::QDo(m, ss, _) => app(
                app(self.lib("doE"), self.just(app(self.syn("mkModName"), self.str(m)))),
                self.list(self.stmts(ss)?),
            ),
            Expr::Tuple(xs, _) => {
                let items = xs
                    .iter()
                    .map(|x| match x {
                        Some(x) => Ok(self.just(self.exp(x)?)),
                        None => Ok(self.nothing()),
                    })
                    .collect::<RR<Vec<_>>>()?;
                app(self.lib("tupE"), self.list(items))
            }
            Expr::List(xs, _) => app(self.lib("listE"), self.list(xs.iter().map(|x| self.exp(x)).collect::<RR<_>>()?)),
            Expr::ArithSeq { from, then, to, .. } => {
                let range = match (then, to) {
                    (None, None) => app(self.lib("fromR"), self.exp(from)?),
                    (Some(t), None) => app(app(self.lib("fromThenR"), self.exp(from)?), self.exp(t)?),
                    (None, Some(u)) => app(app(self.lib("fromToR"), self.exp(from)?), self.exp(u)?),
                    (Some(t), Some(u)) => app(app(app(self.lib("fromThenToR"), self.exp(from)?), self.exp(t)?), self.exp(u)?),
                };
                app(self.lib("arithSeqE"), range)
            }
            Expr::ListComp(body, branches, _) if branches.len() == 1 => {
                let mut ss = self.stmts(&branches[0])?;
                ss.push(app(self.lib("noBindS"), self.exp(body)?));
                app(self.lib("compE"), self.list(ss))
            }
            Expr::LeftSection(x, op, _) => {
                app(app(app(self.lib("infixE"), self.just(self.exp(x)?)), self.op(op)), self.nothing())
            }
            Expr::RightSection(op, x, _) => {
                app(app(app(self.lib("infixE"), self.nothing()), self.op(op)), self.just(self.exp(x)?))
            }
            Expr::RecCon { con, fields, .. } => {
                let fs = fields
                    .iter()
                    .map(|(f, v)| {
                        let v = match v {
                            Some(v) => self.exp(v)?,
                            None => self.exp(&Expr::Var(QName::unqual(f.name.clone()), loc))?,
                        };
                        Ok(app(app(self.lib("fieldExp"), self.name(f, "mkNameG_v")), v))
                    })
                    .collect::<RR<Vec<_>>>()?;
                app(app(self.lib("recConE"), self.name(con, "mkNameG_d")), self.list(fs))
            }
            Expr::RecUpd(r, fields, _) => {
                let fs = fields
                    .iter()
                    .map(|(f, v)| {
                        let v = match v {
                            Some(v) => self.exp(v)?,
                            None => self.exp(&Expr::Var(QName::unqual(f.name.clone()), loc))?,
                        };
                        Ok(app(app(self.lib("fieldExp"), self.name(f, "mkNameG_v")), v))
                    })
                    .collect::<RR<Vec<_>>>()?;
                app(app(self.lib("recUpdE"), self.exp(r)?), self.list(fs))
            }
            Expr::Sig(x, t, _) => app(app(self.lib("sigE"), self.exp(x)?), self.ty(t)?),
            // A splice in a quotation is the code it runs.
            // (A typed splice's code is a `Code m t`: its syntax is `unTypeCode`'s.)
            Expr::Splice(true, x, _) => app(self.syn("unTypeCode"), (**x).clone()),
            Expr::Splice(false, x, _) => (**x).clone(),
            Expr::IPVar(n, _) => app(self.lib("implicitParamVarE"), self.str(n)),
            Expr::OpChain(..) => return self.err("an unresolved operator"),
            _ => return self.err("this expression"),
        })
    }

    fn op(&self, q: &QName) -> Expr {
        if q.qual.as_deref() == Some(super::UNBOUND_IN_QUOTE) {
            app(self.lib("unboundVarE"), app(self.syn("mkName"), self.str(&q.name)))
        } else if super::is_con_name(&q.name) {
            app(self.lib("conE"), self.name(q, "mkNameG_d"))
        } else if q.qual.is_none() && !self.bound.contains(&q.name) {
            app(Expr::Var(QName { qual: Some("GHC.Internal.TH.Lift".into()), name: "lift".into() }, self.loc), Expr::Var(q.clone(), self.loc))
        } else {
            app(self.lib("varE"), self.name(q, "mkNameG_v"))
        }
    }

    fn lit(&self, l: &Lit) -> RR<Expr> {
        use crate::syntax::token::PrimLit;
        let wrap = |f: &str, x: Expr| app(self.lib(f), x);
        Ok(match l {
            Lit::Int(n) => wrap("integerL", Expr::Lit(Lit::Int(n.clone()), self.loc)),
            Lit::Frac(s) => wrap("rationalL", Expr::Lit(Lit::Frac(s.clone()), self.loc)),
            Lit::Char(c) => wrap("charL", Expr::Lit(Lit::Char(*c), self.loc)),
            Lit::Str(s) => wrap("stringL", self.str(s)),
            Lit::Prim(p) => match p {
                PrimLit::Int(n)
                | PrimLit::Int8(n)
                | PrimLit::Int16(n)
                | PrimLit::Int32(n)
                | PrimLit::Int64(n) => wrap("intPrimL", Expr::Lit(Lit::Int(n.clone()), self.loc)),
                PrimLit::Word(n)
                | PrimLit::Word8(n)
                | PrimLit::Word16(n)
                | PrimLit::Word32(n)
                | PrimLit::Word64(n) => wrap("wordPrimL", Expr::Lit(Lit::Int(n.clone()), self.loc)),
                PrimLit::Float(s) => wrap("floatPrimL", Expr::Lit(Lit::Frac(s.clone()), self.loc)),
                PrimLit::Double(s) => wrap("doublePrimL", Expr::Lit(Lit::Frac(s.clone()), self.loc)),
                PrimLit::Char(c) => wrap("charPrimL", Expr::Lit(Lit::Char(*c), self.loc)),
                PrimLit::Str(s) => {
                    let bytes = s.chars().map(|c| Expr::Lit(Lit::Int((c as u32 & 0xff).to_string()), self.loc)).collect();
                    wrap("stringPrimL", self.list(bytes))
                }
            },
        })
    }

    fn alt(&self, a: &Alt) -> RR<Expr> {
        let (body, wheres) = self.rhs(&a.rhs)?;
        Ok(app(app(app(self.lib("match"), self.pat(&a.pat)?), body), self.list(wheres)))
    }

    fn rhs(&self, r: &Rhs) -> RR<(Expr, Vec<Expr>)> {
        let body = match &r.body {
            Body::Plain(e) => app(self.lib("normalB"), self.exp(e)?),
            Body::Guarded(alts) => {
                let gs = alts.iter().map(|(g, e)| self.guarded(g, e)).collect::<RR<Vec<_>>>()?;
                app(self.lib("guardedB"), self.list(gs))
            }
        };
        Ok((body, self.decs(&r.wheres)?))
    }

    fn guarded(&self, g: &[Stmt], e: &Expr) -> RR<Expr> {
        Ok(match g {
            [Stmt::Expr { expr, .. }] => app(app(self.lib("normalGE"), self.exp(expr)?), self.exp(e)?),
            _ => app(app(self.lib("patGE"), self.list(self.stmts(g)?)), self.exp(e)?),
        })
    }

    fn stmts(&self, ss: &[Stmt]) -> RR<Vec<Expr>> {
        ss.iter()
            .map(|s| {
                Ok(match s {
                    Stmt::Bind { pat, expr, .. } => app(app(self.lib("bindS"), self.pat(pat)?), self.exp(expr)?),
                    Stmt::Let { decls, .. } => app(self.lib("letS"), self.list(self.decs(decls)?)),
                    Stmt::Expr { expr, .. } => app(self.lib("noBindS"), self.exp(expr)?),
                })
            })
            .collect()
    }

    fn decs(&self, ds: &[Decl]) -> RR<Vec<Expr>> {
        let mut out = Vec::new();
        for d in ds {
            self.push_decl(d, &mut out, false)?;
        }
        Ok(out)
    }

    fn top_decs(&self, ds: &[Decl]) -> RR<Vec<Expr>> {
        let mut out = Vec::new();
        for d in ds {
            self.push_decl(d, &mut out, true)?;
        }
        Ok(out)
    }

    fn push_decl(&self, d: &Decl, out: &mut Vec<Expr>, top: bool) -> RR<()> {
        let loc = self.loc;
        match d {
            Decl::Fun { name, clauses, .. } => {
                if clauses.len() == 1 && clauses[0].pats.is_empty() {
                    let (body, wheres) = self.rhs(&clauses[0].rhs)?;
                    let pat = app(self.lib("varP"), self.binder(name));
                    out.push(app(app(app(self.lib("valD"), pat), body), self.list(wheres)));
                } else {
                    let cs = clauses
                        .iter()
                        .map(|c| {
                            let ps = c.pats.iter().map(|p| self.pat(p)).collect::<RR<Vec<_>>>()?;
                            let (body, wheres) = self.rhs(&c.rhs)?;
                            Ok(app(app(app(self.lib("clause"), self.list(ps)), body), self.list(wheres)))
                        })
                        .collect::<RR<Vec<_>>>()?;
                    out.push(app(app(self.lib("funD"), self.binder(name)), self.list(cs)));
                }
            }
            Decl::PatBind { pat, rhs, .. } => {
                let (body, wheres) = self.rhs(rhs)?;
                out.push(app(app(app(self.lib("valD"), self.pat(pat)?), body), self.list(wheres)));
            }
            Decl::MultBind { decl, .. } => {
                self.push_decl(decl, out, top)?;
            }
            Decl::Sig { names, ty, .. } => {
                for n in names {
                    out.push(app(app(self.lib("sigD"), self.binder(n)), self.ty(ty)?));
                }
            }
            Decl::DefaultSig { names, ty, .. } => {
                for n in names {
                    out.push(app(app(self.lib("defaultSigD"), self.source_name(n)), self.ty(ty)?));
                }
            }
            Decl::Fixity { assoc, prec, ops, .. } => {
                if top {
                    let f = match assoc {
                        Assoc::Left => "infixLD",
                        Assoc::Right => "infixRD",
                        Assoc::None => "infixND",
                    };
                    for op in ops {
                        out.push(app(app(self.lib(f), Expr::Lit(Lit::Int(prec.to_string()), loc)), self.source_name(op)));
                    }
                }
            }
            // A data instance is quoted with its family equation (below).
            Decl::Data(dd) if top && is_data_rep(&dd.name) && self.data_reps.iter().any(|r| r.name == dd.name) => {}
            Decl::Data(dd) if top => {
                let cxt = self.cxt(&dd.context)?;
                let name = self.source_name(&dd.name);
                let tvs = self.bndr_tvs(&dd.tyvars)?;
                let derivs = self.deriv_clauses(&dd.deriving)?;
                if dd.newtype && dd.cons.len() == 1 {
                    let con = self.con_decl(&dd.cons[0])?;
                    let e = app(app(app(app(app(app(self.lib("newtypeD"), cxt), name), self.list(tvs)), self.nothing()), con), self.list(derivs));
                    out.push(e);
                } else {
                    let cons = dd.cons.iter().map(|c| self.con_decl(c)).collect::<RR<Vec<_>>>()?;
                    let e = app(app(app(app(app(app(self.lib("dataD"), cxt), name), self.list(tvs)), self.nothing()), self.list(cons)), self.list(derivs));
                    out.push(e);
                }
            }
            Decl::TypeSyn { name, tyvars, rhs, .. } if top => {
                let tvs = self.bndr_tvs(tyvars)?;
                out.push(app(app(app(self.lib("tySynD"), self.source_name(name)), self.list(tvs)), self.ty(rhs)?));
            }
            Decl::Class(cd) if top => {
                let cxt = self.cxt(&cd.context)?;
                let name = self.source_name(&cd.name);
                let tvs = self.bndr_tvs(&cd.tyvars)?;
                let fds = cd
                    .fundeps
                    .iter()
                    .map(|(l, r)| {
                        let ls = l.iter().map(|n| self.source_name(n)).collect();
                        let rs = r.iter().map(|n| self.source_name(n)).collect();
                        app(app(self.syn_con("FunDep"), self.list(ls)), self.list(rs))
                    })
                    .collect();
                let body = self.top_decs(&cd.decls)?;
                out.push(app(app(app(app(app(self.lib("classD"), cxt), name), self.list(tvs)), self.list(fds)), self.list(body)));
            }
            Decl::Instance(id) if top => {
                let overlap = match id.overlap.as_deref() {
                    Some("OVERLAPPABLE") => self.just(self.syn_con("Overlappable")),
                    Some("OVERLAPPING") => self.just(self.syn_con("Overlapping")),
                    Some("OVERLAPS") => self.just(self.syn_con("Overlaps")),
                    Some("INCOHERENT") => self.just(self.syn_con("Incoherent")),
                    _ => self.nothing(),
                };
                let cxt = self.cxt(&id.context)?;
                let head = self.ty(&id.head)?;
                let body = self.top_decs(&id.decls)?;
                out.push(app(app(app(app(self.lib("instanceWithOverlapD"), overlap), cxt), head), self.list(body)));
            }
            Decl::Deriving(sd) if top => {
                let strat = self.deriv_strategy(sd.strategy, sd.via.as_ref())?;
                let cxt = self.cxt(&sd.context)?;
                let head = self.ty(&sd.head)?;
                out.push(app(app(app(self.lib("standaloneDerivWithStrategyD"), strat), cxt), head));
            }
            Decl::TypeFamily { name, params, equations, data, .. } if top => {
                let tvs = self.bndr_tvs(params)?;
                if *data {
                    out.push(app(app(app(self.lib("dataFamilyD"), self.source_name(name)), self.list(tvs)), self.nothing()));
                } else if let Some(eqs) = equations {
                    let eq_exprs = eqs
                        .iter()
                        .map(|eq| self.ty_syn_eqn(&QName { qual: Some(super::LOCAL_IN_QUOTE.into()), name: name.clone() }, eq))
                        .collect::<RR<Vec<_>>>()?;
                    out.push(app(
                        app(app(app(app(self.lib("closedTypeFamilyD"), self.source_name(name)), self.list(tvs)), self.lib("noSig")), self.nothing()),
                        self.list(eq_exprs),
                    ));
                } else {
                    out.push(app(app(app(app(self.lib("openTypeFamilyD"), self.source_name(name)), self.list(tvs)), self.lib("noSig")), self.nothing()));
                }
            }
            Decl::TypeInstance { name, equation, .. } if self.data_rep_of(&equation.rhs).is_some() => {
                let dd = self.data_rep_of(&equation.rhs).unwrap();
                let mut head = app(self.lib("conT"), self.name(name, "mkNameG_tc"));
                for a in &equation.args {
                    head = app(app(self.lib("appT"), head), self.ty(a)?);
                }
                let cxt = self.cxt(&dd.context)?;
                let derivs = self.deriv_clauses(&dd.deriving)?;
                if dd.newtype && dd.cons.len() == 1 {
                    let con = self.con_decl(&dd.cons[0])?;
                    out.push(app(app(app(app(app(app(self.lib("newtypeInstD"), cxt), self.nothing()), head), self.nothing()), con), self.list(derivs)));
                } else {
                    let cons = dd.cons.iter().map(|c| self.con_decl(c)).collect::<RR<Vec<_>>>()?;
                    out.push(app(app(app(app(app(app(self.lib("dataInstD"), cxt), self.nothing()), head), self.nothing()), self.list(cons)), self.list(derivs)));
                }
            }
            Decl::TypeInstance { name, equation, .. } => {
                let eqn = self.ty_syn_eqn(name, equation)?;
                out.push(app(self.lib("tySynInstD"), eqn));
            }
            Decl::Default { types, .. } if top => {
                let ts = types.iter().map(|t| self.ty(t)).collect::<RR<Vec<_>>>()?;
                out.push(app(self.lib("defaultD"), self.list(ts)));
            }
            Decl::KindSig { name, kind, .. } if top => {
                out.push(app(app(self.lib("kiSigD"), self.source_name(name)), self.ty(kind)?));
            }
            Decl::RoleAnnotation { name, roles, .. } if top => {
                let n = if name.qual.is_none() {
                    self.source_name(&name.name)
                } else {
                    self.name(name, "mkNameG_tc")
                };
                let rs: Vec<Expr> = roles
                    .iter()
                    .map(|r| match r {
                        Role::Nominal => self.lib("nominalR"),
                        Role::Representational => self.lib("representationalR"),
                        Role::Phantom => self.lib("phantomR"),
                        Role::Infer => self.lib("inferR"),
                    })
                    .collect();
                out.push(app(app(self.lib("roleAnnotD"), n), self.list(rs)));
            }
            Decl::IPBind { name, expr, .. } => {
                out.push(app(app(self.lib("implicitParamBindD"), self.str(name)), self.exp(expr)?));
            }
            Decl::Many(inner) => {
                for sub in inner {
                    self.push_decl(sub, out, top)?;
                }
            }
            _ => return self.err("this declaration"),
        }
        Ok(())
    }

    /// The data instance representation type `rhs` (an `R:` type applied to its variables)
    /// names, when the quotation declares it.
    fn data_rep_of(&self, rhs: &Type) -> Option<&DataDecl> {
        let mut head = rhs;
        while let Type::App(f, _) = head {
            head = f;
        }
        let Type::Con(q, _) = head else { return None };
        self.data_reps.iter().find(|r| r.name == q.name)
    }

    fn cxt(&self, preds: &[Type]) -> RR<Expr> {
        let ps = preds.iter().map(|p| self.ty(p)).collect::<RR<Vec<_>>>()?;
        Ok(app(self.lib("cxt"), self.list(ps)))
    }

    fn bndr_tvs(&self, tvs: &[TyVarBind]) -> RR<Vec<Expr>> {
        tvs.iter()
            .map(|b| {
                let vis = if b.inferred { self.lib("bndrInvis") } else { self.lib("bndrReq") };
                let n = self.source_name(&b.name);
                Ok(match &b.kind {
                    Some(k) => app(app(app(self.lib("kindedBndrTV"), n), vis), self.ty(k)?),
                    None => app(app(self.lib("plainBndrTV"), n), vis),
                })
            })
            .collect()
    }

    fn spec_tvs(&self, tvs: &[TyVarBind]) -> RR<Vec<Expr>> {
        tvs.iter()
            .map(|b| {
                let spec = if b.inferred { self.lib("inferredSpec") } else { self.lib("specifiedSpec") };
                let n = self.source_name(&b.name);
                Ok(match &b.kind {
                    Some(k) => app(app(app(self.lib("kindedInvisTV"), n), spec), self.ty(k)?),
                    None => app(app(self.lib("plainInvisTV"), n), spec),
                })
            })
            .collect()
    }

    fn bang_type(&self, f: &Field) -> RR<Expr> {
        let strictness = if f.strict { self.lib("sourceStrict") } else { self.lib("noSourceStrictness") };
        let b = app(app(self.lib("bang"), self.lib("noSourceUnpackedness")), strictness);
        Ok(app(app(self.lib("bangType"), b), self.ty(&f.ty)?))
    }

    fn con_decl(&self, c: &ConDecl) -> RR<Expr> {
        let base = if let Some(res) = &c.gadt_result {
            let names = self.list(vec![self.source_name(&c.name)]);
            let res_ty = self.ty(res)?;
            match &c.fields {
                ConFields::Positional(fs) => {
                    let bts = fs.iter().map(|f| self.bang_type(f)).collect::<RR<Vec<_>>>()?;
                    app(app(app(self.lib("gadtC"), names), self.list(bts)), res_ty)
                }
                ConFields::Record(groups) => {
                    let mut vbs = Vec::new();
                    for (ns, f) in groups {
                        for n in ns {
                            let label = super::iface::field_label(n);
                            vbs.push(app(app(self.lib("varBangType"), self.source_name(label)), self.bang_type(f)?));
                        }
                    }
                    app(app(app(self.lib("recGadtC"), names), self.list(vbs)), res_ty)
                }
            }
        } else {
            match &c.fields {
                ConFields::Positional(fs) if c.infix && fs.len() == 2 => {
                    app(app(app(self.lib("infixC"), self.bang_type(&fs[0])?), self.source_name(&c.name)), self.bang_type(&fs[1])?)
                }
                ConFields::Positional(fs) => {
                    let bts = fs.iter().map(|f| self.bang_type(f)).collect::<RR<Vec<_>>>()?;
                    app(app(self.lib("normalC"), self.source_name(&c.name)), self.list(bts))
                }
                ConFields::Record(groups) => {
                    let mut vbs = Vec::new();
                    for (ns, f) in groups {
                        for n in ns {
                            let label = super::iface::field_label(n);
                            vbs.push(app(app(self.lib("varBangType"), self.source_name(label)), self.bang_type(f)?));
                        }
                    }
                    app(app(self.lib("recC"), self.source_name(&c.name)), self.list(vbs))
                }
            }
        };
        if !c.exist.is_empty() || !c.context.is_empty() {
            let tvs = self.spec_tvs(&c.exist)?;
            let cxt = self.cxt(&c.context)?;
            Ok(app(app(app(self.lib("forallC"), self.list(tvs)), cxt), base))
        } else {
            Ok(base)
        }
    }

    fn deriv_strategy(&self, strategy: Option<Strategy>, via: Option<&Type>) -> RR<Expr> {
        if let Some(v) = via {
            return Ok(self.just(app(self.lib("viaStrategy"), self.ty(v)?)));
        }
        Ok(match strategy {
            Some(Strategy::Stock) => self.just(self.lib("stockStrategy")),
            Some(Strategy::Newtype) => self.just(self.lib("newtypeStrategy")),
            Some(Strategy::Anyclass) => self.just(self.lib("anyclassStrategy")),
            None => self.nothing(),
        })
    }

    fn deriv_clauses(&self, ds: &[Deriving]) -> RR<Vec<Expr>> {
        ds.iter()
            .map(|d| {
                let strat = self.deriv_strategy(d.strategy, d.via.as_ref())?;
                let cls = d.classes.iter().map(|c| self.ty(c)).collect::<RR<Vec<_>>>()?;
                Ok(app(app(self.lib("derivClause"), strat), self.list(cls)))
            })
            .collect()
    }

    fn ty_syn_eqn(&self, name: &QName, eq: &TypeEquation) -> RR<Expr> {
        let mut lhs = app(self.lib("conT"), self.name(name, "mkNameG_tc"));
        for a in &eq.args {
            lhs = app(app(self.lib("appT"), lhs), self.ty(a)?);
        }
        Ok(app(app(app(self.lib("tySynEqn"), self.nothing()), lhs), self.ty(&eq.rhs)?))
    }

    // ----- patterns -----

    fn pat(&self, p: &Pat) -> RR<Expr> {
        Ok(match p {
            Pat::Var(v, _) => app(self.lib("varP"), self.binder(v)),
            Pat::Wild(_) => self.lib("wildP"),
            Pat::Lit(l, _) => app(self.lib("litP"), self.lit(l)?),
            Pat::NegLit(Lit::Int(n), _) => app(self.lib("litP"), app(self.lib("integerL"), Expr::Lit(Lit::Int(format!("-{n}")), self.loc))),
            Pat::NegLit(Lit::Frac(s), _) => app(self.lib("litP"), app(self.lib("rationalL"), Expr::Lit(Lit::Frac(format!("-{s}")), self.loc))),
            Pat::Con(q, ps, _) => {
                let ps = ps.iter().map(|x| self.pat(x)).collect::<RR<Vec<_>>>()?;
                app(app(app(self.lib("conP"), self.name(q, "mkNameG_d")), self.list(Vec::new())), self.list(ps))
            }
            Pat::Rec { con, fields, .. } => {
                let fs = fields
                    .iter()
                    .map(|(f, p)| {
                        let p = match p {
                            Some(p) => self.pat(p)?,
                            None => app(self.lib("varP"), self.binder(&f.name)),
                        };
                        Ok(app(app(self.lib("fieldPat"), self.name(f, "mkNameG_v")), p))
                    })
                    .collect::<RR<Vec<_>>>()?;
                app(app(self.lib("recP"), self.name(con, "mkNameG_d")), self.list(fs))
            }
            Pat::Tuple(ps, _) => app(self.lib("tupP"), self.list(ps.iter().map(|x| self.pat(x)).collect::<RR<_>>()?)),
            Pat::List(ps, _) => app(self.lib("listP"), self.list(ps.iter().map(|x| self.pat(x)).collect::<RR<_>>()?)),
            Pat::As(v, x, _) => app(app(self.lib("asP"), self.binder(v)), self.pat(x)?),
            Pat::Lazy(x, _) => app(self.lib("tildeP"), self.pat(x)?),
            Pat::Bang(x, _) => app(self.lib("bangP"), self.pat(x)?),
            Pat::Sig(x, t, _) => app(app(self.lib("sigP"), self.pat(x)?), self.ty(t)?),
            Pat::View(e, x, _) => app(app(self.lib("viewP"), self.exp(e)?), self.pat(x)?),
            Pat::PatSyn(_, x, _, _) => self.pat(x)?,
            Pat::Splice(e, _) => (**e).clone(),
            _ => return self.err("this pattern"),
        })
    }

    // ----- types -----

    fn ty(&self, t: &Type) -> RR<Expr> {
        Ok(match t {
            Type::Var(v, _) => app(self.lib("varT"), self.binder(v)),
            Type::Con(q, _) => match (q.qual.as_deref(), q.name.as_str()) {
                (_, "->") => self.lib("arrowT"),
                (_, "[]") => self.lib("listT"),
                (_, "()") => app(self.lib("tupleT"), Expr::Lit(Lit::Int("0".into()), self.loc)),
                (_, "~") => self.lib("equalityT"),
                (_, "*") => self.lib("starK"),
                (Some("GHC.Types" | "Builtin"), "Type") => self.lib("starK"),
                (Some("GHC.Types" | "Builtin"), "Constraint") => self.lib("constraintK"),
                (_, "'[]") => self.lib("promotedNilT"),
                (_, "':") => self.lib("promotedConsT"),
                (_, n) if n.starts_with('\'') => {
                    let bare = QName { qual: q.qual.clone(), name: n[1..].to_string() };
                    app(self.lib("promotedT"), self.name(&bare, "mkNameG_d"))
                }
                _ => app(self.lib("conT"), self.name(q, "mkNameG_tc")),
            },
            Type::App(f, a) => app(app(self.lib("appT"), self.ty(f)?), self.ty(a)?),
            Type::Fun(a, b) => app(app(self.lib("appT"), app(app(self.lib("appT"), self.lib("arrowT")), self.ty(a)?)), self.ty(b)?),
            Type::MultFun(m, a, b) => app(
                app(
                    self.lib("appT"),
                    app(
                        app(self.lib("appT"), app(app(self.lib("appT"), self.lib("mulArrowT")), self.ty(m)?)),
                        self.ty(a)?,
                    ),
                ),
                self.ty(b)?,
            ),
            Type::List(e, _) => app(app(self.lib("appT"), self.lib("listT")), self.ty(e)?),
            Type::Tuple(ts, _) => {
                let mut acc = app(self.lib("tupleT"), Expr::Lit(Lit::Int(ts.len().to_string()), self.loc));
                for x in ts {
                    acc = app(app(self.lib("appT"), acc), self.ty(x)?);
                }
                acc
            }
            Type::Forall { binders, body, .. } => {
                let tvs = self.spec_tvs(binders)?;
                let (cxt, inner) = match body.as_ref() {
                    Type::Qual(c, b) => (c.iter().map(|x| self.ty(x)).collect::<RR<Vec<_>>>()?, b.as_ref()),
                    other => (Vec::new(), other),
                };
                app(app(app(self.lib("forallT"), self.list(tvs)), app(self.lib("cxt"), self.list(cxt))), self.ty(inner)?)
            }
            Type::Qual(c, b) => {
                let cxt = c.iter().map(|x| self.ty(x)).collect::<RR<Vec<_>>>()?;
                app(app(app(self.lib("forallT"), self.list(Vec::new())), app(self.lib("cxt"), self.list(cxt))), self.ty(b)?)
            }
            Type::Sig(x, k) => app(app(self.lib("sigT"), self.ty(x)?), self.ty(k)?),
            Type::Lit(Lit::Int(n), _) => app(self.lib("litT"), app(self.lib("numTyLit"), Expr::Lit(Lit::Int(n.clone()), self.loc))),
            Type::Lit(Lit::Str(s), _) => app(self.lib("litT"), app(self.lib("strTyLit"), self.str(s))),
            Type::Wild(_) => self.lib("wildCardT"),
            Type::Splice(e, _) => (**e).clone(),
            _ => return self.err("this type"),
        })
    }
}

/// The variables a quoted expression binds anywhere in it (renamed, so each is unique).
fn bound_in_expr(e: &Expr, out: &mut HashSet<String>) {
    let mut found: Vec<String> = Vec::new();
    expr_binders(e, &mut found);
    out.extend(found);
}

fn bound_in_decls(ds: &[Decl], out: &mut HashSet<String>) {
    let mut found: Vec<String> = Vec::new();
    collect_decls(ds, &mut found);
    out.extend(found);
}

fn collect_decls(ds: &[Decl], out: &mut Vec<String>) {
    for d in ds {
        match d {
            Decl::Fun { name, clauses, .. } => {
                out.push(name.clone());
                for c in clauses {
                    c.pats.iter().for_each(|p| pat_binders(p, out));
                    rhs_binders(&c.rhs, out);
                }
            }
            Decl::PatBind { pat, rhs, .. } => {
                pat_binders(pat, out);
                rhs_binders(rhs, out);
            }
            Decl::MultBind { decl, .. } => collect_decls(std::slice::from_ref(decl.as_ref()), out),
            Decl::Data(dd) => {
                for c in &dd.cons {
                    if let ConFields::Record(groups) = &c.fields {
                        for (ns, _) in groups {
                            for n in ns {
                                out.push(super::iface::field_label(n).to_string());
                            }
                        }
                    }
                }
            }
            Decl::Class(cd) => {
                for sub in &cd.decls {
                    if let Decl::Sig { names, .. } = sub {
                        out.extend(names.iter().cloned());
                    }
                }
                collect_decls(&cd.decls, out);
            }
            Decl::Instance(id) => collect_decls(&id.decls, out),
            Decl::IPBind { expr, .. } => expr_binders(expr, out),
            Decl::Many(inner) => collect_decls(inner, out),
            _ => {}
        }
    }
}

fn rhs_binders(r: &Rhs, out: &mut Vec<String>) {
    collect_decls(&r.wheres, out);
    match &r.body {
        Body::Plain(e) => expr_binders(e, out),
        Body::Guarded(alts) => {
            for (g, e) in alts {
                stmts_binders(g, out);
                expr_binders(e, out);
            }
        }
    }
}

fn stmts_binders(ss: &[Stmt], out: &mut Vec<String>) {
    for s in ss {
        match s {
            Stmt::Bind { pat, expr, .. } => {
                pat_binders(pat, out);
                expr_binders(expr, out);
            }
            Stmt::Let { decls, .. } => collect_decls(decls, out),
            Stmt::Expr { expr, .. } => expr_binders(expr, out),
        }
    }
}

fn expr_binders(e: &Expr, out: &mut Vec<String>) {
    match e {
        Expr::Lam(ps, b, _) => {
            ps.iter().for_each(|p| pat_binders(p, out));
            expr_binders(b, out);
        }
        Expr::Let(ds, b, _) => {
            collect_decls(ds, out);
            expr_binders(b, out);
        }
        Expr::Case(s, alts, _) => {
            expr_binders(s, out);
            for a in alts {
                pat_binders(&a.pat, out);
                rhs_binders(&a.rhs, out);
            }
        }
        Expr::LamCase(alts, _) => {
            for a in alts {
                pat_binders(&a.pat, out);
                rhs_binders(&a.rhs, out);
            }
        }
        Expr::Do(ss, _) | Expr::QDo(_, ss, _) => stmts_binders(ss, out),
        Expr::ListComp(b, branches, _) => {
            expr_binders(b, out);
            branches.iter().for_each(|ss| stmts_binders(ss, out));
        }
        Expr::MultiIf(alts, _) => {
            for (g, x) in alts {
                stmts_binders(g, out);
                expr_binders(x, out);
            }
        }
        Expr::App(a, b) => {
            expr_binders(a, out);
            expr_binders(b, out);
        }
        Expr::If(a, b, c, _) => {
            expr_binders(a, out);
            expr_binders(b, out);
            expr_binders(c, out);
        }
        Expr::Tuple(xs, _) => xs.iter().flatten().for_each(|x| expr_binders(x, out)),
        Expr::List(xs, _) => xs.iter().for_each(|x| expr_binders(x, out)),
        Expr::Sig(x, _, _) | Expr::TyApp(x, _, _) | Expr::LeftSection(x, _, _) | Expr::RightSection(_, x, _) => expr_binders(x, out),
        Expr::RecCon { fields, .. } => {
            for (_, v) in fields {
                if let Some(v) = v {
                    expr_binders(v, out);
                }
            }
        }
        Expr::RecUpd(r, fields, _) => {
            expr_binders(r, out);
            for (_, v) in fields {
                if let Some(v) = v {
                    expr_binders(v, out);
                }
            }
        }
        Expr::ArithSeq { from, then, to, .. } => {
            expr_binders(from, out);
            if let Some(t) = then {
                expr_binders(t, out);
            }
            if let Some(u) = to {
                expr_binders(u, out);
            }
        }
        _ => {}
    }
}

fn pat_binders(p: &Pat, out: &mut Vec<String>) {
    match p {
        Pat::Var(v, _) => out.push(v.clone()),
        Pat::As(v, x, _) => {
            out.push(v.clone());
            pat_binders(x, out);
        }
        Pat::Con(_, ps, _) | Pat::Tuple(ps, _) | Pat::List(ps, _) | Pat::Or(ps, _) => {
            ps.iter().for_each(|x| pat_binders(x, out))
        }
        Pat::Rec { fields, .. } => {
            for (f, p) in fields {
                match p {
                    Some(p) => pat_binders(p, out),
                    None => out.push(f.name.clone()),
                }
            }
        }
        Pat::Lazy(x, _) | Pat::Bang(x, _) | Pat::Sig(x, _, _) | Pat::View(_, x, _) | Pat::PatSyn(_, x, _, _) => pat_binders(x, out),
        _ => {}
    }
}

/// Whether a data type is a data instance's representation type (see the parser's
/// `data_instance`).
fn is_data_rep(name: &str) -> bool {
    name.starts_with("R:")
}
