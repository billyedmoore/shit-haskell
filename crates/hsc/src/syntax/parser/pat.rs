//! Patterns are parsed as expressions and converted here.

use super::{PResult, ParseError, Parser};
use crate::syntax::ast::*;

impl Parser {
    pub(super) fn expr_to_pat(&self, e: Expr) -> PResult<Pat> {
        Ok(match e {
            Expr::Var(q, loc) => {
                if q.qual.is_some() {
                    return self.err("qualified name in binding position");
                }
                Pat::Var(q.name, loc)
            }
            Expr::Wild(loc) => Pat::Wild(loc),
            Expr::Con(q, loc) => Pat::Con(q, Vec::new(), loc),
            Expr::Lit(l, loc) => {
                if matches!(l, Lit::Prim(crate::syntax::token::PrimLit::Str(_))) {
                    return Err(ParseError {
                        line: loc.line,
                        col: loc.col,
                        msg: "Illegal unboxed string literal in pattern".into(),
                    });
                }
                Pat::Lit(l, loc)
            }
            Expr::App(..) | Expr::TyApp(..) => {
                enum SpineArg {
                    Val(Expr),
                    Ty(Type, Loc),
                }
                let mut args = Vec::new();
                let mut head = e;
                loop {
                    match head {
                        Expr::App(f, a) => {
                            args.push(SpineArg::Val(*a));
                            head = *f;
                        }
                        Expr::TyApp(f, t, tloc) => {
                            args.push(SpineArg::Ty(t, tloc));
                            head = *f;
                        }
                        other => {
                            head = other;
                            break;
                        }
                    }
                }
                args.reverse();
                let all_val = args.iter().all(|a| matches!(a, SpineArg::Val(_)));
                if all_val {
                    if let Expr::Var(q, loc) = &head {
                        if q.qual.is_none() && q.name == crate::th::QUASI_QUOTE && args.len() == 2 {
                            let loc = *loc;
                            let mut it = args.into_iter().map(|a| match a {
                                SpineArg::Val(e) => e,
                                SpineArg::Ty(..) => unreachable!(),
                            });
                            let quoter = it.next().expect("quoter");
                            let text = it.next().expect("text");
                            let quote_pat = Expr::Var(
                                QName { qual: Some("%G:GHC.Internal.TH.Quote".into()), name: "quotePat".into() },
                                loc,
                            );
                            let body = Expr::App(Box::new(Expr::App(Box::new(quote_pat), Box::new(quoter))), Box::new(text));
                            return Ok(Pat::Splice(Box::new(body), loc));
                        }
                    }
                }
                match head {
                    Expr::Con(q, loc) => {
                        let mut pats = Vec::with_capacity(args.len());
                        for a in args {
                            match a {
                                SpineArg::Val(x) => pats.push(self.expr_to_pat(x)?),
                                SpineArg::Ty(t, tloc) => {
                                    if !self.exts.is_on("TypeApplications")
                                        && !self.exts.is_on("TypeAbstractions")
                                    {
                                        return Err(ParseError {
                                            line: tloc.line,
                                            col: tloc.col,
                                            msg: "A type argument in a pattern requires TypeApplications".into(),
                                        });
                                    }
                                    pats.push(Pat::TyArg(t, tloc));
                                }
                            }
                        }
                        Pat::Con(q, pats, loc)
                    }
                    // The tuple constructor in prefix form, `(,) a b`: the tuple pattern.
                    Expr::Tuple(elems, loc) if all_val && elems.iter().all(Option::is_none) && elems.len() == args.len() => {
                        let mut pats = Vec::with_capacity(args.len());
                        for a in args {
                            if let SpineArg::Val(x) = a {
                                pats.push(self.expr_to_pat(x)?);
                            }
                        }
                        Pat::Tuple(pats, loc)
                    }
                    _ => return self.err("parse error in pattern"),
                }
            }
            Expr::Tuple(elems, loc) => {
                let mut pats = Vec::with_capacity(elems.len());
                for el in elems {
                    match el {
                        Some(x) => pats.push(self.expr_to_pat(x)?),
                        None => return self.err("tuple section in pattern"),
                    }
                }
                Pat::Tuple(pats, loc)
            }
            Expr::List(elems, loc) => {
                let mut pats = Vec::with_capacity(elems.len());
                for x in elems {
                    pats.push(self.expr_to_pat(x)?);
                }
                Pat::List(pats, loc)
            }
            Expr::AsPat(name, inner, loc) => Pat::As(name, Box::new(self.expr_to_pat(*inner)?), loc),
            Expr::LazyPat(inner, loc) => Pat::Lazy(Box::new(self.expr_to_pat(*inner)?), loc),
            Expr::ViewPat(f, inner, loc) => {
                if !self.exts.is_on("ViewPatterns") {
                    return Err(ParseError {
                        line: loc.line,
                        col: loc.col,
                        msg: "Illegal view pattern\nUse ViewPatterns to enable view patterns.".into(),
                    });
                }
                Pat::View(f, Box::new(self.expr_to_pat(*inner)?), loc)
            }
            Expr::OrPat(alts, loc) => {
                if !self.exts.is_on("OrPatterns") {
                    return Err(ParseError {
                        line: loc.line,
                        col: loc.col,
                        msg: "Illegal or-pattern\nEnable OrPatterns to use or-patterns.".into(),
                    });
                }
                let mut pats = Vec::with_capacity(alts.len());
                for alt in alts {
                    pats.push(self.expr_to_pat(alt)?);
                }
                Pat::Or(pats, loc)
            }
            Expr::BangPat(inner, loc) => {
                if !self.exts.is_on("BangPatterns") {
                    return Err(ParseError {
                        line: loc.line,
                        col: loc.col,
                        msg: "Illegal bang pattern\nEnable BangPatterns to use ‘!’ in a pattern.".into(),
                    });
                }
                Pat::Bang(Box::new(self.expr_to_pat(*inner)?), loc)
            }
            Expr::Sig(inner, ty, loc) => {
                if !self.exts.is_on("ScopedTypeVariables") {
                    let start = inner.loc();
                    return Err(ParseError {
                        line: start.line,
                        col: start.col,
                        msg: "A type signature in a pattern requires ScopedTypeVariables".into(),
                    });
                }
                Pat::Sig(Box::new(self.expr_to_pat(*inner)?), ty, loc)
            }
            Expr::EmbType(ty, loc) => Pat::EmbType(ty, loc),
            Expr::RecCon {
                con,
                fields,
                dotdot,
                loc,
            } => {
                let mut out = Vec::with_capacity(fields.len());
                for (f, v) in fields {
                    let p = match v {
                        Some(x) => Some(self.expr_to_pat(x)?),
                        None => None,
                    };
                    out.push((f, p));
                }
                Pat::Rec {
                    con,
                    fields: out,
                    dotdot,
                    loc,
                }
            }
            Expr::OpChain(items, loc) => {
                // NPlusKPatterns: `n + k` desugars to a lazy tuple view pattern
                // `(\x -> (x >= k, x - k)) -> (True, n)` using in-scope `(>=)` and `(-)`
                // under RebindableSyntax or Prelude ones otherwise.
                if self.exts.is_on("NPlusKPatterns") && items.len() == 3 {
                    if let (
                        OpItem::Operand(Expr::Var(q, vloc)),
                        OpItem::Op(op, _),
                        OpItem::Operand(Expr::Lit(Lit::Int(k), kloc)),
                    ) = (&items[0], &items[1], &items[2])
                    {
                        if q.qual.is_none() && op.qual.is_none() && op.name == "+" {
                            let x = "npk%x".to_string();
                            let ge = if self.exts.is_on("RebindableSyntax") {
                                QName::unqual(">=")
                            } else {
                                QName { qual: Some("%G:GHC.Classes".into()), name: ">=".into() }
                            };
                            let sub = if self.exts.is_on("RebindableSyntax") {
                                QName::unqual("-")
                            } else {
                                QName { qual: Some("%Base".into()), name: "-".into() }
                            };
                            let cmp = Expr::App(
                                Box::new(Expr::App(
                                    Box::new(Expr::Var(ge, loc)),
                                    Box::new(Expr::Var(QName::unqual(x.clone()), loc)),
                                )),
                                Box::new(Expr::Lit(Lit::Int(k.clone()), *kloc)),
                            );
                            let diff = Expr::App(
                                Box::new(Expr::App(
                                    Box::new(Expr::Var(sub, loc)),
                                    Box::new(Expr::Var(QName::unqual(x.clone()), loc)),
                                )),
                                Box::new(Expr::Lit(Lit::Int(k.clone()), *kloc)),
                            );
                            let test = Expr::Lam(
                                vec![Pat::Var(x, loc)],
                                Box::new(Expr::Tuple(vec![Some(cmp), Some(diff)], loc)),
                                loc,
                            );
                            let true_con = QName { qual: Some("%G:GHC.Types".into()), name: "True".into() };
                            return Ok(Pat::View(
                                Box::new(test),
                                Box::new(Pat::Tuple(
                                    vec![Pat::Con(true_con, Vec::new(), loc), Pat::Var(q.name.clone(), *vloc)],
                                    loc,
                                )),
                                loc,
                            ));
                        }
                    }
                }
                let mut out: Vec<PatOpItem> = Vec::with_capacity(items.len());
                let mut iter = items.into_iter();
                while let Some(item) = iter.next() {
                    match item {
                        OpItem::Operand(x) => out.push(PatOpItem::Operand(self.expr_to_pat(x)?)),
                        OpItem::Op(q, l) => out.push(PatOpItem::Op(q, l)),
                        OpItem::Neg(l) => match iter.next() {
                            Some(OpItem::Operand(Expr::Lit(lit, _))) => {
                                out.push(PatOpItem::Operand(Pat::NegLit(lit, l)));
                            }
                            _ => return self.err("parse error in pattern"),
                        },
                    }
                }
                if out.len() == 1 {
                    if let Some(PatOpItem::Operand(p)) = out.pop() {
                        return Ok(p);
                    }
                }
                Pat::OpChain(out, loc)
            }
            Expr::Splice(false, body, loc) => Pat::Splice(body, loc),
            Expr::Splice(true, _, loc) => {
                return Err(ParseError {
                    line: loc.line,
                    col: loc.col,
                    msg: "Typed splices are not allowed in patterns".into(),
                });
            }
            _ => return self.err("parse error in pattern"),
        })
    }
}
