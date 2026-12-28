//! The module cache: what checking a module adds to the compiler's state (its interface, its
//! Core, and its part of the type environment), saved on disk so that a later compilation with
//! the same compiler loads it instead of parsing, renaming and checking the module again.
//!
//! An entry is found by the module's source and flags; it records the keys of the modules it
//! was checked against, and is used only when those modules have the same keys now (see
//! `Driver::load`). Entries live in `~/.cache/hsc/modules/<compiler>/`; the directories of other
//! compiler builds are removed, so the cache holds the entries of the latest builds only.

use crate::fx::{FxHashMap, FxHashSet};
use std::collections::{BTreeMap, HashMap};
use std::rc::Rc;

use crate::core::{Alt, Core, Lit as CLit, TopBind};
use crate::rename::iface::{EntKind, Entity, GName, Iface, PatSynDef, Trust};
use crate::syntax::ast::*;
use crate::syntax::token::PrimLit;
use crate::tc::env::{ClassInfo, DataCon, Env, EnvMap, FamEqn, FamilyInfo, InstInfo, OverlapMode, Synonym, TyConInfo};
use crate::tc::kinds::Kind;
use crate::tc::types::{Pred, Scheme, Ty};

// ----- binary encoding -------------------------------------------------------------------

/// The bytes being written; `ok` turns false when a value cannot be encoded (the entry is then
/// not saved).
pub struct W {
    pub out: Vec<u8>,
    pub ok: bool,
    shared_types: bool,
    type_ids: FxHashMap<*const Ty, u32>,
    // Keep registered allocations alive: a later value must not reuse an old address.
    types: Vec<Rc<Ty>>,
}

pub struct R<'a> {
    bytes: &'a [u8],
    pos: usize,
    types: Vec<Rc<Ty>>,
}

impl W {
    fn new(out: Vec<u8>, shared_types: bool) -> Self {
        Self { out, ok: true, shared_types, type_ids: FxHashMap::default(), types: Vec::new() }
    }

    fn u8(&mut self, b: u8) {
        self.out.push(b);
    }
}

impl R<'_> {
    fn u8(&mut self) -> Option<u8> {
        let b = *self.bytes.get(self.pos)?;
        self.pos += 1;
        Some(b)
    }

    fn take(&mut self, n: usize) -> Option<&[u8]> {
        let s = self.bytes.get(self.pos..self.pos + n)?;
        self.pos += n;
        Some(s)
    }
}

impl<'a> R<'a> {
    fn new(bytes: &'a [u8]) -> Self {
        Self { bytes, pos: 0, types: Vec::new() }
    }
}

pub trait Bin: Sized {
    fn put(&self, w: &mut W);
    fn get(r: &mut R) -> Option<Self>;
}

impl Bin for u8 {
    fn put(&self, w: &mut W) {
        w.u8(*self);
    }
    fn get(r: &mut R) -> Option<Self> {
        r.u8()
    }
}

impl Bin for u64 {
    fn put(&self, w: &mut W) {
        w.out.extend_from_slice(&self.to_le_bytes());
    }
    fn get(r: &mut R) -> Option<Self> {
        Some(u64::from_le_bytes(r.take(8)?.try_into().ok()?))
    }
}

impl Bin for u32 {
    fn put(&self, w: &mut W) {
        w.out.extend_from_slice(&self.to_le_bytes());
    }
    fn get(r: &mut R) -> Option<Self> {
        Some(u32::from_le_bytes(r.take(4)?.try_into().ok()?))
    }
}

impl Bin for i64 {
    fn put(&self, w: &mut W) {
        (*self as u64).put(w);
    }
    fn get(r: &mut R) -> Option<Self> {
        Some(u64::get(r)? as i64)
    }
}

impl Bin for usize {
    fn put(&self, w: &mut W) {
        (*self as u64).put(w);
    }
    fn get(r: &mut R) -> Option<Self> {
        Some(u64::get(r)? as usize)
    }
}

impl Bin for f64 {
    fn put(&self, w: &mut W) {
        self.to_bits().put(w);
    }
    fn get(r: &mut R) -> Option<Self> {
        Some(f64::from_bits(u64::get(r)?))
    }
}

impl Bin for bool {
    fn put(&self, w: &mut W) {
        w.u8(*self as u8);
    }
    fn get(r: &mut R) -> Option<Self> {
        Some(r.u8()? != 0)
    }
}

impl Bin for char {
    fn put(&self, w: &mut W) {
        (*self as u32).put(w);
    }
    fn get(r: &mut R) -> Option<Self> {
        char::from_u32(u32::get(r)?)
    }
}

impl Bin for String {
    fn put(&self, w: &mut W) {
        (self.len() as u32).put(w);
        w.out.extend_from_slice(self.as_bytes());
    }
    fn get(r: &mut R) -> Option<Self> {
        let n = u32::get(r)? as usize;
        String::from_utf8(r.take(n)?.to_vec()).ok()
    }
}

impl<T: Bin> Bin for Vec<T> {
    fn put(&self, w: &mut W) {
        (self.len() as u32).put(w);
        for x in self {
            x.put(w);
        }
    }
    fn get(r: &mut R) -> Option<Self> {
        let n = u32::get(r)? as usize;
        let mut v = Vec::with_capacity(n.min(1 << 16));
        for _ in 0..n {
            v.push(T::get(r)?);
        }
        Some(v)
    }
}

impl<T: Bin> Bin for Option<T> {
    fn put(&self, w: &mut W) {
        match self {
            None => w.u8(0),
            Some(x) => {
                w.u8(1);
                x.put(w);
            }
        }
    }
    fn get(r: &mut R) -> Option<Self> {
        match r.u8()? {
            0 => Some(None),
            1 => Some(Some(T::get(r)?)),
            _ => None,
        }
    }
}

impl Bin for Rc<Ty> {
    fn put(&self, w: &mut W) {
        // ABI fingerprints describe the type, independently of allocation/sharing.
        if !w.shared_types {
            (**self).put(w);
            return;
        }
        let pointer = Rc::as_ptr(self);
        if let Some(&id) = w.type_ids.get(&pointer) {
            w.u8(1);
            id.put(w);
            return;
        }
        w.u8(0);
        (**self).put(w);
        // IDs are postorder on both sides. Only completed nodes may be referenced.
        let Ok(id) = u32::try_from(w.types.len()) else { w.ok = false; return };
        w.type_ids.insert(pointer, id);
        w.types.push(self.clone());
    }
    fn get(r: &mut R) -> Option<Self> {
        match r.u8()? {
            0 => {
                let ty = Rc::new(Ty::get(r)?);
                u32::try_from(r.types.len()).ok()?;
                r.types.push(ty.clone());
                Some(ty)
            }
            1 => {
                let id = u32::get(r)?;
                r.types.get(id as usize).cloned()
            }
            _ => None,
        }
    }
}

// Kinds retain the same structural encoding as boxed arrows; type-node IDs are separate.
impl Bin for Rc<Kind> {
    fn put(&self, w: &mut W) {
        (**self).put(w);
    }
    fn get(r: &mut R) -> Option<Self> {
        Some(Rc::new(Kind::get(r)?))
    }
}

impl<T: Bin> Bin for Box<T> {
    fn put(&self, w: &mut W) {
        (**self).put(w);
    }
    fn get(r: &mut R) -> Option<Self> {
        Some(Box::new(T::get(r)?))
    }
}

impl<A: Bin, B: Bin> Bin for (A, B) {
    fn put(&self, w: &mut W) {
        self.0.put(w);
        self.1.put(w);
    }
    fn get(r: &mut R) -> Option<Self> {
        Some((A::get(r)?, B::get(r)?))
    }
}

impl<A: Bin, B: Bin, C: Bin> Bin for (A, B, C) {
    fn put(&self, w: &mut W) {
        self.0.put(w);
        self.1.put(w);
        self.2.put(w);
    }
    fn get(r: &mut R) -> Option<Self> {
        Some((A::get(r)?, B::get(r)?, C::get(r)?))
    }
}

impl<K: Bin + std::hash::Hash + Eq, V: Bin> Bin for HashMap<K, V> {
    fn put(&self, w: &mut W) {
        (self.len() as u32).put(w);
        for (k, v) in self {
            k.put(w);
            v.put(w);
        }
    }
    fn get(r: &mut R) -> Option<Self> {
        let n = u32::get(r)? as usize;
        let mut m = HashMap::with_capacity(n.min(1 << 16));
        for _ in 0..n {
            let k = K::get(r)?;
            m.insert(k, V::get(r)?);
        }
        Some(m)
    }
}

impl<K: Bin + Ord, V: Bin> Bin for BTreeMap<K, V> {
    fn put(&self, w: &mut W) {
        (self.len() as u32).put(w);
        for (k, v) in self {
            k.put(w);
            v.put(w);
        }
    }
    fn get(r: &mut R) -> Option<Self> {
        let n = u32::get(r)? as usize;
        let mut m = BTreeMap::new();
        for _ in 0..n {
            let k = K::get(r)?;
            m.insert(k, V::get(r)?);
        }
        Some(m)
    }
}

/// A struct, field by field.
macro_rules! bin_struct {
    ($t:ty { $($f:ident),* $(,)? }) => {
        impl Bin for $t {
            fn put(&self, w: &mut W) {
                $( self.$f.put(w); )*
            }
            fn get(r: &mut R) -> Option<Self> {
                Some(Self { $( $f: Bin::get(r)?, )* })
            }
        }
    };
}

/// An enum, by a tag per variant (unit, tuple or struct variants).
macro_rules! bin_enum {
    ($t:ident { $( $tag:literal => $v:ident $( ( $($a:ident),* ) )? $( { $($fa:ident),* } )? ),* $(,)? }) => {
        impl Bin for $t {
            #[allow(unused_variables)]
            fn put(&self, w: &mut W) {
                match self {
                    $( $t::$v $( ( $($a),* ) )? $( { $($fa),* } )? => {
                        w.u8($tag);
                        $( $( $a.put(w); )* )?
                        $( $( $fa.put(w); )* )?
                    } )*
                }
            }
            fn get(r: &mut R) -> Option<Self> {
                match r.u8()? {
                    $( $tag => Some($t::$v $( ( $( { let $a = Bin::get(r)?; $a } ),* ) )? $( { $( $fa: Bin::get(r)? ),* } )? ), )*
                    _ => None,
                }
            }
        }
    };
}

// ----- the types the cache holds ---------------------------------------------------------

bin_struct!(Loc { line, col });
bin_struct!(QName { qual, name });
bin_enum!(PrimLit {
    0 => Int(a), 1 => Word(a), 2 => Float(a), 3 => Double(a), 4 => Char(a), 5 => Str(a),
    6 => Int8(a), 7 => Word8(a), 8 => Int16(a), 9 => Word16(a),
    10 => Int32(a), 11 => Word32(a), 12 => Int64(a), 13 => Word64(a)
});
bin_enum!(Lit { 0 => Prim(a), 1 => Int(a), 2 => Frac(a), 3 => Char(a), 4 => Str(a) });
bin_struct!(TyVarBind { name, kind, inferred });
bin_enum!(Type {
    0 => Var(a, b), 1 => Con(a, b), 2 => App(a, b), 3 => Fun(a, b), 4 => List(a, b), 5 => Tuple(a, b),
    6 => Forall { binders, body, parenthesized, visible }, 7 => Qual(a, b), 8 => Sig(a, b), 9 => OpChain(a, b), 10 => Lit(a, b), 11 => Wild(a),
    12 => Splice(a, b), 13 => MultFun(a, b, c),
});
bin_enum!(TypeOpItem { 0 => Operand(a), 1 => Op(a, b) });
bin_enum!(Pat {
    0 => Var(a, b), 1 => Wild(a), 2 => Lit(a, b), 3 => NegLit(a, b), 4 => Con(a, b, c),
    5 => Rec { con, fields, dotdot, loc }, 6 => Tuple(a, b), 7 => List(a, b), 8 => As(a, b, c),
    9 => Lazy(a, b), 10 => Bang(a, b), 11 => Sig(a, b, c), 12 => View(a, b, c), 13 => OpChain(a, b),
    14 => Splice(a, b), 15 => TyArg(a, b), 16 => Or(a, b), 17 => EmbType(a, b), 18 => PatSyn(a, b, c, d),
});
bin_enum!(PatOpItem { 0 => Operand(a), 1 => Op(a, b) });

/// View patterns of exported pattern synonyms keep their renamed view expression.
/// Forms needing local declarations/statements or TH remain uncacheable.
impl Bin for Expr {
    fn put(&self, w: &mut W) {
        match self {
            Expr::Var(a, b) => { w.u8(0); a.put(w); b.put(w); }
            Expr::Con(a, b) => { w.u8(1); a.put(w); b.put(w); }
            Expr::Lit(a, b) => { w.u8(2); a.put(w); b.put(w); }
            Expr::App(a, b) => { w.u8(3); a.put(w); b.put(w); }
            Expr::TyApp(a, b, c) => { w.u8(4); a.put(w); b.put(w); c.put(w); }
            Expr::OpChain(a, b) => { w.u8(5); a.put(w); b.put(w); }
            Expr::Lam(a, b, c) => { w.u8(6); a.put(w); b.put(w); c.put(w); }
            Expr::If(a, b, c, d) => { w.u8(7); a.put(w); b.put(w); c.put(w); d.put(w); }
            Expr::Tuple(a, b) => { w.u8(8); a.put(w); b.put(w); }
            Expr::List(a, b) => { w.u8(9); a.put(w); b.put(w); }
            Expr::LeftSection(a, b, c) => { w.u8(10); a.put(w); b.put(w); c.put(w); }
            Expr::RightSection(a, b, c) => { w.u8(11); a.put(w); b.put(w); c.put(w); }
            Expr::Sig(a, b, c) => { w.u8(12); a.put(w); b.put(w); c.put(w); }
            Expr::RecCon { con, fields, dotdot, loc } => { w.u8(13); con.put(w); fields.put(w); dotdot.put(w); loc.put(w); }
            Expr::RecUpd(a, b, c) => { w.u8(14); a.put(w); b.put(w); c.put(w); }
            Expr::EmbType(a, b) => { w.u8(15); a.put(w); b.put(w); }
            _ => w.ok = false,
        }
    }
    fn get(r: &mut R) -> Option<Self> {
        Some(match r.u8()? {
            0 => Expr::Var(Bin::get(r)?, Bin::get(r)?),
            1 => Expr::Con(Bin::get(r)?, Bin::get(r)?),
            2 => Expr::Lit(Bin::get(r)?, Bin::get(r)?),
            3 => Expr::App(Bin::get(r)?, Bin::get(r)?),
            4 => Expr::TyApp(Bin::get(r)?, Bin::get(r)?, Bin::get(r)?),
            5 => Expr::OpChain(Bin::get(r)?, Bin::get(r)?),
            6 => Expr::Lam(Bin::get(r)?, Bin::get(r)?, Bin::get(r)?),
            7 => Expr::If(Bin::get(r)?, Bin::get(r)?, Bin::get(r)?, Bin::get(r)?),
            8 => Expr::Tuple(Bin::get(r)?, Bin::get(r)?),
            9 => Expr::List(Bin::get(r)?, Bin::get(r)?),
            10 => Expr::LeftSection(Bin::get(r)?, Bin::get(r)?, Bin::get(r)?),
            11 => Expr::RightSection(Bin::get(r)?, Bin::get(r)?, Bin::get(r)?),
            12 => Expr::Sig(Bin::get(r)?, Bin::get(r)?, Bin::get(r)?),
            13 => Expr::RecCon { con: Bin::get(r)?, fields: Bin::get(r)?, dotdot: Bin::get(r)?, loc: Bin::get(r)? },
            14 => Expr::RecUpd(Bin::get(r)?, Bin::get(r)?, Bin::get(r)?),
            15 => Expr::EmbType(Bin::get(r)?, Bin::get(r)?),
            _ => return None,
        })
    }
}

bin_enum!(OpItem { 0 => Operand(a), 1 => Op(a, b), 2 => Neg(a) });

bin_struct!(Field { ty, strict, mult });
bin_enum!(ConFields { 0 => Positional(a), 1 => Record(a) });
bin_struct!(ConDecl { name, exist, context, fields, gadt_result, gadt_forall, infix, loc });
bin_enum!(Strategy { 0 => Stock, 1 => Newtype, 2 => Anyclass });
bin_struct!(Deriving { loc, strategy, classes, via });
impl Bin for DataDecl {
    fn put(&self, w: &mut W) {
        w.u8((self.newtype as u8) | ((self.type_data as u8) << 1));
        self.context.put(w);
        self.name.put(w);
        self.tyvars.put(w);
        self.kind_sig.put(w);
        self.erased_kind_variables.put(w);
        self.cons.put(w);
        self.deriving.put(w);
        self.loc.put(w);
    }
    fn get(r: &mut R) -> Option<Self> {
        let flags = r.u8()?;
        Some(Self {
            newtype: (flags & 1) != 0,
            type_data: (flags & 2) != 0,
            context: Bin::get(r)?,
            name: Bin::get(r)?,
            tyvars: Bin::get(r)?,
            kind_sig: Bin::get(r)?,
            erased_kind_variables: Bin::get(r)?,
            cons: Bin::get(r)?,
            deriving: Bin::get(r)?,
            loc: Bin::get(r)?,
        })
    }
}
bin_enum!(Assoc { 0 => Left, 1 => Right, 2 => None });

bin_struct!(GName { module, name });
bin_enum!(EntKind { 0 => PatSyn, 1 => Var, 2 => Con, 3 => Field, 4 => Method, 5 => TyCon, 6 => Class });
bin_struct!(Entity { kind, global, subs, fields });
bin_struct!(PatSynDef { params, names, pat, builder, arg_types });
bin_enum!(Trust { 0 => Safe, 1 => Trustworthy, 2 => SafeInferred, 3 => Unsafe });
bin_struct!(Iface { module, exports, fixities, patsyns, no_selectors, trust, deprecations });

bin_struct!(Pred { class, args });
bin_enum!(Ty {
    0 => Con(a), 1 => App(a, b), 2 => Meta(a), 3 => Skol(a, b), 4 => Gen(a), 5 => Qual(a, b), 6 => Bound(a), 7 => Forall(a, b, c),
    8 => ForallVis(a, b),
});
bin_struct!(Scheme { nvars, names, visible, preds, ty, lifted_vars });
bin_enum!(Kind { 0 => Star, 1 => Arr(a, b), 2 => Meta(a), 3 => Gen(a), 4 => Con(a), 5 => App(a, b), 6 => Forall(a, b), 7 => Bound(a) });
bin_struct!(TyConInfo { arity, cons, is_boot_abstract });
bin_struct!(DataCon { name, tycon, tag, arity, scheme, fields, newtype, strict, field_mults });
bin_struct!(Synonym { nparams, rhs });
bin_enum!(Minimal { 0 => Method(a, b), 1 => All(a), 2 => Any(a) });
bin_struct!(ClassInfo { name, nparams, supers, methods, defaults, default_schemes, dict_con, fundeps, minimal });
bin_enum!(OverlapMode { 0 => None, 1 => Overlappable, 2 => Overlapping, 3 => Overlaps, 4 => Incoherent });
bin_struct!(InstInfo { class, nvars, ctx, head, dict, kinds, var_kinds, is_safe_compiled, overlap, is_orphan });
bin_struct!(FamEqn { nvars, args, rhs, kinds, default, var_kinds, implicit_kinds });
bin_struct!(FamilyInfo { arity, data, closed, equations, injective, assoc_params, assoc_class });

bin_enum!(Role { 0 => Nominal, 1 => Representational, 2 => Phantom, 3 => Infer });
bin_enum!(CLit { 0 => Integer(a), 1 => Int(a), 2 => Double(a), 3 => Frac(a), 4 => Char(a), 5 => Str(a), 6 => Addr(a) });
bin_enum!(Core {
    0 => Var(a), 1 => Lit(a), 2 => App(a, b), 3 => Lam(a, b), 4 => Let(a, b), 5 => Case(a, b, c), 6 => Con(a, b), 7 => Prim(a, b), 8 => Fail(a),
});
bin_enum!(Alt { 0 => Con(a, b, c), 1 => Lit(a, b), 2 => Default(a) });
bin_struct!(TopBind { name, body });

// ----- what a module adds ----------------------------------------------------------------

/// What the environment had before a module was checked: enough to tell its additions.
pub struct Snapshot {
    instances: usize,
    complete_sets: usize,
    keys: [usize; 11],
    family_eqns: FxHashMap<String, usize>,
    /// A boot interface already declared some of this module's names and instances.
    owner: Option<String>,
    instance_dicts: Option<FxHashSet<String>>,
}

/// The additions a module made to the environment.
#[derive(Default)]
pub struct EnvDelta {
    pub data_decls: Vec<(String, (String, DataDecl))>,
    pub families: Vec<(String, FamilyInfo)>,
    /// Equations added to families of other modules (`type instance`).
    pub family_eqns: Vec<(String, Vec<FamEqn>)>,
    pub tycons: Vec<(String, TyConInfo)>,
    pub synonyms: Vec<(String, Synonym)>,
    pub datacons: Vec<(String, DataCon)>,
    pub classes: Vec<(String, ClassInfo)>,
    pub instances: Vec<InstInfo>,
    pub values: Vec<(String, Scheme)>,
    pub fields: Vec<(String, Vec<(String, usize)>)>,
    pub kinds: Vec<(String, Kind)>,
    pub tycon_roles: Vec<(String, Vec<Role>)>,
    pub complete_sets: Vec<(Vec<String>, Option<String>)>,
    pub patsyn_req: Vec<(String, Scheme)>,
}

bin_struct!(EnvDelta { data_decls, families, family_eqns, tycons, synonyms, datacons, classes, instances, values, fields, kinds, tycon_roles, complete_sets, patsyn_req });

pub fn snapshot(env: &Env, kinds: &EnvMap<Kind>) -> Snapshot {
    Snapshot {
        instances: env.instances.len(),
        complete_sets: env.complete_sets.len(),
        keys: [
            env.data_decls.mark(), env.families.mark(), env.tycons.mark(),
            env.synonyms.mark(), env.datacons.mark(), env.classes.mark(),
            env.values.mark(), env.fields.mark(), kinds.mark(),
            env.tycon_roles.mark(), env.patsyn_req.mark(),
        ],
        family_eqns: env.families.iter().map(|(n, f)| (n.clone(), f.equations.len())).collect(),
        owner: None,
        instance_dicts: None,
    }
}

/// Completing a boot interface replaces declarations as well as adding names. Instance
/// identities are remembered because replacement shifts their registration indices.
pub fn snapshot_boot(env: &Env, kinds: &EnvMap<Kind>, module: &str) -> Option<Snapshot> {
    if !boot_cacheable(env, module) { return None; }
    let mut s = snapshot(env, kinds);
    s.owner = Some(module.to_string());
    s.instance_dicts = Some(env.instances.iter().map(|i| i.dict.clone()).collect());
    Some(s)
}

/// Module components begin with an uppercase identifier. Operators may contain dots, so
/// splitting at the last dot would misclassify a global such as `A..+.`.
fn owned_by(module: &str, global: &str) -> bool {
    let Some(rest) = global.strip_prefix(module).and_then(|r| r.strip_prefix('.')) else { return false };
    !rest.split_once('.').is_some_and(|(component, _)| {
        component.chars().next().is_some_and(char::is_uppercase)
            && component.chars().all(|c| c.is_alphanumeric() || c == '_' || c == '\'')
    })
}

/// Equations from a SOURCE consumer are contextual state, not part of the declaring
/// module's interface. Keep that case uncached until equation ownership is tracked.
pub fn boot_cacheable(env: &Env, module: &str) -> bool {
    !env.families.iter().any(|(name, f)| owned_by(module, name) && !f.closed && !f.equations.is_empty())
}

/// The additions since the snapshot. Kinds are taken resolved (`resolve` prunes their metas).
pub fn delta(env: &Env, kinds: &EnvMap<Kind>, snap: &Snapshot, resolve: impl Fn(&Kind) -> Kind) -> EnvDelta {
    fn new<V: Clone>(m: &EnvMap<V>, since: usize, owner: Option<&str>) -> Vec<(String, V)> {
        let mut v: Vec<(String, V)> = m.added_since(since).map(|(k, v)| (k.clone(), v.clone())).collect();
        if let Some(module) = owner {
            v.extend(m.iter().filter(|(k, _)| owned_by(module, k)).map(|(k, v)| (k.clone(), v.clone())));
        }
        v.sort_by(|a, b| a.0.cmp(&b.0));
        v.dedup_by(|a, b| a.0 == b.0);
        v
    }
    let k = &snap.keys;
    let owner = snap.owner.as_deref();
    let mut family_eqns = Vec::new();
    for (name, f) in &env.families {
        // An owned family is replaced whole below, so its equations must not also append.
        if owner.is_some_and(|m| owned_by(m, name)) { continue; }
        if let Some(&before) = snap.family_eqns.get(name) {
            if f.equations.len() > before {
                family_eqns.push((name.clone(), f.equations[before..].to_vec()));
            }
        }
    }
    family_eqns.sort_by(|a, b| a.0.cmp(&b.0));
    EnvDelta {
        data_decls: new(&env.data_decls, k[0], owner),
        families: new(&env.families, k[1], owner),
        family_eqns,
        tycons: new(&env.tycons, k[2], owner),
        synonyms: new(&env.synonyms, k[3], owner),
        datacons: new(&env.datacons, k[4], owner),
        classes: new(&env.classes, k[5], owner),
        instances: match &snap.instance_dicts {
            Some(old) => env.instances.iter().filter(|i| owner.is_some_and(|m| owned_by(m, &i.dict)) || !old.contains(&i.dict)).cloned().collect(),
            None => env.instances.since(snap.instances.min(env.instances.len())).to_vec(),
        },
        values: new(&env.values, k[6], owner),
        fields: new(&env.fields, k[7], owner),
        kinds: new(kinds, k[8], owner).into_iter().map(|(n, kd)| (n, resolve(&kd))).collect(),
        tycon_roles: new(&env.tycon_roles, k[9], owner),
        complete_sets: env.complete_sets[snap.complete_sets.min(env.complete_sets.len())..].to_vec(),
        patsyn_req: new(&env.patsyn_req, k[10], owner),
    }
}

/// Puts a module's additions into the environment.
pub fn apply(env: &mut Env, kinds: &mut EnvMap<Kind>, d: EnvDelta) {
    env.data_decls.extend(d.data_decls);
    env.families.extend(d.families);
    for (name, eqns) in d.family_eqns {
        if let Some(f) = env.families.get_mut(&name) {
            f.equations.extend(eqns);
        }
    }
    env.tycons.extend(d.tycons);
    env.synonyms.extend(d.synonyms);
    env.datacons.extend(d.datacons);
    env.classes.extend(d.classes);
    env.instances.extend(d.instances);
    env.values.extend(d.values);
    env.fields.extend(d.fields);
    kinds.extend(d.kinds);
    env.tycon_roles.extend(d.tycon_roles);
    for cs in d.complete_sets {
        if !env.complete_sets.contains(&cs) {
            env.complete_sets.push(cs);
        }
    }
    env.patsyn_req.extend(d.patsyn_req);
}

// ----- entries ---------------------------------------------------------------------------

const MAGIC: &str = "hsc-module-cache 32";
const CORE_MAGIC: &str = "hsc-module-core 1";

/// Cached module metadata (everything needed to typecheck downstream modules without decoding
/// this module's Core bindings): dependency keys, interface, environment delta, warnings, and
/// the content hash of its immutable `.core` payload.
/// Core bindings are stored in a content-addressed `<core_hash>.core` file and decoded lazily in
/// parallel only when a build actually produces code or runs Template Haskell splices.
pub struct EntryMeta {
    /// The SOURCE interface present before completing this module, if any.
    pub boot_key: Option<String>,
    pub deps: Vec<(String, String)>,
    pub iface: Iface,
    pub env: EnvDelta,
    pub explicit_sigs: Vec<String>,
    /// Nonfatal diagnostics produced when checking this module.
    pub warnings: Vec<String>,
    /// `capi:` primitive names declared/emitted by this module, so cached loads still associate
    /// each primitive with this module's C compiler flags (`-optc` / `-I` / `-D`).
    pub capi_prims: Vec<String>,
    /// MD5 content hash of the companion `<core_hash>.core` payload.
    pub core_hash: String,
}

bin_struct!(EntryMeta { boot_key, deps, iface, env, explicit_sigs, warnings, capi_prims, core_hash });

/// Dictionary names are part of the interface consumed by SOURCE importers. Their
/// numbering can differ between a boot interface and its implementation. Include
/// the actual mapping, rather than assuming the source text fixes that numbering.
pub fn instance_key(env: &Env, module: &str, zonk: impl Fn(&Ty) -> Ty) -> String {
    let mut instances: Vec<_> = env
        .instances
        .for_module(module)
        .filter(|i| owned_by(module, &i.dict))
        .cloned()
        .collect();
    instances.sort_by(|a, b| a.dict.cmp(&b.dict));
    for i in &mut instances {
        i.head = i.head.iter().map(&zonk).collect();
        for p in &mut i.ctx { p.args = p.args.iter().map(&zonk).collect(); }
    }
    let mut w = W::new(Vec::new(), false);
    instances.put(&mut w);
    crate::driver::md5_hex(&w.out)
}

/// The directory of this compiler build's entries (created; other builds' directories removed
/// the first time).
pub fn dir() -> Option<std::path::PathBuf> {
    sub_dir("modules")
}

/// A compiler-versioned cache subdirectory (`~/.cache/hsc/<what>/<compiler_id>/`), created on
/// demand while pruning directories from older compiler builds beyond the two most recent.
pub fn sub_dir(what: &str) -> Option<std::path::PathBuf> {
    if std::env::var_os("HSC_NO_CACHE").is_some() {
        return None;
    }
    let base = crate::driver::cache_dir(what);
    let id = compiler_id()?;
    let d = base.join(&id);
    if !d.is_dir() {
        std::fs::create_dir_all(&d).ok()?;
        // The cache keeps the entries of the two latest compiler builds (the release and the
        // development build are used in turn), so that it does not grow without bound.
        if let Ok(rd) = std::fs::read_dir(&base) {
            let mut others: Vec<(std::time::SystemTime, std::path::PathBuf)> = rd
                .filter_map(|e| e.ok())
                .map(|e| e.path())
                .filter(|p| p.is_dir() && *p != d)
                .filter_map(|p| Some((std::fs::metadata(&p).ok()?.modified().ok()?, p)))
                .collect();
            others.sort();
            others.reverse();
            for (_, p) in others.into_iter().skip(1) {
                let _ = std::fs::remove_dir_all(p);
            }
        }
    }
    Some(d)
}

/// The identity of the running compiler: its executable's size and modification time.
fn compiler_id() -> Option<String> {
    let exe = std::env::current_exe().ok()?;
    let md = std::fs::metadata(&exe).ok()?;
    let mtime = md.modified().ok()?.duration_since(std::time::UNIX_EPOCH).ok()?.as_nanos();
    Some(crate::driver::md5_hex(format!("{}:{}:{}", exe.display(), md.len(), mtime).as_bytes()))
}

/// Content-addressed `.core` file path for a module cache entry (`<dir>/<core_hash>.core`).
pub fn core_path(dir: &std::path::Path, core_hash: &str) -> std::path::PathBuf {
    dir.join(format!("{core_hash}.core"))
}

/// Checks whether a content-addressed `.core` blob exists and is at least large enough to hold its header.
pub fn core_file_present(path: &std::path::Path) -> bool {
    std::fs::metadata(path).is_ok_and(|m| m.is_file() && m.len() >= CORE_MAGIC.len() as u64)
}

pub fn load_meta(path: &std::path::Path) -> Option<EntryMeta> {
    let bytes = std::fs::read(path).ok()?;
    let rest = bytes.strip_prefix(MAGIC.as_bytes())?;
    let mut r = R::new(rest);
    let e = EntryMeta::get(&mut r)?;
    (r.pos == rest.len()).then_some(e)
}

pub fn load_core(path: &std::path::Path) -> Option<Vec<TopBind>> {
    let bytes = std::fs::read(path).ok()?;
    let rest = bytes.strip_prefix(CORE_MAGIC.as_bytes())?;
    let mut r = R::new(rest);
    let binds = Vec::<TopBind>::get(&mut r)?;
    (r.pos == rest.len()).then_some(binds)
}

/// Atomically writes the content-addressed `<core_hash>.core` payload first and then the `.bin`
/// metadata entry referencing `core_hash`, eliminating crash-desync and concurrent TOCTOU races.
pub fn save_split(meta_path: &std::path::Path, meta: &mut EntryMeta, binds: &[TopBind]) {
    static SEQ: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);
    let Some(dir) = meta_path.parent() else {
        return;
    };
    let mut wc = W::new(CORE_MAGIC.as_bytes().to_vec(), false);
    (binds.len() as u32).put(&mut wc);
    for b in binds {
        b.put(&mut wc);
    }
    if !wc.ok {
        return;
    }
    let core_hash = crate::driver::md5_hex(&wc.out);
    meta.core_hash = core_hash.clone();
    let mut wm = W::new(MAGIC.as_bytes().to_vec(), true);
    meta.put(&mut wm);
    if !wm.ok {
        return;
    }
    let pid = std::process::id();
    let seq = SEQ.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
    let cp = core_path(dir, &core_hash);
    if !core_file_present(&cp) {
        let tmp_core = dir.join(format!("{core_hash}.core.tmp{pid}_{seq}"));
        if std::fs::write(&tmp_core, &wc.out).is_err() || std::fs::rename(&tmp_core, &cp).is_err() {
            let _ = std::fs::remove_file(&tmp_core);
            return;
        }
    }
    let tmp_meta = meta_path.with_extension(format!("tmp{pid}_{seq}"));
    if std::fs::write(&tmp_meta, &wm.out).is_err() || std::fs::rename(&tmp_meta, meta_path).is_err() {
        let _ = std::fs::remove_file(&tmp_meta);
    }
}

const CORE_OPT_MAGIC: &str = "hsc-core-opt 18";

/// Directory for cached pre-simplified package Core snapshots, or `None` when caching is disabled.
pub fn core_opt_dir() -> Option<std::path::PathBuf> {
    if std::env::var_os("HSC_NO_CORE_OPT_CACHE").is_some() {
        return None;
    }
    sub_dir("core-opt")
}

/// Content hash for a slice of top-level Core bindings plus optimization flags and extra metadata.
/// Local binders are alpha-normalized while preserving semantically significant binder prefixes
/// (`dict_param`, `strict%`, rule self-binder).
pub fn core_opt_key(tag: &str, binds: &[TopBind], extra_keys: &[&str]) -> String {
    fn put_str(s: &str, w: &mut W) {
        (s.len() as u32).put(w);
        w.out.extend_from_slice(s.as_bytes());
    }
    fn is_dict_param(name: &str) -> bool {
        ["dg%", "dq%", "di%", "dm%", "imd%"].iter().any(|prefix| name.starts_with(prefix))
    }
    fn put_core_alpha<'a>(
        c: &'a Core,
        top_name: &str,
        env: &mut FxHashMap<&'a str, u32>,
        next_id: &mut u32,
        w: &mut W,
    ) {
        match c {
            Core::Var(v) => {
                if let Some(&id) = env.get(v.as_str()) {
                    w.u8(0);
                    id.put(w);
                } else {
                    w.u8(1);
                    put_str(v, w);
                }
            }
            Core::Lit(l) => {
                w.u8(2);
                l.put(w);
            }
            Core::App(f, a) => {
                w.u8(3);
                put_core_alpha(f, top_name, env, next_id, w);
                put_core_alpha(a, top_name, env, next_id, w);
            }
            Core::Lam(x, b) => {
                w.u8(4);
                w.u8(u8::from(is_dict_param(x)));
                let id = *next_id;
                *next_id += 1;
                let prev = env.insert(x.as_str(), id);
                put_core_alpha(b, top_name, env, next_id, w);
                match prev {
                    Some(p) => {
                        env.insert(x.as_str(), p);
                    }
                    None => {
                        env.remove(x.as_str());
                    }
                }
            }
            Core::Let(bs, body) => {
                w.u8(5);
                (bs.len() as u32).put(w);
                let mut saved = Vec::with_capacity(bs.len());
                for (name, _) in bs {
                    let id = *next_id;
                    *next_id += 1;
                    saved.push((name.as_str(), env.insert(name.as_str(), id)));
                }
                for (name, _) in bs {
                    w.u8(u8::from(name == top_name));
                    if let Some(stripped) = name.strip_prefix(crate::tc::expr::STRICT_BIND) {
                        if let Some(&tid) = env.get(stripped) {
                            w.u8(1);
                            tid.put(w);
                        } else {
                            w.u8(2);
                            put_str(stripped, w);
                        }
                    } else {
                        w.u8(0);
                    }
                }
                for (_, rhs) in bs {
                    put_core_alpha(rhs, top_name, env, next_id, w);
                }
                put_core_alpha(body, top_name, env, next_id, w);
                for (name, prev) in saved.into_iter().rev() {
                    match prev {
                        Some(p) => {
                            env.insert(name, p);
                        }
                        None => {
                            env.remove(name);
                        }
                    }
                }
            }
            Core::Case(s, b, alts) => {
                w.u8(6);
                put_core_alpha(s, top_name, env, next_id, w);
                let id = *next_id;
                *next_id += 1;
                let prev = env.insert(b.as_str(), id);
                (alts.len() as u32).put(w);
                for a in alts {
                    match a {
                        Alt::Con(con, vars, body) => {
                            w.u8(0);
                            put_str(con, w);
                            (vars.len() as u32).put(w);
                            let mut saved = Vec::with_capacity(vars.len());
                            for v in vars {
                                let vid = *next_id;
                                *next_id += 1;
                                saved.push((v.as_str(), env.insert(v.as_str(), vid)));
                            }
                            put_core_alpha(body, top_name, env, next_id, w);
                            for (v, vp) in saved.into_iter().rev() {
                                match vp {
                                    Some(p) => {
                                        env.insert(v, p);
                                    }
                                    None => {
                                        env.remove(v);
                                    }
                                }
                            }
                        }
                        Alt::Lit(l, body) => {
                            w.u8(1);
                            l.put(w);
                            put_core_alpha(body, top_name, env, next_id, w);
                        }
                        Alt::Default(body) => {
                            w.u8(2);
                            put_core_alpha(body, top_name, env, next_id, w);
                        }
                    }
                }
                match prev {
                    Some(p) => {
                        env.insert(b.as_str(), p);
                    }
                    None => {
                        env.remove(b.as_str());
                    }
                }
            }
            Core::Con(con, args) => {
                w.u8(7);
                put_str(con, w);
                (args.len() as u32).put(w);
                for a in args {
                    put_core_alpha(a, top_name, env, next_id, w);
                }
            }
            Core::Prim(p, args) => {
                w.u8(8);
                put_str(p, w);
                (args.len() as u32).put(w);
                for a in args {
                    put_core_alpha(a, top_name, env, next_id, w);
                }
            }
            Core::Fail(msg) => {
                w.u8(9);
                put_str(msg, w);
            }
        }
    }
    let mut w = W::new(Vec::with_capacity(64 * 1024), false);
    put_str(CORE_OPT_MAGIC, &mut w);
    put_str(tag, &mut w);
    crate::core::opt_level().put(&mut w);
    let mut no_flags: Vec<String> = std::env::vars_os()
        .filter_map(|(k, _)| {
            let s = k.into_string().ok()?;
            (s.starts_with("HSC_NO_") && s != "HSC_NO_CACHE" && s != "HSC_NO_CORE_OPT_CACHE").then_some(s)
        })
        .collect();
    no_flags.sort_unstable();
    (no_flags.len() as u32).put(&mut w);
    for f in &no_flags {
        put_str(f, &mut w);
    }
    (extra_keys.len() as u32).put(&mut w);
    for k in extra_keys {
        put_str(k, &mut w);
    }
    (binds.len() as u32).put(&mut w);
    let mut env = FxHashMap::default();
    for b in binds {
        put_str(&b.name, &mut w);
        env.clear();
        let mut next_id = 0u32;
        put_core_alpha(&b.body, &b.name, &mut env, &mut next_id, &mut w);
    }
    crate::driver::md5_hex(&w.out)
}

/// Loads a cached pre-simplified Core snapshot (`binds`, `next_fresh`).
pub fn load_core_opt(dir: &std::path::Path, key: &str) -> Option<(Vec<TopBind>, u64)> {
    let bytes = std::fs::read(dir.join(format!("{key}.core"))).ok()?;
    let rest = bytes.strip_prefix(CORE_OPT_MAGIC.as_bytes())?;
    let mut r = R::new(rest);
    let next_fresh = u64::get(&mut r)?;
    let binds = Vec::<TopBind>::get(&mut r)?;
    (r.pos == rest.len()).then_some((binds, next_fresh))
}

/// Atomically saves a pre-simplified Core snapshot (`binds`, `next_fresh`).
pub fn save_core_opt(dir: &std::path::Path, key: &str, binds: &[TopBind], next_fresh: u64) {
    static SEQ: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);
    let mut w = W::new(CORE_OPT_MAGIC.as_bytes().to_vec(), false);
    next_fresh.put(&mut w);
    (binds.len() as u32).put(&mut w);
    for b in binds {
        b.put(&mut w);
    }
    if !w.ok {
        return;
    }
    let path = dir.join(format!("{key}.core"));
    let seq = SEQ.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
    let tmp = dir.join(format!("{key}.core.tmp.{}.{seq}", std::process::id()));
    if std::fs::write(&tmp, &w.out).is_ok() {
        if std::fs::rename(&tmp, &path).is_err() {
            let _ = std::fs::remove_file(&tmp);
        }
    } else {
        let _ = std::fs::remove_file(&tmp);
    }
}

/// Substitutes the solved unification variables in every type of a module's additions.
/// Answers false when an unsolved one remains (the additions then mean nothing outside this
/// compilation, and are not saved).
pub fn zonk_delta(d: &mut EnvDelta, z: &dyn Fn(&Ty) -> Ty) -> bool {
    let mut ok = true;
    let mut ty = |t: &mut Ty| {
        *t = z(t);
        if has_meta(t) {
            ok = false;
        }
    };
    fn pred(p: &mut Pred, ty: &mut dyn FnMut(&mut Ty)) {
        p.args.iter_mut().for_each(|t| ty(t));
    }
    fn scheme(s: &mut Scheme, ty: &mut dyn FnMut(&mut Ty)) {
        s.preds.iter_mut().for_each(|p| pred(p, ty));
        ty(&mut s.ty);
    }
    for (_, f) in d.families.iter_mut() {
        for e in &mut f.equations {
            e.args.iter_mut().for_each(|t| ty(t));
            ty(&mut e.rhs);
        }
    }
    for (_, eqs) in d.family_eqns.iter_mut() {
        for e in eqs {
            e.args.iter_mut().for_each(|t| ty(t));
            ty(&mut e.rhs);
        }
    }
    for (_, s) in d.synonyms.iter_mut() {
        ty(&mut s.rhs);
    }
    for (_, c) in d.datacons.iter_mut() {
        scheme(&mut c.scheme, &mut ty);
    }
    for (_, c) in d.classes.iter_mut() {
        c.supers.iter_mut().for_each(|p| pred(p, &mut ty));
        c.methods.iter_mut().for_each(|(_, s)| scheme(s, &mut ty));
        c.default_schemes.values_mut().for_each(|s| scheme(s, &mut ty));
    }
    for i in d.instances.iter_mut() {
        i.ctx.iter_mut().for_each(|p| pred(p, &mut ty));
        i.head.iter_mut().for_each(|t| ty(t));
    }
    for (_, s) in d.values.iter_mut() {
        scheme(s, &mut ty);
    }
    ok
}

fn has_meta(t: &Ty) -> bool {
    match t {
        Ty::Meta(_) => true,
        Ty::App(f, a) => has_meta(f) || has_meta(a),
        Ty::Qual(ps, b) | Ty::Forall(_, ps, b) => ps.iter().any(|p| p.args.iter().any(has_meta)) || has_meta(b),
        Ty::ForallVis(_, b) => has_meta(b),
        _ => false,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn equation(name: &str) -> FamEqn {
        FamEqn { nvars: 0, args: vec![Ty::con(name)], rhs: Ty::con(name), kinds: Vec::new(), default: false, var_kinds: Vec::new(), implicit_kinds: Vec::new() }
    }

    fn base_env() -> (Env, EnvMap<Kind>) {
        let mut env = Env::default();
        let mut kinds = EnvMap::default();
        env.values.insert("Boot.old".into(), Scheme::mono(Ty::con("Old")));
        env.families.insert("Boot.F".into(), FamilyInfo {
            arity: 1, data: false, closed: false, equations: vec![equation("Old")], injective: Vec::new(), assoc_params: None, assoc_class: None,
        });
        kinds.insert("Boot.T".into(), Kind::Star);
        (env, kinds)
    }

    #[test]
    fn shared_kind_arrows_keep_the_structural_cache_encoding() {
        let kind = Kind::Arr(Rc::new(Kind::Star), Rc::new(Kind::Arr(Rc::new(Kind::Gen(0)), Rc::new(Kind::Star))));
        let mut w = W::new(Vec::new(), true);
        kind.put(&mut w);
        assert_eq!(w.out, [1, 0, 1, 3, 0, 0, 0, 0, 0]);
        let mut r = R::new(&w.out);
        assert_eq!(Kind::get(&mut r).unwrap(), kind);
        assert_eq!(r.pos, w.out.len());
    }

    #[test]
    fn view_expressions_roundtrip_names_locations_and_nested_forms() {
        let l = Loc { line: 7, col: 13 };
        let q = QName { qual: Some("Views".into()), name: "view".into() };
        let var = Expr::Var(q.clone(), l);
        let con = Expr::Con(QName::unqual("Just"), l);
        let lit = Expr::Lit(Lit::Int("3".into()), l);
        let ty = Type::Con(QName::unqual("Int"), l);
        let forms = vec![var.clone(), con.clone(), lit.clone(),
            Expr::App(Box::new(var.clone()), Box::new(lit.clone())),
            Expr::TyApp(Box::new(var.clone()), ty.clone(), l),
            Expr::OpChain(vec![OpItem::Neg(l), OpItem::Operand(var.clone()), OpItem::Op(q.clone(), l), OpItem::Operand(lit.clone())], l),
            Expr::Lam(vec![Pat::Var("x".into(), l)], Box::new(var.clone()), l),
            Expr::If(Box::new(var.clone()), Box::new(lit.clone()), Box::new(con), l),
            Expr::Tuple(vec![Some(lit.clone()), None], l), Expr::List(vec![var.clone(), lit.clone()], l),
            Expr::LeftSection(Box::new(var.clone()), q.clone(), l),
            Expr::RightSection(q.clone(), Box::new(lit.clone()), l),
            Expr::Sig(Box::new(var.clone()), ty, l),
            Expr::RecCon { con: q.clone(), fields: vec![(q.clone(), Some(lit.clone())), (QName::unqual("pun"), None)], dotdot: true, loc: l },
            Expr::RecUpd(Box::new(var), vec![(q, Some(lit))], l)];
        let mut w = W::new(Vec::new(), true);
        forms.put(&mut w);
        assert!(w.ok);
        let mut r = R::new(&w.out);
        assert_eq!(Vec::<Expr>::get(&mut r).unwrap(), forms);
        assert_eq!(r.pos, w.out.len());
    }

    #[test]
    fn unsupported_or_truncated_view_expressions_fail_closed() {
        let l = Loc::default();
        let var = Expr::Var(QName::unqual("view"), l);
        let unsupported = Expr::Let(Vec::new(), Box::new(var.clone()), l);
        let mut w = W::new(Vec::new(), true);
        Expr::App(Box::new(var), Box::new(unsupported)).put(&mut w);
        assert!(!w.ok);
        for bytes in [vec![255], vec![3], vec![0, 0], vec![8, 1, 0, 0, 0]] {
            assert!(Expr::get(&mut R::new(&bytes)).is_none());
        }
    }

    #[test]
    fn cached_pattern_synonym_replays_and_unsupported_views_do_not_overwrite() {
        let l = Loc::default();
        let view = Expr::Var(QName { qual: Some("Views".into()), name: "view".into() }, l);
        let pattern = PatSynDef {
            params: vec!["p".into()], names: vec!["source".into()],
            pat: Pat::View(Box::new(view.clone()), Box::new(Pat::Var("p".into(), l)), l),
            builder: true, arg_types: vec![Some(Type::Con(QName::unqual("Int"), l))],
        };
        let name = GName { module: "Views".into(), name: "P".into() };
        let mut iface = Iface { module: "Views".into(), ..Iface::default() };
        iface.patsyns.insert(name.clone(), pattern.clone());
        let mut entry = EntryMeta {
            boot_key: None, deps: Vec::new(), iface, env: EnvDelta::default(),
            explicit_sigs: Vec::new(), warnings: vec!["Views.hs:4:1: warning: [-Wtabs]".into()],
            capi_prims: vec!["capi:i>i:pcre2_compile_8:pcre2.h:0".into()],
            core_hash: String::new(),
        };
        let path = std::env::temp_dir().join(format!("hsc-view-cache-{}.bin", std::process::id()));
        save_split(&path, &mut entry, &[]);
        let loaded = load_meta(&path).unwrap();
        assert_eq!(loaded.iface.patsyns[&name], pattern);
        assert_eq!(loaded.warnings, entry.warnings);
        assert_eq!(loaded.capi_prims, entry.capi_prims);
        assert!(!loaded.core_hash.is_empty());
        let cp = core_path(path.parent().unwrap(), &loaded.core_hash);
        assert_eq!(load_core(&cp).unwrap().len(), 0);
        let before = std::fs::read(&path).unwrap();
        entry.iface.patsyns.get_mut(&name).unwrap().pat = Pat::View(
            Box::new(Expr::Let(Vec::new(), Box::new(view), l)), Box::new(Pat::Wild(l)), l);
        save_split(&path, &mut entry, &[]);
        assert_eq!(std::fs::read(&path).unwrap(), before);
        let _ = std::fs::remove_file(cp);
        std::fs::remove_file(path).unwrap();
    }

    #[test]
    fn cached_iface_preserves_safe_haskell_trust() {
        let dir = std::env::temp_dir().join(format!("hsc-trust-cache-dir-{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        for trust in [Trust::Safe, Trust::Trustworthy, Trust::SafeInferred, Trust::Unsafe] {
            let iface = Iface { module: "TrustTest".into(), trust, ..Iface::default() };
            let mut entry = EntryMeta {
                boot_key: None,
                deps: Vec::new(),
                iface,
                env: EnvDelta::default(),
                explicit_sigs: Vec::new(),
                warnings: Vec::new(),
                capi_prims: Vec::new(),
                core_hash: String::new(),
            };
            let path = dir.join(format!("{trust:?}.bin"));
            save_split(&path, &mut entry, &[]);
            let loaded = load_meta(&path).expect("cached metadata loads");
            assert_eq!(loaded.iface.trust, trust);
        }
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn cached_env_preserves_linear_field_and_arrow_multiplicities() {
        use crate::tc::types::{MULT_MANY, MULT_ONE};

        let dir = std::env::temp_dir().join(format!("hsc-linear-cache-dir-{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        let lin_arrow = Ty::mult_fun(Ty::con(MULT_ONE), Ty::Gen(0), Ty::Gen(0));
        let poly_arrow = Ty::mult_fun(Ty::Gen(0), Ty::Gen(1), Ty::Gen(1));
        let mut env = EnvDelta::default();
        env.values.push(("Lin.idL".into(), Scheme { nvars: 1, preds: Vec::new(), ty: lin_arrow.clone(), names: vec!["a".into()], visible: vec![0], lifted_vars: Vec::new() }));
        env.values.push(("Lin.idPoly".into(), Scheme { nvars: 2, preds: Vec::new(), ty: poly_arrow.clone(), names: vec!["m".into(), "a".into()], visible: vec![0, 1], lifted_vars: Vec::new() }));
        let dc = DataCon {
            name: "Lin.MkPair".into(),
            tycon: "Lin.Pair".into(),
            tag: 0,
            arity: 2,
            scheme: Scheme {
                nvars: 2,
                preds: Vec::new(),
                ty: Ty::mult_fun(
                    Ty::con(MULT_ONE),
                    Ty::Gen(0),
                    Ty::mult_fun(
                        Ty::con(MULT_MANY),
                        Ty::Gen(1),
                        Ty::app(Ty::app(Ty::con("Lin.Pair"), Ty::Gen(0)), Ty::Gen(1)),
                    ),
                ),
                names: vec!["a".into(), "b".into()],
                visible: vec![0, 1],
                lifted_vars: Vec::new(),
            },
            fields: vec!["Lin.pLin".into(), "Lin.pMany".into()],
            newtype: false,
            strict: vec![false, false],
            field_mults: vec![Ty::con(MULT_ONE), Ty::con(MULT_MANY)],
        };
        env.datacons.push(("Lin.MkPair".into(), dc.clone()));
        let mut entry = EntryMeta {
            boot_key: None,
            deps: Vec::new(),
            iface: Iface { module: "Lin".into(), ..Iface::default() },
            env,
            explicit_sigs: Vec::new(),
            warnings: Vec::new(),
            capi_prims: Vec::new(),
            core_hash: String::new(),
        };
        let path = dir.join("linear.bin");
        save_split(&path, &mut entry, &[]);
        let loaded = load_meta(&path).expect("cached metadata loads");
        assert_eq!(loaded.env.values[0].1.ty, lin_arrow);
        assert_eq!(loaded.env.values[1].1.ty, poly_arrow);
        assert_eq!(loaded.env.datacons[0].1.field_mults, dc.field_mults);
        assert_eq!(loaded.env.datacons[0].1.scheme.ty, dc.scheme.ty);
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn cached_env_preserves_type_data_decl_flag() {
        let dir = std::env::temp_dir().join(format!("hsc-type-data-cache-dir-{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        let make_decl = |name: &str, newtype: bool, type_data: bool| DataDecl {
            newtype,
            type_data,
            context: Vec::new(),
            name: name.into(),
            tyvars: Vec::new(),
            kind_sig: None,
            erased_kind_variables: Vec::new(),
            cons: Vec::new(),
            deriving: Vec::new(),
            loc: Loc::default(),
        };
        let mut env = EnvDelta::default();
        env.data_decls.push(("TD.KindOnly".into(), ("TD".into(), make_decl("KindOnly", false, true))));
        env.data_decls.push(("TD.Wrapped".into(), ("TD".into(), make_decl("Wrapped", true, false))));
        env.data_decls.push(("TD.Plain".into(), ("TD".into(), make_decl("Plain", false, false))));
        let mut entry = EntryMeta {
            boot_key: None,
            deps: Vec::new(),
            iface: Iface { module: "TD".into(), ..Iface::default() },
            env,
            explicit_sigs: Vec::new(),
            warnings: Vec::new(),
            capi_prims: Vec::new(),
            core_hash: String::new(),
        };
        let path = dir.join("type_data.bin");
        save_split(&path, &mut entry, &[]);
        let loaded = load_meta(&path).expect("cached metadata loads");
        assert_eq!(loaded.env.data_decls.len(), 3);
        assert!(!loaded.env.data_decls[0].1.1.newtype && loaded.env.data_decls[0].1.1.type_data);
        assert!(loaded.env.data_decls[1].1.1.newtype && !loaded.env.data_decls[1].1.1.type_data);
        assert!(!loaded.env.data_decls[2].1.1.newtype && !loaded.env.data_decls[2].1.1.type_data);
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn type_codec_retains_nested_sharing_across_schemes() {
        let leaf = Rc::new(Ty::con("M.T"));
        let pair = Rc::new(Ty::App(leaf.clone(), leaf.clone()));
        let body = Rc::new(Ty::Forall(vec![7], vec![Pred { class: "M.C".into(), args: vec![Ty::Bound(7)] }], pair.clone()));
        let input = vec![Scheme::mono(Ty::App(body.clone(), pair.clone())),
                         Scheme::mono(Ty::Qual(Vec::new(), body.clone()))];
        let weak = Rc::downgrade(&leaf);
        let mut w = W::new(Vec::new(), true);
        input.put(&mut w);
        assert!(w.ok);
        drop(input); drop(body); drop(pair); drop(leaf);
        assert!(weak.upgrade().is_some(), "registered addresses must remain live");
        let mut r = R::new(&w.out);
        let decoded = Vec::<Scheme>::get(&mut r).unwrap();
        assert_eq!(r.pos, w.out.len());
        let Ty::App(body, pair) = &decoded[0].ty else { panic!() };
        let Ty::Qual(_, other_body) = &decoded[1].ty else { panic!() };
        assert!(Rc::ptr_eq(body, other_body));
        let Ty::Forall(_, preds, inner) = body.as_ref() else { panic!() };
        assert_eq!(preds[0].args, [Ty::Bound(7)]);
        assert!(Rc::ptr_eq(pair, inner));
        let Ty::App(a, b) = pair.as_ref() else { panic!() };
        assert!(Rc::ptr_eq(a, b));
        assert_eq!(a.as_ref(), &Ty::con("M.T"));
    }

    #[test]
    fn type_codec_rejects_unavailable_references_and_truncated_nodes() {
        for bytes in [vec![1, 0, 0, 0, 0], vec![1, 255, 255, 255, 255], vec![2],
                      vec![0], vec![0, 0, 9, 0, 0, 0, b'x'],
                      vec![0, 1, 1, 0, 0, 0, 0]] {
            assert!(Rc::<Ty>::get(&mut R::new(&bytes)).is_none(), "{bytes:?}");
        }
        let node = Rc::new(Ty::con("T"));
        let mut w = W::new(Vec::new(), true);
        node.put(&mut w);
        w.u8(1); 1u32.put(&mut w); // Only ID 0 exists.
        let mut r = R::new(&w.out);
        assert_eq!(Rc::<Ty>::get(&mut r).unwrap().as_ref(), node.as_ref());
        assert!(Rc::<Ty>::get(&mut r).is_none());
    }

    #[test]
    fn instance_fingerprint_is_independent_of_type_sharing() {
        let leaf = Rc::new(Ty::con("M.T"));
        let shared = Ty::App(leaf.clone(), leaf);
        let separate = Ty::app(Ty::con("M.T"), Ty::con("M.T"));
        let env = |head| {
            let mut env = Env::default();
            env.instances.push(InstInfo {
                class: "M.C".into(), nvars: 0, ctx: Vec::new(), head: vec![head],
                dict: "M.dict".into(), kinds: Vec::new(), var_kinds: Vec::new(),
                is_safe_compiled: false, overlap: OverlapMode::None, is_orphan: false,
            });
            env
        };
        assert_eq!(instance_key(&env(shared), "M", Clone::clone),
                   instance_key(&env(separate), "M", Clone::clone));
        assert_ne!(instance_key(&env(Ty::con("Other")), "M", Clone::clone),
                   instance_key(&env(Ty::con("M.T")), "M", Clone::clone));
    }

    #[test]
    fn module_delta_roundtrips_and_resumes_after_cached_additions() {
        let (mut env, mut kinds) = base_env();
        let before = snapshot(&env, &kinds);

        // Replacing an existing value does not introduce a key; repeated definitions of a
        // new key contribute its final value once (as boot-file completion can do).
        env.values.insert("Boot.old".into(), Scheme::mono(Ty::con("Replaced")));
        env.values.insert("M.new".into(), Scheme::mono(Ty::con("First")));
        env.values.extend([("M.new".into(), Scheme::mono(Ty::con("Final")))]);
        env.fields.get_or_insert_default("M.field".into()).push(("M.Con".into(), 0));
        env.fields.get_or_insert_default("M.field".into()).push(("M.Other".into(), 1));
        env.families.get_mut("Boot.F").unwrap().equations.push(equation("New"));
        env.families.insert("M.Storage".into(), FamilyInfo {
            arity: 1, data: true, closed: false, equations: Vec::new(), injective: Vec::new(), assoc_params: Some(vec![Some(0)]), assoc_class: None,
        });
        kinds.insert("M.T".into(), Kind::Star);
        env.instances.push(InstInfo {
            class: "M.C".into(), nvars: 0, ctx: Vec::new(), head: vec![Ty::con("M.T")],
            dict: "M.dict".into(), kinds: Vec::new(), var_kinds: Vec::new(),
            is_safe_compiled: true, overlap: OverlapMode::Overlappable, is_orphan: true,
        });

        let d = delta(&env, &kinds, &before, Clone::clone);
        assert_eq!(d.values.len(), 1);
        assert_eq!(d.values[0].0, "M.new");
        assert_eq!(d.values[0].1.ty, Ty::con("Final"));
        assert_eq!(d.fields.len(), 1);
        assert_eq!(d.fields[0].1.len(), 2);
        assert_eq!(d.kinds.len(), 1);
        assert_eq!(d.kinds[0].0, "M.T");
        assert_eq!(d.family_eqns.len(), 1);
        assert_eq!(d.family_eqns[0].1.len(), 1);
        assert_eq!(d.family_eqns[0].1[0].rhs, Ty::con("New"));

        let mut w = W::new(Vec::new(), true);
        d.put(&mut w);
        assert!(w.ok);
        let mut r = R::new(&w.out);
        let decoded = EnvDelta::get(&mut r).unwrap();
        assert_eq!(r.pos, w.out.len());
        // Loading a cache entry journals its additions too: the next module starts after
        // those entries, and can extend a loaded family's equations.
        let (mut env, mut kinds) = base_env();
        apply(&mut env, &mut kinds, decoded);
        assert_eq!(env.values["M.new"].ty, Ty::con("Final"));
        assert_eq!(env.values["Boot.old"].ty, Ty::con("Old"));
        assert_eq!(env.fields["M.field"].len(), 2);
        assert_eq!(env.families["Boot.F"].equations.len(), 2);
        assert!(env.families["M.Storage"].data);
        assert_eq!(env.families["M.Storage"].assoc_params, Some(vec![Some(0)]));
        let inst = env.instances.for_class("M.C").next().unwrap();
        assert!(inst.is_safe_compiled);
        assert_eq!(inst.overlap, OverlapMode::Overlappable);
        assert!(inst.is_orphan);
        assert_eq!(env.instances.for_class("M.C").count(), 1);
        let loaded = snapshot(&env, &kinds);
        env.values.insert("Next.value".into(), Scheme::mono(Ty::con("Next")));
        env.fields.get_or_insert_default("Next.field".into()).push(("Next.Con".into(), 0));
        kinds.insert("Next.T".into(), Kind::Star);
        env.families.get_mut("Boot.F").unwrap().equations.push(equation("Next"));
        let next = delta(&env, &kinds, &loaded, Clone::clone);
        assert_eq!(next.values.len(), 1);
        assert_eq!(next.values[0].0, "Next.value");
        assert_eq!(next.fields.len(), 1);
        assert_eq!(next.fields[0].0, "Next.field");
        assert_eq!(next.kinds.len(), 1);
        assert_eq!(next.kinds[0].0, "Next.T");
        assert!(next.instances.is_empty());
        assert_eq!(next.family_eqns.len(), 1);
        assert_eq!(next.family_eqns[0].1.len(), 1);
        assert_eq!(next.family_eqns[0].1[0].rhs, Ty::con("Next"));
    }

    fn boot_env() -> (Env, EnvMap<Kind>) {
        let (mut env, mut kinds) = base_env();
        env.values.insert("M.value".into(), Scheme::mono(Ty::con("Boot")));
        env.tycons.insert("M.T".into(), TyConInfo { arity: 0, cons: Vec::new(), is_boot_abstract: true });
        env.families.insert("M.F".into(), FamilyInfo {
            arity: 1, data: false, closed: true, equations: Vec::new(), injective: Vec::new(), assoc_params: None, assoc_class: None,
        });
        env.families.insert("M.Sub.F".into(), FamilyInfo {
            arity: 1, data: false, closed: false, equations: vec![equation("SubOld")], injective: Vec::new(), assoc_params: None, assoc_class: None,
        });
        kinds.insert("M.T".into(), Kind::Star);
        for dict in ["Other.a", "M.dict", "Other.b"] {
            env.instances.push(InstInfo {
                class: "C".into(), nvars: 0, ctx: Vec::new(),
                head: vec![Ty::con(dict)], dict: dict.into(), kinds: Vec::new(), var_kinds: Vec::new(),
                is_safe_compiled: false, overlap: OverlapMode::None, is_orphan: false,
            });
        }
        (env, kinds)
    }

    #[test]
    fn completed_boot_interface_replaces_declarations_and_instances() {
        let (mut env, mut kinds) = boot_env();
        let s = snapshot_boot(&env, &kinds, "M").unwrap();
        env.values.insert("M.value".into(), Scheme::mono(Ty::con("Implementation")));
        env.tycons.insert("M.T".into(), TyConInfo { arity: 0, cons: vec!["M.Con".into()], is_boot_abstract: false });
        env.families.get_mut("M.F").unwrap().equations.push(equation("Own"));
        env.families.get_mut("Boot.F").unwrap().equations.push(equation("Foreign"));
        env.families.get_mut("M.Sub.F").unwrap().equations.push(equation("SubFromM"));
        kinds.insert("M.T".into(), Kind::Arr(Rc::new(Kind::Star), Rc::new(Kind::Star)));
        let old = env.instances.position("C", |i| i.dict == "M.dict").unwrap();
        let mut actual = env.instances.remove(old);
        actual.ctx.push(Pred { class: "Implementation".into(), args: Vec::new() });
        env.instances.push(actual);
        env.instances.push(InstInfo {
            class: "C".into(), nvars: 0, ctx: Vec::new(), head: vec![Ty::con("New")],
            dict: "Shared.new".into(), kinds: Vec::new(), var_kinds: Vec::new(),
            is_safe_compiled: false, overlap: OverlapMode::None, is_orphan: false,
        });
        let d = delta(&env, &kinds, &s, Clone::clone);
        assert_eq!(d.values.len(), 1);
        assert_eq!(d.values[0].1.ty, Ty::con("Implementation"));
        assert_eq!(d.families.len(), 1);
        assert_eq!(d.families[0].0, "M.F");
        assert_eq!(d.family_eqns.len(), 2);
        assert_eq!(d.family_eqns[0].0, "Boot.F");
        assert_eq!(d.family_eqns[1].0, "M.Sub.F");
        assert_eq!(d.family_eqns[1].1.len(), 1);
        assert_eq!(d.instances.iter().map(|i| i.dict.as_str()).collect::<Vec<_>>(), ["M.dict", "Shared.new"]);
        let mut w = W::new(Vec::new(), true);
        d.put(&mut w);
        assert!(w.ok);
        let mut r = R::new(&w.out);
        let decoded = EnvDelta::get(&mut r).unwrap();
        let (mut loaded, mut loaded_kinds) = boot_env();
        loaded.families.get_mut("M.Sub.F").unwrap().equations.push(equation("ThirdParty"));
        apply(&mut loaded, &mut loaded_kinds, decoded);
        assert_eq!(loaded.values["M.value"].ty, Ty::con("Implementation"));
        assert_eq!(loaded.tycons["M.T"].cons, ["M.Con"]);
        assert_eq!(loaded.families["M.F"].equations.len(), 1);
        assert_eq!(loaded.families["Boot.F"].equations.len(), 2);
        assert_eq!(loaded.families["M.Sub.F"].equations.iter().map(|e| e.rhs.clone()).collect::<Vec<_>>(),
            [Ty::con("SubOld"), Ty::con("ThirdParty"), Ty::con("SubFromM")]);
        assert!(matches!(loaded_kinds["M.T"], Kind::Arr(..)));
        let all: Vec<_> = loaded.instances.iter().collect();
        assert_eq!(all.iter().map(|i| i.dict.as_str()).collect::<Vec<_>>(), ["Other.a", "Other.b", "M.dict", "Shared.new"]);
        assert_eq!(all[2].ctx[0].class, "Implementation");
        assert_eq!(loaded.instances.position("C", |i| i.dict == "M.dict"), Some(2));
    }

    #[test]
    fn boot_family_context_is_not_cached_as_a_declaration() {
        let (mut env, kinds) = boot_env();
        env.families.insert("M.Open".into(), FamilyInfo {
            arity: 1, data: false, closed: false, equations: Vec::new(), injective: Vec::new(), assoc_params: None, assoc_class: None,
        });
        assert!(boot_cacheable(&env, "M"));
        env.families.get_mut("M.Open").unwrap().equations.push(equation("Consumer"));
        assert!(!boot_cacheable(&env, "M"));
        assert!(snapshot_boot(&env, &kinds, "M").is_none());
        assert!(owned_by("A", "A.value"));
        assert!(owned_by("A", "A..+."));
        assert!(owned_by("A", "A.$fClass_with_dots"));
        assert!(!owned_by("A", "A.B.value"));
        assert!(!owned_by("A", "A.B.F"));
    }
}
