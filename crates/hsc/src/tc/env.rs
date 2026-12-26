//! Global type-checking environment, accumulated across modules.

use super::types::{Pred, Scheme, Ty};
use crate::fx::FxHashMap;
use std::collections::HashMap;

/// A global environment only gains keys. Remember their insertion order so a module's
/// additions can be collected without copying or scanning every earlier module's keys.
#[derive(Clone)]
pub struct EnvMap<V> {
    entries: FxHashMap<String, V>,
    added: Vec<String>,
}

impl<V> Default for EnvMap<V> {
    fn default() -> Self {
        Self { entries: FxHashMap::default(), added: Vec::new() }
    }
}

impl<V> EnvMap<V> {
    pub fn mark(&self) -> usize {
        self.added.len()
    }

    pub fn added_since(&self, mark: usize) -> impl Iterator<Item = (&String, &V)> {
        self.added[mark..].iter().map(|k| (k, &self.entries[k]))
    }

    pub fn insert(&mut self, key: String, value: V) -> Option<V> {
        match self.entries.entry(key) {
            std::collections::hash_map::Entry::Occupied(mut e) => Some(e.insert(value)),
            std::collections::hash_map::Entry::Vacant(e) => {
                self.added.push(e.key().clone());
                e.insert(value);
                None
            }
        }
    }

    pub fn get_mut(&mut self, key: &str) -> Option<&mut V> {
        self.entries.get_mut(key)
    }

    pub fn get_or_insert_default(&mut self, key: String) -> &mut V where V: Default {
        match self.entries.entry(key) {
            std::collections::hash_map::Entry::Occupied(e) => e.into_mut(),
            std::collections::hash_map::Entry::Vacant(e) => {
                self.added.push(e.key().clone());
                e.insert(V::default())
            }
        }
    }
}

// Expose read-only HashMap operations; every insertion must go through the journal above.
impl<V> std::ops::Deref for EnvMap<V> {
    type Target = FxHashMap<String, V>;
    fn deref(&self) -> &Self::Target { &self.entries }
}

impl<'a, V> IntoIterator for &'a EnvMap<V> {
    type Item = (&'a String, &'a V);
    type IntoIter = std::collections::hash_map::Iter<'a, String, V>;
    fn into_iter(self) -> Self::IntoIter { self.entries.iter() }
}

impl<V> Extend<(String, V)> for EnvMap<V> {
    fn extend<T: IntoIterator<Item = (String, V)>>(&mut self, iter: T) {
        for (key, value) in iter { self.insert(key, value); }
    }
}

#[derive(Clone, Debug)]
pub struct TyConInfo {
    pub arity: usize,
    /// Global names of the constructors, in declaration order.
    pub cons: Vec<String>,
    /// True for abstract `data T` declarations in `.hs-boot` files whose constructors are
    /// hidden in the boot interface, as opposed to genuine empty ADTs like `data Void`.
    pub is_boot_abstract: bool,
}

#[derive(Clone, Debug)]
pub struct DataCon {
    /// Global name, e.g. `Prelude.Just`.
    pub name: String,
    pub tycon: String,
    /// Zero-based position among the type's constructors.
    pub tag: usize,
    pub arity: usize,
    /// Type of the constructor as a function, quantified over the type's parameters.
    pub scheme: Scheme,
    /// Record field global names by position, if the constructor has labelled fields.
    pub fields: Vec<String>,
    /// Newtype constructors are erased at run time: they are the identity.
    pub newtype: bool,
    /// Strictness of each field: strict fields are forced when the constructor is applied.
    pub strict: Vec<bool>,
    /// Multiplicity of each field (empty = default, meaning all fields have multiplicity `'One`).
    /// Quantified using the same `Gen(i)` variables as `scheme`.
    pub field_mults: Vec<Ty>,
}

#[derive(Clone, Debug)]
pub struct Synonym {
    pub nparams: u32,
    /// Right-hand side with the parameters as `Gen(0..nparams)`.
    pub rhs: Ty,
}

#[derive(Clone, Debug)]
pub struct ClassInfo {
    pub name: String,
    pub nparams: u32,
    /// Superclass predicates over the class parameters `Gen(0..nparams)`.
    pub supers: Vec<Pred>,
    /// Methods: global name, and the full scheme (class parameters first, then the
    /// method's own variables; the class predicate is the first predicate).
    pub methods: Vec<(String, Scheme)>,
    /// Methods that have a default implementation, as `$dm` global names.
    pub defaults: HashMap<String, String>,
    /// Default signatures (DefaultSignatures): the scheme of each default, class predicate
    /// first, then the predicates the default needs beyond the class.
    pub default_schemes: HashMap<String, Scheme>,
    /// Constructor of the dictionary record.
    pub dict_con: String,
    /// Functional dependencies, as parameter positions: determining and determined.
    pub fundeps: Vec<(Vec<usize>, Vec<usize>)>,
    pub minimal: crate::syntax::ast::Minimal,
}

impl ClassInfo {
    /// Number of dictionary fields before the methods (the superclass dictionaries).
    pub fn nsupers(&self) -> usize {
        self.supers.len()
    }
}

/// Instance overlap mode from `{-# OVERLAPPABLE #-}`, `{-# OVERLAPPING #-}`,
/// `{-# OVERLAPS #-}`, `{-# INCOHERENT #-}`, or `-XOverlappingInstances`/`-XIncoherentInstances`.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum OverlapMode {
    #[default]
    None,
    Overlappable,
    Overlapping,
    Overlaps,
    Incoherent,
}

impl OverlapMode {
    pub fn is_overlappable(self) -> bool {
        matches!(self, Self::Overlappable | Self::Overlaps | Self::Incoherent)
    }

    pub fn is_overlapping(self) -> bool {
        matches!(self, Self::Overlapping | Self::Overlaps | Self::Incoherent)
    }

    pub fn is_incoherent(self) -> bool {
        matches!(self, Self::Incoherent)
    }
}

#[derive(Clone, Debug)]
pub struct InstInfo {
    pub class: String,
    pub nvars: u32,
    /// Instance context, over `Gen(0..nvars)`.
    pub ctx: Vec<Pred>,
    /// Class arguments of the instance head, over `Gen(0..nvars)`.
    pub head: Vec<Ty>,
    /// Global name of the dictionary function (a value when `ctx` is empty).
    pub dict: String,
    /// The runtime representation each head argument's kind annotation names (`(a :: TYPE
    /// 'IntRep)` is "IntRep"): instances can differ only in these (ghc-heap's `HasHeapRep`).
    pub kinds: Vec<Option<String>>,
    /// The kind of each variable `Gen(i)` as far as the head and context fix it (in the
    /// `kind_name_of` notation): instances can differ only in these (generic-lens's
    /// `HasPosition i s => HasAny i s` and `HasField f s => HasAny f s`, `i :: Nat`,
    /// `f :: Symbol`). `None` for a variable of unknown or polymorphic kind.
    pub var_kinds: Vec<Option<String>>,
    /// Whether this instance was compiled in a Safe (or SafeInferred) module: under Safe Haskell
    /// (`[GHC-36705]`), such an instance may only overlap instances from the same module unless
    /// the overlapped instance is marked overlappable.
    pub is_safe_compiled: bool,
    /// Overlap pragma / module-flag mode for this instance.
    pub overlap: OverlapMode,
    /// Whether this instance is an orphan per GHC's rules (neither the class nor any head
    /// type constructor is defined in the instance's defining module). Orphan instances are
    /// only visible to modules that transitively import their defining module (or the defining
    /// module itself).
    pub is_orphan: bool,
}

fn ty_mentions_non_tf_module(ty: &Ty, module: &str, families: Option<&EnvMap<FamilyInfo>>) -> bool {
    match ty {
        Ty::Con(c) => {
            let c_name = c.strip_prefix('\'').unwrap_or(c.as_str());
            module_of_global(c_name) == Some(module)
                && !families.is_some_and(|fams| fams.get(c).is_some_and(|f| !f.data))
        }
        Ty::App(f, a) => {
            ty_mentions_non_tf_module(f, module, families)
                || ty_mentions_non_tf_module(a, module, families)
        }
        Ty::Qual(preds, b) | Ty::Forall(_, preds, b) => {
            ty_mentions_non_tf_module(b, module, families)
                || preds.iter().any(|p| {
                    module_of_global(&p.class) == Some(module)
                        || p.args.iter().any(|a| ty_mentions_non_tf_module(a, module, families))
                })
        }
        Ty::ForallVis(_, b) => ty_mentions_non_tf_module(b, module, families),
        _ => false,
    }
}

impl InstInfo {
    /// The module that defined this instance (extracted from its dictionary name).
    pub fn defining_module(&self) -> Option<&str> {
        module_of_global(&self.dict)
    }

    /// Computes whether an instance `class head...` defined by `dict` is an orphan per GHC's
    /// rules: non-orphan iff its defining module is builtin/unknown, defines `class`, or
    /// defines at least one (non-type-synonym-family) type constructor in `head` or its head
    /// kind annotations.
    pub fn compute_is_orphan(
        dict: &str,
        class: &str,
        head: &[Ty],
        kinds: &[Option<String>],
        families: Option<&EnvMap<FamilyInfo>>,
    ) -> bool {
        let Some(def_mod) = module_of_global(dict) else {
            return false;
        };
        if def_mod == "Builtin" {
            return false;
        }
        if module_of_global(class) == Some(def_mod) {
            return false;
        }
        if head.iter().any(|t| ty_mentions_non_tf_module(t, def_mod, families)) {
            return false;
        }
        if kinds.iter().flatten().any(|k| {
            let k = k.strip_prefix("kind:").unwrap_or(k.as_str());
            module_of_global(k) == Some(def_mod)
        }) {
            return false;
        }
        true
    }
}

/// Instances in registration order, indexed by class. Keeping the index here ensures that
/// Returns the spine head constructor name of a type (unwinding `Ty::App`), if concrete.
fn inst_head_con(ty: &Ty) -> Option<&str> {
    match ty.spine_head() {
        Ty::Con(c) => Some(c.as_str()),
        _ => None,
    }
}

#[derive(Clone, Default)]
struct ClassInstIndex {
    all: Vec<usize>,
    by_con: FxHashMap<String, Vec<usize>>,
    wild: Vec<usize>,
}

/// Zero-allocation sorted merge iterator over two ascending slices of instance indices.
pub struct InstIdxIter<'a> {
    a: &'a [usize],
    b: &'a [usize],
    ia: usize,
    ib: usize,
}

impl<'a> Iterator for InstIdxIter<'a> {
    type Item = usize;

    #[inline]
    fn next(&mut self) -> Option<usize> {
        match (self.a.get(self.ia), self.b.get(self.ib)) {
            (Some(&va), Some(&vb)) => {
                if va < vb {
                    self.ia += 1;
                    Some(va)
                } else {
                    self.ib += 1;
                    Some(vb)
                }
            }
            (Some(&va), None) => {
                self.ia += 1;
                Some(va)
            }
            (None, Some(&vb)) => {
                self.ib += 1;
                Some(vb)
            }
            (None, None) => None,
        }
    }
}

/// Extracts the owning module prefix of a dictionary/global name (matching `cache::owned_by`).
pub(crate) fn module_of_global(global: &str) -> Option<&str> {
    let mut end = 0usize;
    let bytes = global.as_bytes();
    let mut pos = 0usize;
    while let Some(rel) = global[pos..].find('.') {
        let dot = pos + rel;
        let comp = &global[pos..dot];
        let is_mod_part = comp.chars().next().is_some_and(char::is_uppercase)
            && comp.chars().all(|c| c.is_alphanumeric() || c == '_' || c == '\'');
        if pos == 0 || is_mod_part {
            end = dot;
            pos = dot + 1;
            if pos >= bytes.len() {
                break;
            }
            if !is_mod_part {
                // First component was not an uppercase module name; stop unless later components match.
                break;
            }
        } else {
            break;
        }
    }
    (end > 0).then(|| &global[..end])
}

/// cached modules, derived instances and boot-file replacements all update it together.
#[derive(Clone, Default)]
pub struct Instances {
    entries: Vec<InstInfo>,
    by_class: FxHashMap<String, ClassInstIndex>,
    by_dict: FxHashMap<String, usize>,
    by_module: FxHashMap<String, Vec<usize>>,
}

impl Instances {
    pub fn len(&self) -> usize {
        self.entries.len()
    }

    pub fn for_class(&self, class: &str) -> impl DoubleEndedIterator<Item = &InstInfo> {
        self.by_class.get(class).map(|c| c.all.as_slice()).unwrap_or(&[]).iter().map(|&i| &self.entries[i])
    }

    /// Indices of instances for `class` that can structurally match a first argument with spine
    /// head `head0` (exact same ascending order as `for_class`). When `head0` is `None` or has a
    /// non-constructor spine head (meta/var/skol/forall), yields all instances of `class`.
    pub fn for_class_head_indices(&self, class: &str, head0: Option<&Ty>) -> InstIdxIter<'_> {
        let Some(idx) = self.by_class.get(class) else {
            return InstIdxIter { a: &[], b: &[], ia: 0, ib: 0 };
        };
        if let Some(con) = head0.and_then(inst_head_con) {
            let con_slice = idx.by_con.get(con).map(|v| v.as_slice()).unwrap_or(&[]);
            InstIdxIter { a: con_slice, b: &idx.wild, ia: 0, ib: 0 }
        } else {
            InstIdxIter { a: &idx.all, b: &[], ia: 0, ib: 0 }
        }
    }

    /// Instances for `class` that can structurally match a first argument with spine head `head0`.
    pub fn for_class_head(&self, class: &str, head0: Option<&Ty>) -> impl Iterator<Item = &InstInfo> {
        self.for_class_head_indices(class, head0).map(|i| &self.entries[i])
    }

    /// Instances whose dictionary name is owned by `module`.
    pub fn for_module(&self, module: &str) -> impl Iterator<Item = &InstInfo> {
        self.by_module
            .get(module)
            .map(|v| v.as_slice())
            .unwrap_or(&[])
            .iter()
            .map(|&i| &self.entries[i])
    }

    pub fn iter(&self) -> impl Iterator<Item = &InstInfo> {
        self.entries.iter()
    }

    pub fn has_dict(&self, dict: &str) -> bool {
        self.by_dict.contains_key(dict)
    }

    pub fn since(&self, start: usize) -> &[InstInfo] {
        &self.entries[start..]
    }

    pub fn push(&mut self, inst: InstInfo) {
        // A full cached interface replaces the declaration supplied by its boot file.
        if let Some(&i) = self.by_dict.get(&inst.dict) {
            self.remove(i);
        }
        let pos = self.entries.len();
        self.by_dict.insert(inst.dict.clone(), pos);
        if let Some(m) = module_of_global(&inst.dict) {
            self.by_module.entry(m.to_string()).or_default().push(pos);
        }
        let cls = self.by_class.entry(inst.class.clone()).or_default();
        cls.all.push(pos);
        if let Some(con) = inst.head.first().and_then(inst_head_con) {
            cls.by_con.entry(con.to_string()).or_default().push(pos);
        } else {
            cls.wild.push(pos);
        }
        self.entries.push(inst);
    }

    pub fn remove(&mut self, index: usize) -> InstInfo {
        let inst = self.entries.remove(index);
        self.by_dict.remove(&inst.dict);
        for i in self.by_dict.values_mut() {
            if *i > index { *i -= 1; }
        }
        // Removal is rare (a boot-file instance is replaced by its implementation). Preserve
        // the order of every class, including those whose entries follow the removed one.
        let fix = |indices: &mut Vec<usize>| {
            indices.retain(|&i| i != index);
            for i in indices {
                if *i > index {
                    *i -= 1;
                }
            }
        };
        for cls in self.by_class.values_mut() {
            fix(&mut cls.all);
            fix(&mut cls.wild);
            for indices in cls.by_con.values_mut() {
                fix(indices);
            }
        }
        for indices in self.by_module.values_mut() {
            fix(indices);
        }
        inst
    }

    pub fn set_context(&mut self, index: usize, ctx: Vec<Pred>) {
        self.entries[index].ctx = ctx;
    }

    pub fn set_context_and_var_kinds(&mut self, index: usize, ctx: Vec<Pred>, var_kinds: Vec<Option<String>>) {
        self.entries[index].ctx = ctx;
        self.entries[index].var_kinds = var_kinds;
    }

    /// Marks all instances owned by `module` as compiled in a Safe (or SafeInferred) module.
    pub fn mark_module_safe(&mut self, module: &str) {
        if let Some(indices) = self.by_module.get(module) {
            for &i in indices {
                self.entries[i].is_safe_compiled = true;
            }
        }
    }

    pub fn position(&self, class: &str, matches: impl Fn(&InstInfo) -> bool) -> Option<usize> {
        self.by_class.get(class)?.all.iter().copied().find(|&i| matches(&self.entries[i]))
    }
}

impl std::ops::Index<usize> for Instances {
    type Output = InstInfo;

    fn index(&self, index: usize) -> &InstInfo {
        &self.entries[index]
    }
}

impl Extend<InstInfo> for Instances {
    fn extend<T: IntoIterator<Item = InstInfo>>(&mut self, iter: T) {
        for inst in iter {
            self.push(inst);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn instance(class: &str, dict: &str) -> InstInfo {
        InstInfo {
            class: class.into(),
            nvars: 0,
            ctx: Vec::new(),
            head: vec![Ty::con(dict)],
            dict: dict.into(),
            kinds: Vec::new(),
            var_kinds: Vec::new(),
            is_safe_compiled: false,
            overlap: OverlapMode::None,
            is_orphan: false,
        }
    }

    fn instance_with_head(class: &str, dict: &str, head0: Ty) -> InstInfo {
        InstInfo {
            class: class.into(),
            nvars: 1,
            ctx: Vec::new(),
            head: vec![head0],
            dict: dict.into(),
            kinds: Vec::new(),
            var_kinds: Vec::new(),
            is_safe_compiled: false,
            overlap: OverlapMode::None,
            is_orphan: false,
        }
    }

    #[test]
    fn compute_is_orphan_follows_ghc_rules() {
        let mut families = EnvMap::default();
        families.insert("M.DataFam".into(), FamilyInfo {
            arity: 1, data: true, closed: false, equations: Vec::new(), injective: Vec::new(), assoc_params: None, assoc_class: None,
        });
        families.insert("M.TypeFam".into(), FamilyInfo {
            arity: 1, data: false, closed: false, equations: Vec::new(), injective: Vec::new(), assoc_params: None, assoc_class: None,
        });

        // Builtin / unqualified dict -> never orphan.
        assert!(!InstInfo::compute_is_orphan("Builtin.$f1", "Other.C", &[Ty::con("Other.T")], &[], Some(&families)));
        assert!(!InstInfo::compute_is_orphan("dict0", "Other.C", &[Ty::con("Other.T")], &[], Some(&families)));

        // Class defined in same module -> non-orphan.
        assert!(!InstInfo::compute_is_orphan("M.$f1", "M.C", &[Ty::con("Other.T")], &[], Some(&families)));

        // Head tycon (top-level or nested) defined in same module -> non-orphan.
        assert!(!InstInfo::compute_is_orphan("M.$f1", "Other.C", &[Ty::con("M.T")], &[], Some(&families)));
        let nested = Ty::app(Ty::con("Other.Maybe"), Ty::con("M.T"));
        assert!(!InstInfo::compute_is_orphan("M.$f1", "Other.C", &[nested], &[], Some(&families)));

        // Submodule is distinct from parent module -> orphan.
        assert!(InstInfo::compute_is_orphan("M.$f1", "M.Sub.C", &[Ty::con("M.Sub.T")], &[], Some(&families)));

        // Neither class nor any head tycon defined in M -> orphan (e.g. Uniplate Integer / Biplate (Ratio Integer) Integer).
        let ratio_int = Ty::app(Ty::con("GHC.Internal.Real.Ratio"), Ty::con("GHC.Internal.Bignum.Integer.Integer"));
        assert!(InstInfo::compute_is_orphan(
            "Data.Generics.Uniplate.Direct.$fBiplate_1",
            "Data.Generics.Uniplate.Operations.Biplate",
            &[ratio_int, Ty::con("GHC.Internal.Bignum.Integer.Integer")],
            &[],
            Some(&families),
        ));

        // Data family in M -> non-orphan; type synonym family in M -> orphan.
        assert!(!InstInfo::compute_is_orphan(
            "M.$f1",
            "Other.C",
            &[Ty::app(Ty::con("M.DataFam"), Ty::Gen(0))],
            &[],
            Some(&families),
        ));
        assert!(InstInfo::compute_is_orphan(
            "M.$f1",
            "Other.C",
            &[Ty::app(Ty::con("M.TypeFam"), Ty::Gen(0))],
            &[],
            Some(&families),
        ));

        // Poly-kinded head kind defined in M -> non-orphan.
        assert!(!InstInfo::compute_is_orphan(
            "M.$f1",
            "Other.C",
            &[Ty::Gen(0)],
            &[Some("kind:M.MyKind".into())],
            Some(&families),
        ));
    }

    #[test]
    fn instance_index_survives_boot_replacement_and_cache_extension() {
        let mut insts = Instances::default();
        insts.extend([instance("C", "c0"), instance("D", "d0"), instance("C", "c1"), instance("D", "d1")]);
        // Replacing a boot-file entry shifts entries of every class, and registers the
        // replacement last. Cached additions use the same extension path.
        let old = insts.position("D", |i| i.dict == "d0").unwrap();
        assert_eq!(insts.remove(old).dict, "d0");
        insts.extend([instance("D", "d0"), instance("C", "c2")]);
        let names = |class| insts.for_class(class).map(|i| i.dict.as_str()).collect::<Vec<_>>();
        assert_eq!(names("C"), ["c0", "c1", "c2"]);
        assert_eq!(names("D"), ["d1", "d0"]);
        assert!(names("Missing").is_empty());
        assert_eq!(insts.position("D", |i| i.dict == "d0"), Some(3));
        assert_eq!(insts.since(3).iter().map(|i| i.dict.as_str()).collect::<Vec<_>>(), ["d0", "c2"]);
    }

    #[test]
    fn instance_head_and_module_indices_preserve_order_and_wildcards() {
        let mut insts = Instances::default();
        let list_a = Ty::app(Ty::con("[]"), Ty::Gen(0));
        let f_int = Ty::app(Ty::Gen(0), Ty::con("Int"));
        insts.push(instance_with_head("Eq", "Mod.A.$f1", Ty::con("Int")));
        insts.push(instance_with_head("Eq", "Mod.A.$f2", Ty::Gen(0)));
        insts.push(instance_with_head("Eq", "Mod.B.$f3", list_a.clone()));
        insts.push(instance_with_head("Eq", "Mod.B.$f4", f_int));
        insts.push(instance_with_head("Eq", "Mod.A.Sub.$f5", Ty::con("Int")));

        fn dicts_for<'a>(insts: &'a Instances, h: Option<&Ty>) -> Vec<&'a str> {
            insts.for_class_head("Eq", h).map(|i| i.dict.as_str()).collect()
        }
        assert_eq!(dicts_for(&insts, Some(&Ty::con("Int"))), ["Mod.A.$f1", "Mod.A.$f2", "Mod.B.$f4", "Mod.A.Sub.$f5"]);
        assert_eq!(dicts_for(&insts, Some(&Ty::app(Ty::con("[]"), Ty::con("Char")))), ["Mod.A.$f2", "Mod.B.$f3", "Mod.B.$f4"]);
        assert_eq!(dicts_for(&insts, Some(&Ty::con("Bool"))), ["Mod.A.$f2", "Mod.B.$f4"]);
        assert_eq!(dicts_for(&insts, Some(&Ty::Meta(0))), ["Mod.A.$f1", "Mod.A.$f2", "Mod.B.$f3", "Mod.B.$f4", "Mod.A.Sub.$f5"]);
        assert_eq!(dicts_for(&insts, None), ["Mod.A.$f1", "Mod.A.$f2", "Mod.B.$f3", "Mod.B.$f4", "Mod.A.Sub.$f5"]);

        let mod_a: Vec<&str> = insts.for_module("Mod.A").map(|i| i.dict.as_str()).collect();
        assert_eq!(mod_a, ["Mod.A.$f1", "Mod.A.$f2"]);
        let mod_sub: Vec<&str> = insts.for_module("Mod.A.Sub").map(|i| i.dict.as_str()).collect();
        assert_eq!(mod_sub, ["Mod.A.Sub.$f5"]);

        // Boot replacement shifts indices across by_con, wild, and by_module.
        insts.push(instance_with_head("Eq", "Mod.A.$f2", Ty::Gen(0)));
        assert_eq!(dicts_for(&insts, Some(&Ty::con("Int"))), ["Mod.A.$f1", "Mod.B.$f4", "Mod.A.Sub.$f5", "Mod.A.$f2"]);
        let mod_a_after: Vec<&str> = insts.for_module("Mod.A").map(|i| i.dict.as_str()).collect();
        assert_eq!(mod_a_after, ["Mod.A.$f1", "Mod.A.$f2"]);
    }
}

/// One equation of a type family: patterns over `Gen(0..nvars)`, and the right-hand side.
#[derive(Clone, Debug)]
pub struct FamEqn {
    pub nvars: u32,
    pub args: Vec<Ty>,
    pub rhs: Ty,
    /// The kind each pattern is annotated with (`(s :: Sizing)`), as the name of a type: the
    /// equations of a poly-kinded family can differ only in the kinds of their arguments.
    pub kinds: Vec<Option<String>>,
    /// A class's default for an associated type (`type Arg e = ()` in the class): it applies
    /// only where no instance's own equation does, so it is tried after them.
    pub default: bool,
    /// The kind of each pattern variable `Gen(i)` where the enclosing instance fixes it
    /// (`instance KnownSymbol sym => HasLink (sym :> sub)`: `sym :: Symbol`), in the notation
    /// of `InstInfo::var_kinds`. Empty when nothing is known.
    pub var_kinds: Vec<Option<String>>,
    /// The inferred kind of each implicit kind parameter of the family (`Kind::Gen(0..)`), in
    /// structural kind-tag notation (`None` when polymorphic or non-generative). Used to tell
    /// apart kind-disjoint equations of poly-kinded open families (such as `(<>)` in
    /// `first-class-families`: `(<>) a 'Nothing = a` vs `(<>) 'EQ b = b`). Empty when nothing
    /// is fixed.
    pub implicit_kinds: Vec<Option<String>>,
}

#[derive(Clone, Debug)]
pub struct FamilyInfo {
    pub arity: usize,
    pub data: bool,
    /// Closed families try their equations in order.
    pub closed: bool,
    pub equations: Vec<FamEqn>,
    /// The positions of the parameters the result determines (TypeFamilyDependencies).
    pub injective: Vec<usize>,
    /// For an associated family of a class, `Some(map)` where each entry maps a family
    /// parameter position to the corresponding class parameter index (`None` for extra
    /// non-class parameters). `None` for standalone (non-associated) families.
    pub assoc_params: Option<Vec<Option<usize>>>,
    /// For an associated family, the class it belongs to.
    pub assoc_class: Option<String>,
}

#[derive(Clone, Default)]
pub struct Env {
    /// Data declarations by global type name, with the module that declares them; standalone
    /// deriving needs the constructors of types declared elsewhere.
    pub data_decls: EnvMap<(String, crate::syntax::ast::DataDecl)>,
    /// Type families by global name.
    pub families: EnvMap<FamilyInfo>,
    pub tycons: EnvMap<TyConInfo>,
    pub synonyms: EnvMap<Synonym>,
    pub datacons: EnvMap<DataCon>,
    pub classes: EnvMap<ClassInfo>,
    pub instances: Instances,
    /// Types of all top-level values, including constructors, selectors and methods.
    pub values: EnvMap<Scheme>,
    /// Record field name to (constructor, position) pairs.
    pub fields: EnvMap<Vec<(String, usize)>>,
    /// Explicit role annotations (`type role T r1 r2 ...`) by global type constructor name.
    pub tycon_roles: EnvMap<Vec<crate::syntax::ast::Role>>,
    /// `{-# COMPLETE con1, con2, ... [:: TyCon] #-}` sets (global names).
    pub complete_sets: Vec<(Vec<String>, Option<String>)>,
    /// Required constraints from `pattern P :: req => ... -> res` signatures, keyed by global patsyn name.
    pub patsyn_req: EnvMap<Scheme>,
}
