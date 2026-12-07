//! Core-to-Core simplifications applied to whole programs.

use std::collections::VecDeque;

use crate::fx::{FxHashMap as HashMap, FxHashSet as HashSet};

use super::{Alt, Core, Lit, TopBind};

/// Replaces overloaded literals whose `Num`/`Fractional` dictionary is statically one of
/// the built-in instances with direct literals. The dictionary's evidence variable is
/// bound to the instance's global dictionary name, so the binding is found by name.
pub fn specialise_literals(binds: &mut [TopBind]) {
    let mut known: HashMap<String, String> = HashMap::default();
    for b in binds.iter() {
        collect_aliases(&b.body, &mut known);
        if let Core::Var(g) = &b.body {
            known.insert(b.name.clone(), g.clone());
        }
    }
    for b in binds.iter_mut() {
        rewrite(&mut b.body, &known);
    }
}

fn dict_class(name: &str, aliases: &HashMap<String, String>) -> Option<&'static str> {
    let mut name = name;
    for _ in 0..16 {
        match aliases.get(name) {
            Some(next) => name = next,
            None => return builtin_dict_class(name),
        }
    }
    None
}

fn builtin_dict_class(global: &str) -> Option<&'static str> {
    let (module, rest) = global.split_once(".$f")?;
    let classes: &[(&str, &str)] = match module {
        "GHC.Internal.Num" => &[("NumInt_", "Int"), ("NumInteger_", "Integer")],
        "GHC.Internal.Float" => &[("NumDouble_", "Double"), ("FractionalDouble_", "FractionalDouble")],
        _ => return None,
    };
    for (prefix, class) in classes {
        if let Some(index) = rest.strip_prefix(prefix) {
            if !index.is_empty() && index.bytes().all(|b| b.is_ascii_digit()) {
                return Some(class);
            }
        }
    }
    None
}

fn rewrite(c: &mut Core, known: &HashMap<String, String>) {
    // fromInteger d lit, with d a known dictionary
    if let Core::App(f, arg) = c {
        if let Core::App(g, dict) = f.as_ref() {
            if let (Core::Var(fname), Core::Var(ev)) = (g.as_ref(), dict.as_ref()) {
                if fname == "GHC.Internal.Num.fromInteger" {
                    if let (Some(cls), Core::Lit(Lit::Integer(s))) = (dict_class(ev, known), arg.as_ref()) {
                        match cls {
                            "Int" => {
                                if let Ok(v) = s.parse::<i64>() {
                                    *c = Core::Lit(Lit::Int(v));
                                    return;
                                }
                            }
                            "Integer" => {
                                *c = Core::Lit(Lit::Integer(s.clone()));
                                return;
                            }
                            "Double" => {
                                if let Ok(value) = s.parse::<f64>() {
                                    *c = Core::Lit(Lit::Double(value));
                                    return;
                                }
                            }
                            _ => {}
                        }
                    }
                }
                if fname == "GHC.Internal.Real.fromRational" {
                    if let (Some("FractionalDouble"), Core::Prim(p, pargs)) =
                        (dict_class(ev, known), arg.as_ref())
                    {
                        if let ("ratioLit", [Core::Lit(Lit::Frac(s))]) = (p.as_str(), pargs.as_slice()) {
                            if let Ok(value) = s.parse::<f64>() {
                                *c = Core::Lit(Lit::Double(value));
                                return;
                            }
                        }
                    }
                }
            }
        }
    }
    match c {
        Core::App(f, a) => {
            rewrite(f, known);
            rewrite(a, known);
        }
        Core::Lam(_, b) => rewrite(b, known),
        Core::Let(binds, body) => {
            for (_, b) in binds.iter_mut() {
                rewrite(b, known);
            }
            rewrite(body, known);
        }
        Core::Case(s, _, alts) => {
            rewrite(s, known);
            for a in alts.iter_mut() {
                match a {
                    Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => rewrite(b, known),
                }
            }
        }
        Core::Con(_, args) | Core::Prim(_, args) => args.iter_mut().for_each(|a| rewrite(a, known)),
        _ => {}
    }
}

/// Resolves method selections from known dictionaries. A selector applied to a constant
/// instance dictionary becomes a direct reference to that instance's method.
pub fn resolve_known_methods(binds: &mut [TopBind]) {
    // Method selectors: `\d -> case d of C .. x .. -> x` gives the field index.
    let mut selectors: HashMap<String, (String, usize)> = HashMap::default();
    // A constant dictionary can mix global methods with lazy default applications.
    // Record each global field independently; selecting it does not force the other fields.
    let mut dicts: HashMap<String, (String, Vec<Option<String>>)> = HashMap::default();
    // Aliases of globals (evidence bound to a dictionary, or a dictionary bound to another).
    let mut aliases: HashMap<String, String> = HashMap::default();
    for b in binds.iter() {
        collect_aliases(&b.body, &mut aliases);
        if let Core::Var(g) = &b.body {
            aliases.insert(b.name.clone(), g.clone());
        }
        if let Some(index) = selector_index(&b.body) {
            selectors.insert(b.name.clone(), index);
        }
        if let Core::Con(con, fields) = &b.body {
            if b.name.contains(".$f") {
                let globals = fields.iter().map(|field| match field {
                    Core::Var(name) => Some(name.clone()),
                    _ => None,
                }).collect();
                dicts.insert(b.name.clone(), (con.clone(), globals));
            }
        }
    }
    for b in binds.iter_mut() {
        rewrite_selection(&mut b.body, &selectors, &dicts, &aliases);
    }
}

fn selector_index(c: &Core) -> Option<(String, usize)> {
    if let Core::Lam(d, body) = c {
        if let Core::Case(scrut, _, alts) = body.as_ref() {
            if matches!(scrut.as_ref(), Core::Var(v) if v == d) {
                if let [Alt::Con(con, vars, Core::Var(field))] = alts.as_slice() {
                    return vars.iter().position(|v| v == field).map(|index| (con.clone(), index));
                }
            }
        }
    }
    None
}

fn collect_aliases(c: &Core, aliases: &mut HashMap<String, String>) {
    match c {
        Core::Let(binds, body) => {
            for (n, b) in binds {
                if let Core::Var(g) = b {
                    aliases.insert(n.clone(), g.clone());
                }
                collect_aliases(b, aliases);
            }
            collect_aliases(body, aliases);
        }
        Core::App(f, a) => {
            collect_aliases(f, aliases);
            collect_aliases(a, aliases);
        }
        Core::Lam(_, b) => collect_aliases(b, aliases),
        Core::Case(s, _, alts) => {
            collect_aliases(s, aliases);
            for a in alts {
                match a {
                    Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => collect_aliases(b, aliases),
                }
            }
        }
        Core::Con(_, args) | Core::Prim(_, args) => args.iter().for_each(|a| collect_aliases(a, aliases)),
        _ => {}
    }
}

fn resolve_alias<'a>(mut cur: &'a str, aliases: &'a HashMap<String, String>) -> Option<&'a str> {
    for _ in 0..16 {
        match aliases.get(cur) {
            Some(next) => cur = next.as_str(),
            None => return Some(cur),
        }
    }
    None
}

fn rewrite_selection(
    c: &mut Core,
    selectors: &HashMap<String, (String, usize)>,
    dicts: &HashMap<String, (String, Vec<Option<String>>)>,
    aliases: &HashMap<String, String>,
) {
    match c {
        Core::App(f, a) => {
            rewrite_selection(f, selectors, dicts, aliases);
            rewrite_selection(a, selectors, dicts, aliases);
            if let (Core::Var(sel), Core::Var(d)) = (f.as_ref(), a.as_ref()) {
                if let Some((expected_con, index)) = selectors.get(sel.as_str()) {
                    if let Some(dict) = resolve_alias(d.as_str(), aliases) {
                        if let Some((actual_con, fields)) = dicts.get(dict) {
                            if expected_con == actual_con {
                                if let Some(Some(method)) = fields.get(*index) {
                                    *c = Core::Var(method.clone());
                                }
                            }
                        }
                    }
                }
            }
        }
        Core::Lam(_, b) => rewrite_selection(b, selectors, dicts, aliases),
        Core::Let(binds, body) => {
            for (_, b) in binds.iter_mut() {
                rewrite_selection(b, selectors, dicts, aliases);
            }
            rewrite_selection(body, selectors, dicts, aliases);
        }
        Core::Case(s, _, alts) => {
            rewrite_selection(s, selectors, dicts, aliases);
            for a in alts.iter_mut() {
                match a {
                    Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => rewrite_selection(b, selectors, dicts, aliases),
                }
            }
        }
        Core::Con(_, args) | Core::Prim(_, args) => {
            args.iter_mut().for_each(|a| rewrite_selection(a, selectors, dicts, aliases))
        }
        _ => {}
    }
}

/// Remove local bindings that only forward to another variable. The target computation remains
/// shared, and recursive alias cycles retain their original thunks.
///
/// An alias whose name or target is bound more than once in the binding (matcher alternatives
/// clone binders; unsimplified Core reuses names) or shadows a global is kept: substituting it
/// could capture. The rest of the binding is still cleaned: a kept alias would be a thunk of its
/// own, a different object to `casArray#` and `reallyUnsafePtrEquality#`.
pub fn eliminate_alias_thunks(binds: &mut [TopBind]) {
        let globals: HashSet<String> = binds.iter().map(|b| b.name.clone()).collect();
    for bind in binds {
        let mut bound = HashSet::default();
        let mut unsafe_names = HashSet::default();
        let mut aliases = HashMap::default();
        local_aliases(&bind.body, &mut bound, &mut unsafe_names, &mut aliases);
        unsafe_names.extend(bound.iter().filter(|n| globals.contains(*n)).cloned());
        aliases.retain(|name, target| !unsafe_names.contains(name) && !unsafe_names.contains(target));
        if aliases.is_empty() {
            continue;
        }
        let mut resolved = HashMap::default();
        for name in aliases.keys() {
            let mut target = name.as_str();
            for _ in 0..=16 {
                match aliases.get(target) {
                    Some(next) => target = next,
                    None => {
                        resolved.insert(name.clone(), target.to_string());
                        break;
                    }
                }
            }
        }
        drop_aliases(&mut bind.body, &resolved);
    }
}

/// Collects the binders of `c` (those bound twice into `twice`) and its `let x = y` aliases.
fn local_aliases(
    c: &Core,
    bound: &mut HashSet<String>,
    twice: &mut HashSet<String>,
    aliases: &mut HashMap<String, String>,
) {
    fn bind(name: &String, bound: &mut HashSet<String>, twice: &mut HashSet<String>) {
        if !bound.insert(name.clone()) {
            twice.insert(name.clone());
        }
    }
    match c {
        Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
        Core::App(f, a) => {
            local_aliases(f, bound, twice, aliases);
            local_aliases(a, bound, twice, aliases);
        }
        Core::Lam(name, body) => {
            bind(name, bound, twice);
            local_aliases(body, bound, twice, aliases);
        }
        Core::Let(bindings, body) => {
            for (name, rhs) in bindings {
                bind(name, bound, twice);
                if let Core::Var(target) = rhs {
                    aliases.insert(name.clone(), target.clone());
                }
            }
            for (_, rhs) in bindings {
                local_aliases(rhs, bound, twice, aliases);
            }
            local_aliases(body, bound, twice, aliases);
        }
        Core::Case(scrut, binder, alts) => {
            local_aliases(scrut, bound, twice, aliases);
            bind(binder, bound, twice);
            for alt in alts {
                match alt {
                    Alt::Con(_, vars, body) => {
                        vars.iter().for_each(|v| bind(v, bound, twice));
                        local_aliases(body, bound, twice, aliases);
                    }
                    Alt::Lit(_, body) | Alt::Default(body) => local_aliases(body, bound, twice, aliases),
                }
            }
        }
        Core::Con(_, args) | Core::Prim(_, args) => args.iter().for_each(|a| local_aliases(a, bound, twice, aliases)),
    }
}

fn drop_aliases(c: &mut Core, resolved: &HashMap<String, String>) {
    match c {
        Core::Var(name) => {
            if let Some(target) = resolved.get(name) {
                *name = target.clone();
            }
        }
        Core::Lit(_) | Core::Fail(_) => {}
        Core::App(f, a) => {
            drop_aliases(f, resolved);
            drop_aliases(a, resolved);
        }
        Core::Lam(_, body) => drop_aliases(body, resolved),
        Core::Let(bindings, body) => {
            bindings.retain(|(name, _)| !resolved.contains_key(name));
            for (_, rhs) in bindings.iter_mut() {
                drop_aliases(rhs, resolved);
            }
            drop_aliases(body, resolved);
            if bindings.is_empty() {
                let Core::Let(_, body) = std::mem::replace(c, Core::Fail(String::new())) else { unreachable!() };
                *c = *body;
            }
        }
        Core::Case(scrut, _, alts) => {
            drop_aliases(scrut, resolved);
            for alt in alts {
                match alt {
                    Alt::Con(_, _, body) | Alt::Lit(_, body) | Alt::Default(body) => drop_aliases(body, resolved),
                }
            }
        }
        Core::Con(_, args) | Core::Prim(_, args) => args.iter_mut().for_each(|a| drop_aliases(a, resolved)),
    }
}

/// The sized `Int8#`..`Word64#` operations that are their full-width base operation (a sized
/// value is held extended to the full width): comparisons, `quotRem`, the 64-bit aliases, and
/// the widening conversions (`word8ToWord#` keeps the value). Renamed to the base operation,
/// they are folded, known strict and compiled inline like it, instead of each call going to the
/// runtime by name (aeson's escaping compares every output byte as a `Word8`).
pub fn base_sized_prims(binds: &mut [TopBind]) {
    fn base(name: &str) -> Option<&'static str> {
        match name {
            "word8ToWord#" | "word16ToWord#" | "word32ToWord#" | "word64ToWord#" | "wordToWord64#" | "int64ToWord64#" | "word64ToWord64#" => Some("int2Word#"),
            "int8ToInt#" | "int16ToInt#" | "int32ToInt#" | "int64ToInt#" | "intToInt64#" | "word64ToInt64#" | "int64ToInt64#" | "word8ToInt#" | "word16ToInt#" | "word32ToInt#" | "word64ToInt#" => Some("word2Int#"),
            _ => match crate::interp::prims_ghc::sized_alias(name) {
                Some((b, None)) => Some(b),
                _ => None,
            },
        }
    }
    fn go(c: &mut Core) {
        match c {
            Core::App(f, a) => {
                go(f);
                go(a);
            }
            Core::Lam(_, b) => go(b),
            Core::Let(bs, body) => {
                bs.iter_mut().for_each(|(_, b)| go(b));
                go(body);
            }
            Core::Case(sc, _, alts) => {
                go(sc);
                for a in alts.iter_mut() {
                    let (Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b)) = a;
                    go(b);
                }
            }
            Core::Con(_, args) => args.iter_mut().for_each(go),
            Core::Prim(p, args) => {
                if let Some(b) = base(p) {
                    *p = b.to_string();
                }
                args.iter_mut().for_each(go);
            }
            _ => {}
        }
    }
    for b in binds.iter_mut() {
        go(&mut b.body);
    }
}

/// A foreign primitive is a global `\p1 .. pn -> Prim(name, [p1 .. pn])`. A saturated call
/// becomes the primitive applied directly to its argument expressions, so that `seq a b`
/// keeps `b` in tail position instead of returning it through a parameter variable.
pub fn inline_prim_wrappers(binds: &mut [TopBind]) {
    let mut wrappers: HashMap<String, (usize, String)> = HashMap::default();
    for b in binds.iter() {
        let mut names = Vec::new();
        let mut body = &b.body;
        while let Core::Lam(x, inner) = body {
            names.push(x.clone());
            body = inner;
        }
        if let Core::Prim(p, args) = body {
            let direct = !names.is_empty()
                && args.len() == names.len()
                && args.iter().zip(&names).all(|(a, n)| matches!(a, Core::Var(v) if v == n));
            if direct {
                wrappers.insert(b.name.clone(), (names.len(), p.clone()));
            }
        }
    }
    if wrappers.is_empty() {
        return;
    }
    for b in binds.iter_mut() {
        inline_calls(&mut b.body, &wrappers);
    }
}

fn inline_calls(c: &mut Core, wrappers: &HashMap<String, (usize, String)>) {
    match c {
        Core::App(f, a) => {
            inline_calls(f, wrappers);
            inline_calls(a, wrappers);
        }
        Core::Lam(_, b) => inline_calls(b, wrappers),
        Core::Let(binds, body) => {
            for (_, b) in binds.iter_mut() {
                inline_calls(b, wrappers);
            }
            inline_calls(body, wrappers);
        }
        Core::Case(s, _, alts) => {
            inline_calls(s, wrappers);
            for a in alts.iter_mut() {
                match a {
                    Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => inline_calls(b, wrappers),
                }
            }
        }
        Core::Con(_, args) | Core::Prim(_, args) => args.iter_mut().for_each(|a| inline_calls(a, wrappers)),
        _ => {}
    }
    // A saturated call of a wrapper: `w a1 .. an` with the wrapper's arity n.
    let mut n = 0;
    let mut head = &*c;
    while let Core::App(f, _) = head {
        n += 1;
        head = f;
    }
    let Core::Var(name) = head else { return };
    let Some((arity, prim)) = wrappers.get(name) else { return };
    if *arity != n {
        return;
    }
    let mut args = Vec::with_capacity(n);
    let mut cur = std::mem::replace(c, Core::Fail(String::new()));
    while let Core::App(f, a) = cur {
        args.push(*a);
        cur = *f;
    }
    args.reverse();
    *c = Core::Prim(prim.clone(), args);
}

/// Dominating pure-primitive CSE, wrapping `Int#` arithmetic identities (`(a +# b) -# a == b`,
/// `(a -# b) +# b == a`), and overflow-safe signed-64 `Int#` relational/loop-invariant bounds
/// elimination.
///
/// Returns the names of top-level bindings that were rewritten so the caller can run a targeted
/// cleanup pass (dropping dead branches and alias `case`s).
pub(crate) fn elim_redundant_int_checks(binds: &mut [TopBind]) -> HashSet<String> {
    let mut changed_binds = HashSet::default();
    for bind in binds.iter_mut() {
        if !has_prim(&bind.body) {
            continue;
        }
        let mut bound = HashSet::default();
        let mut shadowed = HashSet::default();
        collect_shadowed(&bind.body, &mut bound, &mut shadowed);
        let mut env = IntEnv::new(&shadowed);
        let mut changed = false;
        opt_expr(&mut bind.body, &mut env, &mut changed);
        if changed {
            changed_binds.insert(bind.name.clone());
        }
    }
    changed_binds
}

fn has_prim(c: &Core) -> bool {
    match c {
        Core::Prim(..) => true,
        Core::Var(_) | Core::Lit(_) | Core::Fail(_) => false,
        Core::App(f, a) => has_prim(f) || has_prim(a),
        Core::Lam(_, b) => has_prim(b),
        Core::Let(bs, b) => bs.iter().any(|(_, r)| has_prim(r)) || has_prim(b),
        Core::Case(s, _, alts) => {
            has_prim(s)
                || alts.iter().any(|a| match a {
                    Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => has_prim(b),
                })
        }
        Core::Con(_, args) => args.iter().any(has_prim),
    }
}

fn collect_shadowed(c: &Core, in_scope: &mut HashSet<String>, shadowed: &mut HashSet<String>) {
    fn enter(name: &String, in_scope: &mut HashSet<String>, shadowed: &mut HashSet<String>) -> bool {
        if !in_scope.insert(name.clone()) {
            shadowed.insert(name.clone());
            false
        } else {
            true
        }
    }
    match c {
        Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
        Core::App(f, a) => {
            collect_shadowed(f, in_scope, shadowed);
            collect_shadowed(a, in_scope, shadowed);
        }
        Core::Lam(p, b) => {
            let added = enter(p, in_scope, shadowed);
            collect_shadowed(b, in_scope, shadowed);
            if added {
                in_scope.remove(p);
            }
        }
        Core::Let(bs, b) => {
            let mut added = Vec::with_capacity(bs.len());
            for (n, _) in bs {
                if enter(n, in_scope, shadowed) {
                    added.push(n.clone());
                }
            }
            for (_, r) in bs {
                collect_shadowed(r, in_scope, shadowed);
            }
            collect_shadowed(b, in_scope, shadowed);
            for n in added {
                in_scope.remove(&n);
            }
        }
        Core::Case(s, binder, alts) => {
            collect_shadowed(s, in_scope, shadowed);
            let added_b = enter(binder, in_scope, shadowed);
            for a in alts {
                match a {
                    Alt::Con(_, vs, b) => {
                        let mut added_vs = Vec::with_capacity(vs.len());
                        for v in vs {
                            if enter(v, in_scope, shadowed) {
                                added_vs.push(v.clone());
                            }
                        }
                        collect_shadowed(b, in_scope, shadowed);
                        for v in added_vs {
                            in_scope.remove(&v);
                        }
                    }
                    Alt::Lit(_, b) | Alt::Default(b) => collect_shadowed(b, in_scope, shadowed),
                }
            }
            if added_b {
                in_scope.remove(binder);
            }
        }
        Core::Con(_, args) | Core::Prim(_, args) => {
            for a in args {
                collect_shadowed(a, in_scope, shadowed);
            }
        }
    }
}

fn collect_binders(c: &Core, out: &mut HashSet<String>) {
    match c {
        Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
        Core::App(f, a) => {
            collect_binders(f, out);
            collect_binders(a, out);
        }
        Core::Lam(p, b) => {
            out.insert(p.clone());
            collect_binders(b, out);
        }
        Core::Let(bs, b) => {
            for (n, r) in bs {
                out.insert(n.clone());
                collect_binders(r, out);
            }
            collect_binders(b, out);
        }
        Core::Case(s, binder, alts) => {
            collect_binders(s, out);
            out.insert(binder.clone());
            for a in alts {
                match a {
                    Alt::Con(_, vs, b) => {
                        out.extend(vs.iter().cloned());
                        collect_binders(b, out);
                    }
                    Alt::Lit(_, b) | Alt::Default(b) => collect_binders(b, out),
                }
            }
        }
        Core::Con(_, args) | Core::Prim(_, args) => {
            for a in args {
                collect_binders(a, out);
            }
        }
    }
}

fn expr_mentions(c: &Core, target: &str) -> bool {
    match c {
        Core::Var(v) => v == target,
        Core::Lit(_) | Core::Fail(_) => false,
        Core::App(f, a) => expr_mentions(f, target) || expr_mentions(a, target),
        Core::Lam(p, b) => p != target && expr_mentions(b, target),
        Core::Let(bs, b) => {
            if bs.iter().any(|(n, _)| n == target) {
                return false;
            }
            bs.iter().any(|(_, r)| expr_mentions(r, target)) || expr_mentions(b, target)
        }
        Core::Case(s, binder, alts) => {
            expr_mentions(s, target)
                || (binder != target
                    && alts.iter().any(|a| match a {
                        Alt::Con(_, vs, b) => !vs.iter().any(|v| v == target) && expr_mentions(b, target),
                        Alt::Lit(_, b) | Alt::Default(b) => expr_mentions(b, target),
                    }))
        }
        Core::Con(_, args) | Core::Prim(_, args) => args.iter().any(|a| expr_mentions(a, target)),
    }
}

#[derive(Clone, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
enum IAtom {
    Var(String),
    Lit(i64),
}

impl IAtom {
    fn to_core(&self) -> Core {
        match self {
            IAtom::Var(v) => Core::Var(v.clone()),
            IAtom::Lit(n) => Core::Lit(Lit::Int(*n)),
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
enum CmpOp {
    Eq,
    Ne,
    Lt,
    Le,
    Gt,
    Ge,
}

impl CmpOp {
    fn parse(p: &str) -> Option<Self> {
        match p {
            "==#" => Some(Self::Eq),
            "/=#" => Some(Self::Ne),
            "<#" => Some(Self::Lt),
            "<=#" => Some(Self::Le),
            ">#" => Some(Self::Gt),
            ">=#" => Some(Self::Ge),
            _ => None,
        }
    }

    fn negate(self) -> Self {
        match self {
            Self::Eq => Self::Ne,
            Self::Ne => Self::Eq,
            Self::Lt => Self::Ge,
            Self::Le => Self::Gt,
            Self::Gt => Self::Le,
            Self::Ge => Self::Lt,
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
enum IDef {
    Add(IAtom, IAtom),
    Sub(IAtom, IAtom),
    RangeSize(IAtom, IAtom),
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
enum CseArg {
    Var(String),
    Int(i64),
    Char(char),
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
struct CseKey {
    prim: String,
    args: Vec<CseArg>,
}

const MAX_FACTS: usize = 96;
const MAX_BFS_NODES: usize = 128;

#[derive(Clone)]
struct IntEnv<'a> {
    shadowed: &'a HashSet<String>,
    evaluated: HashSet<String>,
    aliases: HashMap<String, IAtom>,
    defs: HashMap<String, IDef>,
    cmps: HashMap<String, (CmpOp, IAtom, IAtom)>,
    cse: HashMap<CseKey, String>,
    le: Vec<(IAtom, IAtom)>,
    lt: Vec<(IAtom, IAtom)>,
    ne: Vec<(IAtom, IAtom)>,
}

impl<'a> IntEnv<'a> {
    fn new(shadowed: &'a HashSet<String>) -> Self {
        Self {
            shadowed,
            evaluated: HashSet::default(),
            aliases: HashMap::default(),
            defs: HashMap::default(),
            cmps: HashMap::default(),
            cse: HashMap::default(),
            le: Vec::new(),
            lt: Vec::new(),
            ne: Vec::new(),
        }
    }

    fn is_safe_var(&self, v: &str) -> bool {
        !self.shadowed.contains(v)
    }

    fn atom_from_core(&self, c: &Core) -> Option<IAtom> {
        match c {
            Core::Lit(Lit::Int(n)) => Some(IAtom::Lit(*n)),
            Core::Var(v) if self.is_safe_var(v) => Some(self.resolve(&IAtom::Var(v.clone()))),
            _ => None,
        }
    }

    fn resolve(&self, a: &IAtom) -> IAtom {
        let mut cur = a.clone();
        for _ in 0..16 {
            match &cur {
                IAtom::Var(v) => match self.aliases.get(v) {
                    Some(next) => cur = next.clone(),
                    None => return cur,
                },
                IAtom::Lit(_) => return cur,
            }
        }
        cur
    }

    fn is_core_atom_eval(&self, c: &Core) -> bool {
        match c {
            Core::Lit(Lit::Int(_) | Lit::Char(_) | Lit::Double(_)) => true,
            Core::Var(v) => self.is_safe_var(v) && self.evaluated.contains(v),
            _ => false,
        }
    }

    fn is_atom_eval(&self, a: &IAtom) -> bool {
        match a {
            IAtom::Lit(_) => true,
            IAtom::Var(v) => self.is_safe_var(v) && self.evaluated.contains(v),
        }
    }

    fn mark_eval(&mut self, v: &str) {
        if self.is_safe_var(v) {
            self.evaluated.insert(v.to_string());
        }
    }

    fn add_le(&mut self, a: IAtom, b: IAtom) {
        let a = self.resolve(&a);
        let b = self.resolve(&b);
        if a == b || self.le.len() >= MAX_FACTS {
            return;
        }
        if !self.le.contains(&(a.clone(), b.clone())) {
            self.le.push((a, b));
        }
    }

    fn add_lt(&mut self, a: IAtom, b: IAtom) {
        let a = self.resolve(&a);
        let b = self.resolve(&b);
        if self.lt.len() >= MAX_FACTS {
            return;
        }
        if !self.lt.contains(&(a.clone(), b.clone())) {
            self.lt.push((a.clone(), b.clone()));
        }
        self.add_ne(a, b);
    }

    fn add_ne(&mut self, a: IAtom, b: IAtom) {
        let a = self.resolve(&a);
        let b = self.resolve(&b);
        if self.ne.len() >= MAX_FACTS {
            return;
        }
        if !self.ne.contains(&(a.clone(), b.clone())) {
            self.ne.push((a.clone(), b.clone()));
        }
        if self.ne.len() < MAX_FACTS && !self.ne.contains(&(b.clone(), a.clone())) {
            self.ne.push((b, a));
        }
    }

    fn add_cmp(&mut self, op: CmpOp, a: IAtom, b: IAtom, truth: bool) {
        let op = if truth { op } else { op.negate() };
        match op {
            CmpOp::Le => self.add_le(a, b),
            CmpOp::Lt => self.add_lt(a, b),
            CmpOp::Ge => self.add_le(b, a),
            CmpOp::Gt => self.add_lt(b, a),
            CmpOp::Eq => {
                self.add_le(a.clone(), b.clone());
                self.add_le(b, a);
            }
            CmpOp::Ne => self.add_ne(a, b),
        }
    }

    fn is_ne(&self, a: &IAtom, b: &IAtom) -> bool {
        let a = self.resolve(a);
        let b = self.resolve(b);
        if let (IAtom::Lit(x), IAtom::Lit(y)) = (&a, &b) {
            return x != y;
        }
        self.ne.iter().any(|(u, v)| (*u == a && *v == b) || (*u == b && *v == a))
    }

    /// Directed reachability over `<=` / `<` edges plus literal ordering bridges.
    /// Returns `Some(true)` if `a < b`, `Some(false)` if `a <= b`, `None` otherwise.
    fn bfs_reach(&self, a: &IAtom, b: &IAtom) -> Option<bool> {
        let a = self.resolve(a);
        let b = self.resolve(b);
        if a == b {
            return Some(false);
        }
        if let (IAtom::Lit(x), IAtom::Lit(y)) = (&a, &b) {
            return if x < y { Some(true) } else if x == y { Some(false) } else { None };
        }
        let mut queue: VecDeque<(IAtom, bool)> = VecDeque::new();
        let mut seen_le: HashSet<IAtom> = HashSet::default();
        let mut seen_lt: HashSet<IAtom> = HashSet::default();
        seen_le.insert(a.clone());
        queue.push_back((a, false));
        let mut found_le = false;
        let mut steps = 0usize;
        while let Some((u, strict)) = queue.pop_front() {
            steps += 1;
            if steps > MAX_BFS_NODES {
                break;
            }
            if u == b {
                if strict {
                    return Some(true);
                }
                found_le = true;
            }
            let mut push = |next: IAtom, next_strict: bool, q: &mut VecDeque<(IAtom, bool)>| {
                if next_strict {
                    if seen_lt.insert(next.clone()) {
                        seen_le.insert(next.clone());
                        q.push_back((next, true));
                    }
                } else if seen_le.insert(next.clone()) {
                    q.push_back((next, false));
                }
            };
            for (src, dst) in &self.le {
                if *src == u {
                    push(dst.clone(), strict, &mut queue);
                }
            }
            for (src, dst) in &self.lt {
                if *src == u {
                    push(dst.clone(), true, &mut queue);
                }
            }
            if let IAtom::Lit(k1) = u {
                if let IAtom::Lit(k2) = b {
                    if k1 < k2 {
                        return Some(true);
                    }
                    if k1 <= k2 {
                        if strict {
                            return Some(true);
                        }
                        found_le = true;
                    }
                }
                for (src, _) in self.le.iter().chain(self.lt.iter()) {
                    if let IAtom::Lit(k2) = src {
                        if k1 <= *k2 {
                            push(IAtom::Lit(*k2), strict || k1 < *k2, &mut queue);
                        }
                    }
                }
            }
        }
        if found_le {
            Some(false)
        } else {
            None
        }
    }

    fn prove_le(&self, a: &IAtom, b: &IAtom) -> bool {
        self.prove_le_d(a, b, 2)
    }

    fn prove_lt(&self, a: &IAtom, b: &IAtom) -> bool {
        self.prove_lt_d(a, b, 2)
    }

    fn prove_le_d(&self, a: &IAtom, b: &IAtom, depth: u8) -> bool {
        let a = self.resolve(a);
        let b = self.resolve(b);
        if self.bfs_reach(&a, &b).is_some() {
            return true;
        }
        if depth == 0 {
            return false;
        }
        let d1 = depth - 1;
        // Arithmetic rules when RHS is a defined variable `b = Sub(x, y)` or `b = Add(x, y)`.
        if let IAtom::Var(vb) = &b {
            if let Some(def) = self.defs.get(vb) {
                match def {
                    IDef::Sub(x, y) => {
                        // `0 <= y <= x` => `0 <= x - y` (no signed-64 overflow).
                        if self.prove_le_d(&a, &IAtom::Lit(0), d1)
                            && self.prove_le_d(&IAtom::Lit(0), y, d1)
                            && self.prove_le_d(y, x, d1)
                        {
                            return true;
                        }
                        // `a < x` => `a <= x - 1` (no signed-64 underflow).
                        if *y == IAtom::Lit(1) && self.prove_lt_d(&a, x, d1) {
                            return true;
                        }
                    }
                    IDef::Add(x, y) => {
                        if self.prove_le_into_add(&a, x, y, d1) || self.prove_le_into_add(&a, y, x, d1) {
                            return true;
                        }
                    }
                    IDef::RangeSize(..) => {}
                }
            }
        }
        // Arithmetic rules when LHS is a defined variable `a = Sub(x, y)` or `a = Add(x, y)`.
        if let IAtom::Var(va) = &a {
            if let Some(def) = self.defs.get(va) {
                match def {
                    IDef::Sub(x, y) => {
                        // `0 <= y <= x` => `x - y <= x` (no overflow).
                        if self.prove_le_d(&IAtom::Lit(0), y, d1)
                            && self.prove_le_d(y, x, d1)
                            && self.prove_le_d(x, &b, d1)
                        {
                            return true;
                        }
                        // Constant-bound subtraction: `0 <= c <= x <= hi` and `hi - c <= rb`
                        // => `x - c <= rb` (no signed-64 overflow/underflow).
                        if let (IAtom::Lit(c), IAtom::Lit(rb)) = (y, &b) {
                            if *c >= 0 && self.prove_le_d(&IAtom::Lit(*c), x, d1) {
                                if let Some(hi) = self.const_upper_bound(x) {
                                    if hi.checked_sub(*c).is_some_and(|u| u <= *rb) {
                                        return true;
                                    }
                                }
                            }
                        }
                        // `l < x` => `x - 1 < x <= b` (no underflow).
                        if *y == IAtom::Lit(1)
                            && self.has_strict_lower_bound(x, d1)
                            && self.prove_le_d(x, &b, d1)
                        {
                            return true;
                        }
                    }
                    IDef::Add(x, y) => {
                        if self.prove_add_le(x, y, &b, d1) || self.prove_add_le(y, x, &b, d1) {
                            return true;
                        }
                    }
                    IDef::RangeSize(..) => {}
                }
            }
        }
        false
    }

    /// Proves `lo <= x +# y` without signed-64 overflow.
    fn prove_le_into_add(&self, lo: &IAtom, x: &IAtom, y: &IAtom, d: u8) -> bool {
        // Unit increment `x +# 1#`: if `x < u` for some `u`, `x + 1` cannot overflow, so `x < x + 1`.
        if *y == IAtom::Lit(1)
            && self.prove_le_d(lo, x, d)
            && self.has_strict_upper_bound(x, d)
        {
            return true;
        }
        // Unit decrement `x +# -1#`: if `lo < x`, `x - 1` cannot underflow and `lo <= x - 1`.
        if *y == IAtom::Lit(-1) && self.prove_lt_d(lo, x, d) {
            return true;
        }
        // Bounded non-negative step: `0 <= x`, `0 <= y`, `lim = Sub(hi, y)` with `y <= hi` and `x <= lim`
        // => `0 <= x <= x + y <= hi <= i64::MAX` (no overflow).
        if self.prove_le_d(lo, x, d)
            && self.prove_le_d(&IAtom::Lit(0), x, d)
            && self.prove_le_d(&IAtom::Lit(0), y, d)
            && self.bounded_step_upper(x, y, d).is_some()
        {
            return true;
        }
        // Constant positive step `y = c > 0` with `0 <= x <= k` and `k + c <= i64::MAX`.
        if let IAtom::Lit(c) = *y {
            if c > 0 && self.prove_le_d(lo, x, d) && self.prove_le_d(&IAtom::Lit(0), x, d) {
                if let Some(k) = self.const_upper_bound(x) {
                    if k.checked_add(c).is_some() {
                        return true;
                    }
                }
            }
        }
        false
    }

    /// Proves `x +# y <= hi` without signed-64 overflow.
    fn prove_add_le(&self, x: &IAtom, y: &IAtom, hi: &IAtom, d: u8) -> bool {
        // Unit increment `x +# 1#`: `x < hi` => `x + 1 <= hi` (no overflow).
        if *y == IAtom::Lit(1) && self.prove_lt_d(x, hi, d) {
            return true;
        }
        // Unit decrement `x +# -1#`: if `l < x` for some `l`, `x - 1 < x <= hi`.
        if *y == IAtom::Lit(-1)
            && self.has_strict_lower_bound(x, d)
            && self.prove_le_d(x, hi, d)
        {
            return true;
        }
        // Bounded non-negative step: `0 <= x <= lim = hi0 - y` and `0 <= y <= hi0` => `x + y <= hi0 <= hi`.
        if self.prove_le_d(&IAtom::Lit(0), x, d) && self.prove_le_d(&IAtom::Lit(0), y, d) {
            if let Some(hi0) = self.bounded_step_upper(x, y, d) {
                if self.prove_le_d(&hi0, hi, d) {
                    return true;
                }
            }
        }
        // Constant positive step `y = c > 0` with `0 <= x <= k` and `k + c <= hi`.
        if let IAtom::Lit(c) = *y {
            if c > 0 && self.prove_le_d(&IAtom::Lit(0), x, d) {
                if let Some(k) = self.const_upper_bound(x) {
                    if let Some(sum) = k.checked_add(c) {
                        if self.prove_le_d(&IAtom::Lit(sum), hi, d) {
                            return true;
                        }
                    }
                }
            }
        }
        false
    }

    /// Checks if there is some `lim = Sub(hi, step)` with `step <= hi` and `x <= lim`, returning `Some(hi)`.
    fn bounded_step_upper(&self, x: &IAtom, step: &IAtom, d: u8) -> Option<IAtom> {
        let step = self.resolve(step);
        for (lim_var, def) in &self.defs {
            if let IDef::Sub(hi, s) = def {
                if self.resolve(s) == step
                    && self.prove_le_d(&step, hi, d)
                    && self.prove_le_d(x, &IAtom::Var(lim_var.clone()), d)
                {
                    return Some(self.resolve(hi));
                }
            }
        }
        None
    }

    fn has_strict_upper_bound(&self, x: &IAtom, d: u8) -> bool {
        let x = self.resolve(x);
        if let IAtom::Lit(k) = x {
            return k < i64::MAX;
        }
        for (_, dst) in self.lt.iter().chain(self.le.iter()) {
            if self.prove_lt_d(&x, dst, d) {
                return true;
            }
        }
        false
    }

    fn has_strict_lower_bound(&self, x: &IAtom, d: u8) -> bool {
        let x = self.resolve(x);
        if let IAtom::Lit(k) = x {
            return k > i64::MIN;
        }
        for (src, _) in self.lt.iter().chain(self.le.iter()) {
            if self.prove_lt_d(src, &x, d) {
                return true;
            }
        }
        false
    }

    fn const_upper_bound(&self, x: &IAtom) -> Option<i64> {
        let x = self.resolve(x);
        if let IAtom::Lit(k) = x {
            return Some(k);
        }
        let mut best: Option<i64> = None;
        for (_, dst) in self.le.iter().chain(self.lt.iter()) {
            if let IAtom::Lit(k) = *dst {
                if let Some(strict) = self.bfs_reach(&x, dst) {
                    let ub = if strict { k.checked_sub(1) } else { Some(k) };
                    if let Some(u) = ub {
                        best = Some(best.map_or(u, |b| b.min(u)));
                    }
                }
            }
        }
        best
    }

    fn prove_lt_d(&self, a: &IAtom, b: &IAtom, depth: u8) -> bool {
        let a = self.resolve(a);
        let b = self.resolve(b);
        match self.bfs_reach(&a, &b) {
            Some(true) => return true,
            Some(false) if self.is_ne(&a, &b) => return true,
            _ => {}
        }
        if depth == 0 {
            return false;
        }
        let d1 = depth - 1;
        if self.prove_le_d(&a, &b, d1) && self.is_ne(&a, &b) {
            return true;
        }
        // Range-size upper bound: `r = RangeSize(lo, hi)` (or `(hi -# lo) +# 1#`), `0 <= r`,
        // `0 <= lo <= x <= hi`, and `a = x -# lo` (or `lo == 0` and `a == x`) => `a < r`.
        if let IAtom::Var(vr) = &b {
            if let Some((r_lo, r_hi)) = self.range_size_bounds(vr) {
                if self.prove_le_d(&IAtom::Lit(0), &b, d1) && self.prove_le_d(&IAtom::Lit(0), &r_lo, d1) {
                    if let IAtom::Var(va) = &a {
                        if let Some(IDef::Sub(x, d_lo)) = self.defs.get(va) {
                            if self.resolve(d_lo) == r_lo
                                && self.prove_le_d(&r_lo, x, d1)
                                && self.prove_le_d(x, &r_hi, d1)
                            {
                                return true;
                            }
                        }
                    }
                    if r_lo == IAtom::Lit(0)
                        && self.prove_le_d(&IAtom::Lit(0), &a, d1)
                        && self.prove_le_d(&a, &r_hi, d1)
                    {
                        return true;
                    }
                }
            }
        }
        // `a = Sub(x, y)`: constant-bound subtraction (`0 <= c <= x <= hi && hi - c < rb`)
        // and unit decrement (`l < x && x <= b => x - 1 < b`).
        if let IAtom::Var(va) = &a {
            if let Some(IDef::Sub(x, y)) = self.defs.get(va) {
                if let (IAtom::Lit(c), IAtom::Lit(rb)) = (y, &b) {
                    if *c >= 0 && self.prove_le_d(&IAtom::Lit(*c), x, d1) {
                        if let Some(hi) = self.const_upper_bound(x) {
                            if hi.checked_sub(*c).is_some_and(|u| u < *rb) {
                                return true;
                            }
                        }
                    }
                }
                if *y == IAtom::Lit(1)
                    && self.has_strict_lower_bound(x, d1)
                    && self.prove_le_d(x, &b, d1)
                {
                    return true;
                }
            }
        }
        false
    }

    fn range_size_bounds(&self, vr: &str) -> Option<(IAtom, IAtom)> {
        match self.defs.get(vr)? {
            IDef::RangeSize(lo, hi) => Some((self.resolve(lo), self.resolve(hi))),
            IDef::Add(u, IAtom::Lit(1)) | IDef::Add(IAtom::Lit(1), u) => {
                let u = self.resolve(u);
                if let IAtom::Var(vu) = &u {
                    if let Some(IDef::Sub(hi, lo)) = self.defs.get(vu) {
                        return Some((self.resolve(lo), self.resolve(hi)));
                    }
                }
                Some((IAtom::Lit(0), u))
            }
            _ => None,
        }
    }

    fn eval_cmp(&self, op: CmpOp, a: &IAtom, b: &IAtom) -> Option<bool> {
        let a = self.resolve(a);
        let b = self.resolve(b);
        match op {
            CmpOp::Eq => {
                if a == b || (self.prove_le(&a, &b) && self.prove_le(&b, &a)) {
                    Some(true)
                } else if self.is_ne(&a, &b) || self.prove_lt(&a, &b) || self.prove_lt(&b, &a) {
                    Some(false)
                } else {
                    None
                }
            }
            CmpOp::Ne => self.eval_cmp(CmpOp::Eq, &a, &b).map(|v| !v),
            CmpOp::Le => {
                if self.prove_le(&a, &b) {
                    Some(true)
                } else if self.prove_lt(&b, &a) {
                    Some(false)
                } else {
                    None
                }
            }
            CmpOp::Lt => {
                if self.prove_lt(&a, &b) {
                    Some(true)
                } else if self.prove_le(&b, &a) {
                    Some(false)
                } else {
                    None
                }
            }
            CmpOp::Ge => self.eval_cmp(CmpOp::Le, &b, &a),
            CmpOp::Gt => self.eval_cmp(CmpOp::Lt, &b, &a),
        }
    }

    fn cse_key(&self, p: &str, args: &[Core]) -> Option<CseKey> {
        let pure = matches!(
            p,
            "+#" | "-#" | "*#" | "negateInt#" | "andI#" | "orI#" | "xorI#" | "notI#"
                | "plusWord#" | "minusWord#" | "timesWord#" | "and#" | "or#" | "xor#" | "not#"
                | "int2Word#" | "word2Int#"
                | "==#" | "/=#" | "<#" | "<=#" | ">#" | ">=#"
                | "eqWord#" | "neWord#" | "ltWord#" | "leWord#" | "gtWord#" | "geWord#"
                | "eqChar#" | "neChar#" | "ltChar#" | "leChar#" | "gtChar#" | "geChar#"
                | "uncheckedIShiftL#" | "uncheckedIShiftRA#" | "uncheckedIShiftRL#"
                | "uncheckedShiftL#" | "uncheckedShiftRL#"
        ) || (matches!(p, "quotInt#" | "remInt#")
            && matches!(args.get(1), Some(Core::Lit(Lit::Int(d))) if *d != 0 && *d != -1));
        if !pure {
            return None;
        }
        let mut cargs = Vec::with_capacity(args.len());
        for a in args {
            match a {
                Core::Var(v) if self.is_safe_var(v) => match self.resolve(&IAtom::Var(v.clone())) {
                    IAtom::Var(rv) => cargs.push(CseArg::Var(rv)),
                    IAtom::Lit(n) => cargs.push(CseArg::Int(n)),
                },
                Core::Lit(Lit::Int(n)) => cargs.push(CseArg::Int(*n)),
                Core::Lit(Lit::Char(ch)) => cargs.push(CseArg::Char(*ch)),
                _ => return None,
            }
        }
        let commutative = matches!(
            p,
            "+#" | "*#" | "andI#" | "orI#" | "xorI#" | "==#" | "/=#"
                | "plusWord#" | "timesWord#" | "and#" | "or#" | "xor#" | "eqWord#" | "neWord#"
                | "eqChar#" | "neChar#"
        );
        if commutative && cargs.len() == 2 && format!("{:?}", cargs[0]) > format!("{:?}", cargs[1]) {
            cargs.swap(0, 1);
        }
        Some(CseKey { prim: p.to_string(), args: cargs })
    }

    /// Wrapping-exact two's-complement identities:
    /// `(a +# b) -# a == b`, `(b +# a) -# a == b`, `(a -# b) +# b == a`, `b +# (a -# b) == a`.
    fn simplify_arith(&self, p: &str, args: &[Core]) -> Option<IAtom> {
        let [c0, c1] = args else { return None };
        if !self.is_core_atom_eval(c0) || !self.is_core_atom_eval(c1) {
            return None;
        }
        let a = self.atom_from_core(c0)?;
        let b = self.atom_from_core(c1)?;
        match p {
            "-#" => {
                if let IAtom::Var(va) = &a {
                    if let Some(IDef::Add(x, y)) = self.defs.get(va) {
                        let rx = self.resolve(x);
                        let ry = self.resolve(y);
                        if rx == b && self.is_atom_eval(&ry) {
                            return Some(ry);
                        }
                        if ry == b && self.is_atom_eval(&rx) {
                            return Some(rx);
                        }
                    }
                }
                None
            }
            "+#" => {
                if let IAtom::Var(va) = &a {
                    if let Some(IDef::Sub(x, y)) = self.defs.get(va) {
                        let rx = self.resolve(x);
                        let ry = self.resolve(y);
                        if ry == b && self.is_atom_eval(&rx) {
                            return Some(rx);
                        }
                    }
                }
                if let IAtom::Var(vb) = &b {
                    if let Some(IDef::Sub(x, y)) = self.defs.get(vb) {
                        let rx = self.resolve(x);
                        let ry = self.resolve(y);
                        if ry == a && self.is_atom_eval(&rx) {
                            return Some(rx);
                        }
                    }
                }
                None
            }
            _ => None,
        }
    }

    fn record_case_scrut(&mut self, scrut: &Core, binder: &str) {
        self.mark_eval(binder);
        match scrut {
            Core::Var(v) => {
                self.mark_eval(v);
                if self.is_safe_var(binder) && self.is_safe_var(v) {
                    let target = self.resolve(&IAtom::Var(v.clone()));
                    self.aliases.insert(binder.to_string(), target);
                }
            }
            Core::Lit(Lit::Int(n)) => {
                if self.is_safe_var(binder) {
                    self.aliases.insert(binder.to_string(), IAtom::Lit(*n));
                }
            }
            Core::Prim(p, args) => {
                if is_strict_int_prim(p) {
                    for a in args {
                        if let Core::Var(v) = a {
                            self.mark_eval(v);
                        }
                    }
                }
                if self.is_safe_var(binder) {
                    if let Some(key) = self.cse_key(p, args) {
                        self.cse.entry(key).or_insert_with(|| binder.to_string());
                    }
                    if let [c0, c1] = args.as_slice() {
                        if let (Some(a), Some(b)) = (self.atom_from_core(c0), self.atom_from_core(c1)) {
                            if let Some(op) = CmpOp::parse(p) {
                                self.cmps.insert(binder.to_string(), (op, a, b));
                            } else if p == "+#" {
                                self.defs.insert(binder.to_string(), IDef::Add(a, b));
                            } else if p == "-#" {
                                self.defs.insert(binder.to_string(), IDef::Sub(a, b));
                            }
                        }
                    }
                }
            }
            Core::Case(..) => {
                if self.is_safe_var(binder) {
                    if let Some((lo, hi)) = detect_range_size(scrut, self) {
                        self.defs.insert(binder.to_string(), IDef::RangeSize(lo, hi));
                    }
                }
            }
            _ => {}
        }
    }

    fn scrut_cmp(&self, scrut: &Core) -> Option<(CmpOp, IAtom, IAtom)> {
        match scrut {
            Core::Prim(p, args) => {
                let op = CmpOp::parse(p)?;
                let [c0, c1] = args.as_slice() else { return None };
                Some((op, self.atom_from_core(c0)?, self.atom_from_core(c1)?))
            }
            Core::Var(v) if self.is_safe_var(v) => {
                if let Some(info) = self.cmps.get(v) {
                    return Some(info.clone());
                }
                if let IAtom::Var(rv) = self.resolve(&IAtom::Var(v.clone())) {
                    return self.cmps.get(&rv).cloned();
                }
                None
            }
            _ => None,
        }
    }

    fn collect_atoms(&self) -> Vec<IAtom> {
        let mut out: Vec<IAtom> = vec![IAtom::Lit(0)];
        let mut seen: HashSet<IAtom> = HashSet::default();
        seen.insert(IAtom::Lit(0));
        let mut add = |a: &IAtom| {
            let a = self.resolve(a);
            if seen.insert(a.clone()) {
                out.push(a);
            }
        };
        for (a, b) in self.le.iter().chain(self.lt.iter()).chain(self.ne.iter()) {
            add(a);
            add(b);
        }
        for def in self.defs.values() {
            if let IDef::RangeSize(lo, hi) = def {
                add(lo);
                add(hi);
            }
        }
        out
    }
}

fn is_strict_int_prim(p: &str) -> bool {
    matches!(
        p,
        "+#" | "-#" | "*#" | "quotInt#" | "remInt#" | "andI#" | "orI#" | "xorI#" | "notI#"
            | "negateInt#" | "==#" | "/=#" | "<#" | "<=#" | ">#" | ">=#"
            | "uncheckedIShiftL#" | "uncheckedIShiftRA#" | "uncheckedIShiftRL#"
            | "eqChar#" | "neChar#" | "ltChar#" | "leChar#" | "gtChar#" | "geChar#"
            | "ord#" | "chr#" | "plusWord#" | "minusWord#" | "timesWord#" | "and#" | "or#" | "xor#"
            | "eqWord#" | "neWord#" | "ltWord#" | "leWord#" | "gtWord#" | "geWord#"
            | "uncheckedShiftL#" | "uncheckedShiftRL#" | "not#" | "int2Word#" | "word2Int#"
    )
}

/// Recognizes `Data.Array.Base.safeRangeSize` after inlining:
/// `case (lo <=# hi) of { 1# -> (hi -# lo) +# 1#; _ -> 0# }` (including `lo == 0#` simplified to `hi +# 1#`).
fn detect_range_size(scrut: &Core, env: &IntEnv<'_>) -> Option<(IAtom, IAtom)> {
    let Core::Case(cond, _, alts) = scrut else { return None };
    let (op, a, b) = env.scrut_cmp(cond)?;
    let (lo, hi) = match op {
        CmpOp::Le => (env.resolve(&a), env.resolve(&b)),
        CmpOp::Ge => (env.resolve(&b), env.resolve(&a)),
        _ => return None,
    };
    if alts.len() != 2 {
        return None;
    }
    let mut then_body: Option<&Core> = None;
    let mut else_zero = false;
    for alt in alts {
        match alt {
            Alt::Lit(Lit::Int(1), body) => then_body = Some(body),
            Alt::Lit(Lit::Int(0), Core::Lit(Lit::Int(0)))
            | Alt::Default(Core::Lit(Lit::Int(0))) => else_zero = true,
            _ => return None,
        }
    }
    if !else_zero {
        return None;
    }
    let then_body = then_body?;
    let is_add_one = |c: &Core, expected: &IAtom| -> bool {
        let Core::Prim(p, args) = c else { return false };
        if p != "+#" || args.len() != 2 {
            return false;
        }
        let a0 = match &args[0] {
            Core::Lit(Lit::Int(n)) => Some(IAtom::Lit(*n)),
            Core::Var(v) => Some(env.resolve(&IAtom::Var(v.clone()))),
            _ => None,
        };
        let a1 = match &args[1] {
            Core::Lit(Lit::Int(n)) => Some(IAtom::Lit(*n)),
            Core::Var(v) => Some(env.resolve(&IAtom::Var(v.clone()))),
            _ => None,
        };
        matches!(
            (a0, a1),
            (Some(x), Some(IAtom::Lit(1))) | (Some(IAtom::Lit(1)), Some(x)) if &x == expected
        )
    };
    // Case 1: `case <-# hi lo> as d of _ -> <+# d 1#>`
    if let Core::Case(sub, sub_b, sub_alts) = then_body {
        if let (Core::Prim(p, args), [Alt::Default(add_body)]) = (sub.as_ref(), sub_alts.as_slice()) {
            if p == "-#" && args.len() == 2 {
                if let (Some(s_hi), Some(s_lo)) = (env.atom_from_core(&args[0]), env.atom_from_core(&args[1])) {
                    if s_hi == hi && s_lo == lo && is_add_one(add_body, &IAtom::Var(sub_b.clone())) {
                        return Some((lo, hi));
                    }
                }
            }
        }
    }
    // Case 2: `lo == 0#` and `<+# hi 1#>`
    if lo == IAtom::Lit(0) && is_add_one(then_body, &hi) {
        return Some((lo, hi));
    }
    None
}

fn opt_expr(c: &mut Core, env: &mut IntEnv<'_>, changed: &mut bool) {
    match c {
        Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
        Core::App(f, a) => {
            opt_expr(f, env, changed);
            opt_expr(a, env, changed);
        }
        Core::Lam(_, body) => {
            let mut inner = env.clone();
            inner.cse.clear();
            opt_expr(body, &mut inner, changed);
        }
        Core::Con(_, args) => {
            for a in args {
                opt_expr(a, env, changed);
            }
        }
        Core::Prim(p, args) => {
            for a in args.iter_mut() {
                opt_expr(a, env, changed);
            }
            // 1. Wrapping-exact arithmetic identity `(a +# b) -# a == b`, `(a -# b) +# b == a`.
            if let Some(atom) = env.simplify_arith(p, args) {
                *c = atom.to_core();
                *changed = true;
                return;
            }
            // 2. Fold redundant Int# comparisons whose operands are already evaluated.
            if let Some(op) = CmpOp::parse(p) {
                if let [c0, c1] = args.as_slice() {
                    if env.is_core_atom_eval(c0) && env.is_core_atom_eval(c1) {
                        if let (Some(a), Some(b)) = (env.atom_from_core(c0), env.atom_from_core(c1)) {
                            if let Some(res) = env.eval_cmp(op, &a, &b) {
                                *c = Core::Lit(Lit::Int(if res { 1 } else { 0 }));
                                *changed = true;
                                return;
                            }
                        }
                    }
                }
            }
            // 3. Dominating pure-primitive CSE (only when all operands are evaluated).
            if args.iter().all(|a| env.is_core_atom_eval(a)) {
                if let Some(key) = env.cse_key(p, args) {
                    if let Some(prev) = env.cse.get(&key) {
                        *c = Core::Var(prev.clone());
                        *changed = true;
                    }
                }
            }
        }
        Core::Case(scrut, binder, alts) => {
            opt_expr(scrut, env, changed);
            // If the scrutinee resolves to a known Int literal and we have multiple lit/default
            // alts, prune unreachable alternatives immediately so dead branches never pollute
            // downstream analysis.
            let known_lit = match scrut.as_ref() {
                Core::Lit(Lit::Int(k)) => Some(*k),
                Core::Var(v) if env.is_safe_var(v) && env.evaluated.contains(v) => {
                    match env.resolve(&IAtom::Var(v.clone())) {
                        IAtom::Lit(k) => Some(k),
                        _ => None,
                    }
                }
                _ => None,
            };
            if let Some(k) = known_lit {
                if alts.len() > 1 && alts.iter().all(|a| !matches!(a, Alt::Con(..))) {
                    let matched = alts
                        .iter()
                        .position(|a| matches!(a, Alt::Lit(Lit::Int(m), _) if *m == k))
                        .or_else(|| alts.iter().position(|a| matches!(a, Alt::Default(_))));
                    if let Some(idx) = matched {
                        let chosen = alts.swap_remove(idx);
                        let body = match chosen {
                            Alt::Lit(_, b) | Alt::Default(b) | Alt::Con(_, _, b) => b,
                        };
                        **scrut = Core::Lit(Lit::Int(k));
                        *alts = vec![Alt::Default(body)];
                        *changed = true;
                    }
                }
            }
            let cmp_info = env.scrut_cmp(scrut);
            let mut base_env = env.clone();
            base_env.record_case_scrut(scrut, binder);
            let mut saw_lit_1 = false;
            let mut saw_lit_0 = false;
            for alt in alts.iter_mut() {
                let mut alt_env = base_env.clone();
                match alt {
                    Alt::Lit(Lit::Int(1), body) => {
                        saw_lit_1 = true;
                        if let Some((op, ref a, ref b)) = cmp_info {
                            alt_env.add_cmp(op, a.clone(), b.clone(), true);
                        }
                        if alt_env.is_safe_var(binder) {
                            alt_env.aliases.insert(binder.clone(), IAtom::Lit(1));
                        }
                        opt_expr(body, &mut alt_env, changed);
                    }
                    Alt::Lit(Lit::Int(0), body) => {
                        saw_lit_0 = true;
                        if let Some((op, ref a, ref b)) = cmp_info {
                            alt_env.add_cmp(op, a.clone(), b.clone(), false);
                        }
                        if alt_env.is_safe_var(binder) {
                            alt_env.aliases.insert(binder.clone(), IAtom::Lit(0));
                        }
                        opt_expr(body, &mut alt_env, changed);
                    }
                    Alt::Lit(Lit::Int(k), body) => {
                        if alt_env.is_safe_var(binder) {
                            alt_env.aliases.insert(binder.clone(), IAtom::Lit(*k));
                        }
                        opt_expr(body, &mut alt_env, changed);
                    }
                    Alt::Lit(_, body) | Alt::Con(_, _, body) => {
                        opt_expr(body, &mut alt_env, changed);
                    }
                    Alt::Default(body) => {
                        if let Some((op, ref a, ref b)) = cmp_info {
                            if saw_lit_1 && !saw_lit_0 {
                                alt_env.add_cmp(op, a.clone(), b.clone(), false);
                            } else if saw_lit_0 && !saw_lit_1 {
                                alt_env.add_cmp(op, a.clone(), b.clone(), true);
                            }
                        }
                        opt_expr(body, &mut alt_env, changed);
                    }
                }
            }
        }
        Core::Let(bindings, body) => {
            // Single-binding recursive local loop: try Houdini loop-invariant induction!
            if bindings.len() == 1 {
                let is_rec_loop = {
                    let (f, rhs) = &bindings[0];
                    env.is_safe_var(f) && matches!(rhs, Core::Lam(..)) && expr_mentions(rhs, f)
                };
                if is_rec_loop {
                    // Transform `body` first so entry calls have CSE/algebraic simplifications applied.
                    opt_expr(body, env, changed);
                    let f_name = bindings[0].0.clone();
                    let (ps, fn_body_ref) = split_lams_ref(&bindings[0].1);
                    let arity = ps.len();
                    let mut entry_calls: Vec<(Vec<Option<IAtom>>, IntEnv<'_>)> = Vec::new();
                    let mut escaped = false;
                    collect_calls_in(body, &f_name, arity, env, &mut entry_calls, &mut escaped);
                    if !escaped && !entry_calls.is_empty() {
                        // Also check `f` never escapes inside `fn_body`.
                        let mut dummy = Vec::new();
                        let mut fn_probe = env.clone();
                        fn_probe.cse.clear();
                        collect_calls_in(fn_body_ref, &f_name, arity, &fn_probe, &mut dummy, &mut escaped);
                    }
                    let mut fn_env = env.clone();
                    fn_env.cse.clear();
                    if !escaped && !entry_calls.is_empty() {
                        infer_loop_invariants(&f_name, &ps, fn_body_ref, &bindings[0].1, body, env, &entry_calls, &mut fn_env);
                    }
                    let fn_body_mut = split_lams_mut(&mut bindings[0].1);
                    opt_expr(fn_body_mut, &mut fn_env, changed);
                    return;
                }
            }
            for (_, rhs) in bindings.iter_mut() {
                let mut rhs_env = env.clone();
                opt_expr(rhs, &mut rhs_env, changed);
            }
            opt_expr(body, env, changed);
        }
    }
}

fn split_lams_ref(mut c: &Core) -> (Vec<String>, &Core) {
    let mut ps = Vec::new();
    while let Core::Lam(p, body) = c {
        ps.push(p.clone());
        c = body;
    }
    (ps, c)
}

fn split_lams_mut(mut c: &mut Core) -> &mut Core {
    while let Core::Lam(_, body) = c {
        c = body;
    }
    c
}

/// Scans `c` under `env`, collecting every saturated call `f a0 .. a_{arity-1}` with the
/// dominating `IntEnv` at that call site. Sets `*escaped = true` if `f` appears unsafely
/// (unsaturated or in a non-head position).
fn collect_calls_in<'a>(
    c: &Core,
    f: &str,
    arity: usize,
    env: &IntEnv<'a>,
    out: &mut Vec<(Vec<Option<IAtom>>, IntEnv<'a>)>,
    escaped: &mut bool,
) {
    if *escaped {
        return;
    }
    match c {
        Core::Var(v) => {
            if v == f {
                *escaped = true;
            }
        }
        Core::Lit(_) | Core::Fail(_) => {}
        Core::App(..) => {
            let mut cur = c;
            let mut args = Vec::new();
            while let Core::App(fun, arg) = cur {
                args.push(arg.as_ref());
                cur = fun;
            }
            args.reverse();
            if matches!(cur, Core::Var(v) if v == f) {
                if args.len() < arity {
                    *escaped = true;
                    return;
                }
                for a in &args {
                    collect_calls_in(a, f, arity, env, out, escaped);
                }
                if !*escaped {
                    let atoms = args[..arity].iter().map(|a| env.atom_from_core(a)).collect();
                    out.push((atoms, env.clone()));
                }
            } else {
                collect_calls_in(cur, f, arity, env, out, escaped);
                for a in args {
                    collect_calls_in(a, f, arity, env, out, escaped);
                }
            }
        }
        Core::Lam(p, b) => {
            if p != f {
                let mut inner = env.clone();
                inner.cse.clear();
                collect_calls_in(b, f, arity, &inner, out, escaped);
            }
        }
        Core::Let(bs, b) => {
            if bs.iter().any(|(n, _)| n == f) {
                return;
            }
            for (_, r) in bs {
                collect_calls_in(r, f, arity, env, out, escaped);
            }
            collect_calls_in(b, f, arity, env, out, escaped);
        }
        Core::Con(_, args) | Core::Prim(_, args) => {
            for a in args {
                collect_calls_in(a, f, arity, env, out, escaped);
            }
        }
        Core::Case(scrut, binder, alts) => {
            collect_calls_in(scrut, f, arity, env, out, escaped);
            if binder == f {
                return;
            }
            let cmp_info = env.scrut_cmp(scrut);
            let known_lit = match scrut.as_ref() {
                Core::Lit(Lit::Int(k)) => Some(*k),
                Core::Var(v) if env.is_safe_var(v) && env.evaluated.contains(v) => {
                    match env.resolve(&IAtom::Var(v.clone())) {
                        IAtom::Lit(k) => Some(k),
                        _ => None,
                    }
                }
                _ => None,
            };
            let mut base = env.clone();
            base.record_case_scrut(scrut, binder);
            let mut saw_lit_1 = false;
            let mut saw_lit_0 = false;
            for alt in alts {
                let mut alt_env = base.clone();
                match alt {
                    Alt::Lit(Lit::Int(1), body) => {
                        saw_lit_1 = true;
                        if known_lit.is_some_and(|k| k != 1) {
                            continue;
                        }
                        if let Some((op, ref a, ref b)) = cmp_info {
                            if env.eval_cmp(op, a, b) == Some(false) {
                                continue;
                            }
                            alt_env.add_cmp(op, a.clone(), b.clone(), true);
                        }
                        if alt_env.is_safe_var(binder) {
                            alt_env.aliases.insert(binder.clone(), IAtom::Lit(1));
                        }
                        collect_calls_in(body, f, arity, &alt_env, out, escaped);
                    }
                    Alt::Lit(Lit::Int(0), body) => {
                        saw_lit_0 = true;
                        if known_lit.is_some_and(|k| k != 0) {
                            continue;
                        }
                        if let Some((op, ref a, ref b)) = cmp_info {
                            if env.eval_cmp(op, a, b) == Some(true) {
                                continue;
                            }
                            alt_env.add_cmp(op, a.clone(), b.clone(), false);
                        }
                        if alt_env.is_safe_var(binder) {
                            alt_env.aliases.insert(binder.clone(), IAtom::Lit(0));
                        }
                        collect_calls_in(body, f, arity, &alt_env, out, escaped);
                    }
                    Alt::Lit(Lit::Int(k), body) => {
                        if known_lit.is_some_and(|kl| kl != *k) {
                            continue;
                        }
                        if alt_env.is_safe_var(binder) {
                            alt_env.aliases.insert(binder.clone(), IAtom::Lit(*k));
                        }
                        collect_calls_in(body, f, arity, &alt_env, out, escaped);
                    }
                    Alt::Lit(_, body) => {
                        collect_calls_in(body, f, arity, &alt_env, out, escaped);
                    }
                    Alt::Con(_, vs, body) => {
                        if !vs.iter().any(|v| v == f) {
                            collect_calls_in(body, f, arity, &alt_env, out, escaped);
                        }
                    }
                    Alt::Default(body) => {
                        if let Some(kl) = known_lit {
                            if (kl == 1 && saw_lit_1) || (kl == 0 && saw_lit_0) {
                                continue;
                            }
                        }
                        if let Some((op, ref a, ref b)) = cmp_info {
                            if saw_lit_1 && !saw_lit_0 {
                                if env.eval_cmp(op, a, b) == Some(true) {
                                    continue;
                                }
                                alt_env.add_cmp(op, a.clone(), b.clone(), false);
                            } else if saw_lit_0 && !saw_lit_1 {
                                if env.eval_cmp(op, a, b) == Some(false) {
                                    continue;
                                }
                                alt_env.add_cmp(op, a.clone(), b.clone(), true);
                            }
                        }
                        collect_calls_in(body, f, arity, &alt_env, out, escaped);
                    }
                }
            }
        }
    }
}

/// Houdini fixed-point loop-invariant inference: starts from outer lower/upper bounds proven at
/// ALL entry calls to `f`, and drops any candidate not preserved at ALL recursive calls inside
/// `fn_body` until a sound inductive invariant is reached.
fn infer_loop_invariants<'a>(
    f_name: &str,
    ps: &[String],
    fn_body: &Core,
    rhs: &Core,
    let_body: &Core,
    outer_env: &IntEnv<'a>,
    entry_calls: &[(Vec<Option<IAtom>>, IntEnv<'a>)],
    fn_env: &mut IntEnv<'a>,
) {
    let mut non_outer = HashSet::default();
    non_outer.insert(f_name.to_string());
    collect_binders(rhs, &mut non_outer);
    collect_binders(let_body, &mut non_outer);
    let is_outer = |a: &IAtom| -> bool {
        match a {
            IAtom::Lit(_) => true,
            IAtom::Var(v) => outer_env.is_safe_var(v) && !non_outer.contains(v),
        }
    };

    let arity = ps.len();
    let mut cand_lo: Vec<Vec<IAtom>> = vec![Vec::new(); arity];
    let mut cand_hi: Vec<Vec<IAtom>> = vec![Vec::new(); arity];
    let mut eval_ok: Vec<bool> = vec![false; arity];

    // Gather candidate outer atoms from the first entry call + outer env.
    let mut pool = entry_calls[0].1.collect_atoms();
    for a in outer_env.collect_atoms() {
        if !pool.contains(&a) {
            pool.push(a);
        }
    }
    for (k, p) in ps.iter().enumerate() {
        if !outer_env.is_safe_var(p) {
            continue;
        }
        if !entry_calls.iter().all(|(args, _)| args.get(k).and_then(|o| o.as_ref()).is_some()) {
            continue;
        }
        eval_ok[k] = entry_calls
            .iter()
            .all(|(args, eenv)| args[k].as_ref().is_some_and(|a| eenv.is_atom_eval(a)));

        let mut local_pool = pool.clone();
        if let Some(a0) = &entry_calls[0].0[k] {
            if !local_pool.contains(a0) {
                local_pool.push(a0.clone());
            }
        }
        for u in &local_pool {
            if !is_outer(u) {
                continue;
            }
            if cand_lo[k].len() < 24
                && entry_calls
                    .iter()
                    .all(|(args, eenv)| eenv.prove_le(u, args[k].as_ref().unwrap()))
            {
                cand_lo[k].push(u.clone());
            }
            if cand_hi[k].len() < 24
                && entry_calls
                    .iter()
                    .all(|(args, eenv)| eenv.prove_le(args[k].as_ref().unwrap(), u))
            {
                cand_hi[k].push(u.clone());
            }
        }
    }

    if cand_lo.iter().all(|v| v.is_empty())
        && cand_hi.iter().all(|v| v.is_empty())
        && eval_ok.iter().all(|&b| !b)
    {
        return;
    }

    let mut converged = false;
    for _ in 0..16 {
        let mut trial = outer_env.clone();
        trial.cse.clear();
        for (k, p) in ps.iter().enumerate() {
            let pv = IAtom::Var(p.clone());
            for lo in &cand_lo[k] {
                trial.add_le(lo.clone(), pv.clone());
            }
            for hi in &cand_hi[k] {
                trial.add_le(pv.clone(), hi.clone());
            }
            if eval_ok[k] {
                trial.mark_eval(p);
            }
        }
        let mut rec_calls = Vec::new();
        let mut escaped = false;
        collect_calls_in(fn_body, f_name, arity, &trial, &mut rec_calls, &mut escaped);
        if escaped {
            return;
        }
        let mut dropped = false;
        for k in 0..arity {
            let before_lo = cand_lo[k].len();
            cand_lo[k].retain(|lo| {
                rec_calls
                    .iter()
                    .all(|(args, renv)| args[k].as_ref().is_some_and(|a| renv.prove_le(lo, a)))
            });
            if cand_lo[k].len() != before_lo {
                dropped = true;
            }
            let before_hi = cand_hi[k].len();
            cand_hi[k].retain(|hi| {
                rec_calls
                    .iter()
                    .all(|(args, renv)| args[k].as_ref().is_some_and(|a| renv.prove_le(a, hi)))
            });
            if cand_hi[k].len() != before_hi {
                dropped = true;
            }
            if eval_ok[k]
                && !rec_calls
                    .iter()
                    .all(|(args, renv)| args[k].as_ref().is_some_and(|a| renv.is_atom_eval(a)))
            {
                eval_ok[k] = false;
                dropped = true;
            }
        }
        if !dropped {
            converged = true;
            break;
        }
    }
    if !converged {
        return;
    }

    for (k, p) in ps.iter().enumerate() {
        let pv = IAtom::Var(p.clone());
        for lo in &cand_lo[k] {
            fn_env.add_le(lo.clone(), pv.clone());
        }
        for hi in &cand_hi[k] {
            fn_env.add_le(pv.clone(), hi.clone());
        }
        if eval_ok[k] {
            fn_env.mark_eval(p);
        }
    }
}

#[cfg(test)]
mod literal_tests {
    use super::*;

    fn integer(function: &str, dictionary: &str, text: &str) -> Core {
        Core::App(Box::new(Core::App(Box::new(Core::Var(function.into())), Box::new(Core::Var(dictionary.into())))),
                  Box::new(Core::Lit(Lit::Integer(text.into()))))
    }

    fn fractional(dictionary: &str, text: &str) -> Core {
        Core::App(Box::new(Core::App(Box::new(Core::Var("GHC.Internal.Real.fromRational".into())), Box::new(Core::Var(dictionary.into())))),
                  Box::new(Core::Prim("ratioLit".into(), vec![Core::Lit(Lit::Frac(text.into()))])))
    }

    fn optimise(body: Core, aliases: &[(&str, &str)]) -> Core {
        let mut binds: Vec<_> = aliases.iter().map(|(name, target)| TopBind { name: (*name).into(), body: Core::Var((*target).into()) }).collect();
        binds.push(TopBind { name: "Main.value".into(), body });
        specialise_literals(&mut binds);
        binds.pop().unwrap().body
    }

    #[test]
    fn standard_literals_specialise_through_dictionary_alias_chains() {
        let body = Core::Let(vec![("d0".into(), Core::Var("GHC.Internal.Num.$fNumInt_1".into())),
                                  ("d1".into(), Core::Var("d0".into())), ("d2".into(), Core::Var("d1".into()))],
                             Box::new(integer("GHC.Internal.Num.fromInteger", "d2", "7")));
        let Core::Let(_, body) = optimise(body, &[]) else { panic!() };
        assert_eq!(*body, Core::Lit(Lit::Int(7)));
        assert_eq!(optimise(integer("GHC.Internal.Num.fromInteger", "GHC.Internal.Num.$fNumInt_1", "-9"), &[]), Core::Lit(Lit::Int(-9)));
        assert_eq!(optimise(integer("GHC.Internal.Num.fromInteger", "GHC.Internal.Num.$fNumInteger_2", "123456789012345678901234567890"), &[]),
                   Core::Lit(Lit::Integer("123456789012345678901234567890".into())));
        assert_eq!(optimise(integer("GHC.Internal.Num.fromInteger", "GHC.Internal.Float.$fNumDouble_8", "9007199254740993"), &[]),
                   Core::Lit(Lit::Double(9007199254740992.0)));
        assert_eq!(optimise(integer("GHC.Internal.Num.fromInteger", "GHC.Internal.Float.$fNumDouble_8", "36893488147419107329"), &[]),
                   Core::Lit(Lit::Double(36893488147419111424.0)));
        assert_eq!(optimise(fractional("d", "0.125"), &[("d", "GHC.Internal.Float.$fFractionalDouble_9")]), Core::Lit(Lit::Double(0.125)));
    }

    #[test]
    fn custom_dictionaries_functions_and_cycles_keep_their_calls() {
        for dictionary in ["Custom.$fNumInt_1", "Base.$fNumInt_1", "GHC.Internal.Real.$fNumInt_1",
                           "GHC.Internal.Num.$fNumInt_", "GHC.Internal.Num.$fNumInt_1%mi%2", "GHC.Internal.Num.$fNumInt_١"] {
            let call = integer("GHC.Internal.Num.fromInteger", dictionary, "7");
            assert_eq!(optimise(call.clone(), &[]), call, "{dictionary}");
        }
        let custom = integer("Custom.fromInteger", "GHC.Internal.Num.$fNumInt_1", "7");
        assert_eq!(optimise(custom.clone(), &[]), custom);
        let base = integer("Base.fromInteger", "GHC.Internal.Num.$fNumInt_1", "7");
        assert_eq!(optimise(base.clone(), &[]), base);
        let base_fraction = Core::App(Box::new(Core::App(Box::new(Core::Var("Base.fromRational".into())),
                                                        Box::new(Core::Var("GHC.Internal.Float.$fFractionalDouble_9".into())))),
                                      Box::new(Core::Prim("ratioLit".into(), vec![Core::Lit(Lit::Frac("0.5".into()))])));
        assert_eq!(optimise(base_fraction.clone(), &[]), base_fraction);
        let cycle = integer("GHC.Internal.Num.fromInteger", "GHC.Internal.Num.$fNumInt_1", "7");
        assert_eq!(optimise(cycle.clone(), &[("GHC.Internal.Num.$fNumInt_1", "d"), ("d", "GHC.Internal.Num.$fNumInt_1")]), cycle);
        assert_eq!(optimise(cycle.clone(), &[("GHC.Internal.Num.$fNumInt_1", "GHC.Internal.Err.undefined")]), cycle);
    }

    #[test]
    fn integer_overflow_failed_parses_and_double_edge_values_are_preserved() {
        for text in ["9223372036854775808", "-9223372036854775809", "not-an-integer"] {
            let call = integer("GHC.Internal.Num.fromInteger", "GHC.Internal.Num.$fNumInt_1", text);
            assert_eq!(optimise(call.clone(), &[]), call);
        }
        for call in [integer("GHC.Internal.Num.fromInteger", "GHC.Internal.Float.$fNumDouble_8", "bad"),
                     fractional("GHC.Internal.Float.$fFractionalDouble_9", "bad")] {
            assert_eq!(optimise(call.clone(), &[]), call);
        }
        let Core::Lit(Lit::Double(zero)) = optimise(fractional("GHC.Internal.Float.$fFractionalDouble_9", "-0.0"), &[]) else { panic!() };
        assert_eq!(zero.to_bits(), (-0.0f64).to_bits());
        let Core::Lit(Lit::Double(tiny)) = optimise(fractional("GHC.Internal.Float.$fFractionalDouble_9", "5e-324"), &[]) else { panic!() };
        assert_eq!(tiny.to_bits(), 1);
    }
}

#[cfg(test)]
mod method_selection_tests {
    use super::*;

    fn selector(con: &str, index: usize) -> Core {
        let fields = vec!["first%1".to_string(), "second%2".to_string()];
        Core::Lam("dict%3".into(), Box::new(Core::Case(
            Box::new(Core::Var("dict%3".into())), "case%4".into(),
            vec![Alt::Con(con.into(), fields.clone(), Core::Var(fields[index].clone()))],
        )))
    }

    fn call(method: &str, dict: &str) -> Core {
        Core::App(Box::new(Core::Var(method.into())), Box::new(Core::Var(dict.into())))
    }

    #[test]
    fn global_field_resolves_beside_lazy_default_and_bottom_fields() {
        for other in [call("Test.default", "Test.$fMixed_1"), Core::Fail("unused".into())] {
            let original_default = call("Test.second", "Test.$fMixed_1");
            let mut binds = vec![
                TopBind { name: "Test.first".into(), body: selector("Test.D:Mixed", 0) },
                TopBind { name: "Test.second".into(), body: selector("Test.D:Mixed", 1) },
                TopBind { name: "Test.$fMixed_1".into(), body: Core::Con("Test.D:Mixed".into(), vec![Core::Var("Test.fast".into()), other]) },
                TopBind { name: "Test.alias".into(), body: Core::Var("Test.$fMixed_1".into()) },
                TopBind { name: "Test.use".into(), body: call("Test.first", "Test.alias") },
                TopBind { name: "Test.useDefault".into(), body: original_default.clone() },
            ];
            resolve_known_methods(&mut binds);
            assert!(matches!(&binds[4].body, Core::Var(name) if name == "Test.fast"));
            assert_eq!(binds[5].body, original_default);
        }
    }

    #[test]
    fn nonzero_field_after_a_superclass_resolves_without_forcing_other_fields() {
        let mut binds = vec![
            TopBind { name: "Test.second".into(), body: selector("Test.D:Mixed", 1) },
            TopBind { name: "Test.$fMixed_1".into(), body: Core::Con("Test.D:Mixed".into(), vec![Core::Fail("superclass is unused".into()), Core::Var("Test.fast".into())]) },
            TopBind { name: "Test.use".into(), body: call("Test.second", "Test.$fMixed_1") },
        ];
        resolve_known_methods(&mut binds);
        assert_eq!(binds[2].body, Core::Var("Test.fast".into()));
    }

    #[test]
    fn constructor_mismatches_cycles_and_noninstance_values_stay_unresolved() {
        for (dict_name, body) in [
            ("Test.$fWrong", Core::Con("Other.D:Mixed".into(), vec![Core::Var("wrong".into())])),
            ("Test.$fCycle", Core::Var("Test.$fCycle".into())),
            ("Test.value", Core::Con("Test.D:Mixed".into(), vec![Core::Var("ordinary".into())])),
        ] {
            let original = call("Test.first", dict_name);
            let mut binds = vec![
                TopBind { name: "Test.first".into(), body: selector("Test.D:Mixed", 0) },
                TopBind { name: dict_name.into(), body },
                TopBind { name: "Test.use".into(), body: original.clone() },
            ];
            resolve_known_methods(&mut binds);
            assert_eq!(binds[2].body, original);
        }
    }
}

#[cfg(test)]
mod alias_thunk_tests {
    use super::*;

    fn var(name: &str) -> Core { Core::Var(name.into()) }
    fn program(body: Core) -> Vec<TopBind> {
        vec![TopBind { name: "Test.value".into(), body: Core::Lit(crate::core::Lit::Int(42)) },
             TopBind { name: "Test.use".into(), body }]
    }

    #[test]
    fn aliases_redirect_uses_without_duplicating_the_shared_computation() {
        let computation = Core::Prim("+#".into(), vec![var("Test.value"), var("Test.value")]);
        let mut binds = program(Core::Let(vec![
            ("shared%1".into(), computation.clone()),
            ("alias%2".into(), var("shared%1")),
            ("alias%3".into(), var("alias%2")),
            ("result%4".into(), Core::Prim("*#".into(), vec![var("alias%3"), var("alias%2")])),
        ], Box::new(Core::Lam("arg%5".into(), Box::new(var("result%4"))))));
        eliminate_alias_thunks(&mut binds);
        crate::core::lint::lint_program(&binds).unwrap();
        let Core::Let(kept, _) = &binds[1].body else { panic!("shared computation must remain") };
        assert_eq!(kept.len(), 2);
        assert_eq!(kept[0].1, computation);
        assert_eq!(kept[1].1, Core::Prim("*#".into(), vec![var("shared%1"), var("shared%1")]));
    }

    #[test]
    fn alias_substitution_keeps_case_forcing_and_lambda_capture() {
        let mut binds = program(Core::Lam("outer%1".into(), Box::new(Core::Let(
            vec![("alias%2".into(), var("outer%1"))],
            Box::new(Core::Case(Box::new(var("alias%2")), "case%3".into(),
                vec![Alt::Default(Core::Lam("inner%4".into(), Box::new(var("alias%2"))))])),
        ))));
        eliminate_alias_thunks(&mut binds);
        crate::core::lint::lint_program(&binds).unwrap();
        let Core::Lam(_, body) = &binds[1].body else { panic!("lambda") };
        let Core::Case(scrut, _, alts) = body.as_ref() else { panic!("case must remain strict") };
        assert_eq!(scrut.as_ref(), &var("outer%1"));
        assert_eq!(alts.as_slice(), &[Alt::Default(Core::Lam("inner%4".into(), Box::new(var("outer%1"))))]);
    }

    #[test]
    fn recursive_cycles_and_shadowed_names_are_preserved() {
        for body in [
            Core::Let(vec![("x%1".into(), var("y%2")), ("y%2".into(), var("x%1"))], Box::new(var("x%1"))),
            Core::Lam("x%1".into(), Box::new(Core::Let(vec![("alias%2".into(), var("x%1"))], Box::new(Core::Lam("x%1".into(), Box::new(var("alias%2"))))))),
            Core::Let(vec![("alias%1".into(), var("Test.value"))], Box::new(Core::Lam("Test.value".into(), Box::new(var("alias%1"))))),
        ] {
            let mut binds = program(body.clone());
            eliminate_alias_thunks(&mut binds);
            assert_eq!(binds[1].body, body);
            crate::core::lint::lint_program(&binds).unwrap();
        }
    }

    #[test]
    fn a_reused_name_keeps_only_its_own_aliases() {
        // `dup%9` is bound twice: its alias stays, `alias%2` still goes.
        let mut binds = program(Core::Lam("outer%1".into(), Box::new(Core::Let(
            vec![("alias%2".into(), var("outer%1")), ("dup%9".into(), var("outer%1"))],
            Box::new(Core::App(Box::new(Core::Lam("dup%9".into(), Box::new(var("dup%9")))), Box::new(var("alias%2")))),
        ))));
        eliminate_alias_thunks(&mut binds);
        crate::core::lint::lint_program(&binds).unwrap();
        let Core::Lam(_, body) = &binds[1].body else { panic!("lambda") };
        let Core::Let(kept, body) = body.as_ref() else { panic!("the reused alias must remain") };
        assert_eq!(kept, &vec![("dup%9".to_string(), var("outer%1"))]);
        let Core::App(_, arg) = body.as_ref() else { panic!("application") };
        assert_eq!(arg.as_ref(), &var("outer%1"));
    }

    #[test]
    fn bounded_resolution_never_leaves_a_dangling_alias_in_long_chains() {
        let mut aliases: Vec<(String, Core)> = (0..40).map(|i| (format!("alias%{i}"), var(&format!("alias%{}", i + 1)))).collect();
        aliases.push(("alias%40".into(), var("Test.value")));
        let mut binds = program(Core::Let(aliases, Box::new(var("alias%0"))));
        eliminate_alias_thunks(&mut binds);
        crate::core::lint::lint_program(&binds).unwrap();
    }
}

#[cfg(test)]
mod sized_prim_tests {
    use super::*;
    use crate::interp::prims_ghc::sized_alias;

    #[test]
    fn sized_aliases_parse_names() {
        assert_eq!(sized_alias("eqWord8#"), Some(("eqWord#", None)));
        assert_eq!(sized_alias("geInt16#"), Some((">=#", None)));
        assert_eq!(sized_alias("plusWord8#"), Some(("plusWord#", Some("narrow8Word#"))));
        assert_eq!(sized_alias("subInt32#"), Some(("-#", Some("narrow32Int#"))));
        assert_eq!(sized_alias("quotRemWord64#"), Some(("quotRemWord#", None)));
        assert_eq!(sized_alias("uncheckedShiftRAInt8#"), Some(("uncheckedIShiftRA#", Some("narrow8Int#"))));
        assert_eq!(sized_alias("negateInt16#"), Some(("negateInt#", Some("narrow16Int#"))));
        assert_eq!(sized_alias("plusInt64#"), Some(("+#", None)));
        assert_eq!(sized_alias("intToInt8#"), None);
        assert_eq!(sized_alias("word8ToWord#"), None);
        assert_eq!(sized_alias("eqWord#"), None);
    }

    #[test]
    fn sized_prims_become_base_prims_where_equal() {
        let prim = |p: &str, n: usize| Core::Prim(p.into(), (0..n).map(|i| Core::Var(format!("x{i}"))).collect());
        let mut binds = vec![TopBind {
            name: "T.f".into(),
            body: Core::Con("T.C".into(), vec![prim("eqWord8#", 2), prim("word8ToWord#", 1), prim("int16ToInt#", 1), prim("plusWord8#", 2), prim("wordToWord8#", 1)]),
        }];
        base_sized_prims(&mut binds);
        let Core::Con(_, args) = &binds[0].body else { unreachable!() };
        let names: Vec<&str> = args.iter().map(|a| match a { Core::Prim(p, _) => p.as_str(), _ => "" }).collect();
        // The narrowing ones (an add that may overflow the width, a truncation) stay.
        assert_eq!(names, ["eqWord#", "int2Word#", "word2Int#", "plusWord8#", "wordToWord8#"]);
    }
}

#[cfg(test)]
mod int_checks_tests {
    use super::*;

    fn var(s: &str) -> Core {
        Core::Var(s.into())
    }
    fn lit(n: i64) -> Core {
        Core::Lit(Lit::Int(n))
    }
    fn prim(p: &str, args: Vec<Core>) -> Core {
        Core::Prim(p.into(), args)
    }
    fn app(f: Core, a: Core) -> Core {
        Core::App(Box::new(f), Box::new(a))
    }
    fn lam(p: &str, b: Core) -> Core {
        Core::Lam(p.into(), Box::new(b))
    }
    fn bind_case(scrut: Core, b: &str, body: Core) -> Core {
        Core::Case(Box::new(scrut), b.into(), vec![Alt::Default(body)])
    }
    fn branch_1(scrut: Core, b: &str, t: Core, f: Core) -> Core {
        Core::Case(
            Box::new(scrut),
            b.into(),
            vec![Alt::Lit(Lit::Int(1), t), Alt::Default(f)],
        )
    }
    fn if_cmp(cond: Core, t: Core, f: Core) -> Core {
        branch_1(cond, "c", t, f)
    }
    fn run_opt(body: Core) -> (Core, bool) {
        let mut binds = vec![TopBind { name: "Test.f".into(), body }];
        let changed = elim_redundant_int_checks(&mut binds);
        (binds.pop().unwrap().body, changed.contains("Test.f"))
    }
    fn has_fail(c: &Core) -> bool {
        match c {
            Core::Fail(_) => true,
            Core::Var(_) | Core::Lit(_) => false,
            Core::App(f, a) => has_fail(f) || has_fail(a),
            Core::Lam(_, b) => has_fail(b),
            Core::Let(bs, b) => bs.iter().any(|(_, r)| has_fail(r)) || has_fail(b),
            Core::Case(s, _, alts) => {
                has_fail(s)
                    || alts.iter().any(|a| match a {
                        Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => has_fail(b),
                    })
            }
            Core::Con(_, args) | Core::Prim(_, args) => args.iter().any(has_fail),
        }
    }

    #[test]
    fn cse_and_add_sub_cancellation() {
        // case x *# x as s1 of _ -> case x *# x as s2 of _ ->
        // case s2 +# y as s3 of _ -> case s3 -# s1 as step of _ -> step
        let body = lam(
            "x",
            lam(
                "y",
                bind_case(
                    prim("*#", vec![var("x"), var("x")]),
                    "s1",
                    bind_case(
                        prim("*#", vec![var("x"), var("x")]),
                        "s2",
                        bind_case(
                            prim("+#", vec![var("s2"), var("y")]),
                            "s3",
                            bind_case(prim("-#", vec![var("s3"), var("s1")]), "step", var("step")),
                        ),
                    ),
                ),
            ),
        );
        let (out, changed) = run_opt(body);
        assert!(changed);
        let pretty = crate::core::pretty::show(&out);
        // Second `<*# x x>` CSEs to `s1`, and `(s1 +# y) -# s1` cancels to `y`.
        assert_eq!(pretty.matches("<*# x x>").count(), 1, "{pretty}");
        assert!(!pretty.contains("<-# s3 s1>"), "{pretty}");
        assert!(pretty.contains("case y as step"), "{pretty}");
    }

    #[test]
    fn sieve_outer_and_inner_loop_bounds_checks_eliminated() {
        let check_bounds = |idx: &str, ok: Core, tag: &str| -> Core {
            let u1 = format!("u1_{tag}");
            let u2 = format!("u2_{tag}");
            let ip = format!("ip_{tag}");
            let u3 = format!("u3_{tag}");
            let u4 = format!("u4_{tag}");
            bind_case(
                prim("<=#", vec![lit(2), var(idx)]),
                &u1,
                branch_1(
                    var(&u1),
                    &format!("b1_{tag}"),
                    bind_case(
                        prim("<=#", vec![var(idx), var("n")]),
                        &u2,
                        branch_1(
                            var(&u2),
                            &format!("b2_{tag}"),
                            bind_case(
                                prim("-#", vec![var(idx), lit(2)]),
                                &ip,
                                bind_case(
                                    prim("<=#", vec![lit(0), var(&ip)]),
                                    &u3,
                                    branch_1(
                                        var(&u3),
                                        &format!("b3_{tag}"),
                                        bind_case(
                                            prim("<#", vec![var(&ip), var("r")]),
                                            &u4,
                                            branch_1(
                                                var(&u4),
                                                &format!("b4_{tag}"),
                                                ok,
                                                Core::Fail("oob4".into()),
                                            ),
                                        ),
                                        Core::Fail("oob3".into()),
                                    ),
                                ),
                            ),
                            Core::Fail("oob2".into()),
                        ),
                    ),
                    Core::Fail("oob1".into()),
                ),
            )
        };

        let go_up_body = check_bounds(
            "j",
            bind_case(
                prim(">#", vec![var("j"), var("lim")]),
                "ug",
                branch_1(
                    var("ug"),
                    "bg",
                    lit(0),
                    bind_case(
                        prim("+#", vec![var("j"), var("step")]),
                        "jnext",
                        app(var("go_up"), var("jnext")),
                    ),
                ),
            ),
            "inner",
        );

        let go_up_let = Core::Let(
            vec![("go_up".into(), lam("j", go_up_body))],
            Box::new(bind_case(
                prim("<=#", vec![lit(2), var("s1")]),
                "us1",
                branch_1(var("us1"), "bs1", app(var("go_up"), var("s2")), lit(99)),
            )),
        );

        let outer_step = bind_case(
            prim("==#", vec![var("i"), var("n")]),
            "ueq",
            branch_1(
                var("ueq"),
                "beq",
                lit(0),
                bind_case(
                    prim("+#", vec![var("i"), lit(1)]),
                    "inext",
                    app(var("go"), var("inext")),
                ),
            ),
        );

        let go_body = check_bounds(
            "i",
            bind_case(
                prim("*#", vec![var("i"), var("i")]),
                "s1",
                bind_case(
                    prim("+#", vec![var("s1"), var("i")]),
                    "s2",
                    bind_case(
                        prim(">=#", vec![var("s2"), var("s1")]),
                        "uge",
                        branch_1(
                            var("uge"),
                            "bge",
                            bind_case(
                                prim("<#", vec![var("n"), var("s2")]),
                                "unlt",
                                branch_1(
                                    var("unlt"),
                                    "bnlt",
                                    outer_step.clone(),
                                    bind_case(
                                        prim("-#", vec![var("s2"), var("s1")]),
                                        "step",
                                        bind_case(
                                            prim("-#", vec![var("n"), var("step")]),
                                            "lim",
                                            go_up_let,
                                        ),
                                    ),
                                ),
                            ),
                            outer_step,
                        ),
                    ),
                ),
            ),
            "outer",
        );

        let r_expr = branch_1(
            var("u_lo"),
            "t_lo",
            bind_case(
                prim("-#", vec![var("n"), lit(2)]),
                "nd",
                prim("+#", vec![var("nd"), lit(1)]),
            ),
            lit(0),
        );

        let body = lam(
            "n",
            bind_case(
                prim("<=#", vec![lit(2), var("n")]),
                "u_lo",
                bind_case(
                    r_expr,
                    "r",
                    bind_case(
                        prim("<#", vec![var("r"), lit(0)]),
                        "u_neg",
                        branch_1(
                            var("u_neg"),
                            "b_neg",
                            lit(-1),
                            Core::Let(
                                vec![("go".into(), lam("i", go_body))],
                                Box::new(bind_case(
                                    prim(">#", vec![lit(2), var("n")]),
                                    "u_gt",
                                    branch_1(var("u_gt"), "b_gt", lit(0), app(var("go"), lit(2))),
                                )),
                            ),
                        ),
                    ),
                ),
            ),
        );

        let (out, changed) = run_opt(body);
        assert!(changed);
        // Every single one of the 8 OOB Fail branches (4 in `go`, 4 in `go_up`) must be pruned!
        assert!(!has_fail(&out), "remaining OOB checks:\n{}", crate::core::pretty::show(&out));
    }

    #[test]
    fn overflow_safety_keeps_checks_when_lo_negative_or_r_unguarded() {
        // 1. Negative `lo = -1`: `x - (-1)` can overflow when x == i64::MAX, so `0 <= x - (-1)` must NOT fold.
        let neg_lo = lam(
            "x",
            bind_case(
                prim("<=#", vec![lit(-1), var("x")]),
                "u1",
                branch_1(
                    var("u1"),
                    "b1",
                    bind_case(
                        prim("-#", vec![var("x"), lit(-1)]),
                        "d",
                        if_cmp(prim("<=#", vec![lit(0), var("d")]), lit(1), Core::Fail("keep".into())),
                    ),
                    lit(0),
                ),
            ),
        );
        let (out1, _) = run_opt(neg_lo);
        assert!(has_fail(&out1), "must not fold 0 <= x - (-1)");

        // 2. Missing `0 <= r` guard: when lo=0, hi=i64::MAX, `r = hi + 1` wraps to i64::MIN, so `x < r` must NOT fold.
        let unguarded_r = lam(
            "n",
            lam(
                "x",
                bind_case(
                    prim("<=#", vec![lit(0), var("n")]),
                    "u0",
                    bind_case(
                        branch_1(var("u0"), "t0", prim("+#", vec![var("n"), lit(1)]), lit(0)),
                        "r",
                        bind_case(
                            prim("<=#", vec![lit(0), var("x")]),
                            "ux1",
                            branch_1(
                                var("ux1"),
                                "bx1",
                                bind_case(
                                    prim("<=#", vec![var("x"), var("n")]),
                                    "ux2",
                                    branch_1(
                                        var("ux2"),
                                        "bx2",
                                        if_cmp(
                                            prim("<#", vec![var("x"), var("r")]),
                                            lit(1),
                                            Core::Fail("keep_r".into()),
                                        ),
                                        lit(0),
                                    ),
                                ),
                                lit(0),
                            ),
                        ),
                    ),
                ),
            ),
        );
        let (out2, _) = run_opt(unguarded_r);
        assert!(has_fail(&out2), "must not fold x < r without 0 <= r guard");

        // 3. Unevaluated variable: `\x -> x <=# x` must NOT drop forcing `x`.
        let uneval = lam("x", prim("<=#", vec![var("x"), var("x")]));
        let (out3, changed3) = run_opt(uneval);
        assert!(!changed3, "must not fold unevaluated variable: {}", crate::core::pretty::show(&out3));

        // 4. Loop incrementing without upper-bound guard: `i + 1` can wrap from i64::MAX to i64::MIN,
        // so `0 <= i` is NOT an invariant!
        let wrap_loop = Core::Let(
            vec![(
                "go".into(),
                lam(
                    "i",
                    bind_case(
                        prim("<=#", vec![lit(0), var("i")]),
                        "u",
                        branch_1(
                            var("u"),
                            "b",
                            bind_case(
                                prim("+#", vec![var("i"), lit(1)]),
                                "inext",
                                app(var("go"), var("inext")),
                            ),
                            Core::Fail("wrap".into()),
                        ),
                    ),
                ),
            )],
            Box::new(app(var("go"), lit(0))),
        );
        let (out4, _) = run_opt(wrap_loop);
        assert!(has_fail(&out4), "must not prove 0 <= i+1 when i has no strict upper bound");
    }

    #[test]
    fn elim_constant_range_size_sub_bound() {
        // When `sieve 10000000` is inlined into `Main.main`, `safeRangeSize (2, 10000000)`
        // constant-folds to `9999999#`. Given `2 <= i <= 10000000`, `idx = i -# 2#` must still
        // prove `0 <= idx` and `idx < 9999999#`.
        let expr = lam(
            "i",
            bind_case(
                prim("<=#", vec![lit(2), var("i")]),
                "c1",
                branch_1(
                    var("c1"),
                    "b1",
                    bind_case(
                        prim("<=#", vec![var("i"), lit(10_000_000)]),
                        "c2",
                        branch_1(
                            var("c2"),
                            "b2",
                            bind_case(
                                prim("-#", vec![var("i"), lit(2)]),
                                "idx",
                                bind_case(
                                    prim("<#", vec![var("idx"), lit(9_999_999)]),
                                    "c3",
                                    branch_1(var("c3"), "b3", var("idx"), Core::Fail("oob".into())),
                                ),
                            ),
                            lit(0),
                        ),
                    ),
                    lit(0),
                ),
            ),
        );
        let (out, changed) = run_opt(expr);
        assert!(changed);
        assert!(
            !has_fail(&out),
            "constant-folded range bound idx < 9999999 should fold away: {}",
            crate::core::pretty::show(&out)
        );
    }
}


