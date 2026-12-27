//! Core-to-Core simplifications applied to whole programs.

use std::collections::VecDeque;

use crate::fx::{FxHashMap as HashMap, FxHashSet as HashSet};

use super::{Alt, Core, Lit, TopBind};

/// Replaces overloaded literals whose `Num`/`Fractional` dictionary is statically one of
/// the built-in instances with direct literals. The dictionary's evidence variable is
/// bound to the instance's global dictionary name, so the binding is found by name.
pub fn specialise_literals(binds: &mut [TopBind]) {
    let mut global_aliases: HashMap<String, String> = HashMap::default();
    for b in binds.iter() {
        if let Core::Var(g) = &b.body {
            global_aliases.insert(b.name.clone(), g.clone());
        }
    }
    crate::pool::par_for_each_chunk_mut(binds, 64, 64, |_, chunk| {
        let mut local_aliases: HashMap<String, Option<String>> = HashMap::default();
        for b in chunk {
            rewrite(&mut b.body, &global_aliases, &mut local_aliases);
        }
    });
}

fn dict_class(
    name: &str,
    global_aliases: &HashMap<String, String>,
    local_aliases: &HashMap<String, Option<String>>,
) -> Option<&'static str> {
    let mut name = name;
    for _ in 0..16 {
        match local_aliases.get(name) {
            Some(Some(next)) => name = next,
            Some(None) => return None,
            None => match global_aliases.get(name) {
                Some(next) => name = next,
                None => return builtin_dict_class(name),
            },
        }
    }
    None
}

fn builtin_dict_class(global: &str) -> Option<&'static str> {
    let (module, rest) = global.split_once(".$f")?;
    let classes: &[(&str, &str)] = match module {
        "GHC.Internal.Num" => &[
            ("NumInt_", "Int"),
            ("NumWord_", "Word"),
            ("NumInteger_", "Integer"),
            ("NumNatural_", "Natural"),
        ],
        "GHC.Internal.Word" => &[
            ("NumWord8_", "Word8"),
            ("NumWord16_", "Word16"),
            ("NumWord32_", "Word32"),
            ("NumWord64_", "Word64"),
        ],
        "GHC.Internal.Int" => &[
            ("NumInt8_", "Int8"),
            ("NumInt16_", "Int16"),
            ("NumInt32_", "Int32"),
            ("NumInt64_", "Int64"),
        ],
        "GHC.Internal.Float" => &[
            ("NumDouble_", "Double"),
            ("FractionalDouble_", "FractionalDouble"),
            ("NumFloat_", "Float"),
            ("FractionalFloat_", "FractionalFloat"),
        ],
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

#[inline]
fn restore_alias(local_aliases: &mut HashMap<String, Option<String>>, key: String, prev: Option<Option<String>>) {
    match prev {
        Some(v) => {
            local_aliases.insert(key, v);
        }
        None => {
            local_aliases.remove(&key);
        }
    }
}

fn rewrite(
    c: &mut Core,
    global_aliases: &HashMap<String, String>,
    local_aliases: &mut HashMap<String, Option<String>>,
) {
    // fromInteger lit, with d a known dictionary
    if let Core::App(f, arg) = c {
        if let Core::App(g, dict) = f.as_ref() {
            if let (Core::Var(fname), Core::Var(ev)) = (g.as_ref(), dict.as_ref()) {
                if fname == "GHC.Internal.Num.fromInteger" {
                    if let (Some(cls), Core::Lit(Lit::Integer(s))) =
                        (dict_class(ev, global_aliases, local_aliases), arg.as_ref())
                    {
                        match cls {
                            "Int" | "Int64" => {
                                if let Ok(v) = s.parse::<i64>() {
                                    *c = Core::Lit(Lit::Int(v));
                                    return;
                                }
                            }
                            "Int8" => {
                                if let Ok(v) = s.parse::<i8>() {
                                    *c = Core::Lit(Lit::Int(v as i64));
                                    return;
                                }
                            }
                            "Int16" => {
                                if let Ok(v) = s.parse::<i16>() {
                                    *c = Core::Lit(Lit::Int(v as i64));
                                    return;
                                }
                            }
                            "Int32" => {
                                if let Ok(v) = s.parse::<i32>() {
                                    *c = Core::Lit(Lit::Int(v as i64));
                                    return;
                                }
                            }
                            "Word" | "Word64" => {
                                if let Ok(v) = s.parse::<u64>() {
                                    *c = Core::Lit(Lit::Int(v as i64));
                                    return;
                                }
                            }
                            "Word8" => {
                                if let Ok(v) = s.parse::<u8>() {
                                    *c = Core::Lit(Lit::Int(v as i64));
                                    return;
                                }
                            }
                            "Word16" => {
                                if let Ok(v) = s.parse::<u16>() {
                                    *c = Core::Lit(Lit::Int(v as i64));
                                    return;
                                }
                            }
                            "Word32" => {
                                if let Ok(v) = s.parse::<u32>() {
                                    *c = Core::Lit(Lit::Int(v as i64));
                                    return;
                                }
                            }
                            "Integer" => {
                                *c = Core::Lit(Lit::Integer(s.clone()));
                                return;
                            }
                            "Natural" => {
                                if !s.starts_with('-') {
                                    if let Ok(v) = s.parse::<u64>() {
                                        *c = Core::Con(
                                            "GHC.Num.Integer.NS".into(),
                                            vec![Core::Lit(Lit::Int(v as i64))],
                                        );
                                        return;
                                    }
                                }
                            }
                            "Double" => {
                                if let Ok(value) = s.parse::<f64>() {
                                    *c = Core::Lit(Lit::Double(value));
                                    return;
                                }
                            }
                            "Float" => {
                                if let Ok(value) = s.parse::<f32>() {
                                    *c = Core::Lit(Lit::Double(value as f64));
                                    return;
                                }
                            }
                            _ => {}
                        }
                    }
                }
                if fname == "GHC.Internal.Real.fromRational" {
                    if let (Some(cls), Core::Prim(p, pargs)) =
                        (dict_class(ev, global_aliases, local_aliases), arg.as_ref())
                    {
                        if let ("ratioLit", [Core::Lit(Lit::Frac(s))]) = (p.as_str(), pargs.as_slice()) {
                            match cls {
                                "FractionalDouble" => {
                                    if let Ok(value) = s.parse::<f64>() {
                                        *c = Core::Lit(Lit::Double(value));
                                        return;
                                    }
                                }
                                "FractionalFloat" => {
                                    if let Ok(value) = s.parse::<f32>() {
                                        *c = Core::Lit(Lit::Double(value as f64));
                                        return;
                                    }
                                }
                                _ => {}
                            }
                        }
                    }
                }
            }
        }
    }
    match c {
        Core::App(f, a) => {
            rewrite(f, global_aliases, local_aliases);
            rewrite(a, global_aliases, local_aliases);
        }
        Core::Lam(p, b) => {
            let prev = local_aliases.insert(p.clone(), None);
            rewrite(b, global_aliases, local_aliases);
            restore_alias(local_aliases, p.clone(), prev);
        }
        Core::Let(binds, body) => {
            let mut saved: Vec<(String, Option<Option<String>>)> = Vec::with_capacity(binds.len());
            for (n, b) in binds.iter() {
                let val = match b {
                    Core::Var(g) => Some(g.clone()),
                    _ => None,
                };
                let prev = local_aliases.insert(n.clone(), val);
                saved.push((n.clone(), prev));
            }
            for (_, b) in binds.iter_mut() {
                rewrite(b, global_aliases, local_aliases);
            }
            rewrite(body, global_aliases, local_aliases);
            for (k, prev) in saved.into_iter().rev() {
                restore_alias(local_aliases, k, prev);
            }
        }
        Core::Case(s, cb, alts) => {
            rewrite(s, global_aliases, local_aliases);
            let prev_cb = if cb.is_empty() {
                None
            } else {
                Some((cb.clone(), local_aliases.insert(cb.clone(), None)))
            };
            for a in alts.iter_mut() {
                match a {
                    Alt::Con(_, vars, b) => {
                        let mut saved: Vec<(String, Option<Option<String>>)> = Vec::with_capacity(vars.len());
                        for v in vars.iter() {
                            if !v.is_empty() {
                                let prev = local_aliases.insert(v.clone(), None);
                                saved.push((v.clone(), prev));
                            }
                        }
                        rewrite(b, global_aliases, local_aliases);
                        for (k, prev) in saved.into_iter().rev() {
                            restore_alias(local_aliases, k, prev);
                        }
                    }
                    Alt::Lit(_, b) | Alt::Default(b) => {
                        rewrite(b, global_aliases, local_aliases)
                    }
                }
            }
            if let Some((k, prev)) = prev_cb {
                restore_alias(local_aliases, k, prev);
            }
        }
        Core::Con(_, args) | Core::Prim(_, args) => {
            args.iter_mut().for_each(|a| rewrite(a, global_aliases, local_aliases))
        }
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
    let mut global_aliases: HashMap<String, String> = HashMap::default();
    for b in binds.iter() {
        if let Core::Var(g) = &b.body {
            global_aliases.insert(b.name.clone(), g.clone());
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
    if selectors.is_empty() || dicts.is_empty() {
        return;
    }
    crate::pool::par_for_each_chunk_mut(binds, 64, 64, |_, chunk| {
        let mut local_aliases: HashMap<String, Option<String>> = HashMap::default();
        for b in chunk {
            rewrite_selection(
                &mut b.body,
                &selectors,
                &dicts,
                &global_aliases,
                &mut local_aliases,
            );
        }
    });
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

fn resolve_alias<'a>(
    mut cur: &'a str,
    global_aliases: &'a HashMap<String, String>,
    local_aliases: &'a HashMap<String, Option<String>>,
) -> Option<&'a str> {
    for _ in 0..16 {
        match local_aliases.get(cur) {
            Some(Some(next)) => cur = next.as_str(),
            Some(None) => return None,
            None => match global_aliases.get(cur) {
                Some(next) => cur = next.as_str(),
                None => return Some(cur),
            },
        }
    }
    None
}

fn rewrite_selection(
    c: &mut Core,
    selectors: &HashMap<String, (String, usize)>,
    dicts: &HashMap<String, (String, Vec<Option<String>>)>,
    global_aliases: &HashMap<String, String>,
    local_aliases: &mut HashMap<String, Option<String>>,
) {
    match c {
        Core::App(f, a) => {
            rewrite_selection(f, selectors, dicts, global_aliases, local_aliases);
            rewrite_selection(a, selectors, dicts, global_aliases, local_aliases);
            if let (Core::Var(sel), Core::Var(d)) = (f.as_ref(), a.as_ref()) {
                if let Some((expected_con, index)) = selectors.get(sel.as_str()) {
                    if let Some(dict) = resolve_alias(d.as_str(), global_aliases, local_aliases) {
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
        Core::Lam(p, b) => {
            let prev = local_aliases.insert(p.clone(), None);
            rewrite_selection(b, selectors, dicts, global_aliases, local_aliases);
            restore_alias(local_aliases, p.clone(), prev);
        }
        Core::Let(binds, body) => {
            let mut saved: Vec<(String, Option<Option<String>>)> = Vec::with_capacity(binds.len());
            for (n, b) in binds.iter() {
                let val = match b {
                    Core::Var(g) => Some(g.clone()),
                    _ => None,
                };
                let prev = local_aliases.insert(n.clone(), val);
                saved.push((n.clone(), prev));
            }
            for (_, b) in binds.iter_mut() {
                rewrite_selection(b, selectors, dicts, global_aliases, local_aliases);
            }
            rewrite_selection(body, selectors, dicts, global_aliases, local_aliases);
            for (k, prev) in saved.into_iter().rev() {
                restore_alias(local_aliases, k, prev);
            }
        }
        Core::Case(s, cb, alts) => {
            rewrite_selection(s, selectors, dicts, global_aliases, local_aliases);
            let prev_cb = if cb.is_empty() {
                None
            } else {
                Some((cb.clone(), local_aliases.insert(cb.clone(), None)))
            };
            for a in alts.iter_mut() {
                match a {
                    Alt::Con(_, vars, b) => {
                        let mut saved: Vec<(String, Option<Option<String>>)> = Vec::with_capacity(vars.len());
                        for v in vars.iter() {
                            if !v.is_empty() {
                                let prev = local_aliases.insert(v.clone(), None);
                                saved.push((v.clone(), prev));
                            }
                        }
                        rewrite_selection(b, selectors, dicts, global_aliases, local_aliases);
                        for (k, prev) in saved.into_iter().rev() {
                            restore_alias(local_aliases, k, prev);
                        }
                    }
                    Alt::Lit(_, b) | Alt::Default(b) => {
                        rewrite_selection(b, selectors, dicts, global_aliases, local_aliases)
                    }
                }
            }
            if let Some((k, prev)) = prev_cb {
                restore_alias(local_aliases, k, prev);
            }
        }
        Core::Con(_, args) | Core::Prim(_, args) => {
            args.iter_mut()
                .for_each(|a| rewrite_selection(a, selectors, dicts, global_aliases, local_aliases))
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
    for bind in binds.iter_mut() {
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
    inline_addr_lits(binds);
}

/// Propagates top-level `Lit::Addr` bindings (and single-field wrappers such as Alex/Happy's
/// `AlexA#`/`HappyA#`) directly into `args[0]` of read-only `index*OffAddr#` / `read*OffAddr#`
/// primitives (and single-use sites). Without this, lifted CAF bindings like `alex_base_f1_0`
/// compile to `THUNK`/`IND` static cells (`hs_n_...`), causing `bytes_fast_path`'s `cmpb $ADDR`
/// guard to miss 100% of the time and fall back to `hsc_prim` -> `prims_mem::run` on every token.
fn inline_addr_lits(binds: &mut [TopBind]) {
    let mut raw_addr: HashMap<String, String> = HashMap::default();
    let mut top_aliases: HashMap<String, String> = HashMap::default();
    for b in binds.iter() {
        match &b.body {
            Core::Lit(Lit::Addr(s)) => {
                raw_addr.insert(b.name.clone(), s.clone());
            }
            Core::Var(v) if v != &b.name => {
                top_aliases.insert(b.name.clone(), v.clone());
            }
            _ => {}
        }
    }
    if raw_addr.is_empty() {
        return;
    }

    let mut addr_lits: HashMap<String, String> = raw_addr;
    for name in top_aliases.keys() {
        let mut cur = name.as_str();
        for _ in 0..16 {
            if let Some(s) = addr_lits.get(cur) {
                addr_lits.insert(name.clone(), s.clone());
                break;
            }
            match top_aliases.get(cur) {
                Some(next) => cur = next.as_str(),
                None => break,
            }
        }
    }

    // Single-field wrappers like `alex_base = AlexA# alex_base_f1_0` or `HappyA# "..."#`.
    let mut boxed_addr: HashMap<String, (String, String)> = HashMap::default();
    for b in binds.iter() {
        if let Core::Con(con, args) = &b.body {
            if args.len() == 1 {
                let resolved = match &args[0] {
                    Core::Lit(Lit::Addr(s)) => Some(s.clone()),
                    Core::Var(v) => addr_lits.get(v).cloned(),
                    _ => None,
                };
                if let Some(s) = resolved {
                    boxed_addr.insert(b.name.clone(), (con.clone(), s));
                }
            }
        }
    }

    fn is_readonly_offaddr_prim(p: &str) -> bool {
        (p.starts_with("index") || p.starts_with("read")) && p.contains("OffAddr")
    }

    fn binding_module(name: &str) -> &str {
        match name.rfind('.') {
            Some(dot) => &name[..dot],
            None => "",
        }
    }

    // Also resolve top-level aliases to boxed Addr# wrappers (`a = alex_base`).
    let mut boxed_aliases: Vec<(String, (String, String))> = Vec::new();
    for name in top_aliases.keys() {
        let mut cur = name.as_str();
        for _ in 0..16 {
            if let Some(entry) = boxed_addr.get(cur) {
                boxed_aliases.push((name.clone(), entry.clone()));
                break;
            }
            match top_aliases.get(cur) {
                Some(next) => cur = next.as_str(),
                None => break,
            }
        }
    }
    for (k, v) in boxed_aliases {
        boxed_addr.entry(k).or_insert(v);
    }

    // Count uses and distinct referencing modules per `addr_lits`/`boxed_addr` binding.
    // Codegen deduplicates identical `.rodata` strings within each compilation unit, so
    // unlimited `OffAddr#` uses inside a handful of modules (e.g. Alex/Happy tables in
    // `GHC.Parser.Lexer` and `GHC.Parser`) incur zero `.rodata` duplication.
    let mut total_uses: HashMap<String, usize> = HashMap::default();
    let mut ref_modules: HashMap<String, HashSet<String>> = HashMap::default();
    fn count_uses(
        c: &Core,
        cur_mod: &str,
        addr_lits: &HashMap<String, String>,
        boxed_addr: &HashMap<String, (String, String)>,
        total_uses: &mut HashMap<String, usize>,
        ref_modules: &mut HashMap<String, HashSet<String>>,
    ) {
        match c {
            Core::Var(v) => {
                if addr_lits.contains_key(v) {
                    *total_uses.entry(v.clone()).or_insert(0) += 1;
                    ref_modules
                        .entry(v.clone())
                        .or_default()
                        .insert(cur_mod.to_string());
                } else if boxed_addr.contains_key(v) {
                    ref_modules
                        .entry(v.clone())
                        .or_default()
                        .insert(cur_mod.to_string());
                }
            }
            Core::Lit(_) | Core::Fail(_) => {}
            Core::App(f, a) => {
                count_uses(f, cur_mod, addr_lits, boxed_addr, total_uses, ref_modules);
                count_uses(a, cur_mod, addr_lits, boxed_addr, total_uses, ref_modules);
            }
            Core::Lam(_, b) => count_uses(b, cur_mod, addr_lits, boxed_addr, total_uses, ref_modules),
            Core::Let(bs, b) => {
                for (_, r) in bs {
                    count_uses(r, cur_mod, addr_lits, boxed_addr, total_uses, ref_modules);
                }
                count_uses(b, cur_mod, addr_lits, boxed_addr, total_uses, ref_modules);
            }
            Core::Case(s, _, alts) => {
                count_uses(s, cur_mod, addr_lits, boxed_addr, total_uses, ref_modules);
                for a in alts {
                    let (Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b)) = a;
                    count_uses(b, cur_mod, addr_lits, boxed_addr, total_uses, ref_modules);
                }
            }
            Core::Con(_, args) | Core::Prim(_, args) => {
                for a in args {
                    count_uses(a, cur_mod, addr_lits, boxed_addr, total_uses, ref_modules);
                }
            }
        }
    }
    for b in binds.iter() {
        let cur_mod = binding_module(&b.name);
        count_uses(
            &b.body,
            cur_mod,
            &addr_lits,
            &boxed_addr,
            &mut total_uses,
            &mut ref_modules,
        );
    }

    struct AddrRewriteCtx<'a> {
        addr_lits: &'a HashMap<String, String>,
        boxed_addr: &'a HashMap<String, (String, String)>,
        total_uses: &'a HashMap<String, usize>,
        ref_modules: &'a HashMap<String, HashSet<String>>,
        /// Local binder state: `Some(s)` if known to alias `Lit::Addr(s)`, `None` if shadowing a global.
        local_addr: HashMap<String, Option<String>>,
        undo: Vec<(String, Option<Option<String>>)>,
    }

    impl<'a> AddrRewriteCtx<'a> {
        fn bind(&mut self, name: &str, val: Option<String>) {
            if val.is_some()
                || self.local_addr.contains_key(name)
                || self.addr_lits.contains_key(name)
                || self.boxed_addr.contains_key(name)
            {
                let prev = self.local_addr.insert(name.to_string(), val);
                self.undo.push((name.to_string(), prev));
            }
        }

        fn restore(&mut self, mark: usize) {
            while self.undo.len() > mark {
                let (name, prev) = self.undo.pop().unwrap();
                match prev {
                    Some(v) => {
                        self.local_addr.insert(name, v);
                    }
                    None => {
                        self.local_addr.remove(&name);
                    }
                }
            }
        }

        fn module_budget_ok(&self, v: &str, len: usize) -> bool {
            len <= 256 || self.ref_modules.get(v).map_or(0, HashSet::len) <= 4
        }

        fn resolve_offaddr_var(&self, v: &str) -> Option<&str> {
            match self.local_addr.get(v) {
                Some(Some(s)) => Some(s.as_str()),
                Some(None) => None,
                None => {
                    let s = self.addr_lits.get(v)?;
                    if self.module_budget_ok(v, s.len()) {
                        Some(s.as_str())
                    } else {
                        None
                    }
                }
            }
        }

        fn resolve_boxed_scrut(&self, scrut: &Core) -> Option<(&str, &str)> {
            let Core::Var(v) = scrut else { return None };
            if self.local_addr.contains_key(v) {
                return None;
            }
            let (con, s) = self.boxed_addr.get(v)?;
            if self.module_budget_ok(v, s.len()) {
                Some((con.as_str(), s.as_str()))
            } else {
                None
            }
        }

        fn rewrite(&mut self, c: &mut Core) {
            match c {
                Core::Var(v) => {
                    if !self.local_addr.contains_key(v)
                        && self.total_uses.get(v).copied().unwrap_or(0) == 1
                    {
                        if let Some(s) = self.addr_lits.get(v) {
                            *c = Core::Lit(Lit::Addr(s.clone()));
                        }
                    }
                }
                Core::Lit(_) | Core::Fail(_) => {}
                Core::App(f, a) => {
                    self.rewrite(f);
                    self.rewrite(a);
                }
                Core::Lam(p, b) => {
                    let mark = self.undo.len();
                    self.bind(p, None);
                    self.rewrite(b);
                    self.restore(mark);
                }
                Core::Let(bs, b) => {
                    let mark = self.undo.len();
                    for (n, rhs) in bs.iter() {
                        let known = match rhs {
                            Core::Lit(Lit::Addr(s)) => Some(s.clone()),
                            Core::Var(v) if !bs.iter().any(|(bn, _)| bn == v) => {
                                self.resolve_offaddr_var(v).map(str::to_string)
                            }
                            _ => None,
                        };
                        self.bind(n, known);
                    }
                    for (_, rhs) in bs.iter_mut() {
                        self.rewrite(rhs);
                    }
                    self.rewrite(b);
                    self.restore(mark);
                }
                Core::Case(scrut, binder, alts) => {
                    self.rewrite(scrut);
                    let scrut_addr = match scrut.as_ref() {
                        Core::Lit(Lit::Addr(s)) => Some(s.clone()),
                        Core::Var(v) => self.resolve_offaddr_var(v).map(str::to_string),
                        _ => None,
                    };
                    let scrut_boxed = self
                        .resolve_boxed_scrut(scrut)
                        .map(|(con, s)| (con.to_string(), s.to_string()));
                    let outer = self.undo.len();
                    self.bind(binder, scrut_addr);
                    for alt in alts.iter_mut() {
                        match alt {
                            Alt::Con(con, vs, body) => {
                                let inner = self.undo.len();
                                if vs.len() == 1 {
                                    if let Some((ref exp_con, ref s)) = scrut_boxed {
                                        if con == exp_con {
                                            self.bind(&vs[0], Some(s.clone()));
                                        } else {
                                            self.bind(&vs[0], None);
                                        }
                                    } else {
                                        self.bind(&vs[0], None);
                                    }
                                } else {
                                    for v in vs.iter() {
                                        self.bind(v, None);
                                    }
                                }
                                self.rewrite(body);
                                self.restore(inner);
                            }
                            Alt::Lit(_, body) | Alt::Default(body) => self.rewrite(body),
                        }
                    }
                    self.restore(outer);
                }
                Core::Con(_, args) => {
                    for a in args.iter_mut() {
                        self.rewrite(a);
                    }
                }
                Core::Prim(p, args) => {
                    let mut start = 0;
                    if is_readonly_offaddr_prim(p) {
                        if let Some(Core::Var(v)) = args.first() {
                            if let Some(s) = self.resolve_offaddr_var(v) {
                                args[0] = Core::Lit(Lit::Addr(s.to_string()));
                                start = 1;
                            }
                        }
                    }
                    for a in &mut args[start..] {
                        self.rewrite(a);
                    }
                }
            }
        }
    }

    let mut ctx = AddrRewriteCtx {
        addr_lits: &addr_lits,
        boxed_addr: &boxed_addr,
        total_uses: &total_uses,
        ref_modules: &ref_modules,
        local_addr: HashMap::default(),
        undo: Vec::new(),
    };
    for b in binds.iter_mut() {
        ctx.rewrite(&mut b.body);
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
    fn rewrite(name: &str) -> Option<(&'static str, Option<&'static str>)> {
        match name {
            "word8ToWord#" | "word16ToWord#" | "word32ToWord#" | "word64ToWord#" | "wordToWord64#" | "int64ToWord64#" | "word64ToWord64#" => Some(("int2Word#", None)),
            "int8ToInt#" | "int16ToInt#" | "int32ToInt#" | "int64ToInt#" | "intToInt64#" | "word64ToInt64#" | "int64ToInt64#" | "word8ToInt#" | "word16ToInt#" | "word32ToInt#" | "word64ToInt#" => Some(("word2Int#", None)),
            _ => crate::interp::prims_ghc::sized_alias(name),
        }
    }
    fn go(c: &mut Core, fresh: &mut usize) {
        match c {
            Core::App(f, a) => {
                go(f, fresh);
                go(a, fresh);
            }
            Core::Lam(_, b) => go(b, fresh),
            Core::Let(bs, body) => {
                bs.iter_mut().for_each(|(_, b)| go(b, fresh));
                go(body, fresh);
            }
            Core::Case(sc, _, alts) => {
                go(sc, fresh);
                for a in alts.iter_mut() {
                    let (Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b)) = a;
                    go(b, fresh);
                }
            }
            Core::Con(_, args) => args.iter_mut().for_each(|a| go(a, fresh)),
            Core::Prim(p, args) => {
                args.iter_mut().for_each(|a| go(a, fresh));
                let sized_quot_rem = match p.as_str() {
                    "quotRemInt8#" if args.len() == 2 => Some("narrow8Int#"),
                    "quotRemInt16#" if args.len() == 2 => Some("narrow16Int#"),
                    "quotRemInt32#" if args.len() == 2 => Some("narrow32Int#"),
                    _ => None,
                };
                if let Some(narrow_q) = sized_quot_rem {
                    *p = "quotRemInt#".to_string();
                    *fresh += 1;
                    let pair_v = format!("szp~{}", *fresh);
                    let q_v = format!("szq~{}", *fresh);
                    let r_v = format!("szr~{}", *fresh);
                    let qn_v = format!("szqn~{}", *fresh);
                    let inner = std::mem::replace(c, Core::Lit(Lit::Int(0)));
                    *c = Core::Case(
                        Box::new(inner),
                        pair_v,
                        vec![Alt::Con(
                            "Builtin.(,)".to_string(),
                            vec![q_v.clone(), r_v.clone()],
                            Core::Case(
                                Box::new(Core::Prim(narrow_q.to_string(), vec![Core::Var(q_v)])),
                                qn_v.clone(),
                                vec![Alt::Default(Core::Con(
                                    "Builtin.(,)".to_string(),
                                    vec![Core::Var(qn_v), Core::Var(r_v)],
                                ))],
                            ),
                        )],
                    );
                } else if let Some((b, narrow)) = rewrite(p) {
                    *p = b.to_string();
                    if let Some(n) = narrow {
                        *fresh += 1;
                        let v = format!("sz~{}", *fresh);
                        let inner = std::mem::replace(c, Core::Lit(Lit::Int(0)));
                        *c = Core::Case(
                            Box::new(inner),
                            v.clone(),
                            vec![Alt::Default(Core::Prim(n.to_string(), vec![Core::Var(v)]))],
                        );
                    }
                }
            }
            _ => {}
        }
    }
    const FRESH_STRIDE: usize = 1 << 16;
    crate::pool::par_for_each_chunk_mut(binds, 64, 64, |base_idx, chunk| {
        for (offset, b) in chunk.iter_mut().enumerate() {
            let mut fresh = (base_idx + offset) * FRESH_STRIDE;
            go(&mut b.body, &mut fresh);
        }
    });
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
    crate::pool::par_for_each_chunk_mut(binds, 64, 64, |_, chunk| {
        for b in chunk {
            inline_calls(&mut b.body, &wrappers);
        }
    });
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
    elim_redundant_int_checks_filtered(binds, None)
}

pub(crate) fn elim_redundant_int_checks_filtered(
    binds: &mut [TopBind],
    only: Option<&HashSet<String>>,
) -> HashSet<String> {
    if let Some(filter) = only {
        if filter.is_empty() {
            return HashSet::default();
        }
    }
    let run_bind = |bind: &mut TopBind| -> bool {
        if bind.name.contains(".$rule%")
            || only.is_some_and(|f| !f.contains(&bind.name))
            || !has_prim(&bind.body)
        {
            return false;
        }
        let (shadowed, rec_prim_loops) = analyze_bind(&bind.body);
        let mut env = IntEnv::new(&shadowed, &rec_prim_loops);
        let mut changed = false;
        opt_expr(&mut bind.body, &mut env, &mut changed);
        changed
    };
    let per_chunk = crate::pool::par_for_each_chunk_mut_collect(binds, 32, 64, |_, chunk| {
        let mut local = Vec::new();
        for bind in chunk {
            if run_bind(bind) {
                local.push(bind.name.clone());
            }
        }
        local
    });
    let mut changed_binds = HashSet::default();
    for v in per_chunk {
        changed_binds.extend(v);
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

/// Single O(N) pre-pass over a top-level binding:
/// 1. Collects all binder names that shadow an enclosing binder (`shadowed`), borrowing `&str`
///    into `in_scope` so non-shadowed binders perform zero string allocations.
/// 2. Collects single-binding `Let([(f, Lam(..))], _)` names whose RHS both mentions `f` freely
///    and contains at least one `Core::Prim` (`rec_prim_loops`), eliminating O(N²) nested
///    `expr_mentions` + `has_prim` re-scans inside `opt_expr`.
fn analyze_bind(c: &Core) -> (HashSet<String>, HashSet<String>) {
    fn enter<'a>(
        name: &'a str,
        in_scope: &mut HashSet<&'a str>,
        shadowed: &mut HashSet<String>,
        active_loops: &mut HashMap<&'a str, bool>,
    ) -> (bool, Option<bool>) {
        let hidden = active_loops.remove(name);
        if !in_scope.insert(name) {
            shadowed.insert(name.to_string());
            (false, hidden)
        } else {
            (true, hidden)
        }
    }

    fn leave<'a>(
        name: &'a str,
        added: bool,
        hidden: Option<bool>,
        in_scope: &mut HashSet<&'a str>,
        active_loops: &mut HashMap<&'a str, bool>,
    ) {
        if added {
            in_scope.remove(name);
        }
        if let Some(prev) = hidden {
            active_loops.insert(name, prev);
        }
    }

    fn walk<'a>(
        c: &'a Core,
        in_scope: &mut HashSet<&'a str>,
        shadowed: &mut HashSet<String>,
        active_loops: &mut HashMap<&'a str, bool>,
        rec_prim_loops: &mut HashSet<String>,
    ) -> bool {
        match c {
            Core::Var(v) => {
                if let Some(flag) = active_loops.get_mut(v.as_str()) {
                    *flag = true;
                }
                false
            }
            Core::Lit(_) | Core::Fail(_) => false,
            Core::App(f, a) => {
                let p1 = walk(f, in_scope, shadowed, active_loops, rec_prim_loops);
                let p2 = walk(a, in_scope, shadowed, active_loops, rec_prim_loops);
                p1 || p2
            }
            Core::Lam(p, b) => {
                let (added, hidden) = enter(p, in_scope, shadowed, active_loops);
                let hp = walk(b, in_scope, shadowed, active_loops, rec_prim_loops);
                leave(p, added, hidden, in_scope, active_loops);
                hp
            }
            Core::Let(bs, b) => {
                if bs.len() == 1 && matches!(&bs[0].1, Core::Lam(..)) {
                    let (f, rhs) = &bs[0];
                    let (added, hidden) = enter(f, in_scope, shadowed, active_loops);
                    active_loops.insert(f.as_str(), false);
                    let rhs_hp = walk(rhs, in_scope, shadowed, active_loops, rec_prim_loops);
                    let self_ref = active_loops.remove(f.as_str()).unwrap_or(false);
                    if rhs_hp && self_ref {
                        rec_prim_loops.insert(f.clone());
                    }
                    let body_hp = walk(b, in_scope, shadowed, active_loops, rec_prim_loops);
                    leave(f, added, hidden, in_scope, active_loops);
                    return rhs_hp || body_hp;
                }
                let mut saved: Vec<(&'a str, bool, Option<bool>)> = Vec::with_capacity(bs.len());
                for (n, _) in bs {
                    let (added, hidden) = enter(n, in_scope, shadowed, active_loops);
                    saved.push((n.as_str(), added, hidden));
                }
                let mut hp = false;
                for (_, r) in bs {
                    hp |= walk(r, in_scope, shadowed, active_loops, rec_prim_loops);
                }
                hp |= walk(b, in_scope, shadowed, active_loops, rec_prim_loops);
                for (n, added, hidden) in saved.into_iter().rev() {
                    leave(n, added, hidden, in_scope, active_loops);
                }
                hp
            }
            Core::Case(s, binder, alts) => {
                let mut hp = walk(s, in_scope, shadowed, active_loops, rec_prim_loops);
                let (added_b, hidden_b) = enter(binder, in_scope, shadowed, active_loops);
                for a in alts {
                    match a {
                        Alt::Con(_, vs, b) => {
                            let mut saved: Vec<(&'a str, bool, Option<bool>)> =
                                Vec::with_capacity(vs.len());
                            for v in vs {
                                let (added, hidden) = enter(v, in_scope, shadowed, active_loops);
                                saved.push((v.as_str(), added, hidden));
                            }
                            hp |= walk(b, in_scope, shadowed, active_loops, rec_prim_loops);
                            for (v, added, hidden) in saved.into_iter().rev() {
                                leave(v, added, hidden, in_scope, active_loops);
                            }
                        }
                        Alt::Lit(_, b) | Alt::Default(b) => {
                            hp |= walk(b, in_scope, shadowed, active_loops, rec_prim_loops);
                        }
                    }
                }
                leave(binder, added_b, hidden_b, in_scope, active_loops);
                hp
            }
            Core::Con(_, args) => {
                let mut hp = false;
                for a in args {
                    hp |= walk(a, in_scope, shadowed, active_loops, rec_prim_loops);
                }
                hp
            }
            Core::Prim(_, args) => {
                for a in args {
                    let _ = walk(a, in_scope, shadowed, active_loops, rec_prim_loops);
                }
                true
            }
        }
    }

    let mut in_scope = HashSet::default();
    let mut shadowed = HashSet::default();
    let mut active_loops = HashMap::default();
    let mut rec_prim_loops = HashSet::default();
    walk(c, &mut in_scope, &mut shadowed, &mut active_loops, &mut rec_prim_loops);
    (shadowed, rec_prim_loops)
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
    LtWord,
    LeWord,
    GtWord,
    GeWord,
}

impl CmpOp {
    fn parse(p: &str) -> Option<Self> {
        match p {
            "==#" | "eqWord#" => Some(Self::Eq),
            "/=#" | "neWord#" => Some(Self::Ne),
            "<#" => Some(Self::Lt),
            "<=#" => Some(Self::Le),
            ">#" => Some(Self::Gt),
            ">=#" => Some(Self::Ge),
            "ltWord#" => Some(Self::LtWord),
            "leWord#" => Some(Self::LeWord),
            "gtWord#" => Some(Self::GtWord),
            "geWord#" => Some(Self::GeWord),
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
            Self::LtWord => Self::GeWord,
            Self::LeWord => Self::GtWord,
            Self::GtWord => Self::LeWord,
            Self::GeWord => Self::LtWord,
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
enum IDef {
    Add(IAtom, IAtom),
    Sub(IAtom, IAtom),
    RangeSize(IAtom, IAtom),
    /// Non-negative arithmetic/logical right shift by a constant `1..64`.
    ShiftR(IAtom, u8),
}

#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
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

enum EnvUndo {
    Evaluated(String),
    Alias(String, Option<IAtom>),
    Def(String, Option<IDef>),
    Cmp(String, Option<(CmpOp, IAtom, IAtom)>),
    Cse(CseKey),
}

#[derive(Clone, Copy)]
struct EnvMark {
    undo_len: usize,
    le_len: usize,
    lt_len: usize,
    ne_len: usize,
}

struct IntEnv<'a> {
    shadowed: &'a HashSet<String>,
    rec_prim_loops: &'a HashSet<String>,
    evaluated: HashSet<String>,
    aliases: HashMap<String, IAtom>,
    defs: HashMap<String, IDef>,
    cmps: HashMap<String, (CmpOp, IAtom, IAtom)>,
    cse: HashMap<CseKey, String>,
    le: Vec<(IAtom, IAtom)>,
    lt: Vec<(IAtom, IAtom)>,
    ne: Vec<(IAtom, IAtom)>,
    undo: Vec<EnvUndo>,
    scope_depth: u32,
}

impl<'a> Clone for IntEnv<'a> {
    fn clone(&self) -> Self {
        Self {
            shadowed: self.shadowed,
            rec_prim_loops: self.rec_prim_loops,
            evaluated: self.evaluated.clone(),
            aliases: self.aliases.clone(),
            defs: self.defs.clone(),
            cmps: self.cmps.clone(),
            cse: self.cse.clone(),
            le: self.le.clone(),
            lt: self.lt.clone(),
            ne: self.ne.clone(),
            undo: Vec::new(),
            scope_depth: 0,
        }
    }
}

impl<'a> IntEnv<'a> {
    fn new(shadowed: &'a HashSet<String>, rec_prim_loops: &'a HashSet<String>) -> Self {
        Self {
            shadowed,
            rec_prim_loops,
            evaluated: HashSet::default(),
            aliases: HashMap::default(),
            defs: HashMap::default(),
            cmps: HashMap::default(),
            cse: HashMap::default(),
            le: Vec::new(),
            lt: Vec::new(),
            ne: Vec::new(),
            undo: Vec::new(),
            scope_depth: 0,
        }
    }

    fn clone_without_cse(&self) -> Self {
        Self {
            shadowed: self.shadowed,
            rec_prim_loops: self.rec_prim_loops,
            evaluated: self.evaluated.clone(),
            aliases: self.aliases.clone(),
            defs: self.defs.clone(),
            cmps: self.cmps.clone(),
            cse: HashMap::default(),
            le: self.le.clone(),
            lt: self.lt.clone(),
            ne: self.ne.clone(),
            undo: Vec::new(),
            scope_depth: 0,
        }
    }

    /// Minimal snapshot for `infer_loop_invariants` call sites (which never consults `cmps` or `cse`).
    fn clone_for_call_snapshot(&self) -> Self {
        Self {
            shadowed: self.shadowed,
            rec_prim_loops: self.rec_prim_loops,
            evaluated: self.evaluated.clone(),
            aliases: self.aliases.clone(),
            defs: self.defs.clone(),
            cmps: HashMap::default(),
            cse: HashMap::default(),
            le: self.le.clone(),
            lt: self.lt.clone(),
            ne: self.ne.clone(),
            undo: Vec::new(),
            scope_depth: 0,
        }
    }

    fn enter_scope(&mut self) -> EnvMark {
        self.scope_depth += 1;
        EnvMark {
            undo_len: self.undo.len(),
            le_len: self.le.len(),
            lt_len: self.lt.len(),
            ne_len: self.ne.len(),
        }
    }

    fn leave_scope(&mut self, mark: EnvMark) {
        self.scope_depth -= 1;
        self.le.truncate(mark.le_len);
        self.lt.truncate(mark.lt_len);
        self.ne.truncate(mark.ne_len);
        while self.undo.len() > mark.undo_len {
            match self.undo.pop().unwrap() {
                EnvUndo::Evaluated(v) => {
                    self.evaluated.remove(&v);
                }
                EnvUndo::Alias(k, Some(old)) => {
                    self.aliases.insert(k, old);
                }
                EnvUndo::Alias(k, None) => {
                    self.aliases.remove(&k);
                }
                EnvUndo::Def(k, Some(old)) => {
                    self.defs.insert(k, old);
                }
                EnvUndo::Def(k, None) => {
                    self.defs.remove(&k);
                }
                EnvUndo::Cmp(k, Some(old)) => {
                    self.cmps.insert(k, old);
                }
                EnvUndo::Cmp(k, None) => {
                    self.cmps.remove(&k);
                }
                EnvUndo::Cse(k) => {
                    self.cse.remove(&k);
                }
            }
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
        if self.is_safe_var(v) && !self.evaluated.contains(v) {
            let s = v.to_string();
            if self.scope_depth > 0 {
                self.undo.push(EnvUndo::Evaluated(s.clone()));
            }
            self.evaluated.insert(s);
        }
    }

    fn set_alias(&mut self, k: String, v: IAtom) {
        let old = self.aliases.insert(k.clone(), v);
        if self.scope_depth > 0 {
            self.undo.push(EnvUndo::Alias(k, old));
        }
    }

    fn set_def(&mut self, k: String, v: IDef) {
        let old = self.defs.insert(k.clone(), v);
        if self.scope_depth > 0 {
            self.undo.push(EnvUndo::Def(k, old));
        }
    }

    fn set_cmp(&mut self, k: String, v: (CmpOp, IAtom, IAtom)) {
        let old = self.cmps.insert(k.clone(), v);
        if self.scope_depth > 0 {
            self.undo.push(EnvUndo::Cmp(k, old));
        }
    }

    fn insert_cse(&mut self, key: CseKey, binder: &str) {
        if !self.cse.contains_key(&key) {
            if self.scope_depth > 0 {
                self.undo.push(EnvUndo::Cse(key.clone()));
            }
            self.cse.insert(key, binder.to_string());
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
            // Exact two's-complement unsigned -> signed facts:
            // If `0 <=s b` and `a <u b`, then `a` cannot have bit 63 set, so `0 <=s a <s b`.
            CmpOp::LtWord => {
                self.add_ne(a.clone(), b.clone());
                if self.prove_le(&IAtom::Lit(0), &b) {
                    self.add_le(IAtom::Lit(0), a.clone());
                    self.add_lt(a, b);
                }
            }
            CmpOp::LeWord => {
                if self.prove_le(&IAtom::Lit(0), &b) {
                    self.add_le(IAtom::Lit(0), a.clone());
                    self.add_le(a, b);
                }
            }
            CmpOp::GtWord => {
                self.add_ne(a.clone(), b.clone());
                if self.prove_le(&IAtom::Lit(0), &a) {
                    self.add_le(IAtom::Lit(0), b.clone());
                    self.add_lt(b, a);
                }
            }
            CmpOp::GeWord => {
                if self.prove_le(&IAtom::Lit(0), &a) {
                    self.add_le(IAtom::Lit(0), b.clone());
                    self.add_le(b, a);
                }
            }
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
        if self.le.is_empty() && self.lt.is_empty() {
            return None;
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
                    IDef::ShiftR(x, _) => {
                        // `0 <= x` => `0 <= (x >> c)` (both arithmetic and logical right shift).
                        if self.prove_le_d(&a, &IAtom::Lit(0), d1)
                            && self.prove_le_d(&IAtom::Lit(0), x, d1)
                        {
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
                    IDef::ShiftR(x, _) => {
                        // `0 <= x <= b` => `(x >> c) <= x <= b`.
                        if self.prove_le_d(&IAtom::Lit(0), x, d1)
                            && self.prove_le_d(x, &b, d1)
                        {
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
            CmpOp::LtWord => {
                if a == b {
                    Some(false)
                } else if let (IAtom::Lit(x), IAtom::Lit(y)) = (&a, &b) {
                    Some((*x as u64) < (*y as u64))
                } else if (self.prove_le(&IAtom::Lit(0), &a) && self.prove_lt(&a, &b))
                    || (self.prove_lt(&a, &IAtom::Lit(0)) && self.prove_lt(&b, &IAtom::Lit(0)) && self.prove_lt(&a, &b))
                    || (self.prove_le(&IAtom::Lit(0), &a) && self.prove_lt(&b, &IAtom::Lit(0)))
                {
                    Some(true)
                } else if (self.prove_le(&IAtom::Lit(0), &b) && (self.prove_lt(&a, &IAtom::Lit(0)) || self.prove_le(&b, &a)))
                    || (self.prove_lt(&a, &IAtom::Lit(0)) && self.prove_lt(&b, &IAtom::Lit(0)) && self.prove_le(&b, &a))
                {
                    Some(false)
                } else {
                    None
                }
            }
            CmpOp::LeWord => self.eval_cmp(CmpOp::LtWord, &b, &a).map(|v| !v),
            CmpOp::GtWord => self.eval_cmp(CmpOp::LtWord, &b, &a),
            CmpOp::GeWord => self.eval_cmp(CmpOp::LtWord, &a, &b).map(|v| !v),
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
        if commutative && cargs.len() == 2 && cargs[0] > cargs[1] {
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

    fn record_case_scrut(&mut self, scrut: &Core, binder: &str, track_cse: bool) {
        self.mark_eval(binder);
        match scrut {
            Core::Var(v) => {
                self.mark_eval(v);
                if self.is_safe_var(binder) && self.is_safe_var(v) {
                    let target = self.resolve(&IAtom::Var(v.clone()));
                    self.set_alias(binder.to_string(), target);
                }
            }
            Core::Lit(Lit::Int(n)) => {
                if self.is_safe_var(binder) {
                    self.set_alias(binder.to_string(), IAtom::Lit(*n));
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
                    if track_cse {
                        if let Some(key) = self.cse_key(p, args) {
                            self.insert_cse(key, binder);
                        }
                    }
                    if let [c0] = args.as_slice() {
                        if matches!(p.as_str(), "int2Word#" | "word2Int#") {
                            if let Some(a) = self.atom_from_core(c0) {
                                self.set_alias(binder.to_string(), a);
                            }
                        }
                    } else if let [c0, c1] = args.as_slice() {
                        if let (Some(a), Some(b)) = (self.atom_from_core(c0), self.atom_from_core(c1)) {
                            if let Some(op) = CmpOp::parse(p) {
                                self.set_cmp(binder.to_string(), (op, a, b));
                            } else if p == "+#" {
                                self.set_def(binder.to_string(), IDef::Add(a, b));
                            } else if p == "-#" {
                                self.set_def(binder.to_string(), IDef::Sub(a, b));
                            } else if matches!(p.as_str(), "uncheckedIShiftRA#" | "uncheckedIShiftRL#" | "uncheckedShiftRL#") {
                                if let IAtom::Lit(sh) = b {
                                    if (1..64).contains(&sh) {
                                        self.set_def(binder.to_string(), IDef::ShiftR(a, sh as u8));
                                    }
                                }
                            }
                        }
                    }
                }
            }
            Core::Case(..) => {
                if self.is_safe_var(binder) {
                    if let Some((lo, hi)) = detect_range_size(scrut, self) {
                        self.set_def(binder.to_string(), IDef::RangeSize(lo, hi));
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
            let saved_cse = std::mem::take(&mut env.cse);
            opt_expr(body, env, changed);
            env.cse = saved_cse;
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
            let any_nontrivial = alts.iter().any(|alt| {
                let body = match alt {
                    Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => b,
                };
                !matches!(body, Core::Var(_) | Core::Lit(_) | Core::Fail(_))
            });
            if !any_nontrivial {
                return;
            }
            let cmp_info = env.scrut_cmp(scrut);
            let outer_mark = env.enter_scope();
            env.record_case_scrut(scrut, binder, true);
            let mut saw_lit_1 = false;
            let mut saw_lit_0 = false;
            for alt in alts.iter_mut() {
                match alt {
                    Alt::Lit(Lit::Int(1), body) => {
                        saw_lit_1 = true;
                        if matches!(body, Core::Var(_) | Core::Lit(_) | Core::Fail(_)) {
                            continue;
                        }
                        let alt_mark = env.enter_scope();
                        if let Some((op, ref a, ref b)) = cmp_info {
                            env.add_cmp(op, a.clone(), b.clone(), true);
                        }
                        if env.is_safe_var(binder) {
                            env.set_alias(binder.clone(), IAtom::Lit(1));
                        }
                        opt_expr(body, env, changed);
                        env.leave_scope(alt_mark);
                    }
                    Alt::Lit(Lit::Int(0), body) => {
                        saw_lit_0 = true;
                        if matches!(body, Core::Var(_) | Core::Lit(_) | Core::Fail(_)) {
                            continue;
                        }
                        let alt_mark = env.enter_scope();
                        if let Some((op, ref a, ref b)) = cmp_info {
                            env.add_cmp(op, a.clone(), b.clone(), false);
                        }
                        if env.is_safe_var(binder) {
                            env.set_alias(binder.clone(), IAtom::Lit(0));
                        }
                        opt_expr(body, env, changed);
                        env.leave_scope(alt_mark);
                    }
                    Alt::Lit(Lit::Int(k), body) => {
                        if matches!(body, Core::Var(_) | Core::Lit(_) | Core::Fail(_)) {
                            continue;
                        }
                        let alt_mark = env.enter_scope();
                        if env.is_safe_var(binder) {
                            env.set_alias(binder.clone(), IAtom::Lit(*k));
                        }
                        opt_expr(body, env, changed);
                        env.leave_scope(alt_mark);
                    }
                    Alt::Lit(_, body) | Alt::Con(_, _, body) => {
                        if !matches!(body, Core::Var(_) | Core::Lit(_) | Core::Fail(_)) {
                            opt_expr(body, env, changed);
                        }
                    }
                    Alt::Default(body) => {
                        if matches!(body, Core::Var(_) | Core::Lit(_) | Core::Fail(_)) {
                            continue;
                        }
                        let alt_mark = env.enter_scope();
                        if let Some((op, ref a, ref b)) = cmp_info {
                            if saw_lit_1 && !saw_lit_0 {
                                env.add_cmp(op, a.clone(), b.clone(), false);
                            } else if saw_lit_0 && !saw_lit_1 {
                                env.add_cmp(op, a.clone(), b.clone(), true);
                            }
                        }
                        opt_expr(body, env, changed);
                        env.leave_scope(alt_mark);
                    }
                }
            }
            env.leave_scope(outer_mark);
        }
        Core::Let(bindings, body) => {
            // Single-binding recursive local loop with prims: try Houdini loop-invariant induction!
            if bindings.len() == 1 {
                let is_rec_loop = {
                    let (f, rhs) = &bindings[0];
                    env.is_safe_var(f)
                        && matches!(rhs, Core::Lam(..))
                        && env.rec_prim_loops.contains(f)
                };
                if is_rec_loop {
                    // Transform `body` first so entry calls have CSE/algebraic simplifications applied.
                    opt_expr(body, env, changed);
                    let f_name = bindings[0].0.clone();
                    let (ps, fn_body_ref) = split_lams_ref(&bindings[0].1);
                    let saved_cse = std::mem::take(&mut env.cse);
                    let arity = ps.len();
                    let mut entry_calls: Vec<(Vec<Option<IAtom>>, IntEnv<'_>)> = Vec::new();
                    let mut escaped = false;
                    collect_calls_in_scoped(body, &f_name, arity, env, &mut entry_calls, &mut escaped, true);
                    if !escaped && !entry_calls.is_empty() && has_escape(fn_body_ref, &f_name, arity) {
                        escaped = true;
                    }
                    if !escaped && !entry_calls.is_empty() {
                        let mut fn_env = env.clone_without_cse();
                        infer_loop_invariants(&f_name, &ps, fn_body_ref, &bindings[0].1, body, env, &entry_calls, &mut fn_env);
                        let fn_body_mut = split_lams_mut(&mut bindings[0].1);
                        opt_expr(fn_body_mut, &mut fn_env, changed);
                        env.cse = saved_cse;
                        return;
                    }
                    let fn_body_mut = split_lams_mut(&mut bindings[0].1);
                    opt_expr(fn_body_mut, env, changed);
                    env.cse = saved_cse;
                    return;
                }
            }
            for (_, rhs) in bindings.iter_mut() {
                opt_expr(rhs, env, changed);
            }
            opt_expr(body, env, changed);
        }
    }
}

/// Zero-allocation check: returns `true` iff `f` appears free in `c` in any unsafe position
/// (unsaturated or non-head position).
fn has_escape(c: &Core, f: &str, arity: usize) -> bool {
    match c {
        Core::Var(v) => v == f,
        Core::Lit(_) | Core::Fail(_) => false,
        Core::App(..) => {
            let mut cur = c;
            let mut n_args = 0usize;
            while let Core::App(fun, _) = cur {
                n_args += 1;
                cur = fun;
            }
            let head_is_f = matches!(cur, Core::Var(v) if v == f);
            if head_is_f {
                if n_args < arity {
                    return true;
                }
            } else if has_escape(cur, f, arity) {
                return true;
            }
            let mut walk = c;
            while let Core::App(fun, arg) = walk {
                if has_escape(arg, f, arity) {
                    return true;
                }
                walk = fun;
            }
            false
        }
        Core::Lam(p, b) => p != f && has_escape(b, f, arity),
        Core::Let(bs, b) => {
            if bs.iter().any(|(n, _)| n == f) {
                return false;
            }
            bs.iter().any(|(_, r)| has_escape(r, f, arity)) || has_escape(b, f, arity)
        }
        Core::Case(scrut, binder, alts) => {
            if has_escape(scrut, f, arity) {
                return true;
            }
            if binder == f {
                return false;
            }
            alts.iter().any(|alt| match alt {
                Alt::Con(_, vs, body) => !vs.iter().any(|v| v == f) && has_escape(body, f, arity),
                Alt::Lit(_, body) | Alt::Default(body) => has_escape(body, f, arity),
            })
        }
        Core::Con(_, args) | Core::Prim(_, args) => args.iter().any(|a| has_escape(a, f, arity)),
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

/// Marks every `Core` node pointer in `c` whose subtree contains a free occurrence of `f`.
/// Only nodes on paths leading to `f` are inserted into `marked`, so subtrees not mentioning `f`
/// are skipped in O(1) without touching `IntEnv`.
fn mark_mentions(c: &Core, f: &str, marked: &mut HashSet<usize>) -> bool {
    let hit = match c {
        Core::Var(v) => v == f,
        Core::Lit(_) | Core::Fail(_) => false,
        Core::App(fun, arg) => {
            let a = mark_mentions(fun, f, marked);
            let b = mark_mentions(arg, f, marked);
            a || b
        }
        Core::Lam(p, b) => p != f && mark_mentions(b, f, marked),
        Core::Let(bs, b) => {
            if bs.iter().any(|(n, _)| n == f) {
                false
            } else {
                let mut any = false;
                for (_, r) in bs {
                    if mark_mentions(r, f, marked) {
                        any = true;
                    }
                }
                if mark_mentions(b, f, marked) {
                    any = true;
                }
                any
            }
        }
        Core::Case(scrut, binder, alts) => {
            let mut any = mark_mentions(scrut, f, marked);
            if binder != f {
                for alt in alts {
                    match alt {
                        Alt::Con(_, vs, body) => {
                            if !vs.iter().any(|v| v == f) && mark_mentions(body, f, marked) {
                                any = true;
                            }
                        }
                        Alt::Lit(_, body) | Alt::Default(body) => {
                            if mark_mentions(body, f, marked) {
                                any = true;
                            }
                        }
                    }
                }
            }
            any
        }
        Core::Con(_, args) | Core::Prim(_, args) => {
            let mut any = false;
            for a in args {
                if mark_mentions(a, f, marked) {
                    any = true;
                }
            }
            any
        }
    };
    if hit {
        marked.insert(c as *const Core as usize);
    }
    hit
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
    let mut marked = HashSet::default();
    if !mark_mentions(c, f, &mut marked) {
        return;
    }
    let mut work_env = env.clone_without_cse();
    collect_calls_in_mut(c, f, arity, &mut work_env, &marked, out, escaped, true);
}

fn collect_calls_in_scoped<'a>(
    c: &Core,
    f: &str,
    arity: usize,
    env: &mut IntEnv<'a>,
    out: &mut Vec<(Vec<Option<IAtom>>, IntEnv<'a>)>,
    escaped: &mut bool,
    record_calls: bool,
) {
    if *escaped {
        return;
    }
    let mut marked = HashSet::default();
    if !mark_mentions(c, f, &mut marked) {
        return;
    }
    collect_calls_in_mut(c, f, arity, env, &marked, out, escaped, record_calls);
}

fn collect_calls_in_mut<'a>(
    c: &Core,
    f: &str,
    arity: usize,
    env: &mut IntEnv<'a>,
    marked: &HashSet<usize>,
    out: &mut Vec<(Vec<Option<IAtom>>, IntEnv<'a>)>,
    escaped: &mut bool,
    record_calls: bool,
) {
    if *escaped || !marked.contains(&(c as *const Core as usize)) {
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
                    if marked.contains(&(*a as *const Core as usize)) {
                        collect_calls_in_mut(a, f, arity, env, marked, out, escaped, record_calls);
                    }
                }
                if !*escaped && record_calls {
                    let atoms = args[..arity].iter().map(|a| env.atom_from_core(a)).collect();
                    out.push((atoms, env.clone_for_call_snapshot()));
                }
            } else {
                if marked.contains(&(cur as *const Core as usize)) {
                    collect_calls_in_mut(cur, f, arity, env, marked, out, escaped, record_calls);
                }
                for a in args {
                    if marked.contains(&(a as *const Core as usize)) {
                        collect_calls_in_mut(a, f, arity, env, marked, out, escaped, record_calls);
                    }
                }
            }
        }
        Core::Lam(p, b) => {
            if p != f && marked.contains(&(b.as_ref() as *const Core as usize)) {
                collect_calls_in_mut(b, f, arity, env, marked, out, escaped, record_calls);
            }
        }
        Core::Let(bs, b) => {
            if bs.iter().any(|(n, _)| n == f) {
                return;
            }
            for (_, r) in bs {
                if marked.contains(&(r as *const Core as usize)) {
                    collect_calls_in_mut(r, f, arity, env, marked, out, escaped, record_calls);
                }
            }
            if marked.contains(&(b.as_ref() as *const Core as usize)) {
                collect_calls_in_mut(b, f, arity, env, marked, out, escaped, record_calls);
            }
        }
        Core::Con(_, args) | Core::Prim(_, args) => {
            for a in args {
                if marked.contains(&(a as *const Core as usize)) {
                    collect_calls_in_mut(a, f, arity, env, marked, out, escaped, record_calls);
                }
            }
        }
        Core::Case(scrut, binder, alts) => {
            if marked.contains(&(scrut.as_ref() as *const Core as usize)) {
                collect_calls_in_mut(scrut, f, arity, env, marked, out, escaped, record_calls);
                if *escaped {
                    return;
                }
            }
            if binder == f {
                return;
            }
            let any_alt_marked = alts.iter().any(|alt| match alt {
                Alt::Con(_, vs, body) => {
                    !vs.iter().any(|v| v == f) && marked.contains(&(body as *const Core as usize))
                }
                Alt::Lit(_, body) | Alt::Default(body) => {
                    marked.contains(&(body as *const Core as usize))
                }
            });
            if !any_alt_marked {
                return;
            }
            let cmp_info = env.scrut_cmp(scrut);
            let cmp_eval = cmp_info.as_ref().and_then(|(op, a, b)| env.eval_cmp(*op, a, b));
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
            let outer_mark = env.enter_scope();
            env.record_case_scrut(scrut, binder, false);
            let mut saw_lit_1 = false;
            let mut saw_lit_0 = false;
            for alt in alts {
                if *escaped {
                    break;
                }
                match alt {
                    Alt::Lit(Lit::Int(1), body) => {
                        saw_lit_1 = true;
                        if !marked.contains(&(body as *const Core as usize)) {
                            continue;
                        }
                        if known_lit.is_some_and(|k| k != 1) || cmp_eval == Some(false) {
                            continue;
                        }
                        let alt_mark = env.enter_scope();
                        if let Some((op, ref a, ref b)) = cmp_info {
                            env.add_cmp(op, a.clone(), b.clone(), true);
                        }
                        if env.is_safe_var(binder) {
                            env.set_alias(binder.clone(), IAtom::Lit(1));
                        }
                        collect_calls_in_mut(body, f, arity, env, marked, out, escaped, record_calls);
                        env.leave_scope(alt_mark);
                    }
                    Alt::Lit(Lit::Int(0), body) => {
                        saw_lit_0 = true;
                        if !marked.contains(&(body as *const Core as usize)) {
                            continue;
                        }
                        if known_lit.is_some_and(|k| k != 0) || cmp_eval == Some(true) {
                            continue;
                        }
                        let alt_mark = env.enter_scope();
                        if let Some((op, ref a, ref b)) = cmp_info {
                            env.add_cmp(op, a.clone(), b.clone(), false);
                        }
                        if env.is_safe_var(binder) {
                            env.set_alias(binder.clone(), IAtom::Lit(0));
                        }
                        collect_calls_in_mut(body, f, arity, env, marked, out, escaped, record_calls);
                        env.leave_scope(alt_mark);
                    }
                    Alt::Lit(Lit::Int(k), body) => {
                        if !marked.contains(&(body as *const Core as usize)) {
                            continue;
                        }
                        if known_lit.is_some_and(|kl| kl != *k) {
                            continue;
                        }
                        let alt_mark = env.enter_scope();
                        if env.is_safe_var(binder) {
                            env.set_alias(binder.clone(), IAtom::Lit(*k));
                        }
                        collect_calls_in_mut(body, f, arity, env, marked, out, escaped, record_calls);
                        env.leave_scope(alt_mark);
                    }
                    Alt::Lit(_, body) => {
                        if marked.contains(&(body as *const Core as usize)) {
                            collect_calls_in_mut(body, f, arity, env, marked, out, escaped, record_calls);
                        }
                    }
                    Alt::Con(_, vs, body) => {
                        if !vs.iter().any(|v| v == f) && marked.contains(&(body as *const Core as usize)) {
                            collect_calls_in_mut(body, f, arity, env, marked, out, escaped, record_calls);
                        }
                    }
                    Alt::Default(body) => {
                        if !marked.contains(&(body as *const Core as usize)) {
                            continue;
                        }
                        if let Some(kl) = known_lit {
                            if (kl == 1 && saw_lit_1) || (kl == 0 && saw_lit_0) {
                                continue;
                            }
                        }
                        let alt_mark = env.enter_scope();
                        if let Some((op, ref a, ref b)) = cmp_info {
                            if saw_lit_1 && !saw_lit_0 {
                                if cmp_eval == Some(true) {
                                    env.leave_scope(alt_mark);
                                    continue;
                                }
                                env.add_cmp(op, a.clone(), b.clone(), false);
                            } else if saw_lit_0 && !saw_lit_1 {
                                if cmp_eval == Some(false) {
                                    env.leave_scope(alt_mark);
                                    continue;
                                }
                                env.add_cmp(op, a.clone(), b.clone(), true);
                            }
                        }
                        collect_calls_in_mut(body, f, arity, env, marked, out, escaped, record_calls);
                        env.leave_scope(alt_mark);
                    }
                }
            }
            env.leave_scope(outer_mark);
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

    // Gather candidate outer atoms from the first entry call, outer env, and comparisons in
    // `fn_body` (e.g. `0#`, loop bounds `len`, or fixed table limits checked inside the loop).
    let mut pool = entry_calls[0].1.collect_atoms();
    for a in outer_env.collect_atoms() {
        if !pool.contains(&a) {
            pool.push(a);
        }
    }
    if !pool.contains(&IAtom::Lit(0)) {
        pool.push(IAtom::Lit(0));
    }
    fn collect_body_cmp_seeds(e: &Core, is_outer: &impl Fn(&IAtom) -> bool, out: &mut Vec<IAtom>, cap: usize) {
        if out.len() >= cap {
            return;
        }
        match e {
            Core::Prim(p, args)
                if args.len() == 2
                    && matches!(p.as_str(), "<#" | "<=#" | ">#" | ">=#" | "==#" | "/=#") =>
            {
                for a in args {
                    if out.len() >= cap {
                        break;
                    }
                    let atom = match a {
                        Core::Lit(Lit::Int(n)) => Some(IAtom::Lit(*n)),
                        Core::Var(v) => Some(IAtom::Var(v.clone())),
                        _ => None,
                    };
                    if let Some(atom) = atom {
                        if is_outer(&atom) && !out.contains(&atom) {
                            out.push(atom);
                        }
                    }
                }
                for a in args {
                    collect_body_cmp_seeds(a, is_outer, out, cap);
                }
            }
            Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
            Core::App(f, a) => {
                collect_body_cmp_seeds(f, is_outer, out, cap);
                collect_body_cmp_seeds(a, is_outer, out, cap);
            }
            Core::Lam(_, b) => collect_body_cmp_seeds(b, is_outer, out, cap),
            Core::Let(bs, body) => {
                for (_, r) in bs {
                    collect_body_cmp_seeds(r, is_outer, out, cap);
                }
                collect_body_cmp_seeds(body, is_outer, out, cap);
            }
            Core::Case(s, _, alts) => {
                collect_body_cmp_seeds(s, is_outer, out, cap);
                for a in alts {
                    let (Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b)) = a;
                    collect_body_cmp_seeds(b, is_outer, out, cap);
                }
            }
            Core::Con(_, args) | Core::Prim(_, args) => {
                for a in args {
                    collect_body_cmp_seeds(a, is_outer, out, cap);
                }
            }
        }
    }
    let seed_cap = pool.len() + 16;
    collect_body_cmp_seeds(fn_body, &is_outer, &mut pool, seed_cap);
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

/// Loop-invariant constructor unpack and pure scrutinee specialization (peeling iteration 0).
///
/// For any local self-recursive loop `let f = \p0..pk -> body in rest` where every recursive
/// occurrence of `f` in `body` is dominated by one or more `case s of Con/Lit -> ...` matches on
/// loop-invariant free variables `v` (such as `STUArray`/`Vector`/`ByteString` descriptors or
/// environment records) or pure loop-invariant expressions `s` (e.g. `parseVal doc`, `skipWS rest`),
/// inserts an inner worker `f~luN` at the deepest dominating invariant match whose body has those
/// invariant matches statically eliminated using the already-evaluated/unpacked iteration-0 results.
///
/// Iteration 0 executes `f`'s original body verbatim (preserving exact laziness, effect ordering,
/// and exception ordering even when a loop exits on iteration 0), then hands off all subsequent
/// iterations to `f~luN` with zero repeated evaluation or unpacking.
pub(crate) fn specialize_loop_unpacks(binds: &mut [TopBind], own_start: usize) -> HashSet<String> {
    specialize_loop_unpacks_filtered(binds, own_start, None)
}

pub(crate) fn specialize_loop_unpacks_filtered(
    binds: &mut [TopBind],
    own_start: usize,
    only: Option<&HashSet<String>>,
) -> HashSet<String> {
    if own_start >= binds.len() {
        return HashSet::default();
    }
    if let Some(filter) = only {
        if filter.is_empty() {
            return HashSet::default();
        }
    }
    // Collect pure globals on demand ONLY if `binds[own_start..]` actually contains a candidate
    // self-recursive loop with a dominating non-`Var` loop-invariant `Case` scrutinee. Modules
    // without such loops pay zero cost and never inspect `binds[..own_start]`.
    let pure_globals = collect_pure_loop_globals(binds, own_start, only);
    let own = &mut binds[own_start..];
    const BIND_LU_STRIDE: u64 = 1 << 16;
    let base = super::simplify::reserve_fresh_range((own.len() as u64).saturating_mul(BIND_LU_STRIDE));
    let per_chunk = crate::pool::par_for_each_chunk_mut_collect(own, 32, 64, |chunk_start, chunk| {
        let mut local = Vec::new();
        for (offset, bind) in chunk.iter_mut().enumerate() {
            if bind.name.contains(".$rule%") || only.is_some_and(|f| !f.contains(&bind.name)) {
                continue;
            }
            let mut next_id = base + ((chunk_start + offset) as u64) * BIND_LU_STRIDE;
            let id_limit = next_id + BIND_LU_STRIDE;
            let mut changed = false;
            specialize_loop_unpacks_expr(
                &mut bind.body,
                &pure_globals,
                &mut HashSet::default(),
                &mut next_id,
                id_limit,
                &mut changed,
            );
            if changed {
                local.push(bind.name.clone());
            }
        }
        local
    });
    let mut changed_binds = HashSet::default();
    for v in per_chunk {
        changed_binds.extend(v);
    }
    changed_binds
}

fn lu_is_pure_prim(p: &str) -> bool {
    (super::simplify::is_strict_prim(p)
        && !p.contains("OffAddr")
        && !p.contains("ByteArrayContents")
        && !p.contains("byteArrayContents"))
        || matches!(p, "seq" | "lazy" | "oneShot" | "inline" | "raise#")
}

/// Counts manifest outer `Core::Lam` binders on `e`.
fn lu_lam_arity(mut e: &Core) -> usize {
    let mut arity = 0;
    while let Core::Lam(_, b) = e {
        arity += 1;
        e = b;
    }
    arity
}

/// Top-level bindings that must never be treated as pure callees by loop-unpack peeling.
fn lu_is_excluded_global(name: &str) -> bool {
    name.starts_with("$rule$")
        || matches!(
            name,
            "GHC.Magic.noinline"
                | "GHC.Magic.lazy"
                | "GHC.Internal.Magic.noinline"
                | "GHC.Internal.Magic.lazy"
        )
}

/// Conservatively checks whether `e` performs no IO/mutable-state effects and collects any
/// referenced global indices into `deps`. Local variables in `shadowed` may be referenced as
/// values, but may only be called in application head position if present in `local_lams` with
/// `nargs <= arity`. Globals and direct `Core::Lam` heads likewise require `nargs <= arity`
/// so over-application cannot invoke an unknown returned function (such as an `IO` action).
fn lu_scan_purity<'a>(
    e: &'a Core,
    global_idx: &HashMap<&str, usize>,
    global_arities: &[usize],
    local_lams: &mut HashMap<&'a str, usize>,
    shadowed: &mut HashMap<&'a str, usize>,
    deps: &mut Vec<usize>,
) -> bool {
    match e {
        Core::Lit(_) | Core::Fail(_) => true,
        Core::Var(v) => {
            if shadowed.get(v.as_str()).copied().unwrap_or(0) > 0 {
                true
            } else if super::simplify::diverging_error_arity(v).is_some() {
                true
            } else if let Some(&idx) = global_idx.get(v.as_str()) {
                deps.push(idx);
                true
            } else {
                false
            }
        }
        Core::Lam(p, b) => {
            *shadowed.entry(p.as_str()).or_default() += 1;
            let prev = local_lams.remove(p.as_str());
            let ok = lu_scan_purity(b, global_idx, global_arities, local_lams, shadowed, deps);
            if let Some(a) = prev {
                local_lams.insert(p.as_str(), a);
            }
            *shadowed.get_mut(p.as_str()).unwrap() -= 1;
            ok
        }
        Core::App(..) => {
            let mut nargs = 0usize;
            let mut head = e;
            while let Core::App(f, _) = head {
                nargs += 1;
                head = f;
            }
            let head_ok = match head {
                Core::Fail(_) => true,
                Core::Var(v) => {
                    if shadowed.get(v.as_str()).copied().unwrap_or(0) > 0 {
                        local_lams.get(v.as_str()).is_some_and(|&arity| nargs <= arity)
                    } else if super::simplify::diverging_error_arity(v).is_some_and(|min| nargs >= min) {
                        true
                    } else if let Some(&idx) = global_idx.get(v.as_str()) {
                        if nargs <= global_arities[idx] {
                            deps.push(idx);
                            true
                        } else {
                            false
                        }
                    } else {
                        false
                    }
                }
                Core::Lam(..) => {
                    nargs <= lu_lam_arity(head)
                        && lu_scan_purity(head, global_idx, global_arities, local_lams, shadowed, deps)
                }
                _ => false,
            };
            if !head_ok {
                return false;
            }
            let mut cur = e;
            while let Core::App(f, a) = cur {
                if !lu_scan_purity(a, global_idx, global_arities, local_lams, shadowed, deps) {
                    return false;
                }
                cur = f;
            }
            true
        }
        Core::Let(bs, body) => {
            let mut saved_lams: Vec<(&'a str, Option<usize>)> = Vec::with_capacity(bs.len());
            for (n, rhs) in bs {
                *shadowed.entry(n.as_str()).or_default() += 1;
                let arity = lu_lam_arity(rhs);
                let prev = if arity > 0 {
                    local_lams.insert(n.as_str(), arity)
                } else {
                    local_lams.remove(n.as_str())
                };
                saved_lams.push((n.as_str(), prev));
            }
            let ok = bs
                .iter()
                .all(|(_, r)| lu_scan_purity(r, global_idx, global_arities, local_lams, shadowed, deps))
                && lu_scan_purity(body, global_idx, global_arities, local_lams, shadowed, deps);
            for (n, prev) in saved_lams.into_iter().rev() {
                if let Some(a) = prev {
                    local_lams.insert(n, a);
                } else {
                    local_lams.remove(n);
                }
                *shadowed.get_mut(n).unwrap() -= 1;
            }
            ok
        }
        Core::Case(s, b, alts) => {
            if !lu_scan_purity(s, global_idx, global_arities, local_lams, shadowed, deps) {
                return false;
            }
            *shadowed.entry(b.as_str()).or_default() += 1;
            let prev_b = local_lams.remove(b.as_str());
            let ok = alts.iter().all(|alt| match alt {
                Alt::Con(_, vars, rhs) => {
                    let mut saved_vars: Vec<(&'a str, Option<usize>)> = Vec::with_capacity(vars.len());
                    for v in vars {
                        *shadowed.entry(v.as_str()).or_default() += 1;
                        saved_vars.push((v.as_str(), local_lams.remove(v.as_str())));
                    }
                    let r = lu_scan_purity(rhs, global_idx, global_arities, local_lams, shadowed, deps);
                    for (v, prev) in saved_vars.into_iter().rev() {
                        if let Some(a) = prev {
                            local_lams.insert(v, a);
                        }
                        *shadowed.get_mut(v).unwrap() -= 1;
                    }
                    r
                }
                Alt::Lit(_, rhs) | Alt::Default(rhs) => {
                    lu_scan_purity(rhs, global_idx, global_arities, local_lams, shadowed, deps)
                }
            });
            if let Some(a) = prev_b {
                local_lams.insert(b.as_str(), a);
            }
            *shadowed.get_mut(b.as_str()).unwrap() -= 1;
            ok
        }
        Core::Con(_, args) => args
            .iter()
            .all(|a| lu_scan_purity(a, global_idx, global_arities, local_lams, shadowed, deps)),
        Core::Prim(p, args) => {
            lu_is_pure_prim(p)
                && args
                    .iter()
                    .all(|a| lu_scan_purity(a, global_idx, global_arities, local_lams, shadowed, deps))
        }
    }
}

/// Checks whether `e` is pure given a pre-verified map of `pure_globals` (mapping each pure
/// global's name to its manifest outer `Core::Lam` arity) and in-scope local variable names
/// `env_locals`.
fn lu_expr_is_pure(e: &Core, pure_globals: &HashMap<String, usize>, env_locals: &HashSet<String>) -> bool {
    fn go<'a>(
        e: &'a Core,
        pure_globals: &HashMap<String, usize>,
        local_lams: &mut HashMap<&'a str, usize>,
        shadowed: &mut HashMap<&'a str, usize>,
    ) -> bool {
        match e {
            Core::Lit(_) | Core::Fail(_) => true,
            Core::Var(v) => {
                shadowed.get(v.as_str()).copied().unwrap_or(0) > 0
                    || super::simplify::diverging_error_arity(v).is_some()
                    || pure_globals.contains_key(v.as_str())
            }
            Core::Lam(p, b) => {
                *shadowed.entry(p.as_str()).or_default() += 1;
                let prev = local_lams.remove(p.as_str());
                let ok = go(b, pure_globals, local_lams, shadowed);
                if let Some(a) = prev {
                    local_lams.insert(p.as_str(), a);
                }
                *shadowed.get_mut(p.as_str()).unwrap() -= 1;
                ok
            }
            Core::App(..) => {
                let mut nargs = 0usize;
                let mut head = e;
                while let Core::App(f, _) = head {
                    nargs += 1;
                    head = f;
                }
                let head_ok = match head {
                    Core::Fail(_) => true,
                    Core::Var(v) => {
                        if shadowed.get(v.as_str()).copied().unwrap_or(0) > 0 {
                            local_lams.get(v.as_str()).is_some_and(|&arity| nargs <= arity)
                        } else {
                            super::simplify::diverging_error_arity(v).is_some_and(|min| nargs >= min)
                                || pure_globals.get(v.as_str()).is_some_and(|&arity| nargs <= arity)
                        }
                    }
                    Core::Lam(..) => nargs <= lu_lam_arity(head) && go(head, pure_globals, local_lams, shadowed),
                    _ => false,
                };
                if !head_ok {
                    return false;
                }
                let mut cur = e;
                while let Core::App(f, a) = cur {
                    if !go(a, pure_globals, local_lams, shadowed) {
                        return false;
                    }
                    cur = f;
                }
                true
            }
            Core::Let(bs, body) => {
                let mut saved_lams: Vec<(&'a str, Option<usize>)> = Vec::with_capacity(bs.len());
                for (n, rhs) in bs {
                    *shadowed.entry(n.as_str()).or_default() += 1;
                    let arity = lu_lam_arity(rhs);
                    let prev = if arity > 0 {
                        local_lams.insert(n.as_str(), arity)
                    } else {
                        local_lams.remove(n.as_str())
                    };
                    saved_lams.push((n.as_str(), prev));
                }
                let ok = bs.iter().all(|(_, r)| go(r, pure_globals, local_lams, shadowed))
                    && go(body, pure_globals, local_lams, shadowed);
                for (n, prev) in saved_lams.into_iter().rev() {
                    if let Some(a) = prev {
                        local_lams.insert(n, a);
                    } else {
                        local_lams.remove(n);
                    }
                    *shadowed.get_mut(n).unwrap() -= 1;
                }
                ok
            }
            Core::Case(s, b, alts) => {
                if !go(s, pure_globals, local_lams, shadowed) {
                    return false;
                }
                *shadowed.entry(b.as_str()).or_default() += 1;
                let prev_b = local_lams.remove(b.as_str());
                let ok = alts.iter().all(|alt| match alt {
                    Alt::Con(_, vars, rhs) => {
                        let mut saved_vars: Vec<(&'a str, Option<usize>)> = Vec::with_capacity(vars.len());
                        for v in vars {
                            *shadowed.entry(v.as_str()).or_default() += 1;
                            saved_vars.push((v.as_str(), local_lams.remove(v.as_str())));
                        }
                        let r = go(rhs, pure_globals, local_lams, shadowed);
                        for (v, prev) in saved_vars.into_iter().rev() {
                            if let Some(a) = prev {
                                local_lams.insert(v, a);
                            }
                            *shadowed.get_mut(v).unwrap() -= 1;
                        }
                        r
                    }
                    Alt::Lit(_, rhs) | Alt::Default(rhs) => go(rhs, pure_globals, local_lams, shadowed),
                });
                if let Some(a) = prev_b {
                    local_lams.insert(b.as_str(), a);
                }
                *shadowed.get_mut(b.as_str()).unwrap() -= 1;
                ok
            }
            Core::Con(_, args) => args.iter().all(|a| go(a, pure_globals, local_lams, shadowed)),
            Core::Prim(p, args) => lu_is_pure_prim(p) && args.iter().all(|a| go(a, pure_globals, local_lams, shadowed)),
        }
    }
    let mut local_lams = HashMap::default();
    let mut shadowed: HashMap<&str, usize> = env_locals.iter().map(|s| (s.as_str(), 1)).collect();
    go(e, pure_globals, &mut local_lams, &mut shadowed)
}

/// Scans `binds[own_start..]` for candidate self-recursive loops with dominating non-`Var`
/// `Case` scrutinees, then verifies the transitive purity of ONLY those scrutinees' global callees,
/// returning a map from each verified pure global's name to its manifest outer `Core::Lam` arity.
fn collect_pure_loop_globals(
    binds: &[TopBind],
    own_start: usize,
    only: Option<&HashSet<String>>,
) -> HashMap<String, usize> {
    fn gather_from_loop<'a>(
        f: &str,
        rhs: &'a Core,
        env_locals: &HashSet<String>,
        out: &mut Vec<(&'a Core, HashSet<String>)>,
    ) {
        let mut params = Vec::new();
        let mut inner = rhs;
        while let Core::Lam(p, b) = inner {
            params.push(p.as_str());
            inner = b;
        }
        if params.is_empty() || params.contains(&f) {
            return;
        }
        let total_uses = lu_count_free_var(inner, f);
        if total_uses == 0 || lu_hot_size(inner, 251) > 250 {
            return;
        }
        let mut loop_variant: HashSet<&str> = HashSet::default();
        loop_variant.insert(f);
        for &p in &params {
            loop_variant.insert(p);
        }
        let mut spine_locals = env_locals.clone();
        let mut cur = inner;
        loop {
            match cur {
                Core::Case(scrut, cb, alts) => {
                    if lu_count_free_var(scrut, f) > 0 || cb == f {
                        break;
                    }
                    let mut unique_alt = None;
                    for (i, a) in alts.iter().enumerate() {
                        let (shadowed, abody) = match a {
                            Alt::Con(_, fs, b) => (fs.iter().any(|x| x == f), b),
                            Alt::Lit(_, b) | Alt::Default(b) => (false, b),
                        };
                        if !shadowed && lu_count_free_var(abody, f) == total_uses {
                            unique_alt = Some(i);
                            break;
                        }
                    }
                    let Some(alt_idx) = unique_alt else { break };
                    let mut sfvs = HashSet::default();
                    lu_collect_free_vars(scrut, &mut HashSet::default(), &mut sfvs);
                    let is_inv = sfvs.iter().all(|v| !loop_variant.contains(v.as_str()));
                    match &alts[alt_idx] {
                        Alt::Con(_, fields, abody) => {
                            if is_inv {
                                if !matches!(&**scrut, Core::Var(_)) {
                                    out.push((scrut, spine_locals.clone()));
                                }
                            } else {
                                loop_variant.insert(cb.as_str());
                                for fld in fields {
                                    loop_variant.insert(fld.as_str());
                                }
                            }
                            spine_locals.insert(cb.clone());
                            for fld in fields {
                                spine_locals.insert(fld.clone());
                            }
                            cur = abody;
                        }
                        Alt::Lit(_, abody) => {
                            if is_inv && !matches!(&**scrut, Core::Var(_)) {
                                out.push((scrut, spine_locals.clone()));
                            } else {
                                loop_variant.insert(cb.as_str());
                            }
                            spine_locals.insert(cb.clone());
                            cur = abody;
                        }
                        Alt::Default(abody) => {
                            loop_variant.insert(cb.as_str());
                            spine_locals.insert(cb.clone());
                            cur = abody;
                        }
                    }
                }
                Core::Let(ibs, ibody) => {
                    if ibs.iter().any(|(n, _)| n == f) || lu_count_free_var(ibody, f) != total_uses {
                        break;
                    }
                    for (n, _) in ibs {
                        loop_variant.insert(n.as_str());
                        spine_locals.insert(n.clone());
                    }
                    cur = ibody;
                }
                _ => break,
            }
        }
    }

    fn scan_expr<'a>(
        e: &'a Core,
        env_locals: &mut HashSet<String>,
        out: &mut Vec<(&'a Core, HashSet<String>)>,
    ) {
        match e {
            Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
            Core::App(f, a) => {
                scan_expr(f, env_locals, out);
                scan_expr(a, env_locals, out);
            }
            Core::Lam(p, b) => {
                let added = env_locals.insert(p.clone());
                scan_expr(b, env_locals, out);
                if added {
                    env_locals.remove(p.as_str());
                }
            }
            Core::Let(bs, body) => {
                let mut added = Vec::with_capacity(bs.len());
                for (n, _) in bs {
                    if env_locals.insert(n.clone()) {
                        added.push(n.clone());
                    }
                }
                for (_, r) in bs {
                    scan_expr(r, env_locals, out);
                }
                scan_expr(body, env_locals, out);
                if bs.len() == 1 {
                    gather_from_loop(&bs[0].0, &bs[0].1, env_locals, out);
                }
                for n in added {
                    env_locals.remove(n.as_str());
                }
            }
            Core::Case(s, cb, alts) => {
                scan_expr(s, env_locals, out);
                let added_cb = env_locals.insert(cb.clone());
                for a in alts {
                    match a {
                        Alt::Con(_, fs, b) => {
                            let mut added = Vec::with_capacity(fs.len());
                            for fld in fs {
                                if env_locals.insert(fld.clone()) {
                                    added.push(fld.clone());
                                }
                            }
                            scan_expr(b, env_locals, out);
                            for fld in added {
                                env_locals.remove(fld.as_str());
                            }
                        }
                        Alt::Lit(_, b) | Alt::Default(b) => scan_expr(b, env_locals, out),
                    }
                }
                if added_cb {
                    env_locals.remove(cb.as_str());
                }
            }
            Core::Con(_, args) | Core::Prim(_, args) => {
                for a in args {
                    scan_expr(a, env_locals, out);
                }
            }
        }
    }

    let mut candidates: Vec<(&Core, HashSet<String>)> = Vec::new();
    let mut env_locals = HashSet::default();
    for b in &binds[own_start..] {
        if b.name.contains(".$rule%") || only.is_some_and(|f| !f.contains(&b.name)) {
            continue;
        }
        env_locals.clear();
        scan_expr(&b.body, &mut env_locals, &mut candidates);
    }
    if candidates.is_empty() {
        return HashMap::default();
    }

    const MAX_PURITY_VISIT: usize = 512;
    let global_idx: HashMap<&str, usize> = binds
        .iter()
        .enumerate()
        .filter(|(_, b)| !lu_is_excluded_global(&b.name))
        .map(|(i, b)| (b.name.as_str(), i))
        .collect();
    let global_arities: Vec<usize> = binds.iter().map(|b| lu_lam_arity(&b.body)).collect();
    let mut finalized: HashMap<usize, bool> = HashMap::default();
    let mut pure_globals: HashMap<String, usize> = HashMap::default();

    for (scrut, locals) in candidates {
        let mut local_lams = HashMap::default();
        let mut shadowed: HashMap<&str, usize> = locals.iter().map(|s| (s.as_str(), 1)).collect();
        let mut worklist = Vec::new();
        if !lu_scan_purity(scrut, &global_idx, &global_arities, &mut local_lams, &mut shadowed, &mut worklist) {
            continue;
        }
        let mut visited: HashSet<usize> = HashSet::default();
        let mut ok = true;
        while let Some(g) = worklist.pop() {
            if let Some(&res) = finalized.get(&g) {
                if !res {
                    ok = false;
                    break;
                }
                continue;
            }
            if !visited.insert(g) {
                continue;
            }
            if visited.len() > MAX_PURITY_VISIT {
                ok = false;
                break;
            }
            let b = &binds[g];
            if lu_is_excluded_global(&b.name) {
                finalized.insert(g, false);
                ok = false;
                break;
            }
            let mut g_lams = HashMap::default();
            let mut g_shadow = HashMap::default();
            if !lu_scan_purity(
                &b.body,
                &global_idx,
                &global_arities,
                &mut g_lams,
                &mut g_shadow,
                &mut worklist,
            ) {
                finalized.insert(g, false);
                ok = false;
                break;
            }
        }
        if ok {
            for g in visited {
                finalized.insert(g, true);
                pure_globals.insert(binds[g].name.clone(), global_arities[g]);
            }
        }
    }
    pure_globals
}

#[derive(Clone, Copy)]
enum LuPathStep {
    CaseAlt(usize),
    LetBody,
}

fn lu_is_bottom_call(e: &Core) -> bool {
    let mut cur = e;
    loop {
        match cur {
            Core::Let(_, b) => cur = b,
            Core::Fail(_) => return true,
            Core::Prim(p, args) if p == "raise#" && args.len() == 1 => return true,
            Core::App(..) => {
                let mut nargs = 0usize;
                let mut head = cur;
                while let Core::App(f, _) = head {
                    nargs += 1;
                    head = f;
                }
                return match head {
                    Core::Fail(_) => true,
                    Core::Prim(p, args) if p == "raise#" && args.len() == 1 => true,
                    Core::Var(v) => super::simplify::diverging_error_arity(v).is_some_and(|min| nargs >= min),
                    _ => false,
                };
            }
            Core::Var(v) => return super::simplify::diverging_error_arity(v).is_some_and(|min| min == 0),
            _ => return false,
        }
    }
}

fn lu_hot_size(e: &Core, limit: usize) -> usize {
    if limit == 0 || lu_is_bottom_call(e) {
        return 0;
    }
    match e {
        Core::Var(_) | Core::Lit(_) | Core::Fail(_) => 1,
        Core::App(f, a) => {
            let s1 = 1 + lu_hot_size(f, limit.saturating_sub(1));
            if s1 >= limit {
                return limit;
            }
            (s1 + lu_hot_size(a, limit - s1)).min(limit)
        }
        Core::Lam(_, b) => (1 + lu_hot_size(b, limit.saturating_sub(1))).min(limit),
        Core::Let(bs, b) => {
            let mut acc = 1usize;
            for (_, r) in bs {
                if acc >= limit {
                    return limit;
                }
                acc = (acc + lu_hot_size(r, limit - acc)).min(limit);
            }
            if acc >= limit {
                return limit;
            }
            (acc + lu_hot_size(b, limit - acc)).min(limit)
        }
        Core::Case(s, _, alts) => {
            let mut acc = 1 + lu_hot_size(s, limit.saturating_sub(1));
            for a in alts {
                if acc >= limit {
                    return limit;
                }
                let (Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b)) = a;
                acc = (acc + lu_hot_size(b, limit - acc)).min(limit);
            }
            acc.min(limit)
        }
        Core::Con(_, args) | Core::Prim(_, args) => {
            let mut acc = 1usize;
            for a in args {
                if acc >= limit {
                    return limit;
                }
                acc = (acc + lu_hot_size(a, limit - acc)).min(limit);
            }
            acc.min(limit)
        }
    }
}

fn lu_count_free_var(e: &Core, target: &str) -> usize {
    match e {
        Core::Var(v) => usize::from(v == target),
        Core::Lit(_) | Core::Fail(_) => 0,
        Core::App(f, a) => lu_count_free_var(f, target) + lu_count_free_var(a, target),
        Core::Lam(p, b) => {
            if p == target {
                0
            } else {
                lu_count_free_var(b, target)
            }
        }
        Core::Let(bs, b) => {
            if bs.iter().any(|(n, _)| n == target) {
                return 0;
            }
            bs.iter().map(|(_, r)| lu_count_free_var(r, target)).sum::<usize>() + lu_count_free_var(b, target)
        }
        Core::Case(s, cb, alts) => {
            let mut total = lu_count_free_var(s, target);
            if cb == target {
                return total;
            }
            for a in alts {
                match a {
                    Alt::Con(_, fs, b) => {
                        if !fs.iter().any(|x| x == target) {
                            total += lu_count_free_var(b, target);
                        }
                    }
                    Alt::Lit(_, b) | Alt::Default(b) => {
                        total += lu_count_free_var(b, target);
                    }
                }
            }
            total
        }
        Core::Con(_, args) | Core::Prim(_, args) => args.iter().map(|a| lu_count_free_var(a, target)).sum(),
    }
}

/// Renames every local binder inside `e` by appending `tag`, leaving all free variables untouched.
fn lu_freshen_all(e: &mut Core, tag: &str, env: &mut HashMap<String, String>) {
    match e {
        Core::Var(v) => {
            if let Some(new_v) = env.get(v.as_str()) {
                *v = new_v.clone();
            }
        }
        Core::Lit(_) | Core::Fail(_) => {}
        Core::App(f, a) => {
            lu_freshen_all(f, tag, env);
            lu_freshen_all(a, tag, env);
        }
        Core::Lam(p, b) => {
            let old = p.clone();
            let new_p = format!("{old}{tag}");
            *p = new_p.clone();
            let prev = env.insert(old.clone(), new_p);
            lu_freshen_all(b, tag, env);
            match prev {
                Some(v) => {
                    env.insert(old, v);
                }
                None => {
                    env.remove(&old);
                }
            }
        }
        Core::Let(bs, body) => {
            let mut saved = Vec::with_capacity(bs.len());
            for (n, _) in bs.iter_mut() {
                let old = n.clone();
                let new_n = format!("{old}{tag}");
                *n = new_n.clone();
                let prev = env.insert(old.clone(), new_n);
                saved.push((old, prev));
            }
            for (_, r) in bs.iter_mut() {
                lu_freshen_all(r, tag, env);
            }
            lu_freshen_all(body, tag, env);
            for (old, prev) in saved.into_iter().rev() {
                match prev {
                    Some(v) => {
                        env.insert(old, v);
                    }
                    None => {
                        env.remove(&old);
                    }
                }
            }
        }
        Core::Case(s, cb, alts) => {
            lu_freshen_all(s, tag, env);
            let old_cb = cb.clone();
            let new_cb = format!("{old_cb}{tag}");
            *cb = new_cb.clone();
            let prev_cb = env.insert(old_cb.clone(), new_cb);
            for a in alts.iter_mut() {
                match a {
                    Alt::Con(_, fs, b) => {
                        let mut saved = Vec::with_capacity(fs.len());
                        for f in fs.iter_mut() {
                            let old = f.clone();
                            let new_f = format!("{old}{tag}");
                            *f = new_f.clone();
                            let prev = env.insert(old.clone(), new_f);
                            saved.push((old, prev));
                        }
                        lu_freshen_all(b, tag, env);
                        for (old, prev) in saved.into_iter().rev() {
                            match prev {
                                Some(v) => {
                                    env.insert(old, v);
                                }
                                None => {
                                    env.remove(&old);
                                }
                            }
                        }
                    }
                    Alt::Lit(_, b) | Alt::Default(b) => lu_freshen_all(b, tag, env),
                }
            }
            match prev_cb {
                Some(v) => {
                    env.insert(old_cb, v);
                }
                None => {
                    env.remove(&old_cb);
                }
            }
        }
        Core::Con(_, args) | Core::Prim(_, args) => {
            for a in args {
                lu_freshen_all(a, tag, env);
            }
        }
    }
}

/// Simultaneous capture-free substitution of free variable occurrences according to `map`.
fn lu_subst_many(e: &mut Core, map: &HashMap<&str, &str>) {
    if map.is_empty() {
        return;
    }
    match e {
        Core::Var(v) => {
            if let Some(&rep) = map.get(v.as_str()) {
                *v = rep.to_string();
            }
        }
        Core::Lit(_) | Core::Fail(_) => {}
        Core::App(f, a) => {
            lu_subst_many(f, map);
            lu_subst_many(a, map);
        }
        Core::Lam(p, b) => {
            if map.contains_key(p.as_str()) {
                let mut sub = map.clone();
                sub.remove(p.as_str());
                lu_subst_many(b, &sub);
            } else {
                lu_subst_many(b, map);
            }
        }
        Core::Let(bs, body) => {
            let shadowed = bs.iter().any(|(n, _)| map.contains_key(n.as_str()));
            if shadowed {
                let mut sub = map.clone();
                for (n, _) in bs.iter() {
                    sub.remove(n.as_str());
                }
                for (_, r) in bs.iter_mut() {
                    lu_subst_many(r, &sub);
                }
                lu_subst_many(body, &sub);
            } else {
                for (_, r) in bs.iter_mut() {
                    lu_subst_many(r, map);
                }
                lu_subst_many(body, map);
            }
        }
        Core::Case(s, cb, alts) => {
            lu_subst_many(s, map);
            let sub_cb_opt;
            let base_map = if map.contains_key(cb.as_str()) {
                let mut sub = map.clone();
                sub.remove(cb.as_str());
                sub_cb_opt = sub;
                &sub_cb_opt
            } else {
                map
            };
            for a in alts.iter_mut() {
                match a {
                    Alt::Con(_, fs, b) => {
                        if fs.iter().any(|f| base_map.contains_key(f.as_str())) {
                            let mut sub = base_map.clone();
                            for f in fs.iter() {
                                sub.remove(f.as_str());
                            }
                            lu_subst_many(b, &sub);
                        } else {
                            lu_subst_many(b, base_map);
                        }
                    }
                    Alt::Lit(_, b) | Alt::Default(b) => lu_subst_many(b, base_map),
                }
            }
        }
        Core::Con(_, args) | Core::Prim(_, args) => {
            for a in args {
                lu_subst_many(a, map);
            }
        }
    }
}

/// Removes any entry from `dom_map` whose scrutinee variable or unpacked field is shadowed by `names`.
fn lu_shadow_dom_map<'a>(
    dom_map: &HashMap<&'a str, (&'a str, &'a [String])>,
    names: &[&str],
) -> Option<HashMap<&'a str, (&'a str, &'a [String])>> {
    let any_hit = dom_map.iter().any(|(&k, &(_, fields))| {
        names
            .iter()
            .any(|&n| n == k || fields.iter().any(|fld| fld.as_str() == n))
    });
    if !any_hit {
        return None;
    }
    let mut sub = dom_map.clone();
    sub.retain(|&k, &mut (_, fields)| {
        !names
            .iter()
            .any(|&n| n == k || fields.iter().any(|fld| fld.as_str() == n))
    });
    Some(sub)
}

/// Collects all free variables of `e` (excluding binders in `bound`) into `out`.
fn lu_collect_free_vars(e: &Core, bound: &mut HashSet<String>, out: &mut HashSet<String>) {
    match e {
        Core::Var(v) => {
            if !bound.contains(v.as_str()) {
                out.insert(v.clone());
            }
        }
        Core::Lit(_) | Core::Fail(_) => {}
        Core::App(f, a) => {
            lu_collect_free_vars(f, bound, out);
            lu_collect_free_vars(a, bound, out);
        }
        Core::Lam(p, b) => {
            let added = bound.insert(p.clone());
            lu_collect_free_vars(b, bound, out);
            if added {
                bound.remove(p.as_str());
            }
        }
        Core::Let(bs, body) => {
            let mut added = Vec::with_capacity(bs.len());
            for (n, _) in bs {
                if bound.insert(n.clone()) {
                    added.push(n.clone());
                }
            }
            for (_, r) in bs {
                lu_collect_free_vars(r, bound, out);
            }
            lu_collect_free_vars(body, bound, out);
            for n in added {
                bound.remove(n.as_str());
            }
        }
        Core::Case(s, cb, alts) => {
            lu_collect_free_vars(s, bound, out);
            let added_cb = bound.insert(cb.clone());
            for a in alts {
                match a {
                    Alt::Con(_, fs, b) => {
                        let mut added = Vec::with_capacity(fs.len());
                        for fld in fs {
                            if bound.insert(fld.clone()) {
                                added.push(fld.clone());
                            }
                        }
                        lu_collect_free_vars(b, bound, out);
                        for fld in added {
                            bound.remove(fld.as_str());
                        }
                    }
                    Alt::Lit(_, b) | Alt::Default(b) => lu_collect_free_vars(b, bound, out),
                }
            }
            if added_cb {
                bound.remove(cb.as_str());
            }
        }
        Core::Con(_, args) | Core::Prim(_, args) => {
            for a in args {
                lu_collect_free_vars(a, bound, out);
            }
        }
    }
}

/// Rewrites every `case v of { ... Con pat_vars -> body ... }` where `v -> (Con, fields)` is known.
fn lu_elim_dom_cases(e: &mut Core, dom_map: &HashMap<&str, (&str, &[String])>) {
    if dom_map.is_empty() {
        return;
    }
    match e {
        Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
        Core::App(f, a) => {
            lu_elim_dom_cases(f, dom_map);
            lu_elim_dom_cases(a, dom_map);
        }
        Core::Lam(p, b) => {
            if let Some(sub) = lu_shadow_dom_map(dom_map, &[p.as_str()]) {
                lu_elim_dom_cases(b, &sub);
            } else {
                lu_elim_dom_cases(b, dom_map);
            }
        }
        Core::Let(bs, body) => {
            let names: Vec<&str> = bs.iter().map(|(n, _)| n.as_str()).collect();
            if let Some(sub) = lu_shadow_dom_map(dom_map, &names) {
                for (_, r) in bs {
                    lu_elim_dom_cases(r, &sub);
                }
                lu_elim_dom_cases(body, &sub);
            } else {
                for (_, r) in bs {
                    lu_elim_dom_cases(r, dom_map);
                }
                lu_elim_dom_cases(body, dom_map);
            }
        }
        Core::Case(s, cb, alts) => {
            if let Core::Var(v) = &**s {
                if let Some(&(con, fields)) = dom_map.get(v.as_str()) {
                    let match_idx = alts
                        .iter()
                        .position(|a| matches!(a, Alt::Con(k, vs, _) if k == con && vs.len() == fields.len()))
                        .or_else(|| alts.iter().position(|a| matches!(a, Alt::Default(_))));
                    if let Some(idx) = match_idx {
                        let v_owned = v.clone();
                        let cb_owned = cb.clone();
                        let picked = alts.swap_remove(idx);
                        let mut body = match picked {
                            Alt::Con(_, pat_vars, mut b) => {
                                let mut smap: HashMap<&str, &str> = HashMap::default();
                                smap.insert(cb_owned.as_str(), v_owned.as_str());
                                for (pv, fv) in pat_vars.iter().zip(fields.iter()) {
                                    smap.insert(pv.as_str(), fv.as_str());
                                }
                                lu_subst_many(&mut b, &smap);
                                b
                            }
                            Alt::Default(mut b) => {
                                let mut smap: HashMap<&str, &str> = HashMap::default();
                                smap.insert(cb_owned.as_str(), v_owned.as_str());
                                lu_subst_many(&mut b, &smap);
                                b
                            }
                            Alt::Lit(..) => unreachable!(),
                        };
                        lu_elim_dom_cases(&mut body, dom_map);
                        *e = body;
                        return;
                    }
                }
            }
            lu_elim_dom_cases(s, dom_map);
            let sub_cb = lu_shadow_dom_map(dom_map, &[cb.as_str()]);
            let base_map = sub_cb.as_ref().unwrap_or(dom_map);
            for a in alts {
                match a {
                    Alt::Con(_, fs, b) => {
                        let fnames: Vec<&str> = fs.iter().map(|x| x.as_str()).collect();
                        if let Some(sub) = lu_shadow_dom_map(base_map, &fnames) {
                            lu_elim_dom_cases(b, &sub);
                        } else {
                            lu_elim_dom_cases(b, base_map);
                        }
                    }
                    Alt::Lit(_, b) | Alt::Default(b) => lu_elim_dom_cases(b, base_map),
                }
            }
        }
        Core::Con(_, args) | Core::Prim(_, args) => {
            for a in args {
                lu_elim_dom_cases(a, dom_map);
            }
        }
    }
}

struct DomStep {
    step_idx: usize,
    depth: usize,
    cb: String,
    fields: Vec<String>,
    /// Present when the scrutinee is a free loop-invariant `Core::Var(v)` matching `Alt::Con(con, ..)`.
    var_con: Option<(String, String)>,
}

fn try_specialize_loop_binding(
    f: &str,
    rhs: &mut Core,
    pure_globals: &HashMap<String, usize>,
    env_locals: &HashSet<String>,
    next_id: &mut u64,
    id_limit: u64,
) -> bool {
    if *next_id >= id_limit {
        return false;
    }
    let mut params = Vec::new();
    let mut inner: &Core = rhs;
    while let Core::Lam(p, b) = inner {
        params.push(p.clone());
        inner = b;
    }
    if params.is_empty() || params.iter().any(|p| p == f) {
        return false;
    }
    let total_uses = lu_count_free_var(inner, f);
    if total_uses == 0 || lu_hot_size(inner, 251) > 250 {
        return false;
    }
    // Walk down the unique dominating spine that contains all recursive occurrences of `f`.
    let mut bound_in_loop: HashSet<String> = HashSet::default();
    let mut loop_variant: HashSet<String> = HashSet::default();
    bound_in_loop.insert(f.to_string());
    loop_variant.insert(f.to_string());
    for p in &params {
        bound_in_loop.insert(p.clone());
        loop_variant.insert(p.clone());
    }
    let mut spine_locals = env_locals.clone();
    let mut path: Vec<LuPathStep> = Vec::new();
    let mut dom_steps: Vec<DomStep> = Vec::new();
    // Binders introduced at each path step (to verify no field or free var is shadowed before insertion).
    let mut step_binders: Vec<Vec<String>> = Vec::new();
    let mut cur = inner;
    loop {
        match cur {
            Core::Case(scrut, cb, alts) => {
                if lu_count_free_var(scrut, f) > 0 || cb == f {
                    break;
                }
                let mut unique_alt = None;
                for (i, a) in alts.iter().enumerate() {
                    let (shadowed, abody) = match a {
                        Alt::Con(_, fs, b) => (fs.iter().any(|x| x == f), b),
                        Alt::Lit(_, b) | Alt::Default(b) => (false, b),
                    };
                    if !shadowed && lu_count_free_var(abody, f) == total_uses {
                        unique_alt = Some(i);
                        break;
                    }
                }
                let Some(alt_idx) = unique_alt else { break };
                let step_idx = path.len();
                path.push(LuPathStep::CaseAlt(alt_idx));
                let mut introduced = vec![cb.clone()];
                let mut sfvs = HashSet::default();
                lu_collect_free_vars(scrut, &mut HashSet::default(), &mut sfvs);
                let is_inv = sfvs.iter().all(|v| !loop_variant.contains(v.as_str()));
                match &alts[alt_idx] {
                    Alt::Con(con, fields, abody) => {
                        let has_dup_fields = (0..fields.len())
                            .any(|i| fields[i + 1..].iter().any(|y| y == &fields[i]));
                        let fields_ok =
                            fields.len() <= 8 && !has_dup_fields && !fields.iter().any(|fld| fld == cb);
                        let mut recorded = false;
                        if let Core::Var(v) = &**scrut {
                            if !bound_in_loop.contains(v.as_str())
                                && !fields.is_empty()
                                && fields_ok
                                && cb != v
                                && !fields.iter().any(|fld| fld == v)
                                && !dom_steps
                                    .iter()
                                    .any(|d| d.var_con.as_ref().is_some_and(|(dv, _)| dv == v))
                            {
                                dom_steps.push(DomStep {
                                    step_idx,
                                    depth: path.len(),
                                    cb: cb.clone(),
                                    fields: fields.clone(),
                                    var_con: Some((v.clone(), con.clone())),
                                });
                                recorded = true;
                            } else if is_inv
                                && !fields.is_empty()
                                && fields_ok
                                && cb != v
                                && !fields.iter().any(|fld| fld == v)
                            {
                                dom_steps.push(DomStep {
                                    step_idx,
                                    depth: path.len(),
                                    cb: cb.clone(),
                                    fields: fields.clone(),
                                    var_con: None,
                                });
                                recorded = true;
                            }
                        } else if is_inv
                            && fields_ok
                            && lu_expr_is_pure(scrut, pure_globals, &spine_locals)
                        {
                            dom_steps.push(DomStep {
                                step_idx,
                                depth: path.len(),
                                cb: cb.clone(),
                                fields: fields.clone(),
                                var_con: None,
                            });
                            recorded = true;
                        }
                        if !recorded {
                            loop_variant.insert(cb.clone());
                            for fld in fields {
                                loop_variant.insert(fld.clone());
                            }
                        }
                        bound_in_loop.insert(cb.clone());
                        spine_locals.insert(cb.clone());
                        for fld in fields {
                            bound_in_loop.insert(fld.clone());
                            spine_locals.insert(fld.clone());
                            introduced.push(fld.clone());
                        }
                        step_binders.push(introduced);
                        cur = abody;
                    }
                    Alt::Lit(_, abody) => {
                        if !matches!(&**scrut, Core::Var(_))
                            && is_inv
                            && lu_expr_is_pure(scrut, pure_globals, &spine_locals)
                        {
                            dom_steps.push(DomStep {
                                step_idx,
                                depth: path.len(),
                                cb: cb.clone(),
                                fields: Vec::new(),
                                var_con: None,
                            });
                        } else {
                            loop_variant.insert(cb.clone());
                        }
                        bound_in_loop.insert(cb.clone());
                        spine_locals.insert(cb.clone());
                        step_binders.push(introduced);
                        cur = abody;
                    }
                    Alt::Default(abody) => {
                        loop_variant.insert(cb.clone());
                        bound_in_loop.insert(cb.clone());
                        spine_locals.insert(cb.clone());
                        step_binders.push(introduced);
                        cur = abody;
                    }
                }
            }
            Core::Let(ibs, ibody) => {
                if ibs.iter().any(|(n, _)| n == f) || lu_count_free_var(ibody, f) != total_uses {
                    break;
                }
                path.push(LuPathStep::LetBody);
                let mut introduced = Vec::with_capacity(ibs.len());
                for (n, _) in ibs {
                    loop_variant.insert(n.clone());
                    bound_in_loop.insert(n.clone());
                    spine_locals.insert(n.clone());
                    introduced.push(n.clone());
                }
                step_binders.push(introduced);
                cur = ibody;
            }
            _ => break,
        }
    }
    if dom_steps.is_empty() {
        return false;
    }
    // Ensure inserting `fw_rhs` at `insert_depth` cannot capture any free variable of `rhs`
    // (excluding `f`, which is rewritten to `fw_name`) via binders in `step_binders[0..insert_depth]`.
    let mut rhs_fvs: HashSet<String> = HashSet::default();
    let mut init_bound: HashSet<String> = HashSet::default();
    init_bound.insert(f.to_string());
    lu_collect_free_vars(rhs, &mut init_bound, &mut rhs_fvs);
    let conflict_depth = step_binders
        .iter()
        .position(|bs| bs.iter().any(|b| rhs_fvs.contains(b)))
        .unwrap_or(step_binders.len());
    dom_steps.retain(|d| d.depth <= conflict_depth);
    if dom_steps.is_empty() {
        return false;
    }
    // Keep prefix of dominating steps bounded to at most 10 unpacked fields and 8 steps total.
    let mut field_budget = 0usize;
    let mut keep_len = 0usize;
    for d in &dom_steps {
        if keep_len >= 8 || field_budget + d.fields.len() > 10 {
            break;
        }
        field_budget += d.fields.len();
        keep_len += 1;
    }
    if keep_len == 0 {
        return false;
    }
    dom_steps.truncate(keep_len);
    let insert_depth = dom_steps.last().unwrap().depth;
    // Filter out any step whose referenced binders (`var`, `cb`, or `fields`) are shadowed before `insert_depth`.
    let mut valid_steps = Vec::with_capacity(dom_steps.len());
    for d in dom_steps {
        let mut shadowed = false;
        for introduced in &step_binders[d.depth..insert_depth] {
            if introduced.iter().any(|b| {
                b == &d.cb
                    || d.var_con.as_ref().is_some_and(|(v, _)| b == v)
                    || d.fields.iter().any(|fld| fld == b)
            }) {
                shadowed = true;
                break;
            }
        }
        if !shadowed {
            valid_steps.push(d);
        }
    }
    if valid_steps.is_empty() {
        return false;
    }
    let insert_depth = valid_steps.last().unwrap().depth;

    *next_id += 1;
    let id = *next_id;
    let tag = format!("~lu{id}");
    let fw_name = format!("{f}{tag}");
    let mut fw_rhs = rhs.clone();
    lu_freshen_all(&mut fw_rhs, &tag, &mut HashMap::default());

    // Eliminate every dominating invariant `Case` along `path[..insert_depth]` in `fw_rhs`.
    let elim_by_step: HashMap<usize, &DomStep> = valid_steps.iter().map(|d| (d.step_idx, d)).collect();
    {
        let mut fw_target: &mut Core = &mut fw_rhs;
        for _ in 0..params.len() {
            let Core::Lam(_, b) = fw_target else { unreachable!() };
            fw_target = b;
        }
        for (i, &step) in path[..insert_depth].iter().enumerate() {
            if let Some(&ds) = elim_by_step.get(&i) {
                let (LuPathStep::CaseAlt(idx), Core::Case(_, cb_fresh, alts)) = (step, &mut *fw_target) else {
                    unreachable!();
                };
                let cb_fresh = cb_fresh.clone();
                let picked = alts.swap_remove(idx);
                let cb_rep = ds.var_con.as_ref().map(|(v, _)| v.as_str()).unwrap_or(ds.cb.as_str());
                let body = match picked {
                    Alt::Con(_, pat_vars, mut b) => {
                        let mut smap: HashMap<&str, &str> = HashMap::default();
                        smap.insert(cb_fresh.as_str(), cb_rep);
                        for (pv, fv) in pat_vars.iter().zip(ds.fields.iter()) {
                            smap.insert(pv.as_str(), fv.as_str());
                        }
                        lu_subst_many(&mut b, &smap);
                        b
                    }
                    Alt::Lit(_, mut b) => {
                        let mut smap: HashMap<&str, &str> = HashMap::default();
                        smap.insert(cb_fresh.as_str(), cb_rep);
                        lu_subst_many(&mut b, &smap);
                        b
                    }
                    Alt::Default(_) => unreachable!(),
                };
                *fw_target = body;
            } else {
                fw_target = match (step, fw_target) {
                    (LuPathStep::CaseAlt(idx), Core::Case(_, _, alts)) => match &mut alts[idx] {
                        Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => b,
                    },
                    (LuPathStep::LetBody, Core::Let(_, body)) => body,
                    _ => unreachable!(),
                };
            }
        }
    }

    // Also eliminate any secondary `case v of Con fs -> ...` elsewhere in `fw_rhs` for free-var unpacks.
    let dom_map: HashMap<&str, (&str, &[String])> = valid_steps
        .iter()
        .filter_map(|d| {
            d.var_con
                .as_ref()
                .map(|(v, con)| (v.as_str(), (con.as_str(), d.fields.as_slice())))
        })
        .collect();
    if !dom_map.is_empty() {
        lu_elim_dom_cases(&mut fw_rhs, &dom_map);
    }
    let mut f_to_fw: HashMap<&str, &str> = HashMap::default();
    f_to_fw.insert(f, fw_name.as_str());
    lu_subst_many(&mut fw_rhs, &f_to_fw);

    // Navigate mutably to `insert_depth` inside `rhs`, replace `f -> fw_name`, and bind `fw_name`.
    let mut target: &mut Core = rhs;
    for _ in 0..params.len() {
        let Core::Lam(_, b) = target else { unreachable!() };
        target = b;
    }
    for &step in &path[..insert_depth] {
        target = match (step, target) {
            (LuPathStep::CaseAlt(idx), Core::Case(_, _, alts)) => match &mut alts[idx] {
                Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => b,
            },
            (LuPathStep::LetBody, Core::Let(_, body)) => body,
            _ => unreachable!(),
        };
    }
    lu_subst_many(target, &f_to_fw);
    let tail = std::mem::replace(target, Core::Fail(String::new()));
    *target = Core::Let(vec![(fw_name, fw_rhs)], Box::new(tail));
    true
}

fn specialize_loop_unpacks_expr(
    e: &mut Core,
    pure_globals: &HashMap<String, usize>,
    env_locals: &mut HashSet<String>,
    next_id: &mut u64,
    id_limit: u64,
    changed: &mut bool,
) {
    match e {
        Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
        Core::App(f, a) => {
            specialize_loop_unpacks_expr(f, pure_globals, env_locals, next_id, id_limit, changed);
            specialize_loop_unpacks_expr(a, pure_globals, env_locals, next_id, id_limit, changed);
        }
        Core::Lam(p, b) => {
            let added = env_locals.insert(p.clone());
            specialize_loop_unpacks_expr(b, pure_globals, env_locals, next_id, id_limit, changed);
            if added {
                env_locals.remove(p.as_str());
            }
        }
        Core::Let(bs, body) => {
            let mut added = Vec::with_capacity(bs.len());
            for (n, _) in bs.iter() {
                if env_locals.insert(n.clone()) {
                    added.push(n.clone());
                }
            }
            for (_, r) in bs.iter_mut() {
                specialize_loop_unpacks_expr(r, pure_globals, env_locals, next_id, id_limit, changed);
            }
            specialize_loop_unpacks_expr(body, pure_globals, env_locals, next_id, id_limit, changed);
            if bs.len() == 1 {
                let (f, rhs) = &mut bs[0];
                if try_specialize_loop_binding(f.as_str(), rhs, pure_globals, env_locals, next_id, id_limit) {
                    *changed = true;
                }
            }
            for n in added {
                env_locals.remove(n.as_str());
            }
        }
        Core::Case(s, cb, alts) => {
            specialize_loop_unpacks_expr(s, pure_globals, env_locals, next_id, id_limit, changed);
            let added_cb = env_locals.insert(cb.clone());
            for a in alts {
                match a {
                    Alt::Con(_, fs, b) => {
                        let mut added = Vec::with_capacity(fs.len());
                        for fld in fs.iter() {
                            if env_locals.insert(fld.clone()) {
                                added.push(fld.clone());
                            }
                        }
                        specialize_loop_unpacks_expr(b, pure_globals, env_locals, next_id, id_limit, changed);
                        for fld in added {
                            env_locals.remove(fld.as_str());
                        }
                    }
                    Alt::Lit(_, b) | Alt::Default(b) => {
                        specialize_loop_unpacks_expr(b, pure_globals, env_locals, next_id, id_limit, changed);
                    }
                }
            }
            if added_cb {
                env_locals.remove(cb.as_str());
            }
        }
        Core::Con(_, args) | Core::Prim(_, args) => {
            for a in args {
                specialize_loop_unpacks_expr(a, pure_globals, env_locals, next_id, id_limit, changed);
            }
        }
    }
}

#[derive(Clone, Debug, PartialEq)]
enum KcaLit {
    Int(i64),
    Char(char),
    Double(u64),
}

impl KcaLit {
    fn from_core(l: &Lit) -> Option<Self> {
        match l {
            Lit::Int(n) => Some(Self::Int(*n)),
            Lit::Char(c) => Some(Self::Char(*c)),
            Lit::Double(d) => Some(Self::Double(d.to_bits())),
            _ => None,
        }
    }

    fn to_core(&self) -> Core {
        match *self {
            Self::Int(n) => Core::Lit(Lit::Int(n)),
            Self::Char(c) => Core::Lit(Lit::Char(c)),
            Self::Double(bits) => Core::Lit(Lit::Double(f64::from_bits(bits))),
        }
    }
}

#[derive(Clone, Debug)]
enum KcaAtom {
    Var(String, u32),
    Lit(Lit),
}

impl KcaAtom {
    fn to_core(&self) -> Core {
        match self {
            Self::Var(v, _) => Core::Var(v.clone()),
            Self::Lit(l) => Core::Lit(l.clone()),
        }
    }
}

#[derive(Clone, Debug)]
enum KcaArg {
    KnownCon(String, Vec<KcaAtom>),
    Var(String, u32),
    Lit(Lit),
    Other,
}

#[derive(Clone, Debug)]
enum KcaParamPlan {
    Keep,
    Unpack(String, usize),
}

#[derive(Clone, Debug)]
enum KcaFlatAction {
    Keep(String),
    ConstLit(KcaLit),
    SameAs(usize), // index into `kept_params`
}

struct KcaPlan {
    orig_arity: usize,
    params: Vec<KcaParamPlan>,
    flat: Vec<KcaFlatAction>,
    kept_params: Vec<String>,
}

fn kca_is_dict_con(con: &str) -> bool {
    con.rsplit('.').next().is_some_and(|s| s.starts_with("D:"))
}

fn kca_is_atom(e: &Core) -> bool {
    matches!(e, Core::Var(_) | Core::Lit(_))
}

fn kca_collect_scrutinized_cons(e: &Core, params: &[String], out: &mut HashMap<String, HashSet<(String, usize)>>) {
    match e {
        Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
        Core::App(f, a) => {
            kca_collect_scrutinized_cons(f, params, out);
            kca_collect_scrutinized_cons(a, params, out);
        }
        Core::Lam(x, b) => {
            if !params.iter().any(|p| p == x) {
                kca_collect_scrutinized_cons(b, params, out);
            }
        }
        Core::Let(bs, body) => {
            let shadowed = bs.iter().any(|(x, _)| params.iter().any(|p| p == x));
            if !shadowed {
                for (_, r) in bs {
                    kca_collect_scrutinized_cons(r, params, out);
                }
                kca_collect_scrutinized_cons(body, params, out);
            }
        }
        Core::Case(s, binder, alts) => {
            kca_collect_scrutinized_cons(s, params, out);
            if let Core::Var(v) = &**s {
                if params.iter().any(|p| p == v) {
                    for alt in alts {
                        if let Alt::Con(con, xs, _) = alt {
                            if !kca_is_dict_con(con) && !xs.is_empty() && xs.len() <= 8 {
                                out.entry(v.clone()).or_default().insert((con.clone(), xs.len()));
                            }
                        }
                    }
                }
            }
            if !params.iter().any(|p| p == binder) {
                for alt in alts {
                    match alt {
                        Alt::Con(_, xs, b) => {
                            if !xs.iter().any(|x| params.iter().any(|p| p == x)) {
                                kca_collect_scrutinized_cons(b, params, out);
                            }
                        }
                        Alt::Lit(_, b) | Alt::Default(b) => kca_collect_scrutinized_cons(b, params, out),
                    }
                }
            }
        }
        Core::Con(_, args) | Core::Prim(_, args) => {
            for a in args {
                kca_collect_scrutinized_cons(a, params, out);
            }
        }
    }
}

fn kca_mentions_var(e: &Core, name: &str) -> bool {
    match e {
        Core::Var(v) => v == name,
        Core::Lit(_) | Core::Fail(_) => false,
        Core::App(f, a) => kca_mentions_var(f, name) || kca_mentions_var(a, name),
        Core::Lam(x, b) => x != name && kca_mentions_var(b, name),
        Core::Let(bs, body) => {
            if bs.iter().any(|(x, _)| x == name) {
                return false;
            }
            bs.iter().any(|(_, r)| kca_mentions_var(r, name)) || kca_mentions_var(body, name)
        }
        Core::Case(s, binder, alts) => {
            kca_mentions_var(s, name)
                || (binder != name
                    && alts.iter().any(|alt| match alt {
                        Alt::Con(_, xs, b) => !xs.iter().any(|x| x == name) && kca_mentions_var(b, name),
                        Alt::Lit(_, b) | Alt::Default(b) => kca_mentions_var(b, name),
                    }))
        }
        Core::Con(_, args) | Core::Prim(_, args) => args.iter().any(|a| kca_mentions_var(a, name)),
    }
}

struct KcaEnv {
    scope_ver: HashMap<String, u32>,
    con_env: HashMap<String, (u32, String, Vec<KcaAtom>)>,
}

impl KcaEnv {
    fn new(binds: &[TopBind]) -> Self {
        let mut env = Self {
            scope_ver: HashMap::default(),
            con_env: HashMap::default(),
        };
        for b in binds {
            if b.name.contains(".$rule%") {
                continue;
            }
            if let Core::Con(con, fields) = &b.body {
                if !kca_is_dict_con(con)
                    && !fields.is_empty()
                    && fields.len() <= 8
                    && fields.iter().all(kca_is_atom)
                    && !fields.iter().any(|f| matches!(f, Core::Var(v) if v == &b.name))
                {
                    let atoms = fields
                        .iter()
                        .map(|f| match f {
                            Core::Var(v) => KcaAtom::Var(v.clone(), 0),
                            Core::Lit(l) => KcaAtom::Lit(l.clone()),
                            _ => unreachable!(),
                        })
                        .collect();
                    env.con_env.insert(b.name.clone(), (0, con.clone(), atoms));
                }
            }
        }
        env
    }

    fn ver(&self, name: &str) -> u32 {
        self.scope_ver.get(name).copied().unwrap_or(0)
    }

    fn push_binder(&mut self, name: &str) -> (u32, Option<(u32, String, Vec<KcaAtom>)>) {
        let old_ver = self.ver(name);
        self.scope_ver.insert(name.to_string(), old_ver + 1);
        let old_con = self.con_env.remove(name);
        (old_ver, old_con)
    }

    fn pop_binder(&mut self, name: &str, saved: (u32, Option<(u32, String, Vec<KcaAtom>)>)) {
        let (old_ver, old_con) = saved;
        if old_ver == 0 {
            self.scope_ver.remove(name);
        } else {
            self.scope_ver.insert(name.to_string(), old_ver);
        }
        if let Some(c) = old_con {
            self.con_env.insert(name.to_string(), c);
        } else {
            self.con_env.remove(name);
        }
    }

    fn resolve_arg(&self, a: &Core) -> KcaArg {
        match a {
            Core::Con(con, fields)
                if !kca_is_dict_con(con)
                    && !fields.is_empty()
                    && fields.len() <= 8
                    && fields.iter().all(kca_is_atom) =>
            {
                let atoms = fields
                    .iter()
                    .map(|f| match f {
                        Core::Var(v) => KcaAtom::Var(v.clone(), self.ver(v)),
                        Core::Lit(l) => KcaAtom::Lit(l.clone()),
                        _ => unreachable!(),
                    })
                    .collect();
                KcaArg::KnownCon(con.clone(), atoms)
            }
            Core::Var(v) => {
                let v_ver = self.ver(v);
                if let Some((b_ver, con, atoms)) = self.con_env.get(v) {
                    if *b_ver == v_ver
                        && atoms.iter().all(|at| match at {
                            KcaAtom::Var(fv, fv_ver) => self.ver(fv) == *fv_ver,
                            KcaAtom::Lit(_) => true,
                        })
                    {
                        return KcaArg::KnownCon(con.clone(), atoms.clone());
                    }
                }
                KcaArg::Var(v.clone(), v_ver)
            }
            Core::Lit(l) => KcaArg::Lit(l.clone()),
            _ => KcaArg::Other,
        }
    }

    fn bind_let_cons(&mut self, bs: &[(String, Core)]) {
        for (x, r) in bs {
            if let Core::Con(con, fields) = r {
                if !kca_is_dict_con(con)
                    && !fields.is_empty()
                    && fields.len() <= 8
                    && fields.iter().all(kca_is_atom)
                    && !fields
                        .iter()
                        .any(|f| matches!(f, Core::Var(w) if bs.iter().any(|(bx, _)| bx == w)))
                {
                    let atoms = fields
                        .iter()
                        .map(|f| match f {
                            Core::Var(v) => KcaAtom::Var(v.clone(), self.ver(v)),
                            Core::Lit(l) => KcaAtom::Lit(l.clone()),
                            _ => unreachable!(),
                        })
                        .collect();
                    let x_ver = self.ver(x);
                    self.con_env.insert(x.clone(), (x_ver, con.clone(), atoms));
                }
            }
        }
    }
}

struct KcaCand {
    bind_idx: usize,
    params: Vec<String>,
    scrutinized: HashMap<String, HashSet<(String, usize)>>,
    calls: Vec<(usize, Vec<KcaArg>)>,
    escaped: bool,
}

struct KcaScanEnv<'a> {
    top_cons: &'a HashMap<&'a str, (&'a str, Vec<KcaAtom>)>,
    scope_ver: HashMap<&'a str, u32>,
    local_cons: HashMap<&'a str, (u32, &'a str, Vec<KcaAtom>)>,
}

impl<'a> KcaScanEnv<'a> {
    fn new(top_cons: &'a HashMap<&'a str, (&'a str, Vec<KcaAtom>)>) -> Self {
        Self {
            top_cons,
            scope_ver: HashMap::default(),
            local_cons: HashMap::default(),
        }
    }

    fn ver(&self, name: &str) -> u32 {
        self.scope_ver.get(name).copied().unwrap_or(0)
    }

    fn push_binder(&mut self, name: &'a str) -> (u32, Option<(u32, &'a str, Vec<KcaAtom>)>) {
        let old_ver = self.ver(name);
        self.scope_ver.insert(name, old_ver + 1);
        let old_con = self.local_cons.remove(name);
        (old_ver, old_con)
    }

    fn pop_binder(&mut self, name: &'a str, saved: (u32, Option<(u32, &'a str, Vec<KcaAtom>)>)) {
        let (old_ver, old_con) = saved;
        if old_ver == 0 {
            self.scope_ver.remove(name);
        } else {
            self.scope_ver.insert(name, old_ver);
        }
        if let Some(c) = old_con {
            self.local_cons.insert(name, c);
        } else {
            self.local_cons.remove(name);
        }
    }

    fn resolve_arg(&self, a: &Core) -> KcaArg {
        match a {
            Core::Con(con, fields)
                if !kca_is_dict_con(con)
                    && !fields.is_empty()
                    && fields.len() <= 8
                    && fields.iter().all(kca_is_atom) =>
            {
                let atoms = fields
                    .iter()
                    .map(|f| match f {
                        Core::Var(v) => KcaAtom::Var(v.clone(), self.ver(v)),
                        Core::Lit(l) => KcaAtom::Lit(l.clone()),
                        _ => unreachable!(),
                    })
                    .collect();
                KcaArg::KnownCon(con.clone(), atoms)
            }
            Core::Var(v) => {
                let v_ver = self.ver(v);
                if v_ver == 0 {
                    if let Some((con, atoms)) = self.top_cons.get(v.as_str()) {
                        if atoms.iter().all(|at| match at {
                            KcaAtom::Var(fv, fv_ver) => self.ver(fv) == *fv_ver,
                            KcaAtom::Lit(_) => true,
                        }) {
                            return KcaArg::KnownCon((*con).to_string(), atoms.clone());
                        }
                    }
                } else if let Some((b_ver, con, atoms)) = self.local_cons.get(v.as_str()) {
                    if *b_ver == v_ver
                        && atoms.iter().all(|at| match at {
                            KcaAtom::Var(fv, fv_ver) => self.ver(fv) == *fv_ver,
                            KcaAtom::Lit(_) => true,
                        })
                    {
                        return KcaArg::KnownCon((*con).to_string(), atoms.clone());
                    }
                }
                KcaArg::Var(v.clone(), v_ver)
            }
            Core::Lit(l) => KcaArg::Lit(l.clone()),
            _ => KcaArg::Other,
        }
    }

    fn bind_let_cons(&mut self, bs: &'a [(String, Core)]) {
        for (x, r) in bs {
            if let Core::Con(con, fields) = r {
                if !kca_is_dict_con(con)
                    && !fields.is_empty()
                    && fields.len() <= 8
                    && fields.iter().all(kca_is_atom)
                    && !fields
                        .iter()
                        .any(|f| matches!(f, Core::Var(w) if bs.iter().any(|(bx, _)| bx == w)))
                {
                    let atoms = fields
                        .iter()
                        .map(|f| match f {
                            Core::Var(v) => KcaAtom::Var(v.clone(), self.ver(v)),
                            Core::Lit(l) => KcaAtom::Lit(l.clone()),
                            _ => unreachable!(),
                        })
                        .collect();
                    let x_ver = self.ver(x);
                    self.local_cons.insert(x.as_str(), (x_ver, con.as_str(), atoms));
                }
            }
        }
    }
}

struct KcaScanChunk {
    escaped: HashSet<usize>,
    calls: Vec<(usize, usize, Vec<KcaArg>)>,
}

fn kca_scan_expr<'a>(
    e: &'a Core,
    cur_bind: usize,
    env: &mut KcaScanEnv<'a>,
    cand_info: &HashMap<&'a str, (usize, usize)>,
    out: &mut KcaScanChunk,
) {
    match e {
        Core::Var(v) => {
            if env.ver(v) == 0 {
                if let Some(&(cid, _)) = cand_info.get(v.as_str()) {
                    out.escaped.insert(cid);
                }
            }
        }
        Core::Lit(_) | Core::Fail(_) => {}
        Core::App(..) => {
            let mut args: Vec<&'a Core> = Vec::new();
            let mut head = e;
            while let Core::App(f, a) = head {
                args.push(a);
                head = f;
            }
            args.reverse();
            for a in &args {
                kca_scan_expr(a, cur_bind, env, cand_info, out);
            }
            if let Core::Var(v) = head {
                if env.ver(v) == 0 {
                    if let Some(&(cid, arity)) = cand_info.get(v.as_str()) {
                        if args.len() < arity {
                            out.escaped.insert(cid);
                        } else if !out.escaped.contains(&cid) {
                            let resolved = args[..arity]
                                .iter()
                                .map(|a| env.resolve_arg(a))
                                .collect();
                            out.calls.push((cid, cur_bind, resolved));
                        }
                        return;
                    }
                }
            }
            kca_scan_expr(head, cur_bind, env, cand_info, out);
        }
        Core::Lam(x, b) => {
            let saved = env.push_binder(x.as_str());
            kca_scan_expr(b, cur_bind, env, cand_info, out);
            env.pop_binder(x.as_str(), saved);
        }
        Core::Let(bs, body) => {
            let saved: Vec<_> = bs.iter().map(|(x, _)| (x.as_str(), env.push_binder(x.as_str()))).collect();
            for (_, r) in bs {
                kca_scan_expr(r, cur_bind, env, cand_info, out);
            }
            env.bind_let_cons(bs);
            kca_scan_expr(body, cur_bind, env, cand_info, out);
            for (x, s) in saved.into_iter().rev() {
                env.pop_binder(x, s);
            }
        }
        Core::Case(s, binder, alts) => {
            kca_scan_expr(s, cur_bind, env, cand_info, out);
            let saved_b = env.push_binder(binder.as_str());
            for alt in alts {
                match alt {
                    Alt::Con(_, xs, b) => {
                        let saved_xs: Vec<_> = xs.iter().map(|x| (x.as_str(), env.push_binder(x.as_str()))).collect();
                        kca_scan_expr(b, cur_bind, env, cand_info, out);
                        for (x, sv) in saved_xs.into_iter().rev() {
                            env.pop_binder(x, sv);
                        }
                    }
                    Alt::Lit(_, b) | Alt::Default(b) => kca_scan_expr(b, cur_bind, env, cand_info, out),
                }
            }
            env.pop_binder(binder.as_str(), saved_b);
        }
        Core::Con(_, args) | Core::Prim(_, args) => {
            for a in args {
                kca_scan_expr(a, cur_bind, env, cand_info, out);
            }
        }
    }
}

fn kca_rewrite_calls_expr(
    e: &mut Core,
    env: &mut KcaEnv,
    plans: &HashMap<String, KcaPlan>,
    rewrote: &mut bool,
) {
    match e {
        Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
        Core::App(..) => {
            let mut is_target = false;
            {
                let mut head: &Core = e;
                while let Core::App(f, _) = head {
                    head = f;
                }
                if let Core::Var(v) = head {
                    if env.ver(v) == 0 && plans.contains_key(v) {
                        is_target = true;
                    }
                }
            }
            if is_target {
                let mut args: Vec<Core> = Vec::new();
                let mut cur = std::mem::replace(e, Core::Fail(String::new()));
                while let Core::App(f, a) = cur {
                    args.push(*a);
                    cur = *f;
                }
                args.reverse();
                for a in &mut args {
                    kca_rewrite_calls_expr(a, env, plans, rewrote);
                }
                let Core::Var(fname) = cur else { unreachable!() };
                let plan = &plans[&fname];
                debug_assert!(args.len() >= plan.orig_arity);
                let mut flat_args: Vec<Core> = Vec::with_capacity(plan.flat.len());
                for (a, pp) in args[..plan.orig_arity].iter().zip(&plan.params) {
                    match pp {
                        KcaParamPlan::Keep => flat_args.push(a.clone()),
                        KcaParamPlan::Unpack(con, arity) => match env.resolve_arg(a) {
                            KcaArg::KnownCon(c, atoms) if c == *con && atoms.len() == *arity => {
                                for at in atoms {
                                    flat_args.push(at.to_core());
                                }
                            }
                            other => panic!("internal: unpack_known_con_args expected {con}/{arity}, got {other:?}"),
                        },
                    }
                }
                let mut rebuilt = Core::Var(fname);
                for (fa, act) in flat_args.into_iter().zip(&plan.flat) {
                    if matches!(act, KcaFlatAction::Keep(_)) {
                        rebuilt = Core::App(Box::new(rebuilt), Box::new(fa));
                    }
                }
                for extra in args.into_iter().skip(plan.orig_arity) {
                    rebuilt = Core::App(Box::new(rebuilt), Box::new(extra));
                }
                *e = rebuilt;
                *rewrote = true;
                return;
            }
            let Core::App(f, a) = e else { unreachable!() };
            kca_rewrite_calls_expr(f, env, plans, rewrote);
            kca_rewrite_calls_expr(a, env, plans, rewrote);
        }
        Core::Lam(x, b) => {
            let saved = env.push_binder(x);
            kca_rewrite_calls_expr(b, env, plans, rewrote);
            env.pop_binder(x, saved);
        }
        Core::Let(bs, body) => {
            let saved: Vec<_> = bs.iter().map(|(x, _)| (x.clone(), env.push_binder(x))).collect();
            for (_, r) in bs.iter_mut() {
                kca_rewrite_calls_expr(r, env, plans, rewrote);
            }
            env.bind_let_cons(bs);
            kca_rewrite_calls_expr(body, env, plans, rewrote);
            for (x, s) in saved.into_iter().rev() {
                env.pop_binder(&x, s);
            }
        }
        Core::Case(s, binder, alts) => {
            kca_rewrite_calls_expr(s, env, plans, rewrote);
            let saved_b = env.push_binder(binder);
            for alt in alts {
                match alt {
                    Alt::Con(_, xs, b) => {
                        let saved_xs: Vec<_> = xs.iter().map(|x| (x.clone(), env.push_binder(x))).collect();
                        kca_rewrite_calls_expr(b, env, plans, rewrote);
                        for (x, sv) in saved_xs.into_iter().rev() {
                            env.pop_binder(&x, sv);
                        }
                    }
                    Alt::Lit(_, b) | Alt::Default(b) => kca_rewrite_calls_expr(b, env, plans, rewrote),
                }
            }
            env.pop_binder(binder, saved_b);
        }
        Core::Con(_, args) | Core::Prim(_, args) => {
            for a in args {
                kca_rewrite_calls_expr(a, env, plans, rewrote);
            }
        }
    }
}

/// Whole-program known-constructor argument unpacking (worker-wrapper).
///
/// When a non-escaping, non-recursive top-level function `f` scrutinizes parameter `p_i` as a
/// constructor `C` and EVERY call site of `f` passes a known `C` constructor whose fields are
/// atoms in scope (e.g. `Main.fftInPlace` receiving `STUArray 0# hi n mba` from `Main.runFFT`),
/// replace `p_i` with its field arguments and bind `let p_i = C ...` at the top of `f`'s body.
/// Identical literal fields (such as `lo = 0#`) and unpacked fields identical to an earlier
/// parameter at every call site (such as `re_n == n`, `im_hi == re_hi`) are folded directly,
/// eliminating redundant parameters, constructor unpacking, and duplicate bounds checks across
/// all inner loops.
pub(crate) fn unpack_known_con_args(binds: &mut [TopBind], own_start: usize) -> HashSet<String> {
    const MAX_NEW_PARAMS: usize = 20;
    const KCA_ID_BUDGET: u64 = 1 << 16;
    let mut cands: Vec<(String, KcaCand)> = Vec::new();
    for (idx, b) in binds.iter().enumerate().skip(own_start) {
        if b.name.contains(".$rule%")
            || b.name == "GHC.Magic.noinline"
            || super::simplify::is_external_entry(&b.name)
        {
            continue;
        }
        let mut params = Vec::new();
        let mut cur = &b.body;
        while let Core::Lam(p, inner) = cur {
            params.push(p.clone());
            cur = inner;
        }
        if params.is_empty() || kca_mentions_var(cur, &b.name) {
            continue;
        }
        let mut distinct = HashSet::default();
        if !params.iter().all(|p| distinct.insert(p.as_str())) {
            continue;
        }
        let mut scrutinized = HashMap::default();
        kca_collect_scrutinized_cons(cur, &params, &mut scrutinized);
        if scrutinized.is_empty() {
            continue;
        }
        cands.push((
            b.name.clone(),
            KcaCand {
                bind_idx: idx,
                params,
                scrutinized,
                calls: Vec::new(),
                escaped: false,
            },
        ));
    }
    if cands.is_empty() {
        return HashSet::default();
    }

    {
        let mut top_cons: HashMap<&str, (&str, Vec<KcaAtom>)> = HashMap::default();
        for b in binds.iter() {
            if b.name.contains(".$rule%") {
                continue;
            }
            if let Core::Con(con, fields) = &b.body {
                if !kca_is_dict_con(con)
                    && !fields.is_empty()
                    && fields.len() <= 8
                    && fields.iter().all(kca_is_atom)
                    && !fields.iter().any(|f| matches!(f, Core::Var(v) if v == &b.name))
                {
                    let atoms = fields
                        .iter()
                        .map(|f| match f {
                            Core::Var(v) => KcaAtom::Var(v.clone(), 0),
                            Core::Lit(l) => KcaAtom::Lit(l.clone()),
                            _ => unreachable!(),
                        })
                        .collect();
                    top_cons.insert(b.name.as_str(), (con.as_str(), atoms));
                }
            }
        }
        let cand_info: HashMap<&str, (usize, usize)> = cands
            .iter()
            .enumerate()
            .map(|(cid, (name, cand))| (name.as_str(), (cid, cand.params.len())))
            .collect();
        let chunks = crate::pool::par_map_chunks(binds, 32, 64, |chunk_start, chunk| {
            let mut env = KcaScanEnv::new(&top_cons);
            let mut out = KcaScanChunk {
                escaped: HashSet::default(),
                calls: Vec::new(),
            };
            for (offset, b) in chunk.iter().enumerate() {
                if b.name.contains(".$rule%") {
                    continue;
                }
                kca_scan_expr(&b.body, chunk_start + offset, &mut env, &cand_info, &mut out);
            }
            out
        });
        for chunk in chunks {
            for cid in chunk.escaped {
                cands[cid].1.escaped = true;
            }
            for (cid, caller_idx, args) in chunk.calls {
                if !cands[cid].1.escaped {
                    cands[cid].1.calls.push((caller_idx, args));
                }
            }
        }
    }

    let mut next_id = super::simplify::reserve_fresh_range(KCA_ID_BUDGET);
    let id_limit = next_id.saturating_add(KCA_ID_BUDGET);
    let mut plans: HashMap<String, KcaPlan> = HashMap::default();
    let mut plan_bind_indices: Vec<(String, usize)> = Vec::new();
    let mut caller_bind_indices: HashSet<usize> = HashSet::default();

    for (fname, cand) in &cands {
        if cand.escaped || cand.calls.is_empty() {
            continue;
        }
        let mut param_plans = Vec::with_capacity(cand.params.len());
        let mut any_unpack = false;
        for (pi, pname) in cand.params.iter().enumerate() {
            let mut chosen: Option<(String, usize)> = None;
            if let Some(cons) = cand.scrutinized.get(pname) {
                if let KcaArg::KnownCon(c0, fs0) = &cand.calls[0].1[pi] {
                    if cons.contains(&(c0.clone(), fs0.len()))
                        && cand.calls.iter().all(|(_, args)| {
                            matches!(&args[pi], KcaArg::KnownCon(c, fs) if c == c0 && fs.len() == fs0.len())
                        })
                    {
                        chosen = Some((c0.clone(), fs0.len()));
                    }
                }
            }
            if let Some((con, arity)) = chosen {
                any_unpack = true;
                param_plans.push(KcaParamPlan::Unpack(con, arity));
            } else {
                param_plans.push(KcaParamPlan::Keep);
            }
        }
        if !any_unpack {
            continue;
        }

        // Flatten every call site's arguments according to `param_plans`.
        let mut is_unpacked_flat: Vec<bool> = Vec::new();
        let mut orig_name_flat: Vec<Option<String>> = Vec::new();
        for (pi, pp) in param_plans.iter().enumerate() {
            match pp {
                KcaParamPlan::Keep => {
                    is_unpacked_flat.push(false);
                    orig_name_flat.push(Some(cand.params[pi].clone()));
                }
                KcaParamPlan::Unpack(_, arity) => {
                    for _ in 0..*arity {
                        is_unpacked_flat.push(true);
                        orig_name_flat.push(None);
                    }
                }
            }
        }
        let flat_len = is_unpacked_flat.len();
        let mut flat_calls: Vec<Vec<KcaArg>> = Vec::with_capacity(cand.calls.len());
        for (_, args) in &cand.calls {
            let mut row = Vec::with_capacity(flat_len);
            for (a, pp) in args.iter().zip(&param_plans) {
                match pp {
                    KcaParamPlan::Keep => row.push(a.clone()),
                    KcaParamPlan::Unpack(_, _) => {
                        let KcaArg::KnownCon(_, atoms) = a else { unreachable!() };
                        for at in atoms {
                            match at {
                                KcaAtom::Var(v, ver) => row.push(KcaArg::Var(v.clone(), *ver)),
                                KcaAtom::Lit(l) => row.push(KcaArg::Lit(l.clone())),
                            }
                        }
                    }
                }
            }
            flat_calls.push(row);
        }

        let mut flat_actions: Vec<KcaFlatAction> = Vec::with_capacity(flat_len);
        let mut kept_params: Vec<String> = Vec::new();
        let mut kept_flat_indices: Vec<usize> = Vec::new();
        let mut cand_next_id = next_id;
        let mut budget_exhausted = false;

        for fi in 0..flat_len {
            if !is_unpacked_flat[fi] {
                let pname = orig_name_flat[fi].clone().unwrap();
                kept_params.push(pname.clone());
                kept_flat_indices.push(fi);
                flat_actions.push(KcaFlatAction::Keep(pname));
                continue;
            }
            // Fold unpacked fields that are the exact same primitive literal at every call site.
            if let KcaArg::Lit(l0) = &flat_calls[0][fi] {
                if let Some(kl0) = KcaLit::from_core(l0) {
                    if flat_calls
                        .iter()
                        .all(|row| matches!(&row[fi], KcaArg::Lit(l) if KcaLit::from_core(l).as_ref() == Some(&kl0)))
                    {
                        flat_actions.push(KcaFlatAction::ConstLit(kl0));
                        continue;
                    }
                }
            }
            // Deduplicate unpacked fields that receive the exact same in-scope variable as an
            // earlier kept parameter at every call site (e.g. `re_n == n`, `im_hi == re_hi`).
            let same_as = kept_flat_indices.iter().enumerate().find_map(|(ki, &prev_fi)| {
                let all_same = flat_calls.iter().all(|row| {
                    matches!(
                        (&row[fi], &row[prev_fi]),
                        (KcaArg::Var(v1, ver1), KcaArg::Var(v2, ver2)) if v1 == v2 && ver1 == ver2
                    )
                });
                all_same.then_some(ki)
            });
            if let Some(ki) = same_as {
                flat_actions.push(KcaFlatAction::SameAs(ki));
                continue;
            }
            if cand_next_id >= id_limit {
                budget_exhausted = true;
                break;
            }
            let fresh_id = cand_next_id;
            cand_next_id += 1;
            let fresh = format!("ku%{fresh_id}");
            kept_params.push(fresh.clone());
            kept_flat_indices.push(fi);
            flat_actions.push(KcaFlatAction::Keep(fresh));
        }

        if budget_exhausted {
            break;
        }
        if kept_params.len() > MAX_NEW_PARAMS {
            continue;
        }
        next_id = cand_next_id;
        for &(caller_idx, _) in &cand.calls {
            caller_bind_indices.insert(caller_idx);
        }
        plan_bind_indices.push((fname.clone(), cand.bind_idx));
        plans.insert(
            fname.clone(),
            KcaPlan {
                orig_arity: cand.params.len(),
                params: param_plans,
                flat: flat_actions,
                kept_params,
            },
        );
    }

    if plans.is_empty() {
        return HashSet::default();
    }

    let mut changed = HashSet::default();
    // Phase 1: rewrite all call sites while original parameter scopes are intact.
    let mut rewrite_env = KcaEnv::new(binds);
    let mut caller_list: Vec<usize> = caller_bind_indices.into_iter().collect();
    caller_list.sort_unstable();
    for idx in caller_list {
        let mut rewrote = false;
        kca_rewrite_calls_expr(&mut binds[idx].body, &mut rewrite_env, &plans, &mut rewrote);
        if rewrote {
            changed.insert(binds[idx].name.clone());
        }
    }

    // Phase 2: rewrite each planned function definition to take its unpacked parameters and
    // reconstruct the original `p_i = Con(C, fields)` locally so case-of-known-constructor
    // eliminates every unpack inside the body.
    for (fname, bind_idx) in plan_bind_indices {
        let plan = &plans[&fname];
        let mut orig_params = Vec::with_capacity(plan.orig_arity);
        let mut body = std::mem::replace(&mut binds[bind_idx].body, Core::Fail(String::new()));
        for _ in 0..plan.orig_arity {
            let Core::Lam(p, inner) = body else { unreachable!() };
            orig_params.push(p);
            body = *inner;
        }
        let mut flat_pos = 0usize;
        let mut let_binds = Vec::new();
        for (pname, pp) in orig_params.into_iter().zip(&plan.params) {
            match pp {
                KcaParamPlan::Keep => {
                    flat_pos += 1;
                }
                KcaParamPlan::Unpack(con, arity) => {
                    let mut fields = Vec::with_capacity(*arity);
                    for _ in 0..*arity {
                        let expr = match &plan.flat[flat_pos] {
                            KcaFlatAction::Keep(kp) => Core::Var(kp.clone()),
                            KcaFlatAction::ConstLit(kl) => kl.to_core(),
                            KcaFlatAction::SameAs(ki) => Core::Var(plan.kept_params[*ki].clone()),
                        };
                        fields.push(expr);
                        flat_pos += 1;
                    }
                    let_binds.push((pname, Core::Con(con.clone(), fields)));
                }
            }
        }
        if !let_binds.is_empty() {
            body = Core::Let(let_binds, Box::new(body));
        }
        for kp in plan.kept_params.iter().rev() {
            body = Core::Lam(kp.clone(), Box::new(body));
        }
        binds[bind_idx].body = body;
        changed.insert(fname);
    }

    changed
}

/// Unpacks known-constructor parameters of local recursive `let` loops (such as `foldl'` over
/// product accumulators `VarAcc`, `SkewAcc`, or `(MVector, Int)`).
///
/// When a single-binding local recursive `let f = \p0 .. pn -> body in let_body` never escapes,
/// scrutinizes parameter `p_i` as constructor `C`, and every call to `f` passes either a known
/// `C` constructor (direct `Core::Con` or local `let`-bound `Con` of atoms in scope) or, inside
/// `body`, passes `p_i` itself through unchanged (e.g. stream `Skip` branches), `p_i` is flattened
/// into its field parameters and reconstructed via `let p_i = C f0 .. fk` at the top of `body`.
/// Subsequent simplification eliminates all in-loop boxing, `seq` checks, and pattern matches,
/// sinking reconstruction into exit branches (`Done -> acc`).
pub(crate) fn unpack_local_loop_con_args(binds: &mut [TopBind], own_start: usize) -> HashSet<String> {
    unpack_local_loop_con_args_filtered(binds, own_start, None)
}

pub(crate) fn unpack_local_loop_con_args_filtered(
    binds: &mut [TopBind],
    own_start: usize,
    only: Option<&HashSet<String>>,
) -> HashSet<String> {
    const ULCA_ID_STRIDE: u64 = 1 << 12;
    let slice = &mut binds[own_start..];
    let n_chunks = slice.len().div_ceil(32).max(1) as u64;
    let base_id = super::simplify::reserve_fresh_range(n_chunks.saturating_mul(ULCA_ID_STRIDE));

    let chunks = crate::pool::par_for_each_chunk_mut_collect(slice, 32, 32, |chunk_start, chunk| {
        let chunk_idx = (chunk_start / 32) as u64;
        let mut next_id = base_id.saturating_add(chunk_idx.saturating_mul(ULCA_ID_STRIDE));
        let id_limit = next_id.saturating_add(ULCA_ID_STRIDE);
        let mut local_changed = Vec::new();
        let mut env = UlcaEnv::default();
        for b in chunk.iter_mut() {
            if b.name.contains(".$rule%") || b.name == "GHC.Magic.noinline" {
                continue;
            }
            if only.is_some_and(|set| !set.contains(&b.name)) {
                continue;
            }
            if !has_single_lambda_let(&b.body) {
                continue;
            }
            env.next_ver = 0;
            env.versions.clear();
            env.local_cons.clear();
            let mut did = false;
            ulca_walk(&mut b.body, &mut env, &mut next_id, id_limit, &mut did);
            if did {
                local_changed.push(b.name.clone());
            }
        }
        local_changed
    });

    let mut changed = HashSet::default();
    for c in chunks {
        changed.extend(c);
    }
    changed
}

fn has_single_lambda_let(e: &Core) -> bool {
    match e {
        Core::Var(_) | Core::Lit(_) | Core::Fail(_) => false,
        Core::App(f, a) => has_single_lambda_let(f) || has_single_lambda_let(a),
        Core::Lam(_, b) => has_single_lambda_let(b),
        Core::Let(bs, body) => {
            (bs.len() == 1 && matches!(bs[0].1, Core::Lam(..)))
                || bs.iter().any(|(_, r)| has_single_lambda_let(r))
                || has_single_lambda_let(body)
        }
        Core::Case(s, _, alts) => {
            has_single_lambda_let(s)
                || alts.iter().any(|a| {
                    let (Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b)) = a;
                    has_single_lambda_let(b)
                })
        }
        Core::Con(_, args) | Core::Prim(_, args) => args.iter().any(has_single_lambda_let),
    }
}

#[derive(Default)]
struct UlcaEnv {
    next_ver: u32,
    versions: HashMap<String, u32>,
    local_cons: HashMap<String, (u32, String, Vec<KcaAtom>)>,
}

impl UlcaEnv {
    fn ver(&self, name: &str) -> u32 {
        self.versions.get(name).copied().unwrap_or(0)
    }

    fn push(&mut self, name: &str) -> (Option<u32>, Option<(u32, String, Vec<KcaAtom>)>) {
        self.next_ver += 1;
        let v = self.next_ver;
        let prev_v = self.versions.insert(name.to_string(), v);
        let prev_c = self.local_cons.remove(name);
        (prev_v, prev_c)
    }

    fn pop(&mut self, name: &str, saved: (Option<u32>, Option<(u32, String, Vec<KcaAtom>)>)) {
        match saved.0 {
            Some(v) => {
                self.versions.insert(name.to_string(), v);
            }
            None => {
                self.versions.remove(name);
            }
        }
        match saved.1 {
            Some(c) => {
                self.local_cons.insert(name.to_string(), c);
            }
            None => {
                self.local_cons.remove(name);
            }
        }
    }

    fn bind_let_cons(&mut self, bs: &[(String, Core)]) {
        for (x, r) in bs {
            if let Core::Con(con, fields) = r {
                if !kca_is_dict_con(con)
                    && !fields.is_empty()
                    && fields.len() <= 6
                    && fields.iter().all(kca_is_atom)
                    && !fields.iter().any(|f| matches!(f, Core::Var(w) if bs.iter().any(|(bx, _)| bx == w)))
                {
                    let atoms = fields
                        .iter()
                        .map(|f| match f {
                            Core::Var(v) => KcaAtom::Var(v.clone(), self.ver(v)),
                            Core::Lit(l) => KcaAtom::Lit(l.clone()),
                            _ => unreachable!(),
                        })
                        .collect();
                    let xv = self.ver(x);
                    self.local_cons.insert(x.clone(), (xv, con.clone(), atoms));
                }
            }
        }
    }

    fn bind_case_con(
        &mut self,
        binder: &str,
        con: &str,
        xs: &[String],
    ) -> Option<Option<(u32, String, Vec<KcaAtom>)>> {
        if kca_is_dict_con(con) || xs.is_empty() || xs.len() > 6 || xs.iter().any(|x| x == binder) {
            return None;
        }
        let atoms = xs.iter().map(|x| KcaAtom::Var(x.clone(), self.ver(x))).collect();
        let bv = self.ver(binder);
        Some(self.local_cons.insert(binder.to_string(), (bv, con.to_string(), atoms)))
    }

    fn restore_local_con(&mut self, name: &str, prev: Option<Option<(u32, String, Vec<KcaAtom>)>>) {
        if let Some(slot) = prev {
            match slot {
                Some(c) => {
                    self.local_cons.insert(name.to_string(), c);
                }
                None => {
                    self.local_cons.remove(name);
                }
            }
        }
    }

    fn resolve_local_con(&self, name: &str) -> Option<(&str, &[KcaAtom])> {
        let (v, con, atoms) = self.local_cons.get(name)?;
        if *v != self.ver(name) {
            return None;
        }
        let ok = atoms.iter().all(|a| match a {
            KcaAtom::Var(av, aver) => self.ver(av) == *aver,
            KcaAtom::Lit(_) => true,
        });
        ok.then_some((con.as_str(), atoms.as_slice()))
    }
}

#[derive(Clone, PartialEq, Eq)]
enum UlcaParamState {
    Unknown,
    Con(String, usize),
    Invalid,
}

enum UlcaParamPlan {
    Keep(String),
    Unpack {
        orig: String,
        con: String,
        fresh: Vec<String>,
    },
}

struct UlcaScan<'a> {
    fname: &'a str,
    f_ver: u32,
    params: &'a [String],
    p_vers: &'a [u32],
    escaped: bool,
    states: Vec<UlcaParamState>,
    has_concrete: Vec<bool>,
}

impl UlcaScan<'_> {
    fn scan(&mut self, e: &Core, env: &mut UlcaEnv, in_self: bool) {
        if self.escaped {
            return;
        }
        match e {
            Core::Var(v) => {
                if v == self.fname && env.ver(v) == self.f_ver {
                    self.escaped = true;
                }
            }
            Core::Lit(_) | Core::Fail(_) => {}
            Core::App(..) => {
                let mut args: Vec<&Core> = Vec::new();
                let mut head = e;
                while let Core::App(f, a) = head {
                    args.push(a);
                    head = f;
                }
                args.reverse();
                for a in &args {
                    self.scan(a, env, in_self);
                    if self.escaped {
                        return;
                    }
                }
                if let Core::Var(v) = head {
                    if v == self.fname && env.ver(v) == self.f_ver {
                        if args.len() < self.params.len() {
                            self.escaped = true;
                            return;
                        }
                        for (i, a) in args[..self.params.len()].iter().enumerate() {
                            if self.states[i] == UlcaParamState::Invalid {
                                continue;
                            }
                            match a {
                                Core::Con(con, fields)
                                    if !kca_is_dict_con(con) && !fields.is_empty() && fields.len() <= 6 =>
                                {
                                    self.record_con(i, con, fields.len());
                                }
                                Core::Var(av)
                                    if in_self
                                        && av == &self.params[i]
                                        && env.ver(av) == self.p_vers[i] =>
                                {
                                    // Unchanged self-recursive passthrough (e.g. stream Skip).
                                }
                                Core::Var(av) => {
                                    if let Some((con, atoms)) = env.resolve_local_con(av) {
                                        let con = con.to_string();
                                        let n = atoms.len();
                                        self.record_con(i, &con, n);
                                    } else {
                                        self.states[i] = UlcaParamState::Invalid;
                                    }
                                }
                                _ => {
                                    self.states[i] = UlcaParamState::Invalid;
                                }
                            }
                        }
                        return;
                    }
                }
                self.scan(head, env, in_self);
            }
            Core::Lam(x, b) => {
                let saved = env.push(x);
                self.scan(b, env, in_self);
                env.pop(x, saved);
            }
            Core::Let(bs, body) => {
                let saved: Vec<_> = bs.iter().map(|(x, _)| (x.as_str(), env.push(x))).collect();
                for (_, r) in bs {
                    self.scan(r, env, in_self);
                    if self.escaped {
                        break;
                    }
                }
                if !self.escaped {
                    env.bind_let_cons(bs);
                    self.scan(body, env, in_self);
                }
                for (x, s) in saved.into_iter().rev() {
                    env.pop(x, s);
                }
            }
            Core::Case(s, binder, alts) => {
                self.scan(s, env, in_self);
                if self.escaped {
                    return;
                }
                let saved_b = env.push(binder);
                for alt in alts {
                    match alt {
                        Alt::Con(con, xs, b) => {
                            let saved_xs: Vec<_> = xs.iter().map(|x| (x.as_str(), env.push(x))).collect();
                            let prev_bc = env.bind_case_con(binder, con, xs);
                            self.scan(b, env, in_self);
                            env.restore_local_con(binder, prev_bc);
                            for (x, sv) in saved_xs.into_iter().rev() {
                                env.pop(x, sv);
                            }
                        }
                        Alt::Lit(_, b) | Alt::Default(b) => self.scan(b, env, in_self),
                    }
                    if self.escaped {
                        break;
                    }
                }
                env.pop(binder, saved_b);
            }
            Core::Con(_, args) | Core::Prim(_, args) => {
                for a in args {
                    self.scan(a, env, in_self);
                    if self.escaped {
                        return;
                    }
                }
            }
        }
    }

    fn record_con(&mut self, i: usize, con: &str, arity: usize) {
        self.has_concrete[i] = true;
        match &self.states[i] {
            UlcaParamState::Unknown => {
                self.states[i] = UlcaParamState::Con(con.to_string(), arity);
            }
            UlcaParamState::Con(c0, a0) if c0 == con && *a0 == arity => {}
            _ => {
                self.states[i] = UlcaParamState::Invalid;
            }
        }
    }
}

fn ulca_rewrite(
    e: &mut Core,
    fname: &str,
    f_ver: u32,
    p_vers: &[u32],
    plan: &[UlcaParamPlan],
    env: &mut UlcaEnv,
    in_self: bool,
) {
    match e {
        Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
        Core::App(..) => {
            let is_target = {
                let mut head = &*e;
                while let Core::App(f, _) = head {
                    head = f;
                }
                matches!(head, Core::Var(v) if v == fname && env.ver(v) == f_ver)
            };
            if !is_target {
                let Core::App(f, a) = e else { unreachable!() };
                ulca_rewrite(f, fname, f_ver, p_vers, plan, env, in_self);
                ulca_rewrite(a, fname, f_ver, p_vers, plan, env, in_self);
                return;
            }
            let mut args: Vec<Core> = Vec::new();
            let mut cur = std::mem::replace(e, Core::Fail(String::new()));
            while let Core::App(f, a) = cur {
                args.push(*a);
                cur = *f;
            }
            args.reverse();
            for a in &mut args {
                ulca_rewrite(a, fname, f_ver, p_vers, plan, env, in_self);
            }
            let mut out = cur;
            let mut iter = args.into_iter();
            for (i, pp) in plan.iter().enumerate() {
                let a = iter.next().expect("ulca: saturated call");
                match pp {
                    UlcaParamPlan::Keep(_) => {
                        out = Core::App(Box::new(out), Box::new(a));
                    }
                    UlcaParamPlan::Unpack { orig, fresh, .. } => match a {
                        Core::Con(_, fields) => {
                            for field in fields {
                                out = Core::App(Box::new(out), Box::new(field));
                            }
                        }
                        Core::Var(av) if in_self && av == *orig && env.ver(&av) == p_vers[i] => {
                            for fp in fresh {
                                out = Core::App(Box::new(out), Box::new(Core::Var(fp.clone())));
                            }
                        }
                        Core::Var(av) => {
                            let (_, atoms) = env.resolve_local_con(&av).expect("ulca: local con");
                            let repls: Vec<Core> = atoms
                                .iter()
                                .map(|at| match at {
                                    KcaAtom::Var(v, _) => Core::Var(v.clone()),
                                    KcaAtom::Lit(l) => Core::Lit(l.clone()),
                                })
                                .collect();
                            for r in repls {
                                out = Core::App(Box::new(out), Box::new(r));
                            }
                        }
                        other => unreachable!("ulca: unexpected arg {other:?}"),
                    },
                }
            }
            for extra in iter {
                out = Core::App(Box::new(out), Box::new(extra));
            }
            *e = out;
        }
        Core::Lam(x, b) => {
            let x_owned = x.clone();
            let saved = env.push(&x_owned);
            ulca_rewrite(b, fname, f_ver, p_vers, plan, env, in_self);
            env.pop(&x_owned, saved);
        }
        Core::Let(bs, body) => {
            let names: Vec<String> = bs.iter().map(|(x, _)| x.clone()).collect();
            let saved: Vec<_> = names.iter().map(|x| env.push(x)).collect();
            for (_, r) in bs.iter_mut() {
                ulca_rewrite(r, fname, f_ver, p_vers, plan, env, in_self);
            }
            env.bind_let_cons(bs);
            ulca_rewrite(body, fname, f_ver, p_vers, plan, env, in_self);
            for (x, s) in names.iter().zip(saved).rev() {
                env.pop(x, s);
            }
        }
        Core::Case(s, binder, alts) => {
            ulca_rewrite(s, fname, f_ver, p_vers, plan, env, in_self);
            let b_owned = binder.clone();
            let saved_b = env.push(&b_owned);
            for alt in alts {
                match alt {
                    Alt::Con(con, xs, b) => {
                        let con_owned = con.clone();
                        let xs_owned = xs.clone();
                        let saved_xs: Vec<_> = xs_owned.iter().map(|x| env.push(x)).collect();
                        let prev_bc = env.bind_case_con(&b_owned, &con_owned, &xs_owned);
                        ulca_rewrite(b, fname, f_ver, p_vers, plan, env, in_self);
                        env.restore_local_con(&b_owned, prev_bc);
                        for (x, sv) in xs_owned.iter().zip(saved_xs).rev() {
                            env.pop(x, sv);
                        }
                    }
                    Alt::Lit(_, b) | Alt::Default(b) => ulca_rewrite(b, fname, f_ver, p_vers, plan, env, in_self),
                }
            }
            env.pop(&b_owned, saved_b);
        }
        Core::Con(_, args) | Core::Prim(_, args) => {
            for a in args {
                ulca_rewrite(a, fname, f_ver, p_vers, plan, env, in_self);
            }
        }
    }
}

fn try_unpack_local_loop(
    fname: &str,
    rhs: &mut Core,
    let_body: &mut Core,
    env: &mut UlcaEnv,
    f_ver: u32,
    next_id: &mut u64,
    id_limit: u64,
) -> bool {
    const MAX_LOOP_PARAMS: usize = 12;
    let mut params = Vec::new();
    let mut cur: &Core = rhs;
    while let Core::Lam(p, inner) = cur {
        params.push(p.clone());
        cur = inner;
    }
    if params.is_empty() || params.len() > MAX_LOOP_PARAMS {
        return false;
    }
    let mut distinct = HashSet::default();
    if !params.iter().all(|p| p != fname && distinct.insert(p.as_str())) {
        return false;
    }
    let mut scrutinized = HashMap::default();
    kca_collect_scrutinized_cons(cur, &params, &mut scrutinized);
    if scrutinized.is_empty() {
        return false;
    }

    // Push `params` versions to scan `inner`, and scan `let_body` at the outer `env` level.
    let mut saved_params = Vec::with_capacity(params.len());
    let mut p_vers = Vec::with_capacity(params.len());
    for p in &params {
        saved_params.push(env.push(p));
        p_vers.push(env.ver(p));
    }
    let mut scan = UlcaScan {
        fname,
        f_ver,
        params: &params,
        p_vers: &p_vers,
        escaped: false,
        states: vec![UlcaParamState::Unknown; params.len()],
        has_concrete: vec![false; params.len()],
    };
    scan.scan(cur, env, true);
    for (p, s) in params.iter().zip(saved_params).rev() {
        env.pop(p, s);
    }
    if scan.escaped {
        return false;
    }
    scan.scan(let_body, env, false);
    if scan.escaped {
        return false;
    }

    let mut plan = Vec::with_capacity(params.len());
    let mut new_param_count = 0usize;
    let mut any_unpack = false;
    let mut cand_id = *next_id;
    for (i, p) in params.iter().enumerate() {
        let unpack = if scan.has_concrete[i] {
            if let UlcaParamState::Con(con, arity) = &scan.states[i] {
                scrutinized
                    .get(p)
                    .is_some_and(|cons| cons.contains(&(con.clone(), *arity)))
                    .then_some((con.clone(), *arity))
            } else {
                None
            }
        } else {
            None
        };
        if let Some((con, arity)) = unpack {
            if new_param_count + arity <= MAX_LOOP_PARAMS && cand_id + (arity as u64) <= id_limit {
                let mut fresh = Vec::with_capacity(arity);
                for _ in 0..arity {
                    fresh.push(format!("lku%{cand_id}"));
                    cand_id += 1;
                }
                new_param_count += arity;
                any_unpack = true;
                plan.push(UlcaParamPlan::Unpack {
                    orig: p.clone(),
                    con,
                    fresh,
                });
                continue;
            }
        }
        new_param_count += 1;
        plan.push(UlcaParamPlan::Keep(p.clone()));
    }
    if !any_unpack || new_param_count > MAX_LOOP_PARAMS {
        return false;
    }
    *next_id = cand_id;

    // Rewrite external calls in `let_body`.
    ulca_rewrite(let_body, fname, f_ver, &p_vers, &plan, env, false);

    // Strip original lambdas from `rhs`, rewrite recursive calls in `inner`, reconstruct `let p_i = C f0..fk`.
    let mut body = std::mem::replace(rhs, Core::Fail(String::new()));
    for _ in 0..params.len() {
        let Core::Lam(_, inner) = body else { unreachable!() };
        body = *inner;
    }
    let mut saved_params_rw = Vec::with_capacity(params.len());
    let mut p_vers_rw = Vec::with_capacity(params.len());
    for p in &params {
        saved_params_rw.push(env.push(p));
        p_vers_rw.push(env.ver(p));
    }
    ulca_rewrite(&mut body, fname, f_ver, &p_vers_rw, &plan, env, true);
    for (p, s) in params.iter().zip(saved_params_rw).rev() {
        env.pop(p, s);
    }

    let mut reconstruct = Vec::new();
    let mut new_params = Vec::with_capacity(new_param_count);
    for pp in plan {
        match pp {
            UlcaParamPlan::Keep(p) => new_params.push(p),
            UlcaParamPlan::Unpack { orig, con, fresh } => {
                let fields: Vec<Core> = fresh.iter().map(|fp| Core::Var(fp.clone())).collect();
                reconstruct.push((orig, Core::Con(con, fields)));
                new_params.extend(fresh);
            }
        }
    }
    if !reconstruct.is_empty() {
        body = Core::Let(reconstruct, Box::new(body));
    }
    for p in new_params.into_iter().rev() {
        body = Core::Lam(p, Box::new(body));
    }
    *rhs = body;
    true
}

fn ulca_walk(e: &mut Core, env: &mut UlcaEnv, next_id: &mut u64, id_limit: u64, changed: &mut bool) {
    match e {
        Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
        Core::App(f, a) => {
            ulca_walk(f, env, next_id, id_limit, changed);
            ulca_walk(a, env, next_id, id_limit, changed);
        }
        Core::Lam(x, b) => {
            let x_owned = x.clone();
            let saved = env.push(&x_owned);
            ulca_walk(b, env, next_id, id_limit, changed);
            env.pop(&x_owned, saved);
        }
        Core::Let(bs, body) => {
            let names: Vec<String> = bs.iter().map(|(x, _)| x.clone()).collect();
            let saved: Vec<_> = names.iter().map(|x| env.push(x)).collect();
            if bs.len() == 1 {
                let f_ver = env.ver(&names[0]);
                if try_unpack_local_loop(&names[0], &mut bs[0].1, body, env, f_ver, next_id, id_limit) {
                    *changed = true;
                }
            }
            for (_, r) in bs.iter_mut() {
                ulca_walk(r, env, next_id, id_limit, changed);
            }
            env.bind_let_cons(bs);
            ulca_walk(body, env, next_id, id_limit, changed);
            for (x, s) in names.iter().zip(saved).rev() {
                env.pop(x, s);
            }
        }
        Core::Case(s, binder, alts) => {
            ulca_walk(s, env, next_id, id_limit, changed);
            let b_owned = binder.clone();
            let saved_b = env.push(&b_owned);
            for alt in alts {
                match alt {
                    Alt::Con(con, xs, b) => {
                        let con_owned = con.clone();
                        let xs_owned = xs.clone();
                        let saved_xs: Vec<_> = xs_owned.iter().map(|x| env.push(x)).collect();
                        let prev_bc = env.bind_case_con(&b_owned, &con_owned, &xs_owned);
                        ulca_walk(b, env, next_id, id_limit, changed);
                        env.restore_local_con(&b_owned, prev_bc);
                        for (x, sv) in xs_owned.iter().zip(saved_xs).rev() {
                            env.pop(x, sv);
                        }
                    }
                    Alt::Lit(_, b) | Alt::Default(b) => ulca_walk(b, env, next_id, id_limit, changed),
                }
            }
            env.pop(&b_owned, saved_b);
        }
        Core::Con(_, args) | Core::Prim(_, args) => {
            for a in args {
                ulca_walk(a, env, next_id, id_limit, changed);
            }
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
        let names: Vec<&str> = args
            .iter()
            .map(|a| match a {
                Core::Prim(p, _) => p.as_str(),
                Core::Case(_, _, alts) => match &alts[..] {
                    [Alt::Default(Core::Prim(p, _))] => p.as_str(),
                    _ => "",
                },
                _ => "",
            })
            .collect();
        // Narrowing sized arithmetic (`plusWord8#`) lowers to `case plusWord# ... as v of _ -> narrow8Word# v`.
        assert_eq!(names, ["eqWord#", "int2Word#", "word2Int#", "narrow8Word#", "wordToWord8#"]);
        assert!(matches!(
            &args[3],
            Core::Case(scrut, v, alts)
                if matches!(&**scrut, Core::Prim(b, a) if b == "plusWord#" && a.len() == 2)
                    && matches!(&alts[..], [Alt::Default(Core::Prim(n, inner))] if n == "narrow8Word#" && matches!(&inner[..], [Core::Var(u)] if u == v))
        ));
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

    #[test]
    fn inline_addr_lits_direct_boxed_shadowing_and_module_budget() {
        let big_table = "A".repeat(1024);
        let small_table = "B".repeat(32);

        // 20 uses in the same module (`Lexer`) must inline even though `big_table.len() > 256`.
        let mut many_same_mod = Core::Lit(Lit::Int(0));
        for i in 0..20 {
            many_same_mod = Core::Let(
                vec![(
                    format!("x{i}"),
                    prim("indexInt16OffAddr#", vec![var("Lexer.tbl_raw"), lit(i)]),
                )],
                Box::new(many_same_mod),
            );
        }

        // Single-field wrapper (`AlexA#`) unpacked in `Case` must propagate into `indexInt32OffAddr#`,
        // while a shadowed lambda parameter with the same name must NOT be rewritten.
        let boxed_use = Core::Case(
            Box::new(var("Lexer.tbl_box")),
            "b".into(),
            vec![Alt::Con(
                "Lexer.AlexA#".into(),
                vec!["a".into()],
                Core::Con(
                    "Pair".into(),
                    vec![
                        prim("indexInt32OffAddr#", vec![var("a"), lit(0)]),
                        lam("a", prim("indexInt32OffAddr#", vec![var("a"), lit(1)])),
                    ],
                ),
            )],
        );

        // Large table referenced from 6 distinct modules exceeds the 4-module budget and must NOT inline.
        let mut binds = vec![
            TopBind { name: "Lexer.tbl_raw".into(), body: Core::Lit(Lit::Addr(big_table.clone())) },
            TopBind {
                name: "Lexer.tbl_box".into(),
                body: Core::Con("Lexer.AlexA#".into(), vec![var("Lexer.tbl_raw")]),
            },
            TopBind { name: "Lexer.use_many".into(), body: many_same_mod },
            TopBind { name: "Lexer.use_box".into(), body: boxed_use },
            TopBind { name: "Shared.big".into(), body: Core::Lit(Lit::Addr(big_table.clone())) },
            TopBind { name: "Shared.small".into(), body: Core::Lit(Lit::Addr(small_table.clone())) },
        ];
        for m in 0..6 {
            binds.push(TopBind {
                name: format!("Mod{m}.f"),
                body: Core::Con(
                    "Pair".into(),
                    vec![
                        prim("indexWord8OffAddr#", vec![var("Shared.big"), lit(m)]),
                        prim("indexWord8OffAddr#", vec![var("Shared.small"), lit(m)]),
                    ],
                ),
            });
        }

        eliminate_alias_thunks(&mut binds);

        // All 20 uses in `Lexer.use_many` should now hold `Core::Lit(Lit::Addr(..))`.
        let mut cur = &binds[2].body;
        let mut count = 0;
        while let Core::Let(bs, body) = cur {
            match &bs[0].1 {
                Core::Prim(p, args) if p == "indexInt16OffAddr#" => {
                    assert!(matches!(&args[0], Core::Lit(Lit::Addr(s)) if s == &big_table));
                    count += 1;
                }
                other => panic!("unexpected rhs: {other:?}"),
            }
            cur = body;
        }
        assert_eq!(count, 20);

        // `Lexer.use_box`: first use inlined, shadowed lambda param preserved as `Core::Var("a")`.
        if let Core::Case(_, _, alts) = &binds[3].body {
            if let Alt::Con(_, _, Core::Con(_, pair)) = &alts[0] {
                assert!(matches!(
                    &pair[0],
                    Core::Prim(_, args) if matches!(&args[0], Core::Lit(Lit::Addr(s)) if s == &big_table)
                ));
                assert!(matches!(
                    &pair[1],
                    Core::Lam(_, body) if matches!(body.as_ref(), Core::Prim(_, args) if matches!(&args[0], Core::Var(v) if v == "a"))
                ));
            } else {
                panic!("unexpected alt");
            }
        }

        // Across 6 modules: `Shared.big` (>256B) stays a Var, `Shared.small` (<=256B) inlines.
        if let Core::Con(_, pair) = &binds[6].body {
            assert!(matches!(
                &pair[0],
                Core::Prim(_, args) if matches!(&args[0], Core::Var(v) if v == "Shared.big")
            ));
            assert!(matches!(
                &pair[1],
                Core::Prim(_, args) if matches!(&args[0], Core::Lit(Lit::Addr(s)) if s == &small_table)
            ));
        } else {
            panic!("unexpected Mod0.f body");
        }
    }

    #[test]
    fn elim_redundant_int_checks_scales_linearly_on_deep_nested_lets() {
        // Mirrors GHC's deeply nested `Let`/`Case` structure where O(N^2) `IntEnv` cloning
        // previously blew up time and RSS.
        let mut body = var("x0");
        for i in (0..120).rev() {
            let f = format!("loop_{i}");
            let x = format!("x{i}");
            let rhs = lam(
                &x,
                bind_case(
                    prim("<#", vec![var(&x), lit(10)]),
                    &format!("c{i}"),
                    branch_1(
                        var(&format!("c{i}")),
                        &format!("b{i}"),
                        app(var(&f), prim("+#", vec![var(&x), lit(1)])),
                        var(&x),
                    ),
                ),
            );
            body = Core::Let(
                vec![(f.clone(), rhs)],
                Box::new(bind_case(app(var(&f), lit(0)), &format!("r{i}"), body)),
            );
        }
        let mut binds = vec![TopBind { name: "Main.deep".into(), body }];
        let _ = elim_redundant_int_checks(&mut binds);
    }

    #[test]
    fn specialise_literals_and_methods_respect_shadowed_binders() {
        // `let d = $fNumInt_0 in (\d -> fromInteger d 42)` must NOT specialise `fromInteger d 42`
        // because the lambda parameter shadows `d`.
        let from_int = app(
            app(var("GHC.Internal.Num.fromInteger"), var("d")),
            Core::Lit(Lit::Integer("42".into())),
        );
        let shadowed_lit = Core::Let(
            vec![("d".into(), var("GHC.Internal.Num.$fNumInt_0"))],
            Box::new(Core::Con(
                "Pair".into(),
                vec![
                    lam("d", from_int.clone()),
                    Core::Let(vec![("d".into(), app(var("mkDict"), var("x")))], Box::new(from_int.clone())),
                    Core::Case(
                        Box::new(var("scrut")),
                        "cb".into(),
                        vec![Alt::Con("Box".into(), vec!["d".into()], from_int.clone())],
                    ),
                    // Unshadowed use SHOULD still specialise to Lit::Int(42).
                    from_int,
                ],
            )),
        );
        let mut lit_binds = vec![TopBind { name: "Main.litTest".into(), body: shadowed_lit }];
        specialise_literals(&mut lit_binds);
        let Core::Let(_, body) = &lit_binds[0].body else { panic!("expected Let") };
        let Core::Con(_, items) = body.as_ref() else { panic!("expected Pair") };
        assert!(matches!(&items[0], Core::Lam(_, b) if matches!(b.as_ref(), Core::App(..))));
        assert!(matches!(&items[1], Core::Let(_, b) if matches!(b.as_ref(), Core::App(..))));
        assert!(matches!(&items[2], Core::Case(_, _, alts) if matches!(&alts[0], Alt::Con(_, _, Core::App(..)))));
        assert!(matches!(&items[3], Core::Lit(Lit::Int(42))));

        // Same check for `resolve_known_methods`.
        let sel_call = app(var("M.sel"), var("d"));
        let mut meth_binds = vec![
            TopBind {
                name: "M.sel".into(),
                body: lam(
                    "x",
                    Core::Case(
                        Box::new(var("x")),
                        "".into(),
                        vec![Alt::Con("D:C".into(), vec!["m0".into()], var("m0"))],
                    ),
                ),
            },
            TopBind {
                name: "M.$fCInt_0".into(),
                body: Core::Con("D:C".into(), vec![var("M.impl")]),
            },
            TopBind {
                name: "Main.methTest".into(),
                body: Core::Let(
                    vec![("d".into(), var("M.$fCInt_0"))],
                    Box::new(Core::Con(
                        "Pair".into(),
                        vec![
                            lam("d", sel_call.clone()),
                            Core::Let(vec![("d".into(), app(var("mkDict"), var("y")))], Box::new(sel_call.clone())),
                            sel_call,
                        ],
                    )),
                ),
            },
        ];
        resolve_known_methods(&mut meth_binds);
        let Core::Let(_, mbody) = &meth_binds[2].body else { panic!("expected Let") };
        let Core::Con(_, mitems) = mbody.as_ref() else { panic!("expected Pair") };
        assert!(matches!(&mitems[0], Core::Lam(_, b) if matches!(b.as_ref(), Core::App(..))));
        assert!(matches!(&mitems[1], Core::Let(_, b) if matches!(b.as_ref(), Core::App(..))));
        assert!(matches!(&mitems[2], Core::Var(m) if m == "M.impl"));
    }

    #[test]
    fn specialise_literals_handles_sized_word_and_int_types() {
        let mk = |dict: &str, lit: &str| {
            app(
                app(var("GHC.Internal.Num.fromInteger"), var(dict)),
                Core::Lit(Lit::Integer(lit.into())),
            )
        };
        let mut binds = vec![TopBind {
            name: "Main.sized".into(),
            body: Core::Con(
                "T".into(),
                vec![
                    mk("GHC.Internal.Word.$fNumWord64_0", "14695981039346656037"),
                    mk("GHC.Internal.Word.$fNumWord8_0", "255"),
                    mk("GHC.Internal.Word.$fNumWord8_0", "256"),
                    mk("GHC.Internal.Int.$fNumInt8_0", "-128"),
                    mk("GHC.Internal.Int.$fNumInt8_0", "128"),
                    mk("GHC.Internal.Num.$fNumWord_0", "18446744073709551615"),
                ],
            ),
        }];
        specialise_literals(&mut binds);
        let Core::Con(_, items) = &binds[0].body else { panic!("expected Con") };
        assert!(matches!(&items[0], Core::Lit(Lit::Int(v)) if *v == 0xcbf29ce484222325u64 as i64));
        assert!(matches!(&items[1], Core::Lit(Lit::Int(255))));
        assert!(matches!(&items[2], Core::App(..)), "out-of-range Word8 should fall back to fromInteger");
        assert!(matches!(&items[3], Core::Lit(Lit::Int(-128))));
        assert!(matches!(&items[4], Core::App(..)), "out-of-range Int8 should fall back to fromInteger");
        assert!(matches!(&items[5], Core::Lit(Lit::Int(-1))));
    }

    #[test]
    fn specialise_literals_handles_float_and_natural() {
        let mk_int = |dict: &str, lit: &str| {
            app(
                app(var("GHC.Internal.Num.fromInteger"), var(dict)),
                Core::Lit(Lit::Integer(lit.into())),
            )
        };
        let mk_frac = |dict: &str, lit: &str| {
            app(
                app(var("GHC.Internal.Real.fromRational"), var(dict)),
                Core::Prim("ratioLit".into(), vec![Core::Lit(Lit::Frac(lit.into()))]),
            )
        };
        let mut binds = vec![TopBind {
            name: "Main.fn".into(),
            body: Core::Con(
                "T".into(),
                vec![
                    mk_int("GHC.Internal.Float.$fNumFloat_0", "42"),
                    mk_frac("GHC.Internal.Float.$fFractionalFloat_0", "0.001"),
                    mk_int("GHC.Internal.Num.$fNumNatural_0", "19"),
                    mk_int("GHC.Internal.Num.$fNumNatural_0", "-1"),
                    mk_int("GHC.Internal.Num.$fNumNatural_0", "18446744073709551616"),
                ],
            ),
        }];
        specialise_literals(&mut binds);
        let Core::Con(_, items) = &binds[0].body else { panic!("expected Con") };
        assert!(matches!(&items[0], Core::Lit(Lit::Double(v)) if *v == 42.0f32 as f64));
        assert!(matches!(&items[1], Core::Lit(Lit::Double(v)) if *v == 0.001f32 as f64));
        assert!(matches!(
            &items[2],
            Core::Con(c, args) if c == "GHC.Num.Integer.NS" && matches!(args.as_slice(), [Core::Lit(Lit::Int(19))])
        ));
        assert!(matches!(&items[3], Core::App(..)), "negative Natural must not specialize");
        assert!(matches!(&items[4], Core::App(..)), "Natural > u64::MAX must not specialize");
    }

    #[test]
    fn specialize_loop_unpacks_peels_dominating_product_unpack() {
        // \arr n -> let go = \i -> case i >=# n of { 1# -> 0#; _ -> case arr of { Box x y -> go (i +# x) } } in go 0#
        let go_rhs = Core::Lam(
            "i".into(),
            Box::new(Core::Case(
                Box::new(Core::Prim(">=#".into(), vec![var("i"), var("n")])),
                "c".into(),
                vec![
                    Alt::Lit(Lit::Int(1), Core::Lit(Lit::Int(0))),
                    Alt::Default(Core::Case(
                        Box::new(var("arr")),
                        "ab".into(),
                        vec![Alt::Con(
                            "Test.Box".into(),
                            vec!["x".into(), "y".into()],
                            app(var("go"), Core::Prim("+#".into(), vec![var("i"), var("x")])),
                        )],
                    )),
                ],
            )),
        );
        let mut binds = vec![TopBind {
            name: "Test.loop".into(),
            body: Core::Lam(
                "arr".into(),
                Box::new(Core::Lam(
                    "n".into(),
                    Box::new(Core::Let(
                        vec![("go".into(), go_rhs)],
                        Box::new(app(var("go"), Core::Lit(Lit::Int(0)))),
                    )),
                )),
            ),
        }];
        let changed = specialize_loop_unpacks(&mut binds, 0);
        assert!(changed.contains("Test.loop"));
        // Locate the inner worker `go~lu*` inside `arr`'s `Test.Box` alt and verify it has no `case arr`.
        fn find_worker(e: &Core) -> Option<&Core> {
            match e {
                Core::Let(bs, b) => {
                    for (n, r) in bs {
                        if n.starts_with("go~lu") {
                            return Some(r);
                        }
                        if let Some(found) = find_worker(r) {
                            return Some(found);
                        }
                    }
                    find_worker(b)
                }
                Core::Lam(_, b) => find_worker(b),
                Core::Case(s, _, alts) => find_worker(s).or_else(|| {
                    alts.iter().find_map(|a| match a {
                        Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => find_worker(b),
                    })
                }),
                Core::App(f, a) => find_worker(f).or_else(|| find_worker(a)),
                _ => None,
            }
        }
        let worker = find_worker(&binds[0].body).expect("expected specialized worker go~lu*");
        fn has_case_on(e: &Core, v: &str) -> bool {
            match e {
                Core::Case(s, _, alts) => {
                    matches!(&**s, Core::Var(sv) if sv == v)
                        || has_case_on(s, v)
                        || alts.iter().any(|a| match a {
                            Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => has_case_on(b, v),
                        })
                }
                Core::Lam(_, b) => has_case_on(b, v),
                Core::Let(bs, b) => bs.iter().any(|(_, r)| has_case_on(r, v)) || has_case_on(b, v),
                Core::App(f, a) => has_case_on(f, v) || has_case_on(a, v),
                Core::Con(_, args) | Core::Prim(_, args) => args.iter().any(|a| has_case_on(a, v)),
                _ => false,
            }
        }
        assert!(!has_case_on(worker, "arr"), "specialized worker must not re-unpack arr: {worker:?}");
        // Outer `go` still guards `case arr` behind `i >=# n`, preserving laziness when n <= 0.
        assert!(has_case_on(&binds[0].body, "arr"), "iteration 0 must preserve guarded unpack of arr");
    }

    #[test]
    fn elim_redundant_int_checks_folds_lt_word_from_signed_bounds() {
        // \i n -> case 0# <=# i of { 1# -> case i <# n of { 1# -> ltWord# i n; _ -> 0# }; _ -> 0# }
        let body = Core::Lam(
            "i".into(),
            Box::new(Core::Lam(
                "n".into(),
                Box::new(Core::Case(
                    Box::new(Core::Prim("<=#".into(), vec![Core::Lit(Lit::Int(0)), var("i")])),
                    "c1".into(),
                    vec![
                        Alt::Lit(
                            Lit::Int(1),
                            Core::Case(
                                Box::new(Core::Prim("<#".into(), vec![var("i"), var("n")])),
                                "c2".into(),
                                vec![
                                    Alt::Lit(
                                        Lit::Int(1),
                                        Core::Prim("ltWord#".into(), vec![var("i"), var("n")]),
                                    ),
                                    Alt::Default(Core::Lit(Lit::Int(0))),
                                ],
                            ),
                        ),
                        Alt::Default(Core::Lit(Lit::Int(0))),
                    ],
                )),
            )),
        );
        let mut binds = vec![TopBind { name: "Test.ltw".into(), body }];
        let changed = elim_redundant_int_checks(&mut binds);
        assert!(changed.contains("Test.ltw"));
        let Core::Lam(_, b1) = &binds[0].body else { panic!() };
        let Core::Lam(_, b2) = &**b1 else { panic!() };
        let Core::Case(_, _, alts1) = &**b2 else { panic!() };
        let Alt::Lit(Lit::Int(1), Core::Case(_, _, alts2)) = &alts1[0] else { panic!() };
        let Alt::Lit(Lit::Int(1), res) = &alts2[0] else { panic!() };
        assert_eq!(res, &Core::Lit(Lit::Int(1)), "0 <= i < n must fold ltWord# i n to 1#");
    }

    #[test]
    fn specialize_loop_unpacks_rejects_free_var_capture_and_shadowing() {
        // Case 1: free var `x` used in `go` is shadowed by `Test.Box x y` on the dominating spine.
        let go_capture = Core::Lam(
            "i".into(),
            Box::new(Core::Case(
                Box::new(Core::Prim(">=#".into(), vec![var("i"), var("x")])),
                "c".into(),
                vec![
                    Alt::Lit(Lit::Int(1), Core::Lit(Lit::Int(0))),
                    Alt::Default(Core::Case(
                        Box::new(var("arr")),
                        "ab".into(),
                        vec![Alt::Con(
                            "Test.Box".into(),
                            vec!["x".into(), "y".into()],
                            app(var("go"), Core::Prim("+#".into(), vec![var("i"), var("x")])),
                        )],
                    )),
                ],
            )),
        );
        // Case 2: parameter shadows loop name `go`.
        let go_param_shadow = Core::Lam(
            "go".into(),
            Box::new(Core::Case(
                Box::new(var("arr")),
                "ab".into(),
                vec![Alt::Con(
                    "Test.Box".into(),
                    vec!["a".into(), "b".into()],
                    app(var("go"), var("a")),
                )],
            )),
        );
        // Case 3: duplicate field names in `Alt::Con` (`Box a a`).
        let go_dup_fields = Core::Lam(
            "i".into(),
            Box::new(Core::Case(
                Box::new(var("arr")),
                "ab".into(),
                vec![Alt::Con(
                    "Test.Box".into(),
                    vec!["a".into(), "a".into()],
                    app(var("go"), var("a")),
                )],
            )),
        );
        // Case 4: same-step shadowing of scrutinee (`case arr of Box arr b -> ...`).
        let go_same_step = Core::Lam(
            "i".into(),
            Box::new(Core::Case(
                Box::new(var("arr")),
                "ab".into(),
                vec![Alt::Con(
                    "Test.Box".into(),
                    vec!["arr".into(), "b".into()],
                    app(var("go"), var("b")),
                )],
            )),
        );
        let mk_bind = |name: &str, rhs: Core| TopBind {
            name: name.into(),
            body: Core::Lam(
                "arr".into(),
                Box::new(Core::Lam(
                    "x".into(),
                    Box::new(Core::Let(
                        vec![("go".into(), rhs)],
                        Box::new(app(var("go"), Core::Lit(Lit::Int(0)))),
                    )),
                )),
            ),
        };
        let mut binds = vec![
            mk_bind("Test.capture", go_capture),
            mk_bind("Test.param_shadow", go_param_shadow),
            mk_bind("Test.dup_fields", go_dup_fields),
            mk_bind("Test.same_step", go_same_step),
        ];
        let changed = specialize_loop_unpacks(&mut binds, 0);
        assert!(
            changed.is_empty(),
            "none of the capture/shadowing/dup-field loops should specialize, got {changed:?}"
        );
    }

    #[test]
    fn houdini_seeds_body_constants_eliminating_decrement_guard() {
        // Countdown loop starting at `10#` where `5#` only appears in the body comparisons:
        // Houdini seeding from body comparisons must infer `i >= 5#` as a loop invariant and
        // eliminate the redundant `i <# 5#` check inside `go`.
        let go_rhs = Core::Lam(
            "i".into(),
            Box::new(Core::Case(
                Box::new(Core::Prim("<#".into(), vec![var("i"), Core::Lit(Lit::Int(5))])),
                "c_lo".into(),
                vec![
                    Alt::Lit(Lit::Int(1), Core::Lit(Lit::Int(99))),
                    Alt::Default(Core::Case(
                        Box::new(Core::Prim("<=#".into(), vec![var("i"), Core::Lit(Lit::Int(5))])),
                        "c_done".into(),
                        vec![
                            Alt::Lit(Lit::Int(1), Core::Lit(Lit::Int(42))),
                            Alt::Default(Core::Case(
                                Box::new(Core::Prim("-#".into(), vec![var("i"), Core::Lit(Lit::Int(1))])),
                                "i1".into(),
                                vec![Alt::Default(app(var("go"), var("i1")))],
                            )),
                        ],
                    )),
                ],
            )),
        );
        let body = Core::Let(
            vec![("go".into(), go_rhs)],
            Box::new(app(var("go"), Core::Lit(Lit::Int(10)))),
        );
        let mut binds = vec![TopBind { name: "Test.countdown".into(), body }];
        let changed = elim_redundant_int_checks(&mut binds);
        assert!(
            changed.contains("Test.countdown"),
            "Houdini should infer i >= 5# and fold i <# 5# inside countdown loop"
        );
        let Core::Let(bs, _) = &binds[0].body else { panic!() };
        let Core::Lam(_, go_body) = &bs[0].1 else { panic!() };
        let Core::Case(scrut, _, _) = &**go_body else { panic!() };
        assert_eq!(
            scrut.as_ref(),
            &Core::Lit(Lit::Int(0)),
            "redundant `i <# 5#` scrutinee must fold to 0#, got {scrut:?}"
        );
    }

    #[test]
    fn unpack_known_con_args_unpacks_folds_lits_and_dedups() {
        // Test.f n a b scrutinizes both `a` and `b` as `Test.Arr lo hi mba`.
        // Caller passes `a = Test.Arr 0# n m1` and `b = Test.Arr 0# n m2`:
        // `lo = 0#` must fold to a constant literal and `hi = n` must deduplicate against `n`,
        // leaving only `(n, m1, m2)` as parameters of `Test.f`.
        let f_body = Core::Lam(
            "n".into(),
            Box::new(Core::Lam(
                "a".into(),
                Box::new(Core::Lam(
                    "b".into(),
                    Box::new(Core::Case(
                        Box::new(var("a")),
                        "ca".into(),
                        vec![Alt::Con(
                            "Test.Arr".into(),
                            vec!["lo1".into(), "hi1".into(), "m1".into()],
                            Core::Case(
                                Box::new(var("b")),
                                "cb".into(),
                                vec![Alt::Con(
                                    "Test.Arr".into(),
                                    vec!["lo2".into(), "hi2".into(), "m2".into()],
                                    Core::Prim(
                                        "+#".into(),
                                        vec![var("lo1"), Core::Prim("+#".into(), vec![var("hi1"), var("hi2")])],
                                    ),
                                )],
                            ),
                        )],
                    )),
                )),
            )),
        );
        let caller_body = Core::Lam(
            "sz".into(),
            Box::new(Core::Lam(
                "buf1".into(),
                Box::new(Core::Lam(
                    "buf2".into(),
                    Box::new(Core::Let(
                        vec![
                            ("arr1".into(), Core::Con("Test.Arr".into(), vec![Core::Lit(Lit::Int(0)), var("sz"), var("buf1")])),
                            ("arr2".into(), Core::Con("Test.Arr".into(), vec![Core::Lit(Lit::Int(0)), var("sz"), var("buf2")])),
                        ],
                        Box::new(app(app(app(var("Test.f"), var("sz")), var("arr1")), var("arr2"))),
                    )),
                )),
            )),
        );
        let mut binds = vec![
            TopBind { name: "Test.f".into(), body: f_body },
            TopBind { name: "Test.caller".into(), body: caller_body },
        ];
        let changed = unpack_known_con_args(&mut binds, 0);
        assert!(changed.contains("Test.f") && changed.contains("Test.caller"));
        let mut arity = 0usize;
        let mut cur = &binds[0].body;
        while let Core::Lam(_, inner) = cur {
            arity += 1;
            cur = inner;
        }
        assert_eq!(arity, 3, "expected (n, m1, m2) after folding 0# and deduping hi==n, got {arity}");
        let Core::Let(bs, _) = cur else { panic!("expected local reconstruction Let, got {cur:?}") };
        assert_eq!(bs.len(), 2);
        // Both reconstructed constructors should fold lo to 0# and reuse `n` for hi.
        for (_, rhs) in bs {
            let Core::Con(con, fields) = rhs else { panic!("expected Con, got {rhs:?}") };
            assert_eq!(con, "Test.Arr");
            assert_eq!(fields[0], Core::Lit(Lit::Int(0)));
            assert_eq!(fields[1], Core::Var("n".into()));
        }
    }

    #[test]
    fn unpack_known_con_args_skips_escaping_or_mismatched() {
        let f_body = Core::Lam(
            "a".into(),
            Box::new(Core::Case(
                Box::new(var("a")),
                "ca".into(),
                vec![Alt::Con("Test.Box".into(), vec!["x".into()], var("x"))],
            )),
        );
        // Caller 1 passes Test.Box, Caller 2 escapes Test.f as an unapplied value.
        let mut binds = vec![
            TopBind { name: "Test.f".into(), body: f_body },
            TopBind {
                name: "Test.c1".into(),
                body: Core::Lam("v".into(), Box::new(app(var("Test.f"), Core::Con("Test.Box".into(), vec![var("v")])))),
            },
            TopBind { name: "Test.esc".into(), body: Core::Con("Test.Hold".into(), vec![var("Test.f")]) },
        ];
        let changed = unpack_known_con_args(&mut binds, 0);
        assert!(changed.is_empty(), "escaping function must not be unpacked, got {changed:?}");
    }

    #[test]
    fn specialize_loop_unpacks_peels_pure_invariant_call_scrutinee() {
        // Pure helper `T.parse` and `T.check`, called inside a loop on invariant `doc`.
        // Iteration 0 runs `T.parse doc` and `T.check r` once; inner worker `go~lu*` skips both.
        let parse_fn = Core::Lam(
            "d".into(),
            Box::new(Core::Con(
                "T.Right".into(),
                vec![Core::Con("T.Pair".into(), vec![var("d"), Core::Con("T.Nil".into(), vec![])])],
            )),
        );
        let check_fn = Core::Lam("r".into(), Box::new(var("r")));
        let go_rhs = Core::Lam(
            "k".into(),
            Box::new(Core::Lam(
                "acc".into(),
                Box::new(Core::Case(
                    Box::new(Core::Prim("==#".into(), vec![var("k"), Core::Lit(Lit::Int(0))])),
                    "c0".into(),
                    vec![
                        Alt::Lit(Lit::Int(1), var("acc")),
                        Alt::Default(Core::Case(
                            Box::new(app(var("T.parse"), var("doc"))),
                            "cb1".into(),
                            vec![
                                Alt::Con("T.Left".into(), vec!["e".into()], var("e")),
                                Alt::Con(
                                    "T.Right".into(),
                                    vec!["pair".into()],
                                    Core::Case(
                                        Box::new(var("pair")),
                                        "cb2".into(),
                                        vec![Alt::Con(
                                            "T.Pair".into(),
                                            vec!["v".into(), "rest".into()],
                                            Core::Case(
                                                Box::new(app(var("T.check"), var("rest"))),
                                                "cb3".into(),
                                                vec![Alt::Con(
                                                    "T.Nil".into(),
                                                    vec![],
                                                    app(
                                                        app(var("go"), Core::Prim("-#".into(), vec![var("k"), Core::Lit(Lit::Int(1))])),
                                                        Core::Prim("+#".into(), vec![var("acc"), var("v")]),
                                                    ),
                                                )],
                                            ),
                                        )],
                                    ),
                                ),
                            ],
                        )),
                    ],
                )),
            )),
        );
        let caller = Core::Lam(
            "doc".into(),
            Box::new(Core::Let(
                vec![("go".into(), go_rhs)],
                Box::new(app(app(var("go"), Core::Lit(Lit::Int(10))), Core::Lit(Lit::Int(0)))),
            )),
        );
        let mut binds = vec![
            TopBind { name: "T.parse".into(), body: parse_fn },
            TopBind { name: "T.check".into(), body: check_fn },
            TopBind { name: "T.main".into(), body: caller },
        ];
        let changed = specialize_loop_unpacks(&mut binds, 0);
        assert!(changed.contains("T.main"), "pure invariant call scrutinees should peel: {changed:?}");
        assert_eq!(crate::core::lint::lint_program(&binds), Ok(()));
        fn find_worker(e: &Core) -> Option<&Core> {
            match e {
                Core::Let(bs, b) => bs
                    .iter()
                    .find_map(|(n, r)| if n.starts_with("go~lu") { Some(r) } else { find_worker(r) })
                    .or_else(|| find_worker(b)),
                Core::Lam(_, b) => find_worker(b),
                Core::Case(s, _, alts) => find_worker(s).or_else(|| {
                    alts.iter().find_map(|a| match a {
                        Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => find_worker(b),
                    })
                }),
                Core::App(f, a) => find_worker(f).or_else(|| find_worker(a)),
                _ => None,
            }
        }
        fn mentions_var(e: &Core, name: &str) -> bool {
            match e {
                Core::Var(v) => v == name,
                Core::Lam(p, b) => p != name && mentions_var(b, name),
                Core::Let(bs, b) => {
                    !bs.iter().any(|(n, _)| n == name)
                        && (bs.iter().any(|(_, r)| mentions_var(r, name)) || mentions_var(b, name))
                }
                Core::Case(s, cb, alts) => {
                    mentions_var(s, name)
                        || (cb != name
                            && alts.iter().any(|a| match a {
                                Alt::Con(_, fs, b) => !fs.iter().any(|x| x == name) && mentions_var(b, name),
                                Alt::Lit(_, b) | Alt::Default(b) => mentions_var(b, name),
                            }))
                }
                Core::App(f, a) => mentions_var(f, name) || mentions_var(a, name),
                Core::Con(_, args) | Core::Prim(_, args) => args.iter().any(|a| mentions_var(a, name)),
                _ => false,
            }
        }
        let worker = find_worker(&binds[2].body).expect("expected specialized worker go~lu*");
        assert!(!mentions_var(worker, "T.parse"), "worker must not re-call T.parse: {worker:?}");
        assert!(!mentions_var(worker, "T.check"), "worker must not re-call T.check: {worker:?}");
        assert!(!mentions_var(worker, "doc"), "worker must not retain doc: {worker:?}");
    }

    #[test]
    fn specialize_loop_unpacks_rejects_impure_invariant_call_scrutinee() {
        // Impure helper calling `readMutVar#` (or an unknown extern) must NEVER be peeled.
        let impure_fn = Core::Lam(
            "r".into(),
            Box::new(Core::Prim("readMutVar#".into(), vec![var("r"), Core::Prim("realWorld#".into(), vec![])])),
        );
        let go_rhs = Core::Lam(
            "k".into(),
            Box::new(Core::Case(
                Box::new(Core::Prim("==#".into(), vec![var("k"), Core::Lit(Lit::Int(0))])),
                "c0".into(),
                vec![
                    Alt::Lit(Lit::Int(1), Core::Lit(Lit::Int(0))),
                    Alt::Default(Core::Case(
                        Box::new(app(var("T.readRef"), var("ref"))),
                        "cb".into(),
                        vec![Alt::Con(
                            "T.Box".into(),
                            vec!["v".into()],
                            app(var("go"), Core::Prim("-#".into(), vec![var("k"), var("v")])),
                        )],
                    )),
                ],
            )),
        );
        let caller = Core::Lam(
            "ref".into(),
            Box::new(Core::Let(
                vec![("go".into(), go_rhs)],
                Box::new(app(var("go"), Core::Lit(Lit::Int(10)))),
            )),
        );
        let mut binds = vec![
            TopBind { name: "T.readRef".into(), body: impure_fn },
            TopBind { name: "T.main".into(), body: caller },
        ];
        let changed = specialize_loop_unpacks(&mut binds, 0);
        assert!(changed.is_empty(), "impure scrutinee call must NOT be peeled, got {changed:?}");
    }

    fn make_loop_with_scrutinee(free_params: &[&str], scrut: Core) -> Core {
        let go_rhs = Core::Lam(
            "k".into(),
            Box::new(Core::Case(
                Box::new(Core::Prim("==#".into(), vec![var("k"), Core::Lit(Lit::Int(0))])),
                "c0".into(),
                vec![
                    Alt::Lit(Lit::Int(1), Core::Lit(Lit::Int(0))),
                    Alt::Default(Core::Case(
                        Box::new(scrut),
                        "cb".into(),
                        vec![Alt::Con(
                            "T.Box".into(),
                            vec!["v".into()],
                            app(var("go"), Core::Prim("-#".into(), vec![var("k"), var("v")])),
                        )],
                    )),
                ],
            )),
        );
        let mut body = Core::Let(
            vec![("go".into(), go_rhs)],
            Box::new(app(var("go"), Core::Lit(Lit::Int(10)))),
        );
        for &p in free_params.iter().rev() {
            body = Core::Lam(p.into(), Box::new(body));
        }
        body
    }

    #[test]
    fn specialize_loop_unpacks_rejects_overapplied_and_magic_calls() {
        let my_id = Core::Lam("x".into(), Box::new(var("x")));
        let magic_id = Core::Lam("x".into(), Box::new(var("x")));

        // 1. Over-applied pure global (`myId act s0`, arity 1 called with 2 args),
        //    even when another loop calls `myId` legally with 1 arg so `myId` is in `pure_globals`.
        let mut binds = vec![
            TopBind { name: "T.myId".into(), body: my_id.clone() },
            TopBind {
                name: "T.okLoop".into(),
                body: make_loop_with_scrutinee(&["box"], app(var("T.myId"), var("box"))),
            },
            TopBind {
                name: "T.overappliedGlobal".into(),
                body: make_loop_with_scrutinee(&["act", "s0"], app(app(var("T.myId"), var("act")), var("s0"))),
            },
        ];
        let changed = specialize_loop_unpacks(&mut binds, 0);
        assert!(changed.contains("T.okLoop"), "1-arg call to T.myId should peel");
        assert!(
            !changed.contains("T.overappliedGlobal"),
            "over-applied global T.myId act s0 must NOT be peeled: {changed:?}"
        );

        // 2. Over-applied local lambda (`let h = \x -> x in h act s0`).
        let local_over = Core::Let(
            vec![("h".into(), Core::Lam("x".into(), Box::new(var("x"))))],
            Box::new(app(app(var("h"), var("act")), var("s0"))),
        );
        let mut binds = vec![TopBind {
            name: "T.overappliedLocal".into(),
            body: make_loop_with_scrutinee(&["act", "s0"], local_over),
        }];
        assert!(
            specialize_loop_unpacks(&mut binds, 0).is_empty(),
            "over-applied local_lams call must NOT be peeled"
        );

        // 3. Over-applied direct Core::Lam (`(\x -> x) act s0`).
        let direct_over = app(app(Core::Lam("x".into(), Box::new(var("x"))), var("act")), var("s0"));
        let mut binds = vec![TopBind {
            name: "T.overappliedLam".into(),
            body: make_loop_with_scrutinee(&["act", "s0"], direct_over),
        }];
        assert!(
            specialize_loop_unpacks(&mut binds, 0).is_empty(),
            "over-applied direct Core::Lam call must NOT be peeled"
        );

        // 4. GHC.Magic.noinline / lazy (and GHC.Internal.Magic equivalents) excluded even for 1-arg calls.
        for magic_name in [
            "GHC.Magic.noinline",
            "GHC.Magic.lazy",
            "GHC.Internal.Magic.noinline",
            "GHC.Internal.Magic.lazy",
        ] {
            let mut binds = vec![
                TopBind { name: magic_name.into(), body: magic_id.clone() },
                TopBind {
                    name: "T.magic1".into(),
                    body: make_loop_with_scrutinee(&["x"], app(var(magic_name), var("x"))),
                },
                TopBind {
                    name: "T.magic2".into(),
                    body: make_loop_with_scrutinee(&["f", "k"], app(app(var(magic_name), var("f")), var("k"))),
                },
            ];
            let changed = specialize_loop_unpacks(&mut binds, 0);
            assert!(
                changed.is_empty(),
                "{magic_name} must NEVER be peeled (1-arg or 2-arg), got {changed:?}"
            );
        }
    }

    #[test]
    fn specialize_loop_unpacks_lam_shadows_local_lams() {
        // `let h = \x -> x in (\h -> h arg)` — inner `h` shadows the local lambda `h` with an
        // arbitrary lambda parameter, so calling `h arg` must NOT be treated as pure.
        let shadowed_expr = Core::Let(
            vec![("h".into(), Core::Lam("x".into(), Box::new(var("x"))))],
            Box::new(Core::Lam("h".into(), Box::new(app(var("h"), var("arg"))))),
        );
        let env: HashSet<String> = ["arg".to_string()].into_iter().collect();
        let pure_globals: HashMap<String, usize> = HashMap::default();
        assert!(
            !lu_expr_is_pure(&shadowed_expr, &pure_globals, &env),
            "lu_expr_is_pure must reject Core::Lam shadowing a local_lams binder"
        );

        // Also check via `specialize_loop_unpacks` when applied to an opaque free variable `f`.
        let applied_shadowed = Core::Let(
            vec![("h".into(), Core::Lam("x".into(), Box::new(var("x"))))],
            Box::new(app(
                Core::Lam("h".into(), Box::new(app(var("h"), var("arg")))),
                var("f"),
            )),
        );
        let mut binds = vec![TopBind {
            name: "T.lamShadow".into(),
            body: make_loop_with_scrutinee(&["f", "arg"], applied_shadowed),
        }];
        let changed = specialize_loop_unpacks(&mut binds, 0);
        assert!(
            changed.is_empty(),
            "Core::Lam shadowing local_lams must NOT be peeled, got {changed:?}"
        );
    }

    #[test]
    fn specialize_loop_unpacks_rejects_byte_array_contents_prim() {
        assert!(!lu_is_pure_prim("byteArrayContents#"));
        assert!(!lu_is_pure_prim("mutableByteArrayContents#"));
        assert!(!lu_is_pure_prim("indexWord8OffAddr#"));
        assert!(lu_is_pure_prim("indexWord8Array#"));

        let go_rhs = Core::Lam(
            "k".into(),
            Box::new(Core::Case(
                Box::new(Core::Prim("==#".into(), vec![var("k"), Core::Lit(Lit::Int(0))])),
                "c0".into(),
                vec![
                    Alt::Lit(Lit::Int(1), Core::Lit(Lit::Int(0))),
                    Alt::Default(Core::Case(
                        Box::new(Core::Prim("byteArrayContents#".into(), vec![var("ba")])),
                        "addr".into(),
                        vec![Alt::Lit(
                            Lit::Int(0),
                            app(var("go"), Core::Prim("-#".into(), vec![var("k"), Core::Lit(Lit::Int(1))])),
                        )],
                    )),
                ],
            )),
        );
        let caller = Core::Lam(
            "ba".into(),
            Box::new(Core::Let(
                vec![("go".into(), go_rhs)],
                Box::new(app(var("go"), Core::Lit(Lit::Int(10)))),
            )),
        );
        let mut binds = vec![TopBind { name: "T.main".into(), body: caller }];
        let changed = specialize_loop_unpacks(&mut binds, 0);
        assert!(
            changed.is_empty(),
            "byteArrayContents# scrutinee must NOT be peeled, got {changed:?}"
        );
    }

    #[test]
    fn unpack_local_loop_con_args_unpacks_nonrec_join_point_tuple() {
        // let jp = \s r -> case r of Builtin.(,,) a b c -> a +# b +# c
        // in case x of
        //      1# -> jp s0 (Builtin.(,,) 1# 2# 3#)
        //      _  -> case y as yr of Builtin.(,,) d e f -> jp s0 yr
        let jp_rhs = Core::Lam(
            "s".into(),
            Box::new(Core::Lam(
                "r".into(),
                Box::new(Core::Case(
                    Box::new(var("r")),
                    "rb".into(),
                    vec![Alt::Con(
                        "Builtin.(,,)".into(),
                        vec!["a".into(), "b".into(), "c".into()],
                        Core::Prim(
                            "+#".into(),
                            vec![Core::Prim("+#".into(), vec![var("a"), var("b")]), var("c")],
                        ),
                    )],
                )),
            )),
        );
        let let_body = Core::Case(
            Box::new(var("x")),
            "xb".into(),
            vec![
                Alt::Lit(
                    Lit::Int(1),
                    app(
                        app(var("jp"), var("s0")),
                        Core::Con(
                            "Builtin.(,,)".into(),
                            vec![Core::Lit(Lit::Int(1)), Core::Lit(Lit::Int(2)), Core::Lit(Lit::Int(3))],
                        ),
                    ),
                ),
                Alt::Default(Core::Case(
                    Box::new(var("y")),
                    "yr".into(),
                    vec![Alt::Con(
                        "Builtin.(,,)".into(),
                        vec!["d".into(), "e".into(), "f".into()],
                        app(app(var("jp"), var("s0")), var("yr")),
                    )],
                )),
            ],
        );
        let mut binds = vec![TopBind {
            name: "T.joinUnpack".into(),
            body: Core::Lam(
                "x".into(),
                Box::new(Core::Lam(
                    "y".into(),
                    Box::new(Core::Lam(
                        "s0".into(),
                        Box::new(Core::Let(vec![("jp".into(), jp_rhs)], Box::new(let_body))),
                    )),
                )),
            ),
        }];
        let changed = unpack_local_loop_con_args(&mut binds, 0);
        assert!(changed.contains("T.joinUnpack"), "expected non-recursive join point to unpack");
        let printed = crate::core::pretty::show(&binds[0].body);
        assert!(
            !printed.contains("Builtin.(,,) 1# 2# 3#"),
            "call-site tuple construction should be eliminated:\n{printed}"
        );
    }
}



