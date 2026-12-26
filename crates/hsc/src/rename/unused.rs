//! Usage tracking for GHC 9.12.2-compatible `-Wunused-*` warnings:
//! - `-Wunused-imports`
//! - `-Wunused-top-binds`
//! - `-Wunused-local-binds`
//! - `-Wunused-matches`
//!
//! All state lives behind `Option<Box<UnusedTracker>>` on `Renamer`, so modules
//! compiled without any `-Wunused-*` flag (the default) incur zero allocation
//! and zero analysis overhead.

use std::collections::VecDeque;

use crate::diagnostic::{Warning, WarningOptions};
use crate::fx::{FxHashMap as HashMap, FxHashSet as HashSet};
use crate::rename::iface::{self, EntKind, Entity, GName};
use crate::syntax::ast::{IEItem, Import, Loc, Subs};

/// An entity identity in a specific namespace (`is_value`: value vs type).
pub(super) type EntityKey = (GName, bool);

/// A local top-level entity identity (`internal_name`, `is_value`).
pub(super) type TopNode = (String, bool);

/// Names that never produce unused-binding or unused-match warnings:
/// `_`-prefixed user names, and compiler-generated synthetic names (`$...`, `R:...`, `%`).
pub(super) fn is_ignored_name(occ: &str) -> bool {
    occ.is_empty()
        || occ.starts_with('_')
        || occ.starts_with('$')
        || occ.starts_with("R:")
        || occ.contains('%')
}

#[derive(Debug)]
enum ExplicitSpecKind {
    Single {
        name: String,
        keys: Vec<EntityKey>,
    },
    ThingAll {
        name: String,
        parent: EntityKey,
        subs: Vec<EntityKey>,
    },
    ThingSome {
        name: String,
        parent: EntityKey,
        subs: Vec<(String, EntityKey)>,
    },
    Builtin,
}

#[derive(Debug)]
struct ExplicitSpec {
    loc: Loc,
    kind: ExplicitSpecKind,
}

#[derive(Debug)]
struct TrackedImport {
    display_module: String,
    qualifier: String,
    qualified: bool,
    implicit: bool,
    explicit_empty: bool,
    loc: Loc,
    provided: HashSet<EntityKey>,
    explicit_specs: Option<Vec<ExplicitSpec>>,
    reexported_keys: HashSet<EntityKey>,
    reexported_whole: bool,
}

#[derive(Debug)]
pub(super) enum TopBindKind {
    Value,
    Type,
    DataCon,
    Field { con_name: String },
}

#[derive(Debug)]
struct TopBind {
    node: TopNode,
    display_name: String,
    kind: TopBindKind,
    loc: Loc,
}

#[derive(Debug)]
pub(super) struct LocalBinding {
    pub(super) binders: Vec<(String, String, Loc, bool)>,
    pub(super) rhs_uses: Vec<String>,
}

#[derive(Debug)]
pub(super) struct LocalGroup {
    pub(super) bindings: Vec<LocalBinding>,
    pub(super) extra_roots: Vec<String>,
}

#[derive(Debug)]
struct MatchBinder {
    unique: String,
    occ: String,
    loc: Loc,
}

pub(super) struct UnusedTracker {
    pub(super) warn_imports: bool,
    pub(super) warn_top_binds: bool,
    pub(super) warn_local_binds: bool,
    pub(super) warn_matches: bool,
    module: String,

    // --- `-Wunused-imports` ---
    imports: Vec<TrackedImport>,
    used_refs: HashSet<(EntityKey, Option<String>)>,

    // --- `-Wunused-top-binds` ---
    top_binds: Vec<TopBind>,
    top_edges: HashMap<TopNode, Vec<TopNode>>,
    top_roots: HashSet<TopNode>,
    current_top_owners: Vec<TopNode>,
    own_fields_by_label: HashMap<String, Vec<String>>,
    /// True while renaming declarations nested inside `class` or `instance` bodies.
    pub(super) in_class_or_instance: bool,

    // --- `-Wunused-local-binds` ---
    use_frames: Vec<HashSet<String>>,
    pending_lets: Vec<LocalGroup>,
    local_warnings: Vec<(Loc, String, Warning)>,

    // --- `-Wunused-matches` ---
    match_binders: Vec<MatchBinder>,
    all_local_uses: HashSet<String>,
    /// Nesting counter suppressing binder recording (quotes, patsyns, builders, rules, RecordWildCards).
    pub(super) suppress_binders: usize,
}

impl UnusedTracker {
    pub(super) fn new(module: String, warnings: &WarningOptions) -> Option<Box<Self>> {
        let warn_imports = warnings.level(Warning::UnusedImports).is_some();
        let warn_top_binds = warnings.level(Warning::UnusedTopBinds).is_some();
        let warn_local_binds = warnings.level(Warning::UnusedLocalBinds).is_some();
        let warn_matches = warnings.level(Warning::UnusedMatches).is_some();
        if !(warn_imports || warn_top_binds || warn_local_binds || warn_matches) {
            return None;
        }
        Some(Box::new(Self {
            warn_imports,
            warn_top_binds,
            warn_local_binds,
            warn_matches,
            module,
            imports: Vec::new(),
            used_refs: HashSet::default(),
            top_binds: Vec::new(),
            top_edges: HashMap::default(),
            top_roots: HashSet::default(),
            current_top_owners: Vec::new(),
            own_fields_by_label: HashMap::default(),
            in_class_or_instance: false,
            use_frames: Vec::new(),
            pending_lets: Vec::new(),
            local_warnings: Vec::new(),
            match_binders: Vec::new(),
            all_local_uses: HashSet::default(),
            suppress_binders: 0,
        }))
    }

    // ===== Import tracking =====

    pub(super) fn record_import(
        &mut self,
        imp: &Import,
        qualifier: &str,
        selected: &[Entity],
        explicit_item_entities: Option<Vec<(&IEItem, Loc, Option<Vec<Entity>>)>>,
    ) {
        if !self.warn_imports {
            return;
        }
        let mut provided = HashSet::default();
        for e in selected {
            provided.insert((e.global.clone(), e.kind.is_value()));
            for s in &e.subs {
                provided.insert((s.global.clone(), s.kind.is_value()));
            }
        }
        let explicit_empty = !imp.hiding && matches!(&imp.items, Some(items) if items.is_empty());
        let explicit_specs = explicit_item_entities.map(|items| {
            items
                .into_iter()
                .map(|(item, loc, entities)| {
                    let kind = match (item, entities) {
                        (_, None) => ExplicitSpecKind::Builtin,
                        (IEItem::Var(q) | IEItem::Pattern(q), Some(es)) => {
                            let keys = es
                                .into_iter()
                                .map(|e| (e.global, e.kind.is_value()))
                                .collect();
                            ExplicitSpecKind::Single { name: q.name.clone(), keys }
                        }
                        (IEItem::Thing { name, subs }, Some(es)) => {
                            if let Some(parent_ent) = es.first() {
                                let parent = (parent_ent.global.clone(), parent_ent.kind.is_value());
                                match subs {
                                    Subs::None => ExplicitSpecKind::Single {
                                        name: name.name.clone(),
                                        keys: es
                                            .into_iter()
                                            .map(|e| (e.global, e.kind.is_value()))
                                            .collect(),
                                    },
                                    Subs::All | Subs::AllPlus(_) => {
                                        let sub_keys = parent_ent
                                            .subs
                                            .iter()
                                            .map(|s| (s.global.clone(), s.kind.is_value()))
                                            .collect();
                                        ExplicitSpecKind::ThingAll {
                                            name: name.name.clone(),
                                            parent,
                                            subs: sub_keys,
                                        }
                                    }
                                    Subs::Some(_) => {
                                        let sub_entries = parent_ent
                                            .subs
                                            .iter()
                                            .map(|s| {
                                                (
                                                    s.occ().to_string(),
                                                    (s.global.clone(), s.kind.is_value()),
                                                )
                                            })
                                            .collect();
                                        ExplicitSpecKind::ThingSome {
                                            name: name.name.clone(),
                                            parent,
                                            subs: sub_entries,
                                        }
                                    }
                                }
                            } else {
                                ExplicitSpecKind::Builtin
                            }
                        }
                        (IEItem::Module(_), _) => ExplicitSpecKind::Builtin,
                    };
                    ExplicitSpec { loc, kind }
                })
                .collect()
        });
        let display_module = imp
            .module
            .split("_pkg_")
            .next()
            .unwrap_or(&imp.module)
            .to_string();
        self.imports.push(TrackedImport {
            display_module,
            qualifier: qualifier.to_string(),
            qualified: imp.qualified,
            implicit: imp.implicit,
            explicit_empty,
            loc: imp.loc,
            provided,
            explicit_specs,
            reexported_keys: HashSet::default(),
            reexported_whole: false,
        });
    }

    /// Records a reference to a resolved global entity (both for `-Wunused-imports`
    /// and, if it belongs to `self.module`, for `-Wunused-top-binds`).
    pub(super) fn record_global_ref(
        &mut self,
        global: &GName,
        is_value: bool,
        used_qual: Option<&str>,
    ) {
        if self.warn_imports {
            self.used_refs
                .insert(((global.clone(), is_value), used_qual.map(str::to_string)));
        }
        if self.warn_top_binds && global.module == self.module {
            self.record_top_ref((global.name.clone(), is_value));
        }
    }

    /// Records an import-only reference (e.g. a class method implemented in an `instance`
    /// declaration counts as using the import of that method, without marking a local
    /// class method as called for `-Wunused-top-binds`).
    pub(super) fn record_import_only_ref(
        &mut self,
        global: &GName,
        is_value: bool,
        used_qual: Option<&str>,
    ) {
        if self.warn_imports {
            self.used_refs
                .insert(((global.clone(), is_value), used_qual.map(str::to_string)));
        }
    }

    /// Records an implicit import-only reference whose entity only needs to be in scope
    /// (unqualified or qualified), such as data constructors required by `StandaloneDeriving`
    /// or `DerivingVia`.
    pub(super) fn record_in_scope_import_ref(&mut self, global: &GName, is_value: bool) {
        if !self.warn_imports {
            return;
        }
        let key = (global.clone(), is_value);
        if self
            .imports
            .iter()
            .any(|imp| !imp.qualified && imp.provided.contains(&key))
        {
            self.used_refs.insert((key, None));
        } else if let Some(imp) = self
            .imports
            .iter()
            .enumerate()
            .filter(|(_, imp)| imp.qualified && imp.provided.contains(&key))
            .min_by_key(|(idx, imp)| (!imp.implicit, imp.explicit_specs.is_some(), *idx))
            .map(|(_, imp)| imp)
        {
            let q = imp.qualifier.clone();
            self.used_refs.insert((key, Some(q)));
        }
    }

    /// Marks entities re-exported via `module M` in the module's export list.
    pub(super) fn record_module_reexport(&mut self, export_mod: &str, exported: &[(GName, bool)]) {
        if !self.warn_imports {
            return;
        }
        for imp in &mut self.imports {
            if imp.qualifier == export_mod {
                for key in exported {
                    if imp.provided.contains(key) {
                        imp.reexported_keys.insert(key.clone());
                    }
                }
                if imp.provided.is_empty() || !imp.reexported_keys.is_empty() {
                    imp.reexported_whole = true;
                }
            }
        }
        for key in exported {
            self.used_refs.insert((key.clone(), None));
        }
    }

    // ===== Top-level binding tracking =====

    pub(super) fn register_top_bind(
        &mut self,
        internal_name: String,
        display_name: String,
        is_value: bool,
        kind: TopBindKind,
        loc: Loc,
    ) {
        if !self.warn_top_binds || is_ignored_name(&display_name) || loc.line == 0 {
            return;
        }
        self.top_binds.push(TopBind {
            node: (internal_name, is_value),
            display_name,
            kind,
            loc,
        });
    }

    pub(super) fn set_top_owners(&mut self, owners: Vec<TopNode>) -> Vec<TopNode> {
        std::mem::replace(&mut self.current_top_owners, owners)
    }

    pub(super) fn record_top_ref(&mut self, node: TopNode) {
        if !self.warn_top_binds {
            return;
        }
        if self.current_top_owners.is_empty() {
            self.top_roots.insert(node);
        } else {
            for owner in &self.current_top_owners {
                self.top_edges
                    .entry(owner.clone())
                    .or_default()
                    .push(node.clone());
            }
        }
    }

    /// O(1) lookup for type-level string literals referencing local record fields
    /// (e.g. `OverloadedRecordDot` or `GHC.Records.getField @"foo"`).
    pub(super) fn record_field_label_ref(&mut self, label: &str) {
        if !self.warn_top_binds {
            return;
        }
        let Some(fields) = self.own_fields_by_label.get(label) else {
            return;
        };
        if self.current_top_owners.is_empty() {
            for f in fields {
                self.top_roots.insert((f.clone(), true));
            }
        } else {
            for owner in &self.current_top_owners {
                let edges = self.top_edges.entry(owner.clone()).or_default();
                for f in fields {
                    edges.push((f.clone(), true));
                }
            }
        }
    }

    pub(super) fn add_top_root(&mut self, node: TopNode) {
        if self.warn_top_binds {
            self.top_roots.insert(node);
        }
    }

    pub(super) fn add_top_edge(&mut self, from: TopNode, to: TopNode) {
        if self.warn_top_binds {
            self.top_edges.entry(from).or_default().push(to);
        }
    }

    // ===== Local binding & match tracking =====

    pub(super) fn record_match_binder(&mut self, unique: String, occ: &str, loc: Loc) {
        if !self.warn_matches
            || self.suppress_binders > 0
            || is_ignored_name(occ)
            || loc.line == 0
        {
            return;
        }
        self.match_binders.push(MatchBinder {
            unique,
            occ: occ.to_string(),
            loc,
        });
    }

    pub(super) fn record_local_use(&mut self, unique: &str) {
        if self.warn_matches {
            self.all_local_uses.insert(unique.to_string());
        }
        if self.warn_local_binds {
            if let Some(frame) = self.use_frames.last_mut() {
                frame.insert(unique.to_string());
            }
        }
    }

    pub(super) fn push_use_frame(&mut self) {
        if self.warn_local_binds {
            self.use_frames.push(HashSet::default());
        }
    }

    pub(super) fn pop_use_frame(&mut self) -> HashSet<String> {
        if self.warn_local_binds {
            self.use_frames.pop().unwrap_or_default()
        } else {
            HashSet::default()
        }
    }

    /// Moves `uses` into the enclosing use-frame via small-to-large union (zero string clones).
    pub(super) fn propagate_uses_owned(&mut self, mut uses: HashSet<String>) {
        if self.warn_local_binds {
            if let Some(parent) = self.use_frames.last_mut() {
                if uses.len() > parent.len() {
                    std::mem::swap(parent, &mut uses);
                }
                parent.extend(uses);
            }
        }
    }

    pub(super) fn pending_let_depth(&self) -> usize {
        self.pending_lets.len()
    }

    pub(super) fn use_frame_depth(&self) -> usize {
        self.use_frames.len()
    }

    pub(super) fn truncate_state(&mut self, use_depth: usize, let_depth: usize) {
        self.use_frames.truncate(use_depth);
        self.pending_lets.truncate(let_depth);
    }

    /// Pushes a local binding group whose scope extends over subsequent statements/body,
    /// opening a fresh body use-frame for it.
    pub(super) fn push_pending_let(&mut self, group: LocalGroup) {
        if self.warn_local_binds {
            self.pending_lets.push(group);
            self.use_frames.push(HashSet::default());
        }
    }

    /// Pops and checks all pending `let` groups down to `target_depth` (LIFO), propagating
    /// each group's body uses into its enclosing frame.
    pub(super) fn pop_pending_lets(&mut self, target_depth: usize) {
        if !self.warn_local_binds {
            return;
        }
        while self.pending_lets.len() > target_depth {
            let group = self.pending_lets.pop().expect("pending let");
            let body_uses = self.pop_use_frame();
            self.check_local_group(&group, &body_uses);
            self.propagate_uses_owned(body_uses);
        }
    }

    pub(super) fn check_local_group(&mut self, group: &LocalGroup, body_uses: &HashSet<String>) {
        if !self.warn_local_binds || group.bindings.is_empty() {
            return;
        }
        let mut binder_owner: HashMap<&str, usize> =
            HashMap::with_capacity_and_hasher(group.bindings.len(), Default::default());
        for (i, b) in group.bindings.iter().enumerate() {
            for (u, ..) in &b.binders {
                binder_owner.insert(u.as_str(), i);
            }
        }
        let mut live: HashSet<&str> = HashSet::default();
        let mut activated = vec![false; group.bindings.len()];
        let mut queue: VecDeque<usize> = VecDeque::new();
        if binder_owner.len() <= body_uses.len() {
            for (&u, &owner_idx) in &binder_owner {
                if body_uses.contains(u) {
                    live.insert(u);
                    if !activated[owner_idx] {
                        activated[owner_idx] = true;
                        queue.push_back(owner_idx);
                    }
                }
            }
        } else {
            for u in body_uses {
                if let Some(&owner_idx) = binder_owner.get(u.as_str()) {
                    live.insert(u.as_str());
                    if !activated[owner_idx] {
                        activated[owner_idx] = true;
                        queue.push_back(owner_idx);
                    }
                }
            }
        }
        for u in &group.extra_roots {
            if let Some(&owner_idx) = binder_owner.get(u.as_str()) {
                live.insert(u.as_str());
                if !activated[owner_idx] {
                    activated[owner_idx] = true;
                    queue.push_back(owner_idx);
                }
            }
        }
        while let Some(i) = queue.pop_front() {
            for used in &group.bindings[i].rhs_uses {
                if let Some(&owner_idx) = binder_owner.get(used.as_str()) {
                    live.insert(used.as_str());
                    if !activated[owner_idx] {
                        activated[owner_idx] = true;
                        queue.push_back(owner_idx);
                    }
                }
            }
        }
        for b in &group.bindings {
            for (u, occ, loc, ignored) in &b.binders {
                if !*ignored
                    && loc.line > 0
                    && !is_ignored_name(occ)
                    && !live.contains(u.as_str())
                {
                    self.local_warnings.push((
                        *loc,
                        format!("Defined but not used: ‘{occ}’"),
                        Warning::UnusedLocalBinds,
                    ));
                }
            }
        }
    }

    // ===== Finalization =====

    pub(super) fn finish(
        mut self,
        own: &[Entity],
        has_explicit_exports: bool,
        exports: &[Entity],
        out: &mut Vec<(Loc, String, Warning)>,
    ) {
        if self.warn_imports {
            self.finish_imports(own, out);
        }
        if self.warn_top_binds && has_explicit_exports {
            self.finish_top_binds(exports, out);
        }
        if self.warn_local_binds {
            out.extend(self.local_warnings);
        }
        if self.warn_matches {
            for mb in &self.match_binders {
                if !self.all_local_uses.contains(&mb.unique) {
                    out.push((
                        mb.loc,
                        format!("Defined but not used: ‘{}’", mb.occ),
                        Warning::UnusedMatches,
                    ));
                }
            }
        }
    }

    fn finish_imports(&self, own: &[Entity], out: &mut Vec<(Loc, String, Warning)>) {
        if self.imports.is_empty() {
            return;
        }
        let mut own_keys: HashSet<EntityKey> = HashSet::default();
        for e in own {
            own_keys.insert((e.global.clone(), e.kind.is_value()));
            for s in &e.subs {
                own_keys.insert((s.global.clone(), s.kind.is_value()));
            }
        }

        let mut attributed: Vec<HashSet<EntityKey>> = self
            .imports
            .iter()
            .map(|imp| imp.reexported_keys.clone())
            .collect();

        // GHC `bestImport` priority (lowest tuple wins):
        // 1. Implicit import (implicit Prelude)
        // 2. Whole-module or `hiding` import (`explicit_specs.is_none()`) over explicit import list
        // 3. Earlier source position (`idx`)
        let mut order: Vec<usize> = (0..self.imports.len()).collect();
        order.sort_by_key(|&idx| {
            let imp = &self.imports[idx];
            (!imp.implicit, imp.explicit_specs.is_some(), idx)
        });

        let unqual_order: Vec<usize> = order
            .iter()
            .copied()
            .filter(|&idx| !self.imports[idx].qualified)
            .collect();
        let best_unqual: Option<HashMap<&EntityKey, usize>> = (unqual_order.len() > 4).then(|| {
            let mut map: HashMap<&EntityKey, usize> = HashMap::default();
            for &idx in &unqual_order {
                for key in &self.imports[idx].provided {
                    map.entry(key).or_insert(idx);
                }
            }
            map
        });

        let mut imports_by_qual: HashMap<&str, Vec<usize>> = HashMap::default();
        for &idx in &order {
            imports_by_qual
                .entry(self.imports[idx].qualifier.as_str())
                .or_default()
                .push(idx);
        }

        for (key, used_qual) in &self.used_refs {
            let local_def = own_keys.contains(key)
                && (used_qual.is_none() || used_qual.as_deref() == Some(self.module.as_str()));
            if local_def {
                continue;
            }
            let chosen = match used_qual {
                None => match &best_unqual {
                    Some(map) => map.get(key).copied(),
                    None => unqual_order
                        .iter()
                        .copied()
                        .find(|&idx| self.imports[idx].provided.contains(key)),
                },
                Some(q) => imports_by_qual.get(q.as_str()).and_then(|idxs| {
                    idxs.iter()
                        .copied()
                        .find(|&idx| self.imports[idx].provided.contains(key))
                }),
            };
            if let Some(chosen) = chosen {
                attributed[chosen].insert(key.clone());
            }
        }

        for (idx, imp) in self.imports.iter().enumerate() {
            if imp.implicit || imp.explicit_empty {
                continue;
            }
            let used = &attributed[idx];
            let has_builtin_spec = imp.explicit_specs.as_ref().is_some_and(|specs| {
                specs
                    .iter()
                    .any(|s| matches!(s.kind, ExplicitSpecKind::Builtin))
            });
            if used.is_empty() && !imp.reexported_whole && !has_builtin_spec {
                let msg = if imp.qualified {
                    format!(
                        "The qualified import of ‘{}’ is redundant\n  except perhaps to import instances from ‘{}’\nTo import instances alone, use: import {}()",
                        imp.display_module, imp.display_module, imp.display_module
                    )
                } else {
                    format!(
                        "The import of ‘{}’ is redundant\n  except perhaps to import instances from ‘{}’\nTo import instances alone, use: import {}()",
                        imp.display_module, imp.display_module, imp.display_module
                    )
                };
                out.push((imp.loc, msg, Warning::UnusedImports));
                continue;
            }
            if let Some(specs) = &imp.explicit_specs {
                let mut unused_items: Vec<(String, Loc)> = Vec::new();
                for spec in specs {
                    match &spec.kind {
                        ExplicitSpecKind::Builtin => {}
                        ExplicitSpecKind::Single { name, keys } => {
                            if !keys.iter().any(|k| used.contains(k)) {
                                unused_items.push((name.clone(), spec.loc));
                            }
                        }
                        ExplicitSpecKind::ThingAll { name, parent, subs } => {
                            let any_used =
                                used.contains(parent) || subs.iter().any(|k| used.contains(k));
                            if !any_used {
                                unused_items.push((name.clone(), spec.loc));
                            }
                        }
                        ExplicitSpecKind::ThingSome { name, parent, subs } => {
                            let parent_used = used.contains(parent);
                            let any_sub_used = subs.iter().any(|(_, k)| used.contains(k));
                            if !parent_used && !any_sub_used {
                                unused_items.push((name.clone(), spec.loc));
                            } else {
                                for (sub_name, sub_key) in subs {
                                    if !used.contains(sub_key) {
                                        unused_items.push((sub_name.clone(), imp.loc));
                                    }
                                }
                            }
                        }
                    }
                }
                if !unused_items.is_empty() {
                    unused_items.sort_by(|a, b| a.0.cmp(&b.0));
                    unused_items.dedup_by(|a, b| a.0 == b.0);
                    let loc = if unused_items.len() == 1 && unused_items[0].1.line > 0 {
                        unused_items[0].1
                    } else {
                        imp.loc
                    };
                    let names: Vec<&str> = unused_items.iter().map(|(n, _)| n.as_str()).collect();
                    let kind = if imp.qualified {
                        "The qualified import"
                    } else {
                        "The import"
                    };
                    out.push((
                        loc,
                        format!(
                            "{kind} of ‘{}’ from module ‘{}’ is redundant",
                            names.join(", "),
                            imp.display_module
                        ),
                        Warning::UnusedImports,
                    ));
                }
            }
        }
    }

    fn finish_top_binds(&mut self, exports: &[Entity], out: &mut Vec<(Loc, String, Warning)>) {
        // Every exported entity defined in this module is a live root.
        for e in exports {
            if e.global.module == self.module {
                self.top_roots
                    .insert((e.global.name.clone(), e.kind.is_value()));
            }
            for s in &e.subs {
                if s.global.module == self.module {
                    self.top_roots
                        .insert((s.global.name.clone(), s.kind.is_value()));
                }
            }
        }

        // BFS from all roots through local top-level dependency edges.
        let mut live: HashSet<TopNode> = self.top_roots.clone();
        let mut queue: VecDeque<TopNode> = self.top_roots.iter().cloned().collect();
        while let Some(node) = queue.pop_front() {
            if let Some(neighbors) = self.top_edges.get(&node) {
                for next in neighbors {
                    if live.insert(next.clone()) {
                        queue.push_back(next.clone());
                    }
                }
            }
        }

        for bind in &self.top_binds {
            if !live.contains(&bind.node) {
                let msg = match &bind.kind {
                    TopBindKind::Value => format!("Defined but not used: ‘{}’", bind.display_name),
                    TopBindKind::Type => {
                        format!(
                            "Defined but not used: type constructor or class ‘{}’",
                            bind.display_name
                        )
                    }
                    TopBindKind::DataCon => {
                        format!("Defined but not used: data constructor ‘{}’", bind.display_name)
                    }
                    TopBindKind::Field { con_name } => format!(
                        "Defined but not used: record field of {con_name} ‘{}’",
                        bind.display_name
                    ),
                };
                out.push((bind.loc, msg, Warning::UnusedTopBinds));
            }
        }
    }
}

/// Registers all top-level bindings declared by `decls` for `-Wunused-top-binds`,
/// plus always-live deriving roots and structural edges (data -> cons/fields, class -> methods).
pub(super) fn register_top_decls(tracker: &mut UnusedTracker, decls: &[crate::syntax::ast::Decl]) {
    use crate::syntax::ast::{ConFields, Decl};
    if !tracker.warn_top_binds {
        return;
    }
    for decl in decls {
        match decl {
            Decl::Fun { name, loc, .. } => {
                tracker.register_top_bind(
                    name.clone(),
                    name.clone(),
                    true,
                    TopBindKind::Value,
                    *loc,
                );
            }
            Decl::PatBind { pat, .. } => {
                for (v, vl) in crate::rename::pat_vars(pat) {
                    tracker.register_top_bind(v.clone(), v, true, TopBindKind::Value, vl);
                }
            }
            Decl::Foreign { import: true, name, loc, .. } => {
                tracker.register_top_bind(
                    name.clone(),
                    name.clone(),
                    true,
                    TopBindKind::Value,
                    *loc,
                );
            }
            Decl::PatSyn { name, loc, .. } => {
                tracker.register_top_bind(
                    name.clone(),
                    name.clone(),
                    true,
                    TopBindKind::DataCon,
                    *loc,
                );
            }
            Decl::Data(dd) => {
                if is_ignored_name(&dd.name) {
                    continue;
                }
                let ty_node = (dd.name.clone(), false);
                tracker.register_top_bind(
                    dd.name.clone(),
                    dd.name.clone(),
                    false,
                    TopBindKind::Type,
                    dd.loc,
                );
                let has_deriving = !dd.deriving.is_empty();
                if has_deriving {
                    tracker.add_top_root(ty_node.clone());
                }
                let mut seen_fields: HashSet<String> = HashSet::default();
                for c in &dd.cons {
                    let (is_value, kind) = if dd.type_data {
                        (false, TopBindKind::Type)
                    } else {
                        (true, TopBindKind::DataCon)
                    };
                    let con_node = (c.name.clone(), is_value);
                    tracker.register_top_bind(
                        c.name.clone(),
                        c.name.clone(),
                        is_value,
                        kind,
                        c.loc,
                    );
                    tracker.add_top_edge(con_node.clone(), ty_node.clone());
                    if has_deriving {
                        tracker.add_top_root(con_node);
                    }
                    if let ConFields::Record(groups) = &c.fields {
                        for (names, _) in groups {
                            for f in names {
                                let label = iface::field_label(f).to_string();
                                let field_node = (f.clone(), true);
                                if seen_fields.insert(f.clone()) {
                                    tracker
                                        .own_fields_by_label
                                        .entry(label.clone())
                                        .or_default()
                                        .push(f.clone());
                                    tracker.register_top_bind(
                                        f.clone(),
                                        label,
                                        true,
                                        TopBindKind::Field { con_name: c.name.clone() },
                                        c.loc,
                                    );
                                }
                                tracker.add_top_edge(field_node.clone(), ty_node.clone());
                                if has_deriving {
                                    tracker.add_top_root(field_node);
                                }
                            }
                        }
                    }
                }
            }
            Decl::TypeSyn { name, loc, .. } | Decl::TypeFamily { name, loc, .. } => {
                tracker.register_top_bind(
                    name.clone(),
                    name.clone(),
                    false,
                    TopBindKind::Type,
                    *loc,
                );
            }
            Decl::Class(cd) => {
                let class_node = (cd.name.clone(), false);
                tracker.register_top_bind(
                    cd.name.clone(),
                    cd.name.clone(),
                    false,
                    TopBindKind::Type,
                    cd.loc,
                );
                for cdecl in &cd.decls {
                    match cdecl {
                        Decl::Sig { names, loc, .. } => {
                            for n in names {
                                let m_node = (n.clone(), true);
                                tracker.register_top_bind(
                                    n.clone(),
                                    n.clone(),
                                    true,
                                    TopBindKind::Value,
                                    *loc,
                                );
                                tracker.add_top_edge(m_node, class_node.clone());
                            }
                        }
                        Decl::TypeFamily { name, loc, .. } => {
                            let tf_node = (name.clone(), false);
                            tracker.register_top_bind(
                                name.clone(),
                                name.clone(),
                                false,
                                TopBindKind::Type,
                                *loc,
                            );
                            tracker.add_top_edge(tf_node, class_node.clone());
                        }
                        _ => {}
                    }
                }
            }
            _ => {}
        }
    }
}

/// Checks whether a standalone deriving head `Class (T a ...)` targets a local datatype `T`
/// and marks `T` plus its constructors and record fields as roots.
pub(super) fn mark_derived_local_datatype(
    tracker: &mut UnusedTracker,
    head: &crate::syntax::ast::Type,
    own: &[Entity],
) {
    use crate::syntax::ast::Type;
    if !tracker.warn_top_binds {
        return;
    }
    fn collect_local_tycons(ty: &Type, module: &str, out: &mut Vec<String>) {
        match ty {
            Type::Con(q, _) if q.qual.as_deref() == Some(module) => out.push(q.name.clone()),
            Type::App(a, b) | Type::Fun(a, b) | Type::Sig(a, b) => {
                collect_local_tycons(a, module, out);
                collect_local_tycons(b, module, out);
            }
            Type::List(t, _) => collect_local_tycons(t, module, out),
            Type::Tuple(ts, _) => ts.iter().for_each(|t| collect_local_tycons(t, module, out)),
            Type::Forall { body, .. } => collect_local_tycons(body, module, out),
            Type::Qual(_, body) => collect_local_tycons(body, module, out),
            _ => {}
        }
    }
    let mut tycons = Vec::new();
    collect_local_tycons(head, &tracker.module, &mut tycons);
    for tc in tycons {
        if let Some(ent) = own.iter().find(|e| e.kind == EntKind::TyCon && e.global.name == tc) {
            tracker.add_top_root((ent.global.name.clone(), false));
            for sub in &ent.subs {
                tracker.add_top_root((sub.global.name.clone(), sub.kind.is_value()));
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::rename::{Iface, RenameIndex, rename_module_with_index_full};
    use std::collections::BTreeMap;

    fn ent(kind: EntKind, module: &str, name: &str, subs: Vec<Entity>, fields: Vec<String>) -> Entity {
        Entity {
            kind,
            global: GName::new(module, name),
            subs,
            fields,
        }
    }

    fn mk_iface(module: &str, exports: Vec<Entity>) -> Iface {
        Iface {
            module: module.to_string(),
            exports,
            fixities: BTreeMap::new(),
            patsyns: BTreeMap::new(),
            no_selectors: Vec::new(),
            trust: Default::default(),
            deprecations: BTreeMap::new(),
        }
    }

    fn base_ifaces() -> BTreeMap<String, Iface> {
        let mut map = BTreeMap::new();
        let prelude = mk_iface(
            "Prelude",
            vec![
                ent(EntKind::TyCon, "GHC.Types", "Int", vec![], vec![]),
                ent(
                    EntKind::TyCon,
                    "GHC.Types",
                    "Bool",
                    vec![
                        ent(EntKind::Con, "GHC.Types", "False", vec![], vec![]),
                        ent(EntKind::Con, "GHC.Types", "True", vec![], vec![]),
                    ],
                    vec![],
                ),
                ent(
                    EntKind::TyCon,
                    "GHC.Maybe",
                    "Maybe",
                    vec![
                        ent(EntKind::Con, "GHC.Maybe", "Nothing", vec![], vec![]),
                        ent(EntKind::Con, "GHC.Maybe", "Just", vec![], vec![]),
                    ],
                    vec![],
                ),
                ent(EntKind::TyCon, "GHC.Types", "IO", vec![], vec![]),
                ent(
                    EntKind::Class,
                    "GHC.Classes",
                    "Eq",
                    vec![ent(EntKind::Method, "GHC.Classes", "==", vec![], vec![])],
                    vec![],
                ),
                ent(
                    EntKind::Class,
                    "GHC.Show",
                    "Show",
                    vec![ent(EntKind::Method, "GHC.Show", "show", vec![], vec![])],
                    vec![],
                ),
                ent(EntKind::Var, "GHC.Base", "map", vec![], vec![]),
                ent(EntKind::Var, "GHC.Base", "id", vec![], vec![]),
                ent(EntKind::Var, "GHC.Base", "pure", vec![], vec![]),
                ent(EntKind::Var, "GHC.Base", "return", vec![], vec![]),
                ent(EntKind::Var, "GHC.Base", ">>=", vec![], vec![]),
                ent(EntKind::Var, "GHC.Base", ">>", vec![], vec![]),
                ent(EntKind::Var, "GHC.Base", "otherwise", vec![], vec![]),
                ent(EntKind::Var, "GHC.Num", "+", vec![], vec![]),
                ent(EntKind::Var, "GHC.Err", "undefined", vec![], vec![]),
                ent(EntKind::Var, "System.IO", "print", vec![], vec![]),
            ],
        );
        let mod_a = mk_iface(
            "ModA",
            vec![
                ent(EntKind::Var, "ModA", "a0", vec![], vec![]),
                ent(EntKind::Var, "ModA", "a1", vec![], vec![]),
                ent(EntKind::Var, "ModA", "a2", vec![], vec![]),
                ent(EntKind::Var, "GHC.Base", "map", vec![], vec![]),
                ent(
                    EntKind::TyCon,
                    "ModA",
                    "ATy",
                    vec![
                        ent(EntKind::Con, "ModA", "AC1", vec![], vec![]),
                        ent(EntKind::Con, "ModA", "AC2", vec![], vec![]),
                    ],
                    vec![],
                ),
                ent(
                    EntKind::TyCon,
                    "ModA",
                    "RecA",
                    vec![
                        ent(
                            EntKind::Con,
                            "ModA",
                            "MkRecA",
                            vec![],
                            vec!["rf1".to_string(), "rf2".to_string()],
                        ),
                        ent(EntKind::Field, "ModA", "rf1", vec![], vec![]),
                        ent(EntKind::Field, "ModA", "rf2", vec![], vec![]),
                    ],
                    vec![],
                ),
            ],
        );
        let mod_b = mk_iface(
            "ModB",
            vec![
                ent(EntKind::Var, "ModA", "a1", vec![], vec![]),
                ent(EntKind::Var, "ModB", "b1", vec![], vec![]),
            ],
        );
        let mod_q = mk_iface(
            "ModQ",
            vec![
                ent(EntKind::Var, "ModQ", "q", vec![], vec![]),
                ent(EntKind::Var, "ModQ", "q2", vec![], vec![]),
            ],
        );
        let ghc_records = mk_iface(
            "GHC.Records",
            vec![ent(EntKind::Var, "GHC.Records", "getField", vec![], vec![])],
        );
        map.insert("Prelude".into(), prelude);
        map.insert("ModA".into(), mod_a);
        map.insert("ModB".into(), mod_b);
        map.insert("ModQ".into(), mod_q);
        map.insert("GHC.Records".into(), ghc_records);
        map
    }

    fn run_all_warnings(src: &str, flags: &[&str]) -> Vec<(u32, Warning, String)> {
        let flag_vec: Vec<String> = flags.iter().map(|s| (*s).to_string()).collect();
        let (module, exts) = crate::syntax::parse_module_source(src, &flag_vec)
            .unwrap_or_else(|e| panic!("parse failed: {e:?}"));
        let ifaces = base_ifaces();
        let index = RenameIndex::default();
        let (_, _, warnings) = rename_module_with_index_full(
            module,
            &ifaces,
            &index,
            &exts,
            false,
            &[],
            None,
            true,
            None,
        )
        .unwrap_or_else(|e| panic!("rename failed: {:?}", e.0));
        let mut out: Vec<(u32, Warning, String)> = warnings
            .into_iter()
            .map(|(loc, msg, w)| (loc.line, w, msg))
            .collect();
        out.sort_by(|a, b| a.0.cmp(&b.0).then_with(|| a.2.cmp(&b.2)));
        out
    }

    fn run_unused(src: &str, flags: &[&str]) -> Vec<(u32, Warning, String)> {
        run_all_warnings(src, flags)
            .into_iter()
            .filter(|(_, w, _)| {
                matches!(
                    w,
                    Warning::UnusedImports
                        | Warning::UnusedTopBinds
                        | Warning::UnusedLocalBinds
                        | Warning::UnusedMatches
                )
            })
            .collect()
    }

    #[test]
    fn default_flags_emit_zero_unused_warnings() {
        let src = "\
import ModA (a1, a2)
import ModB
deadTop = 1
f x = let deadLocal = 2 in 3
main = pure ()
";
        assert!(run_unused(src, &[]).is_empty());
    }

    #[test]
    fn unused_imports_whole_partial_empty_and_reexport() {
        let src = "\
module M (module ModB, main) where
import ModA (a0, a2, ATy(AC1, AC2))
import ModB
import qualified ModA as QA
import ModA ()
main = pure (a0, AC1)
";
        let w = run_unused(src, &["-Wunused-imports"]);
        assert_eq!(
            w,
            vec![
                (
                    2,
                    Warning::UnusedImports,
                    "The import of ‘AC2, a2’ from module ‘ModA’ is redundant".to_string()
                ),
                (
                    4,
                    Warning::UnusedImports,
                    "The qualified import of ‘ModA’ is redundant\n  except perhaps to import instances from ‘ModA’\nTo import instances alone, use: import ModA()".to_string()
                ),
            ]
        );
    }

    #[test]
    fn unused_imports_best_import_priority() {
        // Implicit Prelude beats explicit import of `map` from ModA.
        let src1 = "\
import ModA (map)
main = pure (map id)
";
        assert_eq!(
            run_unused(src1, &["-Wunused-imports"]),
            vec![(
                1,
                Warning::UnusedImports,
                "The import of ‘ModA’ is redundant\n  except perhaps to import instances from ‘ModA’\nTo import instances alone, use: import ModA()".to_string()
            )]
        );

        // Two whole-module imports exporting `a1`: earlier import (ModA) wins `a1`,
        // while ModB is needed for `b1`, so neither is redundant.
        let src2 = "\
import ModA
import ModB
main = pure (a1, b1)
";
        assert!(run_unused(src2, &["-Wunused-imports"]).is_empty());

        // Reversed order: ModB comes first and covers both `a1` and `b1`, so ModA is redundant.
        let src3 = "\
import ModB
import ModA
main = pure (a1, b1)
";
        assert_eq!(
            run_unused(src3, &["-Wunused-imports"]),
            vec![(
                2,
                Warning::UnusedImports,
                "The import of ‘ModA’ is redundant\n  except perhaps to import instances from ‘ModA’\nTo import instances alone, use: import ModA()".to_string()
            )]
        );

        // Whole-module import beats explicit list import even when explicit list appears first.
        let src4 = "\
import ModA (a1)
import ModB
main = pure (a1, b1)
";
        assert_eq!(
            run_unused(src4, &["-Wunused-imports"]),
            vec![(
                1,
                Warning::UnusedImports,
                "The import of ‘ModA’ is redundant\n  except perhaps to import instances from ‘ModA’\nTo import instances alone, use: import ModA()".to_string()
            )]
        );
    }

    #[test]
    fn unused_top_binds_reachability_types_fields_and_exports() {
        // Explicit `module Main where` exports everything -> no unused top binds.
        let explicit_main = "\
module Main where
dead = 1
main = pure ()
";
        assert!(run_unused(explicit_main, &["-Wunused-top-binds"]).is_empty());

        // Implicit Main exports only `main`.
        let implicit_main = "\
data UsedRec = UsedRec { usedF :: Int, deadF :: Int }
data DerivedTy = DerivedCon deriving (Eq, Show)
data DeadData = DeadCon Int
data Mark = MkMark
deadVal :: Mark
deadVal = MkMark
deadA = 1
deadB = deadA
_ignored = 2
live = usedF (UsedRec 1 2)
main = pure live
";
        let w = run_unused(implicit_main, &["-Wunused-top-binds"]);
        assert_eq!(
            w,
            vec![
                (1, Warning::UnusedTopBinds, "Defined but not used: record field of UsedRec ‘deadF’".to_string()),
                (3, Warning::UnusedTopBinds, "Defined but not used: data constructor ‘DeadCon’".to_string()),
                (3, Warning::UnusedTopBinds, "Defined but not used: type constructor or class ‘DeadData’".to_string()),
                (4, Warning::UnusedTopBinds, "Defined but not used: data constructor ‘MkMark’".to_string()),
                (6, Warning::UnusedTopBinds, "Defined but not used: ‘deadVal’".to_string()),
                (7, Warning::UnusedTopBinds, "Defined but not used: ‘deadA’".to_string()),
                (8, Warning::UnusedTopBinds, "Defined but not used: ‘deadB’".to_string()),
            ]
        );
    }

    #[test]
    fn unused_local_binds_recursion_and_nested_lets() {
        let src = "\
f =
  let dead = 1
      selfRec x = selfRec x
      mutA = mutB
      mutB = mutA
      _ok = 2
      outer = 10
  in let inner = outer
     in let a = 1
            b = a
        in (0 :: Int)
  where
    deadWhere = 99
    liveWhere = 42
main = pure (f, liveWhere)
  where
    liveWhere = 1
";
        let w = run_unused(src, &["-Wunused-local-binds"]);
        assert_eq!(
            w,
            vec![
                (2, Warning::UnusedLocalBinds, "Defined but not used: ‘dead’".to_string()),
                (3, Warning::UnusedLocalBinds, "Defined but not used: ‘selfRec’".to_string()),
                (4, Warning::UnusedLocalBinds, "Defined but not used: ‘mutA’".to_string()),
                (5, Warning::UnusedLocalBinds, "Defined but not used: ‘mutB’".to_string()),
                (8, Warning::UnusedLocalBinds, "Defined but not used: ‘inner’".to_string()),
                (9, Warning::UnusedLocalBinds, "Defined but not used: ‘a’".to_string()),
                (10, Warning::UnusedLocalBinds, "Defined but not used: ‘b’".to_string()),
                (13, Warning::UnusedLocalBinds, "Defined but not used: ‘deadWhere’".to_string()),
                (14, Warning::UnusedLocalBinds, "Defined but not used: ‘liveWhere’".to_string()),
            ]
        );
    }

    #[test]
    fn unused_matches_all_forms_and_wildcards() {
        let src = "\
{-# LANGUAGE RecordWildCards, NamedFieldPuns #-}
data Rec = Rec { f1 :: Int, f2 :: Int }
useRec (Rec { f1, .. }) = f1
f unusedArg _okArg =
  let g = \\lamUnused _lamOk ->
            case Just (1 :: Int) of
              Just caseUnused -> 0
              Nothing -> 1
      h = [ 1 | compUnused <- [1, 2 :: Int] ]
      asFn x@(Just _) = 0
      asFn Nothing = 1
  in (g, h, asFn)
main = do
  doUnused <- pure (1 :: Int)
  _doOk <- pure (2 :: Int)
  pure (f, useRec (Rec 1 2))
";
        let w = run_unused(src, &["-Wunused-matches"]);
        assert_eq!(
            w,
            vec![
                (4, Warning::UnusedMatches, "Defined but not used: ‘unusedArg’".to_string()),
                (5, Warning::UnusedMatches, "Defined but not used: ‘lamUnused’".to_string()),
                (7, Warning::UnusedMatches, "Defined but not used: ‘caseUnused’".to_string()),
                (9, Warning::UnusedMatches, "Defined but not used: ‘compUnused’".to_string()),
                (10, Warning::UnusedMatches, "Defined but not used: ‘x’".to_string()),
                (14, Warning::UnusedMatches, "Defined but not used: ‘doUnused’".to_string()),
            ]
        );
    }

    #[test]
    fn warning_flags_and_options_ghc_pragmas() {
        let src = "\
{-# OPTIONS_GHC -Wunused-binds -Wno-unused-local-binds #-}
deadTop = 1
main = let deadLocal = 2 in pure ()
";
        // `-Wunused-binds` enables top & local, then `-Wno-unused-local-binds` disables local.
        assert_eq!(
            run_unused(src, &[]),
            vec![(2, Warning::UnusedTopBinds, "Defined but not used: ‘deadTop’".to_string())]
        );

        // `-W` enables all 4; `-w` disables all.
        let src2 = "\
import ModA
deadTop = 1
f x = let deadLocal = 2 in 0
main = pure f
";
        assert_eq!(run_unused(src2, &["-W"]).len(), 4);
        assert_eq!(run_unused(src2, &["-Wextra"]).len(), 4);
        assert_eq!(run_unused(src2, &["-Wall"]).len(), 4);
        assert!(run_unused(src2, &["-Wall", "-w"]).is_empty());
    }

    #[test]
    fn blocker1_expression_quasiquotes_and_quote_pat_refs() {
        let src = "\
{-# LANGUAGE QuasiQuotes, TemplateHaskell #-}
import ModQ (q)
import qualified ModQ as MQ (q2)
import ModA (ATy(AC1))
main = pure ([q|hello|], [MQ.q2|world|], $([p| AC1 |]))
";
        let (mut m, exts) = crate::syntax::parse_module_source(src, &["-Wunused-imports".into()])
            .unwrap_or_else(|e| panic!("parse failed: {e:?}"));
        let refs = crate::th::collect_splice_refs(&mut m);
        assert!(refs.iter().any(|(qn, is_ty)| !is_ty && qn.qual.is_none() && qn.name == "q"));
        assert!(
            refs.iter()
                .any(|(qn, is_ty)| !is_ty && qn.qual.as_deref() == Some("MQ") && qn.name == "q2")
        );
        assert!(refs.iter().any(|(qn, is_ty)| !is_ty && qn.qual.is_none() && qn.name == "AC1"));

        // Simulating splice expansion erasing the quasi-quotes and splice from `main`:
        let expanded_src = "\
import ModQ (q)
import qualified ModQ as MQ (q2)
import ModA (ATy(AC1))
main = pure ()
";
        let (expanded_m, _) =
            crate::syntax::parse_module_source(expanded_src, &["-Wunused-imports".into()])
                .unwrap_or_else(|e| panic!("parse failed: {e:?}"));
        let ifaces = base_ifaces();
        let index = RenameIndex::default();
        let (_, _, warnings) = rename_module_with_index_full(
            expanded_m,
            &ifaces,
            &index,
            &exts,
            false,
            &refs,
            None,
            true,
            None,
        )
        .unwrap_or_else(|e| panic!("rename failed: {:?}", e.0));
        assert!(
            warnings.is_empty(),
            "expected zero unused-import warnings after passing splice refs, got: {warnings:?}"
        );
    }

    #[test]
    fn blocker2_module_reexport_qualified_and_paired_unqualified() {
        // Qualified re-export overlapping Prelude (`map`) -> zero warnings.
        let qual_only = "\
module M (module L) where
import qualified ModA as L
";
        assert!(run_unused(qual_only, &["-Wunused-imports"]).is_empty());

        // Qualified re-export with NoImplicitPrelude (no unqualified overlap) -> warns redundant.
        let qual_noprelude = "\
{-# LANGUAGE NoImplicitPrelude #-}
module M (module L) where
import qualified ModB as L
";
        assert_eq!(run_unused(qual_noprelude, &["-Wunused-imports"]).len(), 1);

        // Paired unqualified + qualified re-export -> neither warns.
        let paired = "\
module M (module L, main) where
import ModA (a0)
import qualified ModA as L
main = pure ()
";
        assert!(run_unused(paired, &["-Wunused-imports"]).is_empty());

        // Paired with extra unused item on unqualified import -> warns only `a2`.
        let paired_extra_unqual = "\
module M (module L, main) where
import ModA (a0, a2)
import qualified ModA as L (a0)
main = pure ()
";
        assert_eq!(
            run_unused(paired_extra_unqual, &["-Wunused-imports"]),
            vec![(
                2,
                Warning::UnusedImports,
                "The import of ‘a2’ from module ‘ModA’ is redundant".to_string()
            )]
        );

        // Paired with extra unused item on qualified import -> warns qualified `a2`.
        let paired_extra_qual = "\
module M (module L, main) where
import ModA (a0)
import qualified ModA as L (a0, a2)
main = pure ()
";
        assert_eq!(
            run_unused(paired_extra_qual, &["-Wunused-imports"]),
            vec![(
                3,
                Warning::UnusedImports,
                "The qualified import of ‘a2’ from module ‘ModA’ is redundant".to_string()
            )]
        );
    }

    #[test]
    fn blocker3_qualified_record_wildcards_and_disambiguate() {
        let src = "\
{-# LANGUAGE DisambiguateRecordFields, RecordWildCards #-}
module M (f, g, h, k) where
import qualified ModA as QA (RecA(MkRecA, rf1, rf2))
f (QA.MkRecA { rf1 = x, rf2 = y }) = (x, y)
g (QA.MkRecA { .. }) = (rf1, rf2)
h rf1 rf2 = QA.MkRecA { .. }
k x = let QA.MkRecA { .. } = x in (rf1, rf2)
";
        assert!(run_unused(src, &["-Wunused-imports"]).is_empty());

        // Split imports: field imported unqualified, constructor imported qualified.
        let split_src = "\
{-# LANGUAGE DisambiguateRecordFields #-}
module M (f) where
import ModA (RecA(rf1))
import qualified ModA as QA (RecA(MkRecA))
f (QA.MkRecA { rf1 = x }) = x
";
        assert!(run_unused(split_src, &["-Wunused-imports"]).is_empty());
    }

    #[test]
    fn blocker4_local_associated_type_family_in_instance() {
        let src = "\
{-# LANGUAGE TypeFamilies #-}
module Main (main) where
class C a where
  type AssocT a
  c :: a -> Int
instance C Int where
  type AssocT Int = Bool
  c _ = 1
main = pure (c (1 :: Int))
";
        assert!(run_unused(src, &["-Wunused-top-binds"]).is_empty());
        assert!(run_unused(src, &["-Wall"]).is_empty());
    }

    #[test]
    fn blocker5_no_duplicate_unticked_promoted_constructors_under_weverything() {
        let src = "\
{-# LANGUAGE DataKinds, KindSignatures, StandaloneKindSignatures #-}
module M (Proxy(..), K(..), T) where
data K = A
data Proxy (a :: K) = Proxy
type T :: Proxy A -> Proxy A
type T x = x
";
        let w = run_all_warnings(src, &["-Weverything"]);
        let unticked: Vec<_> = w
            .into_iter()
            .filter(|(_, warn, _)| *warn == Warning::UntickedPromotedConstructors)
            .collect();
        // `Proxy A -> Proxy A` has two unticked `A` occurrences on line 5; erased_types must NOT double them to 4.
        assert_eq!(unticked.len(), 2, "unexpected unticked warnings: {unticked:?}");
    }

    #[test]
    fn blocker6_getfield_without_overloaded_record_dot_and_large_local_group() {
        // `getField @"foo"` without `OverloadedRecordDot` must mark `foo` used and warn only `bar`.
        let src = "\
{-# LANGUAGE DataKinds, TypeApplications #-}
import GHC.Records (getField)
data R = R { foo :: Int, bar :: Int }
main = pure (getField @\"foo\" (R 1 2))
";
        assert_eq!(
            run_unused(src, &["-Wunused-top-binds", "-Wunused-imports"]),
            vec![(
                3,
                Warning::UnusedTopBinds,
                "Defined but not used: record field of R ‘bar’".to_string()
            )]
        );

        // Large chained local group (verifies O(N+E) worklist BFS).
        let mut big = String::from("main =\n  let\n    v0 = 1 :: Int\n");
        for i in 1..300 {
            big.push_str(&format!("    v{i} = v{}\n", i - 1));
        }
        big.push_str("    dead = 0 :: Int\n  in pure v299\n");
        assert_eq!(
            run_unused(&big, &["-Wunused-local-binds"]),
            vec![(
                303,
                Warning::UnusedLocalBinds,
                "Defined but not used: ‘dead’".to_string()
            )]
        );

        // Deep `do`-block of 100 `let` statements (verifies small-to-large `propagate_uses_owned`).
        let mut nested = String::from("main = do\n");
        for i in 0..100 {
            nested.push_str(&format!("  let x{i} = {i} :: Int\n"));
        }
        nested.push_str("  pure (x0, x50, x99)\n");
        let w = run_unused(&nested, &["-Wunused-local-binds"]);
        assert_eq!(w.len(), 97);
    }

    #[test]
    fn top_level_wildcard_patbind_and_mixed_ipbind_in_local_decls() {
        // `_ = helper` at top level must NOT mark `helper` live.
        let wild_top = "\
helper = 1 :: Int
_ = helper
main = pure ()
";
        assert_eq!(
            run_unused(wild_top, &["-Wunused-top-binds"]),
            vec![(
                1,
                Warning::UnusedTopBinds,
                "Defined but not used: ‘helper’".to_string()
            )]
        );

        // Mixed `Decl::IPBind` in a local `let` group must credit `y` as used.
        let ip_src = "\
{-# LANGUAGE ImplicitParams #-}
f = let y = 1 :: Int; ?x = y in ?x
main = pure f
";
        assert!(run_unused(ip_src, &["-Wunused-local-binds"]).is_empty());
    }

    #[test]
    fn type_data_constructors_unused_top_binds() {
        let src = "\
{-# LANGUAGE TypeData, DataKinds, KindSignatures #-}
type data Mode = Fast | Slow
data Proxy (a :: Mode) = Proxy
useFast :: Proxy Fast -> Int
useFast Proxy = 1
main = pure (useFast Proxy)
";
        assert_eq!(
            run_unused(src, &["-Wunused-top-binds"]),
            vec![(
                2,
                Warning::UnusedTopBinds,
                "Defined but not used: type constructor or class ‘Slow’".to_string()
            )]
        );
    }

    #[test]
    fn duplicate_record_fields_ambig_rec_upd_unused() {
        // Local DuplicateRecordFields records sharing `shared` updated via type-disambiguated
        // record update (%Ambig sentinel): neither field should be falsely flagged unused.
        let local_src = "\
{-# LANGUAGE DuplicateRecordFields #-}
data R1 = MkR1 { shared :: Int }
data R2 = MkR2 { shared :: Int }
upd1 :: R1 -> R1
upd1 r = r { shared = 1 }
upd2 :: R2 -> R2
upd2 r = r { shared = 2 }
main = pure (upd1 (MkR1 0), upd2 (MkR2 0))
";
        assert!(
            run_unused(local_src, &["-Wunused-top-binds"]).is_empty(),
            "expected no false unused-top-binds for DuplicateRecordFields %Ambig update, got: {:?}",
            run_unused(local_src, &["-Wunused-top-binds"])
        );

        // Imported DuplicateRecordFields records: updating an ambiguous field must credit
        // the import so -Wunused-imports does not falsely flag it.
        let mut ifaces = base_ifaces();
        let mod_rec_src = "\
{-# LANGUAGE DuplicateRecordFields #-}
module ModRec (RA(MkRA, shared), RB(MkRB, shared)) where
data RA = MkRA { shared :: Int }
data RB = MkRB { shared :: Int }
";
        let (mod_rec_m, mod_rec_exts) = crate::syntax::parse_module_source(mod_rec_src, &[])
            .unwrap_or_else(|e| panic!("parse ModRec failed: {e:?}"));
        let (_, mod_rec_iface, _) = rename_module_with_index_full(
            mod_rec_m,
            &ifaces,
            &RenameIndex::from_ifaces(&ifaces),
            &mod_rec_exts,
            false,
            &[],
            None,
            false,
            None,
        )
        .unwrap_or_else(|e| panic!("rename ModRec failed: {:?}", e.0));
        ifaces.insert("ModRec".into(), mod_rec_iface);
        let imp_src = "\
{-# LANGUAGE DuplicateRecordFields #-}
import ModRec (RA(MkRA, shared), RB(shared))
upd :: RA -> RA
upd r = r { shared = 1 }
main = pure (upd (MkRA 0))
";
        let (module, exts) = crate::syntax::parse_module_source(imp_src, &["-Wunused-imports".into()])
            .unwrap_or_else(|e| panic!("parse failed: {e:?}"));
        let index = RenameIndex::from_ifaces(&ifaces);
        let (_, _, warnings) = rename_module_with_index_full(
            module,
            &ifaces,
            &index,
            &exts,
            false,
            &[],
            None,
            true,
            None,
        )
        .unwrap_or_else(|e| panic!("rename failed: {:?}", e.0));
        assert!(
            warnings.is_empty(),
            "expected zero unused-imports warnings for %Ambig record update, got: {warnings:?}"
        );
    }

    #[test]
    fn standalone_deriving_and_deriving_via_credit_constructor_imports() {
        let mut ifaces = base_ifaces();
        let cs_cons = vec![
            ent(EntKind::Con, "ModStackInternal", "EmptyCallStack", vec![], vec![]),
            ent(EntKind::Con, "ModStackInternal", "PushCallStack", vec![], vec![]),
            ent(EntKind::Con, "ModStackInternal", "FreezeCallStack", vec![], vec![]),
        ];
        let srcloc = ent(
            EntKind::TyCon,
            "ModStackInternal",
            "SrcLoc",
            vec![ent(EntKind::Con, "ModStackInternal", "SrcLoc", vec![], vec![])],
            vec![],
        );
        ifaces.insert(
            "ModStack".into(),
            mk_iface(
                "ModStack",
                vec![
                    ent(EntKind::TyCon, "ModStackInternal", "CallStack", vec![], vec![]),
                    srcloc.clone(),
                    ent(EntKind::Var, "ModStack", "prettyCallStack", vec![], vec![]),
                ],
            ),
        );
        ifaces.insert(
            "ModStackTypes".into(),
            mk_iface(
                "ModStackTypes",
                vec![
                    ent(EntKind::TyCon, "ModStackInternal", "CallStack", cs_cons, vec![]),
                    srcloc,
                ],
            ),
        );
        ifaces.insert(
            "ModData".into(),
            mk_iface(
                "ModData",
                vec![ent(EntKind::Class, "ModData", "Data", vec![], vec![])],
            ),
        );
        let index = RenameIndex::from_ifaces(&ifaces);
        let run = |src: &str| -> Vec<(u32, Warning, String)> {
            let (module, exts) = crate::syntax::parse_module_source(src, &["-Wunused-imports".into()])
                .unwrap_or_else(|e| panic!("parse failed: {e:?}"));
            let (_, _, warnings) = rename_module_with_index_full(
                module, &ifaces, &index, &exts, false, &[], None, true, None,
            )
            .unwrap_or_else(|e| panic!("rename failed: {:?}", e.0));
            warnings
                .into_iter()
                .filter(|(_, _, w)| *w == Warning::UnusedImports)
                .map(|(loc, msg, w)| (loc.line, w, msg))
                .collect()
        };

        // 1. SBV pattern: abstract type from ModStack + constructors from ModStackTypes.
        let sbv_src = "\
{-# LANGUAGE StandaloneDeriving #-}
import ModStack
import ModStackTypes
import qualified ModData as G
deriving instance G.Data CallStack
deriving instance G.Data SrcLoc
main = pure prettyCallStack
";
        assert!(
            run(sbv_src).is_empty(),
            "expected zero unused-imports warnings for StandaloneDeriving split import, got: {:?}",
            run(sbv_src)
        );

        // 2. Qualified constructor import.
        let qual_src = "\
{-# LANGUAGE StandaloneDeriving #-}
import ModStack
import qualified ModStackTypes as ST
import qualified ModData as G
deriving instance G.Data CallStack
main = pure prettyCallStack
";
        assert!(
            run(qual_src).is_empty(),
            "expected zero unused-imports warnings for qualified constructor import, got: {:?}",
            run(qual_src)
        );

        // 3. Explicit constructor list import.
        let explicit_src = "\
{-# LANGUAGE StandaloneDeriving #-}
import ModStack
import ModStackTypes (CallStack(EmptyCallStack, PushCallStack, FreezeCallStack))
import qualified ModData as G
deriving instance G.Data CallStack
main = pure prettyCallStack
";
        assert!(
            run(explicit_src).is_empty(),
            "expected zero unused-imports warnings for explicit constructor import, got: {:?}",
            run(explicit_src)
        );

        // 4. `deriving anyclass instance` does not require constructors: ModStackTypes is redundant.
        let anyclass_src = "\
{-# LANGUAGE DeriveAnyClass, DerivingStrategies, StandaloneDeriving #-}
import ModStack
import ModStackTypes
import qualified ModData as G
deriving anyclass instance G.Data CallStack
main = pure prettyCallStack
";
        assert_eq!(
            run(anyclass_src).len(),
            1,
            "expected ModStackTypes to be warned redundant under deriving anyclass"
        );

        // 5. Type argument (not derived head TyCon) does not credit constructors.
        let arg_only_src = "\
{-# LANGUAGE StandaloneDeriving #-}
import ModStack
import ModStackTypes
import qualified ModData as G
data Box a = MkBox a
deriving instance G.Data (Box CallStack)
main = pure (MkBox, prettyCallStack)
";
        assert_eq!(
            run(arg_only_src).len(),
            1,
            "expected ModStackTypes to be warned redundant when CallStack is only a type arg"
        );

        // 6. DerivingVia on a data/newtype declaration credits via-type constructors.
        let via_src = "\
{-# LANGUAGE DerivingVia #-}
import ModStack
import ModStackTypes (CallStack(EmptyCallStack, PushCallStack, FreezeCallStack))
import qualified ModData as G
newtype Wrapped = MkWrapped CallStack deriving G.Data via CallStack
main = pure (MkWrapped, prettyCallStack)
";
        assert!(
            run(via_src).is_empty(),
            "expected zero unused-imports warnings for DerivingVia constructor import, got: {:?}",
            run(via_src)
        );
    }
}


