//! The simplifier: local rewrites applied to every binding for a few rounds, until none applies.
//!
//! - A non-recursive local binding used exactly once, outside any lambda in its scope, moves to
//!   its use (no work is duplicated); an unused one is dropped.
//! - A small non-recursive global function applied to enough arguments is inlined: a copy with
//!   fresh binders replaces the call, and beta reduction binds the arguments.
//! - `(\x -> b) a` binds `a` to `x` (substituting a variable or number, otherwise as a let).
//! - A case of a constructor application, a literal, or a global known to be a nullary
//!   constructor (`otherwise`) selects its alternative.
//! - `case tagToEnum# e of {True -> ..; False -> ..}` becomes a case on the `Int#` itself.
//!
//! Every rewrite relies on the binders of a body being unique: bodies where they are not (some
//! matcher alternatives clone them) are left alone, to rule out capture.

use std::collections::VecDeque;

use crate::fx::{FxHashMap as HashMap, FxHashSet as HashSet};

use super::{Alt, Core, Lit, TopBind};

/// The simplifier's size limits and effort, by optimisation level (`crate::core::opt_level`).
#[derive(Clone, Copy, Debug)]
struct Tuning {
    /// The largest body (in nodes, under its parameters) of a global function that is inlined.
    inline_size: usize,
    /// The same for a function with an (active) INLINE pragma: GHC inlines those whatever their
    /// size; this bounds the code a pragma can multiply (an inlined body is simplified again, so
    /// INLINE functions calling INLINE functions compound).
    inline_pragma_size: usize,
    /// The rounds of rewriting of one binding.
    rounds: usize,
    /// The calls inlined into one binding in one round.
    inline_budget: usize,
    /// Static-argument specialisation: the largest function specialised, the specialisations
    /// of one function and of the program.
    spec_size: usize,
    spec_per_fn: usize,
    spec_total: usize,
    /// The largest outer case body copied to each result of an inner case (see
    /// `push_small_case`), and the larger limit when pushing into <= 2 results saturates a call
    /// to the outer case binder (`foldl'` over `eftIntFB`: no PAP, no indirect `hsc_apply`).
    push_size: usize,
    push_call_size: usize,
}

const O1: Tuning = Tuning {
    inline_size: 40,
    inline_pragma_size: 120,
    rounds: 8,
    inline_budget: 64,
    spec_size: 115,
    spec_per_fn: 12,
    spec_total: 320,
    push_size: 30,
    push_call_size: 90,
};

const O2: Tuning = Tuning {
    inline_size: 80,
    inline_pragma_size: 200,
    rounds: 12,
    inline_budget: 128,
    spec_size: 160,
    spec_per_fn: 16,
    spec_total: 640,
    push_size: 45,
    push_call_size: 135,
};

fn tuning() -> Tuning {
    if super::opt_level() >= 2 { O2 } else { O1 }
}

/// Primitives that evaluate all their arguments first: an argument that would be a thunk is
/// evaluated in place instead.
const STRICT_PRIMS: &[&str] = &[
    "+#", "-#", "*#", "quotInt#", "remInt#", "andI#", "orI#", "xorI#", "notI#", "negateInt#",
    "==#", "/=#", "<#", "<=#", ">#", ">=#", "uncheckedIShiftL#", "uncheckedIShiftRA#",
    "uncheckedIShiftRL#", "tagToEnum#", "eqChar#", "neChar#", "ltChar#", "leChar#", "gtChar#",
    "geChar#", "ord#", "chr#", "plusWord#", "minusWord#", "timesWord#", "and#", "or#", "xor#",
    "eqWord#", "neWord#", "ltWord#", "leWord#", "gtWord#", "geWord#", "uncheckedShiftL#",
    "uncheckedShiftRL#", "not#", "int2Word#", "word2Int#", "+##", "-##", "*##", "/##", "==##", "/=##", "<##", "<=##", ">##", ">=##",
    "sqrtDouble#", "negateDouble#", "fabsDouble#", "int2Double#", "double2Int#", "word2Double#",
    "plusFloat#", "minusFloat#", "timesFloat#", "divideFloat#", "eqFloat#", "neFloat#", "ltFloat#",
    "leFloat#", "gtFloat#", "geFloat#", "sqrtFloat#", "negateFloat#", "fabsFloat#", "int2Float#",
    "float2Int#", "word2Float#",
];

/// Primitives that are pure (no IO side effects, do not observe/mutate mutable state) and
/// unconditionally force all of their arguments left-to-right before returning or failing.
fn is_strict_prim(p: &str) -> bool {
    STRICT_PRIMS.contains(&p)
        || matches!(
            p,
            "quotRemInt#"
                | "quotWord#"
                | "remWord#"
                | "quotRemWord#"
                | "quotRemWord2#"
                | "addIntC#"
                | "subIntC#"
                | "timesInt2#"
                | "addWordC#"
                | "subWordC#"
                | "plusWord2#"
                | "timesWord2#"
                | "float2Double#"
                | "double2Float#"
                | "expDouble#"
                | "logDouble#"
                | "sinDouble#"
                | "cosDouble#"
                | "tanDouble#"
                | "asinDouble#"
                | "acosDouble#"
                | "atanDouble#"
                | "sinhDouble#"
                | "coshDouble#"
                | "tanhDouble#"
                | "asinhDouble#"
                | "acoshDouble#"
                | "atanhDouble#"
                | "**##"
                | "expFloat#"
                | "logFloat#"
                | "sinFloat#"
                | "cosFloat#"
                | "tanFloat#"
                | "asinFloat#"
                | "acosFloat#"
                | "atanFloat#"
                | "sinhFloat#"
                | "coshFloat#"
                | "tanhFloat#"
                | "asinhFloat#"
                | "acoshFloat#"
                | "atanhFloat#"
                | "powerFloat#"
                | "decodeDouble_Int64#"
                | "decodeFloat_Int#"
                | "clz#"
                | "clz8#"
                | "clz16#"
                | "clz32#"
                | "clz64#"
                | "ctz#"
                | "ctz8#"
                | "ctz16#"
                | "ctz32#"
                | "ctz64#"
                | "popCnt#"
                | "popCnt8#"
                | "popCnt16#"
                | "popCnt32#"
                | "popCnt64#"
                | "byteSwap#"
                | "byteSwap16#"
                | "byteSwap32#"
                | "byteSwap64#"
                | "bitReverse#"
                | "bitReverse8#"
                | "bitReverse16#"
                | "bitReverse32#"
                | "bitReverse64#"
                | "narrow8Int#"
                | "narrow16Int#"
                | "narrow32Int#"
                | "narrow8Word#"
                | "narrow16Word#"
                | "narrow32Word#"
                | "intToInt8#"
                | "int8ToInt#"
                | "word8ToInt8#"
                | "int8ToInt8#"
                | "int8ToWord8#"
                | "wordToWord8#"
                | "word8ToWord#"
                | "word8ToWord8#"
                | "word8ToInt#"
                | "intToWord8#"
                | "intToInt16#"
                | "int16ToInt#"
                | "word16ToInt16#"
                | "int16ToInt16#"
                | "int16ToWord16#"
                | "wordToWord16#"
                | "word16ToWord#"
                | "word16ToWord16#"
                | "word16ToInt#"
                | "intToWord16#"
                | "intToInt32#"
                | "int32ToInt#"
                | "word32ToInt32#"
                | "int32ToInt32#"
                | "int32ToWord32#"
                | "wordToWord32#"
                | "word32ToWord#"
                | "word32ToWord32#"
                | "word32ToInt#"
                | "intToWord32#"
                | "intToInt64#"
                | "int64ToInt#"
                | "word64ToInt64#"
                | "int64ToInt64#"
                | "int64ToWord64#"
                | "wordToWord64#"
                | "word64ToWord#"
                | "word64ToWord64#"
                | "word64ToInt#"
                | "int64ToWord#"
                | "nullAddr#"
                | "plusAddr#"
                | "minusAddr#"
                | "remAddr#"
                | "addr2Int#"
                | "int2Addr#"
                | "eqAddr#"
                | "neAddr#"
                | "ltAddr#"
                | "leAddr#"
                | "gtAddr#"
                | "geAddr#"
                | "sizeofArray#"
                | "sizeofSmallArray#"
                | "sizeofByteArray#"
                | "byteArrayContents#"
                | "compareByteArrays#"
        )
        || (p.starts_with("index")
            && (p.ends_with("Array#")
                || p.ends_with("OffAddr#")
                || (p.ends_with('#') && (p.contains("ArrayAs") || p.contains("OffAddrAs")))))
        || crate::interp::prims_ghc::sized_alias(p).is_some()
}

/// The fresh-name counter, kept across passes so that names made in one are not made again.
static FRESH: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);

const TRUE: &str = "GHC.Types.True";
const FALSE: &str = "GHC.Types.False";

/// Keeps only bindings reachable from `roots`, preserving rewrite rules whose LHS head is
/// reachable (along with their RHS dependencies), INLINE/NOINLINE markers for reachable targets,
/// and constructor wrappers for constructors constructed or matched in reachable bindings.
pub(crate) fn prune_reachable(binds: Vec<TopBind>, roots: &[&str]) -> Vec<TopBind> {
    use crate::fx::FxHashMap;

    fn collect_refs<'a>(e: &'a Core, out: &mut Vec<&'a str>) {
        match e {
            Core::Var(v) => out.push(v.as_str()),
            Core::Lit(_) | Core::Fail(_) => {}
            Core::App(f, a) => {
                collect_refs(f, out);
                collect_refs(a, out);
            }
            Core::Lam(_, b) => collect_refs(b, out),
            Core::Let(bs, body) => {
                for (_, r) in bs {
                    collect_refs(r, out);
                }
                collect_refs(body, out);
            }
            Core::Case(s, _, alts) => {
                collect_refs(s, out);
                for a in alts {
                    match a {
                        Alt::Con(c, _, b) => {
                            out.push(c.as_str());
                            collect_refs(b, out);
                        }
                        Alt::Lit(_, b) | Alt::Default(b) => collect_refs(b, out),
                    }
                }
            }
            Core::Con(c, args) => {
                out.push(c.as_str());
                for a in args {
                    collect_refs(a, out);
                }
            }
            Core::Prim(_, args) => {
                for a in args {
                    collect_refs(a, out);
                }
            }
        }
    }

    let n = binds.len();
    let mut index: FxHashMap<&str, usize> = FxHashMap::with_capacity_and_hasher(n, Default::default());
    let mut inline_by_target: FxHashMap<&str, Vec<usize>> = FxHashMap::default();
    for (i, b) in binds.iter().enumerate() {
        index.insert(b.name.as_str(), i);
        if let Some((target, _, _)) = inline_marker_parts(&b.name) {
            inline_by_target.entry(target).or_default().push(i);
        }
    }
    let mut rules_by_head: FxHashMap<String, Vec<usize>> = FxHashMap::default();
    for r in extract_rules(&binds) {
        if let Some(&ri) = index.get(r.name.as_str()) {
            rules_by_head.entry(r.head).or_default().push(ri);
        }
    }
    let mut builtin_rhs_by_head: FxHashMap<String, Vec<String>> = FxHashMap::default();
    for r in builtin_rules() {
        let mut refs = Vec::new();
        collect_refs(&r.rhs, &mut refs);
        let entry = builtin_rhs_by_head.entry(r.head).or_default();
        for name in refs {
            entry.push(name.to_string());
        }
    }

    let mut keep = vec![false; n];
    let mut work: Vec<usize> = Vec::with_capacity(roots.len() * 4);
    for r in roots {
        if let Some(&i) = index.get(*r) {
            if !keep[i] {
                keep[i] = true;
                work.push(i);
            }
        }
    }
    let mut refs: Vec<&str> = Vec::new();
    while let Some(i) = work.pop() {
        let bname = binds[i].name.as_str();
        refs.clear();
        collect_refs(&binds[i].body, &mut refs);
        for name in &refs {
            if let Some(&j) = index.get(*name) {
                if !keep[j] {
                    keep[j] = true;
                    work.push(j);
                }
            }
        }
        if let Some(ris) = rules_by_head.get(bname) {
            for &ri in ris {
                if !keep[ri] {
                    keep[ri] = true;
                    work.push(ri);
                }
            }
        }
        if let Some(brefs) = builtin_rhs_by_head.get(bname) {
            for name in brefs {
                if let Some(&j) = index.get(name.as_str()) {
                    if !keep[j] {
                        keep[j] = true;
                        work.push(j);
                    }
                }
            }
        }
        if let Some(mis) = inline_by_target.get(bname) {
            for &mi in mis {
                keep[mi] = true;
            }
        }
    }
    binds.into_iter().enumerate().filter(|(i, _)| keep[*i]).map(|(_, b)| b).collect()
}

pub fn simplify(binds: &mut Vec<TopBind>) {
    simplify_with_mode(binds, false);
}

pub fn simplify_whole_program(binds: &mut Vec<TopBind>) {
    simplify_with_mode(binds, true);
}

fn simplify_with_mode(binds: &mut Vec<TopBind>, whole_program: bool) {
    let prog = std::env::var_os("HSC_PROGRESS").is_some();
    let mut t0 = std::time::Instant::now();
    let step = |label: &str, binds: &[TopBind], t0: &mut std::time::Instant| {
        if prog {
            eprintln!("  simplify {label}: {:.3}s ({} binds)", t0.elapsed().as_secs_f64(), binds.len());
            *t0 = std::time::Instant::now();
        }
    };
    // Before inlining, while a constant built from literals is still a call of the function
    // that builds it (`mkRegex "..."`). HSC_NO_FLOAT: without it (to compare).
    if whole_program && std::env::var_os("HSC_NO_FLOAT").is_none() {
        let n = float_closed_constants(binds);
        if std::env::var_os("HSC_DEBUG_FLOAT").is_some() {
            eprintln!("float: {n} constants floated");
        }
        step("float_closed_constants", binds, &mut t0);
    }
    let mut float_budget = usize::MAX;
    float_closed_dicts(binds, 0, &mut float_budget);
    step("float_closed_dicts0", binds, &mut t0);
    tie_dict_builder_knots(binds);
    step("tie_dict_builder_knots0", binds, &mut t0);
    expand_closed_dict_apps(binds, 0);
    step("expand_closed_dict_apps0", binds, &mut t0);
    float_con_fields(binds, 0, &mut float_budget);
    step("float_con_fields0", binds, &mut t0);
    // The rewrite rules, taken before any pass changes their sides, and the functions they
    // mention, which are not inlined while rules may still need to see them (phases 2 and 1).
    // HSC_NO_RULES: without them (to compare, or to rule them out).
    let enabled = std::env::var_os("HSC_NO_RULES").is_none();
    let mut rules = if enabled { Rules::new(extract_rules(binds)) } else { Rules { by_head: HashMap::default(), protected: HashSet::default(), inlines: HashMap::default() } };
    let pragmas = std::env::var_os("HSC_NO_INLINE_PRAGMAS").is_none();
    if pragmas {
        rules.inlines = extract_inlines(binds);
    }
    // Strict constructor fields (`data T = C !Int`): inferred once from the untouched constructor
    // wrapper bindings so `Core::Case` knows unpacked strict fields are already in WHNF.
    let strict_cons = extract_strict_cons(binds);
    let dict_spec = whole_program && std::env::var_os("HSC_NO_DICT_SPEC").is_none();
    let groups = if dict_spec { function_groups(binds) } else { DictGroups::default() };
    // The passes are GHC's phases 2, 1 and 0: the second inlines the bodies the first
    // simplified; the last cleans up after the calls by value.
    step("setup", binds, &mut t0);
    pass_full(binds, 2, &rules, &strict_cons, whole_program);
    step("pass2", binds, &mut t0);
    pass_full(binds, 1, &rules, &strict_cons, whole_program);
    step("pass1", binds, &mut t0);
    float_closed_dicts(binds, 1, &mut float_budget);
    tie_dict_builder_knots(binds);
    expand_closed_dict_apps(binds, 0);
    float_con_fields(binds, 1, &mut float_budget);
    step("post_pass1_dicts", binds, &mut t0);
    // The INLINE pragmas the dictionaries expanded since have taken from their instances.
    if pragmas {
        rules.inlines = extract_inlines(binds);
    }
    // Overloaded functions called at known dictionaries get a copy for those dictionaries
    // (GHC's specialiser): the copy's dictionaries are then built once, and its methods known.
    // After phases 2 and 1, which reduce the dictionaries passed on to globals (an instance's
    // `$fApplicativeStateT_2 (case $fMonadIO of ..) $fMonadIO`) and have inlined the small
    // overloaded functions (copying before them slows `wordfreq` and `interp`).
    // HSC_NO_DICT_SPEC: without it (to compare); HSC_DEBUG_DICT_SPEC: the copies made.
    if dict_spec {
        let copied = specialise_dict_rounds(binds, &mut rules, &groups, 2);
        // GHC specialises before its phases 2 and 1, so a copy still meets their rules: e.g. a
        // copied `and [f i | i <- [0 .. n - 1]]` (`eqArray` at `Array Int s`) fuses into a loop
        // through enumeration rules active only in phase 2. Copies made here, after those phases,
        // are simplified in them too (only the bindings the rounds made or changed).
        // HSC_NO_SPEC_PHASES: without it (to compare).
        if !copied.is_empty() && std::env::var_os("HSC_NO_SPEC_PHASES").is_none() {
            pass(binds, 2, &rules, &strict_cons, Some(&copied));
            pass(binds, 1, &rules, &strict_cons, Some(&copied));
            // Simplifying specialised copies and their floated dicts can reduce dictionary
            // projections and expose nested dictionary constructors / knots (`D:Monad` inside
            // `$fMonadStateReaderT`): float, expand, and untie them before phase 0.
            let after_spec = binds.len();
            let mut moved = usize::MAX;
            float_closed_dicts(binds, 200, &mut moved);
            tie_dict_builder_knots(binds);
            for sub in 0..3u32 {
                let before = binds.len();
                expand_closed_dict_apps(binds, after_spec);
                float_con_fields(binds, 200 + sub, &mut moved);
                if binds.len() == before {
                    break;
                }
            }
            if pragmas {
                rules.inlines = extract_inlines(binds);
            }
            if binds.len() > after_spec {
                let mut post_changed = copied;
                for b in &binds[after_spec..] {
                    if !is_rule_binding(&b.name) {
                        post_changed.insert(b.name.clone());
                    }
                }
                pass(binds, 1, &rules, &strict_cons, Some(&post_changed));
            }
        }
    }
    step("dict_spec", binds, &mut t0);
    specialise_static_args(binds, &rules, false);
    step("specialise_static_args1", binds, &mut t0);
    call_by_value(binds);
    step("call_by_value1", binds, &mut t0);
    let pre_pass0_aliases: HashMap<String, String> = if whole_program {
        binds
            .iter()
            .filter_map(|b| match &b.body {
                Core::Var(v) => Some((b.name.clone(), v.clone())),
                _ => None,
            })
            .collect()
    } else {
        HashMap::default()
    };
    pass_full(binds, 0, &rules, &strict_cons, whole_program);
    step("pass0", binds, &mut t0);
    if whole_program {
        // Bindings that simplified to a bare variable alias (`g = h`) during `pass0` (e.g.
        // floated dictionary methods `dict1_0%f1_3 = f20_1`) were not yet in `aliases` when
        // callers earlier in `binds` were simplified. Re-simplify callers of newly-exposed
        // small/INLINE aliases so they inline before post-pass0 eta-expansion and specialization.
        let new_alias_callers = callers_of_new_small_aliases(binds, &rules, &pre_pass0_aliases, None);
        if !new_alias_callers.is_empty() {
            pass(binds, 0, &rules, &strict_cons, Some(&new_alias_callers));
            step("pass0_new_aliases", binds, &mut t0);
        }
    }
    // Fusion in phase 0 makes local loops: their calls by value, and a clean-up of the
    // bindings that changed.
    // Loops made in phase 0 (`eftIntFB` inlined into a fused consumer) take their extra
    // parameters too (an IO loop its state token), in that clean-up. Up to two rounds handle
    // accumulator + state-token loops such as `foldM` over `[1..n]`.
    for r in 0..2 {
        let mut changed = if std::env::var_os("HSC_NO_ETA").is_none() { eta_expand(binds, None, &rules) } else { HashSet::default() };
        step(&format!("post_spec_eta{r}"), binds, &mut t0);
        changed.extend(call_by_value(binds));
        step(&format!("post_spec_cbv{r}"), binds, &mut t0);
        if changed.is_empty() {
            break;
        }
        pass(binds, 0, &rules, &strict_cons, Some(&changed));
        step(&format!("post_spec_pass{r}({})", changed.len()), binds, &mut t0);
    }
    // A second specialization pass catches higher-order/dictionary calls exposed by phase-0
    // inlining (e.g. `fromListWith` -> `insertWithKey`), wrappers newly eta-expanded above, and
    // rule-headed combinators (`elem`, `any`, `all`, `map`, `filter`, `lookup`, ...) whose rewrite
    // rules have already had their chance to fire in phases 2, 1, and 0.
    let post_spec = specialise_static_args(binds, &rules, true);
    step(&format!("post_spec_static({})", post_spec.len()), binds, &mut t0);
    if !post_spec.is_empty() {
        let mut clean = post_spec;
        clean.extend(call_by_value(binds));
        pass(binds, 0, &rules, &strict_cons, Some(&clean));
        step(&format!("post_spec_clean1({})", clean.len()), binds, &mut t0);
        let mut clean2 = if std::env::var_os("HSC_NO_ETA").is_none() {
            eta_expand(binds, Some(&clean), &rules)
        } else {
            HashSet::default()
        };
        clean2.extend(call_by_value(binds));
        if !clean2.is_empty() {
            pass(binds, 0, &rules, &strict_cons, Some(&clean2));
        }
        step(&format!("post_spec_clean2({})", clean2.len()), binds, &mut t0);
    }
    // Whole-program caller-strict product-result analysis: when every caller of a non-escaping
    // constructor-returning function strictly evaluates field `i` of the returned constructor,
    // evaluate field `i` before constructing the result (eliminating inner thunks such as
    // `State.Strict` computations returning `(a, s)` whose callers always force `a`).
    if whole_program {
        if std::env::var_os("HSC_NO_ETA").is_none() {
            let no_rules = Rules {
                by_head: HashMap::default(),
                protected: HashSet::default(),
                inlines: rules.inlines.clone(),
            };
            // Post-phase-0 whole-program eta-expansion: surviving INLINE wrappers and
            // small non-escaping over-applied functions (e.g. monadic IO/StateT/ReaderT/ParsecT/
            // Builder helpers) can now take their extra parameters without interfering with
            // source-arity inlining or rewrite rules.
            let show_progress = std::env::var_os("HSC_PROGRESS").is_some();
            let mut prev_changed: Option<HashSet<String>> = None;
            let mut all_eta_changed: HashSet<String> = HashSet::default();
            for r in 0..2 {
                let mut eta_changed = eta_expand_ex(binds, prev_changed.as_ref(), &rules, true);
                eta_changed.extend(global_call_arity_eta_expand(binds));
                if eta_changed.is_empty() {
                    break;
                }
                if show_progress {
                    eprintln!("    post_spec_eta round {r}: {} changed", eta_changed.len());
                }
                all_eta_changed.extend(eta_changed.iter().cloned());
                pass(binds, 0, &no_rules, &strict_cons, Some(&eta_changed));
                prev_changed = Some(eta_changed);
            }
            if !all_eta_changed.is_empty() {
                let eta_callers = callers_of_new_small_aliases(binds, &no_rules, &HashMap::default(), Some(&all_eta_changed));
                if !eta_callers.is_empty() {
                    pass(binds, 0, &no_rules, &strict_cons, Some(&eta_callers));
                }
                let cbv = call_by_value(binds);
                if !cbv.is_empty() {
                    pass(binds, 0, &no_rules, &strict_cons, Some(&cbv));
                }
            }
            step("post_spec_eta", binds, &mut t0);
        }
        if std::env::var_os("HSC_NO_FLOAT").is_none() {
            float_closed_dicts(binds, 300, &mut float_budget);
            float_closed_con_trees(binds);
        }
        let strict_res_changed = caller_strict_result_fields(binds, &strict_cons);
        if !strict_res_changed.is_empty() {
            let no_rules = Rules {
                by_head: HashMap::default(),
                protected: HashSet::default(),
                inlines: rules.inlines.clone(),
            };
            pass(binds, 0, &no_rules, &strict_cons, Some(&strict_res_changed));
        }
    }
    // Caller-WHNF parameter analysis and speculation of cheap total primitive arguments at call
    // sites (whole-program mode analyzes non-escaping top-level functions too; package mode analyzes
    // local `let`-bound functions only).
    step("post_pass0_and_strict_res", binds, &mut t0);
    let (global_whnf, local_whnf, spec_changed) =
        caller_whnf_speculate(binds, &strict_cons, whole_program);
    step("caller_whnf_speculate", binds, &mut t0);
    if !spec_changed.is_empty() || !global_whnf.is_empty() || !local_whnf.is_empty() {
        let mut to_clean = spec_changed;
        to_clean.extend(global_whnf.keys().cloned());
        to_clean.extend(local_whnf.keys().cloned());
        let no_rules = Rules {
            by_head: HashMap::default(),
            protected: HashSet::default(),
            inlines: rules.inlines.clone(),
        };
        pass_with_whnf(
            binds,
            0,
            &no_rules,
            &strict_cons,
            Some(&to_clean),
            &global_whnf,
            &local_whnf,
            false,
            false,
        );
        step("caller_whnf_clean", binds, &mut t0);
    }
    let int_changed = super::opt::elim_redundant_int_checks(binds);
    step("elim_redundant_int_checks", binds, &mut t0);
    if !int_changed.is_empty() {
        let no_rules = Rules {
            by_head: HashMap::default(),
            protected: HashSet::default(),
            inlines: rules.inlines.clone(),
        };
        pass(binds, 0, &no_rules, &strict_cons, Some(&int_changed));
        step("post_int_checks_clean", binds, &mut t0);
    }
    // CorePrep magic expansion: `GHC.Magic.runRW#` and `GHC.Magic.lazy` carry `NOINLINE` only to
    // prevent floating and premature strictness/speculation. Now that all floating, strictness,
    // and speculation passes are complete, expand them inline so `unsafeDupablePerformIO`/`runST`/
    // `withForeignPtr` beta-reduce without allocating closures, state pairs, or thunks.
    if whole_program {
        let magic_changed = inline_magic_coreprep(binds);
        if !magic_changed.is_empty() {
            let no_rules = Rules {
                by_head: HashMap::default(),
                protected: HashSet::default(),
                inlines: rules.inlines.clone(),
            };
            pass(binds, 0, &no_rules, &strict_cons, Some(&magic_changed));
            // Small inlinable functions that just lost `runRW#`/`lazy` (e.g. `runST`,
            // `unsafeDupablePerformIO`, `nextChar`) can now inline cleanly into their callers,
            // including callers that were themselves in `magic_changed`.
            let tune = tuning();
            let small_magic: HashSet<&str> = binds
                .iter()
                .filter(|b| {
                    if !magic_changed.contains(&b.name)
                        || lambdas(&b.body).0 == 0
                        || mentions(&b.body, &b.name)
                    {
                        return false;
                    }
                    let limit = match no_rules.inlines.get(&b.name) {
                        Some((false, _, _)) => return false,
                        Some((true, act, _)) if !act.active(0) => return false,
                        Some((true, _, _)) => tune.inline_pragma_size,
                        None => tune.inline_size,
                    };
                    size(&b.body, limit + 1) <= limit
                })
                .map(|b| b.name.as_str())
                .collect();
            if !small_magic.is_empty() {
                let mut callers: HashSet<String> = HashSet::default();
                for b in binds.iter() {
                    if !is_rule_binding(&b.name) && mentions_any(&b.body, &small_magic) {
                        callers.insert(b.name.clone());
                    }
                }
                if !callers.is_empty() {
                    pass(binds, 0, &no_rules, &strict_cons, Some(&callers));
                }
            }
            step("inline_magic_coreprep", binds, &mut t0);
        }
    }
    // `oneShot` was kept as a marker (see `into_one_shot`); it is the identity.
    // In whole-program mode, `GHC.Magic.noinline` has finished blocking inlining and is stripped
    // here (as in GHC's CorePrep) so it imposes zero runtime overhead.
    for b in binds.iter_mut() {
        strip_one_shot(&mut b.body);
        if whole_program && b.name != MAGIC_NOINLINE {
            strip_magic_noinline(&mut b.body);
        }
    }
}

static LAST_STRICT_CONS: std::sync::Mutex<Option<HashMap<String, Vec<bool>>>> =
    std::sync::Mutex::new(None);

/// Identifies constructors whose wrapper binding forces one or more fields before building the
/// `Core::Con` (`\c0..ck -> case c_i of _ -> ... -> Con(name, [c0..ck])`).
pub(crate) fn extract_strict_cons(binds: &[TopBind]) -> HashMap<String, Vec<bool>> {
    let mut out = HashMap::default();
    for b in binds {
        let mut params = Vec::new();
        let mut cur = &b.body;
        while let Core::Lam(p, inner) = cur {
            params.push(p.as_str());
            cur = inner;
        }
        if params.is_empty() {
            continue;
        }
        let mut forced = HashSet::default();
        let mut alias: HashMap<&str, &str> = HashMap::default();
        while let Core::Case(s, binder, alts) = cur {
            let (Core::Var(v), [Alt::Default(next)]) = (&**s, &alts[..]) else { break };
            let orig = alias.get(v.as_str()).copied().unwrap_or(v.as_str());
            forced.insert(orig);
            if !binder.is_empty() {
                alias.insert(binder.as_str(), orig);
            }
            cur = next;
        }
        if forced.is_empty() {
            continue;
        }
        let Core::Con(con, args) = cur else { continue };
        if con != &b.name || args.len() != params.len() {
            continue;
        }
        if args.iter().zip(&params).all(|(a, &p)| {
            matches!(a, Core::Var(v) if alias.get(v.as_str()).copied().unwrap_or(v.as_str()) == p)
        }) {
            let flags: Vec<bool> = params.iter().map(|p| forced.contains(p)).collect();
            if flags.iter().any(|&f| f) {
                out.insert(b.name.clone(), flags);
            }
        }
    }
    if let Ok(mut guard) = LAST_STRICT_CONS.lock() {
        *guard = Some(out.clone());
    }
    out
}

/// Specialises small self-recursive top-level higher-order functions (e.g. `dropWhile`, `break`,
/// `span`, `filter`) on static global function arguments (`dropWhile isSpace` → `dropWhile$spec`),
/// turning indirect `hsc_apply` calls into direct calls (or inlined bodies) and shrinking recursive
/// thunk captures.
fn specialise_static_args(
    binds: &mut Vec<TopBind>,
    rules: &Rules,
    allow_rule_heads: bool,
) -> HashSet<String> {
    let Tuning { spec_size, spec_per_fn, spec_total, .. } = tuning();

    let top_globals: HashSet<String> = binds.iter().map(|b| b.name.clone()).collect();
    let mut global_fns: HashSet<String> = HashSet::default();
    let mut known_dicts: HashSet<String> = HashSet::default();
    for b in binds.iter() {
        if is_rule_binding(&b.name) {
            continue;
        }
        if value_arity(&b.body) > 0 {
            global_fns.insert(b.name.clone());
        }
        if is_dict_rhs(&b.body) {
            known_dicts.insert(b.name.clone());
        }
    }
    loop {
        let mut added = false;
        for b in binds.iter() {
            if !is_rule_binding(&b.name) {
                if let Core::Var(v) = &b.body {
                    if known_dicts.contains(v) && known_dicts.insert(b.name.clone()) {
                        added = true;
                    }
                }
            }
        }
        if !added {
            break;
        }
    }

    #[derive(Clone, Copy, PartialEq, Eq)]
    enum StaticKind {
        Fn,
        Dict,
    }

    enum CandKind {
        Direct,
        LocalLoop {
            go_arity: usize,
            /// For each outer param index `i`, the `go` param indices that receive `ps[i]` at
            /// every initial call in the wrapper body and pass it unchanged across all self-calls.
            go_param_map: Vec<Vec<usize>>,
        },
    }

    struct Cand {
        arity: usize,
        static_pos: Vec<Option<StaticKind>>,
        kind: CandKind,
        body: Core,
    }

    fn dict_case_mentions(e: &Core, var: &str) -> bool {
        match e {
            Core::Var(_) | Core::Lit(_) | Core::Fail(_) => false,
            Core::App(f, a) => dict_case_mentions(f, var) || dict_case_mentions(a, var),
            Core::Lam(x, b) => x != var && dict_case_mentions(b, var),
            Core::Let(bs, body) => {
                if bs.iter().any(|(n, _)| n == var) {
                    return false;
                }
                bs.iter().any(|(_, r)| dict_case_mentions(r, var)) || dict_case_mentions(body, var)
            }
            Core::Case(s, b, alts) => {
                let direct = matches!(s.as_ref(), Core::Var(v) if v == var)
                    && alts.iter().any(|a| matches!(a, Alt::Con(k, _, _) if is_dict_con(k)));
                if direct || dict_case_mentions(s, var) {
                    return true;
                }
                if b == var {
                    return false;
                }
                alts.iter().any(|a| match a {
                    Alt::Con(_, xs, body) => !xs.iter().any(|x| x == var) && dict_case_mentions(body, var),
                    Alt::Lit(_, body) | Alt::Default(body) => dict_case_mentions(body, var),
                })
            }
            Core::Con(_, args) | Core::Prim(_, args) => args.iter().any(|a| dict_case_mentions(a, var)),
        }
    }

    fn is_closed_wrt_globals(e: &Core, globals: &HashSet<String>, bound: &mut HashSet<String>) -> bool {
        match e {
            Core::Var(v) => bound.contains(v) || globals.contains(v),
            Core::Lit(_) | Core::Fail(_) => true,
            Core::App(f, a) => {
                is_closed_wrt_globals(f, globals, bound) && is_closed_wrt_globals(a, globals, bound)
            }
            Core::Lam(x, b) => {
                let inserted = bound.insert(x.clone());
                let ok = is_closed_wrt_globals(b, globals, bound);
                if inserted {
                    bound.remove(x);
                }
                ok
            }
            Core::Let(bs, body) => {
                let mut added = Vec::new();
                for (n, _) in bs {
                    if bound.insert(n.clone()) {
                        added.push(n.clone());
                    }
                }
                let ok = bs.iter().all(|(_, r)| is_closed_wrt_globals(r, globals, bound))
                    && is_closed_wrt_globals(body, globals, bound);
                for n in added {
                    bound.remove(&n);
                }
                ok
            }
            Core::Case(s, b, alts) => {
                if !is_closed_wrt_globals(s, globals, bound) {
                    return false;
                }
                let b_ins = bound.insert(b.clone());
                let ok = alts.iter().all(|a| match a {
                    Alt::Con(_, xs, body) => {
                        let mut added = Vec::new();
                        for x in xs {
                            if bound.insert(x.clone()) {
                                added.push(x.clone());
                            }
                        }
                        let r = is_closed_wrt_globals(body, globals, bound);
                        for x in added {
                            bound.remove(&x);
                        }
                        r
                    }
                    Alt::Lit(_, body) | Alt::Default(body) => is_closed_wrt_globals(body, globals, bound),
                });
                if b_ins {
                    bound.remove(b);
                }
                ok
            }
            Core::Con(_, args) | Core::Prim(_, args) => {
                args.iter().all(|a| is_closed_wrt_globals(a, globals, bound))
            }
        }
    }

    fn collect_self_calls(e: &Core, f: &str, out: &mut Vec<Option<Vec<Option<String>>>>) {
        match e {
            Core::Var(v) => {
                if v == f {
                    out.push(None);
                }
            }
            Core::Lit(_) | Core::Fail(_) => {}
            Core::App(..) => {
                let mut args = Vec::new();
                let mut head = e;
                while let Core::App(g, a) = head {
                    args.push(&**a);
                    head = g;
                }
                args.reverse();
                match head {
                    Core::Var(v) if v == f => {
                        let call = args
                            .iter()
                            .map(|a| match a {
                                Core::Var(x) => Some(x.clone()),
                                _ => None,
                            })
                            .collect();
                        out.push(Some(call));
                    }
                    other => collect_self_calls(other, f, out),
                }
                for a in args {
                    collect_self_calls(a, f, out);
                }
            }
            Core::Lam(_, b) => collect_self_calls(b, f, out),
            Core::Let(bs, body) => {
                for (_, r) in bs {
                    collect_self_calls(r, f, out);
                }
                collect_self_calls(body, f, out);
            }
            Core::Case(s, _, alts) => {
                collect_self_calls(s, f, out);
                for a in alts {
                    match a {
                        Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => collect_self_calls(b, f, out),
                    }
                }
            }
            Core::Con(_, args) | Core::Prim(_, args) => {
                for a in args {
                    collect_self_calls(a, f, out);
                }
            }
        }
    }

    let classify = |body: &Core, var: &str| -> Option<StaticKind> {
        if dict_case_mentions(body, var) {
            Some(StaticKind::Dict)
        } else if app_head_mentions(body, var) {
            Some(StaticKind::Fn)
        } else {
            None
        }
    };

    let mut cands: HashMap<String, Cand> = HashMap::default();
    for b in binds.iter() {
        if is_rule_binding(&b.name) || (!allow_rule_heads && rules.by_head.contains_key(&b.name)) {
            continue;
        }
        let (ps, inner) = params(&b.body);
        if ps.len() < 2 || size(&b.body, spec_size + 1) > spec_size {
            continue;
        }
        if mentions(inner, &b.name) {
            let mut self_calls = Vec::new();
            collect_self_calls(inner, &b.name, &mut self_calls);
            if self_calls.is_empty() || self_calls.iter().any(|c| c.is_none()) {
                continue;
            }
            let calls: Vec<Vec<Option<String>>> = self_calls.into_iter().flatten().collect();
            if calls.iter().any(|c| c.len() < ps.len()) {
                continue;
            }
            let static_pos: Vec<Option<StaticKind>> = ps
                .iter()
                .enumerate()
                .map(|(i, p)| {
                    if calls.iter().all(|c| matches!(c.get(i), Some(Some(v)) if v == p)) {
                        classify(inner, p)
                    } else {
                        None
                    }
                })
                .collect();
            if static_pos.iter().any(|s| s.is_some()) && static_pos.iter().any(|s| s.is_none()) {
                cands.insert(
                    b.name.clone(),
                    Cand { arity: ps.len(), static_pos, kind: CandKind::Direct, body: b.body.clone() },
                );
            }
        } else if let Core::Let(bs, let_body) = inner {
            if bs.len() != 1 {
                continue;
            }
            let (go_name, go_rhs) = &bs[0];
            let (qs, go_body) = params(go_rhs);
            if qs.is_empty() || !mentions(go_body, go_name) {
                continue;
            }
            let mut go_self_calls = Vec::new();
            collect_self_calls(go_body, go_name, &mut go_self_calls);
            let mut go_init_calls = Vec::new();
            collect_self_calls(let_body, go_name, &mut go_init_calls);
            if go_self_calls.is_empty()
                || go_init_calls.is_empty()
                || go_self_calls.iter().any(|c| c.is_none())
                || go_init_calls.iter().any(|c| c.is_none())
            {
                continue;
            }
            let self_calls: Vec<Vec<Option<String>>> = go_self_calls.into_iter().flatten().collect();
            let init_calls: Vec<Vec<Option<String>>> = go_init_calls.into_iter().flatten().collect();
            if self_calls.iter().any(|c| c.len() < qs.len())
                || init_calls.iter().any(|c| c.len() < qs.len())
            {
                continue;
            }
            let mut go_param_map: Vec<Vec<usize>> = vec![Vec::new(); ps.len()];
            let mut static_pos: Vec<Option<StaticKind>> = vec![None; ps.len()];
            for (j, q) in qs.iter().enumerate() {
                if !self_calls.iter().all(|c| matches!(c.get(j), Some(Some(v)) if v == q)) {
                    continue;
                }
                let Some(Some(init_var)) = init_calls[0].get(j) else { continue };
                if !init_calls.iter().all(|c| matches!(c.get(j), Some(Some(v)) if v == init_var)) {
                    continue;
                }
                if let Some(i) = ps.iter().position(|p| p == init_var) {
                    go_param_map[i].push(j);
                    if let Some(k) = classify(go_body, q) {
                        static_pos[i] = match (static_pos[i], k) {
                            (Some(StaticKind::Dict), _) | (_, StaticKind::Dict) => Some(StaticKind::Dict),
                            _ => Some(StaticKind::Fn),
                        };
                    }
                }
            }
            // Also catch outer static params captured directly inside `go_body` (not passed to `go`).
            for (i, p) in ps.iter().enumerate() {
                if static_pos[i].is_none() && !qs.iter().any(|q| q == p) {
                    if let Some(k) = classify(go_body, p) {
                        static_pos[i] = Some(k);
                    }
                }
            }
            if static_pos.iter().any(|s| s.is_some()) && static_pos.iter().any(|s| s.is_none()) {
                cands.insert(
                    b.name.clone(),
                    Cand {
                        arity: ps.len(),
                        static_pos,
                        kind: CandKind::LocalLoop { go_arity: qs.len(), go_param_map },
                        body: b.body.clone(),
                    },
                );
            }
        }
    }
    if cands.is_empty() {
        return HashSet::default();
    }

    fn rewrite_self(c: &mut Core, old_f: &str, new_f: &str, dropped: &[Option<String>]) {
        let is_call = {
            let mut h = &*c;
            while let Core::App(g, _) = h {
                h = g;
            }
            matches!(c, Core::App(..)) && matches!(h, Core::Var(v) if v == old_f)
        };
        if is_call {
            let mut args = Vec::new();
            let mut cur = take(c);
            while let Core::App(g, a) = cur {
                args.push(*a);
                cur = *g;
            }
            args.reverse();
            let mut e = Core::Var(new_f.to_string());
            for (i, mut a) in args.into_iter().enumerate() {
                if dropped.get(i).is_some_and(|k| k.is_some()) {
                    continue;
                }
                rewrite_self(&mut a, old_f, new_f, dropped);
                e = Core::App(Box::new(e), Box::new(a));
            }
            *c = e;
            return;
        }
        match c {
            Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
            Core::App(g, a) => {
                rewrite_self(g, old_f, new_f, dropped);
                rewrite_self(a, old_f, new_f, dropped);
            }
            Core::Lam(_, b) => rewrite_self(b, old_f, new_f, dropped),
            Core::Let(bs, body) => {
                for (_, r) in bs {
                    rewrite_self(r, old_f, new_f, dropped);
                }
                rewrite_self(body, old_f, new_f, dropped);
            }
            Core::Case(s, _, alts) => {
                rewrite_self(s, old_f, new_f, dropped);
                for a in alts {
                    match a {
                        Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => rewrite_self(b, old_f, new_f, dropped),
                    }
                }
            }
            Core::Con(_, args) | Core::Prim(_, args) => {
                for a in args {
                    rewrite_self(a, old_f, new_f, dropped);
                }
            }
        }
    }

    enum SpecArg {
        Global(String),
        ClosedLam(Core, String),
    }

    type SpecKey = (String, Vec<Option<String>>);

    fn match_call(
        c: &Core,
        cur_bind: &str,
        cands: &HashMap<String, Cand>,
        top_globals: &HashSet<String>,
        global_fns: &HashSet<String>,
        known_dicts: &HashSet<String>,
    ) -> Option<(String, Vec<Option<SpecArg>>, Vec<Option<String>>, bool)> {
        if !matches!(c, Core::App(..)) {
            return None;
        }
        let mut arg_refs: Vec<&Core> = Vec::new();
        let mut head = c;
        while let Core::App(g, a) = head {
            arg_refs.push(a);
            head = g;
        }
        let Core::Var(f) = head else { return None };
        if f == cur_bind {
            return None;
        }
        let cand = cands.get(f.as_str())?;
        arg_refs.reverse();
        let nargs = arg_refs.len();
        let mut spec_entries: Vec<Option<SpecArg>> = Vec::with_capacity(cand.arity);
        let mut has_dict = false;
        for i in 0..cand.arity {
            let entry = if i < nargs {
                match cand.static_pos[i] {
                    Some(StaticKind::Dict) => match arg_refs[i] {
                        Core::Var(g) if g != f && known_dicts.contains(g.as_str()) => {
                            has_dict = true;
                            Some(SpecArg::Global(g.clone()))
                        }
                        _ => None,
                    },
                    Some(StaticKind::Fn) => match arg_refs[i] {
                        Core::Var(g) if g != f && global_fns.contains(g.as_str()) => {
                            Some(SpecArg::Global(g.clone()))
                        }
                        lam @ Core::Lam(..)
                            if size(lam, 33) <= 32
                                && is_closed_wrt_globals(lam, top_globals, &mut HashSet::default()) =>
                        {
                            Some(SpecArg::ClosedLam(lam.clone(), format!("{lam:?}")))
                        }
                        _ => None,
                    },
                    None => None,
                }
            } else {
                None
            };
            spec_entries.push(entry);
        }
        if !spec_entries.iter().any(|s| s.is_some()) || !spec_entries.iter().any(|s| s.is_none()) {
            return None;
        }
        let key_args: Vec<Option<String>> = spec_entries
            .iter()
            .map(|e| match e {
                Some(SpecArg::Global(g)) => Some(format!("G:{g}")),
                Some(SpecArg::ClosedLam(_, k)) => Some(format!("L:{k}")),
                None => None,
            })
            .collect();
        Some((f.clone(), spec_entries, key_args, has_dict))
    }

    // Pre-scan call sites to rank (function, static-args) keys by call-site frequency so hot
    // combinators (e.g. `elem $fEqChar`) win the specialisation budget over one-off cold calls.
    #[allow(clippy::too_many_arguments)]
    fn count_calls(
        c: &Core,
        cur_bind: &str,
        cands: &HashMap<String, Cand>,
        top_globals: &HashSet<String>,
        global_fns: &HashSet<String>,
        known_dicts: &HashSet<String>,
        counts: &mut HashMap<SpecKey, (usize, bool, usize)>,
        order: &mut usize,
    ) {
        if let Some((f_name, _, key_args, has_dict)) =
            match_call(c, cur_bind, cands, top_globals, global_fns, known_dicts)
        {
            let drop_mask: Vec<bool> = key_args.iter().map(|k| k.is_some()).collect();
            let key = (f_name, key_args);
            counts
                .entry(key)
                .and_modify(|(cnt, hd, _)| {
                    *cnt += 1;
                    *hd |= has_dict;
                })
                .or_insert_with(|| {
                    let ord = *order;
                    *order += 1;
                    (1, has_dict, ord)
                });
            let mut arg_refs: Vec<&Core> = Vec::new();
            let mut cur = c;
            while let Core::App(g, a) = cur {
                arg_refs.push(a);
                cur = g;
            }
            arg_refs.reverse();
            for (i, a) in arg_refs.into_iter().enumerate() {
                if !drop_mask.get(i).copied().unwrap_or(false) {
                    count_calls(a, cur_bind, cands, top_globals, global_fns, known_dicts, counts, order);
                }
            }
            return;
        }
        match c {
            Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
            Core::App(f, a) => {
                count_calls(f, cur_bind, cands, top_globals, global_fns, known_dicts, counts, order);
                count_calls(a, cur_bind, cands, top_globals, global_fns, known_dicts, counts, order);
            }
            Core::Lam(_, b) => {
                count_calls(b, cur_bind, cands, top_globals, global_fns, known_dicts, counts, order);
            }
            Core::Let(bs, body) => {
                for (_, r) in bs {
                    count_calls(r, cur_bind, cands, top_globals, global_fns, known_dicts, counts, order);
                }
                count_calls(body, cur_bind, cands, top_globals, global_fns, known_dicts, counts, order);
            }
            Core::Case(s, _, alts) => {
                count_calls(s, cur_bind, cands, top_globals, global_fns, known_dicts, counts, order);
                for a in alts {
                    match a {
                        Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => {
                            count_calls(b, cur_bind, cands, top_globals, global_fns, known_dicts, counts, order);
                        }
                    }
                }
            }
            Core::Con(_, args) | Core::Prim(_, args) => {
                for a in args {
                    count_calls(a, cur_bind, cands, top_globals, global_fns, known_dicts, counts, order);
                }
            }
        }
    }

    let mut counts: HashMap<SpecKey, (usize, bool, usize)> = HashMap::default();
    let mut order = 0usize;
    for b in binds.iter().rev() {
        if is_rule_binding(&b.name) {
            continue;
        }
        count_calls(&b.body, &b.name, &cands, &top_globals, &global_fns, &known_dicts, &mut counts, &mut order);
    }
    if counts.is_empty() {
        return HashSet::default();
    }
    let mut ranked: Vec<(SpecKey, usize, bool, usize)> = counts
        .into_iter()
        .map(|(k, (cnt, hd, ord))| (k, cnt, hd, ord))
        .collect();
    ranked.sort_by(|a, b| b.1.cmp(&a.1).then_with(|| b.2.cmp(&a.2)).then_with(|| a.3.cmp(&b.3)));
    let mut allowed: HashSet<SpecKey> = HashSet::default();
    let mut per_fn_selected: HashMap<String, usize> = HashMap::default();
    let debug_spec = std::env::var_os("HSC_DEBUG_SPEC").is_some();
    for (key, cnt, hd, _) in ranked {
        if allowed.len() >= spec_total {
            break;
        }
        let fn_cnt = per_fn_selected.entry(key.0.clone()).or_default();
        if *fn_cnt >= spec_per_fn {
            continue;
        }
        *fn_cnt += 1;
        if debug_spec {
            eprintln!(
                "spec(post={allow_rule_heads}): {} {:?} (calls={cnt}, dict={hd})",
                key.0, key.1
            );
        }
        allowed.insert(key);
    }
    if allowed.is_empty() {
        return HashSet::default();
    }

    struct SpecCtx<'a> {
        cands: &'a HashMap<String, Cand>,
        top_globals: &'a HashSet<String>,
        global_fns: &'a HashSet<String>,
        known_dicts: &'a HashSet<String>,
        allowed: &'a HashSet<SpecKey>,
        created: HashMap<SpecKey, String>,
        closed_lams: HashMap<String, String>,
        new_binds: Vec<TopBind>,
        changed: HashSet<String>,
        fresh: u64,
    }

    impl SpecCtx<'_> {
        fn visit(&mut self, c: &mut Core, cur_bind: &str) {
            if let Some((f_name, spec_entries, key_args, _)) = match_call(
                c,
                cur_bind,
                self.cands,
                self.top_globals,
                self.global_fns,
                self.known_dicts,
            ) {
                let key = (f_name.clone(), key_args);
                if self.allowed.contains(&key) {
                    let cand = &self.cands[f_name.as_str()];
                    let spec_name = if let Some(existing) = self.created.get(&key) {
                        existing.clone()
                    } else {
                        // Materialize any closed lambda args as deduplicated top-level helpers.
                        let spec_args: Vec<Option<String>> = spec_entries
                            .into_iter()
                            .map(|e| match e {
                                Some(SpecArg::Global(g)) => Some(g),
                                Some(SpecArg::ClosedLam(mut lam, k)) => {
                                    if let Some(existing_lam) = self.closed_lams.get(&k) {
                                        Some(existing_lam.clone())
                                    } else {
                                        self.fresh += 1;
                                        let lname = format!("{f_name}$lam${}", self.fresh);
                                        freshen(&mut lam, &format!("~sl{}", self.fresh), &mut HashMap::default());
                                        self.closed_lams.insert(k, lname.clone());
                                        self.new_binds.push(TopBind { name: lname.clone(), body: lam });
                                        Some(lname)
                                    }
                                }
                                None => None,
                            })
                            .collect();
                        self.fresh += 1;
                        let sname = format!("{f_name}$spec${}", self.fresh);
                        let mut lams = Vec::new();
                        let mut inner = cand.body.clone();
                        loop {
                            if one_shot_lambda(&inner).is_some() {
                                let Core::App(_, lam) = inner else { unreachable!() };
                                inner = *lam;
                            }
                            match inner {
                                Core::Lam(x, b) => {
                                    lams.push(x);
                                    inner = *b;
                                }
                                other => {
                                    inner = other;
                                    break;
                                }
                            }
                        }
                        let mut fmap = HashMap::default();
                        freshen(&mut inner, &format!("~sp{}", self.fresh), &mut fmap);
                        for (p, g) in lams.iter().zip(&spec_args) {
                            if let Some(g) = g {
                                subst(&mut inner, p, &Core::Var(g.clone()));
                            }
                        }
                        match &cand.kind {
                            CandKind::Direct => {
                                rewrite_self(&mut inner, &f_name, &sname, &spec_args);
                            }
                            CandKind::LocalLoop { go_arity, go_param_map } => {
                                let mut go_dropped: Vec<Option<String>> = vec![None; *go_arity];
                                for (i, g) in spec_args.iter().enumerate() {
                                    if let Some(g) = g {
                                        for &j in &go_param_map[i] {
                                            go_dropped[j] = Some(g.clone());
                                        }
                                    }
                                }
                                if go_dropped.iter().any(|x| x.is_some())
                                    && go_dropped.iter().any(|x| x.is_none())
                                {
                                    if let Core::Let(bs, let_body) = &mut inner {
                                        if bs.len() == 1 {
                                            let go_freshened = bs[0].0.clone();
                                            let mut go_lams = Vec::new();
                                            let mut go_inner = take(&mut bs[0].1);
                                            loop {
                                                if one_shot_lambda(&go_inner).is_some() {
                                                    let Core::App(_, lam) = go_inner else { unreachable!() };
                                                    go_inner = *lam;
                                                }
                                                match go_inner {
                                                    Core::Lam(x, b) => {
                                                        go_lams.push(x);
                                                        go_inner = *b;
                                                    }
                                                    other => {
                                                        go_inner = other;
                                                        break;
                                                    }
                                                }
                                            }
                                            for (q, g) in go_lams.iter().zip(&go_dropped) {
                                                if let Some(g) = g {
                                                    subst(&mut go_inner, q, &Core::Var(g.clone()));
                                                }
                                            }
                                            rewrite_self(&mut go_inner, &go_freshened, &go_freshened, &go_dropped);
                                            for (q, g) in go_lams.into_iter().zip(&go_dropped).rev() {
                                                if g.is_none() {
                                                    go_inner = Core::Lam(q, Box::new(go_inner));
                                                }
                                            }
                                            bs[0].1 = go_inner;
                                            rewrite_self(let_body, &go_freshened, &go_freshened, &go_dropped);
                                        }
                                    }
                                }
                            }
                        }
                        for (p, g) in lams.into_iter().zip(&spec_args).rev() {
                            if g.is_none() {
                                inner = Core::Lam(p, Box::new(inner));
                            }
                        }
                        self.created.insert(key.clone(), sname.clone());
                        self.new_binds.push(TopBind { name: sname.clone(), body: inner });
                        sname
                    };
                    let drop_mask: Vec<bool> = key.1.iter().map(|k| k.is_some()).collect();
                    let mut args = Vec::new();
                    let mut cur = take(c);
                    while let Core::App(g, a) = cur {
                        args.push(*a);
                        cur = *g;
                    }
                    args.reverse();
                    let mut e = Core::Var(spec_name);
                    for (i, mut a) in args.into_iter().enumerate() {
                        if drop_mask.get(i).copied().unwrap_or(false) {
                            continue;
                        }
                        self.visit(&mut a, cur_bind);
                        e = Core::App(Box::new(e), Box::new(a));
                    }
                    *c = e;
                    self.changed.insert(cur_bind.to_string());
                    return;
                }
            }
            match c {
                Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
                Core::App(f, a) => {
                    self.visit(f, cur_bind);
                    self.visit(a, cur_bind);
                }
                Core::Lam(_, b) => self.visit(b, cur_bind),
                Core::Let(bs, body) => {
                    for (_, r) in bs {
                        self.visit(r, cur_bind);
                    }
                    self.visit(body, cur_bind);
                }
                Core::Case(s, _, alts) => {
                    self.visit(s, cur_bind);
                    for a in alts {
                        match a {
                            Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => self.visit(b, cur_bind),
                        }
                    }
                }
                Core::Con(_, args) | Core::Prim(_, args) => {
                    for a in args {
                        self.visit(a, cur_bind);
                    }
                }
            }
        }
    }

    let mut ctx = SpecCtx {
        cands: &cands,
        top_globals: &top_globals,
        global_fns: &global_fns,
        known_dicts: &known_dicts,
        allowed: &allowed,
        created: HashMap::default(),
        closed_lams: HashMap::default(),
        new_binds: Vec::new(),
        changed: HashSet::default(),
        fresh: FRESH.load(std::sync::atomic::Ordering::Relaxed),
    };
    for b in binds.iter_mut().rev() {
        if is_rule_binding(&b.name) {
            continue;
        }
        let name = b.name.clone();
        ctx.visit(&mut b.body, &name);
    }
    FRESH.store(ctx.fresh, std::sync::atomic::Ordering::Relaxed);
    for b in &ctx.new_binds {
        ctx.changed.insert(b.name.clone());
    }
    binds.extend(ctx.new_binds);
    ctx.changed
}

thread_local! {
    /// The overloaded globals whose type says they are functions (see `set_function_valued`).
    static FUNCTION_VALUED: std::cell::RefCell<HashSet<String>> = std::cell::RefCell::new(HashSet::default());
}

/// Names the overloaded globals whose type, after their predicates, is a function (an arrow, or
/// a newtype of one such as `ParsecT` or `StateT`), from the type checker: a copy of one for
/// known dictionaries is a constant whose value is a closure, harmless to keep, even when its
/// body is not a lambda (`readScript = do ..`); `specialise_dict_args` copies those too.
pub fn set_function_valued(names: HashSet<String>) {
    if std::env::var_os("HSC_DEBUG_DICT_SPEC").is_some() {
        eprintln!("dict spec: {} function-valued overloaded globals by type", names.len());
    }
    FUNCTION_VALUED.with(|f| *f.borrow_mut() = names);
}

fn function_valued(name: &str) -> bool {
    FUNCTION_VALUED.with(|f| f.borrow().contains(name))
}

#[derive(Default)]
struct DictGroups {
    carriers: HashSet<String>,
    members: HashSet<String>,
}

/// The type checker's shared recursive groups (`tc::bind`) return a tuple, or a tuple of
/// tuples, of their local members. Record the groups with only function-typed members before
/// simplification renames the local binders and changes the tuple's fields. Specialising such
/// a group shares its closures; a group exporting even one data value could retain that value
/// indefinitely and is left alone.
fn function_groups(binds: &[TopBind]) -> DictGroups {
    fn functions<'a>(e: &'a Core, locals: &HashSet<&str>, members: &mut Vec<&'a str>) -> bool {
        match e {
            Core::Var(v) if locals.contains(v.as_str()) && function_valued(v) => {
                members.push(v);
                true
            }
            Core::Con(k, fields) if fields.len() >= 2 && *k == crate::tc::types::Ty::tuple_con(fields.len()) => {
                fields.iter().all(|f| functions(f, locals, members))
            }
            _ => false,
        }
    }

    let mut groups = DictGroups::default();
    for b in binds {
        if !b.name.ends_with("$grp") {
            continue;
        }
        let (_, body) = params(&b.body);
        let Core::Let(locals, tuple) = body else { continue };
        if !matches!(&**tuple, Core::Con(..)) {
            continue;
        }
        let locals = locals.iter().map(|(n, _)| n.as_str()).collect();
        let mut members = Vec::new();
        if functions(tuple, &locals, &mut members) {
            groups.carriers.insert(b.name.clone());
            groups.members.extend(members.into_iter().map(str::to_owned));
        }
    }
    groups
}

/// Whether `e` is a function, after lets that only bind dictionaries, their fields or functions
/// (`let d = $fMonadStateT $fMonadIO in \n -> ..`): a global copy of it keeps no data alive.
fn returns_function(mut e: &Core) -> bool {
    // A dictionary (perhaps built under lets of others, `let this = [D:Monad ..] in this`), a
    // field of one, or a function.
    fn dict_like(e: &Core) -> bool {
        match e {
            Core::Var(_) => true,
            Core::Case(s, _, alts) => matches!(&**s, Core::Var(_)) && matches!(&alts[..], [Alt::Con(_, _, b)] if dict_like(b)),
            Core::Let(bs, body) => bs.iter().all(|(_, r)| dict_like(r)) && dict_like(body),
            _ => is_dict_rhs(e) || value_arity(e) > 0,
        }
    }
    loop {
        if value_arity(e) > 0 {
            return true;
        }
        match e {
            Core::Let(bs, body) if bs.iter().all(|(_, r)| dict_like(r)) => e = body,
            _ => return false,
        }
    }
}

const MAX_NEW_EVIDENCE: usize = 384;

struct DictCopies {
    by_evidence: HashMap<(String, Vec<String>), String>,
    evidence_by_body: HashMap<String, String>,
    per_template: HashMap<String, usize>,
    evidence_left: usize,
    // A memo entry must keep its own name even if another simplifier is using FRESH.
    fresh: u64,
}

/// The type checker's dictionary parameters: signature, inferred, instance, or method evidence.
fn dict_param(name: &str) -> bool {
    ["dg%", "dq%", "di%", "dm%", "imd%"].iter().any(|prefix| name.starts_with(prefix))
}

fn resolve_alias<'a>(mut name: &'a str, aliases: &'a HashMap<String, String>) -> &'a str {
    for _ in 0..16 {
        match aliases.get(name) {
            Some(next) if next != name => name = next,
            _ => break,
        }
    }
    name
}

fn top_level_aliases(binds: &[TopBind]) -> HashMap<String, String> {
    let raw: HashMap<&str, &str> = binds
        .iter()
        .filter(|b| !is_rule_binding(&b.name))
        .filter_map(|b| match &b.body {
            Core::Var(v) => Some((b.name.as_str(), v.as_str())),
            _ => None,
        })
        .collect();
    let mut out = crate::fx::map_with_capacity(raw.len());
    for (&from, &first) in &raw {
        let mut cur = first;
        for _ in 0..16 {
            match raw.get(cur) {
                Some(&next) if next != cur => cur = next,
                _ => break,
            }
        }
        if cur != from {
            out.insert(from.to_string(), cur.to_string());
        }
    }
    out
}

fn is_dedupable_dict_body(body: &Core) -> bool {
    match body {
        Core::Con(con, _) => is_dict_con(con),
        Core::App(..) => is_dict_rhs(body),
        _ => false,
    }
}

fn seed_evidence_by_body(binds: &[TopBind], evidence_by_body: &mut HashMap<String, String>) {
    let aliases = top_level_aliases(binds);
    for b in binds {
        if is_rule_binding(&b.name) || !is_dedupable_dict_body(&b.body) {
            continue;
        }
        let key = dict_key_of_canon(&b.name, &b.body, &aliases);
        evidence_by_body.entry(key).or_insert_with(|| b.name.clone());
    }
}

/// Deduplicates newly floated/expanded dictionaries (`binds[first_new..]`) against earlier ones
/// recorded in `evidence_by_body`, turning duplicates into `Core::Var(canonical)` aliases before
/// `expand_closed_dict_apps` re-expands them or `float_con_fields` splits their methods apart.
fn dedup_floated_dicts(binds: &mut [TopBind], first_new: usize, evidence_by_body: &mut HashMap<String, String>) {
    let mut aliases = top_level_aliases(binds);
    for b in &mut binds[first_new..] {
        if is_rule_binding(&b.name) || !is_dedupable_dict_body(&b.body) {
            continue;
        }
        let key = dict_key_of_canon(&b.name, &b.body, &aliases);
        if let Some(existing) = evidence_by_body.get(&key) {
            let canon = resolve_alias(existing, &aliases).to_string();
            if canon != b.name {
                b.body = Core::Var(canon.clone());
                aliases.insert(b.name.clone(), canon);
            }
        } else {
            evidence_by_body.insert(key, b.name.clone());
        }
    }
}

fn is_floated_copy_dict(name: &str) -> bool {
    name.rsplit_once("%dict").is_some_and(|(copy, rest)| {
        copy.contains("%dspec")
            && rest.split_once('_').is_some_and(|(run, idx)| {
                run.bytes().all(|b| b.is_ascii_digit())
                    && !idx.is_empty()
                    && idx.bytes().all(|b| b.is_ascii_digit())
            })
    })
}

/// Follow newly copied code in the next round, once its dictionaries and their fields are
/// available. Keep the total budget and copy identities for the entire traversal. A copy made
/// in the last round keeps its calls generic (ShellCheck's parser is 7+ copies deep: main ->
/// checkScript -> parseShell -> readScriptFile -> its group -> readDollarBracedLiteral ->
/// readBraceEscaped -> linefeed), so the rounds run until nothing changes, up to a bound.
fn specialise_dict_rounds(binds: &mut Vec<TopBind>, rules: &mut Rules, groups: &DictGroups, run: u32) -> HashSet<String> {
    let prog = std::env::var_os("HSC_PROGRESS").is_some();
    let mut all_changed = HashSet::default();
    let mut remaining = 500_000;
    let total: usize = binds.iter().map(|b| size(&b.body, usize::MAX)).sum();
    let mut copies = DictCopies {
        by_evidence: HashMap::default(),
        evidence_by_body: HashMap::default(),
        per_template: HashMap::default(),
        evidence_left: MAX_NEW_EVIDENCE,
        fresh: 0,
    };
    seed_evidence_by_body(binds, &mut copies.evidence_by_body);
    let mut globals: HashSet<String> = binds.iter().map(|b| b.name.clone()).collect();
    let mut arity: HashMap<String, usize> = binds.iter().map(|b| (b.name.clone(), value_arity(&b.body))).collect();
    let mut prev_len = 0usize;
    let mut last_changed: HashSet<String> = HashSet::default();
    for r in run..run + 12 {
        let rt0 = std::time::Instant::now();
        let first_new = binds.len();
        if r > run {
            for b in &binds[prev_len..] {
                globals.insert(b.name.clone());
                arity.insert(b.name.clone(), value_arity(&b.body));
            }
            for b in binds.iter().take(prev_len) {
                if last_changed.contains(&b.name) {
                    arity.insert(b.name.clone(), value_arity(&b.body));
                }
            }
        }
        let mut local = 0usize;
        let mut local_changed = HashSet::default();
        for (idx, b) in binds.iter_mut().enumerate() {
            if r > run && idx < prev_len && !last_changed.contains(&b.name) {
                continue;
            }
            let n = specialise_local_dict_funs(&mut b.body, &globals, &arity);
            if n > 0 {
                local += n;
                local_changed.insert(b.name.clone());
                all_changed.insert(b.name.clone());
            }
        }
        if std::env::var_os("HSC_DEBUG_DICT_SPEC").is_some() {
            eprintln!("dict spec: {local} local functions specialised");
        }
        let mut changed = specialise_dict_args(binds, rules, groups, total, &mut remaining, &mut copies);
        if changed.is_empty() && local == 0 {
            break;
        }
        changed.extend(local_changed);
        all_changed.extend(changed.iter().cloned());
        // Floating moves closed records and fields that the copies already contain to globals
        // of their own: the program does not grow, so it does not spend the evidence budget,
        // which bounds the dictionaries `name_evidence` makes anew.
        let mut moved = usize::MAX;
        float_closed_dicts_filtered(binds, r, &mut moved, Some((first_new, &changed)));
        tie_dict_builder_knots(&mut binds[first_new..]);
        for sub in 0..3u32 {
            let before = binds.len();
            dedup_floated_dicts(binds, first_new, &mut copies.evidence_by_body);
            expand_closed_dict_apps(binds, first_new);
            dedup_floated_dicts(binds, first_new, &mut copies.evidence_by_body);
            float_con_fields(binds, r * 10 + sub, &mut moved);
            if binds.len() == before {
                break;
            }
        }
        // Include newly floated/expanded dictionary bindings so `pass(2)` and `pass(1)`
        // simplify them alongside the specialised copies.
        for b in &binds[first_new..] {
            if !is_rule_binding(&b.name) {
                all_changed.insert(b.name.clone());
            }
        }
        if std::env::var_os("HSC_NO_INLINE_PRAGMAS").is_none()
            && binds[first_new..].iter().any(|b| is_rule_binding(&b.name))
        {
            rules.inlines = extract_inlines(binds);
        }
        if prog {
            eprintln!(
                "    dict_spec round {}: {:.3}s ({} -> {} binds, {} changed, rem {})",
                r - run,
                rt0.elapsed().as_secs_f64(),
                first_new,
                binds.len(),
                changed.len(),
                remaining,
            );
        }
        prev_len = first_new;
        last_changed = changed;
    }
    // Bindings floated out of the copies may be renamed or removed: keep the ones that remain.
    let names: HashSet<&str> = binds.iter().map(|b| b.name.as_str()).collect();
    all_changed.retain(|n| names.contains(n.as_str()));
    all_changed
}

/// Specialises overloaded top-level functions at the known dictionaries they are called with,
/// as GHC's specialiser does: `loop $fMonadIO n` becomes `loop%dspec1 n`, a copy of `loop` with
/// its dictionary parameters (`dg%..` and an instance's `di%..`, the type checker's) replaced
/// by the globals. The copy's
/// own calls at known dictionaries (its recursive call, the overloaded functions it calls) are
/// specialised in turn, so a `StateT s IO` loop runs with dictionaries built once (floated by
/// `float_closed_dicts`) and methods the simplifier can select and inline, instead of building
/// `$fMonadStateT dMonad` and applying unknown methods at every step. Returns the bindings
/// changed or made.
fn specialise_dict_args(
    binds: &mut Vec<TopBind>,
    rules: &Rules,
    groups: &DictGroups,
    total: usize,
    remaining: &mut usize,
    copies: &mut DictCopies,
) -> HashSet<String> {
    // The nodes copied in one run are a fraction of the program; one function may take a
    // sixteenth of that (at least MIN_SIZE), and one recursive group (`$grp`, copied as a unit:
    // ShellCheck's parser is one) a quarter.
    const MIN_SIZE: usize = 3000;
    const DIRECT_CONTEXTS: usize = 8;
    const COPY_CONTEXTS: usize = 4;
    const SMALL_TEMPLATE: usize = 500;
    let round_budget = (total / 8).min(800_000).max(MIN_SIZE);
    let budget = round_budget.min(*remaining);
    let max_fn = (round_budget / 16).max(MIN_SIZE);
    let max_group = (round_budget / 4).max(MIN_SIZE);

    // Dictionaries known at compile time: constructor dictionaries, aliases of them, and
    // instance functions applied to them only.
    let bodies: HashMap<&str, &Core> = binds.iter().filter(|b| !is_rule_binding(&b.name)).map(|b| (b.name.as_str(), &b.body)).collect();
    let canon = |name: &str| -> String {
        let mut cur = name;
        for _ in 0..16 {
            match bodies.get(cur) {
                Some(Core::Var(next)) if bodies.contains_key(next.as_str()) => cur = next,
                _ => break,
            }
        }
        cur.to_string()
    };
    let mut known: HashSet<String> = HashSet::default();
    loop {
        let mut added = false;
        for (name, body) in &bodies {
            if known.contains(*name) {
                continue;
            }
            let is_known = match body {
                Core::Con(k, _) => is_dict_con(k),
                // A dictionary tied to itself (`let this = [D:Monad .. this ..] in this`).
                Core::Let(bs, b) => matches!((&bs[..], &**b), ([(this, Core::Con(k, _))], Core::Var(v)) if v == this && is_dict_con(k)),
                Core::Var(v) => known.contains(v.as_str()),
                Core::App(..) if is_dict_rhs(body) => {
                    let mut h = *body;
                    let mut ok = true;
                    while let Core::App(f, a) = h {
                        ok &= matches!(&**a, Core::Var(v) if known.contains(v.as_str()));
                        h = f;
                    }
                    ok
                }
                _ => false,
            };
            if is_known {
                known.insert(name.to_string());
                added = true;
            }
        }
        if !added {
            break;
        }
    }

    // Candidates: functions whose leading parameters are dictionaries. Leave dictionary
    // builders to expand_closed_dict_apps and preserve names needed by rules, NOINLINE, and
    // the simplifier's error handling. INLINE calls still present after the first two phases
    // can benefit from known evidence even when their bodies could not inline.
    // Size, binder uniqueness, and body cloning are deferred until a call site actually hits
    // the candidate, avoiding cloning tens of thousands of uncalled functions per round.
    let globals: HashSet<String> = binds.iter().map(|b| b.name.clone()).collect();
    let mut cands: HashMap<String, (usize, usize, usize)> = HashMap::default();
    // Overloaded values not copied (not functions by their body or type), for the debug line.
    let mut values_skipped = 0usize;
    for (idx, b) in binds.iter().enumerate() {
        if is_rule_binding(&b.name)
            || rules.by_head.contains_key(&b.name)
            || rules.protected.contains(&b.name)
            || rules.inlines.get(&b.name).is_some_and(|(inline, _, _)| !inline)
            || diverging_error_arity(&b.name).is_some()
            || is_cold_error_fn(&b.name)
        {
            continue;
        }
        let mut k = 0;
        let mut cur = &b.body;
        while let Core::Lam(p, inner) = cur {
            if !dict_param(p) {
                break;
            }
            k += 1;
            cur = inner;
        }
        let group = groups.carriers.contains(&b.name);
        let limit = if group { max_group } else { max_fn };
        // The copy is a global, and globals live as long as the program: only a function (after
        // lets of dictionaries and their fields, or by its type: a parser) is copied, not a value
        // such as an overloaded `primes :: Integral a => [a]`, whose copy would keep the whole
        // list alive.
        let function = group || returns_function(cur) || function_valued(&b.name);
        if k > 0 && !is_dict_rhs(cur) && !function {
            values_skipped += 1;
        }
        if k == 0 || is_dict_rhs(cur) || !function {
            continue;
        }

        if let Core::Let(bs, body) = cur {
            if let ([(this, Core::Con(con, _))], Core::Var(v)) = (&bs[..], &**body) {
                if v == this && is_dict_con(con) {
                    continue;
                }
            }
        }
        cands.insert(b.name.clone(), (k, idx, limit));
    }
    let canon_map: HashMap<String, String> = known.iter().map(|k| (k.clone(), canon(k))).collect();
    // The fields of the known dictionaries that are constructors: the constructor, and each
    // field that is itself a known dictionary (a superclass), so that a case of one binds them.
    let dict_fields: HashMap<String, (String, Vec<Option<String>>)> = canon_map
        .values()
        .filter_map(|d| match bodies.get(d.as_str()) {
            Some(Core::Con(k, args)) if is_dict_con(k) => Some((
                d.clone(),
                (k.clone(), args.iter().map(|a| match a {
                    Core::Var(v) => canon_map.get(v.as_str()).cloned(),
                    _ => None,
                }).collect()),
            )),
            _ => None,
        })
        .collect();
    drop(bodies);
    if cands.is_empty() {
        return HashSet::default();
    }

    let recursive = recursive_globals(binds);
    struct Ctx<'a> {
        cands: &'a HashMap<String, (usize, usize, usize)>,
        cand_size: HashMap<usize, Option<usize>>,
        self_body: Option<(usize, Core)>,
        inlines: &'a HashMap<String, (bool, Act, usize)>,
        new_markers: Vec<TopBind>,
        globals: &'a HashSet<String>,
        recursive: &'a HashSet<String>,
        carriers: &'a HashSet<String>,
        known: &'a HashMap<String, String>,
        dict_fields: &'a HashMap<String, (String, Vec<Option<String>>)>,
        copies: &'a mut DictCopies,
        context_limit: usize,
        budget: usize,
        queue: Vec<TopBind>,
        local: HashMap<String, String>,
        fresh: u64,
        changed: bool,
        /// Dictionaries floated out of the copies (`float_dicts_in`) that are known: by name,
        /// with their fields when constructors; and the name of each floated body, so that an
        /// equal dictionary of another copy is the same global (and the same copies follow).
        floated: HashMap<String, String>,
        floated_fields: HashMap<String, (String, Vec<Option<String>>)>,
        new_dicts: Vec<TopBind>,
    }

    impl Ctx<'_> {
        /// The known dictionary a variable is (canonical name): a known global, a floated one,
        /// or a local bound to one.
        fn known_dict(&self, v: &str) -> Option<String> {
            self.known.get(v).or_else(|| self.floated.get(v)).or_else(|| self.local.get(v)).cloned()
        }

        fn known_evidence(&self, expr: &Core) -> Option<String> {
            if let Core::Var(v) = expr {
                return self.known_dict(v);
            }
            let (root, path) = dict_projection(expr)?;
            let mut dict = self.known_dict(&root)?;
            for (con, field) in path {
                let (actual, fields) = self.dict_fields.get(&dict).or_else(|| self.floated_fields.get(&dict))?;
                if *actual != con {
                    return None;
                }
                dict = fields.get(field)?.clone()?;
            }
            Some(dict)
        }

        /// In addition to named evidence, accept an instance applied directly to known
        /// evidence. Inlining the dictionary lets in a group entry can leave this form.
        fn closed_evidence(&self, expr: &Core) -> Option<Core> {
            if let Some(name) = self.known_evidence(expr) {
                return Some(Core::Var(name));
            }
            fn builder(ctx: &Ctx<'_>, expr: &Core) -> Option<Core> {
                match expr {
                    Core::App(f, a) => Some(Core::App(Box::new(builder(ctx, f)?), Box::new(ctx.closed_evidence(a)?))),
                    Core::Var(f) if ctx.globals.contains(f) => Some(expr.clone()),
                    _ => None,
                }
            }
            if matches!(expr, Core::App(..)) && is_dict_rhs(expr) {
                builder(self, expr)
            } else if matches!(expr, Core::Con(k, _) if is_dict_con(k)) {
                // Replace free local aliases of known dictionaries before moving the record
                // to top level. A method that captures any other local stays in place.
                let mut aliases = HashMap::default();
                if !is_closed(expr, &mut |v| {
                    if self.globals.contains(v) || self.floated.contains_key(v) {
                        return true;
                    }
                    if let Some(global) = self.local.get(v) {
                        aliases.insert(v.to_owned(), global);
                        return true;
                    }
                    false
                }) {
                    return None;
                }
                let mut closed = expr.clone();
                for (local, global) in aliases {
                    rename_free(&mut closed, &local, global);
                }
                Some(closed)
            } else {
                None
            }
        }

        /// Name the application so the next dictionary expansion can expose its methods
        /// and superclasses. Equal applications, including nested ones, share a global.
        fn name_evidence(&mut self, mut expr: Core, owner: &str, can_copy: bool) -> Option<String> {
            if let Core::Var(name) = expr {
                return Some(name);
            }
            let mut head = &mut expr;
            while let Core::App(f, a) = head {
                if !matches!(&**a, Core::Var(_)) {
                    **a = Core::Var(self.name_evidence(take(a), owner, can_copy)?);
                }
                head = f;
            }
            let key = dict_key(&expr);
            if let Some(name) = self.copies.evidence_by_body.get(&key) {
                return self.known_dict(name);
            }
            if !can_copy || self.copies.evidence_left == 0 {
                return None;
            }
            self.fresh += 1;
            let name = format!("{owner}%dict_{}", self.fresh);
            self.floated.insert(name.clone(), name.clone());
            self.copies.evidence_by_body.insert(key, name.clone());
            self.copies.evidence_left -= 1;
            self.new_dicts.push(TopBind { name: name.clone(), body: expr });
            Some(name)
        }

        /// Floats the closed dictionaries of a new copy to globals of their own (named after
        /// it), equal ones of other copies being the same global, so that the copy's calls at
        /// them are specialised in this run rather than the next.
        fn float_copy_dicts(&mut self, b: &mut TopBind, out: &mut Vec<TopBind>) {
            let mut extra = Vec::new();
            let mut n = 0;
            // Floating one dictionary leaves another built over an alias of it (`let d = let
            // di = <floated> in [D:Stream di ..]`): aliases of globals are substituted, and the
            // dictionaries floated again.
            for _ in 0..4 {
                let before = extra.len();
                let mut moved = usize::MAX;
                let empty_arity = HashMap::default();
                float_dicts_in(&mut b.body, &mut HashSet::default(), &empty_arity, true, false, &format!("{}%dict_", b.name),
                    &mut n, &mut extra, &mut moved);
                let globals: HashSet<&str> = extra.iter().map(|d| d.name.as_str()).chain(self.known.keys().map(|k| k.as_str())).chain(self.floated.keys().map(|k| k.as_str())).collect();
                let aliased = inline_global_aliases(&mut b.body, &globals);
                if extra.len() == before && !aliased {
                    break;
                }
            }
            // Floated dictionaries equal to earlier ones, and the names they take.
            let mut renamed: Vec<(String, String)> = Vec::new();
            for mut d in extra {
                // Dictionaries floated before it are named in its body by their shared names.
                for (from, to) in renamed.iter() {
                    rename_free(&mut d.body, from, to);
                }
                let shown = dict_key_of(&d.name, &d.body);
                if let Some(same) = self.copies.evidence_by_body.get(&shown).cloned() {
                    let same = self.known_dict(&same).unwrap_or(same);
                    rename_free(&mut b.body, &d.name, &same);
                    renamed.push((d.name, same));
                    continue;
                }
                // Floated dictionaries are closed (they mention only globals): constants, known.
                {
                    self.floated.insert(d.name.clone(), d.name.clone());
                    if let Core::Con(k, args) = &d.body {
                        let fields = args.iter().map(|a| match a { Core::Var(v) => self.known_dict(v), _ => None }).collect();
                        self.floated_fields.insert(d.name.clone(), (k.clone(), fields));
                    }
                }
                self.copies.evidence_by_body.insert(shown, d.name.clone());
                out.push(d);
            }
        }

        fn cand_body<'b>(&'b self, idx: usize, binds: &'b [TopBind]) -> &'b Core {
            match &self.self_body {
                Some((si, sb)) if *si == idx => sb,
                _ => &binds[idx].body,
            }
        }

        fn visit(&mut self, c: &mut Core, owner: &str, binds: &[TopBind]) {
            if let Core::App(..) = c {
                let mut nargs = 0;
                let mut head = &*c;
                while let Core::App(g, _) = head {
                    nargs += 1;
                    head = g;
                }
                if let Core::Var(f) = head {
                    if let Some(&(k, cand_idx, cand_limit)) = self.cands.get(f.as_str()) {
                        if nargs >= k {
                            let nodes_opt = *self.cand_size.entry(cand_idx).or_insert_with(|| {
                                let src = match &self.self_body {
                                    Some((si, sb)) if *si == cand_idx => sb,
                                    _ => &binds[cand_idx].body,
                                };
                                let nodes = size(src, cand_limit);
                                if nodes > cand_limit
                                    || !unique_binders(src, self.globals, &mut HashSet::default())
                                {
                                    None
                                } else {
                                    Some(nodes)
                                }
                            });
                            if let Some(n) = nodes_opt {
                            let mut args: Vec<&Core> = Vec::with_capacity(nargs);
                            let mut cur = &*c;
                            while let Core::App(g, a) = cur {
                                args.push(a);
                                cur = g;
                            }
                            args.reverse();
                            // Evidence built in place from known dictionaries (an instance applied
                            // to them, a dictionary record of them) is closed: named, it is known,
                            // for any callee (a copy's calls pass such evidence, `withContext`).
                            let dicts: Option<Vec<Core>> = args[..k].iter().map(|a| self.closed_evidence(a)).collect();
                            let count = self.copies.per_template.get(f.as_str()).copied().unwrap_or(0);
                            // A small template (`analyze`, used at a dozen monads) may be copied
                            // for more contexts from direct callers: each copy costs little. From
                            // copies, recursive templates stay at `COPY_CONTEXTS` to guard against
                            // polymorphic recursion, while small non-recursive helpers
                            // (`withContext`, `called`) may specialise for more monad contexts.
                            let limit = if n <= SMALL_TEMPLATE {
                                if self.context_limit == DIRECT_CONTEXTS {
                                    self.context_limit * 8
                                } else if !self.recursive.contains(f.as_str()) && !self.carriers.contains(f.as_str()) {
                                    self.context_limit * 4
                                } else {
                                    self.context_limit
                                }
                            } else {
                                self.context_limit
                            };
                            let can_copy = n <= self.budget && count < limit;
                            let dicts = dicts.and_then(|ds| {
                                ds.into_iter().map(|d| self.name_evidence(d, owner, can_copy)).collect()
                            });
                            if let Some(dicts) = dicts {
                                let key = (f.clone(), dicts);
                                let name = if let Some(n) = self.copies.by_evidence.get(&key) {
                                    Some(n.clone())
                                } else if can_copy {
                                    self.budget -= n;
                                    *self.copies.per_template.entry(f.clone()).or_default() += 1;
                                    self.fresh += 1;
                                    let name = format!("{f}%dspec{}", self.fresh);
                                    let mut inner = self.cand_body(cand_idx, binds).clone();
                                    let mut ps = Vec::with_capacity(k);
                                    for _ in 0..k {
                                        let Core::Lam(p, b) = inner else { unreachable!() };
                                        ps.push(p);
                                        inner = *b;
                                    }
                                    freshen(&mut inner, &format!("~sd{}", self.fresh), &mut HashMap::default());
                                    for (p, g) in ps.iter().zip(&key.1) {
                                        subst(&mut inner, p, &Core::Var(g.clone()));
                                    }
                                    self.copies.by_evidence.insert(key.clone(), name.clone());
                                    self.queue.push(TopBind { name: name.clone(), body: inner });
                                    if let Some(&(true, act, arity)) = self.inlines.get(f) {
                                        let suffix = format!("I{}%{}", arity.saturating_sub(k), act.code());
                                        self.new_markers.push(inline_marker(&name, &suffix));
                                    }
                                    Some(name)
                                } else {
                                    None
                                };
                                if let Some(name) = name {
                                    let mut rest = Vec::with_capacity(nargs - k);
                                    let mut cur = take(c);
                                    while let Core::App(g, a) = cur {
                                        rest.push(*a);
                                        cur = *g;
                                    }
                                    rest.truncate(nargs - k);
                                    let mut e = Core::Var(name);
                                    for mut a in rest.into_iter().rev() {
                                        self.visit(&mut a, owner, binds);
                                        e = Core::App(Box::new(e), Box::new(a));
                                    }
                                    *c = e;
                                    self.changed = true;
                                    return;
                                }
                            }
                            }
                        }
                    }
                }
            }
            match c {
                Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
                Core::App(f, a) => {
                    self.visit(f, owner, binds);
                    self.visit(a, owner, binds);
                }
                Core::Lam(x, b) => {
                    self.local.remove(x.as_str());
                    self.visit(b, owner, binds)
                }
                Core::Let(bs, body) => {
                    // Evidence bound to a known dictionary (`let d = $fMonadIO in ..`), until a
                    // binder of the same name (the map is cleared for each binding).
                    for (n, r) in bs.iter() {
                        let d = self.known_evidence(r);
                        match d {
                            Some(d) => self.local.insert(n.clone(), d),
                            None => self.local.remove(n.as_str()),
                        };
                    }
                    for (_, r) in bs {
                        self.visit(r, owner, binds);
                    }
                    self.visit(body, owner, binds);
                }
                Core::Case(s, cb, alts) => {
                    self.visit(s, owner, binds);
                    // A case of a known dictionary binds its superclasses, which are known too
                    // (`case $fMonadParsecT_9 of D:Monad dApp .. -> ..`).
                    let scrut = match &**s {
                        Core::Var(v) => self.known_dict(v),
                        _ => None,
                    };
                    let fields = scrut.as_ref().and_then(|d| self.dict_fields.get(d.as_str()).or_else(|| self.floated_fields.get(d.as_str()))).cloned();
                    match &scrut {
                        Some(d) => self.local.insert(cb.clone(), d.clone()),
                        None => self.local.remove(cb.as_str()),
                    };
                    for a in alts {
                        match a {
                            Alt::Con(k, xs, b) => {
                                for (i, x) in xs.iter().enumerate() {
                                    match fields.as_ref().filter(|(con, fs)| con == k && fs.len() == xs.len()).and_then(|(_, fs)| fs[i].clone()) {
                                        Some(d) => self.local.insert(x.clone(), d),
                                        None => self.local.remove(x.as_str()),
                                    };
                                }
                                self.visit(b, owner, binds)
                            }
                            Alt::Lit(_, b) | Alt::Default(b) => self.visit(b, owner, binds),
                        }
                    }
                }
                Core::Con(_, args) | Core::Prim(_, args) => {
                    for a in args {
                        self.visit(a, owner, binds);
                    }
                }
            }
        }
    }

    // Expansion can turn two instance applications into aliases. Re-key old entries at the
    // current canonical evidence names, choosing consistently if two entries now agree.
    for ((template, mut evidence), name) in std::mem::take(&mut copies.by_evidence) {
        for dict in &mut evidence {
            if let Some(canon) = canon_map.get(dict) {
                dict.clone_from(canon);
            }
        }
        let entry = copies.by_evidence.entry((template, evidence)).or_insert_with(|| name.clone());
        if name < *entry {
            *entry = name;
        }
    }
    let fresh = copies.fresh.max(FRESH.load(std::sync::atomic::Ordering::Relaxed));
    let mut ctx = Ctx {
        cands: &cands,
        cand_size: HashMap::default(),
        self_body: None,
        inlines: &rules.inlines,
        new_markers: Vec::new(),
        globals: &globals,
        recursive: &recursive,
        carriers: &groups.carriers,
        known: &canon_map,
        dict_fields: &dict_fields,
        copies,
        context_limit: DIRECT_CONTEXTS,
        budget,
        queue: Vec::new(),
        local: HashMap::default(),
        fresh,
        changed: false,
        floated: HashMap::default(),
        floated_fields: HashMap::default(),
        new_dicts: Vec::new(),
    };
    // The dictionaries earlier runs floated out of copies (closed, so known): equal ones floated
    // now are the same globals.
    for b in binds.iter() {
        if let Some(name) = canon_map.get(&b.name) {
            if name == &b.name && matches!(&b.body, Core::App(..)) {
                ctx.copies.evidence_by_body.entry(dict_key(&b.body)).or_insert_with(|| name.clone());
            }
        }
        if is_floated_copy_dict(&b.name) && !matches!(&b.body, Core::Var(_)) {
            ctx.floated.insert(b.name.clone(), b.name.clone());
            ctx.copies.evidence_by_body.entry(dict_key_of(&b.name, &b.body)).or_insert_with(|| b.name.clone());
        }
    }
    let mut changed = HashSet::default();
    // Follow references *after* rewriting each reachable binding. Replacing a call can cut
    // the edge to its generic template. New copies are not indexed until the next round.
    let index: HashMap<_, _> = binds.iter().enumerate().map(|(i, b)| (b.name.clone(), i)).collect();
    let entry = [super::MAIN_ENTRY, "Main.main"].into_iter().find_map(|name| index.get(name).copied());
    let mut work: Vec<usize> = if let Some(entry) = entry {
        crate::native::RTS_GLOBALS.iter().filter_map(|name| index.get(*name).copied())
            .chain(binds.iter().enumerate().filter(|(_, b)| super::foreign_export(&b.name).is_some()).map(|(i, _)| i))
            .chain(std::iter::once(entry)).collect()
    } else {
        (0..binds.len()).collect()
    };
    let mut visited = HashSet::default();
    while let Some(i) = work.pop() {
        if is_rule_binding(&binds[i].name) || !visited.insert(i) {
            continue;
        }
        let name = binds[i].name.clone();
        ctx.changed = false;
        ctx.local.clear();
        ctx.context_limit = if name.contains("%dspec") { COPY_CONTEXTS } else { DIRECT_CONTEXTS };
        ctx.self_body = cands.contains_key(&name).then(|| (i, binds[i].body.clone()));
        let mut body = std::mem::replace(&mut binds[i].body, Core::Fail(String::new()));
        // Evidence and fields floated from a copy inherit its name and context limit.
        ctx.visit(&mut body, &name, binds);
        ctx.self_body = None;
        binds[i].body = body;
        if ctx.changed {
            changed.insert(name);
        }
        let mut names = Vec::new();
        crate::native::mentions(&binds[i].body, &mut names);
        work.extend(names.into_iter().rev().filter_map(|name| index.get(name).copied()));
    }
    let mut made = Vec::new();
    for mut b in std::mem::take(&mut ctx.queue) {
        ctx.local.clear();
        ctx.float_copy_dicts(&mut b, &mut made);
        changed.insert(b.name.clone());
        made.push(b);
    }
    ctx.copies.fresh = ctx.fresh;
    FRESH.fetch_max(ctx.fresh, std::sync::atomic::Ordering::Relaxed);
    if std::env::var_os("HSC_DEBUG_DICT_SPEC").is_some() {
        eprintln!("dict spec: {} known, {} candidates, {} copies, {} of {budget} nodes left, {values_skipped} values skipped, {} new evidence left", known.len(), cands.len(), made.len(), ctx.budget, ctx.copies.evidence_left);
        for b in &made {
            if let Some((original, suffix)) = b.name.rsplit_once("%dspec") {
                if groups.carriers.contains(original) && suffix.bytes().all(|b| b.is_ascii_digit()) {
                    eprintln!("dict spec: shared group {}, {} nodes", b.name, size(&b.body, usize::MAX));
                }
            }
        }
    }
    *remaining -= budget - ctx.budget;
    changed.extend(ctx.new_dicts.iter().map(|b| b.name.clone()));
    binds.extend(ctx.new_dicts);
    binds.extend(made);
    binds.extend(ctx.new_markers);
    changed
}

/// Full laziness for constants built from literals: a closed call inside a function, such as
/// ShellCheck's `where re = mkRegex "^-[eEsn]+$"`, is floated to a top-level constant of its own
/// (`owner%cf1`), so it is built once, as GHC's float-out does, instead of at every call.
///
/// hsc never frees a top-level constant (a CAF is a permanent root), so only expressions whose
/// value is bounded by the program text are floated (`literal_driven`): a saturated call of a
/// global function that mentions a string literal, whose leaves are literals (integers of at
/// most 1024 in magnitude), globals (already permanent) and variables bound inside it, with no
/// local `let` or `case` (no local knot such as `xs = 1 : xs`), and no call of a function
/// that builds an unbounded structure from a small one (`enumFrom`, `iterate`, `repeat`,
/// `cycle`), performs effects (`unsafePerformIO`) or fails (`error`). Its value is then a fixed
/// function of literals: GHC keeps it as long as the function it came from is reachable, which
/// for most programs is the whole run; hsc keeps it to the end. Returns the constants made.
fn float_closed_constants(binds: &mut Vec<TopBind>) -> usize {
    const MAX_INT: i64 = 1024;
    const MAX_NODES: usize = 2000;
    fn last(name: &str) -> &str {
        name.rsplit_once('.').map_or(name, |(_, n)| n)
    }
    fn denied(name: &str) -> bool {
        let n = last(name);
        let n = n.split('%').next().unwrap_or(n);
        matches!(
            n,
            "enumFrom" | "enumFromThen" | "iterate" | "iterate'" | "repeat" | "cycle" | "unsafePerformIO"
                | "unsafeDupablePerformIO" | "unsafeInterleaveIO" | "unsafeDupableInterleaveIO" | "error"
                | "errorWithoutStackTrace" | "undefined" | "throw" | "fix"
        )
            // `[1 ..]` reaches here as an `Enum` instance's method (`$fEnumInt_8%mi..`), named
            // without the method: no `Enum` instance member is floated.
            || n.starts_with("$fEnum")
            || n.starts_with("$cenumFrom")
            || is_cold_error_fn(name)
            || diverging_error_arity(name).is_some()
    }
    /// A function that only fails (`error`, `succError`, one whose body always diverges): a
    /// call of it runs at most once, on the way out.
    fn fails(name: &str, env: &Env) -> bool {
        let n = last(name);
        let n = n.split('%').next().unwrap_or(n);
        matches!(n, "error" | "errorWithoutStackTrace" | "undefined" | "throw")
            || is_cold_error_fn(name)
            || diverging_error_arity(name).is_some()
            || env.bottoms.contains(name)
    }
    struct Env<'a> {
        globals: &'a HashSet<String>,
        bottoms: &'a HashSet<String>,
        arity: &'a HashMap<String, usize>,
    }
    /// A global by name and not bound around the candidate: a recursive group's carrier binds
    /// its members locally under the members' global names (`ShellCheck.Parser.readNormalishWord`
    /// inside `readConditionContents$grp` is the group's own, not the global wrapper).
    fn global(v: &str, env: &Env, scope: &[String]) -> bool {
        env.globals.contains(v) && !scope.iter().any(|s| s == v)
    }
    /// Whether `e` is built from literals and globals only (see above); `bound`: the variables
    /// bound inside the candidate; `strings`: whether a string literal was seen.
    fn literal_driven(e: &Core, env: &Env, scope: &[String], bound: &mut Vec<String>, strings: &mut bool) -> bool {
        match e {
            Core::Lit(l) => match l {
                Lit::Int(n) => n.unsigned_abs() <= MAX_INT as u64,
                Lit::Integer(n) => n.parse::<i64>().map_or(false, |n| n.unsigned_abs() <= MAX_INT as u64),
                Lit::Str(_) => {
                    *strings = true;
                    true
                }
                Lit::Char(_) | Lit::Double(_) | Lit::Frac(_) => true,
                Lit::Addr(_) => false,
            },
            Core::Var(v) => bound.iter().any(|b| b == v) || global(v, env, scope) && !denied(v),
            Core::App(f, a) => literal_driven(f, env, scope, bound, strings) && literal_driven(a, env, scope, bound, strings),
            Core::Lam(x, b) => {
                bound.push(x.clone());
                let ok = literal_driven(b, env, scope, bound, strings);
                bound.pop();
                ok
            }
            Core::Con(_, args) => args.iter().all(|a| literal_driven(a, env, scope, bound, strings)),
            Core::Let(..) | Core::Case(..) | Core::Prim(..) | Core::Fail(_) => false,
        }
    }
    /// A call worth floating: of a global function, with at least as many arguments as its
    /// definition's parameters (so the constant is its result, not a partial application).
    fn candidate(e: &Core, env: &Env, scope: &[String]) -> bool {
        let mut nargs = 0;
        let mut h = e;
        while let Core::App(f, _) = h {
            nargs += 1;
            h = f;
        }
        let Core::Var(f) = h else { return false };
        // A failing call, or call-stack evidence (`pushCallStack loc cs`, built to be passed to
        // `error` and the like): cold or a few cells, nothing to gain, and the constant it would
        // leave changes how the code around it is simplified (bench/progs/sieve's loop lost its
        // fusion to `safeRangeSize`'s `error` call stack, 2.2x slower).
        if fails(f, env) || last(f) == "pushCallStack" {
            return false;
        }
        // A head defined without parameters (`showString = (++)`) has an unknown arity: the call
        // may be a partial application, which is cheap to build and better left to inlining.
        let arity = env.arity.get(f).copied().unwrap_or(0);
        if nargs == 0 || !global(f, env, scope) || arity == 0 || nargs < arity {
            return false;
        }
        if size(e, MAX_NODES + 1) > MAX_NODES {
            return false;
        }
        let mut strings = false;
        literal_driven(e, env, scope, &mut Vec::new(), &mut strings) && strings
    }
    fn go(e: &mut Core, env: &Env, scope: &mut Vec<String>, under_lam: bool, owner: &str, n: &mut usize, out: &mut Vec<TopBind>) {
        if under_lam && matches!(e, Core::App(..)) && candidate(e, env, scope) {
            *n += 1;
            let name = format!("{owner}%cf{n}");
            if std::env::var_os("HSC_DEBUG_FLOAT").is_some() {
                let shown: String = super::pretty::show(e).chars().take(200).collect();
                eprintln!("float: {name} = {shown}");
            }
            out.push(TopBind { name: name.clone(), body: std::mem::replace(e, Core::Var(name)) });
            return;
        }
        match e {
            Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
            Core::App(f, a) => {
                // The arguments of a call that fails (`error cs msg`, `throw e`, `undefined`)
                // are built at most once, on the way out: floating them (the call-stack value
                // passed to `error`, a message) saves nothing, while the constant it leaves
                // behind changes how the code around it is simplified (`sieve`'s loop in
                // bench/progs lost its fusion to `safeRangeSize`'s `error` call stack).
                let mut h: &Core = f;
                while let Core::App(g, _) = h {
                    h = g;
                }
                if let Core::Var(v) = h {
                    if global(v, env, scope) && fails(v, env) {
                        return;
                    }
                }
                go(f, env, scope, under_lam, owner, n, out);
                go(a, env, scope, under_lam, owner, n, out);
            }
            Core::Lam(x, b) => {
                scope.push(x.clone());
                go(b, env, scope, true, owner, n, out);
                scope.pop();
            }
            Core::Let(bs, b) => {
                let depth = scope.len();
                scope.extend(bs.iter().map(|(x, _)| x.clone()));
                for (_, r) in bs.iter_mut() {
                    go(r, env, scope, under_lam, owner, n, out);
                }
                go(b, env, scope, under_lam, owner, n, out);
                scope.truncate(depth);
            }
            Core::Case(s, cb, alts) => {
                go(s, env, scope, under_lam, owner, n, out);
                scope.push(cb.clone());
                for a in alts {
                    match a {
                        Alt::Con(_, xs, b) => {
                            let depth = scope.len();
                            scope.extend(xs.iter().cloned());
                            go(b, env, scope, under_lam, owner, n, out);
                            scope.truncate(depth);
                        }
                        Alt::Lit(_, b) | Alt::Default(b) => go(b, env, scope, under_lam, owner, n, out),
                    }
                }
                scope.pop();
            }
            Core::Con(_, args) | Core::Prim(_, args) => args.iter_mut().for_each(|a| go(a, env, scope, under_lam, owner, n, out)),
        }
    }
    let globals: HashSet<String> = binds.iter().map(|b| b.name.clone()).collect();
    let arity: HashMap<String, usize> = binds
        .iter()
        .map(|b| {
            let mut k = 0;
            let mut c = &b.body;
            while let Core::Lam(_, inner) = c {
                k += 1;
                c = inner;
            }
            (b.name.clone(), k)
        })
        .collect();
    let bottoms: HashSet<String> = binds
        .iter()
        .filter(|b| {
            let mut c = &b.body;
            while let Core::Lam(_, inner) = c {
                c = inner;
            }
            is_bottom_expr(c)
        })
        .map(|b| b.name.clone())
        .collect();
    let env = Env { globals: &globals, bottoms: &bottoms, arity: &arity };
    let mut out = Vec::new();
    for b in binds.iter_mut() {
        if is_rule_binding(&b.name) {
            continue;
        }
        let mut n = 0;
        go(&mut b.body, &env, &mut Vec::new(), false, &b.name, &mut n, &mut out);
    }
    let made = out.len();
    binds.extend(out);
    made
}

/// Floats closed, pure, multi-constructor constant trees (such as literal lists `["ka", "lo", ...]`)
/// out of lambdas into deduplicated top-level CAFs so loops do not reallocate them on every call.
fn float_closed_con_trees(binds: &mut Vec<TopBind>) -> usize {
    const MAX_NODES: usize = 256;
    let direct: HashMap<&str, &Core> = binds.iter().map(|b| (b.name.as_str(), &b.body)).collect();
    let mut whnf_globals: HashSet<String> = HashSet::default();
    for b in binds.iter() {
        if is_rule_binding(&b.name) {
            continue;
        }
        let mut cur = &b.body;
        for _ in 0..8 {
            match cur {
                Core::Var(v) => match direct.get(v.as_str()) {
                    Some(next) if v != &b.name => cur = next,
                    _ => break,
                },
                Core::Lit(_) | Core::Con(..) | Core::Lam(..) => {
                    whnf_globals.insert(b.name.clone());
                    break;
                }
                _ => break,
            }
        }
    }
    let existing: HashSet<String> = binds.iter().map(|b| b.name.clone()).collect();

    fn skipped_con(con: &str) -> bool {
        is_dict_con(con)
            || con == "GHC.Internal.Stack.Types.PushCallStack"
            || con == "GHC.Internal.Stack.Types.SrcLoc"
    }

    fn count_con_allocs(
        e: &Core,
        whnf_globals: &HashSet<String>,
        scope: &[String],
    ) -> Option<usize> {
        match e {
            Core::Lit(Lit::Addr(_)) => None,
            Core::Lit(_) => Some(0),
            Core::Var(v) => {
                if !scope.iter().any(|s| s == v) && whnf_globals.contains(v.as_str()) {
                    Some(0)
                } else {
                    None
                }
            }
            Core::Con(con, args) => {
                if skipped_con(con) {
                    return None;
                }
                let mut total = usize::from(!args.is_empty());
                for a in args {
                    total += count_con_allocs(a, whnf_globals, scope)?;
                }
                Some(total)
            }
            _ => None,
        }
    }

    #[allow(clippy::too_many_arguments)]
    fn go(
        c: &mut Core,
        whnf_globals: &HashSet<String>,
        existing: &HashSet<String>,
        scope: &mut Vec<String>,
        in_lam: bool,
        owner: &str,
        n: &mut usize,
        dedup: &mut HashMap<String, String>,
        out: &mut Vec<TopBind>,
    ) {
        if in_lam {
            if let Core::Con(con, args) = c {
                if !args.is_empty()
                    && !skipped_con(con)
                    && size(c, MAX_NODES + 1) <= MAX_NODES
                    && count_con_allocs(c, whnf_globals, scope).is_some_and(|k| k >= 2)
                {
                    let key = format!("{c:?}");
                    let name = if let Some(prev) = dedup.get(&key) {
                        prev.clone()
                    } else {
                        let mut cand = format!("{owner}%ct{}", *n);
                        *n += 1;
                        while existing.contains(&cand) {
                            cand = format!("{owner}%ct{}", *n);
                            *n += 1;
                        }
                        let body = std::mem::replace(c, Core::Var(cand.clone()));
                        out.push(TopBind { name: cand.clone(), body });
                        dedup.insert(key, cand.clone());
                        return;
                    };
                    *c = Core::Var(name);
                    return;
                }
            }
        }
        match c {
            Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
            Core::App(f, a) => {
                go(f, whnf_globals, existing, scope, in_lam, owner, n, dedup, out);
                go(a, whnf_globals, existing, scope, in_lam, owner, n, dedup, out);
            }
            Core::Lam(x, b) => {
                scope.push(x.clone());
                go(b, whnf_globals, existing, scope, true, owner, n, dedup, out);
                scope.pop();
            }
            Core::Let(bs, body) => {
                let mark = scope.len();
                for (name, _) in bs.iter() {
                    scope.push(name.clone());
                }
                for (_, rhs) in bs.iter_mut() {
                    go(rhs, whnf_globals, existing, scope, in_lam, owner, n, dedup, out);
                }
                go(body, whnf_globals, existing, scope, in_lam, owner, n, dedup, out);
                scope.truncate(mark);
            }
            Core::Case(s, b, alts) => {
                go(s, whnf_globals, existing, scope, in_lam, owner, n, dedup, out);
                scope.push(b.clone());
                for alt in alts.iter_mut() {
                    match alt {
                        Alt::Con(_, xs, rhs) => {
                            let mark = scope.len();
                            for x in xs.iter() {
                                scope.push(x.clone());
                            }
                            go(rhs, whnf_globals, existing, scope, in_lam, owner, n, dedup, out);
                            scope.truncate(mark);
                        }
                        Alt::Lit(_, rhs) | Alt::Default(rhs) => {
                            go(rhs, whnf_globals, existing, scope, in_lam, owner, n, dedup, out);
                        }
                    }
                }
                scope.pop();
            }
            Core::Con(_, args) | Core::Prim(_, args) => {
                for a in args.iter_mut() {
                    go(a, whnf_globals, existing, scope, in_lam, owner, n, dedup, out);
                }
            }
        }
    }

    let mut dedup: HashMap<String, String> = HashMap::default();
    let mut out = Vec::new();
    for b in binds.iter_mut() {
        if is_rule_binding(&b.name) {
            continue;
        }
        let mut n = 0usize;
        go(&mut b.body, &whnf_globals, &existing, &mut Vec::new(), false, &b.name, &mut n, &mut dedup, &mut out);
    }
    let made = out.len();
    binds.extend(out);
    made
}

/// The globals that can reach themselves through the calls of global bindings (the members of
/// the call graph's cycles, Tarjan's strongly connected components, and self-recursive ones).
fn recursive_globals(binds: &[TopBind]) -> HashSet<String> {
    recursive_globals_with(binds, |i| &binds[i].body)
}

fn recursive_globals_with<'a>(binds: &'a [TopBind], body_of: impl Fn(usize) -> &'a Core) -> HashSet<String> {
    let index: HashMap<&str, usize> = binds.iter().enumerate().map(|(i, b)| (b.name.as_str(), i)).collect();
    let edges: Vec<Vec<usize>> = (0..binds.len())
        .map(|i| {
            let mut names = Vec::new();
            crate::native::mentions(body_of(i), &mut names);
            let mut out: Vec<usize> = names.into_iter().filter_map(|n| index.get(n).copied()).collect();
            out.sort_unstable();
            out.dedup();
            out
        })
        .collect();
    let n = binds.len();
    let (mut order, mut low, mut on_stack) = (vec![usize::MAX; n], vec![0; n], vec![false; n]);
    let (mut stack, mut out, mut next) = (Vec::new(), HashSet::default(), 0usize);
    for root in 0..n {
        if order[root] != usize::MAX {
            continue;
        }
        // Iterative depth-first search: (node, index of its next edge).
        let mut work = vec![(root, 0usize)];
        order[root] = next;
        low[root] = next;
        next += 1;
        stack.push(root);
        on_stack[root] = true;
        while let Some(&mut (v, ref mut ei)) = work.last_mut() {
            if let Some(&w) = edges[v].get(*ei) {
                *ei += 1;
                if order[w] == usize::MAX {
                    order[w] = next;
                    low[w] = next;
                    next += 1;
                    stack.push(w);
                    on_stack[w] = true;
                    work.push((w, 0));
                } else if on_stack[w] {
                    low[v] = low[v].min(order[w]);
                }
                continue;
            }
            work.pop();
            if let Some(&(parent, _)) = work.last() {
                low[parent] = low[parent].min(low[v]);
            }
            if low[v] == order[v] {
                let mut component = Vec::new();
                while let Some(w) = stack.pop() {
                    on_stack[w] = false;
                    component.push(w);
                    if w == v {
                        break;
                    }
                }
                if component.len() > 1 || edges[v].contains(&v) {
                    out.extend(component.into_iter().map(|w| binds[w].name.clone()));
                }
            }
        }
    }
    out
}

/// Specialises local overloaded functions at their one context, as GHC's specialiser does for
/// let-bound ones: in `let f = \dg -> \x -> body in .. f $fMonadIO y ..`, where each call from
/// outside `f` passes the same evidence (globals or variables bound around the `let`) and each
/// recursive call passes `f`'s own dictionary parameters back, the parameters are replaced by
/// that evidence and dropped from every call. A `where` function with its own `Monad m =>`
/// signature (or one generalised under NoMonomorphismRestriction) otherwise runs generic inside
/// a specialised copy: every dictionary it builds is unknown, and so is every function it calls.
///
/// Only a function stays a function: if dropping the dictionaries left no lambda (an overloaded
/// local *value*, `xs :: forall b. C b => [Int]`), each use would no longer rebuild it but share
/// one thunk, keeping its value alive between uses and changing how often it is evaluated.
///
/// Two traversals, linear in the expression: one records every candidate's calls and, for each
/// binder, the span of nodes it is in scope over (so "bound around the `let`" is a comparison);
/// one rewrites. Returns the number of functions specialised.
fn specialise_local_dict_funs(c: &mut Core, globals: &HashSet<String>, arity: &HashMap<String, usize>) -> usize {
    struct Cand {
        params: Vec<String>,
        /// Pre-order number of the `let` node binding it.
        at: usize,
        /// Its group's binders.
        group: Vec<String>,
        own: Vec<Vec<String>>,
        outside: Vec<Vec<String>>,
        bad: bool,
    }
    struct Scan<'a> {
        arity: &'a HashMap<String, usize>,
        n: usize,
        cands: HashMap<String, Cand>,
        /// Each binder's scope as a span of pre-order numbers; None when bound twice.
        scope: HashMap<String, Option<(usize, usize)>>,
        /// The candidates whose right side (under their dictionary lambdas) is being scanned.
        inside: Vec<String>,
    }
    fn dict_params(rhs: &Core) -> (Vec<String>, &Core) {
        let mut ps = Vec::new();
        let mut cur = rhs;
        while let Core::Lam(p, b) = cur {
            if !dict_param(p) {
                break;
            }
            ps.push(p.clone());
            cur = b;
        }
        (ps, cur)
    }
    /// A value whose sharing costs nothing: after lets of dictionaries (or of functions), a
    /// lambda, a variable, a literal, or a global applied to fewer arguments than its definition
    /// takes (a partial application: ShellCheck's local parsers, `try p`, `p >>= k`, are these),
    /// each argument (and each field of a dictionary) a value by the same test. Building it does
    /// no work beyond allocating it, as GHC's values (`exprIsHNF`): `add2 (tick n)` is not one,
    /// since sharing it would share `tick n`.
    fn function_value(e: &Core, arity: &HashMap<String, usize>) -> bool {
        /// A head applied to arguments that are all values.
        fn args_values<'a>(mut e: &'a Core, arity: &HashMap<String, usize>) -> (&'a Core, usize, bool) {
            let mut nargs = 0;
            let mut ok = true;
            while let Core::App(g, a) = e {
                nargs += 1;
                ok &= function_value(a, arity);
                e = g;
            }
            (e, nargs, ok)
        }
        match e {
            Core::Lam(..) | Core::Var(_) | Core::Lit(_) => true,
            Core::App(..) => {
                let (h, nargs, ok) = args_values(e, arity);
                ok && matches!(h, Core::Var(f) if arity.get(f).is_some_and(|&n| nargs < n))
            }
            Core::Con(k, fields) => is_dict_con(k) && fields.iter().all(|f| function_value(f, arity)),
            // Lets of dictionaries or of such values: no data that sharing would keep alive.
            Core::Let(bs, body) => {
                bs.iter().all(|(_, r)| (is_dict_rhs(r) && args_values(r, arity).2) || function_value(r, arity))
                    && function_value(body, arity)
            }
            // A field selected from a dictionary (`case dg of D:Monad .. -> \x -> ..`).
            Core::Case(s, _, alts) => {
                matches!(&**s, Core::Var(_))
                    && matches!(&alts[..], [Alt::Con(k, _, b)] if is_dict_con(k) && function_value(b, arity))
            }
            _ => false,
        }
    }
    fn bind(scan: &mut Scan, x: &str, span: (usize, usize)) {
        scan.scope.entry(x.to_string()).and_modify(|s| *s = None).or_insert(Some(span));
    }
    /// Pre-order numbering; returns the last number used in `e`.
    fn walk(e: &Core, scan: &mut Scan) -> usize {
        scan.n += 1;
        let me = scan.n;
        match e {
            Core::Var(v) => {
                if let Some(c) = scan.cands.get_mut(v) {
                    c.bad = true;
                }
            }
            Core::Lit(_) | Core::Fail(_) => {}
            Core::App(..) => {
                let mut args = Vec::new();
                let mut h = e;
                while let Core::App(g, a) = h {
                    args.push(&**a);
                    h = g;
                }
                args.reverse();
                let call = match h {
                    Core::Var(f) => scan.cands.get(f).map(|c| (f.clone(), c.params.len())),
                    _ => None,
                };
                match call {
                    Some((f, k)) => {
                        scan.n += 1;
                        let ev: Option<Vec<String>> = if args.len() >= k {
                            args[..k].iter().map(|a| match a { Core::Var(v) => Some(v.clone()), _ => None }).collect()
                        } else {
                            None
                        };
                        let own = scan.inside.contains(&f);
                        let c = scan.cands.get_mut(&f).unwrap();
                        match ev {
                            Some(ev) if own => c.own.push(ev),
                            Some(ev) => c.outside.push(ev),
                            None => c.bad = true,
                        }
                    }
                    None => {
                        walk(h, scan);
                    }
                }
                for a in args {
                    walk(a, scan);
                }
            }
            Core::Lam(x, b) => {
                let end = walk(b, scan);
                bind(scan, x, (me, end));
                return end;
            }
            Core::Let(bs, body) => {
                let group: Vec<String> = bs.iter().map(|(x, _)| x.clone()).collect();
                for (x, r) in bs {
                    // Still a function without its dictionaries (or a variable or literal).
                    let (ps, inner) = dict_params(r);
                    let function = function_value(inner, scan.arity);
                    if !ps.is_empty() && function && !scan.cands.contains_key(x) {
                        scan.cands.insert(x.clone(), Cand { params: ps, at: me, group: group.clone(), own: Vec::new(), outside: Vec::new(), bad: false });
                    } else if scan.cands.contains_key(x) {
                        scan.cands.get_mut(x).unwrap().bad = true;
                    }
                }
                for (x, r) in bs {
                    let (ps, inner) = dict_params(r);
                    if !ps.is_empty() {
                        // Under its dictionary lambdas: calls of `x` here are recursive.
                        scan.inside.push(x.clone());
                        let start = scan.n;
                        let end = walk(inner, scan);
                        scan.inside.pop();
                        for p in &ps {
                            bind(scan, p, (start, end));
                        }
                    } else {
                        walk(r, scan);
                    }
                }
                let end = walk(body, scan);
                for x in &group {
                    bind(scan, x, (me, end));
                }
                return end;
            }
            Core::Case(s, cb, alts) => {
                walk(s, scan);
                let start = scan.n + 1;
                for a in alts {
                    match a {
                        Alt::Con(_, xs, b) => {
                            let s0 = scan.n + 1;
                            let end = walk(b, scan);
                            for x in xs {
                                bind(scan, x, (s0, end));
                            }
                        }
                        Alt::Lit(_, b) | Alt::Default(b) => {
                            walk(b, scan);
                        }
                    }
                }
                bind(scan, cb, (start, scan.n));
            }
            Core::Con(_, args) | Core::Prim(_, args) => {
                for a in args {
                    walk(a, scan);
                }
            }
        }
        scan.n
    }
    let mut scan = Scan { arity, n: 0, cands: HashMap::default(), scope: HashMap::default(), inside: Vec::new() };
    walk(c, &mut scan);
    // The evidence each specialised function takes, by parameter.
    let mut by_param: HashMap<String, String> = HashMap::default();
    let mut chosen: HashMap<String, usize> = HashMap::default();
    for (f, cand) in &scan.cands {
        let Some(ev) = cand.outside.first() else { continue };
        if cand.bad || cand.own.iter().any(|e| *e != cand.params) || cand.outside.iter().any(|e| e != ev) {
            continue;
        }
        // Its name and parameters bound once, so that renaming by name is exact.
        let once = |x: &String| matches!(scan.scope.get(x), Some(Some(_)));
        if !once(f) || !cand.params.iter().all(once) {
            continue;
        }
        let in_scope = |v: &String| {
            if cand.group.contains(v) {
                return false;
            }
            match scan.scope.get(v) {
                // Bound once, around the `let` (its span starts before the `let` and covers it).
                Some(Some((start, end))) => *start < cand.at && cand.at <= *end,
                Some(None) => false,
                None => globals.contains(v),
            }
        };
        if ev.iter().all(in_scope) {
            chosen.insert(f.clone(), cand.params.len());
            for (p, v) in cand.params.iter().zip(ev) {
                by_param.insert(p.clone(), v.clone());
            }
        }
    }
    /// Drops the chosen functions' dictionary lambdas and the dictionaries at their calls, and
    /// replaces their parameters by the evidence (followed through parameters of enclosing
    /// specialised functions).
    fn rewrite(e: &mut Core, chosen: &HashMap<String, usize>, by_param: &HashMap<String, String>) {
        match e {
            Core::Var(v) => {
                let mut cur = v.clone();
                let mut hops = 0;
                while let Some(next) = by_param.get(&cur) {
                    cur = next.clone();
                    hops += 1;
                    if hops > 64 {
                        break;
                    }
                }
                if cur != *v {
                    *v = cur;
                }
            }
            Core::Lit(_) | Core::Fail(_) => {}
            Core::App(..) => {
                let mut nargs = 0;
                let mut h = &*e;
                while let Core::App(g, _) = h {
                    nargs += 1;
                    h = g;
                }
                let k = match h {
                    Core::Var(f) => chosen.get(f).copied(),
                    _ => None,
                };
                match k {
                    Some(k) if nargs >= k => {
                        let mut args = Vec::with_capacity(nargs);
                        let mut cur = take(e);
                        while let Core::App(g, a) = cur {
                            args.push(*a);
                            cur = *g;
                        }
                        args.reverse();
                        let mut out = cur;
                        for mut a in args.into_iter().skip(k) {
                            rewrite(&mut a, chosen, by_param);
                            out = Core::App(Box::new(out), Box::new(a));
                        }
                        *e = out;
                    }
                    _ => {
                        if let Core::App(g, a) = e {
                            rewrite(g, chosen, by_param);
                            rewrite(a, chosen, by_param);
                        }
                    }
                }
            }
            Core::Lam(_, b) => rewrite(b, chosen, by_param),
            Core::Let(bs, body) => {
                for (x, r) in bs.iter_mut() {
                    if let Some(&k) = chosen.get(x.as_str()) {
                        let mut rhs = take(r);
                        for _ in 0..k {
                            let Core::Lam(_, b) = rhs else { unreachable!() };
                            rhs = *b;
                        }
                        *r = rhs;
                    }
                    rewrite(r, chosen, by_param);
                }
                rewrite(body, chosen, by_param);
            }
            Core::Case(s, _, alts) => {
                rewrite(s, chosen, by_param);
                for a in alts {
                    match a {
                        Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => rewrite(b, chosen, by_param),
                    }
                }
            }
            Core::Con(_, args) | Core::Prim(_, args) => args.iter_mut().for_each(|a| rewrite(a, chosen, by_param)),
        }
    }
    if !chosen.is_empty() {
        rewrite(c, &chosen, &by_param);
    }
    chosen.len()
}

/// Whether every variable `e` mentions is bound in it or is global (`is_global`).
fn is_closed(e: &Core, is_global: &mut dyn FnMut(&str) -> bool) -> bool {
    fn go(e: &Core, is_global: &mut dyn FnMut(&str) -> bool, bound: &mut Vec<String>) -> bool {
        match e {
            Core::Var(v) => bound.iter().any(|b| b == v) || is_global(v),
            Core::Lit(_) | Core::Fail(_) => true,
            Core::App(f, a) => go(f, is_global, bound) && go(a, is_global, bound),
            Core::Lam(x, b) => {
                bound.push(x.clone());
                let ok = go(b, is_global, bound);
                bound.pop();
                ok
            }
            Core::Let(bs, body) => {
                let n = bound.len();
                bound.extend(bs.iter().map(|(x, _)| x.clone()));
                let ok = bs.iter().all(|(_, r)| go(r, is_global, bound)) && go(body, is_global, bound);
                bound.truncate(n);
                ok
            }
            Core::Case(sc, b, alts) => {
                if !go(sc, is_global, bound) {
                    return false;
                }
                bound.push(b.clone());
                let ok = alts.iter().all(|a| {
                    let n = bound.len();
                    let body = match a {
                        Alt::Con(_, xs, body) => {
                            bound.extend(xs.iter().cloned());
                            body
                        }
                        Alt::Lit(_, body) | Alt::Default(body) => body,
                    };
                    let ok = go(body, is_global, bound);
                    bound.truncate(n);
                    ok
                });
                bound.pop();
                ok
            }
            Core::Con(_, args) | Core::Prim(_, args) => args.iter().all(|a| go(a, is_global, bound)),
        }
    }
    go(e, is_global, &mut Vec::new())
}

/// What the arguments of a call of a larger INLINE function must be for it to inline there.
enum Trigger {
    /// This one a known constructor (the body is a case of it).
    KnownCon(usize),
    /// Either this parameter is a known constructor, or the fallback trigger fires.
    KnownConOr(usize, Box<Trigger>),
    /// At least `min` of these a function (the body applies them).
    FunArg(Vec<usize>, usize),
    /// This single callback argument is a literal lambda (the body applies it).
    LamArg(usize),
    /// Call supplies at least the template's arity (single-use whole-program global function).
    Saturated,
}

/// A key of a closed dictionary expression for finding equal ones: its structure, with local
/// binders by position (so that copies named apart are equal) and literals by their bits (two
/// NaNs print alike but may differ).
fn dict_key(c: &Core) -> String {
    dict_key_in(c, Vec::new(), None)
}

/// The key of global `name`'s body: a dictionary tied to itself (`d = [D:Monad .. (case d of
/// ..) ..]`, from an instance's superclass knot) refers to itself by position like a binder, so
/// two such dictionaries floated apart (`%dict_0`, `%dict_6`) are equal, and so are the ones
/// built over them.
fn dict_key_of(name: &str, c: &Core) -> String {
    dict_key_in(c, vec![name.to_string()], None)
}

fn dict_key_of_canon(name: &str, c: &Core, aliases: &HashMap<String, String>) -> String {
    dict_key_in(c, vec![name.to_string()], Some(aliases))
}

fn dict_key_in(c: &Core, mut scope: Vec<String>, aliases: Option<&HashMap<String, String>>) -> String {
    fn go(c: &Core, scope: &mut Vec<String>, aliases: Option<&HashMap<String, String>>, out: &mut String) {
        use std::fmt::Write;
        let bind = |scope: &mut Vec<String>, x: &str| scope.push(x.to_string());
        match c {
            Core::Var(v) => match scope.iter().rposition(|x| x == v) {
                Some(i) => {
                    let _ = write!(out, "#{} ", scope.len() - i);
                }
                None => {
                    let name = aliases.map_or(v.as_str(), |a| resolve_alias(v, a));
                    let _ = write!(out, "{name} ");
                }
            },
            Core::Lit(l) => {
                let _ = match l {
                    Lit::Integer(n) => write!(out, "I{n} "),
                    Lit::Int(n) => write!(out, "i{n} "),
                    Lit::Double(d) => write!(out, "d{} ", d.to_bits()),
                    Lit::Frac(t) => write!(out, "f{t} "),
                    Lit::Char(ch) => write!(out, "c{} ", *ch as u32),
                    Lit::Str(t) => write!(out, "s{}:{t} ", t.len()),
                    Lit::Addr(t) => write!(out, "a{}:{t} ", t.len()),
                };
            }
            Core::App(f, a) => {
                out.push_str("(@ ");
                go(f, scope, aliases, out);
                go(a, scope, aliases, out);
                out.push_str(") ");
            }
            Core::Lam(x, b) => {
                out.push_str("(\\ ");
                bind(scope, x);
                go(b, scope, aliases, out);
                scope.pop();
                out.push_str(") ");
            }
            Core::Let(bs, body) => {
                let _ = write!(out, "(let{} ", bs.len());
                for (x, _) in bs {
                    bind(scope, x);
                }
                for (_, r) in bs {
                    go(r, scope, aliases, out);
                }
                go(body, scope, aliases, out);
                scope.truncate(scope.len() - bs.len());
                out.push_str(") ");
            }
            Core::Case(sc, b, alts) => {
                out.push_str("(case ");
                go(sc, scope, aliases, out);
                bind(scope, b);
                for a in alts {
                    match a {
                        Alt::Con(k, vs, e) => {
                            let _ = write!(out, "[{k}/{} ", vs.len());
                            for v in vs {
                                bind(scope, v);
                            }
                            go(e, scope, aliases, out);
                            scope.truncate(scope.len() - vs.len());
                        }
                        Alt::Lit(l, e) => {
                            out.push('[');
                            go(&Core::Lit(l.clone()), scope, aliases, out);
                            go(e, scope, aliases, out);
                        }
                        Alt::Default(e) => {
                            out.push_str("[_ ");
                            go(e, scope, aliases, out);
                        }
                    }
                    out.push_str("] ");
                }
                scope.pop();
                out.push_str(") ");
            }
            Core::Con(k, args) | Core::Prim(k, args) => {
                let _ = write!(out, "({}{k} ", if matches!(c, Core::Con(..)) { "C" } else { "P" });
                for a in args {
                    go(a, scope, aliases, out);
                }
                out.push_str(") ");
            }
            Core::Fail(m) => {
                let _ = write!(out, "(fail {}:{m}) ", m.len());
            }
        }
    }
    let mut out = String::new();
    go(c, &mut scope, aliases, &mut out);
    out
}

/// Substitutes the lets that only rename a global (`let di = g in ..`) by the global, in `c`;
/// answers whether there were any.
fn inline_global_aliases(c: &mut Core, globals: &HashSet<&str>) -> bool {
    let mut any = false;
    match c {
        Core::Let(bs, body) => {
            let mut i = 0;
            while i < bs.len() {
                if let Core::Var(g) = &bs[i].1 {
                    if globals.contains(g.as_str()) {
                        let (x, r) = bs.remove(i);
                        for (_, r2) in bs.iter_mut() {
                            subst(r2, &x, &r);
                        }
                        subst(body, &x, &r);
                        any = true;
                        continue;
                    }
                }
                i += 1;
            }
            for (_, r) in bs.iter_mut() {
                any |= inline_global_aliases(r, globals);
            }
            any |= inline_global_aliases(body, globals);
            if bs.is_empty() {
                *c = take(body);
            }
        }
        Core::App(f, a) => {
            any |= inline_global_aliases(f, globals);
            any |= inline_global_aliases(a, globals);
        }
        Core::Lam(_, b) => any |= inline_global_aliases(b, globals),
        Core::Case(sc, _, alts) => {
            any |= inline_global_aliases(sc, globals);
            for a in alts.iter_mut() {
                let (Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b)) = a;
                any |= inline_global_aliases(b, globals);
            }
        }
        Core::Con(_, args) | Core::Prim(_, args) => {
            for a in args.iter_mut() {
                any |= inline_global_aliases(a, globals);
            }
        }
        _ => {}
    }
    any
}

/// Replaces `oneShot e` by `e`.
/// The largest function (`size`) inlined at a call more than one argument short of its arity.
const TINY_PARTIAL: usize = 8;

/// Bottom (a failing expression) as an arity: any number of arguments.
const BOTTOM: usize = usize::MAX;

/// Eta-expansion: a function whose body, after only cheap work (cases of variables and of
/// total primitives, lets of values), is a function in every alternative takes one more
/// parameter, `f = \xs -> \e -> body e` (the simplifier then pushes `e` into the alternatives,
/// where calls become saturated: an IO loop's `thenIO m (go xs)` becomes a call taking the
/// state token). Repeating the cheap work for each application of a partial application loses
/// nothing worth sharing. Globals and let-bound functions; one parameter per call (each pass
/// starts with one, and phase 0 is followed by another).
fn eta_expand(binds: &mut [TopBind], only: Option<&HashSet<String>>, rules: &Rules) -> HashSet<String> {
    eta_expand_ex(binds, only, rules, false)
}

#[inline]
fn is_lam_or_oneshot_lam(e: &Core) -> bool {
    matches!(e, Core::Lam(..)) || one_shot_lambda(e).is_some()
}

/// Collects every global head `g` of an application `g a0 .. an` where at least one argument
/// `aj` is a lambda (directly or under `oneShot`), i.e., the only globals whose `param_call_arities`
/// entry `eta_locals` can ever consult.
fn collect_ho_callees<'a>(e: &'a Core, out: &mut HashSet<&'a str>) {
    match e {
        Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
        Core::App(..) => {
            let mut has_lam_arg = false;
            let mut h = e;
            while let Core::App(f, a) = h {
                if !has_lam_arg && is_lam_or_oneshot_lam(a) {
                    has_lam_arg = true;
                }
                collect_ho_callees(a, out);
                h = f;
            }
            if has_lam_arg {
                if let Core::Var(g) = h {
                    out.insert(g.as_str());
                }
            }
            if !matches!(h, Core::Var(_)) {
                collect_ho_callees(h, out);
            }
        }
        Core::Lam(_, b) => collect_ho_callees(b, out),
        Core::Let(bs, body) => {
            for (_, r) in bs {
                collect_ho_callees(r, out);
            }
            collect_ho_callees(body, out);
        }
        Core::Case(s, _, alts) => {
            collect_ho_callees(s, out);
            for a in alts {
                let (Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b)) = a;
                collect_ho_callees(b, out);
            }
        }
        Core::Con(_, args) | Core::Prim(_, args) => {
            for a in args {
                collect_ho_callees(a, out);
            }
        }
    }
}

trait ArityLookup {
    fn get_arity(&self, name: &str) -> Option<usize>;
}

impl ArityLookup for HashMap<String, usize> {
    #[inline]
    fn get_arity(&self, name: &str) -> Option<usize> {
        self.get(name).copied()
    }
}

struct VecArity<'a> {
    index: &'a HashMap<&'a str, usize>,
    arities: std::cell::RefCell<Vec<usize>>,
}

impl<'a> ArityLookup for VecArity<'a> {
    #[inline]
    fn get_arity(&self, name: &str) -> Option<usize> {
        let &idx = self.index.get(name)?;
        let n = self.arities.borrow()[idx];
        (n > 0).then_some(n)
    }
}

struct LazyArity<'a> {
    binds: &'a [TopBind],
    index: &'a HashMap<&'a str, usize>,
    orig_work_arity: HashMap<usize, usize>,
    cache: std::cell::RefCell<HashMap<String, usize>>,
}

impl<'a> LazyArity<'a> {
    fn resolve_orig_arity(&self, idx: usize) -> usize {
        if let Some(&n) = self.orig_work_arity.get(&idx) {
            return n;
        }
        let mut cur = &self.binds[idx].body;
        for _ in 0..16 {
            match cur {
                Core::Var(v) => match self.index.get(v.as_str()) {
                    Some(&next_idx) => {
                        if let Some(&n) = self.orig_work_arity.get(&next_idx) {
                            return n;
                        }
                        cur = &self.binds[next_idx].body;
                    }
                    None => break,
                },
                _ => break,
            }
        }
        value_arity(cur)
    }

    fn update(&self, name: String, n: usize) {
        self.cache.borrow_mut().insert(name, n);
    }
}

impl<'a> ArityLookup for LazyArity<'a> {
    #[inline]
    fn get_arity(&self, name: &str) -> Option<usize> {
        if let Some(&n) = self.cache.borrow().get(name) {
            return (n > 0).then_some(n);
        }
        let &idx = self.index.get(name)?;
        let n = self.resolve_orig_arity(idx);
        self.cache.borrow_mut().insert(name.to_string(), n);
        (n > 0).then_some(n)
    }
}

fn resolve_body_arity<'a>(
    start: &'a Core,
    index: &HashMap<&str, usize>,
    body_of: &impl Fn(usize) -> &'a Core,
) -> usize {
    let mut cur = start;
    for _ in 0..16 {
        match cur {
            Core::Var(v) => match index.get(v.as_str()) {
                Some(&next_idx) => cur = body_of(next_idx),
                None => break,
            },
            _ => break,
        }
    }
    value_arity(cur)
}

fn eta_expand_ex(
    binds: &mut [TopBind],
    only: Option<&HashSet<String>>,
    rules: &Rules,
    expand_inlines: bool,
) -> HashSet<String> {
    if only.is_some_and(|o| o.is_empty()) {
        return HashSet::default();
    }
    let mut changed = HashSet::default();
    let mut fresh = FRESH.load(std::sync::atomic::Ordering::Relaxed);

    if let Some(o) = only {
        let mut work: Vec<(usize, Core)> = Vec::new();
        for (i, b) in binds.iter_mut().enumerate() {
            if is_rule_binding(&b.name) || b.name == ONE_SHOT || !o.contains(&b.name) {
                continue;
            }
            let body = std::mem::replace(&mut b.body, Core::Lit(Lit::Int(0)));
            work.push((i, body));
        }
        if work.is_empty() {
            return changed;
        }
        let index: HashMap<&str, usize> = binds.iter().enumerate().map(|(i, b)| (b.name.as_str(), i)).collect();
        let (calls, orig_work_arity, init_cache) = {
            let work_map: HashMap<usize, &Core> = work.iter().map(|(i, body)| (*i, body)).collect();
            let body_of = |i: usize| -> &Core { work_map.get(&i).copied().unwrap_or(&binds[i].body) };
            let mut wanted: HashSet<&str> = HashSet::default();
            for (_, body) in &work {
                collect_ho_callees(body, &mut wanted);
            }
            let calls = if wanted.is_empty() {
                HashMap::default()
            } else {
                param_call_arities_for(binds, &index, &wanted, &body_of)
            };
            let mut orig_work_arity: HashMap<usize, usize> = HashMap::default();
            let mut init_cache: HashMap<String, usize> = HashMap::default();
            for (i, body) in &work {
                let n = resolve_body_arity(body, &index, &body_of);
                orig_work_arity.insert(*i, n);
                init_cache.insert(binds[*i].name.clone(), n);
            }
            (calls, orig_work_arity, init_cache)
        };
        let arity = LazyArity {
            binds,
            index: &index,
            orig_work_arity,
            cache: std::cell::RefCell::new(init_cache),
        };
        for (i, body) in work.iter_mut() {
            let name = &binds[*i].name;
            let inline = matches!(rules.inlines.get(name), Some((true, _, _)));
            let before = fresh;
            let mut local = HashMap::default();
            if !inline || expand_inlines {
                if let Some((n, k)) = expand_by_k(body, name, &arity, &mut local) {
                    let k = if inline { k.min(arity_through_lets(params(body).1)) } else { k };
                    if k > 0 {
                        arity.update(name.clone(), n + k);
                        for _ in 0..k {
                            add_param(body, &mut fresh);
                        }
                    }
                }
            }
            if unique_binders(body, &index, &mut HashSet::default()) {
                eta_locals(body, &arity, &calls, &mut local, &mut fresh);
            }
            if fresh != before {
                changed.insert(name.clone());
            }
        }
        drop(arity);
        drop(index);
        for (i, body) in work {
            binds[i].body = body;
        }
        FRESH.store(fresh, std::sync::atomic::Ordering::Relaxed);
        return changed;
    }

    let mut bodies: Vec<Core> = binds
        .iter_mut()
        .map(|b| std::mem::replace(&mut b.body, Core::Lit(Lit::Int(0))))
        .collect();
    let index: HashMap<&str, usize> = binds.iter().enumerate().map(|(i, b)| (b.name.as_str(), i)).collect();
    let (calls, arity_vec) = {
        let body_of = |i: usize| -> &Core { &bodies[i] };
        let mut wanted: HashSet<&str> = HashSet::default();
        for (i, body) in bodies.iter().enumerate() {
            if !is_rule_binding(&binds[i].name) && binds[i].name != ONE_SHOT {
                collect_ho_callees(body, &mut wanted);
            }
        }
        let calls = if wanted.is_empty() {
            HashMap::default()
        } else {
            param_call_arities_for(binds, &index, &wanted, &body_of)
        };
        let arity_vec: Vec<usize> = bodies
            .iter()
            .map(|body| resolve_body_arity(body, &index, &body_of))
            .collect();
        (calls, arity_vec)
    };
    let arity = VecArity {
        index: &index,
        arities: std::cell::RefCell::new(arity_vec),
    };
    for (i, body) in bodies.iter_mut().enumerate() {
        let name = &binds[i].name;
        if is_rule_binding(name) || name == ONE_SHOT {
            continue;
        }
        let inline = matches!(rules.inlines.get(name), Some((true, _, _)));
        let before = fresh;
        let mut local = HashMap::default();
        if !inline || expand_inlines {
            if let Some((n, k)) = expand_by_k(body, name, &arity, &mut local) {
                // Keep INLINE source arity through the rule phases. Afterwards, only add
                // parameters that are visible through lazy lets. Even a cheap case can force
                // a bottom before returning a lambda, which a partial call can observe.
                let k = if inline { k.min(arity_through_lets(params(body).1)) } else { k };
                if k > 0 {
                    arity.arities.borrow_mut()[i] = n + k;
                    for _ in 0..k {
                        add_param(body, &mut fresh);
                    }
                }
            }
        }
        // The local arities are by name: only where every binder is bound once.
        if unique_binders(body, &index, &mut HashSet::default()) {
            eta_locals(body, &arity, &calls, &mut local, &mut fresh);
        }
        // Every new parameter takes a fresh name.
        if fresh != before {
            changed.insert(name.clone());
        }
    }
    drop(arity);
    drop(index);
    for (b, body) in binds.iter_mut().zip(bodies) {
        b.body = body;
    }
    FRESH.store(fresh, std::sync::atomic::Ordering::Relaxed);
    changed
}

/// The extra lambdas visible without evaluating a scrutinee or calling a function.
fn arity_through_lets(mut e: &Core) -> usize {
    let mut arity = 0;
    loop {
        match e {
            Core::Let(_, body) => e = body,
            Core::Lam(_, body) => {
                arity += 1;
                e = body;
            }
            _ => return arity,
        }
    }
}

/// The current parameter count and how many extra cheap parameters `f = rhs` can take at once
/// (capped at 8 extra parameters and total arity 12).
fn expand_by_k<A: ArityLookup>(
    rhs: &Core,
    f: &str,
    globals: &A,
    local: &mut HashMap<String, usize>,
) -> Option<(usize, usize)> {
    let (ps, body) = params(rhs);
    let n = ps.len();
    if n == 0 || n >= 12 {
        return None;
    }
    let max_k = (12 - n).min(8);
    // Probe with a finite upper bound `n + max_k` (NOT `BOTTOM`!) so that under-applied
    // recursive calls (`eval e1`, `go_up u`) still pass `is_cheap_value`, while `cheap_arity`
    // remains monotone and reports the full multi-step cheap arity in one pass.
    let prev = local.insert(f.to_string(), n + max_k);
    let mut fuel = CHEAP_ARITY_FUEL;
    let k0 = cheap_arity(body, globals, local, &mut fuel);
    let mut k = if k0 == 0 || k0 == BOTTOM { 0 } else { k0.min(max_k) };
    // Detect ungrounded self-loops (`f x = f x`) where no non-self branch bounds arity:
    // if raising the assumed arity by 1 raises the returned arity past `max_k`, do not expand.
    if k == max_k {
        local.insert(f.to_string(), n + max_k + 1);
        let mut fuel = CHEAP_ARITY_FUEL;
        let k1 = cheap_arity(body, globals, local, &mut fuel);
        if k1 > max_k && k1 != BOTTOM {
            k = 0;
        }
    }
    // Verify the greatest fixed point `local[f] = n + k` in case a recursive call supplies
    // more than `n` arguments.
    while k > 0 {
        local.insert(f.to_string(), n + k);
        let mut fuel = CHEAP_ARITY_FUEL;
        let kc = cheap_arity(body, globals, local, &mut fuel);
        if kc >= k && kc != BOTTOM {
            break;
        }
        k = kc.min(k - 1);
    }
    match prev {
        Some(p) => local.insert(f.to_string(), p),
        None => local.remove(f),
    };
    (k >= 1).then_some((n, k))
}

/// Whole-program call-arity eta-expansion: after phase 0 and post-specialization in whole-program
/// mode, any non-escaping top-level function `f` (`1 <= arity < 12`, not an external entry) whose
/// every call in the program passes at least `arity + d` arguments (accounting for mutual tail
/// calls) is eta-expanded by `d` parameters. Because no partial application of `f` is ever
/// created or shared, eta-expanding `f` never duplicates work even when `f` performs non-cheap
/// work (e.g. monadic IO/State/Parsec binds) before returning its continuation lambda.
fn global_call_arity_eta_expand(binds: &mut [TopBind]) -> HashSet<String> {
    let mut arity: HashMap<String, usize> = HashMap::default();
    for b in binds.iter() {
        if is_rule_binding(&b.name) || is_external_entry(&b.name) || b.name == ONE_SHOT {
            continue;
        }
        let n = params(&b.body).0.len();
        if (1..12).contains(&n) {
            arity.insert(b.name.clone(), n);
        }
    }
    if arity.is_empty() {
        return HashSet::default();
    }

    let mut escaping: HashSet<String> = HashSet::default();
    let mut nontail_min: HashMap<String, usize> = HashMap::default();
    let mut tail_edges: Vec<(String, String, usize)> = Vec::new();

    #[allow(clippy::too_many_arguments)]
    fn walk<'a>(
        e: &'a Core,
        caller: Option<&str>,
        in_tail: bool,
        arity: &HashMap<String, usize>,
        shadowed: &mut HashMap<&'a str, usize>,
        escaping: &mut HashSet<String>,
        nontail_min: &mut HashMap<String, usize>,
        tail_edges: &mut Vec<(String, String, usize)>,
    ) {
        match e {
            Core::Var(v) => {
                if shadowed.get(v.as_str()).copied().unwrap_or(0) == 0 && arity.contains_key(v.as_str()) {
                    escaping.insert(v.clone());
                }
            }
            Core::Lit(_) | Core::Fail(_) => {}
            Core::App(..) => {
                let mut args = Vec::new();
                let mut h = e;
                while let Core::App(f, a) = h {
                    args.push(&**a);
                    h = f;
                }
                for a in &args {
                    walk(a, caller, false, arity, shadowed, escaping, nontail_min, tail_edges);
                }
                if let Core::Var(g) = h {
                    if shadowed.get(g.as_str()).copied().unwrap_or(0) == 0 && arity.contains_key(g.as_str()) {
                        let m = args.len();
                        if in_tail {
                            if let Some(c) = caller {
                                tail_edges.push((c.to_string(), g.clone(), m));
                                return;
                            }
                        }
                        nontail_min
                            .entry(g.clone())
                            .and_modify(|cur| *cur = (*cur).min(m))
                            .or_insert(m);
                        return;
                    }
                }
                walk(h, caller, false, arity, shadowed, escaping, nontail_min, tail_edges);
            }
            Core::Lam(x, b) => {
                *shadowed.entry(x.as_str()).or_default() += 1;
                walk(b, caller, false, arity, shadowed, escaping, nontail_min, tail_edges);
                *shadowed.get_mut(x.as_str()).unwrap() -= 1;
            }
            Core::Let(bs, body) => {
                for (x, _) in bs {
                    *shadowed.entry(x.as_str()).or_default() += 1;
                }
                for (_, r) in bs {
                    walk(r, caller, false, arity, shadowed, escaping, nontail_min, tail_edges);
                }
                walk(body, caller, in_tail, arity, shadowed, escaping, nontail_min, tail_edges);
                for (x, _) in bs {
                    *shadowed.get_mut(x.as_str()).unwrap() -= 1;
                }
            }
            Core::Case(s, cb, alts) => {
                walk(s, caller, false, arity, shadowed, escaping, nontail_min, tail_edges);
                *shadowed.entry(cb.as_str()).or_default() += 1;
                for alt in alts {
                    match alt {
                        Alt::Con(_, vars, b) => {
                            for v in vars {
                                *shadowed.entry(v.as_str()).or_default() += 1;
                            }
                            walk(b, caller, in_tail, arity, shadowed, escaping, nontail_min, tail_edges);
                            for v in vars {
                                *shadowed.get_mut(v.as_str()).unwrap() -= 1;
                            }
                        }
                        Alt::Lit(_, b) | Alt::Default(b) => {
                            walk(b, caller, in_tail, arity, shadowed, escaping, nontail_min, tail_edges);
                        }
                    }
                }
                *shadowed.get_mut(cb.as_str()).unwrap() -= 1;
            }
            Core::Prim(p, args) if p == "seq" && args.len() == 2 => {
                walk(&args[0], caller, false, arity, shadowed, escaping, nontail_min, tail_edges);
                walk(&args[1], caller, in_tail, arity, shadowed, escaping, nontail_min, tail_edges);
            }
            Core::Con(_, args) | Core::Prim(_, args) => {
                for a in args {
                    walk(a, caller, false, arity, shadowed, escaping, nontail_min, tail_edges);
                }
            }
        }
    }

    for b in binds.iter() {
        let mut shadowed: HashMap<&str, usize> = HashMap::default();
        if arity.contains_key(&b.name) {
            let (ps, inner) = params(&b.body);
            for p in &ps {
                *shadowed.entry(*p).or_default() += 1;
            }
            walk(
                inner,
                Some(b.name.as_str()),
                true,
                &arity,
                &mut shadowed,
                &mut escaping,
                &mut nontail_min,
                &mut tail_edges,
            );
        } else {
            walk(
                &b.body,
                None,
                false,
                &arity,
                &mut shadowed,
                &mut escaping,
                &mut nontail_min,
                &mut tail_edges,
            );
        }
    }

    // Reachability from non-tail calls so dead self-recursive cycles are not expanded.
    let mut reachable: HashSet<String> = nontail_min.keys().cloned().collect();
    loop {
        let mut added = false;
        for (caller, callee, _) in &tail_edges {
            if reachable.contains(caller) && reachable.insert(callee.clone()) {
                added = true;
            }
        }
        if !added {
            break;
        }
    }

    // Only expand small/medium helpers (<= 800 Core nodes) so pushing continuation parameters
    // into giant parser/writer dispatch tables never causes code-size or compile-time blowup,
    // while still covering medium dispatchers like Happy's `happyDoAction` (inlining table
    // lookup + array indexing).
    const MAX_CALL_ARITY_BODY_SIZE: usize = 800;
    let small_enough: HashSet<&str> = binds
        .iter()
        .filter(|b| arity.contains_key(&b.name) && size(&b.body, MAX_CALL_ARITY_BODY_SIZE) <= MAX_CALL_ARITY_BODY_SIZE)
        .map(|b| b.name.as_str())
        .collect();

    let mut delta: HashMap<String, usize> = HashMap::default();
    for (name, &n) in &arity {
        let d = if escaping.contains(name) || !reachable.contains(name) || !small_enough.contains(name.as_str()) {
            0
        } else {
            let cap = (10usize.saturating_sub(n)).min(4);
            match nontail_min.get(name) {
                Some(&m) => m.saturating_sub(n).min(cap),
                None => cap,
            }
        };
        delta.insert(name.clone(), d);
    }

    // Greatest fixed point along tail-call edges: if `caller` tail-calls `callee` with `m` args,
    // `callee` receives `m + delta[caller]` args after both are expanded.
    loop {
        let mut moved = false;
        for (caller, callee, m) in &tail_edges {
            let supply = (*m + delta[caller]).saturating_sub(arity[callee]);
            if supply < delta[callee] {
                delta.insert(callee.clone(), supply);
                moved = true;
            }
        }
        if !moved {
            break;
        }
    }

    let mut changed = HashSet::default();
    let mut fresh = FRESH.load(std::sync::atomic::Ordering::Relaxed);
    for b in binds.iter_mut() {
        if let Some(&d) = delta.get(&b.name).filter(|&&d| d > 0) {
            for _ in 0..d {
                add_param(&mut b.body, &mut fresh);
            }
            changed.insert(b.name.clone());
        }
    }
    FRESH.store(fresh, std::sync::atomic::Ordering::Relaxed);
    changed
}

/// Local call-arity analysis: when a single-binding local function `f` of arity `n >= 1` is called
/// with at least `n + 1` arguments at every external use in `let_body`, and inside its own RHS
/// every recursive call is either at arity `>= n + 1` or bound to a tail-position one-shot
/// continuation called with `>= 1` argument under at most one return-lambda (the fused `foldl'`
/// / CPS pattern), eta-expanding `f` to `n + 1` never shares a partial application or duplicates
/// work.
fn call_arity_expand_by_one(rhs: &Core, f: &str, let_body: &Core) -> Option<usize> {
    let (ps, rhs_body) = params(rhs);
    let n = ps.len();
    if n == 0 {
        return None;
    }
    fn no_conts(e: &Core, conts: &HashSet<&str>) -> bool {
        if conts.is_empty() {
            return true;
        }
        match e {
            Core::Var(v) => !conts.contains(v.as_str()),
            Core::Lit(_) | Core::Fail(_) => true,
            Core::App(f, a) => no_conts(f, conts) && no_conts(a, conts),
            Core::Lam(_, b) => no_conts(b, conts),
            Core::Let(bs, b) => bs.iter().all(|(_, r)| no_conts(r, conts)) && no_conts(b, conts),
            Core::Case(s, _, alts) => {
                no_conts(s, conts)
                    && alts.iter().all(|a| match a {
                        Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => no_conts(b, conts),
                    })
            }
            Core::Con(_, args) | Core::Prim(_, args) => args.iter().all(|a| no_conts(a, conts)),
        }
    }
    fn all_calls_at_least(e: &Core, f: &str, min_arity: usize, seen: &mut bool) -> bool {
        match e {
            Core::Var(v) => v != f,
            Core::Lit(_) | Core::Fail(_) => true,
            Core::App(..) => {
                let mut args = Vec::new();
                let mut h = e;
                while let Core::App(g, a) = h {
                    args.push(&**a);
                    h = g;
                }
                let head_ok = match h {
                    Core::Var(v) if v == f => {
                        *seen = true;
                        args.len() >= min_arity
                    }
                    _ => all_calls_at_least(h, f, min_arity, seen),
                };
                head_ok && args.iter().all(|a| all_calls_at_least(a, f, min_arity, seen))
            }
            Core::Lam(_, b) => all_calls_at_least(b, f, min_arity, seen),
            Core::Let(bs, b) => {
                bs.iter().all(|(_, r)| all_calls_at_least(r, f, min_arity, seen))
                    && all_calls_at_least(b, f, min_arity, seen)
            }
            Core::Case(s, _, alts) => {
                all_calls_at_least(s, f, min_arity, seen)
                    && alts.iter().all(|a| match a {
                        Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => {
                            all_calls_at_least(b, f, min_arity, seen)
                        }
                    })
            }
            Core::Con(_, args) | Core::Prim(_, args) => {
                args.iter().all(|a| all_calls_at_least(a, f, min_arity, seen))
            }
        }
    }
    fn is_cont_rhs(e: &Core, f: &str, n: usize, conts: &HashSet<&str>) -> bool {
        fn go(e: &Core, f: &str, n: usize, conts: &HashSet<&str>, found: &mut bool) -> bool {
            let mut dummy = false;
            match e {
                Core::App(..) => {
                    let mut args = Vec::new();
                    let mut h = e;
                    while let Core::App(g, a) = h {
                        args.push(&**a);
                        h = g;
                    }
                    if matches!(h, Core::Var(v) if v == f) && args.len() == n {
                        *found = true;
                        args.iter().all(|a| no_conts(a, conts) && all_calls_at_least(a, f, n + 1, &mut dummy))
                    } else {
                        no_conts(e, conts) && all_calls_at_least(e, f, n + 1, &mut dummy)
                    }
                }
                Core::Case(s, _, alts) => {
                    no_conts(s, conts)
                        && all_calls_at_least(s, f, n + 1, &mut dummy)
                        && alts.iter().all(|a| {
                            let (Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b)) = a;
                            go(b, f, n, conts, found)
                        })
                }
                Core::Let(bs, body) => {
                    bs.iter().all(|(_, r)| no_conts(r, conts) && all_calls_at_least(r, f, n + 1, &mut dummy))
                        && go(body, f, n, conts, found)
                }
                _ => no_conts(e, conts) && all_calls_at_least(e, f, n + 1, &mut dummy),
            }
        }
        let mut found = false;
        go(e, f, n, conts, &mut found) && found
    }
    fn check_rhs<'a>(e: &'a Core, f: &str, n: usize, conts: &mut HashSet<&'a str>, can_peel_lam: bool) -> bool {
        let mut dummy = false;
        match e {
            Core::Var(v) => v != f && !conts.contains(v.as_str()),
            Core::Lit(_) | Core::Fail(_) => true,
            Core::Lam(_, b) => {
                if can_peel_lam {
                    check_rhs(b, f, n, conts, false)
                } else {
                    no_conts(b, conts) && all_calls_at_least(b, f, n + 1, &mut dummy)
                }
            }
            Core::Case(s, _, alts) => {
                no_conts(s, conts)
                    && all_calls_at_least(s, f, n + 1, &mut dummy)
                    && alts.iter().all(|a| {
                        let (Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b)) = a;
                        check_rhs(b, f, n, conts, can_peel_lam)
                    })
            }
            Core::Let(bs, body) => {
                if can_peel_lam && bs.len() == 1 && is_cont_rhs(&bs[0].1, f, n, conts) {
                    let k = bs[0].0.as_str();
                    let inserted = conts.insert(k);
                    let ok = check_rhs(body, f, n, conts, true);
                    if inserted {
                        conts.remove(k);
                    }
                    ok
                } else {
                    bs.iter().all(|(_, r)| no_conts(r, conts) && all_calls_at_least(r, f, n + 1, &mut dummy))
                        && check_rhs(body, f, n, conts, can_peel_lam)
                }
            }
            Core::App(..) => {
                if can_peel_lam {
                    if let Some(Core::Lam(_, b)) = one_shot_lambda(e) {
                        return check_rhs(b, f, n, conts, false);
                    }
                }
                let mut args = Vec::new();
                let mut h = e;
                while let Core::App(g, a) = h {
                    args.push(&**a);
                    h = g;
                }
                if !args.iter().all(|a| no_conts(a, conts) && all_calls_at_least(a, f, n + 1, &mut dummy)) {
                    return false;
                }
                match h {
                    Core::Var(v) if v == f => args.len() >= n + 1,
                    Core::Var(v) if conts.contains(v.as_str()) => !args.is_empty(),
                    _ => no_conts(h, conts) && all_calls_at_least(h, f, n + 1, &mut dummy),
                }
            }
            Core::Con(_, args) | Core::Prim(_, args) => {
                args.iter().all(|a| no_conts(a, conts) && all_calls_at_least(a, f, n + 1, &mut dummy))
            }
        }
    }
    let mut seen = false;
    if !all_calls_at_least(let_body, f, n + 1, &mut seen) || !seen {
        return None;
    }
    let mut conts = HashSet::default();
    check_rhs(rhs_body, f, n, &mut conts, true).then_some(n)
}

/// `\xs -> body` (through `oneShot` markers) as `\xs -> \e -> body e`.
fn add_param(rhs: &mut Core, fresh: &mut u64) {
    let mut cur = rhs;
    loop {
        if matches!(cur, Core::App(f, a) if matches!(&**f, Core::Var(v) if v == ONE_SHOT) && matches!(**a, Core::Lam(..))) {
            let Core::App(_, a) = cur else { unreachable!() };
            cur = &mut **a;
        }
        match cur {
            Core::Lam(_, b) => cur = &mut **b,
            _ => break,
        }
    }
    *fresh += 1;
    let e = format!("eta~{fresh}");
    let body = take(cur);
    *cur = Core::Lam(e.clone(), Box::new(Core::App(Box::new(body), Box::new(Core::Var(e)))));
}

/// Eta-expansion of the let-bound functions of an expression, and of the lambdas it passes.
fn eta_locals<A: ArityLookup>(c: &mut Core, globals: &A, calls: &HashMap<String, Vec<usize>>, local: &mut HashMap<String, usize>, fresh: &mut u64) {
    match c {
        Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
        Core::App(..) => {
            // The spine `g a0 .. an`: a lambda argument takes the arguments `g` always applies
            // that parameter to (see `param_call_arities`), or, when its body is a partial
            // application after cheap work, the missing ones. A continuation `\x -> return (f x)`
            // given to a CPS bind is then called with all its arguments, not over-applied to
            // build and apply a partial application.
            let mut spine: Vec<&mut Core> = Vec::new();
            let mut h = c;
            while let Core::App(f, a) = h {
                spine.push(&mut **a);
                h = &mut **f;
            }
            spine.reverse();
            let wants = match &*h {
                Core::Var(g) => calls.get(g.as_str()),
                _ => None,
            };
            for (j, a) in spine.iter_mut().enumerate() {
                let (n, k) = {
                    let (ps, body) = params(a);
                    if ps.is_empty() {
                        (0, 0)
                    } else {
                        let want = wants.and_then(|w| w.get(j)).copied().unwrap_or(0).min(8);
                        let mut fuel = CHEAP_ARITY_FUEL;
                        let k = match cheap_arity(body, globals, local, &mut fuel) {
                            BOTTOM => 0,
                            k => k.min(8),
                        };
                        (ps.len(), k.max(want.saturating_sub(ps.len())))
                    }
                };
                if n > 0 {
                    for _ in 0..k {
                        add_param(a, fresh);
                    }
                }
                eta_locals(a, globals, calls, local, fresh);
            }
            eta_locals(h, globals, calls, local, fresh);
        }
        Core::Lam(_, b) => eta_locals(b, globals, calls, local, fresh),
        Core::Let(binds, body) => {
            for (x, r) in binds.iter() {
                // A function, or a partial application (`return ()`).
                let n = match value_arity(r) {
                    0 => {
                        let mut fuel = CHEAP_ARITY_FUEL;
                        cheap_arity(r, globals, local, &mut fuel)
                    }
                    n => n,
                };
                if n > 0 && n != BOTTOM {
                    local.insert(x.clone(), n);
                }
            }
            let single = binds.len() == 1;
            for (x, r) in binds.iter_mut() {
                if let Some((n, k)) = expand_by_k(r, x, globals, local)
                    .or_else(|| single.then(|| call_arity_expand_by_one(r, x, body).map(|n| (n, 1))).flatten())
                {
                    local.insert(x.clone(), n + k);
                    for _ in 0..k {
                        add_param(r, fresh);
                    }
                }
                eta_locals(r, globals, calls, local, fresh);
            }
            eta_locals(body, globals, calls, local, fresh);
        }
        Core::Case(s, _, alts) => {
            eta_locals(s, globals, calls, local, fresh);
            for a in alts {
                let (Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b)) = a;
                eta_locals(b, globals, calls, local, fresh);
            }
        }
        Core::Con(_, args) | Core::Prim(_, args) => args.iter_mut().for_each(|a| eta_locals(a, globals, calls, local, fresh)),
    }
}

/// Collects globals `h` to which `e` directly passes any parameter `p in ps` as an argument.
fn collect_param_callees<'a>(e: &'a Core, ps: &[&'a str], out: &mut HashSet<&'a str>) {
    match e {
        Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
        Core::App(..) => {
            let mut h = e;
            let mut passed_param = false;
            while let Core::App(f, a) = h {
                if let Core::Var(v) = &**a {
                    if ps.contains(&v.as_str()) {
                        passed_param = true;
                    }
                } else {
                    collect_param_callees(a, ps, out);
                }
                h = f;
            }
            if passed_param {
                if let Core::Var(g) = h {
                    if !ps.contains(&g.as_str()) {
                        out.insert(g.as_str());
                    }
                }
            }
            if !matches!(h, Core::Var(_)) {
                collect_param_callees(h, ps, out);
            }
        }
        Core::Lam(_, b) => collect_param_callees(b, ps, out),
        Core::Let(bs, body) => {
            for (_, r) in bs {
                collect_param_callees(r, ps, out);
            }
            collect_param_callees(body, ps, out);
        }
        Core::Case(s, _, alts) => {
            collect_param_callees(s, ps, out);
            for a in alts {
                let (Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b)) = a;
                collect_param_callees(b, ps, out);
            }
        }
        Core::Con(_, args) | Core::Prim(_, args) => {
            for a in args {
                collect_param_callees(a, ps, out);
            }
        }
    }
}

/// Computes `param_call_arities` restricted to the depth <= 3 parameter-passing callee closure of
/// `wanted`, producing identical entries for every global in `wanted` as full `param_call_arities`.
fn param_call_arities_for<'a>(
    binds: &'a [TopBind],
    index: &HashMap<&str, usize>,
    wanted: &HashSet<&str>,
    body_of: &impl Fn(usize) -> &'a Core,
) -> HashMap<String, Vec<usize>> {
    let mut visited: HashSet<usize> = HashSet::default();
    let mut frontier: Vec<usize> = Vec::new();
    for &name in wanted {
        if let Some(&idx) = index.get(name) {
            if !is_rule_binding(&binds[idx].name) && visited.insert(idx) {
                frontier.push(idx);
            }
        }
    }
    let mut candidates: Vec<(&str, Vec<&str>, &Core)> = Vec::new();
    for depth in 0..4 {
        let mut next_names: HashSet<&str> = HashSet::default();
        for &idx in &frontier {
            let (ps, body) = params(body_of(idx));
            if ps.is_empty() || (0..ps.len()).any(|i| ps[i + 1..].contains(&ps[i])) {
                continue;
            }
            if depth < 3 {
                collect_param_callees(body, &ps, &mut next_names);
            }
            candidates.push((binds[idx].name.as_str(), ps, body));
        }
        if depth == 3 || next_names.is_empty() {
            break;
        }
        frontier.clear();
        for name in next_names {
            if let Some(&idx) = index.get(name) {
                if !is_rule_binding(&binds[idx].name) && visited.insert(idx) {
                    frontier.push(idx);
                }
            }
        }
        if frontier.is_empty() {
            break;
        }
    }
    solve_param_call_arities(&candidates)
}

/// For each global function, the number of arguments each parameter is always applied to: a
/// parameter used only as the head of calls of at least `n` arguments (or passed on to such a
/// parameter of a global) is `n`, and 0 otherwise. A lambda passed for it may take `n`
/// parameters: no partial application of it is ever made, so none is shared, and the work its
/// body does before answering a function is done once per call either way (`parserBind m k`
/// applies `k` to six arguments, `bindIO m k` to two).
#[cfg(test)]
fn param_call_arities(binds: &[TopBind]) -> HashMap<String, Vec<usize>> {
    let candidates: Vec<(&str, Vec<&str>, &Core)> = binds
        .iter()
        .filter_map(|b| {
            if is_rule_binding(&b.name) {
                return None;
            }
            let (ps, body) = params(&b.body);
            if ps.is_empty() {
                return None;
            }
            for i in 0..ps.len() {
                if ps[i + 1..].contains(&ps[i]) {
                    return None;
                }
            }
            Some((b.name.as_str(), ps, body))
        })
        .collect();
    solve_param_call_arities(&candidates)
}

fn solve_param_call_arities(candidates: &[(&str, Vec<&str>, &Core)]) -> HashMap<String, Vec<usize>> {
    fn walk<'a>(
        e: &'a Core,
        ps: &[&'a str],
        mins: &mut [usize],
        nonzero: &mut usize,
        calls: &HashMap<String, Vec<usize>>,
        scratch: &mut Vec<&'a Core>,
        passed_to_global: &mut bool,
    ) {
        if *nonzero == 0 {
            return;
        }
        #[inline]
        fn use_at(v: &str, n: usize, ps: &[&str], mins: &mut [usize], nonzero: &mut usize) {
            if let Some(idx) = ps.iter().position(|&p| p == v) {
                let prev = mins[idx];
                let next = prev.min(n);
                mins[idx] = next;
                if prev != 0 && next == 0 {
                    *nonzero -= 1;
                }
            }
        }
        match e {
            Core::Var(v) => use_at(v, 0, ps, mins, nonzero),
            Core::Lit(_) | Core::Fail(_) => {}
            Core::App(..) => {
                let start = scratch.len();
                let mut h = e;
                while let Core::App(f, a) = h {
                    scratch.push(&**a);
                    h = &**f;
                }
                let end = scratch.len();
                scratch[start..end].reverse();
                let nargs = end - start;
                let (head_is_global, wants) = match h {
                    Core::Var(v) => {
                        if let Some(idx) = ps.iter().position(|&p| p == v.as_str()) {
                            let prev = mins[idx];
                            let next = prev.min(nargs);
                            mins[idx] = next;
                            if prev != 0 && next == 0 {
                                *nonzero -= 1;
                            }
                            (false, None)
                        } else {
                            (true, calls.get(v.as_str()))
                        }
                    }
                    _ => {
                        walk(h, ps, mins, nonzero, calls, scratch, passed_to_global);
                        (false, None)
                    }
                };
                for j in 0..nargs {
                    if *nonzero == 0 {
                        break;
                    }
                    let a = scratch[start + j];
                    match a {
                        Core::Var(v) => {
                            if let Some(idx) = ps.iter().position(|&p| p == v.as_str()) {
                                if head_is_global {
                                    *passed_to_global = true;
                                }
                                let want = wants.and_then(|w| w.get(j)).copied().unwrap_or(0);
                                let prev = mins[idx];
                                let next = prev.min(want);
                                mins[idx] = next;
                                if prev != 0 && next == 0 {
                                    *nonzero -= 1;
                                }
                            }
                        }
                        _ => walk(a, ps, mins, nonzero, calls, scratch, passed_to_global),
                    }
                }
                scratch.truncate(start);
            }
            Core::Lam(x, b) => {
                use_at(x, 0, ps, mins, nonzero);
                walk(b, ps, mins, nonzero, calls, scratch, passed_to_global);
            }
            Core::Let(bs, body) => {
                for (x, r) in bs {
                    use_at(x, 0, ps, mins, nonzero);
                    walk(r, ps, mins, nonzero, calls, scratch, passed_to_global);
                    if *nonzero == 0 {
                        return;
                    }
                }
                walk(body, ps, mins, nonzero, calls, scratch, passed_to_global);
            }
            Core::Case(s, x, alts) => {
                use_at(x, 0, ps, mins, nonzero);
                walk(s, ps, mins, nonzero, calls, scratch, passed_to_global);
                for a in alts {
                    if *nonzero == 0 {
                        return;
                    }
                    match a {
                        Alt::Con(_, xs, b) => {
                            for x in xs {
                                use_at(x, 0, ps, mins, nonzero);
                            }
                            walk(b, ps, mins, nonzero, calls, scratch, passed_to_global);
                        }
                        Alt::Lit(_, b) | Alt::Default(b) => walk(b, ps, mins, nonzero, calls, scratch, passed_to_global),
                    }
                }
            }
            Core::Con(_, args) | Core::Prim(_, args) => {
                for a in args {
                    if *nonzero == 0 {
                        return;
                    }
                    walk(a, ps, mins, nonzero, calls, scratch, passed_to_global);
                }
            }
        }
    }
    if candidates.is_empty() {
        return HashMap::default();
    }
    // Round 0 reads an empty map so results are order-independent and match 4-round propagation
    // identically between full and scoped queries. Candidates that never pass a parameter to
    // another global are already at their final fixed point and skipped in rounds 1..3.
    let empty_calls: HashMap<String, Vec<usize>> = HashMap::default();
    let mut calls: HashMap<String, Vec<usize>> = HashMap::default();
    let mut fixed_calls: HashMap<String, Vec<usize>> = HashMap::default();
    let mut active_indices: Vec<usize> = Vec::new();
    let mut scratch: Vec<&Core> = Vec::with_capacity(32);
    let mut mins: Vec<usize> = Vec::with_capacity(16);
    for (ci, &(name, ref ps, body)) in candidates.iter().enumerate() {
        mins.clear();
        mins.resize(ps.len(), usize::MAX);
        let mut nonzero = ps.len();
        let mut passed_to_global = false;
        scratch.clear();
        walk(body, ps, &mut mins, &mut nonzero, &empty_calls, &mut scratch, &mut passed_to_global);
        if passed_to_global {
            active_indices.push(ci);
        }
        if nonzero > 0 && mins.iter().any(|&n| n != usize::MAX && n > 0) {
            let v: Vec<usize> = mins.iter().map(|&n| if n != usize::MAX { n } else { 0 }).collect();
            if passed_to_global {
                calls.insert(name.to_string(), v);
            } else {
                fixed_calls.insert(name.to_string(), v.clone());
                calls.insert(name.to_string(), v);
            }
        }
    }
    if calls.is_empty() || active_indices.is_empty() {
        return calls;
    }
    for _ in 1..4 {
        let mut next = fixed_calls.clone();
        for &ci in &active_indices {
            let &(name, ref ps, body) = &candidates[ci];
            mins.clear();
            mins.resize(ps.len(), usize::MAX);
            let mut nonzero = ps.len();
            let mut dummy = false;
            scratch.clear();
            walk(body, ps, &mut mins, &mut nonzero, &calls, &mut scratch, &mut dummy);
            if nonzero > 0 && mins.iter().any(|&n| n != usize::MAX && n > 0) {
                let v: Vec<usize> = mins.iter().map(|&n| if n != usize::MAX { n } else { 0 }).collect();
                next.insert(name.to_string(), v);
            }
        }
        if next == calls {
            break;
        }
        calls = next;
    }
    calls
}

/// Bound on nodes inspected per `cheap_arity` / `is_cheap_value` query so deeply nested
/// monadic chains and giant constructor literals stay linear rather than quadratic.
const CHEAP_ARITY_FUEL: usize = 2048;

/// How many arguments an expression takes after only cheap work (`BOTTOM` when it fails):
/// 0 when it does any real work first (a call, a case of a call, a let of a thunk).
fn cheap_arity<A: ArityLookup>(e: &Core, globals: &A, local: &mut HashMap<String, usize>, fuel: &mut usize) -> usize {
    if *fuel == 0 {
        return 0;
    }
    *fuel -= 1;
    match e {
        Core::Fail(_) => BOTTOM,
        Core::Lam(_, b) => cheap_arity(b, globals, local, fuel).saturating_add(1),
        Core::Var(v) => local.get(v.as_str()).copied().or_else(|| globals.get_arity(v.as_str())).unwrap_or(0),
        Core::App(..) => {
            if let Some(l) = one_shot_lambda(e) {
                return cheap_arity(l, globals, local, fuel);
            }
            // The head first (a saturated call does work), then the arguments.
            let mut n = 0;
            let mut h = e;
            while let Core::App(f, _) = h {
                n += 1;
                h = f;
            }
            let Core::Var(f) = h else { return 0 };
            if n >= 1
                && (f.starts_with("GHC.Internal.Control.Exception.Base.")
                    || f.starts_with("Control.Exception.Base."))
                && matches!(
                    f.rsplit('.').next(),
                    Some("patError" | "irrefutPatError" | "nonExhaustiveGuardsError")
                )
            {
                return BOTTOM;
            }
            let arity_f = local.get(f.as_str()).copied().or_else(|| globals.get_arity(f.as_str())).unwrap_or(0);
            let k = if arity_f == BOTTOM { BOTTOM } else { arity_f.saturating_sub(n) };
            if k == 0 {
                return 0;
            }
            let mut h = e;
            while let Core::App(f, a) = h {
                if !is_cheap_value(a, globals, local, fuel) {
                    return 0;
                }
                h = f;
            }
            k
        }
        Core::Let(bs, body) => {
            if bs.iter().all(|(_, r)| is_cheap_value(r, globals, local, fuel)) {
                let mut saved: Vec<(String, Option<usize>)> = Vec::new();
                for (x, r) in bs {
                    let n = value_arity(r);
                    if n > 0 {
                        let prev = local.insert(x.clone(), n);
                        saved.push((x.clone(), prev));
                    }
                }
                let res = cheap_arity(body, globals, local, fuel);
                for (x, prev) in saved.into_iter().rev() {
                    match prev {
                        Some(p) => {
                            local.insert(x, p);
                        }
                        None => {
                            local.remove(&x);
                        }
                    }
                }
                res
            } else {
                0
            }
        }
        Core::Case(s, _, alts) => {
            let cheap = match &**s {
                Core::Var(_) => true,
                Core::Prim(p, args) => is_cheap_arity_prim(p, args),
                _ => false,
            };
            if !cheap {
                return 0;
            }
            let mut min = BOTTOM;
            for a in alts {
                let (Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b)) = a;
                let k = cheap_arity(b, globals, local, fuel);
                if k == 0 {
                    return 0;
                }
                if k < min {
                    min = k;
                }
            }
            min
        }
        Core::Prim(p, args) => {
            if p == "raise#" && args.len() == 1 {
                BOTTOM
            } else if matches!(p.as_str(), "unsafeCoerce" | "unsafeCoerce#" | "oneShot" | "inline" | "noinline")
                && args.len() == 1
            {
                cheap_arity(&args[0], globals, local, fuel)
            } else if p == "seq" && args.len() == 2 && is_cheap_value(&args[0], globals, local, fuel) {
                cheap_arity(&args[1], globals, local, fuel)
            } else {
                0
            }
        }
        Core::Lit(_) | Core::Con(..) => 0,
    }
}

/// An expression whose evaluation does no work worth sharing: an atom, a constructor of cheap
/// values (`Just (c, cs)`: only allocation), or a function value (after cheap work).
fn is_cheap_value<A: ArityLookup>(e: &Core, globals: &A, local: &mut HashMap<String, usize>, fuel: &mut usize) -> bool {
    if *fuel == 0 {
        return false;
    }
    *fuel -= 1;
    match e {
        _ if is_atom(e) => true,
        Core::Lit(_) => true,
        Core::Con(_, args) => args.iter().all(|a| is_cheap_value(a, globals, local, fuel)),
        Core::Prim(p, args) if is_total_prim_op(p, args) => {
            args.iter().all(|a| is_cheap_value(a, globals, local, fuel))
        }
        _ => {
            let k = cheap_arity(e, globals, local, fuel);
            k >= 1 && k != BOTTOM
        }
    }
}

/// A global bound to a constructor application with fields that are not atoms (a dictionary
/// with a default method, say) gets those fields as globals of their own, `g%f<i>`: then the
/// global is known (see `pass`), and cases of it select their field, as they do for
/// dictionaries of atoms. A top-level binding is as lazy and shared as the field was.
/// Unties a top-level dictionary knot or let-wrapped dictionary constructor:
///   `owner = let d1 = e1; ... in let this = [D:C ...] in this`
///   `owner = let d1 = e1; ... in [D:C ...]`
/// Since `owner` is top-level (no enclosing locals), lifting helper bindings to top-level
/// globals `{owner}%l{run}_{k}` preserves exact laziness and sharing while exposing
/// `owner = [D:C ...]` as a known dictionary constructor.
fn untie_top_dict_let(
    owner: &str,
    body: &mut Core,
    run: u32,
    extra: &mut Vec<TopBind>,
    budget: &mut usize,
) {
    if !matches!(body, Core::Let(..)) {
        return;
    }
    let mut cur = &*body;
    let mut layer_info: Vec<Vec<(&str, bool)>> = Vec::new();
    let mut total_binds = 0usize;
    while let Core::Let(bs, inner) = cur {
        let mut row = Vec::with_capacity(bs.len());
        for (x, r) in bs {
            if x == owner {
                return;
            }
            let is_dict = matches!(r, Core::Con(con, _) if is_dict_con(con));
            row.push((x.as_str(), is_dict));
        }
        total_binds += bs.len();
        layer_info.push(row);
        cur = inner;
    }
    let this_target: Option<(usize, usize)> = match cur {
        Core::Con(con, _) if is_dict_con(con) => None,
        Core::Var(v) => {
            let mut found = None;
            for (li, row) in layer_info.iter().enumerate().rev() {
                if let Some(bi) = row.iter().rposition(|(x, _)| *x == v.as_str()) {
                    if row[bi].1 {
                        found = Some((li, bi));
                    }
                    break;
                }
            }
            match found {
                Some(pos) => Some(pos),
                None => return,
            }
        }
        _ => return,
    };
    let helpers = total_binds - usize::from(this_target.is_some());
    if helpers > *budget {
        return;
    }
    let n_layers = layer_info.len();
    drop(layer_info);
    let mut expr = take(body);
    let mut helper_k = 0usize;
    let mut captured_con: Option<Core> = None;
    for li in 0..n_layers {
        let Core::Let(mut bs, mut inner) = expr else { unreachable!() };
        let mut new_names = Vec::with_capacity(bs.len());
        for (bi, _) in bs.iter().enumerate() {
            if this_target == Some((li, bi)) {
                new_names.push(owner.to_string());
            } else {
                let g = format!("{owner}%l{run}_{helper_k}");
                helper_k += 1;
                new_names.push(g);
            }
        }
        let renames: Vec<(String, String)> = bs
            .iter()
            .zip(&new_names)
            .map(|((x, _), g)| (x.clone(), g.clone()))
            .collect();
        for (from, to) in &renames {
            for (_, r) in bs.iter_mut() {
                rename_free(r, from, to);
            }
            rename_free(&mut inner, from, to);
        }
        for (bi, ((_, rhs), g)) in bs.into_iter().zip(new_names).enumerate() {
            if this_target == Some((li, bi)) {
                captured_con = Some(rhs);
            } else {
                *budget -= 1;
                extra.push(TopBind { name: g, body: rhs });
            }
        }
        expr = *inner;
    }
    *body = captured_con.unwrap_or(expr);
}

fn float_con_fields(binds: &mut Vec<TopBind>, run: u32, budget: &mut usize) {
    // The fields of a dictionary built by an INLINE instance are INLINE too.
    let mut markers = inline_markers(binds);
    let initial_len = binds.len();
    let mut root_of: Vec<usize> = (0..initial_len).collect();
    let mut next_seq: Vec<usize> = vec![0; initial_len];
    let mut idx = 0;
    while idx < binds.len() && *budget > 0 {
        if is_rule_binding(&binds[idx].name) {
            idx += 1;
            continue;
        }
        let root = root_of[idx];
        let root_name = binds[root].name.clone();
        let owner = binds[idx].name.clone();
        let mut extra = Vec::new();
        untie_top_dict_let(&owner, &mut binds[idx].body, run, &mut extra, budget);
        if let Core::Con(con, fields) = &mut binds[idx].body {
            // Dictionaries float recursively so nested superclass dicts become known globals.
            // Plain data constructors only float one level of original top-level bindings;
            // recursing through static lists/tries/maps turns giant data tables into 100k+
            // top-level bindings.
            let float_fields = is_dict_con(con) || (idx < initial_len && !owner.contains("%f"));
            for (i, f) in fields.iter_mut().enumerate() {
                if !float_fields || *budget == 0 {
                    break;
                }
                if is_atom(f) {
                    continue;
                }
                let name = if idx < initial_len {
                    if run == 0 {
                        format!("{owner}%f{i}")
                    } else {
                        format!("{owner}%f{run}_{i}")
                    }
                } else {
                    let seq = next_seq[root];
                    next_seq[root] += 1;
                    format!("{root_name}%fn{run}_{seq}")
                };
                let mut body = std::mem::replace(f, Core::Var(name.clone()));
                if let Core::Let(mut inner, inner_body) = body {
                    if inner.len() == 1 && matches!(&*inner_body, Core::Var(v) if v == &inner[0].0) {
                        let (this, mut rhs) = inner.pop().unwrap();
                        rename_free(&mut rhs, &this, &name);
                        body = rhs;
                    } else {
                        body = Core::Let(inner, inner_body);
                    }
                }
                let method_marker = is_dict_con(con)
                    .then(|| crate::rename::inline_field_target(&owner, i))
                    .and_then(|target| markers.get(&target))
                    .cloned();
                let owner_inline = || {
                    markers
                        .get(&owner)
                        .filter(|suffix| suffix.starts_with('I'))
                        .cloned()
                };
                if let Some(suffix) = method_marker.or_else(owner_inline) {
                    markers.insert(name.clone(), suffix.clone());
                    extra.push(inline_marker(&name, &suffix));
                }
                *budget -= 1;
                extra.push(TopBind { name, body });
            }
        }
        let added = extra.len();
        binds.extend(extra);
        root_of.resize(root_of.len() + added, root);
        idx += 1;
    }
}

/// Class dictionaries built inside a function from globals only (a `Typeable (Maybe [Int])`,
/// a `Show [Int]`) become top-level bindings, built once, as GHC floats constant evidence:
/// otherwise each call builds the dictionary again (a TypeRep's fingerprint each time).
fn float_closed_dicts(binds: &mut Vec<TopBind>, run: u32, budget: &mut usize) {
    float_closed_dicts_filtered(binds, run, budget, None);
}

fn float_closed_dicts_filtered(
    binds: &mut Vec<TopBind>,
    run: u32,
    budget: &mut usize,
    only: Option<(usize, &HashSet<String>)>,
) {
    let fn_arity: HashMap<String, usize> = binds
        .iter()
        .filter(|b| !is_rule_binding(&b.name))
        .filter_map(|b| {
            let (a, _) = lambdas(&b.body);
            (a > 0).then(|| (b.name.clone(), a))
        })
        .collect();
    let mut extra = Vec::new();
    for (idx, b) in binds.iter_mut().enumerate() {
        if is_rule_binding(&b.name) {
            continue;
        }
        if let Some((first_new, changed)) = only {
            if idx < first_new && !changed.contains(&b.name) {
                continue;
            }
        }
        let mut n = 0;
        // Each run names its globals apart (`f%dict0_0`, then `f%dict1_0`): deterministic, so
        // that cached modules agree.
        let owner = format!("{}%dict{run}_", b.name);
        float_dicts_in(&mut b.body, &mut HashSet::default(), &fn_arity, false, only.is_none(), &owner, &mut n, &mut extra, budget);
    }
    binds.extend(extra);
}

/// A selection out of a dictionary variable: `case d of D:C .. s .. -> s`, nested
/// (`case di of D:Monad a .. -> case a of D:Applicative f .. -> f`, or with the inner case as
/// the scrutinee): the variable and the (constructor, field) steps.
type DictPath = Vec<(String, usize)>;

fn dict_projection(e: &Core) -> Option<(String, DictPath)> {
    let Core::Case(s, b, alts) = e else { return None };
    let [Alt::Con(con, vars, body)] = &alts[..] else { return None };
    if !is_dict_con(con) {
        return None;
    }
    let (root, mut path) = match &**s {
        Core::Var(v) => (v.clone(), Vec::new()),
        inner => dict_projection(inner)?,
    };
    match body {
        Core::Var(f) if f != b => {
            path.push((con.clone(), vars.iter().position(|v| v == f)?));
        }
        inner => {
            let (r, rest) = dict_projection(inner)?;
            path.push((con.clone(), vars.iter().position(|v| *v == r)?));
            path.extend(rest);
        }
    }
    Some((root, path))
}

/// Replaces unshadowed self-calls `(fn_name p1 ... pk)` with `replacement` inside a dictionary
/// builder's body.
fn replace_exact_self_call(c: &mut Core, fn_name: &str, params: &[String], replacement: &str) {
    let matches_call = {
        let mut args = Vec::new();
        let mut h = &*c;
        while let Core::App(f, a) = h {
            args.push(&**a);
            h = f;
        }
        args.reverse();
        matches!(h, Core::Var(v) if v == fn_name)
            && args.len() == params.len()
            && args
                .iter()
                .zip(params)
                .all(|(a, p)| matches!(a, Core::Var(v) if v == p))
    };
    if matches_call {
        *c = Core::Var(replacement.to_string());
        return;
    }
    match c {
        Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
        Core::App(f, a) => {
            replace_exact_self_call(f, fn_name, params, replacement);
            replace_exact_self_call(a, fn_name, params, replacement);
        }
        Core::Lam(x, b) => {
            if x != fn_name && !params.iter().any(|p| p == x) {
                replace_exact_self_call(b, fn_name, params, replacement);
            }
        }
        Core::Let(bs, body) => {
            let shadowed = bs
                .iter()
                .any(|(x, _)| x == fn_name || params.iter().any(|p| p == x));
            if !shadowed {
                for (_, r) in bs.iter_mut() {
                    replace_exact_self_call(r, fn_name, params, replacement);
                }
                replace_exact_self_call(body, fn_name, params, replacement);
            }
        }
        Core::Case(s, b, alts) => {
            replace_exact_self_call(s, fn_name, params, replacement);
            if b == fn_name || params.iter().any(|p| p == b) {
                return;
            }
            for a in alts {
                match a {
                    Alt::Con(_, vs, e) => {
                        if !vs.iter().any(|v| v == fn_name || params.iter().any(|p| p == v)) {
                            replace_exact_self_call(e, fn_name, params, replacement);
                        }
                    }
                    Alt::Lit(_, e) | Alt::Default(e) => {
                        replace_exact_self_call(e, fn_name, params, replacement);
                    }
                }
            }
        }
        Core::Con(_, args) | Core::Prim(_, args) => {
            for a in args {
                replace_exact_self_call(a, fn_name, params, replacement);
            }
        }
    }
}

/// Ties the recursive knot in parametric dictionary builders of the form
/// `f = \p1..pk -> let this = [D:Class ...] in this` by replacing self-calls `(f p1..pk)` inside
/// `this` with `this`. This avoids building a chain of duplicate dictionaries at runtime and makes
/// `f` non-recursive so closed applications (`$fOrd_10 $fOrdChar_11`) can specialise cleanly.
/// (A self-call passing a superclass of a parameter in place of another one is tied where the
/// builder is expanded at known dictionaries: `expand_closed_dict_apps`.)
fn tie_dict_builder_knots(binds: &mut [TopBind]) {
    for b in binds.iter_mut() {
        if is_rule_binding(&b.name) {
            continue;
        }
        let mut params = Vec::new();
        let mut cur = &mut b.body;
        while let Core::Lam(p, inner) = cur {
            params.push(p.clone());
            cur = inner;
        }
        if params.is_empty() {
            continue;
        }
        // Distinct parameter names and no shadowing of the global name.
        if params.iter().any(|p| p == &b.name) {
            continue;
        }
        let distinct: HashSet<&str> = params.iter().map(String::as_str).collect();
        if distinct.len() != params.len() {
            continue;
        }
        let Core::Let(bs, body) = cur else { continue };
        let [(this, rhs)] = &mut bs[..] else { continue };
        if !matches!(&**body, Core::Var(v) if v == this) {
            continue;
        }
        if !matches!(rhs, Core::Con(con, _) if is_dict_con(con)) {
            continue;
        }
        if this == &b.name || params.iter().any(|p| p == this) {
            continue;
        }
        let this_name = this.clone();
        replace_exact_self_call(rhs, &b.name, &params, &this_name);
    }
}

/// Specialises top-level closed dictionary applications `g = ($f... d1 ... dk)` (floated by
/// `float_closed_dicts`) when `$f...` is a non-recursive dictionary builder and at least one
/// argument is a known `D:` dictionary global. Deduplicates identical `(builder, args)` pairs into
/// aliases so `float_con_fields` exposes one canonical known `D:` dictionary of direct methods.
/// Bindings from `first_new` have priority within the budget, so the methods needed by a
/// specialised copy are available to the simplifier even when the older bindings fill the budget.
fn expand_closed_dict_apps(binds: &mut Vec<TopBind>, first_new: usize) {
    const MAX_BUILDER_SIZE: usize = 800;
    const MAX_EXPANSIONS: usize = 512;

    // A dictionary written in place as an argument of a closed application (`$fMonadStateReaderT
    // [D:MonadState ..]`, or a self-recursive `let this = [D:Class ..] in this` knot) becomes a
    // global of its own first, so the application has only globals as arguments (with nothing
    // bound around it, the argument's free variables are globals).
    let mut floated = Vec::new();
    for b in binds.iter_mut() {
        if is_rule_binding(&b.name) || !is_dict_rhs(&b.body) || !matches!(&b.body, Core::App(..)) {
            continue;
        }
        let mut i = 0;
        let mut cur = &mut b.body;
        while let Core::App(f, a) = cur {
            let is_inline_con = matches!(&**a, Core::Con(k, _) if is_dict_con(k));
            let is_inline_knot = matches!(
                &**a,
                Core::Let(bs, body)
                    if matches!(
                        (&bs[..], &**body),
                        ([(this, Core::Con(k, _))], Core::Var(v)) if v == this && is_dict_con(k)
                    )
            );
            if is_inline_con || is_inline_knot {
                let n = FRESH.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
                let name = format!("{}%arg{i}_{n}", b.name);
                let mut body = std::mem::replace(&mut **a, Core::Var(name.clone()));
                if is_inline_knot {
                    if let Core::Let(mut bs, _) = body {
                        let (this, mut con_expr) = bs.pop().expect("single knot binding");
                        rename_free(&mut con_expr, &this, &name);
                        body = con_expr;
                    }
                }
                floated.push(TopBind { name, body });
            }
            i += 1;
            cur = f;
        }
    }
    binds.extend(floated);
    let markers = inline_markers(binds);
    let mut new_markers = Vec::new();

    let all_globals: HashSet<String> = binds.iter().map(|b| b.name.clone()).collect();
    let mut known_dicts: HashSet<String> = HashSet::default();
    for b in binds.iter() {
        if matches!(&b.body, Core::Con(con, _) if is_dict_con(con)) {
            known_dicts.insert(b.name.clone());
        }
    }
    loop {
        let mut added = false;
        for b in binds.iter() {
            if let Core::Var(v) = &b.body {
                if known_dicts.contains(v) && known_dicts.insert(b.name.clone()) {
                    added = true;
                }
            }
        }
        if !added {
            break;
        }
    }

    struct DictBuilder {
        params: Vec<String>,
        this: Option<String>,
        con_expr: Core,
    }

    let mut builders: HashMap<String, DictBuilder> = HashMap::default();
    for b in binds.iter() {
        if is_rule_binding(&b.name) || size(&b.body, MAX_BUILDER_SIZE + 1) > MAX_BUILDER_SIZE {
            continue;
        }
        let mut params = Vec::new();
        let mut cur = &b.body;
        while let Core::Lam(p, inner) = cur {
            params.push(p.clone());
            cur = inner;
        }
        if params.is_empty() {
            continue;
        }
        // A recursive builder only through calls of it with all its arguments (each is looked at
        // when it is expanded, `tie_known_self_calls`).
        if mentions(cur, &b.name) && !only_full_calls(cur, &b.name, params.len()) {
            continue;
        }
        let distinct: HashSet<&str> = params.iter().map(String::as_str).collect();
        if distinct.len() != params.len() {
            continue;
        }
        let parsed = match cur {
            Core::Con(con, _) if is_dict_con(con) => Some((None, cur.clone())),
            Core::Let(bs, body) => match (&bs[..], &**body) {
                ([(this, rhs @ Core::Con(con, _))], Core::Var(v))
                    if v == this && is_dict_con(con) && !params.iter().any(|p| p == this) =>
                {
                    Some((Some(this.clone()), rhs.clone()))
                }
                _ => None,
            },
            _ => None,
        };
        if let Some((this, con_expr)) = parsed {
            builders.insert(b.name.clone(), DictBuilder { params, this, con_expr });
        }
    }
    if builders.is_empty() {
        return;
    }

    // The dictionaries known as values (constructors, and aliases of them), to evaluate the
    // arguments of an expanded builder's self-calls.
    let mut known_values: HashMap<String, Core> = binds
        .iter()
        .filter(|b| !is_rule_binding(&b.name) && matches!(&b.body, Core::Var(_) | Core::Con(..)))
        .map(|b| (b.name.clone(), b.body.clone()))
        .collect();
    let mut fresh = FRESH.load(std::sync::atomic::Ordering::Relaxed);
    let mut expanded: HashMap<(String, Vec<String>), String> = HashMap::default();
    let mut total = 0usize;

    for _ in 0..4 {
        let mut changed = false;
        let (older, newer) = binds.split_at_mut(first_new);
        for b in newer.iter_mut().chain(older) {
            if is_rule_binding(&b.name) || !matches!(&b.body, Core::App(..)) {
                continue;
            }
            let mut args = Vec::new();
            let mut head = &b.body;
            while let Core::App(f, a) = head {
                args.push(&**a);
                head = f;
            }
            args.reverse();
            let Core::Var(f_name) = head else { continue };
            let Some(builder) = builders.get(f_name.as_str()) else { continue };
            if args.len() != builder.params.len() {
                continue;
            }
            let mut arg_names = Vec::with_capacity(args.len());
            let mut all_valid = true;
            let mut has_known_dict = false;
            for a in &args {
                let Core::Var(g) = a else {
                    all_valid = false;
                    break;
                };
                if g == &b.name || !all_globals.contains(g) {
                    all_valid = false;
                    break;
                }
                if known_dicts.contains(g) {
                    has_known_dict = true;
                }
                arg_names.push(g.clone());
            }
            if !all_valid || !has_known_dict {
                continue;
            }
            let own: Vec<String> = arg_names.iter().map(|a| resolve_known(a, &known_values)).collect();
            let key = (f_name.clone(), own.clone());
            if let Some(prev) = expanded.get(&key) {
                if prev != &b.name {
                    b.body = Core::Var(prev.clone());
                    known_values.insert(b.name.clone(), Core::Var(prev.clone()));
                    known_dicts.insert(b.name.clone());
                    changed = true;
                }
                continue;
            }
            if total >= MAX_EXPANSIONS {
                continue;
            }
            let marker = markers.get(f_name.as_str()).filter(|suffix| suffix.starts_with('I'));
            let mut body = builder.con_expr.clone();
            let mut protected = all_globals.clone();
            for p in &builder.params {
                protected.insert(p.clone());
            }
            if let Some(this) = &builder.this {
                protected.insert(this.clone());
            }
            uniquify(&mut body, &protected, &mut HashSet::default(), &mut HashMap::default(), &mut fresh);
            for (p, arg) in builder.params.iter().zip(&arg_names) {
                rename_free(&mut body, p, arg);
            }
            if let Some(this) = &builder.this {
                rename_free(&mut body, this, &b.name);
            }
            tie_known_self_calls(&mut body, f_name, &own, &b.name, &known_values);
            known_values.insert(b.name.clone(), body.clone());
            if let Core::Con(_, fields) = &body {
                for i in 0..fields.len() {
                    let method = crate::rename::inline_field_target(f_name, i);
                    if let Some(suffix) = markers.get(&method) {
                        let target = crate::rename::inline_field_target(&b.name, i);
                        new_markers.push(inline_marker(&target, suffix));
                    }
                }
            }
            b.body = body;
            // Keep the builder's hint for generated fields without a method pragma.
            if let Some(suffix) = marker {
                new_markers.push(inline_marker(&b.name, suffix));
            }
            expanded.insert(key, b.name.clone());
            known_dicts.insert(b.name.clone());
            total += 1;
            changed = true;
        }
        if !changed {
            break;
        }
    }
    FRESH.store(fresh, std::sync::atomic::Ordering::Relaxed);
    binds.extend(new_markers);
}

/// Whether every occurrence of `f` in `e` is the head of a call with at least `k` arguments.
fn only_full_calls(e: &Core, f: &str, k: usize) -> bool {
    match e {
        Core::Var(v) => v != f,
        Core::Lit(_) | Core::Fail(_) => true,
        Core::App(..) => {
            let mut n = 0;
            let mut h = e;
            let mut ok = true;
            while let Core::App(g, a) = h {
                ok &= only_full_calls(a, f, k);
                n += 1;
                h = g;
            }
            ok && (matches!(h, Core::Var(v) if v == f) && n >= k || only_full_calls(h, f, k))
        }
        Core::Lam(_, b) => only_full_calls(b, f, k),
        Core::Let(bs, b) => bs.iter().all(|(_, r)| only_full_calls(r, f, k)) && only_full_calls(b, f, k),
        Core::Case(sc, _, alts) => {
            only_full_calls(sc, f, k)
                && alts.iter().all(|a| {
                    let (Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b)) = a;
                    only_full_calls(b, f, k)
                })
        }
        Core::Con(_, args) | Core::Prim(_, args) => args.iter().all(|a| only_full_calls(a, f, k)),
    }
}

/// A known dictionary global through its aliases.
fn resolve_known(g: &str, known: &HashMap<String, Core>) -> String {
    let mut cur = g.to_string();
    for _ in 0..16 {
        match known.get(cur.as_str()) {
            Some(Core::Var(next)) => cur = next.clone(),
            _ => break,
        }
    }
    cur
}

/// The known dictionary global an argument is: a global, or a selection out of one
/// (`case $fMonadIdentity of D:Monad a .. -> case a of D:Applicative f .. -> f`), followed through
/// the known dictionary constructors.
fn known_dict_value(e: &Core, known: &HashMap<String, Core>) -> Option<String> {
    match e {
        Core::Var(g) => Some(resolve_known(g, known)),
        _ => {
            let (root, path) = dict_projection(e)?;
            let mut cur = resolve_known(&root, known);
            for (k, i) in path {
                let Some(Core::Con(con, fields)) = known.get(cur.as_str()) else { return None };
                let Some(Core::Var(next)) = fields.get(i) else { return None };
                if *con != k {
                    return None;
                }
                cur = resolve_known(next, known);
            }
            Some(cur)
        }
    }
}

/// In the copy of builder `f` expanded at the dictionaries `own` as the global `this`, a call
/// of `f` whose arguments are known to be those very dictionaries is `this`: the instance's own
/// dictionary rebuilt inside it (`$fApplicativeStateT_2 (Functor of dm) dm`, the `Functor` of the
/// `Monad m` given). A call at other dictionaries, as a method recursing at another instance of
/// its class makes (`C (b, b)` inside `C (a, b)`), is left: it builds that other dictionary.
fn tie_known_self_calls(c: &mut Core, f: &str, own: &[String], this: &str, known: &HashMap<String, Core>) {
    if let Core::App(..) = c {
        let mut args = Vec::new();
        let mut h = &*c;
        while let Core::App(g, a) = h {
            args.push(&**a);
            h = g;
        }
        args.reverse();
        if matches!(h, Core::Var(v) if v == f)
            && args.len() == own.len()
            && args.iter().zip(own).all(|(a, o)| known_dict_value(a, known).is_some_and(|v| v == *o))
        {
            *c = Core::Var(this.to_string());
            return;
        }
    }
    match c {
        Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
        Core::App(g, a) => {
            tie_known_self_calls(g, f, own, this, known);
            tie_known_self_calls(a, f, own, this, known);
        }
        Core::Lam(_, b) => tie_known_self_calls(b, f, own, this, known),
        Core::Let(bs, b) => {
            for (_, r) in bs.iter_mut() {
                tie_known_self_calls(r, f, own, this, known);
            }
            tie_known_self_calls(b, f, own, this, known);
        }
        Core::Case(sc, _, alts) => {
            tie_known_self_calls(sc, f, own, this, known);
            for a in alts {
                let (Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b)) = a;
                tie_known_self_calls(b, f, own, this, known);
            }
        }
        Core::Con(_, args) | Core::Prim(_, args) => args.iter_mut().for_each(|a| tie_known_self_calls(a, f, own, this, known)),
    }
}

/// Renames the free occurrences of `from`: not under a binder of the same name (names are not
/// yet unique before the first pass).
fn rename_free(c: &mut Core, from: &str, to: &str) {
    match c {
        Core::Var(v) => {
            if v == from {
                *v = to.to_string();
            }
        }
        Core::Lit(_) | Core::Fail(_) => {}
        Core::App(f, a) => {
            rename_free(f, from, to);
            rename_free(a, from, to);
        }
        Core::Lam(x, b) => {
            if x != from {
                rename_free(b, from, to);
            }
        }
        Core::Let(bs, body) => {
            if bs.iter().all(|(x, _)| x != from) {
                bs.iter_mut().for_each(|(_, r)| rename_free(r, from, to));
                rename_free(body, from, to);
            }
        }
        Core::Case(sc, b, alts) => {
            rename_free(sc, from, to);
            if b != from {
                for a in alts {
                    match a {
                        Alt::Con(_, vs, e) => {
                            if !vs.iter().any(|v| v == from) {
                                rename_free(e, from, to);
                            }
                        }
                        Alt::Lit(_, e) | Alt::Default(e) => rename_free(e, from, to),
                    }
                }
            }
        }
        Core::Con(_, args) | Core::Prim(_, args) => args.iter_mut().for_each(|a| rename_free(a, from, to)),
    }
}

fn is_dict_con(name: &str) -> bool {
    name.rsplit('.').next().is_some_and(|c| c.starts_with("D:"))
}

fn is_dict_rhs(e: &Core) -> bool {
    match e {
        Core::Con(k, _) => is_dict_con(k),
        Core::App(..) => {
            let mut h = e;
            while let Core::App(f, _) = h {
                h = f;
            }
            matches!(h, Core::Var(f) if f.rsplit('.').next().is_some_and(|c| c.starts_with("$f") && !c.contains('%')))
        }
        _ => false,
    }
}

/// Whether a dictionary field is a pure value (no work to duplicate if projected out of a
/// local dictionary constructor).
fn is_safe_dict_field(e: &Core) -> bool {
    match e {
        Core::Var(_) | Core::Lit(_) | Core::Lam(..) => true,
        Core::App(..) if one_shot_lambda(e).is_some() => true,
        Core::Con(_, args) => args.iter().all(is_safe_dict_field),
        Core::Let(bs, body) => bs.iter().all(|(_, r)| is_safe_dict_field(r)) && is_safe_dict_field(body),
        _ => false,
    }
}

/// Collects dependencies of `e` on other bindings in `group_idx` (excluding `self_idx`).
/// Returns `false` if `e` mentions any variable in `locals`.
fn collect_dict_deps(
    e: &Core,
    locals: &HashSet<String>,
    group_idx: &HashMap<&str, usize>,
    self_idx: usize,
    deps: &mut HashSet<usize>,
) -> bool {
    match e {
        Core::Var(v) => {
            if locals.contains(v.as_str()) {
                return false;
            }
            if let Some(&j) = group_idx.get(v.as_str()) {
                if j != self_idx {
                    deps.insert(j);
                }
            }
            true
        }
        Core::Lit(_) | Core::Fail(_) => true,
        Core::App(f, a) => {
            collect_dict_deps(f, locals, group_idx, self_idx, deps)
                && collect_dict_deps(a, locals, group_idx, self_idx, deps)
        }
        Core::Lam(_, b) => collect_dict_deps(b, locals, group_idx, self_idx, deps),
        Core::Let(bs, body) => {
            bs.iter().all(|(_, r)| collect_dict_deps(r, locals, group_idx, self_idx, deps))
                && collect_dict_deps(body, locals, group_idx, self_idx, deps)
        }
        Core::Case(s, _, alts) => {
            collect_dict_deps(s, locals, group_idx, self_idx, deps)
                && alts.iter().all(|a| match a {
                    Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => {
                        collect_dict_deps(b, locals, group_idx, self_idx, deps)
                    }
                })
        }
        Core::Con(_, args) | Core::Prim(_, args) => {
            args.iter().all(|a| collect_dict_deps(a, locals, group_idx, self_idx, deps))
        }
    }
}

/// Simultaneous `rename_free` for many variables in one traversal.
fn rename_free_many(
    c: &mut Core,
    renames: &HashMap<String, String>,
    shadowed: &mut HashMap<String, usize>,
) {
    match c {
        Core::Var(v) => {
            if !shadowed.contains_key(v.as_str()) {
                if let Some(to) = renames.get(v.as_str()) {
                    *v = to.clone();
                }
            }
        }
        Core::Lit(_) | Core::Fail(_) => {}
        Core::App(f, a) => {
            rename_free_many(f, renames, shadowed);
            rename_free_many(a, renames, shadowed);
        }
        Core::Lam(x, b) => {
            let s = renames.contains_key(x.as_str());
            if s {
                *shadowed.entry(x.clone()).or_insert(0) += 1;
            }
            rename_free_many(b, renames, shadowed);
            if s {
                let e = shadowed.get_mut(x.as_str()).unwrap();
                *e -= 1;
                if *e == 0 {
                    shadowed.remove(x.as_str());
                }
            }
        }
        Core::Let(bs, body) => {
            let mut added = Vec::new();
            for (x, _) in bs.iter() {
                if renames.contains_key(x.as_str()) {
                    *shadowed.entry(x.clone()).or_insert(0) += 1;
                    added.push(x.clone());
                }
            }
            for (_, r) in bs.iter_mut() {
                rename_free_many(r, renames, shadowed);
            }
            rename_free_many(body, renames, shadowed);
            for x in added {
                let e = shadowed.get_mut(x.as_str()).unwrap();
                *e -= 1;
                if *e == 0 {
                    shadowed.remove(x.as_str());
                }
            }
        }
        Core::Case(sc, b, alts) => {
            rename_free_many(sc, renames, shadowed);
            let sb = renames.contains_key(b.as_str());
            if sb {
                *shadowed.entry(b.clone()).or_insert(0) += 1;
            }
            for a in alts {
                match a {
                    Alt::Con(_, vs, e) => {
                        let mut added = Vec::new();
                        for v in vs.iter() {
                            if renames.contains_key(v.as_str()) {
                                *shadowed.entry(v.clone()).or_insert(0) += 1;
                                added.push(v.clone());
                            }
                        }
                        rename_free_many(e, renames, shadowed);
                        for v in added {
                            let e = shadowed.get_mut(v.as_str()).unwrap();
                            *e -= 1;
                            if *e == 0 {
                                shadowed.remove(v.as_str());
                            }
                        }
                    }
                    Alt::Lit(_, e) | Alt::Default(e) => rename_free_many(e, renames, shadowed),
                }
            }
            if sb {
                let e = shadowed.get_mut(b.as_str()).unwrap();
                *e -= 1;
                if *e == 0 {
                    shadowed.remove(b.as_str());
                }
            }
        }
        Core::Con(_, args) | Core::Prim(_, args) => {
            args.iter_mut().for_each(|a| rename_free_many(a, renames, shadowed));
        }
    }
}

fn mentions_any_local(e: &Core, locals: &HashSet<String>) -> bool {
    fn go(e: &Core, locals: &HashSet<String>, bound: &mut Vec<String>) -> bool {
        match e {
            Core::Var(v) => locals.contains(v.as_str()) && !bound.iter().any(|b| b == v),
            Core::Lit(_) | Core::Fail(_) => false,
            Core::App(f, a) => go(f, locals, bound) || go(a, locals, bound),
            Core::Lam(x, b) => {
                let saved = bound.len();
                bound.push(x.clone());
                let res = go(b, locals, bound);
                bound.truncate(saved);
                res
            }
            Core::Let(bs, body) => {
                let saved = bound.len();
                for (x, _) in bs {
                    bound.push(x.clone());
                }
                let res = bs.iter().any(|(_, r)| go(r, locals, bound)) || go(body, locals, bound);
                bound.truncate(saved);
                res
            }
            Core::Case(s, b, alts) => {
                if go(s, locals, bound) {
                    return true;
                }
                let saved = bound.len();
                bound.push(b.clone());
                let res = alts.iter().any(|a| match a {
                    Alt::Con(_, vs, body) => {
                        let s2 = bound.len();
                        bound.extend(vs.iter().cloned());
                        let r = go(body, locals, bound);
                        bound.truncate(s2);
                        r
                    }
                    Alt::Lit(_, body) | Alt::Default(body) => go(body, locals, bound),
                });
                bound.truncate(saved);
                res
            }
            Core::Con(_, args) | Core::Prim(_, args) => args.iter().any(|a| go(a, locals, bound)),
        }
    }
    if locals.is_empty() {
        return false;
    }
    let mut bound = Vec::new();
    go(e, locals, &mut bound)
}

#[allow(clippy::too_many_arguments)]
fn float_dicts_in(
    c: &mut Core,
    locals: &mut HashSet<String>,
    fn_arity: &HashMap<String, usize>,
    in_lam: bool,
    float_bare_con: bool,
    owner: &str,
    n: &mut usize,
    extra: &mut Vec<TopBind>,
    budget: &mut usize,
) {
    if *budget == 0 {
        return;
    }
    match c {
        Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
        Core::App(..) => {
            if is_dict_rhs(c) {
                let mut arg_count = 0usize;
                let mut h = &*c;
                while let Core::App(f, _) = h {
                    arg_count += 1;
                    h = f;
                }
                if in_lam
                    && *budget > 0
                    && matches!(h, Core::Var(f) if fn_arity.get(f.as_str()).is_some_and(|&a| a > 0 && arg_count == a))
                    && !mentions_any_local(c, locals)
                {
                    let global = format!("{owner}{n}");
                    *n += 1;
                    *budget -= 1;
                    let rhs = std::mem::replace(c, Core::Var(global.clone()));
                    extra.push(TopBind { name: global, body: rhs });
                    return;
                }
                // Walk only the arguments of a `$f...` spine so partial prefixes are never floated.
                let mut cur = c;
                while let Core::App(f, a) = cur {
                    float_dicts_in(a, locals, fn_arity, in_lam, float_bare_con, owner, n, extra, budget);
                    cur = f;
                }
                return;
            }
            if let Core::App(f, a) = c {
                float_dicts_in(f, locals, fn_arity, in_lam, float_bare_con, owner, n, extra, budget);
                float_dicts_in(a, locals, fn_arity, in_lam, float_bare_con, owner, n, extra, budget);
            }
        }
        Core::Lam(x, b) => {
            let added = locals.insert(x.clone());
            float_dicts_in(b, locals, fn_arity, true, float_bare_con, owner, n, extra, budget);
            if added {
                locals.remove(x.as_str());
            }
        }
        Core::Let(bs, body) => {
            let trivial_self = !in_lam && bs.len() == 1 && matches!(&**body, Core::Var(v) if v == &bs[0].0);
            if !trivial_self && *budget > 0 && !bs.is_empty() {
                // Closed dictionaries of the group (possibly self-recursive, mentioning no local
                // nor any other binding still in the group) move out to top level in topological
                // order, using lowest-index-first tie-breaking to stay deterministic.
                let group_idx: HashMap<&str, usize> =
                    bs.iter().enumerate().map(|(i, (x, _))| (x.as_str(), i)).collect();
                if group_idx.len() == bs.len() {
                    let len = bs.len();
                    let mut eligible = vec![false; len];
                    let mut dep_count = vec![0usize; len];
                    let mut dependents: Vec<Vec<usize>> = vec![Vec::new(); len];
                    let mut ready = std::collections::BTreeSet::new();
                    let mut deps = HashSet::default();
                    for (i, (_, r)) in bs.iter().enumerate() {
                        if !is_dict_rhs(r) {
                            continue;
                        }
                        deps.clear();
                        if !collect_dict_deps(r, locals, &group_idx, i, &mut deps) {
                            continue;
                        }
                        eligible[i] = true;
                        dep_count[i] = deps.len();
                        if deps.is_empty() {
                            ready.insert(i);
                        } else {
                            for &j in &deps {
                                dependents[j].push(i);
                            }
                        }
                    }
                    let mut float_order: Vec<(usize, String)> = Vec::new();
                    let mut floated = vec![false; len];
                    let mut renames: HashMap<String, String> = HashMap::default();
                    while *budget > 0 {
                        let Some(i) = ready.pop_first() else { break };
                        let global = format!("{owner}{n}");
                        *n += 1;
                        *budget -= 1;
                        floated[i] = true;
                        renames.insert(bs[i].0.clone(), global.clone());
                        float_order.push((i, global));
                        for &k in &dependents[i] {
                            dep_count[k] -= 1;
                            if dep_count[k] == 0 && eligible[k] {
                                ready.insert(k);
                            }
                        }
                    }
                    if !float_order.is_empty() {
                        let mut shadowed = HashMap::default();
                        for (i, global) in float_order {
                            let mut rhs = std::mem::replace(&mut bs[i].1, Core::Lit(Lit::Int(0)));
                            rename_free_many(&mut rhs, &renames, &mut shadowed);
                            extra.push(TopBind { name: global, body: rhs });
                        }
                        let mut idx = 0usize;
                        bs.retain(|_| {
                            let keep = !floated[idx];
                            idx += 1;
                            keep
                        });
                        for (_, r) in bs.iter_mut() {
                            rename_free_many(r, &renames, &mut shadowed);
                        }
                        rename_free_many(body, &renames, &mut shadowed);
                    }
                }
                if bs.is_empty() {
                    *c = take(body);
                    float_dicts_in(c, locals, fn_arity, in_lam, float_bare_con, owner, n, extra, budget);
                    return;
                }
            }
            let mut added_let = Vec::new();
            for (x, _) in bs.iter() {
                if locals.insert(x.clone()) {
                    added_let.push(x.clone());
                }
            }
            for (_, r) in bs.iter_mut() {
                float_dicts_in(r, locals, fn_arity, in_lam, float_bare_con, owner, n, extra, budget);
            }
            float_dicts_in(body, locals, fn_arity, in_lam, float_bare_con, owner, n, extra, budget);
            for x in added_let {
                locals.remove(x.as_str());
            }
        }
        Core::Case(s, b, alts) => {
            float_dicts_in(s, locals, fn_arity, in_lam, float_bare_con, owner, n, extra, budget);
            let added_b = locals.insert(b.clone());
            for a in alts {
                match a {
                    Alt::Con(_, vs, e) => {
                        let mut added_vs = Vec::new();
                        for v in vs.iter() {
                            if locals.insert(v.clone()) {
                                added_vs.push(v.clone());
                            }
                        }
                        float_dicts_in(e, locals, fn_arity, in_lam, float_bare_con, owner, n, extra, budget);
                        for v in added_vs {
                            locals.remove(v.as_str());
                        }
                    }
                    Alt::Lit(_, e) | Alt::Default(e) => {
                        float_dicts_in(e, locals, fn_arity, in_lam, float_bare_con, owner, n, extra, budget);
                    }
                }
            }
            if added_b {
                locals.remove(b.as_str());
            }
        }
        Core::Con(k, args) => {
            if float_bare_con
                && in_lam
                && *budget > 0
                && !args.is_empty()
                && is_dict_con(k)
                && !args.iter().any(|a| mentions_any_local(a, locals))
            {
                let global = format!("{owner}{n}");
                *n += 1;
                *budget -= 1;
                let rhs = std::mem::replace(c, Core::Var(global.clone()));
                extra.push(TopBind { name: global, body: rhs });
                return;
            }
            args.iter_mut().for_each(|a| float_dicts_in(a, locals, fn_arity, in_lam, float_bare_con, owner, n, extra, budget));
        }
        Core::Prim(_, args) => {
            args.iter_mut().for_each(|a| float_dicts_in(a, locals, fn_arity, in_lam, float_bare_con, owner, n, extra, budget));
        }
    }
}

fn strip_one_shot(c: &mut Core) {
    match c {
        Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
        Core::App(f, a) => {
            strip_one_shot(f);
            strip_one_shot(a);
            if matches!(&**f, Core::Var(v) if v == ONE_SHOT) {
                *c = take(a);
            }
        }
        Core::Lam(_, b) => strip_one_shot(b),
        Core::Let(binds, body) => {
            binds.iter_mut().for_each(|(_, r)| strip_one_shot(r));
            strip_one_shot(body);
        }
        Core::Case(s, _, alts) => {
            strip_one_shot(s);
            for a in alts {
                match a {
                    Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => strip_one_shot(b),
                }
            }
        }
        Core::Con(_, args) | Core::Prim(_, args) => args.iter_mut().for_each(strip_one_shot),
    }
}

fn strip_magic_noinline(c: &mut Core) {
    match c {
        Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
        Core::App(f, a) => {
            strip_magic_noinline(f);
            strip_magic_noinline(a);
            if matches!(&**f, Core::Var(v) if v == MAGIC_NOINLINE) {
                *c = take(a);
            }
        }
        Core::Lam(_, b) => strip_magic_noinline(b),
        Core::Let(binds, body) => {
            binds.iter_mut().for_each(|(_, r)| strip_magic_noinline(r));
            strip_magic_noinline(body);
        }
        Core::Case(s, _, alts) => {
            strip_magic_noinline(s);
            for a in alts {
                match a {
                    Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => strip_magic_noinline(b),
                }
            }
        }
        Core::Con(_, args) | Core::Prim(_, args) => args.iter_mut().for_each(strip_magic_noinline),
    }
}

/// CorePrep-style expansion of `GHC.Magic.runRW#`, `GHC.Magic.lazy`, and `keepAlive#`, matching
/// GHC's `CoreToStg.Prep` once all outward floating has completed.
fn inline_magic_coreprep(binds: &mut [TopBind]) -> HashSet<String> {
    let real_world = if binds.iter().any(|b| b.name == PRIM_REAL_WORLD) {
        Core::Var(PRIM_REAL_WORLD.to_string())
    } else {
        Core::Prim("realWorld#".to_string(), Vec::new())
    };
    fn expand_keep_alive(x: Core, s: Core, f: Core, real_world: &Core, fresh: &mut u64) -> Core {
        let n = *fresh;
        *fresh += 1;
        let res = format!("ka~{n}");
        let tok = format!("kt~{n}");
        let call = Core::App(Box::new(f), Box::new(s));
        if matches!(&x, Core::Var(_)) {
            Core::Case(
                Box::new(call),
                res.clone(),
                vec![Alt::Default(Core::Case(
                    Box::new(Core::Prim("touch#".to_string(), vec![x, real_world.clone()])),
                    tok,
                    vec![Alt::Default(Core::Var(res))],
                ))],
            )
        } else {
            let kx = format!("kx~{n}");
            Core::Let(
                vec![(kx.clone(), x)],
                Box::new(Core::Case(
                    Box::new(call),
                    res.clone(),
                    vec![Alt::Default(Core::Case(
                        Box::new(Core::Prim("touch#".to_string(), vec![Core::Var(kx), real_world.clone()])),
                        tok,
                        vec![Alt::Default(Core::Var(res))],
                    ))],
                )),
            )
        }
    }
    fn rewrite(c: &mut Core, real_world: &Core, fresh: &mut u64) -> bool {
        match c {
            Core::Var(_) | Core::Lit(_) | Core::Fail(_) => false,
            Core::App(f, a) => {
                let mut hit = rewrite(f, real_world, fresh);
                hit |= rewrite(a, real_world, fresh);
                if matches!(&**f, Core::Var(v) if v == MAGIC_RUN_RW) {
                    *c = Core::App(Box::new(take(a)), Box::new(real_world.clone()));
                    return true;
                }
                if matches!(&**f, Core::Var(v) if v == MAGIC_LAZY) {
                    *c = take(a);
                    return true;
                }
                if let Core::App(f2, s) = &mut **f {
                    if let Core::App(f1, x) = &mut **f2 {
                        if matches!(&**f1, Core::Var(v) if v == "GHC.Prim.keepAlive#") {
                            let xv = take(x);
                            let sv = take(s);
                            let fv = take(a);
                            *c = expand_keep_alive(xv, sv, fv, real_world, fresh);
                            return true;
                        }
                    }
                }
                hit
            }
            Core::Lam(_, b) => rewrite(b, real_world, fresh),
            Core::Let(bs, body) => {
                let mut hit = false;
                for (_, r) in bs.iter_mut() {
                    hit |= rewrite(r, real_world, fresh);
                }
                hit |= rewrite(body, real_world, fresh);
                hit
            }
            Core::Case(s, _, alts) => {
                let mut hit = rewrite(s, real_world, fresh);
                for a in alts {
                    match a {
                        Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => {
                            hit |= rewrite(b, real_world, fresh);
                        }
                    }
                }
                hit
            }
            Core::Con(_, args) => {
                let mut hit = false;
                for a in args {
                    hit |= rewrite(a, real_world, fresh);
                }
                hit
            }
            Core::Prim(p, args) => {
                let mut hit = false;
                for a in args.iter_mut() {
                    hit |= rewrite(a, real_world, fresh);
                }
                if p == "runRW#" && args.len() == 1 {
                    let a = take(&mut args[0]);
                    *c = Core::App(Box::new(a), Box::new(real_world.clone()));
                    return true;
                }
                if p == "keepAlive#" && args.len() == 3 {
                    let x = take(&mut args[0]);
                    let s = take(&mut args[1]);
                    let f = take(&mut args[2]);
                    *c = expand_keep_alive(x, s, f, real_world, fresh);
                    return true;
                }
                hit
            }
        }
    }
    let mut fresh = FRESH.load(std::sync::atomic::Ordering::Relaxed);
    let mut changed = HashSet::default();
    for b in binds.iter_mut() {
        if is_rule_binding(&b.name)
            || b.name == MAGIC_RUN_RW
            || b.name == MAGIC_LAZY
            || b.name == MAGIC_NOINLINE
        {
            continue;
        }
        if rewrite(&mut b.body, &real_world, &mut fresh) {
            changed.insert(b.name.clone());
        }
    }
    FRESH.store(fresh, std::sync::atomic::Ordering::Relaxed);
    changed
}

fn mentions_any(e: &Core, names: &HashSet<&str>) -> bool {
    match e {
        Core::Var(v) => names.contains(v.as_str()),
        Core::Lit(_) | Core::Fail(_) => false,
        Core::App(f, a) => mentions_any(f, names) || mentions_any(a, names),
        Core::Lam(_, b) => mentions_any(b, names),
        Core::Let(bs, body) => {
            bs.iter().any(|(_, r)| mentions_any(r, names)) || mentions_any(body, names)
        }
        Core::Case(s, _, alts) => {
            mentions_any(s, names)
                || alts.iter().any(|a| match a {
                    Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => mentions_any(b, names),
                })
        }
        Core::Con(_, args) | Core::Prim(_, args) => args.iter().any(|a| mentions_any(a, names)),
    }
}

/// Finds non-rule bindings that reference either:
/// - bindings that newly simplified to a bare variable alias (`g = h`) whose target is a small
///   or active-`INLINE` function template (`eta_changed == None`), or
/// - bindings in `eta_changed` (and aliases resolving to them) that are small or active-`INLINE`
///   function templates (`eta_changed == Some(...)`).
fn callers_of_new_small_aliases(
    binds: &[TopBind],
    rules: &Rules,
    pre_aliases: &HashMap<String, String>,
    eta_changed: Option<&HashSet<String>>,
) -> HashSet<String> {
    let tune = tuning();
    let by_name: HashMap<&str, &Core> = binds.iter().map(|b| (b.name.as_str(), &b.body)).collect();
    fn resolve<'a>(by_name: &HashMap<&'a str, &'a Core>, mut cur: &'a str) -> Option<&'a str> {
        for _ in 0..8 {
            match by_name.get(cur) {
                Some(Core::Var(next)) if next.as_str() != cur => cur = next.as_str(),
                Some(_) => return Some(cur),
                None => return None,
            }
        }
        None
    }
    let is_small_template = |name: &str| -> bool {
        if is_rule_binding(name) || name == ONE_SHOT || is_cold_error_fn(name) {
            return false;
        }
        let Some(body) = by_name.get(name) else { return false };
        let (arity, inner) = lambdas(body);
        if arity == 0 || is_bottom_expr(inner) || mentions(body, name) {
            return false;
        }
        let limit = match rules.inlines.get(name) {
            Some((true, act, _)) if act.active(0) => tune.inline_pragma_size,
            Some((_, act, _)) if !act.active(0) => return false,
            _ => tune.inline_size,
        };
        size(inner, limit + 1) <= limit
    };

    let mut targets: HashSet<&str> = HashSet::default();
    match eta_changed {
        None => {
            for b in binds {
                let Core::Var(v) = &b.body else { continue };
                if is_rule_binding(&b.name) || pre_aliases.get(&b.name).is_some_and(|prev| prev == v) {
                    continue;
                }
                if let Some(t) = resolve(&by_name, v.as_str()) {
                    if is_small_template(t) {
                        targets.insert(b.name.as_str());
                    }
                }
            }
            if !targets.is_empty() {
                let newly_aliased: HashSet<&str> = targets.clone();
                for b in binds {
                    let Core::Var(v) = &b.body else { continue };
                    if is_rule_binding(&b.name) || targets.contains(b.name.as_str()) {
                        continue;
                    }
                    let mut cur = v.as_str();
                    for _ in 0..8 {
                        if newly_aliased.contains(cur) {
                            targets.insert(b.name.as_str());
                            break;
                        }
                        match by_name.get(cur) {
                            Some(Core::Var(next)) if next.as_str() != cur => cur = next.as_str(),
                            _ => break,
                        }
                    }
                }
            }
        }
        Some(changed) => {
            let mut small_changed: HashSet<&str> = HashSet::default();
            for name in changed {
                if is_small_template(name.as_str()) {
                    small_changed.insert(name.as_str());
                    targets.insert(name.as_str());
                }
            }
            if !small_changed.is_empty() {
                for b in binds {
                    if let Core::Var(v) = &b.body {
                        if let Some(t) = resolve(&by_name, v.as_str()) {
                            if small_changed.contains(t) {
                                targets.insert(b.name.as_str());
                            }
                        }
                    }
                }
            }
        }
    }
    if targets.is_empty() {
        return HashSet::default();
    }
    let mut callers: HashSet<String> = HashSet::default();
    for b in binds {
        if is_rule_binding(&b.name) || matches!(&b.body, Core::Var(_)) {
            continue;
        }
        let was_target = targets.remove(b.name.as_str());
        if !targets.is_empty() && mentions_any(&b.body, &targets) {
            callers.insert(b.name.clone());
        }
        if was_target {
            targets.insert(b.name.as_str());
        }
    }
    callers
}

fn reachable_from_entries<'a>(binds: &'a [TopBind], globals: &HashSet<String>) -> HashSet<&'a str> {
    let by_name: HashMap<&str, &Core> = binds.iter().map(|b| (b.name.as_str(), &b.body)).collect();
    let mut visited: HashSet<&str> = HashSet::default();
    let mut queue: std::collections::VecDeque<&str> = std::collections::VecDeque::new();
    for b in binds {
        if is_external_entry(&b.name) && visited.insert(b.name.as_str()) {
            queue.push_back(b.name.as_str());
        }
    }
    if queue.is_empty() {
        return binds.iter().map(|b| b.name.as_str()).collect();
    }
    fn collect_refs<'a>(
        c: &'a Core,
        globals: &HashSet<String>,
        visited: &mut HashSet<&'a str>,
        queue: &mut std::collections::VecDeque<&'a str>,
        by_name: &HashMap<&'a str, &'a Core>,
    ) {
        match c {
            Core::Var(v) => {
                if globals.contains(v) {
                    if let Some((&k, _)) = by_name.get_key_value(v.as_str()) {
                        if visited.insert(k) {
                            queue.push_back(k);
                        }
                    }
                }
            }
            Core::Lit(_) | Core::Fail(_) => {}
            Core::App(f, a) => {
                collect_refs(f, globals, visited, queue, by_name);
                collect_refs(a, globals, visited, queue, by_name);
            }
            Core::Lam(_, b) => collect_refs(b, globals, visited, queue, by_name),
            Core::Let(bs, body) => {
                for (_, r) in bs {
                    collect_refs(r, globals, visited, queue, by_name);
                }
                collect_refs(body, globals, visited, queue, by_name);
            }
            Core::Case(s, _, alts) => {
                collect_refs(s, globals, visited, queue, by_name);
                for a in alts {
                    let (Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b)) = a;
                    collect_refs(b, globals, visited, queue, by_name);
                }
            }
            Core::Con(_, args) | Core::Prim(_, args) => {
                for a in args {
                    collect_refs(a, globals, visited, queue, by_name);
                }
            }
        }
    }
    while let Some(name) = queue.pop_front() {
        if let Some(body) = by_name.get(name) {
            collect_refs(body, globals, &mut visited, &mut queue, &by_name);
        }
    }
    visited
}

fn single_use_global_owners<'a>(
    binds: &'a [TopBind],
    globals: &HashSet<String>,
    reachable: &HashSet<&'a str>,
    aliases: &HashMap<String, String>,
) -> HashMap<&'a str, Option<&'a str>> {
    let mut owners: HashMap<&str, Option<&str>> = HashMap::default();
    let by_name: HashSet<&str> = binds.iter().map(|b| b.name.as_str()).collect();
    for target in aliases.values() {
        if let Some(&k) = by_name.get(target.as_str()) {
            owners.insert(k, None);
        }
    }
    fn walk<'a>(
        c: &'a Core,
        owner: &'a str,
        in_rec_let: bool,
        globals: &HashSet<String>,
        by_name: &HashSet<&'a str>,
        owners: &mut HashMap<&'a str, Option<&'a str>>,
    ) {
        match c {
            Core::Var(v) => {
                if globals.contains(v) {
                    if let Some(&k) = by_name.get(v.as_str()) {
                        if in_rec_let {
                            owners.insert(k, None);
                        } else {
                            owners
                                .entry(k)
                                .and_modify(|slot| *slot = None)
                                .or_insert(Some(owner));
                        }
                    }
                }
            }
            Core::Lit(_) | Core::Fail(_) => {}
            Core::App(f, a) => {
                walk(f, owner, in_rec_let, globals, by_name, owners);
                walk(a, owner, in_rec_let, globals, by_name, owners);
            }
            Core::Lam(_, b) => walk(b, owner, in_rec_let, globals, by_name, owners),
            Core::Let(bs, body) => {
                let is_rec = !in_rec_let
                    && bs.iter().any(|(_, r)| bs.iter().any(|(n, _)| mentions(r, n)));
                for (_, r) in bs {
                    walk(r, owner, in_rec_let || is_rec, globals, by_name, owners);
                }
                walk(body, owner, in_rec_let, globals, by_name, owners);
            }
            Core::Case(s, _, alts) => {
                walk(s, owner, in_rec_let, globals, by_name, owners);
                for a in alts {
                    let (Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b)) = a;
                    walk(b, owner, in_rec_let, globals, by_name, owners);
                }
            }
            Core::Con(_, args) | Core::Prim(_, args) => {
                for a in args {
                    walk(a, owner, in_rec_let, globals, by_name, owners);
                }
            }
        }
    }
    for b in binds {
        if is_rule_binding(&b.name) || reachable.contains(b.name.as_str()) {
            walk(&b.body, b.name.as_str(), false, globals, &by_name, &mut owners);
        }
    }
    owners
}

/// One simplifier pass over the bindings (`only`: just those).
fn pass(
    binds: &mut [TopBind],
    phase: u32,
    rules: &Rules,
    strict_cons: &HashMap<String, Vec<bool>>,
    only: Option<&HashSet<String>>,
) {
    let empty_global = HashMap::default();
    let empty_local = HashMap::default();
    pass_with_whnf(binds, phase, rules, strict_cons, only, &empty_global, &empty_local, true, false);
}

/// Full simplifier pass over all bindings, enabling whole-program single-use global inlining when
/// `whole_program` is true.
fn pass_full(
    binds: &mut [TopBind],
    phase: u32,
    rules: &Rules,
    strict_cons: &HashMap<String, Vec<bool>>,
    whole_program: bool,
) {
    let empty_global = HashMap::default();
    let empty_local = HashMap::default();
    pass_with_whnf(binds, phase, rules, strict_cons, None, &empty_global, &empty_local, true, whole_program);
}

fn cheap_arity_of_body(body: &Core) -> usize {
    let (n, inner) = lambdas(body);
    let extra = match inner {
        Core::Let(bs, body) if bs.iter().all(|(_, r)| matches!(r, Core::Lam(..))) => match &**body {
            Core::Var(v) => bs.iter().find(|(x, _)| x == v).map_or(0, |(_, r)| lambdas(r).0),
            _ => 0,
        },
        _ => 0,
    };
    n + extra
}

#[allow(clippy::too_many_arguments)]
fn compute_template_for_bind<G: GlobalLookup>(
    name: &str,
    body: &Core,
    phase: u32,
    rules: &Rules,
    tune: Tuning,
    globals: &G,
    cheap_arity: impl Fn(&str) -> usize,
    is_recursive: impl FnOnce(&str) -> bool,
    fresh: &mut u64,
) -> Option<(usize, Core, Option<Trigger>)> {
    let (arity, inner) = lambdas(body);
    let limit = match rules.inlines.get(name) {
        Some((true, act, _)) if act.active(phase) => tune.inline_pragma_size,
        Some((_, act, _)) if !act.active(phase) => 0,
        _ => tune.inline_size,
    };
    if is_bottom_expr(inner) || is_cold_error_fn(name) {
        return None;
    }
    // A partial application of a known function to atoms (`mconcat = foldr mappend mempty`)
    // inlines where it is applied, so that the call it makes is seen (and fuses).
    if arity == 0 && limit > 0 && !is_rule_binding(name) && !rules.protected.contains(name) {
        let mut args: Vec<&Core> = Vec::new();
        let mut f = body;
        while let Core::App(g, a) = f {
            args.push(a);
            f = g;
        }
        let partial = matches!(f, Core::Var(g) if g != name && cheap_arity(g.as_str()) > args.len());
        if partial && !args.is_empty() && args.iter().all(|a| is_atom(a)) {
            return Some((1, body.clone(), None));
        }
    }
    let mut rec_cached: Option<bool> = None;
    let mut is_rec_opt = Some(is_recursive);
    let mut check_rec = || -> bool {
        if let Some(v) = rec_cached {
            return v;
        }
        let v = is_rec_opt.take().is_some_and(|f| f(name));
        rec_cached = Some(v);
        v
    };
    // An INLINE body larger than the limit inlines where an argument makes it shrink.
    let mut scrut = None;
    if limit == tune.inline_pragma_size && arity > 0 && size(inner, limit + 1) > limit {
        let ps = params(body).0;
        if let Core::Case(sc, _, alts) = inner {
            let alt_size = |a: &Alt| {
                let (Alt::Con(_, _, x) | Alt::Lit(_, x) | Alt::Default(x)) = a;
                size(x, limit + 1)
            };
            if let Core::Var(v) = &**sc {
                if alts.len() > 1 && alts.iter().all(|a| alt_size(a) <= limit) && size(inner, 4 * limit + 1) <= 4 * limit {
                    scrut = ps.iter().position(|p| p == v).filter(|&i| i < arity).map(Trigger::KnownCon);
                }
            }
        }
        if scrut.is_none() {
            let applied: Vec<usize> = ps
                .iter()
                .take(arity)
                .enumerate()
                .filter_map(|(i, p)| app_head_mentions(inner, p).then_some(i))
                .collect();
            if !applied.is_empty() && size(inner, 2 * limit + 1) <= 2 * limit {
                scrut = Some(Trigger::FunArg(applied, 1));
            } else if applied.len() == 1
                && size(inner, (6 * limit).min(600) + 1) <= (6 * limit).min(600)
                && !check_rec()
            {
                scrut = Some(Trigger::LamArg(applied[0]));
            } else if applied.len() >= 2
                && size(inner, 10 * limit + 1) <= 10 * limit
                && !check_rec()
            {
                scrut = Some(Trigger::FunArg(applied, 2));
            }
        }
        if size(inner, 3 * limit + 1) <= 3 * limit {
            if let Some(i) = ps
                .iter()
                .take(arity)
                .enumerate()
                .find_map(|(i, p)| unpacks_applied_field(inner, p).then_some(i))
            {
                if !check_rec() {
                    scrut = match scrut {
                        None => Some(Trigger::KnownCon(i)),
                        Some(Trigger::KnownCon(j)) if j == i => Some(Trigger::KnownCon(i)),
                        Some(other) => Some(Trigger::KnownConOr(i, Box::new(other))),
                    };
                }
            }
        }
    } else if limit == tune.inline_size && arity > 0 && size(inner, limit + 1) > limit {
        // Compute cheap syntactic trigger candidates before consulting `check_rec()`.
        let can_known_con = matches!(inner, Core::Case(sc, _, alts) if matches!(&**sc, Core::Var(_)) && alts.len() > 1)
            && size(inner, 4 * limit + 1) <= 4 * limit;
        let can_fun_arg = size(inner, tune.inline_pragma_size + 1) <= tune.inline_pragma_size;
        if can_known_con || can_fun_arg {
            let ps = params(body).0;
            let mut cand: Option<Trigger> = None;
            if can_known_con {
                if let Core::Case(sc, _, alts) = inner {
                    let alt_size = |a: &Alt| {
                        let (Alt::Con(_, _, x) | Alt::Lit(_, x) | Alt::Default(x)) = a;
                        size(x, limit + 1)
                    };
                    if let Core::Var(v) = &**sc {
                        if alts.len() > 1 && alts.iter().all(|a| alt_size(a) <= limit) {
                            cand = ps.iter().position(|p| p == v).filter(|&i| i < arity).map(Trigger::KnownCon);
                        }
                    }
                }
            }
            if cand.is_none() && can_fun_arg {
                let applied: Vec<usize> = ps
                    .iter()
                    .take(arity)
                    .enumerate()
                    .filter_map(|(i, p)| app_head_mentions(inner, p).then_some(i))
                    .collect();
                if !applied.is_empty() {
                    cand = Some(Trigger::FunArg(applied, 1));
                }
            }
            if cand.is_some() && !check_rec() {
                scrut = cand;
            }
        }
    }
    if arity == 0 || (scrut.is_none() && size(inner, limit + 1) > limit) || mentions(body, name) {
        return None;
    }
    if is_rule_binding(name) || name == ONE_SHOT || (phase > 0 && rules.protected.contains(name)) {
        return None;
    }
    let mut names = HashSet::default();
    if unique_binders(body, globals, &mut names) {
        Some((arity, body.clone(), scrut))
    } else {
        let mut copy = body.clone();
        uniquify(&mut copy, globals, &mut HashSet::default(), &mut HashMap::default(), fresh);
        if unique_binders(&copy, globals, &mut HashSet::default()) {
            Some((arity, copy, scrut))
        } else {
            None
        }
    }
}

struct LazyPassEnv<'a> {
    binds: &'a [TopBind],
    index: HashMap<&'a str, usize>,
    only_orig: HashMap<usize, Core>,
    rules: &'a Rules,
    phase: u32,
    tune: Tuning,
    tmpl_fresh_base: u64,
    recursive: std::sync::OnceLock<HashSet<String>>,
    rec_cache: std::sync::RwLock<HashMap<usize, bool>>,
    callees_cache: std::sync::RwLock<HashMap<usize, Vec<usize>>>,
    dfs_steps: std::sync::atomic::AtomicUsize,
    templates: std::sync::RwLock<HashMap<String, Option<(usize, Core, Option<Trigger>)>>>,
}

impl<'a> LazyPassEnv<'a> {
    #[inline]
    fn orig_body(&self, idx: usize) -> &Core {
        self.only_orig.get(&idx).unwrap_or(&self.binds[idx].body)
    }

    fn callees_of(&self, idx: usize) -> Vec<usize> {
        if let Some(cached) = self.callees_cache.read().unwrap().get(&idx) {
            return cached.clone();
        }
        let mut names = Vec::new();
        crate::native::mentions(self.orig_body(idx), &mut names);
        let mut out: Vec<usize> = names.into_iter().filter_map(|n| self.index.get(n).copied()).collect();
        out.sort_unstable();
        out.dedup();
        self.callees_cache.write().unwrap().insert(idx, out.clone());
        out
    }

    fn is_recursive(&self, name: &str) -> bool {
        if let Some(rec) = self.recursive.get() {
            return rec.contains(name);
        }
        let Some(&start) = self.index.get(name) else {
            return false;
        };
        if let Some(&cached) = self.rec_cache.read().unwrap().get(&start) {
            return cached;
        }
        if mentions(self.orig_body(start), name) {
            self.rec_cache.write().unwrap().insert(start, true);
            return true;
        }
        let step_limit = (self.binds.len() / 2).max(64);
        if self.dfs_steps.load(std::sync::atomic::Ordering::Relaxed) > step_limit {
            let rec = self.recursive.get_or_init(|| {
                recursive_globals_with(self.binds, |i| self.orig_body(i))
            });
            return rec.contains(name);
        }
        let mut stack = self.callees_of(start);
        let mut visited: HashSet<usize> = HashSet::default();
        while let Some(v) = stack.pop() {
            if v == start {
                self.rec_cache.write().unwrap().insert(start, true);
                return true;
            }
            if !visited.insert(v) {
                continue;
            }
            let steps = self.dfs_steps.fetch_add(1, std::sync::atomic::Ordering::Relaxed) + 1;
            if steps > step_limit * 2 {
                let rec = self.recursive.get_or_init(|| {
                    recursive_globals_with(self.binds, |i| self.orig_body(i))
                });
                return rec.contains(name);
            }
            let cached_hit = {
                let cache = self.callees_cache.read().unwrap();
                if let Some(cached) = cache.get(&v) {
                    for &w in cached {
                        if w == start {
                            drop(cache);
                            self.rec_cache.write().unwrap().insert(start, true);
                            return true;
                        }
                        if !visited.contains(&w) {
                            stack.push(w);
                        }
                    }
                    true
                } else {
                    false
                }
            };
            if !cached_hit {
                let nexts = self.callees_of(v);
                for w in nexts {
                    if w == start {
                        self.rec_cache.write().unwrap().insert(start, true);
                        return true;
                    }
                    if !visited.contains(&w) {
                        stack.push(w);
                    }
                }
            }
        }
        self.rec_cache.write().unwrap().insert(start, false);
        false
    }

    const TMPL_FRESH_STRIDE: u64 = 1 << 20;

    fn ensure_template(&self, name: &str, _fresh: &mut u64) {
        if self.templates.read().unwrap().contains_key(name) {
            return;
        }
        let entry = self.index.get(name).and_then(|&idx| {
            let b = &self.binds[idx];
            let start = self.tmpl_fresh_base + (idx as u64) * Self::TMPL_FRESH_STRIDE;
            let mut tmpl_fresh = start;
            let res = compute_template_for_bind(
                &b.name,
                self.orig_body(idx),
                self.phase,
                self.rules,
                self.tune,
                &self.index,
                |g| self.index.get(g).map_or(0, |&gi| cheap_arity_of_body(self.orig_body(gi))),
                |g| self.is_recursive(g),
                &mut tmpl_fresh,
            );
            debug_assert!(tmpl_fresh < start + Self::TMPL_FRESH_STRIDE);
            res
        });
        self.templates.write().unwrap().entry(name.to_string()).or_insert(entry);
    }
}

struct EagerGlobalEnv {
    known: HashMap<String, (String, Vec<Core>)>,
    aliases: HashMap<String, String>,
    literals: HashMap<String, Lit>,
    arities: HashMap<String, usize>,
    templates: HashMap<String, (usize, Core, Option<Trigger>)>,
    bottom_fns: HashMap<String, usize>,
}

enum GlobalEnv<'a> {
    Eager(&'a EagerGlobalEnv),
    Lazy(LazyPassEnv<'a>),
}

impl<'a> GlobalEnv<'a> {
    fn arity(&self, v: &str) -> usize {
        match self {
            GlobalEnv::Eager(e) => e.arities.get(v).copied().unwrap_or(0),
            GlobalEnv::Lazy(l) => l.index.get(v).map_or(0, |&idx| lambdas(l.orig_body(idx)).0),
        }
    }

    fn bottom_arity(&self, v: &str) -> Option<usize> {
        match self {
            GlobalEnv::Eager(e) => e.bottom_fns.get(v).copied(),
            GlobalEnv::Lazy(l) => {
                let &idx = l.index.get(v)?;
                let (arity, inner) = lambdas(l.orig_body(idx));
                is_bottom_expr(inner).then_some(arity)
            }
        }
    }

    fn literal(&self, v: &str) -> Option<&Lit> {
        match self {
            GlobalEnv::Eager(e) => e.literals.get(v),
            GlobalEnv::Lazy(l) => {
                let &idx = l.index.get(v)?;
                let mut e = l.orig_body(idx);
                while let Core::App(f, a) = e {
                    match &**f {
                        Core::Lam(x, body) if matches!(&**body, Core::Var(y) if y == x) => e = a,
                        _ => break,
                    }
                }
                match e {
                    Core::Lit(lit @ (Lit::Int(_) | Lit::Char(_))) => Some(lit),
                    _ => None,
                }
            }
        }
    }

    fn alias(&self, v: &str) -> Option<&str> {
        match self {
            GlobalEnv::Eager(e) => e.aliases.get(v).map(String::as_str),
            GlobalEnv::Lazy(l) => {
                let &idx = l.index.get(v)?;
                let mut body = l.orig_body(idx);
                let mut last: Option<&str> = None;
                for _ in 0..8 {
                    match body {
                        Core::Var(next_name) => match l.index.get(next_name.as_str()) {
                            Some(&next_idx) => {
                                last = Some(l.binds[next_idx].name.as_str());
                                body = l.orig_body(next_idx);
                            }
                            None => break,
                        },
                        _ => break,
                    }
                }
                last
            }
        }
    }

    fn known(&self, v: &str) -> Option<(&str, &[Core])> {
        match self {
            GlobalEnv::Eager(e) => e.known.get(v).map(|(c, fs)| (c.as_str(), fs.as_slice())),
            GlobalEnv::Lazy(l) => {
                let &idx = l.index.get(v)?;
                let mut body = l.orig_body(idx);
                for _ in 0..8 {
                    match body {
                        Core::Var(next_name) => match l.index.get(next_name.as_str()) {
                            Some(&next_idx) => body = l.orig_body(next_idx),
                            None => return None,
                        },
                        Core::Con(con, args) if args.iter().all(is_atom) => {
                            return Some((con.as_str(), args.as_slice()));
                        }
                        _ => return None,
                    }
                }
                None
            }
        }
    }

    fn ensure_template(&self, v: &str, fresh: &mut u64) {
        if let GlobalEnv::Lazy(l) = self {
            l.ensure_template(v, fresh);
        }
    }

    fn has_template(&self, v: &str, fresh: &mut u64) -> bool {
        match self {
            GlobalEnv::Eager(e) => e.templates.contains_key(v),
            GlobalEnv::Lazy(l) => {
                l.ensure_template(v, fresh);
                l.templates.read().unwrap().get(v).is_some_and(Option::is_some)
            }
        }
    }

    fn with_cached_template<R>(
        &self,
        v: &str,
        f: impl FnOnce(usize, &Core, &Option<Trigger>) -> R,
    ) -> Option<R> {
        match self {
            GlobalEnv::Eager(e) => e.templates.get(v).map(|(a, b, s)| f(*a, b, s)),
            GlobalEnv::Lazy(l) => {
                let cache = l.templates.read().unwrap();
                cache.get(v).and_then(|o| o.as_ref()).map(|(a, b, s)| f(*a, b, s))
            }
        }
    }
}

#[allow(clippy::too_many_arguments)]
fn simplify_single_bind<G: GlobalLookup>(
    bind_name: &str,
    bind_body: &mut Core,
    globals: &G,
    env: &GlobalEnv<'_>,
    rules: &Rules,
    strict_cons: &HashMap<String, Vec<bool>>,
    phase: u32,
    global_whnf: &HashMap<String, Vec<bool>>,
    local_whnf_by_bind: &HashMap<String, HashMap<String, Vec<bool>>>,
    tune: Tuning,
    fresh: &mut u64,
    slow: Option<u128>,
    trace_name: Option<&str>,
) {
    let mut names = HashSet::default();
    if !unique_binders(bind_body, globals, &mut names) {
        // Rebound names (from pattern bindings and cloned alternatives) are renamed apart.
        let mut seen = HashSet::default();
        uniquify(bind_body, globals, &mut seen, &mut HashMap::default(), fresh);
        let mut names = HashSet::default();
        if !unique_binders(bind_body, globals, &mut names) {
            return;
        }
    }
    let started = std::time::Instant::now();
    let size_before = if slow.is_some() { size(bind_body, usize::MAX) } else { 0 };
    constant_args_in(bind_body, globals);
    let trace = trace_name.filter(|t| *t == bind_name);
    if trace.is_some() {
        eprintln!("== start\n{}", super::pretty::show(bind_body));
    }
    for _ in 0..tune.rounds {
        let mut occ = HashMap::default();
        let mut depth = HashMap::default();
        occurrences(bind_body, 0, &mut depth, &mut occ);
        let mut once = HashSet::default();
        let mut dead = HashSet::default();
        let mut scrutinised = HashSet::default();
        // Single uses outside lambdas first; then values (see `let_values`) used once even
        // under a lambda: no work is repeated, and the call site can reduce them.
        for (n, o) in &occ {
            if o.scrutinised {
                scrutinised.insert(n.clone());
            }
            if o.count == 0 {
                dead.insert(n.clone());
            } else if o.count == 1 && !o.under_lambda && !o.recursive {
                once.insert(n.clone());
            }
        }
        let values = let_values(bind_body, &|v| env.arity(v), &once);
        for (n, o) in occ {
            if o.count == 1 && o.under_lambda && !o.recursive && values.contains(&n) {
                once.insert(n);
            }
        }
        let empty_local_whnf = HashMap::default();
        let bind_local_whnf = local_whnf_by_bind.get(bind_name).unwrap_or(&empty_local_whnf);
        let mut caller_whnf = HashSet::default();
        if let Some(flags) = global_whnf.get(bind_name) {
            let mut cur: &Core = bind_body;
            for &is_whnf in flags {
                if let Core::Lam(p, inner) = cur {
                    if is_whnf {
                        caller_whnf.insert(p.clone());
                    }
                    cur = inner;
                } else {
                    break;
                }
            }
        }
        let mut s = Simp {
            once: &once,
            dead: &dead,
            scrutinised: &scrutinised,
            pending: HashMap::default(),
            env,
            local_known: HashMap::default(),
            known_enum_tags: HashMap::default(),
            local_templates: HashMap::default(),
            this: bind_name,
            rules,
            strict_cons,
            phase,
            rule_budget: RULE_BUDGET,
            atoms: HashMap::default(),
            evaluated: HashSet::default(),
            caller_whnf,
            local_whnf: bind_local_whnf,
            local_arities: {
                let mut a = HashMap::default();
                local_arities(bind_body, &mut a);
                a
            },
            fresh,
            budget: tune.inline_budget,
            changed: false,
            eval_pos: false,
            in_app_head: false,
            lam_params: Vec::new(),
            chr_src: HashMap::default(),
            word8_vars: HashSet::default(),
            tune,
        };
        s.expr(bind_body);
        if trace.is_some() {
            eprintln!("== round\n{}", super::pretty::show(bind_body));
        }
        if !s.changed {
            break;
        }
    }
    if let Some(ms) = slow {
        let took = started.elapsed().as_millis();
        if took >= ms {
            eprintln!("simplify: {} took {took} ms, size {size_before} -> {}", bind_name, size(bind_body, usize::MAX));
        }
    }
}

fn simplify_threads(work_len: usize) -> usize {
    if work_len < 32 {
        return 1;
    }
    let max_useful = (work_len / 16).max(1);
    if let Ok(v) = std::env::var("HSC_SIMPLIFY_THREADS") {
        if let Ok(n) = v.parse::<usize>() {
            return n.clamp(1, 16).min(max_useful);
        }
    }
    std::thread::available_parallelism()
        .map_or(1, |n| n.get())
        .clamp(1, 8)
        .min(max_useful)
}

#[allow(clippy::too_many_arguments)]
fn pass_with_whnf(
    binds: &mut [TopBind],
    phase: u32,
    rules: &Rules,
    strict_cons: &HashMap<String, Vec<bool>>,
    only: Option<&HashSet<String>>,
    global_whnf: &HashMap<String, Vec<bool>>,
    local_whnf_by_bind: &HashMap<String, HashMap<String, Vec<bool>>>,
    run_eta: bool,
    single_use_globals: bool,
) {
    if only.is_some_and(|o| o.is_empty()) {
        return;
    }
    let prog = std::env::var_os("HSC_PROGRESS").is_some();
    let mut pt0 = std::time::Instant::now();
    if run_eta && std::env::var_os("HSC_NO_ETA").is_none() {
        let _ = eta_expand(binds, only, rules);
    }
    if prog && only.is_none() {
        eprintln!("    pass(p={phase}) eta_expand: {:.3}s", pt0.elapsed().as_secs_f64());
        pt0 = std::time::Instant::now();
    }
    let tune = tuning();
    let mut fresh = FRESH.load(std::sync::atomic::Ordering::Relaxed);
    // HSC_SLOW_SIMPLIFY=<ms>: names each binding whose simplification takes longer, with its
    // size before and after (to find the binding a slow build spends its time on).
    let slow = std::env::var("HSC_SLOW_SIMPLIFY").ok().and_then(|v| v.parse::<u128>().ok());
    // HSC_TRACE_SIMPLIFY=<global>: that binding before simplification and after each round.
    let trace_name = std::env::var("HSC_TRACE_SIMPLIFY").ok();

    if let Some(only_set) = only {
        let mut work: Vec<(usize, String, Core)> = Vec::new();
        let mut only_orig: HashMap<usize, Core> = HashMap::default();
        for (i, b) in binds.iter_mut().enumerate() {
            if is_rule_binding(&b.name) || !only_set.contains(&b.name) {
                continue;
            }
            let orig = b.body.clone();
            let working = std::mem::replace(&mut b.body, Core::Lit(Lit::Int(0)));
            only_orig.insert(i, orig);
            work.push((i, b.name.clone(), working));
        }
        if work.is_empty() {
            return;
        }
        let tmpl_fresh_base = fresh;
        fresh += (binds.len() as u64) * LazyPassEnv::TMPL_FRESH_STRIDE;
        let index: HashMap<&str, usize> = binds.iter().enumerate().map(|(i, b)| (b.name.as_str(), i)).collect();
        let env = GlobalEnv::Lazy(LazyPassEnv {
            binds,
            index,
            only_orig,
            rules,
            phase,
            tune,
            tmpl_fresh_base,
            recursive: std::sync::OnceLock::new(),
            rec_cache: std::sync::RwLock::new(HashMap::default()),
            callees_cache: std::sync::RwLock::new(HashMap::default()),
            dfs_steps: std::sync::atomic::AtomicUsize::new(0),
            templates: std::sync::RwLock::new(HashMap::default()),
        });
        let GlobalEnv::Lazy(ref lazy) = env else { unreachable!() };
        const BIND_FRESH_STRIDE: u64 = 1 << 24;
        let fresh_base = fresh;
        let nthreads = simplify_threads(work.len());
        if nthreads <= 1 {
            for (work_idx, (_, name, body)) in work.iter_mut().enumerate() {
                let start = fresh_base + (work_idx as u64) * BIND_FRESH_STRIDE;
                let mut local_fresh = start;
                simplify_single_bind(
                    name,
                    body,
                    &lazy.index,
                    &env,
                    rules,
                    strict_cons,
                    phase,
                    global_whnf,
                    local_whnf_by_bind,
                    tune,
                    &mut local_fresh,
                    slow,
                    trace_name.as_deref(),
                );
                debug_assert!(local_fresh < start + BIND_FRESH_STRIDE);
            }
        } else {
            const CHUNK: usize = 8;
            let chunks = std::sync::Mutex::new(work.chunks_mut(CHUNK).enumerate());
            let trace_ref = trace_name.as_deref();
            let env_ref = &env;
            let index_ref = &lazy.index;
            std::thread::scope(|scope| {
                for worker in 0..nthreads {
                    let chunks = &chunks;
                    std::thread::Builder::new()
                        .name(format!("hsc-simp-inc-{worker}"))
                        .stack_size(256 << 20)
                        .spawn_scoped(scope, move || {
                            loop {
                                let next = chunks.lock().unwrap().next();
                                let Some((chunk_idx, chunk)) = next else { break };
                                let base_idx = chunk_idx * CHUNK;
                                for (offset, (_, name, body)) in chunk.iter_mut().enumerate() {
                                    let start = fresh_base + ((base_idx + offset) as u64) * BIND_FRESH_STRIDE;
                                    let mut local_fresh = start;
                                    simplify_single_bind(
                                        name,
                                        body,
                                        index_ref,
                                        env_ref,
                                        rules,
                                        strict_cons,
                                        phase,
                                        global_whnf,
                                        local_whnf_by_bind,
                                        tune,
                                        &mut local_fresh,
                                        slow,
                                        trace_ref,
                                    );
                                    debug_assert!(local_fresh < start + BIND_FRESH_STRIDE);
                                }
                            }
                        })
                        .expect("spawn hsc-simp-inc worker");
                }
            });
        }
        FRESH.store(
            fresh_base + (work.len() as u64) * BIND_FRESH_STRIDE,
            std::sync::atomic::Ordering::Relaxed,
        );
        drop(env);
        for (i, _, body) in work {
            binds[i].body = body;
        }
        return;
    }

    let globals: HashSet<String> = binds.iter().map(|b| b.name.clone()).collect();
    let direct: HashMap<&str, &Core> = binds.iter().map(|b| (b.name.as_str(), &b.body)).collect();
    // Globals that are (aliases of) constructor applications to atoms, and global aliases.
    let mut known: HashMap<String, (String, Vec<Core>)> = HashMap::default();
    let mut aliases: HashMap<String, String> = HashMap::default();
    // Globals that are literals (a boxed Int or Char is its number in Core: `maxInt`).
    let literals: HashMap<String, Lit> = binds
        .iter()
        .filter_map(|b| {
            // Through the boxing identity `(\x -> x) lit` of a constructor not simplified yet.
            let mut e = &b.body;
            while let Core::App(f, a) = e {
                match &**f {
                    Core::Lam(x, body) if matches!(&**body, Core::Var(y) if y == x) => e = a,
                    _ => break,
                }
            }
            match e {
                Core::Lit(l @ (Lit::Int(_) | Lit::Char(_))) => Some((b.name.clone(), l.clone())),
                _ => None,
            }
        })
        .collect();
    for b in binds.iter() {
        let mut body = &b.body;
        for _ in 0..8 {
            match body {
                Core::Var(v) => match direct.get(v.as_str()) {
                    Some(next) => {
                        aliases.insert(b.name.clone(), v.clone());
                        body = next;
                    }
                    None => break,
                },
                Core::Con(con, args) if args.iter().all(is_atom) => {
                    known.insert(b.name.clone(), (con.clone(), args.clone()));
                    break;
                }
                _ => break,
            }
        }
    }
    // Each global function's number of parameters (for partial applications, see `let_values`).
    let arity_map: HashMap<String, usize> = binds
        .iter()
        .filter_map(|b| {
            let (n, _) = lambdas(&b.body);
            (n > 0).then(|| (b.name.clone(), n))
        })
        .collect();
    // The same, counting the parameters of a local function the body answers after its own
    // (`foldr k z = let go = \xs -> .. in go` takes three): applied to fewer, it only allocates.
    let cheap_arities: HashMap<&str, usize> = binds
        .iter()
        .filter_map(|b| {
            let n = cheap_arity_of_body(&b.body);
            (n > 0).then_some((b.name.as_str(), n))
        })
        .collect();
    let mut templates: HashMap<String, (usize, Core, Option<Trigger>)> = HashMap::default();
    // Globals on a cycle of calls (through other globals too): the interesting-argument
    // trigger below never fires for them, or inlining unrolls the cycle (`ping`/`pong`).
    let recursive = recursive_globals(binds);
    let mut bottom_fns: HashMap<String, usize> = HashMap::default();
    for b in binds.iter() {
        let (arity, inner) = lambdas(&b.body);
        if is_bottom_expr(inner) {
            bottom_fns.insert(b.name.clone(), arity);
            continue;
        }
        if let Some(entry) = compute_template_for_bind(
            &b.name,
            &b.body,
            phase,
            rules,
            tune,
            &globals,
            |g| cheap_arities.get(g).copied().unwrap_or(0),
            |g| recursive.contains(g),
            &mut fresh,
        ) {
            templates.insert(b.name.clone(), entry);
        }
    }
    // Whole-program single-use global function inlining: a non-recursive function (`arity > 0`)
    // referenced exactly once in reachable code, whose unique owner is not itself an inlining
    // template, inlines at its saturated call site with zero code duplication (enabling
    // cross-function foldr/build fusion such as `Main.wordsOf` into `Main.main`).
    if single_use_globals && std::env::var_os("HSC_NO_SINGLE_USE_INLINE").is_none() {
        let reachable = reachable_from_entries(binds, &globals);
        let single_owners = single_use_global_owners(binds, &globals, &reachable, &aliases);
        let single_limit = 2 * tune.inline_pragma_size;
        for b in binds.iter() {
            if templates.contains_key(&b.name)
                || is_rule_binding(&b.name)
                || is_external_entry(&b.name)
                || is_cold_error_fn(&b.name)
                || b.name == ONE_SHOT
                || (phase > 0 && rules.protected.contains(&b.name))
                || recursive.contains(b.name.as_str())
                || mentions(&b.body, &b.name)
            {
                continue;
            }
            let Some(Some(owner)) = single_owners.get(b.name.as_str()) else { continue };
            if *owner == b.name
                || is_rule_binding(owner)
                || recursive.contains(*owner)
                || (!is_external_entry(owner) && templates.contains_key(*owner))
            {
                continue;
            }
            let limit = match rules.inlines.get(&b.name) {
                Some((true, act, _)) if act.active(phase) => tune.inline_pragma_size,
                Some((_, act, _)) if !act.active(phase) => 0,
                _ => tune.inline_size,
            };
            if limit == 0 {
                continue;
            }
            let (arity, inner) = lambdas(&b.body);
            if arity == 0 || is_bottom_expr(inner) || size(inner, single_limit + 1) > single_limit {
                continue;
            }
            let mut names = HashSet::default();
            if unique_binders(&b.body, &globals, &mut names) {
                templates.insert(b.name.clone(), (arity, b.body.clone(), Some(Trigger::Saturated)));
            } else {
                let mut copy = b.body.clone();
                uniquify(&mut copy, &globals, &mut HashSet::default(), &mut HashMap::default(), &mut fresh);
                if unique_binders(&copy, &globals, &mut HashSet::default()) {
                    templates.insert(b.name.clone(), (arity, copy, Some(Trigger::Saturated)));
                }
            }
        }
    }
    if prog {
        eprintln!("    pass(p={phase}) templates: {:.3}s ({} templates)", pt0.elapsed().as_secs_f64(), templates.len());
    }
    let eager = EagerGlobalEnv {
        known,
        aliases,
        literals,
        arities: arity_map,
        templates,
        bottom_fns,
    };
    // Deterministic per-binding fresh ID range so sequential and parallel simplification
    // produce identical binder names across thread counts (preserving native-cache hit rates).
    const BIND_FRESH_STRIDE: u64 = 1 << 24;
    let fresh_base = fresh;
    let nthreads = simplify_threads(binds.len());
    if nthreads <= 1 {
        let env = GlobalEnv::Eager(&eager);
        for (bind_idx, bind) in binds.iter_mut().enumerate() {
            if is_rule_binding(&bind.name) {
                continue;
            }
            let start = fresh_base + (bind_idx as u64) * BIND_FRESH_STRIDE;
            let mut local_fresh = start;
            simplify_single_bind(
                &bind.name,
                &mut bind.body,
                &globals,
                &env,
                rules,
                strict_cons,
                phase,
                global_whnf,
                local_whnf_by_bind,
                tune,
                &mut local_fresh,
                slow,
                trace_name.as_deref(),
            );
            debug_assert!(local_fresh < start + BIND_FRESH_STRIDE);
        }
    } else {
        const CHUNK: usize = 16;
        let chunks = std::sync::Mutex::new(binds.chunks_mut(CHUNK).enumerate());
        let trace_ref = trace_name.as_deref();
        std::thread::scope(|scope| {
            for worker in 0..nthreads {
                std::thread::Builder::new()
                    .name(format!("hsc-simplify-{worker}"))
                    .stack_size(256 << 20)
                    .spawn_scoped(scope, || {
                        let env = GlobalEnv::Eager(&eager);
                        loop {
                            let next = chunks.lock().unwrap().next();
                            let Some((chunk_idx, chunk)) = next else { break };
                            for (offset, bind) in chunk.iter_mut().enumerate() {
                                if is_rule_binding(&bind.name) {
                                    continue;
                                }
                                let bind_idx = chunk_idx * CHUNK + offset;
                                let start = fresh_base + (bind_idx as u64) * BIND_FRESH_STRIDE;
                                let mut local_fresh = start;
                                simplify_single_bind(
                                    &bind.name,
                                    &mut bind.body,
                                    &globals,
                                    &env,
                                    rules,
                                    strict_cons,
                                    phase,
                                    global_whnf,
                                    local_whnf_by_bind,
                                    tune,
                                    &mut local_fresh,
                                    slow,
                                    trace_ref,
                                );
                                debug_assert!(local_fresh < start + BIND_FRESH_STRIDE);
                            }
                        }
                    })
                    .expect("spawn hsc-simplify worker");
            }
        });
    }
    FRESH.store(
        fresh_base + (binds.len() as u64) * BIND_FRESH_STRIDE,
        std::sync::atomic::Ordering::Relaxed,
    );
}

enum LocalTrigger {
    /// Always inline saturated calls (tiny body).
    Always,
    /// Inline saturated calls when a higher-order parameter receives a known function/lambda/PAP,
    /// or when the body immediately scrutinizes a variable/parameter known to be a constructor.
    Conditional {
        ho_params: Vec<usize>,
        scrut_free: Option<String>,
        scrut_param: Option<usize>,
    },
    /// A recursive list consumer (`go [] = ..; go (x : xs) = .. go xs ..`, recursing only on the
    /// tail): unrolled at calls whose list argument (this parameter) is a short explicit list.
    ListUnroll(usize),
}

struct Simp<'a> {
    once: &'a HashSet<String>,
    dead: &'a HashSet<String>,
    scrutinised: &'a HashSet<String>,
    pending: HashMap<String, Core>,
    /// Global pass environment (eager maps for full passes, lazy on-demand for incremental passes).
    env: &'a GlobalEnv<'a>,
    /// Local let-bound constructors with atomic fields (`let r = STRef mv`), for known-case elimination.
    local_known: HashMap<String, (String, Vec<Core>)>,
    /// Case binders known to hold `tagToEnum# <lit>`, resolved when scrutinized at Bool/Ordering cases.
    known_enum_tags: HashMap<String, i64>,
    /// Small, higher-order, or known-scrutinee non-recursive local lambdas eligible for saturated call-site inlining.
    local_templates: HashMap<String, (usize, Core, LocalTrigger)>,
    /// The binding being simplified (never inlined into itself).
    this: &'a str,
    /// The rewrite rules, and the phase (2, 1, 0) of this pass.
    rules: &'a Rules,
    /// Constructors whose wrapper forces specific fields before constructing the value.
    strict_cons: &'a HashMap<String, Vec<bool>>,
    phase: u32,
    /// The rewrites left to this binding in this round.
    rule_budget: usize,
    /// Locals bound to atoms, substituted at their uses.
    atoms: HashMap<String, Core>,
    /// Case binders: variables known to be evaluated.
    evaluated: HashSet<String>,
    /// Parameters guaranteed WHNF by all callers (used for speculation only so explicit `case`
    /// forcing stays intact for downstream `certainly_evaluated` / raw-worker analysis).
    caller_whnf: HashSet<String>,
    /// Caller-WHNF parameter flags for local `let`-bound functions in the current top-level bind.
    local_whnf: &'a HashMap<String, Vec<bool>>,
    /// The number of parameters of the let-bound functions of the binding being simplified.
    local_arities: HashMap<String, usize>,
    fresh: &'a mut u64,
    budget: usize,
    changed: bool,
    /// True when control is guaranteed to evaluate the current expression (lambda body, case
    /// scrutinee/alt, strict prim arg, or `let` body in eval position), so floating speculable
    /// arguments out of a `Core::Con` does not turn a value binding into a thunk.
    eval_pos: bool,
    /// True while descending down the left function spine of a `Core::App`, so `speculate_app_args`
    /// runs once on the outermost application spine after inlining/beta-reduction.
    in_app_head: bool,
    /// Enclosing `Core::Lam` parameter names in the current non-shared function scope (empty at
    /// top-level CAF scope and inside 0-arity `let` RHSs so shared actions are not floated into `oneShot`).
    lam_params: Vec<String>,
    /// Case binders known to hold `chr# u` where `u` is a known `Word8#` (`0..=255`), mapped to `u`
    /// so downstream `ord# cb` cancels back to `u` without changing 32-bit truncation semantics.
    chr_src: HashMap<String, String>,
    /// Variables known to hold an unsigned 8-bit value (`0..=255`), so redundant `wordToWord8#` /
    /// `narrow8Word#` narrows cancel to the variable itself.
    word8_vars: HashSet<String>,
    /// The thresholds of the optimisation level.
    tune: Tuning,
}

impl Simp<'_> {
    fn ok_for_spec(&self, e: &Core) -> bool {
        ok_for_speculation_with(e, &self.evaluated, Some(&self.caller_whnf))
    }

    fn expr_with_eval(&mut self, c: &mut Core, eval_pos: bool) {
        let prev_eval = std::mem::replace(&mut self.eval_pos, eval_pos);
        let prev_head = std::mem::replace(&mut self.in_app_head, false);
        self.expr(c);
        self.eval_pos = prev_eval;
        self.in_app_head = prev_head;
    }

    fn shadow_prim_facts(&mut self, names: &[&str]) -> (Vec<(String, String)>, Vec<String>) {
        let mut saved_chr = Vec::new();
        if !self.chr_src.is_empty() {
            let keys: Vec<String> = self
                .chr_src
                .iter()
                .filter(|(k, v)| names.iter().any(|n| *n == k.as_str() || *n == v.as_str()))
                .map(|(k, _)| k.clone())
                .collect();
            for k in keys {
                if let Some(v) = self.chr_src.remove(&k) {
                    saved_chr.push((k, v));
                }
            }
        }
        let mut saved_w8 = Vec::new();
        if !self.word8_vars.is_empty() {
            for &n in names {
                if self.word8_vars.remove(n) {
                    saved_w8.push(n.to_string());
                }
            }
        }
        (saved_chr, saved_w8)
    }

    fn restore_prim_facts(&mut self, saved_chr: Vec<(String, String)>, saved_w8: Vec<String>) {
        for (k, v) in saved_chr {
            self.chr_src.insert(k, v);
        }
        for v in saved_w8 {
            self.word8_vars.insert(v);
        }
    }

    fn mentions_any_pending(&self, e: &Core) -> bool {
        if self.pending.is_empty() {
            return false;
        }
        fn walk(e: &Core, map: &HashMap<String, Core>) -> bool {
            match e {
                Core::Var(v) => map.contains_key(v.as_str()),
                Core::Lit(_) | Core::Fail(_) => false,
                Core::App(f, a) => walk(f, map) || walk(a, map),
                Core::Lam(_, b) => walk(b, map),
                Core::Let(bs, body) => bs.iter().any(|(_, r)| walk(r, map)) || walk(body, map),
                Core::Case(s, _, alts) => {
                    walk(s, map)
                        || alts.iter().any(|a| match a {
                            Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => walk(b, map),
                        })
                }
                Core::Con(_, args) | Core::Prim(_, args) => args.iter().any(|a| walk(a, map)),
            }
        }
        walk(e, &self.pending)
    }

    fn expr(&mut self, c: &mut Core) {
        match c {
            Core::Var(v) => {
                if let Some(e) = self.pending.remove(v.as_str()) {
                    *c = e;
                    self.changed = true;
                    self.expr(c);
                } else if let Some(a) = self.atoms.get(v.as_str()) {
                    *c = a.clone();
                    self.changed = true;
                }
            }
            Core::Lit(_) | Core::Fail(_) => {}
            Core::App(..) => {
                let cold = is_bottom_expr_with(c, self.env);
                let pap_non_eval = !self.eval_pos && {
                    let mut n = 0usize;
                    let mut h = &*c;
                    while let Core::App(g, _) = h {
                        n += 1;
                        h = g;
                    }
                    matches!(h, Core::Var(v) if self.arity(v) > n)
                };
                let (saved_budget, saved_rule_budget) = if cold {
                    (
                        std::mem::replace(&mut self.budget, 0),
                        std::mem::replace(&mut self.rule_budget, 0),
                    )
                } else {
                    (0, 0)
                };
                let Core::App(f, a) = c else { unreachable!() };
                let prev_eval = std::mem::replace(&mut self.eval_pos, !pap_non_eval);
                let prev_head = std::mem::replace(&mut self.in_app_head, true);
                self.expr(f);
                self.eval_pos = prev_eval;
                self.in_app_head = prev_head;
                self.expr_with_eval(a, false);
                if cold {
                    self.budget = saved_budget;
                    self.rule_budget = saved_rule_budget;
                }
                if self.rewrite(c) || self.app_of_case(c) {
                    self.changed = true;
                    self.expr(c);
                    return;
                }
                if !cold {
                    self.inline_call(c);
                }
                self.reduce(c);
                if !self.in_app_head && !cold && self.phase == 0 && !pap_non_eval {
                    self.speculate_app_args(c);
                }
            }
            Core::Lam(x, b) => {
                self.lam_params.push(x.clone());
                let (saved_chr, saved_w8) = self.shadow_prim_facts(&[x.as_str()]);
                self.expr_with_eval(b, true);
                self.restore_prim_facts(saved_chr, saved_w8);
                self.lam_params.pop();
            }
            Core::Let(bindings, _) => {
                for (x, r) in bindings.iter() {
                    let n = value_arity(r);
                    if n > 0 {
                        self.local_arities.insert(x.clone(), n);
                    }
                }
                if self.into_one_shot(c) {
                    self.changed = true;
                    self.expr(c);
                    return;
                }
                if bang_lets(c) {
                    self.changed = true;
                    self.expr(c);
                    return;
                }
                if split_let_groups(c) {
                    self.changed = true;
                    self.expr(c);
                    return;
                }
                if self.bind_scrutinised_con_fields(c) {
                    self.changed = true;
                    self.expr(c);
                    return;
                }
                let Core::Let(bindings, body) = c else { unreachable!() };
                let mut kept = Vec::with_capacity(bindings.len());
                let group: HashSet<String> = bindings.iter().map(|(n, _)| n.clone()).collect();
                for (name, mut rhs) in std::mem::take(bindings) {
                    // A binding to a number, or to a variable bound outside its group that is not
                    // itself moving: substituted (an alias of a substituted variable takes its atom).
                    if let Core::Var(y) = &rhs {
                        if let Some(a) = self.atoms.get(y.as_str()) {
                            rhs = a.clone();
                        }
                    }
                    let atom = match &rhs {
                        Core::Lit(_) => is_atom(&rhs),
                        Core::Var(y) => !group.contains(y) && !self.once.contains(y),
                        // A constructor of number literals is a static value: substituted, so
                        // its uses see the constructor (`go [] = acc` with `acc = (0, 0)`
                        // returns a known pair).
                        Core::Con(_, args) => !args.is_empty() && args.iter().all(|a| matches!(a, Core::Lit(Lit::Int(_) | Lit::Char(_) | Lit::Double(_)))),
                        _ => false,
                    };
                    if self.dead.contains(&name) {
                        self.changed = true;
                    } else if atom {
                        self.atoms.insert(name, rhs);
                        self.changed = true;
                    } else if self.once.contains(&name) {
                        self.pending.insert(name, rhs);
                    } else {
                        kept.push((name, rhs));
                    }
                }
                let group_names: Vec<&str> = if self.chr_src.is_empty() && self.word8_vars.is_empty() {
                    Vec::new()
                } else {
                    group.iter().map(|s| s.as_str()).collect()
                };
                let (saved_let_chr, saved_let_w8) = if group_names.is_empty() {
                    (Vec::new(), Vec::new())
                } else {
                    self.shadow_prim_facts(&group_names)
                };
                for (name, rhs) in kept.iter_mut() {
                    let mut added_whnf = Vec::new();
                    if let Some(flags) = self.local_whnf.get(name.as_str()) {
                        let mut cur: &Core = rhs;
                        for &is_whnf in flags {
                            if let Core::Lam(p, inner) = cur {
                                if is_whnf && self.caller_whnf.insert(p.clone()) {
                                    added_whnf.push(p.clone());
                                }
                                cur = inner;
                            } else {
                                break;
                            }
                        }
                    }
                    let saved_lam_params = if matches!(rhs, Core::Lam(..)) {
                        None
                    } else {
                        Some(std::mem::take(&mut self.lam_params))
                    };
                    self.expr_with_eval(rhs, false);
                    if let Some(prev) = saved_lam_params {
                        self.lam_params = prev;
                    }
                    for p in added_whnf {
                        self.caller_whnf.remove(&p);
                    }
                    if let Core::Let(inner, inner_body) = rhs {
                        if inner.len() == 1 && matches!(&**inner_body, Core::Var(v) if v == &inner[0].0) {
                            let (this, mut body) = inner.pop().unwrap();
                            rename_free(&mut body, &this, name);
                            *rhs = body;
                            self.changed = true;
                        }
                    }
                    if let Some(xs) = is_list_identity_loop(name, rhs) {
                        *rhs = Core::Lam(xs.clone(), Box::new(Core::Var(xs)));
                        self.changed = true;
                    }
                }
                let mut added_eval: Vec<String> = Vec::new();
                for (name, rhs) in &kept {
                    if matches!(rhs, Core::Con(..) | Core::Lam(..)) && self.evaluated.insert(name.clone()) {
                        added_eval.push(name.clone());
                    }
                    if let Core::Con(con, args) = rhs {
                        if args.iter().all(is_atom)
                            || (is_dict_con(con) && !group.iter().any(|g| mentions(rhs, g)))
                        {
                            self.local_known.insert(name.clone(), (con.clone(), args.clone()));
                        }
                    }
                }
                let mut local_template_added: Option<String> = None;
                if kept.len() == 1 {
                    let (name, rhs) = &kept[0];
                    if !self.mentions_any_pending(rhs) {
                        if !mentions(rhs, name) {
                            let (ps, inner) = params(rhs);
                            let arity = ps.len();
                            if arity > 0 && !is_bottom_expr(inner) {
                                const TINY_LOCAL_SIZE: usize = 15;
                                let ho_params: Vec<usize> = ps
                                    .iter()
                                    .enumerate()
                                    .filter_map(|(i, p)| app_head_mentions(inner, p).then_some(i))
                                    .collect();
                                let (scrut_free, scrut_param) = match immediate_case_scrut(inner) {
                                    Some(v) => match ps.iter().position(|p| *p == v) {
                                        Some(i) => (None, Some(i)),
                                        None => (Some(v.to_string()), None),
                                    },
                                    None => (None, None),
                                };
                                if hot_size(inner, TINY_LOCAL_SIZE + 1) <= TINY_LOCAL_SIZE {
                                    self.local_templates
                                        .insert(name.clone(), (arity, rhs.clone(), LocalTrigger::Always));
                                    local_template_added = Some(name.clone());
                                } else if (!ho_params.is_empty() || scrut_free.is_some() || scrut_param.is_some())
                                    && hot_size(inner, self.tune.push_call_size + 1) <= self.tune.push_call_size
                                {
                                    self.local_templates.insert(
                                        name.clone(),
                                        (
                                            arity,
                                            rhs.clone(),
                                            LocalTrigger::Conditional {
                                                ho_params,
                                                scrut_free,
                                                scrut_param,
                                            },
                                        ),
                                    );
                                    local_template_added = Some(name.clone());
                                }
                            }
                        } else {
                            let (ps, inner) = params(rhs);
                            if let Some(i) = list_unroll_param(name, &ps, inner) {
                                if hot_size(inner, self.tune.push_call_size + 1) <= self.tune.push_call_size {
                                    self.local_templates.insert(name.clone(), (ps.len(), rhs.clone(), LocalTrigger::ListUnroll(i)));
                                    local_template_added = Some(name.clone());
                                }
                            }
                        }
                    }
                }
                self.expr(body);
                self.restore_prim_facts(saved_let_chr, saved_let_w8);
                for v in added_eval {
                    self.evaluated.remove(&v);
                }
                if let Some(name) = local_template_added {
                    self.local_templates.remove(&name);
                }
                if kept.is_empty() {
                    *c = take(body);
                } else {
                    *bindings = kept;
                    self.strict_let(c);
                    if self.float_let_into_case(c)
                        || self.float_cold_let_inward(c)
                        || self.factor_join_case(c)
                    {
                        self.changed = true;
                    }
                    self.speculate_let(c);
                }
            }
            Core::Case(s, binder, alts) => {
                self.expr_with_eval(s, true);
                // A scrutinee that unconditionally diverges (`Fail`, `raise#`, saturated error
                // call): the enclosing `case` is unreachable.
                if is_bottom_expr(s) {
                    *c = take(s);
                    self.changed = true;
                    return;
                }
                // A case of a variable already evaluated (a case binder), with one default
                // alternative, is that alternative.
                if let (Core::Var(v), [Alt::Default(_)]) = (&**s, &alts[..]) {
                    if self.evaluated.contains(v.as_str()) {
                        let v = Core::Var(v.clone());
                        let b = binder.clone();
                        let Some(Alt::Default(body)) = alts.pop() else { unreachable!() };
                        *c = body;
                        self.changed = true;
                        let prev = self.atoms.insert(b.clone(), v);
                        self.expr(c);
                        match prev {
                            Some(p) => { self.atoms.insert(b, p); }
                            None => { self.atoms.remove(&b); }
                        }
                        return;
                    }
                }
                // A case of an atomic literal with one default alternative is that alternative.
                if let (Core::Lit(lit), [Alt::Default(_)]) = (&**s, &alts[..]) {
                    if is_atom(s) {
                        let lit = Core::Lit(lit.clone());
                        let b = binder.clone();
                        let Some(Alt::Default(body)) = alts.pop() else { unreachable!() };
                        *c = body;
                        self.changed = true;
                        let prev = self.atoms.insert(b.clone(), lit);
                        self.expr(c);
                        match prev {
                            Some(p) => { self.atoms.insert(b, p); }
                            None => { self.atoms.remove(&b); }
                        }
                        return;
                    }
                }
                // A total primitive whose result is not used: dropped.
                if let (Core::Prim(p, args), [Alt::Default(body)]) = (&**s, &alts[..]) {
                    if is_total_prim(p, args) && !mentions(body, binder) {
                        let Some(Alt::Default(body)) = alts.pop() else { unreachable!() };
                        *c = body;
                        self.changed = true;
                        self.expr(c);
                        return;
                    }
                }
                // `case e as u of _ -> u` is `e`.
                if matches!(&alts[..], [Alt::Default(Core::Var(v))] if v == binder) {
                    *c = take(s);
                    self.changed = true;
                    return;
                }
                // A let or single-live-alt case in the scrutinee: sink the outer case down the
                // entire already-simplified chain in one linear pass without re-simplifying the
                // outer bindings/scrutinees.
                let sink_scrut = match &**s {
                    Core::Let(..) => true,
                    Core::Case(_, _, inner) => {
                        let mut live = 0usize;
                        for a in inner {
                            let (Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b)) = a;
                            if !is_bottom_expr(b) {
                                live += 1;
                                if live > 1 {
                                    break;
                                }
                            }
                        }
                        live <= 1
                    }
                    _ => false,
                };
                if sink_scrut {
                    let Core::Case(s, binder, alts) = take(c) else { unreachable!() };
                    let mut root = *s;
                    self.changed = true;
                    self.sink_case_into_scrut(&mut root, binder, alts);
                    *c = root;
                    return;
                }
                // Case of a case with several alternatives, the outer one small with a single
                // default alternative: a copy of it at each result of the inner one.
                if self.push_small_case(c) {
                    self.changed = true;
                    self.expr(c);
                    return;
                }
                // A value as a scrutinee (nothing to evaluate): its binder is the value.
                if self.case_of_value(c) {
                    self.changed = true;
                    self.expr(c);
                    return;
                }
                if let Some(selected) = self.select(c) {
                    *c = selected;
                    self.changed = true;
                    self.expr(c);
                    return;
                }
                // `case quotRemInt# a b of (q, r) -> body` (when the tuple binder is unused)
                // decomposes into inline `quotInt#` and `a -# (q *# b)` so `q` and `r` stay raw
                // in registers and constant divisors (like `10` in `Show`) use magic multiplication.
                if let Core::Case(s, binder, alts) = c {
                    let is_pair_case = matches!(
                        &alts[..],
                        [Alt::Con(k, vs, _)] | [Alt::Con(k, vs, _), Alt::Default(_)]
                            if k == "Builtin.(,)" && vs.len() == 2
                    );
                    if is_pair_case
                        && matches!(&**s, Core::Prim(p, args) if p == "quotRemInt#" && args.len() == 2)
                    {
                        let binder_unused = match &alts[0] {
                            Alt::Con(_, _, body) => !mentions(body, binder),
                            _ => false,
                        };
                        if binder_unused {
                            let Core::Case(s, _, mut alts) = take(c) else { unreachable!() };
                            let Core::Prim(_, mut args) = *s else { unreachable!() };
                            let b_arg = args.pop().unwrap();
                            let a_arg = args.pop().unwrap();
                            let Alt::Con(_, mut vs, body) = alts.remove(0) else { unreachable!() };
                            let r = vs.pop().unwrap();
                            let q = vs.pop().unwrap();
                            let mut wrap = Vec::new();
                            let a_atom = if is_atom(&a_arg) && !mentions(&a_arg, &q) {
                                a_arg
                            } else {
                                *self.fresh += 1;
                                let v = format!("qr~{}", self.fresh);
                                wrap.push((v.clone(), a_arg));
                                Core::Var(v)
                            };
                            let b_atom = if is_atom(&b_arg) && !mentions(&b_arg, &q) {
                                b_arg
                            } else {
                                *self.fresh += 1;
                                let v = format!("qr~{}", self.fresh);
                                wrap.push((v.clone(), b_arg));
                                Core::Var(v)
                            };
                            let q_used = mentions(&body, &q);
                            let r_used = mentions(&body, &r);
                            let mut out = if q_used && r_used {
                                let prod = Core::Prim("*#".into(), vec![Core::Var(q.clone()), b_atom.clone()]);
                                let rem = Core::Prim("-#".into(), vec![a_atom.clone(), prod]);
                                let inner = Core::Case(Box::new(rem), r, vec![Alt::Default(body)]);
                                Core::Case(
                                    Box::new(Core::Prim("quotInt#".into(), vec![a_atom, b_atom])),
                                    q,
                                    vec![Alt::Default(inner)],
                                )
                            } else if r_used {
                                Core::Case(
                                    Box::new(Core::Prim("remInt#".into(), vec![a_atom, b_atom])),
                                    r,
                                    vec![Alt::Default(body)],
                                )
                            } else {
                                Core::Case(
                                    Box::new(Core::Prim("quotInt#".into(), vec![a_atom, b_atom])),
                                    q,
                                    vec![Alt::Default(body)],
                                )
                            };
                            for (v, e) in wrap.into_iter().rev() {
                                out = Core::Case(Box::new(e), v, vec![Alt::Default(out)]);
                            }
                            *c = out;
                            self.changed = true;
                            self.expr(c);
                            return;
                        }
                    }
                }
                if self.merge_same_scrutinee_case(c) {
                    self.changed = true;
                }
                self.tag_to_enum(c);
                let Core::Case(s, binder, alts) = c else { return };
                let mut added: Vec<String> = Vec::new();
                if self.evaluated.insert(binder.clone()) {
                    added.push(binder.clone());
                }
                let scrut_var: Option<String> = match s.as_ref() {
                    Core::Var(v) => {
                        if self.evaluated.insert(v.clone()) {
                            added.push(v.clone());
                        }
                        Some(v.clone())
                    }
                    Core::Prim(p, args) if is_strict_prim(p) => {
                        for a in args {
                            if let Core::Var(v) = a {
                                if self.evaluated.insert(v.clone()) {
                                    added.push(v.clone());
                                }
                            }
                        }
                        None
                    }
                    _ => None,
                };
                let added_enum_tag = if let (Core::Prim(p, args), [Alt::Default(_)]) = (&**s, &alts[..]) {
                    if p == "tagToEnum#" {
                        if let [Core::Lit(Lit::Int(tag))] = &args[..] {
                            let prev = self.known_enum_tags.insert(binder.clone(), *tag);
                            Some((binder.clone(), prev))
                        } else {
                            None
                        }
                    } else {
                        None
                    }
                } else {
                    None
                };
                let (saved_case_chr, saved_case_w8) = self.shadow_prim_facts(&[binder.as_str()]);
                let mut added_chr: Option<String> = None;
                let mut added_w8: Option<String> = None;
                let read_w8_pair = matches!(
                    &**s,
                    Core::Prim(p, _) if matches!(p.as_str(), "readWord8OffAddr#" | "readWord8Array#")
                );
                if let Core::Prim(p, args) = &**s {
                    if p == "chr#" {
                        if let [Core::Var(u)] = &args[..] {
                            if u != binder && self.word8_vars.contains(u.as_str()) {
                                self.chr_src.insert(binder.clone(), u.clone());
                                added_chr = Some(binder.clone());
                            }
                        }
                    } else if matches!(
                        p.as_str(),
                        "indexWord8OffAddr#"
                            | "indexWord8Array#"
                            | "wordToWord8#"
                            | "narrow8Word#"
                            | "int8ToWord8#"
                            | "word8ToWord8#"
                            | "intToWord8#"
                    ) {
                        self.word8_vars.insert(binder.clone());
                        added_w8 = Some(binder.clone());
                    }
                }
                for a in &mut *alts {
                    match a {
                        Alt::Con(con, vars, b) => {
                            let mut alt_added: Vec<String> = Vec::new();
                            if let Some(flags) = self.strict_cons.get(con.as_str()) {
                                for (v, &is_strict) in vars.iter().zip(flags) {
                                    if is_strict && self.evaluated.insert(v.clone()) {
                                        alt_added.push(v.clone());
                                    }
                                }
                            }
                            let var_refs: Vec<&str> = if self.chr_src.is_empty() && self.word8_vars.is_empty() {
                                Vec::new()
                            } else {
                                vars.iter().map(|v| v.as_str()).collect()
                            };
                            let (saved_alt_chr, saved_alt_w8) = if var_refs.is_empty() {
                                (Vec::new(), Vec::new())
                            } else {
                                self.shadow_prim_facts(&var_refs)
                            };
                            let added_pair_w8 = if read_w8_pair && con == "Builtin.(,)" && vars.len() == 2 {
                                self.word8_vars.insert(vars[1].clone());
                                Some(vars[1].clone())
                            } else {
                                None
                            };
                            let known_val = (con.clone(), vars.iter().map(|v| Core::Var(v.clone())).collect::<Vec<_>>());
                            let prev_binder = self.local_known.insert(binder.clone(), known_val.clone());
                            let prev_scrut = scrut_var
                                .as_ref()
                                .filter(|sv| *sv != binder)
                                .map(|sv| (sv.clone(), self.local_known.insert(sv.clone(), known_val)));
                            self.expr_with_eval(b, true);
                            if let Some(prev) = prev_binder {
                                self.local_known.insert(binder.clone(), prev);
                            } else {
                                self.local_known.remove(binder.as_str());
                            }
                            if let Some((sv, prev)) = prev_scrut {
                                if let Some(p) = prev {
                                    self.local_known.insert(sv, p);
                                } else {
                                    self.local_known.remove(&sv);
                                }
                            }
                            if let Some(v) = added_pair_w8 {
                                self.word8_vars.remove(&v);
                            }
                            self.restore_prim_facts(saved_alt_chr, saved_alt_w8);
                            for v in alt_added {
                                self.evaluated.remove(&v);
                            }
                        }
                        Alt::Lit(_, b) | Alt::Default(b) => self.expr_with_eval(b, true),
                    }
                }
                if let Some(k) = added_chr {
                    self.chr_src.remove(&k);
                }
                if let Some(k) = added_w8 {
                    self.word8_vars.remove(&k);
                }
                self.restore_prim_facts(saved_case_chr, saved_case_w8);
                if let Some((k, prev)) = added_enum_tag {
                    if let Some(t) = prev {
                        self.known_enum_tags.insert(k, t);
                    } else {
                        self.known_enum_tags.remove(&k);
                    }
                }
                for v in added {
                    self.evaluated.remove(&v);
                }
                if self.merge_same_scrutinee_case(c) {
                    self.changed = true;
                    return;
                }
                // Exhaustive multi-alternative case whose arms all return the same atom (not bound
                // by any pattern): collapse to a single default arm so dead/evaluated scrutinees
                // disappear (e.g. after pushing `integerToInt` into `integerFromWord#`).
                if let Core::Case(_, _, alts) = c {
                    if alts.len() > 1 && alts.iter().any(|a| matches!(a, Alt::Default(_))) {
                        let same_atom = match alts.first().map(|a| match a {
                            Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => b,
                        }) {
                            Some(first) if is_atom(first) => {
                                let ok = alts.iter().all(|a| match a {
                                    Alt::Con(_, vars, b) => {
                                        b == first && !matches!(first, Core::Var(v) if vars.iter().any(|x| x == v))
                                    }
                                    Alt::Lit(_, b) | Alt::Default(b) => b == first,
                                });
                                ok.then(|| first.clone())
                            }
                            _ => None,
                        };
                        if let Some(atom) = same_atom {
                            *alts = vec![Alt::Default(atom)];
                            self.changed = true;
                            self.expr(c);
                            return;
                        }
                    }
                }
                // `case v as b of _ -> body` is redundant when `body` immediately forces `v` (or
                // `b`) before any other demand (e.g. from `I#`/`C#` pattern matching wrapping a
                // strict primitive such as `(I# x) == (I# y) = tagToEnum# (x ==# y)`).
                if let Core::Case(s, binder, alts) = c {
                    if let (Core::Var(v), [Alt::Default(body)]) = (&**s, &alts[..]) {
                        if forces_var_first(body, v, binder, &self.evaluated) {
                            let v_expr = Core::Var(v.clone());
                            let b_name = binder.clone();
                            let Some(Alt::Default(mut body)) = alts.pop() else { unreachable!() };
                            subst(&mut body, &b_name, &v_expr);
                            *c = body;
                            self.changed = true;
                            return;
                        }
                    }
                }
                // `case <plusAddr# base off> as u of _ -> body` where `u` is only used as the
                // base address of byte-stride `OffAddr#` / `plusAddr#` primops: fold `base` and
                // `off` directly into those ops so no heap `ADDR` cell is allocated.
                if fold_plus_addr_case(c, &self.evaluated) {
                    self.changed = true;
                    self.expr(c);
                    return;
                }
            }
            // Representation identities (Int# and Word# share it; Core is untyped, so coercions
            // are nothing), and Integer conversions of small literals, `IS`, `intToInteger`,
            // `integerFromWord#`, and additions/subtractions of multiples of 2^64.
            Core::Prim(p, args)
                if args.len() == 1
                    && matches!(p.as_str(), "int2Word#" | "word2Int#" | "integerToInt" | "integerToWord" | "unsafeCoerce" | "unsafeCoerce#" | "coerce") =>
            {
                self.expr_with_eval(&mut args[0], true);
                let integer = p.starts_with("integer");
                if integer {
                    if matches!(&args[0], Core::Let(_, body) if can_fold_integer_to_word64(body)) {
                        let Core::Prim(p, mut args) = take(c) else { unreachable!() };
                        let Core::Let(bs, body) = args.pop().unwrap() else { unreachable!() };
                        *c = Core::Let(bs, Box::new(Core::Prim(p, vec![*body])));
                        self.changed = true;
                        self.expr(c);
                        return;
                    }
                    let push_case = match &args[0] {
                        Core::Case(_, _, alts) if matches!(&alts[..], [Alt::Default(_)]) => true,
                        Core::Case(_, _, alts) if !alts.is_empty() => alts.iter().all(|a| {
                            let (Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b)) = a;
                            can_fold_integer_to_word64(b)
                        }),
                        _ => false,
                    };
                    if push_case {
                        let Core::Prim(p, mut args) = take(c) else { unreachable!() };
                        let Core::Case(s, b, mut alts) = args.pop().unwrap() else { unreachable!() };
                        for a in &mut alts {
                            let (Alt::Con(_, _, body) | Alt::Lit(_, body) | Alt::Default(body)) = a;
                            let inner = take(body);
                            *body = Core::Prim(p.clone(), vec![inner]);
                        }
                        *c = Core::Case(s, b, alts);
                        self.changed = true;
                        self.expr(c);
                        return;
                    }
                }
                let folded = if !integer {
                    Some(take(&mut args[0]))
                } else {
                    fold_integer_to_word64(&mut args[0], p)
                };
                if let Some(f) = folded {
                    *c = f;
                    self.changed = true;
                    self.expr(c);
                }
            }
            Core::Prim(p, args) if is_strict_prim(p) => {
                args.iter_mut().for_each(|a| self.expr_with_eval(a, true));
                if p == "ord#" && args.len() == 1 {
                    if let Core::Prim(ip, iargs) = &mut args[0] {
                        if ip == "chr#" && iargs.len() == 1 {
                            let fits_u32 = match &iargs[0] {
                                Core::Lit(Lit::Int(n)) => (0..=u32::MAX as i64).contains(n),
                                Core::Var(u) => self.word8_vars.contains(u.as_str()),
                                _ => false,
                            };
                            if fits_u32 {
                                let inner = take(&mut iargs[0]);
                                *c = inner;
                                self.changed = true;
                                self.expr(c);
                                return;
                            }
                        }
                    }
                } else if matches!(p.as_str(), "wordToWord8#" | "narrow8Word#" | "word8ToWord8#") && args.len() == 1 {
                    if let Core::Prim(ip, iargs) = &args[0] {
                        if matches!(
                            ip.as_str(),
                            "wordToWord8#" | "narrow8Word#" | "word8ToWord8#" | "int8ToWord8#" | "intToWord8#"
                        ) && iargs.len() == 1
                        {
                            let inner = take(&mut args[0]);
                            *c = inner;
                            self.changed = true;
                            self.expr(c);
                            return;
                        }
                    }
                }
                // Each argument that is not an atom is evaluated first, into a fresh variable.
                let mut cases = Vec::new();
                for a in args.iter_mut() {
                    if !is_atom(a) && !matches!(a, Core::Lit(Lit::Addr(_))) {
                        *self.fresh += 1;
                        let v = format!("s~{}", self.fresh);
                        cases.push((v.clone(), std::mem::replace(a, Core::Var(v))));
                    }
                }
                if !cases.is_empty() {
                    self.changed = true;
                } else if p == "ord#" && args.len() == 1 {
                    if let Core::Lit(Lit::Char(ch)) = &args[0] {
                        *c = Core::Lit(Lit::Int(*ch as i64));
                        self.changed = true;
                        return;
                    }
                    if let Core::Var(v) = &args[0] {
                        if let Some(u) = self.chr_src.get(v.as_str()).cloned() {
                            *c = Core::Var(u);
                            self.changed = true;
                            return;
                        }
                    }
                } else if matches!(p.as_str(), "wordToWord8#" | "narrow8Word#" | "word8ToWord8#") && args.len() == 1 {
                    if let Core::Var(v) = &args[0] {
                        if self.word8_vars.contains(v.as_str()) {
                            *c = Core::Var(v.clone());
                            self.changed = true;
                            return;
                        }
                    }
                }
                if cases.is_empty() {
                    if let Some(v) = fold(p, args) {
                        *c = Core::Lit(Lit::Int(v));
                        self.changed = true;
                        return;
                    } else if let Some(a) = identity(p, args, &self.evaluated) {
                        *c = a;
                        self.changed = true;
                        return;
                    }
                }
                let mut e = take(c);
                for (v, a) in cases.into_iter().rev() {
                    e = Core::Case(Box::new(a), v, vec![Alt::Default(e)]);
                }
                *c = e;
            }
            // `seq a b` is a case of `a` with one default alternative, so that the case
            // rewrites (case of case, of an evaluated variable) see it.
            Core::Prim(p, args) if p == "seq" && args.len() == 2 => {
                let b = args.pop().expect("two arguments");
                let a = args.pop().expect("two arguments");
                *self.fresh += 1;
                *c = Core::Case(Box::new(a), format!("sq~{}", self.fresh), vec![Alt::Default(b)]);
                self.changed = true;
                self.expr(c);
            }
            Core::Con(_, args) => {
                args.iter_mut().for_each(|a| self.expr_with_eval(a, false));
                if self.eval_pos {
                    let mut cases = Vec::new();
                    for a in args.iter_mut() {
                        if !is_atom(a) && self.ok_for_spec(a) {
                            *self.fresh += 1;
                            let v = format!("sp~{}", self.fresh);
                            cases.push((v.clone(), std::mem::replace(a, Core::Var(v))));
                        }
                    }
                    if !cases.is_empty() {
                        self.changed = true;
                        let mut e = take(c);
                        for (v, a) in cases.into_iter().rev() {
                            e = Core::Case(Box::new(a), v, vec![Alt::Default(e)]);
                        }
                        *c = e;
                        self.expr(c);
                    }
                }
            }
            Core::Prim(p, args) => {
                if p == "raise#" {
                    let saved_budget = std::mem::replace(&mut self.budget, 0);
                    let saved_rule_budget = std::mem::replace(&mut self.rule_budget, 0);
                    args.iter_mut().for_each(|a| self.expr_with_eval(a, false));
                    self.budget = saved_budget;
                    self.rule_budget = saved_rule_budget;
                } else {
                    args.iter_mut().for_each(|a| self.expr_with_eval(a, false));
                }
            }
        }
    }

    /// Evaluates small, total primitive arguments (`ok_for_spec`) before a non-PAP call instead
    /// of allocating a thunk for them. Wrapping the call itself ensures the argument is only
    /// computed when the call is entered (safe even inside a lazy constructor field).
    fn speculate_app_args(&mut self, c: &mut Core) {
        if !matches!(c, Core::App(..)) {
            return;
        }
        // Inspect the full application spine without mutating first.
        let mut nargs = 0usize;
        let mut has_spec = false;
        let mut cur: &Core = c;
        while let Core::App(f, a) = cur {
            nargs += 1;
            if !is_atom(a) && self.ok_for_spec(a) {
                has_spec = true;
            }
            cur = f;
        }
        if !has_spec {
            return;
        }
        match cur {
            Core::Lam(..) | Core::Case(..) | Core::Fail(_) => return,
            Core::Var(v) if v == ONE_SHOT => return,
            Core::Var(v) if !self.eval_pos && self.arity(v) > nargs => return,
            _ => {}
        }
        // Replace each speculable argument in left-to-right order and wrap the call in `case`s.
        let mut cases: Vec<(String, Core)> = Vec::new();
        let mut cur_mut: &mut Core = c;
        while let Core::App(f, a) = cur_mut {
            if !is_atom(a) && self.ok_for_spec(a) {
                *self.fresh += 1;
                let v = format!("sp~{}", self.fresh);
                cases.push((v.clone(), std::mem::replace(&mut **a, Core::Var(v))));
            }
            cur_mut = f;
        }
        if cases.is_empty() {
            return;
        }
        // `cases` was collected right-to-left (outermost arg first), so iterating directly wraps
        // the leftmost arg outermost.
        let mut e = take(c);
        for (v, a) in cases {
            e = Core::Case(Box::new(a), v, vec![Alt::Default(e)]);
        }
        *c = e;
        self.changed = true;
        self.expr(c);
    }

    /// `let x = e in case x as b of alts` (x not in e) as `case e as x of alts`, with `b` as `x`.
    fn strict_let(&mut self, c: &mut Core) {
        let Core::Let(bs, body) = c else { return };
        let [(x, e)] = &bs[..] else { return };
        if mentions(e, x) || self.is_value(e) {
            return;
        }
        let direct = matches!(&**body, Core::Case(s, _, _) if matches!(&**s, Core::Var(v) if v == x));
        if !direct {
            // The body certainly evaluates x: x is evaluated first instead of allocated.
            if !is_forced_total(body, x.as_str()) {
                return;
            }
            let Core::Let(mut bs, body) = take(c) else { unreachable!() };
            let (x, e) = bs.pop().expect("one binding");
            *c = Core::Case(Box::new(e), x, vec![Alt::Default(*body)]);
            self.changed = true;
            return;
        }
        let Core::Let(mut bs, body) = take(c) else { unreachable!() };
        let (x, e) = bs.pop().expect("one binding");
        let Core::Case(_, b, mut alts) = *body else { unreachable!() };
        let var = Core::Var(x.clone());
        for a in alts.iter_mut() {
            match a {
                Alt::Con(_, _, body) | Alt::Lit(_, body) | Alt::Default(body) => subst(body, &b, &var),
            }
        }
        *c = Core::Case(Box::new(e), x, alts);
        self.changed = true;
    }

    /// `let p = C e1 x in .. case p of C a b -> ..`: the constructor's fields that are not atoms
    /// are bound first (`let f = e1; p = C f x`), so that the case of `p` reduces (the known
    /// constructors are those of atoms). The fields were allocated with `p` anyway; `p` itself may
    /// then go. A lazy RWS or Writer bind builds such a tuple and takes it apart at once.
    fn bind_scrutinised_con_fields(&mut self, c: &mut Core) -> bool {
        let Core::Let(bs, _body) = c else { return false };
        let targets: Vec<usize> = bs
            .iter()
            .enumerate()
            .filter(|(_, (x, r))| {
                matches!(r, Core::Con(k, args) if !is_dict_con(k) && args.iter().any(|a| !is_atom(a)))
                    && self.scrutinised.contains(x.as_str())
            })
            .map(|(i, _)| i)
            .collect();
        if targets.is_empty() {
            return false;
        }
        let mut extra = Vec::new();
        for i in targets {
            let Core::Con(_, args) = &mut bs[i].1 else { unreachable!() };
            for a in args.iter_mut() {
                if !is_atom(a) {
                    *self.fresh += 1;
                    let v = format!("cf~{}", self.fresh);
                    extra.push((v.clone(), std::mem::replace(a, Core::Var(v))));
                }
            }
        }
        // In the same group: a field may mention the group's bindings (split later).
        bs.extend(extra);
        true
    }

    /// Converts a non-recursive `let x = e in body` into `case e as x of _ -> body` when `e` is a
    /// small total primitive computation on already-evaluated operands (`ok_for_speculation`),
    /// avoiding thunk allocation even when `x` is only referenced inside lazy constructor fields.
    fn speculate_let(&mut self, c: &mut Core) {
        let Core::Let(bs, body) = c else { return };
        let [(x, e)] = &bs[..] else { return };
        if mentions(e, x) || self.is_value(e) || !mentions(body, x) {
            return;
        }
        if !self.ok_for_spec(e) {
            return;
        }
        let Core::Let(mut bs, body) = take(c) else { unreachable!() };
        let (x, e) = bs.pop().expect("one binding");
        *c = Core::Case(Box::new(e), x, vec![Alt::Default(*body)]);
        self.changed = true;
    }

    /// Floats a single non-recursive `let x = rhs` past any non-interfering inner lets into the
    /// alternatives of an inner `case scrut of alts` when `scrut` does not mention `x` and either:
    /// - only one alternative mentions `x` (zero duplication, avoids allocation on other paths), or
    /// - two alternatives mention `x`, `rhs` is a small thunk, and at least one branch strictly
    ///   uses `x` (turning `filter`/list-comprehension tail thunks into direct tail calls on the
    ///   rejected branch while delaying thunk allocation to the accepted branch).
    fn float_let_into_case(&mut self, c: &mut Core) -> bool {
        let Core::Let(bs, body) = c else { return false };
        let [(x, rhs)] = &bs[..] else { return false };
        if mentions(rhs, x) || self.mentions_any_pending(rhs) {
            return false;
        }
        // Walk past intervening lets that neither mention `x` nor shadow a free var of `rhs`.
        let mut depth = 0usize;
        let mut cur: &Core = body;
        while let Core::Let(ibs, ibody) = cur {
            if depth >= 16 || ibs.iter().any(|(n, r)| n == x || mentions(r, x) || mentions(rhs, n)) {
                return false;
            }
            depth += 1;
            cur = ibody;
        }
        let alts_mention_free = |alts: &[Alt], binder: &str, name: &str| -> bool {
            if binder == name {
                return false;
            }
            alts.iter().any(|a| match a {
                Alt::Con(_, vars, b) => !vars.iter().any(|v| v == name) && mentions(b, name),
                Alt::Lit(_, b) | Alt::Default(b) => mentions(b, name),
            })
        };
        let mut case_depth = 0usize;
        let (binder, alts) = loop {
            let Core::Case(scrut, binder, alts) = cur else { return false };
            if mentions(scrut, x) {
                if case_depth >= 8 || alts_mention_free(alts, binder, x) {
                    return false;
                }
                case_depth += 1;
                cur = scrut;
                continue;
            }
            if binder == x || mentions(rhs, binder) {
                return false;
            }
            // When descending into a scrutinee, require a multi-alt case so we never oscillate
            // with `sink_scrut` (which sinks outer cases past single-alt cases).
            if case_depth > 0 && alts.len() < 2 {
                return false;
            }
            break (binder, alts);
        };
        let _ = binder;
        let mut used_idxs = Vec::new();
        for (i, a) in alts.iter().enumerate() {
            let (shadowed, abody) = match a {
                Alt::Con(_, vars, b) => {
                    if vars.iter().any(|v| v == x) {
                        (true, b)
                    } else {
                        if vars.iter().any(|v| mentions(rhs, v)) && mentions(b, x) {
                            return false;
                        }
                        (false, b)
                    }
                }
                Alt::Lit(_, b) | Alt::Default(b) => (false, b),
            };
            if !shadowed && mentions(abody, x) {
                used_idxs.push(i);
            }
        }
        let should_float = match used_idxs.len() {
            1 => true,
            2 if case_depth == 0 => {
                !self.is_value(rhs)
                    && size(rhs, 36) <= 35
                    && used_idxs.iter().any(|&i| {
                        let abody = match &alts[i] {
                            Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => b,
                        };
                        matches!(abody, Core::Var(v) if v == x) || is_forced_total(abody, x.as_str())
                    })
            }
            _ => false,
        };
        if !should_float {
            return false;
        }
        let Core::Let(mut bs, inner) = take(c) else { unreachable!() };
        let (x, rhs) = bs.pop().expect("one binding");
        *c = *inner;
        let mut target = &mut *c;
        for _ in 0..depth {
            let Core::Let(_, ibody) = target else { unreachable!() };
            target = ibody;
        }
        for _ in 0..case_depth {
            let Core::Case(scrut, _, _) = target else { unreachable!() };
            target = scrut;
        }
        let Core::Case(_, _, alts) = target else { unreachable!() };
        if used_idxs.len() == 1 {
            let abody = match &mut alts[used_idxs[0]] {
                Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => b,
            };
            *abody = Core::Let(vec![(x, rhs)], Box::new(take(abody)));
        } else {
            let i0 = used_idxs[0];
            let i1 = used_idxs[1];
            *self.fresh += 1;
            let tag = format!("~fl{}", self.fresh);
            let x2 = format!("{x}{tag}");
            let mut rhs2 = rhs.clone();
            let mut map = HashMap::default();
            freshen(&mut rhs2, &tag, &mut map);
            let abody0 = match &mut alts[i0] {
                Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => b,
            };
            *abody0 = Core::Let(vec![(x.clone(), rhs)], Box::new(take(abody0)));
            let abody1 = match &mut alts[i1] {
                Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => b,
            };
            subst(abody1, &x, &Core::Var(x2.clone()));
            *abody1 = Core::Let(vec![(x2, rhs2)], Box::new(take(abody1)));
        }
        true
    }

    /// Whether every free occurrence of `x` in `e` lies inside a diverging/bottoming subexpression
    /// (including lambdas whose bodies unconditionally diverge, e.g. `\_ -> error d ...`).
    fn used_only_in_bottom(&self, e: &Core, x: &str) -> bool {
        let mut fuel = USED_ONLY_IN_BOTTOM_FUEL;
        self.used_only_in_bottom_fuel(e, x, &mut fuel)
    }

    /// `used_only_in_bottom` with a work budget. Each node visited, and each `let` peeled while
    /// looking for a diverging body, spends one unit; an empty budget answers `false` (keep the
    /// binding where it is). Without it, long `let` chains are walked again at every level and
    /// once per binding, which never finished on ShellCheck.
    fn used_only_in_bottom_fuel(&self, e: &Core, x: &str, fuel: &mut usize) -> bool {
        if *fuel == 0 {
            return false;
        }
        *fuel -= 1;
        let (_, mut inner) = lambdas(e);
        while let Core::Let(_, b) = inner {
            if *fuel == 0 {
                return false;
            }
            *fuel -= 1;
            inner = b;
        }
        if is_bottom_expr_with(inner, self.env) {
            return true;
        }
        match e {
            Core::Var(v) => v != x,
            Core::Lit(_) | Core::Fail(_) => true,
            Core::App(f, a) => self.used_only_in_bottom_fuel(f, x, fuel) && self.used_only_in_bottom_fuel(a, x, fuel),
            Core::Lam(p, b) => p == x || self.used_only_in_bottom_fuel(b, x, fuel),
            Core::Con(_, args) | Core::Prim(_, args) => {
                args.iter().all(|a| self.used_only_in_bottom_fuel(a, x, fuel))
            }
            Core::Case(s, b, alts) => {
                self.used_only_in_bottom_fuel(s, x, fuel)
                    && (b == x
                        || alts.iter().all(|a| match a {
                            Alt::Con(_, vs, body) => {
                                vs.iter().any(|v| v == x) || self.used_only_in_bottom_fuel(body, x, fuel)
                            }
                            Alt::Lit(_, body) | Alt::Default(body) => {
                                self.used_only_in_bottom_fuel(body, x, fuel)
                            }
                        }))
            }
            Core::Let(bs, body) => {
                if bs.iter().any(|(n, _)| n == x) {
                    return true;
                }
                if !self.used_only_in_bottom_fuel(body, x, fuel) {
                    return false;
                }
                bs.iter().all(|(n, r)| {
                    self.used_only_in_bottom_fuel(r, x, fuel)
                        || (!mentions(r, n)
                            && bs.iter().all(|(m, mr)| m == n || !mentions(mr, n))
                            && self.used_only_in_bottom_fuel(body, n, fuel))
                })
            }
        }
    }

    /// Floats a non-recursive binding `let x = rhs in ...` inward when every use of `x` lies in
    /// diverging/bottoming paths (e.g. `HasCallStack` `PushCallStack` dictionaries in `!!`):
    /// - `let x = rhs in \p1 -> ... -> inner` => `\p1 -> ... -> let x = rhs in inner`
    /// - `let x = rhs in let y = yrhs in body` (when `x` is only used in `yrhs`)
    ///   => `let y = (let x = rhs in yrhs) in body`
    ///
    /// This exposes outer lambdas for full arity / direct calls and avoids allocating cold error
    /// thunks on the hot path, while never duplicating work on any non-diverging path.
    fn float_cold_let_inward(&mut self, c: &mut Core) -> bool {
        let Core::Let(bs, body) = c else { return false };
        let [(x, rhs)] = &bs[..] else { return false };
        match &**body {
            // Case A: float inward across leading lambdas that do not capture/shadow `x` or `rhs`.
            Core::Lam(..) => {
                if mentions(rhs, x) || self.mentions_any_pending(rhs) {
                    return false;
                }
                let mut lam_depth = 0usize;
                let mut cur: &Core = body;
                while let Core::Lam(p, inner) = cur {
                    if p == x || mentions(rhs, p) {
                        break;
                    }
                    lam_depth += 1;
                    cur = inner;
                }
                if lam_depth == 0 || !mentions(body, x) || !self.used_only_in_bottom(body, x) {
                    return false;
                }
                let Core::Let(mut bs, mut inner) = take(c) else { unreachable!() };
                let (x, rhs) = bs.pop().expect("one binding");
                let mut params_out = Vec::with_capacity(lam_depth);
                for _ in 0..lam_depth {
                    let Core::Lam(p, next) = *inner else { unreachable!() };
                    params_out.push(p);
                    inner = next;
                }
                let mut rebuilt = Core::Let(vec![(x, rhs)], inner);
                for p in params_out.into_iter().rev() {
                    rebuilt = Core::Lam(p, Box::new(rebuilt));
                }
                *c = rebuilt;
                true
            }
            // Case B: float into a single sibling `Let` RHS when the outer `Let` body does not use `x`.
            Core::Let(ibs, ibody) => {
                let [(y, yrhs)] = &ibs[..] else { return false };
                if y == x
                    || mentions(rhs, x)
                    || mentions(rhs, y)
                    || self.mentions_any_pending(rhs)
                    || !mentions(yrhs, x)
                    || !self.used_only_in_bottom(yrhs, x)
                    || mentions(ibody, x)
                {
                    return false;
                }
                let Core::Let(mut bs, inner) = take(c) else { unreachable!() };
                let (x, rhs) = bs.pop().expect("one binding");
                let Core::Let(mut ibs, ibody) = *inner else { unreachable!() };
                let (y, yrhs) = ibs.pop().expect("one inner binding");
                *c = Core::Let(vec![(y, Core::Let(vec![(x, rhs)], Box::new(yrhs)))], ibody);
                true
            }
            _ => false,
        }
    }

    /// Factors a shared outer constructor match out of a pattern-match fallthrough join point:
    /// ```text
    /// let k u = case x as cb2 of { C vs2 -> inner2; rest... }
    /// in  case x as cb1 of { C vs1 -> inner1; _ -> k () }
    /// ```
    /// becomes:
    /// ```text
    /// case x as cb1 of
    ///   C vs1 -> let k u = inner2[vs2:=vs1, cb2:=cb1] in inner1
    ///   rest[cb2:=cb1]...
    /// ```
    /// Collapses nested constructor-wrapped pattern match chains (such as Happy's 160-arm
    /// `L _ ITxxx` in `happyTerminalToTok`) into a single outer destructuring plus a flat inner
    /// jump table once `k` becomes single-use and `merge_same_scrutinee_case` runs.
    fn factor_join_case(&mut self, c: &mut Core) -> bool {
        fn contains_name(e: &Core, name: &str) -> bool {
            match e {
                Core::Var(v) => v == name,
                Core::Lit(_) | Core::Fail(_) => false,
                Core::App(f, a) => contains_name(f, name) || contains_name(a, name),
                Core::Lam(p, b) => p == name || contains_name(b, name),
                Core::Let(bs, b) => {
                    bs.iter().any(|(n, r)| n == name || contains_name(r, name))
                        || contains_name(b, name)
                }
                Core::Case(s, cb, alts) => {
                    contains_name(s, name)
                        || cb == name
                        || alts.iter().any(|a| match a {
                            Alt::Con(_, vs, b) => {
                                vs.iter().any(|v| v == name) || contains_name(b, name)
                            }
                            Alt::Lit(_, b) | Alt::Default(b) => contains_name(b, name),
                        })
                }
                Core::Con(_, args) | Core::Prim(_, args) => {
                    args.iter().any(|a| contains_name(a, name))
                }
            }
        }

        let Core::Let(bs, body) = c else { return false };
        let [(k, Core::Lam(u, k_body))] = &bs[..] else { return false };
        if mentions(k_body, k)
            || mentions(k_body, u)
            || self.mentions_any_pending(k_body)
        {
            return false;
        }
        let Core::Case(scrut1, cb1, alts1) = &**body else { return false };
        let Core::Var(x1) = &**scrut1 else { return false };
        if x1 == k || x1 == u {
            return false;
        }
        let [Alt::Con(c1, vs1, _inner1), Alt::Default(def1)] = &alts1[..] else {
            return false;
        };
        // Default branch must be a direct call `k ()` (or other non-diverging nullary con/lit).
        let Core::App(df, darg) = def1 else { return false };
        if !matches!(&**df, Core::Var(v) if v == k) {
            return false;
        }
        if !matches!(&**darg, Core::Con(_, a) if a.is_empty()) && !matches!(&**darg, Core::Lit(_)) {
            return false;
        }
        if cb1 == k || cb1 == u || vs1.iter().any(|v| v == k || v == u) {
            return false;
        }
        // `k_body` must scrutinise the same `Var(x1)` with a matching constructor `c1` before any
        // `Default` alternative.
        let Core::Case(scrut2, cb2, alts2) = &**k_body else { return false };
        let Core::Var(x2) = &**scrut2 else { return false };
        if x2 != x1 {
            return false;
        }
        let match_idx = alts2
            .iter()
            .take_while(|a| !matches!(a, Alt::Default(_)))
            .position(|a| matches!(a, Alt::Con(c2, vs2, _) if c2 == c1 && vs2.len() == vs1.len()));
        let Some(match_idx) = match_idx else { return false };
        if alts2.iter().any(|a| matches!(a, Alt::Lit(..))) {
            return false;
        }
        // Ensure `cb1` and `vs1` cannot collide with or be captured by anything in `k_body`.
        if (cb1 != cb2 && contains_name(k_body, cb1))
            || vs1.iter().any(|v| contains_name(k_body, v))
        {
            return false;
        }
        // Also ensure `vs1` has distinct names (so parallel renaming `vs2 -> vs1` is sound).
        if vs1.iter().enumerate().any(|(i, v)| v == cb1 || vs1[..i].contains(v)) {
            return false;
        }

        let Core::Let(mut bs, body) = take(c) else { unreachable!() };
        let (k, k_lam) = bs.pop().expect("one binding");
        let Core::Lam(u, k_body) = k_lam else { unreachable!() };
        let Core::Case(_, cb2, alts2) = *k_body else { unreachable!() };
        let Core::Case(scrut1, cb1, mut alts1) = *body else { unreachable!() };
        let Alt::Con(c1, vs1, inner1) = alts1.remove(0) else { unreachable!() };

        let mut matched: Option<(Vec<String>, Core)> = None;
        let mut rest_alts = Vec::with_capacity(alts2.len().saturating_sub(1));
        for (i, a) in alts2.into_iter().enumerate() {
            if i == match_idx {
                let Alt::Con(_, vs2, inner2) = a else { unreachable!() };
                matched = Some((vs2, inner2));
            } else if matches!(&a, Alt::Con(c2, _, _) if c2 == &c1) {
                // Unreachable duplicate constructor arm.
                continue;
            } else {
                rest_alts.push(a);
            }
        }
        let (vs2, mut inner2) = matched.expect("matched constructor arm");

        // Rename `cb2 -> cb1` and `vs2 -> vs1` (with `vs2` shadowing `cb2`) in `inner2`.
        let mut renames: HashMap<String, String> = HashMap::default();
        if cb2 != cb1 {
            renames.insert(cb2.clone(), cb1.clone());
        }
        for (v2, v1) in vs2.iter().zip(vs1.iter()) {
            if v2 == v1 {
                renames.remove(v2.as_str());
            } else {
                renames.insert(v2.clone(), v1.clone());
            }
        }
        if !renames.is_empty() {
            let mut shadowed = HashMap::default();
            rename_free_many(&mut inner2, &renames, &mut shadowed);
        }

        // Rename `cb2 -> cb1` in `rest_alts` (respecting shadowing by each arm's pattern vars).
        if cb2 != cb1 {
            let mut cb_renames: HashMap<String, String> = HashMap::default();
            cb_renames.insert(cb2.clone(), cb1.clone());
            let mut shadowed = HashMap::default();
            for a in &mut rest_alts {
                match a {
                    Alt::Con(_, rvs, rbody) => {
                        if !rvs.iter().any(|v| v == &cb2) {
                            rename_free_many(rbody, &cb_renames, &mut shadowed);
                        }
                    }
                    Alt::Lit(_, rbody) | Alt::Default(rbody) => {
                        rename_free_many(rbody, &cb_renames, &mut shadowed);
                    }
                }
            }
        }

        let new_inner1 = if mentions(&inner1, &k) {
            Core::Let(vec![(k, Core::Lam(u, Box::new(inner2)))], Box::new(inner1))
        } else {
            inner1
        };
        let mut new_alts = Vec::with_capacity(1 + rest_alts.len());
        new_alts.push(Alt::Con(c1, vs1, new_inner1));
        new_alts.extend(rest_alts);
        *c = Core::Case(scrut1, cb1, new_alts);
        true
    }

    /// Whether a leaf result expression is a known constructor, literal, or enum tag that
    /// immediately resolves an enclosing `case`.
    fn is_known_result(&self, e: &Core) -> bool {
        match e {
            Core::Con(..) | Core::Lit(Lit::Int(_) | Lit::Char(_)) => true,
            Core::Var(v) => {
                self.local_known.contains_key(v.as_str())
                    || self.env.known(v.as_str()).is_some()
                    || self.env.literal(v.as_str()).is_some()
                    || self.known_enum_tags.contains_key(v.as_str())
            }
            _ => false,
        }
    }

    /// Whether at least one non-diverging result of `e` is a known constructor/literal.
    fn any_result_known(&self, e: &Core) -> bool {
        match e {
            Core::Case(_, _, alts) => alts.iter().any(|a| {
                let (Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b)) = a;
                !is_bottom_expr(b) && self.any_result_known(b)
            }),
            Core::Let(_, b) => self.any_result_known(b),
            Core::Fail(_) => false,
            _ => self.is_known_result(e),
        }
    }

    /// `case (case s of alts1) as b of alts2` with `alts2` small: pushes a fresh copy of `alts2`
    /// into each result of the inner case, avoiding join-point/constructor materialisation.
    /// Single-default outer cases use `push_size` / `push_call_size`; multi-alt outer cases push
    /// within `push_size` whenever at least one inner result is a known constructor/literal.
    fn push_small_case(&mut self, c: &mut Core) -> bool {
        if self.budget == 0 {
            return false;
        }
        let Core::Case(s, b, alts) = c else { return false };
        let Core::Case(_, b_in, inner_alts) = s.as_ref() else { return false };
        // When each (non-diverging) result of the inner case is a constructor or literal, and no
        // two select the same alternative of the outer one, pushing copies each outer
        // alternative at most once: no code grows, whatever their size, and the constructors
        // are never built (`case (case f c of True -> Just c; _ -> Nothing) of Just x -> ..`).
        // A result selecting an alternative that is itself a case of one of its fields routes
        // on through that field (`case (case xs of [] -> (s, Nothing); c : cs -> (s, Just ..))
        // of (s', r) -> case r of ..`, Parsec's inlined `uncons`): distinct routes, none a
        // prefix of another, still copy nothing twice.
        let no_dup = {
            let mut routes: Vec<Vec<usize>> = Vec::new();
            let all = inner_alts.iter().all(|a| {
                let (vars, body): (&[String], &Core) = match a {
                    Alt::Con(_, vars, body) => (vars, body),
                    Alt::Lit(_, body) | Alt::Default(body) => (&[], body),
                };
                if is_bottom_expr(body) {
                    return true;
                }
                let mut route = Vec::new();
                let mut shadowed = Vec::with_capacity(1 + vars.len());
                shadowed.push(b_in.clone());
                shadowed.extend(vars.iter().cloned());
                if !self.route(alts, body, &mut route, &mut shadowed, 5) {
                    return false;
                }
                routes.push(route);
                true
            });
            all && !routes.is_empty()
                && routes.iter().enumerate().all(|(i, r)| routes.iter().enumerate().all(|(j, q)| i == j || !q.starts_with(r)))
        };
        let deep_ok = !no_dup && results(s, PUSH_RESULTS) <= PUSH_RESULTS;
        let one_level = no_dup || !deep_ok && {
            let mut non_bottom = 0usize;
            let mut has_direct_known = false;
            for a in inner_alts {
                let (Alt::Con(_, _, body) | Alt::Lit(_, body) | Alt::Default(body)) = a;
                if !is_bottom_expr(body) {
                    non_bottom += 1;
                    if self.is_known_result(body) {
                        has_direct_known = true;
                    }
                }
            }
            non_bottom <= PUSH_RESULTS && has_direct_known
        };
        if !deep_ok && !one_level {
            return false;
        }
        if no_dup {
            // Nothing is copied twice: no size bound.
        } else if let [Alt::Default(body)] = &alts[..] {
            let limit = if deep_ok && results(s, 3) <= 2 && app_head_mentions(body, b) {
                self.tune.push_call_size
            } else {
                self.tune.push_size
            };
            if size(body, limit + 1) > limit {
                return false;
            }
        } else {
            if !one_level && !self.any_result_known(s) {
                return false;
            }
            let limit = self.tune.push_size;
            let mut total = 0usize;
            for a in alts.iter() {
                let (Alt::Con(_, _, body) | Alt::Lit(_, body) | Alt::Default(body)) = a;
                total += hot_size(body, (limit + 1).saturating_sub(total));
                if total > limit {
                    return false;
                }
            }
        }
        // A single-use binding waiting for its occurrence (see `pending`) must keep one.
        if !self.pending.is_empty()
            && alts.iter().any(|a| {
                let (Alt::Con(_, _, body) | Alt::Lit(_, body) | Alt::Default(body)) = a;
                self.mentions_any_pending(body)
            })
        {
            return false;
        }
        let Core::Case(inner, b, alts) = take(c) else { unreachable!() };
        let mut inner = *inner;
        let fresh = &mut *self.fresh;
        let mut wrap = |r: &mut Core| {
            *fresh += 1;
            let tag = format!("~p{fresh}");
            let mut copy = Core::Case(Box::new(Core::Lit(Lit::Int(0))), b.clone(), alts.clone());
            freshen(&mut copy, &tag, &mut HashMap::default());
            if let Core::Case(scrut, _, _) = &mut copy {
                **scrut = take(r);
            }
            *r = copy;
        };
        if one_level {
            if let Core::Case(_, _, inner_alts) = &mut inner {
                for a in inner_alts {
                    let (Alt::Con(_, _, body) | Alt::Lit(_, body) | Alt::Default(body)) = a;
                    if !is_bottom_expr(body) {
                        wrap(body);
                    }
                }
            }
        } else {
            at_results(&mut inner, &mut wrap);
        }
        *c = inner;
        true
    }

    /// The alternatives of `alts` (and of cases of their fields, `depth` deep) that a
    /// constructor or literal `e` selects, appended to `route`; false when `e` is not one.
    fn route(&self, alts: &[Alt], mut e: &Core, route: &mut Vec<usize>, shadowed: &mut Vec<String>, depth: usize) -> bool {
        let saved_len = shadowed.len();
        loop {
            match e {
                Core::Let(bs, b) => {
                    for (x, _) in bs {
                        shadowed.push(x.clone());
                    }
                    e = b;
                }
                Core::Case(_, cb, inner) if matches!(&inner[..], [Alt::Default(_)]) => {
                    shadowed.push(cb.clone());
                    let [Alt::Default(b)] = &inner[..] else { unreachable!() };
                    e = b;
                }
                _ => break,
            }
        }
        let (con, fields): (Option<&str>, &[Core]) = match e {
            Core::Con(k, args) => (Some(k.as_str()), &args[..]),
            Core::Var(v) if !shadowed.iter().any(|s| s == v) => {
                let found = self
                    .local_known
                    .get(v.as_str())
                    .map(|(k, fs)| (k.as_str(), fs.as_slice()))
                    .or_else(|| self.env.known(v.as_str()));
                match found {
                    Some((k, fs)) => (Some(k), fs),
                    None => {
                        shadowed.truncate(saved_len);
                        return false;
                    }
                }
            }
            Core::Lit(Lit::Int(_) | Lit::Char(_)) => (None, &[]),
            _ => {
                shadowed.truncate(saved_len);
                return false;
            }
        };
        let default = || alts.iter().position(|a| matches!(a, Alt::Default(_)));
        let i = match (con, e) {
            (Some(k), _) => alts
                .iter()
                .position(|a| matches!(a, Alt::Con(k2, vars, _) if k2 == k && vars.len() == fields.len()))
                .or_else(default),
            (None, Core::Lit(l)) => alts.iter().position(|a| matches!(a, Alt::Lit(l2, _) if l2 == l)).or_else(default),
            _ => None,
        };
        let Some(i) = i else {
            shadowed.truncate(saved_len);
            return false;
        };
        route.push(i);
        // On through a case of one of the selected alternative's fields.
        if let Alt::Con(_, vars, Core::Case(sc, _, alts2)) = &alts[i] {
            if let Core::Var(x) = &**sc {
                if let Some(j) = vars.iter().position(|v| v == x) {
                    if depth > 0 {
                        let _ = self.route(alts2, &fields[j], route, shadowed, depth - 1);
                    }
                    // Not known: the route stops at this alternative (and covers its cases).
                }
            }
        }
        shadowed.truncate(saved_len);
        true
    }

    /// Sinks `case <cur> as binder of alts` past an already-simplified chain of `Let`s and
    /// single-live-alt `Case`s in `cur` in one linear pass without re-simplifying outer scrutinees.
    fn sink_case_into_scrut(&mut self, cur: &mut Core, binder: String, alts: Vec<Alt>) {
        let mut added_eval: Vec<String> = Vec::new();
        let mut saved_known: Vec<(String, Option<(String, Vec<Core>)>)> = Vec::new();
        let mut saved_prim: Vec<(Vec<(String, String)>, Vec<String>)> = Vec::new();
        let mut target: &mut Core = cur;
        loop {
            match target {
                Core::Let(bs, body) => {
                    if !self.chr_src.is_empty() || !self.word8_vars.is_empty() {
                        let names: Vec<&str> = bs.iter().map(|(n, _)| n.as_str()).collect();
                        saved_prim.push(self.shadow_prim_facts(&names));
                    }
                    for (name, rhs) in bs.iter() {
                        if matches!(rhs, Core::Con(..) | Core::Lam(..)) && self.evaluated.insert(name.clone()) {
                            added_eval.push(name.clone());
                        }
                        if let Core::Con(con, args) = rhs {
                            if args.iter().all(is_atom) {
                                let prev = self.local_known.insert(name.clone(), (con.clone(), args.clone()));
                                saved_known.push((name.clone(), prev));
                            }
                        }
                    }
                    target = &mut **body;
                }
                Core::Case(_, _, inner) => {
                    let mut live_idx = None;
                    let mut live_count = 0usize;
                    for (i, a) in inner.iter().enumerate() {
                        let (Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b)) = a;
                        if !is_bottom_expr(b) {
                            live_idx = Some(i);
                            live_count += 1;
                            if live_count > 1 {
                                break;
                            }
                        }
                    }
                    if live_count == 0 {
                        for (sc, sw) in saved_prim.into_iter().rev() {
                            self.restore_prim_facts(sc, sw);
                        }
                        for (k, prev) in saved_known.into_iter().rev() {
                            match prev {
                                Some(p) => { self.local_known.insert(k, p); }
                                None => { self.local_known.remove(&k); }
                            }
                        }
                        for v in added_eval {
                            self.evaluated.remove(&v);
                        }
                        return;
                    }
                    if live_count != 1 {
                        break;
                    }
                    let one = live_idx.unwrap();
                    let Core::Case(s2, b2, inner) = target else { unreachable!() };
                    if !self.chr_src.is_empty() || !self.word8_vars.is_empty() {
                        saved_prim.push(self.shadow_prim_facts(&[b2.as_str()]));
                    }
                    if self.evaluated.insert(b2.clone()) {
                        added_eval.push(b2.clone());
                    }
                    let scrut_var = match &**s2 {
                        Core::Var(v) => {
                            if self.evaluated.insert(v.clone()) {
                                added_eval.push(v.clone());
                            }
                            Some(v.clone())
                        }
                        _ => None,
                    };
                    match &mut inner[one] {
                        Alt::Con(con, vars, b) => {
                            if !self.chr_src.is_empty() || !self.word8_vars.is_empty() {
                                let var_refs: Vec<&str> = vars.iter().map(|v| v.as_str()).collect();
                                saved_prim.push(self.shadow_prim_facts(&var_refs));
                            }
                            if let Some(flags) = self.strict_cons.get(con.as_str()) {
                                for (v, &is_strict) in vars.iter().zip(flags) {
                                    if is_strict && self.evaluated.insert(v.clone()) {
                                        added_eval.push(v.clone());
                                    }
                                }
                            }
                            let kv = (con.clone(), vars.iter().map(|v| Core::Var(v.clone())).collect::<Vec<_>>());
                            let prev_b = self.local_known.insert(b2.clone(), kv.clone());
                            saved_known.push((b2.clone(), prev_b));
                            if let Some(sv) = scrut_var.filter(|sv| sv != b2) {
                                let prev_s = self.local_known.insert(sv.clone(), kv);
                                saved_known.push((sv, prev_s));
                            }
                            target = b;
                        }
                        Alt::Lit(_, b) | Alt::Default(b) => {
                            target = b;
                        }
                    }
                }
                _ => break,
            }
        }
        let leaf = take(target);
        *target = Core::Case(Box::new(leaf), binder, alts);
        self.expr(target);
        for (sc, sw) in saved_prim.into_iter().rev() {
            self.restore_prim_facts(sc, sw);
        }
        for (k, prev) in saved_known.into_iter().rev() {
            match prev {
                Some(p) => { self.local_known.insert(k, p); }
                None => { self.local_known.remove(&k); }
            }
        }
        for v in added_eval {
            self.evaluated.remove(&v);
        }
    }

    /// `case v as b of _ -> e` with `v` a value (a lambda, a constructor, a global function, or a
    /// function applied to fewer arguments than it takes): `let b = v in e`.
    fn case_of_value(&mut self, c: &mut Core) -> bool {
        let Core::Case(s, _, alts) = c else { return false };
        if !matches!(&alts[..], [Alt::Default(_)]) || !self.is_value(s) {
            return false;
        }
        let Core::Case(s, b, mut alts) = take(c) else { unreachable!() };
        let Some(Alt::Default(body)) = alts.pop() else { unreachable!() };
        *c = Core::Let(vec![(b, *s)], Box::new(body));
        true
    }

    fn arity(&self, v: &str) -> usize {
        self.local_arities.get(v).copied().unwrap_or_else(|| self.env.arity(v))
    }

    fn is_value(&self, e: &Core) -> bool {
        match e {
            Core::Lam(..) | Core::Con(..) => true,
            // `oneShot (\x -> e)` is the lambda (the marker only says it runs once).
            Core::App(..) if one_shot_lambda(e).is_some() => true,
            Core::Var(v) => self.arity(v) > 0,
            Core::App(..) => {
                let mut n = 0;
                let mut h = e;
                while let Core::App(f, a) = h {
                    if !is_atom(a) {
                        return false;
                    }
                    n += 1;
                    h = f;
                }
                matches!(h, Core::Var(v) if self.arity(v) > n)
            }
            _ => false,
        }
    }

    /// `let bs in oneShot (\x -> e)` as `oneShot (\x -> let bs in e)` when every binding is cheap
    /// (a value, an atom, or ok for speculation), OR when inside an enclosing lambda (`lam_depth > 0`)
    /// and a single non-recursive action binding `let m = f a ... in oneShot (\x -> ... m x ...)` is
    /// applied solely to the one-shot state token `x` (monad-transformer binds like `StateT`/`ExceptT`
    /// over `IO`/`ST`). Shared 0-arity IO CAFs and `unsafePerformIO`/`trace` initializers stay outside.
    fn into_one_shot(&mut self, c: &mut Core) -> bool {
        let Core::Let(bs, body) = c else { return false };
        let Some(Core::Lam(x, inner)) = one_shot_lambda(body) else {
            return false;
        };
        let all_cheap = bs
            .iter()
            .all(|(_, r)| self.is_value(r) || matches!(r, Core::Var(_) | Core::Lit(_)) || self.ok_for_spec(r));
        let linear_io = !all_cheap
            && !self.lam_params.is_empty()
            && matches!(
                &bs[..],
                [(name, rhs)]
                    if name != x
                        && !mentions(rhs, name)
                        && !mentions(rhs, x)
                        && is_linear_io_action_rhs(rhs, &self.lam_params)
                        && single_applied_to(inner, name, x)
            );
        if !all_cheap && !linear_io {
            return false;
        }
        if bs.iter().any(|(name, rhs)| name == x || mentions(rhs, x)) {
            return false;
        }
        let Core::Let(bs, body) = take(c) else { unreachable!() };
        let Core::App(marker, lam) = *body else { unreachable!() };
        let Core::Lam(x, inner) = *lam else { unreachable!() };
        // Still marked: an enclosing let moves in too.
        *c = Core::App(marker, Box::new(Core::Lam(x, Box::new(Core::Let(bs, inner)))));
        true
    }

    /// `(case s of alts) a` as the case applying each alternative to `a` (let-bound first when it
    /// is not an atom, so that it is not copied).
    fn app_of_case(&mut self, c: &mut Core) -> bool {
        let Core::App(f, _) = c else { return false };
        // `(seq a f) x` is `seq a (f x)`: both evaluate `a`, then `f`, then apply it.
        if matches!(&**f, Core::Prim(p, args) if p == "seq" && args.len() == 2) {
            let Core::App(f, a) = take(c) else { unreachable!() };
            let Core::Prim(p, mut args) = *f else { unreachable!() };
            let g = args.pop().expect("two arguments");
            args.push(Core::App(Box::new(g), a));
            *c = Core::Prim(p, args);
            return true;
        }
        if !matches!(**f, Core::Case(..)) {
            return self.strict_arg_case_float(c);
        }
        let Core::App(f, a) = take(c) else { unreachable!() };
        let Core::Case(s, b, mut alts) = *f else { unreachable!() };
        let (arg, bind) = if is_atom(&a) {
            (*a, None)
        } else {
            *self.fresh += 1;
            let v = format!("a~{}", self.fresh);
            (Core::Var(v.clone()), Some((v, *a)))
        };
        for alt in alts.iter_mut() {
            let body = match alt {
                Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => b,
            };
            *body = Core::App(Box::new(take(body)), Box::new(arg.clone()));
        }
        let case = Core::Case(s, b, alts);
        *c = match bind {
            Some((v, e)) => Core::Let(vec![(v, e)], Box::new(case)),
            None => case,
        };
        true
    }

    /// Floats a single-default `case s as b of _ -> e` out of a known unconditionally-strict
    /// argument of a saturated list/fusion function (e.g. `foldr k z (case n of _ -> build g)` ->
    /// `case n of _ -> foldr k z (build g)`), allowing `fold/build` and related rules to fire.
    fn strict_arg_case_float(&mut self, c: &mut Core) -> bool {
        let mut nargs = 0usize;
        let mut h = &*c;
        while let Core::App(f, _) = h {
            nargs += 1;
            h = f;
        }
        let Core::Var(g) = h else { return false };
        let mut target = g.as_str();
        for _ in 0..8 {
            match self.env.alias(target) {
                Some(next) => target = next,
                None => break,
            }
        }
        let strict_pos = match (target, nargs) {
            ("GHC.Internal.Base.foldr", 3) => 2,
            ("GHC.Internal.List.foldr2", 4) => 2,
            ("GHC.Internal.Base.map", 2) => 1,
            ("GHC.Internal.List.filter", 2) => 1,
            ("GHC.Internal.List.concat", 1) => 0,
            ("GHC.Internal.List.length", 1) => 0,
            ("GHC.Internal.List.foldl", 3) | ("GHC.Internal.List.foldl'", 3) => 2,
            ("GHC.Internal.Base.++", 2) => 0,
            ("GHC.Internal.List.take", 2)
            | ("GHC.Internal.List.drop", 2)
            | ("GHC.Internal.List.replicate", 2) => 0,
            _ => return false,
        };
        // Locate argument `strict_pos` (0-indexed from left; `steps = nargs - 1 - strict_pos`
        // `App` nodes down from the outer application).
        let steps = nargs - 1 - strict_pos;
        let mut cur = &*c;
        for _ in 0..steps {
            let Core::App(f, _) = cur else { return false };
            cur = f;
        }
        let Core::App(_, arg) = cur else { return false };
        match arg.as_ref() {
            Core::Case(_, b, alts) if matches!(&alts[..], [Alt::Default(_)]) => {
                let binder = b.clone();
                // Ensure `binder` is not mentioned in any sibling argument or head of the call.
                let mut check = &*c;
                for i in 0..nargs {
                    let Core::App(f, a) = check else { return false };
                    if i != steps && mentions(a, &binder) {
                        return false;
                    }
                    check = f;
                }
                // Extract the `Case` from position `strict_pos` and wrap the whole call in it.
                let mut cur_mut = &mut *c;
                for _ in 0..steps {
                    let Core::App(f, _) = cur_mut else { unreachable!() };
                    cur_mut = f;
                }
                let Core::App(_, arg_mut) = cur_mut else { unreachable!() };
                let Core::Case(s, b, mut alts) = take(arg_mut) else { unreachable!() };
                let Some(Alt::Default(inner)) = alts.pop() else { unreachable!() };
                *arg_mut = Box::new(inner);
                let call = take(c);
                *c = Core::Case(s, b, vec![Alt::Default(call)]);
                true
            }
            Core::Let(bs, _) => {
                // Ensure no let-bound name captures a free variable in a sibling argument or head.
                let names: Vec<&str> = bs.iter().map(|(n, _)| n.as_str()).collect();
                if names.contains(&g.as_str()) {
                    return false;
                }
                let mut check = &*c;
                for i in 0..nargs {
                    let Core::App(f, a) = check else { return false };
                    if i != steps && names.iter().any(|n| mentions(a, n)) {
                        return false;
                    }
                    check = f;
                }
                let mut cur_mut = &mut *c;
                for _ in 0..steps {
                    let Core::App(f, _) = cur_mut else { unreachable!() };
                    cur_mut = f;
                }
                let Core::App(_, arg_mut) = cur_mut else { unreachable!() };
                let Core::Let(bs, inner) = take(arg_mut) else { unreachable!() };
                *arg_mut = inner;
                let call = take(c);
                *c = Core::Let(bs, Box::new(call));
                true
            }
            _ => false,
        }
    }

    /// Rewrites a call that matches an active rule's left side by the rule's right side (a fresh
    /// copy, its variables bound to what they matched, further arguments applied after).
    fn rewrite(&mut self, c: &mut Core) -> bool {
        if self.rule_budget == 0 {
            return false;
        }
        let mut nargs = 0usize;
        let mut head = &*c;
        while let Core::App(f, _) = head {
            nargs += 1;
            head = f;
        }
        let Core::Var(g) = head else { return false };
        // An alias of `foldr` (`foldr = List.foldr` in the list instance of Foldable, which
        // `mapM_` and `forM_` use) is `foldr`, for "fold/build". (Not every alias: `length`
        // fused that way makes a loop that needs call-arity analysis to take its accumulator.)
        let mut g = g.as_str();
        let mut target = g;
        for _ in 0..8 {
            match self.env.alias(target) {
                Some(next) => target = next,
                None => break,
            }
        }
        if matches!(
            target,
            "GHC.Internal.Base.foldr"
                | "GHC.Internal.List.length"
                | "GHC.Internal.List.foldl'"
                | "GHC.Internal.List.foldl"
                | "GHC.Internal.List.null"
                | "GHC.Internal.List.elem"
        ) && !self.rules.by_head.contains_key(g)
        {
            g = target;
        }
        let is_foldr = target == "GHC.Internal.Base.foldr" && nargs >= 3;
        let is_append = target == "GHC.Internal.Base.++" && nargs >= 2;
        let candidates = self.rules.by_head.get(g);
        let has_active_rule = candidates
            .is_some_and(|cs| cs.iter().any(|r| r.active(self.phase) && nargs >= r.args.len()));
        if !is_foldr && !is_append && !has_active_rule {
            return false;
        }
        let args = {
            let mut args = Vec::with_capacity(nargs);
            let mut h = &*c;
            while let Core::App(f, a) = h {
                args.push(&**a);
                h = f;
            }
            args.reverse();
            args
        };
        // "foldr/literal" (arguments are already simplified, so a single-use list binding has
        // been substituted): `foldr k z [x1, .., xn]` over a short explicit list is
        // `k x1 (.. (k xn z))` (GHC gets this by desugaring explicit lists with `build`): no
        // list cells, no loop, and `concatMap f [a, b, c]` becomes `f a ++ (f b ++ f c)`.
        if is_foldr {
            if let Some(elems) = literal_list(args[2], FOLDR_LITERAL_MAX) {
                *self.fresh += 1;
                let k = if is_atom(args[0]) {
                    args[0].clone()
                } else {
                    Core::Var(format!("fl~{}", self.fresh))
                };
                let mut out = args[1].clone();
                for x in elems.into_iter().rev() {
                    out = Core::App(Box::new(Core::App(Box::new(k.clone()), Box::new(x.clone()))), Box::new(out));
                }
                for a in args.iter().skip(3) {
                    out = Core::App(Box::new(out), Box::new((*a).clone()));
                }
                if let Core::Var(name) = &k {
                    if !is_atom(args[0]) {
                        out = Core::Let(vec![(name.clone(), args[0].clone())], Box::new(out));
                    }
                }
                if std::env::var_os("HSC_DEBUG_RULES").is_some() {
                    eprintln!("rule foldr/literal fired in {}", self.this);
                }
                *c = out;
                self.rule_budget -= 1;
                return true;
            }
        }
        // `xs ++ []` == `xs` and `[] ++ ys` == `ys` (coinductively exact on all finite, infinite,
        // and partial lists, avoiding redundant list-copying thunks such as the tail of `concatMap`).
        if is_append {
            let is_nil = |e: &Core| match e {
                Core::Con(k, fs) if k == "Builtin.[]" && fs.is_empty() => true,
                Core::Lit(Lit::Str(s)) if s.is_empty() => true,
                Core::Var(v) => {
                    matches!(
                        self.env
                            .known(v.as_str())
                            .or_else(|| self.local_known.get(v.as_str()).map(|(k, fs)| (k.as_str(), fs.as_slice()))),
                        Some((k, fs)) if k == "Builtin.[]" && fs.is_empty()
                    ) || matches!(self.env.literal(v.as_str()), Some(Lit::Str(s)) if s.is_empty())
                }
                _ => false,
            };
            let replacement = if is_nil(args[1]) {
                Some(args[0].clone())
            } else if is_nil(args[0]) {
                Some(args[1].clone())
            } else {
                None
            };
            if let Some(mut out) = replacement {
                for a in args.iter().skip(2) {
                    out = Core::App(Box::new(out), Box::new((*a).clone()));
                }
                *c = out;
                self.rule_budget -= 1;
                return true;
            }
        }
        let Some(candidates) = candidates else { return false };
        for rule in candidates {
            if !rule.active(self.phase) || args.len() < rule.args.len() {
                continue;
            }
            let vars: HashSet<&str> = rule.vars.iter().map(String::as_str).collect();
            // The matches are borrowed: a rule that fails after matching a large argument (each
            // `>>=` of a derived Read's chain of fields) copied it, quadratic in the chain.
            let mut sub: HashMap<String, &Core> = HashMap::default();
            let mut bound = Vec::new();
            if !rule.args.iter().zip(&args).all(|(p, e)| match_core(p, e, &vars, &mut sub, &mut bound)) {
                continue;
            }
            if rule.vars.iter().any(|v| !sub.contains_key(v)) {
                continue;
            }
            // A fresh copy of the right side, its variables bound to their matches: atoms in
            // place, anything else shared through a let (a variable may occur more than once).
            *self.fresh += 1;
            let tag = format!("~r{}", self.fresh);
            let mut rhs = rule.rhs.clone();
            freshen(&mut rhs, &tag, &mut HashMap::default());
            let mut lets = Vec::new();
            for v in &rule.vars {
                let e = sub.remove(v).expect("matched").clone();
                // An atom, or an expression the right side uses once (its lambdas are those of
                // `build`'s argument, called once): in place, so later rules see it.
                if is_atom(&e) || (occurrences_of(&rhs, v) == 1 && one_shot_use(&rhs, v, false)) {
                    subst(&mut rhs, v, &e);
                } else {
                    let name = format!("{v}{tag}");
                    subst(&mut rhs, v, &Core::Var(name.clone()));
                    lets.push((name, e));
                }
            }
            let mut out = rhs;
            for a in args.iter().skip(rule.args.len()) {
                out = Core::App(Box::new(out), Box::new((*a).clone()));
            }
            for (name, e) in lets.into_iter().rev() {
                out = Core::Let(vec![(name, e)], Box::new(out));
            }
            if std::env::var_os("HSC_DEBUG_RULES").is_some() {
                eprintln!("rule {} fired in {}", rule.name, self.this);
            }
            *c = out;
            self.rule_budget -= 1;
            return true;
        }
        false
    }

    /// Whether an argument expression is a known function, lambda, PAP, or case returning one
    /// (so inlining a higher-order local function called with it avoids indirect calls/PAPs).
    fn is_interesting_fn_arg(&self, e: &Core) -> bool {
        match e {
            Core::Lam(..) => true,
            Core::Var(v) => self.arity(v) > 0 || self.local_templates.contains_key(v.as_str()),
            Core::App(..) => {
                let mut n = 0;
                let mut h = e;
                while let Core::App(f, _) = h {
                    n += 1;
                    h = f;
                }
                matches!(h, Core::Var(v) if self.arity(v) > n)
            }
            Core::Let(_, b) => self.is_interesting_fn_arg(b),
            Core::Case(_, _, alts) => alts.iter().any(|a| {
                let (Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b)) = a;
                !is_bottom_expr(b) && self.is_interesting_fn_arg(b)
            }),
            _ => false,
        }
    }

    /// Replaces the head of a saturated call of a small global or local function by a fresh copy of it.
    fn inline_call(&mut self, c: &mut Core) {
        if self.budget == 0 {
            return;
        }
        let mut n = 0usize;
        let mut head_ref: &Core = c;
        while let Core::App(f, _) = head_ref {
            n += 1;
            head_ref = f;
        }
        let Core::Var(name) = head_ref else { return };
        fn collect_args(expr: &Core, cap: usize) -> Vec<&Core> {
            let mut args = Vec::with_capacity(cap);
            let mut h = expr;
            while let Core::App(f, a) = h {
                args.push(&**a);
                h = f;
            }
            args.reverse();
            args
        }
        if let Some((arity, body, trigger)) = self.local_templates.get(name.as_str()) {
            if n < *arity {
                return;
            }
            let fire = match trigger {
                LocalTrigger::Always => true,
                LocalTrigger::ListUnroll(i) => {
                    let args = collect_args(c, n);
                    args.get(*i).is_some_and(|a| literal_list(a, FOLDR_LITERAL_MAX).is_some())
                }
                LocalTrigger::Conditional {
                    ho_params,
                    scrut_free,
                    scrut_param,
                } => {
                    let free_hit = scrut_free
                        .as_deref()
                        .is_some_and(|v| self.local_known.contains_key(v) || self.env.known(v).is_some());
                    if free_hit {
                        true
                    } else if ho_params.is_empty() && scrut_param.is_none() {
                        false
                    } else {
                        let args = collect_args(c, n);
                        ho_params
                            .iter()
                            .any(|&i| args.get(i).is_some_and(|a| self.is_interesting_fn_arg(a)))
                            || scrut_param.is_some_and(|i| {
                                args.get(i).is_some_and(|a| match a {
                                    Core::Con(..) => true,
                                    Core::Var(v) => {
                                        self.local_known.contains_key(v.as_str())
                                            || self.env.known(v.as_str()).is_some()
                                    }
                                    _ => false,
                                })
                            })
                    }
                }
            };
            if !fire {
                return;
            }
            let mut copy = body.clone();
            *self.fresh += 1;
            let mut map = HashMap::default();
            freshen(&mut copy, &format!("~{}", self.fresh), &mut map);
            let mut head = &mut *c;
            while let Core::App(f, _) = head {
                head = f;
            }
            *head = copy;
            self.budget -= 1;
            self.changed = true;
            return;
        }
        if n == 0 {
            return;
        }
        let mut target = name.as_str();
        for _ in 0..8 {
            match self.env.alias(target) {
                Some(next) if self.env.has_template(next, self.fresh) || self.env.alias(next).is_some() => {
                    target = next;
                }
                _ => break,
            }
        }
        if target == self.this {
            return;
        }
        self.env.ensure_template(target, self.fresh);
        fn trigger_fires(s: &Simp<'_>, trig: &Trigger, args: &[&Core], n: usize, arity: usize) -> bool {
            match trig {
                // A constructor of atoms only: one with other fields is let-bound, and a case of it
                // no longer reduces where the parameter is used twice (`local_known` holds atoms).
                Trigger::KnownCon(i) => match args.get(*i) {
                    Some(Core::Con(_, fields)) => fields.iter().all(is_atom),
                    Some(Core::Var(v)) => s.local_known.contains_key(v.as_str()) || s.env.known(v.as_str()).is_some(),
                    _ => false,
                },
                Trigger::KnownConOr(i, other) => {
                    trigger_fires(s, &Trigger::KnownCon(*i), args, n, arity)
                        || trigger_fires(s, other, args, n, arity)
                }
                Trigger::FunArg(ps, min) => {
                    ps.iter()
                        .filter(|&&i| args.get(i).is_some_and(|a| s.is_interesting_fn_arg(a)))
                        .count()
                        >= *min
                }
                Trigger::LamArg(i) => args
                    .get(*i)
                    .is_some_and(|a| matches!(a, Core::Lam(..)) || one_shot_lambda(a).is_some()),
                Trigger::Saturated => n >= arity,
            }
        }
        let Some(mut copy) = self
            .env
            .with_cached_template(target, |arity, body, scrut| {
                // An active INLINE pragma uses the source arity plus evidence. Earlier phases may have
                // exposed more lambdas, as in parserBind, but a call must still supply the original args.
                let undersaturated = match self.rules.inlines.get(target) {
                    Some(&(true, act, original)) if act.active(self.phase) => n < original,
                    // Ordinary calls may be one short (eta expansion can add a parameter), or shorter
                    // still for a tiny body whose remaining lambda costs no more than the call.
                    _ => arity > n + 1 && size(body, TINY_PARTIAL + 1) > TINY_PARTIAL,
                };
                if undersaturated {
                    return None;
                }
                let fire = match scrut.as_ref() {
                    None => true,
                    Some(Trigger::Saturated) => n >= arity,
                    Some(t) => {
                        let args = collect_args(c, n);
                        trigger_fires(self, t, &args, n, arity)
                    }
                };
                fire.then(|| body.clone())
            })
            .flatten()
        else {
            return;
        };
        *self.fresh += 1;
        let mut map = HashMap::default();
        freshen(&mut copy, &format!("~{}", self.fresh), &mut map);
        let mut head = &mut *c;
        while let Core::App(f, _) = head {
            head = f;
        }
        *head = copy;
        self.budget -= 1;
        self.changed = true;
    }

    /// Beta reduction at the top of `c`: `(\x -> b) a`, and lets floated out of the function.
    fn reduce(&mut self, c: &mut Core) {
        // `coerce e` is `e` (Core is untyped).
        if matches!(c, Core::App(f, _) if matches!(&**f, Core::Var(v) if v == "GHC.Prim.coerce")) {
            let Core::App(_, a) = take(c) else { unreachable!() };
            *c = *a;
            self.changed = true;
            self.reduce(c);
            return;
        }
        let Core::App(f, _) = c else { return };
        // An applied `oneShot (\z -> e)`: the marker says nothing more, and the lambda reduces.
        if one_shot_lambda(f).is_some() {
            let Core::App(_, lam) = take(f) else { unreachable!() };
            **f = *lam;
            self.changed = true;
        }
        // The function of an application may itself be a redex, made by inlining.
        self.reduce(f);
        match &**f {
            Core::Lam(..) => {
                let Core::App(f, a) = take(c) else { unreachable!() };
                let Core::Lam(x, mut b) = *f else { unreachable!() };
                match *a {
                    a @ (Core::Var(_) | Core::Lit(Lit::Int(_) | Lit::Char(_) | Lit::Double(_))) => {
                        subst(&mut b, &x, &a);
                        *c = *b;
                    }
                    a @ Core::Con(_, _) if matches!(&a, Core::Con(_, args) if args.is_empty()) => {
                        subst(&mut b, &x, &a);
                        *c = *b;
                    }
                    a => *c = Core::Let(vec![(x, a)], b),
                }
                self.changed = true;
                // `(let x = a in \y -> b) a2`, or a body that is itself an application to reduce.
                if let Core::Let(_, body) = c {
                    self.reduce(body);
                } else {
                    self.reduce(c);
                }
            }
            Core::Let(..) => {
                // `(let bs in e) a` as `let bs in e a`: the binders are unique, so `a` is not captured.
                let Core::App(f, a) = take(c) else { unreachable!() };
                let Core::Let(bs, e) = *f else { unreachable!() };
                let mut app = Core::App(e, a);
                self.reduce(&mut app);
                *c = Core::Let(bs, Box::new(app));
                self.changed = true;
            }
            f if is_bottom_expr(f) => {
                // Applying a diverging expression (`Fail`, `raise#`, saturated error call) to an
                // argument diverges immediately when forced.
                let Core::App(f, _) = take(c) else { unreachable!() };
                *c = *f;
                self.changed = true;
            }
            _ => {}
        }
    }

    /// The alternative a case selects when its scrutinee is known, with the binders bound.
    fn select(&mut self, c: &mut Core) -> Option<Core> {
        let Core::Case(s, binder, alts) = c else { return None };
        match &**s {
            Core::Fail(_) => Some(take(s)),
            Core::Var(v) if self.local_known.contains_key(v.as_str()) || self.env.known(v.as_str()).is_some() => {
                let (con, fields) = match self.local_known.get(v.as_str()) {
                    Some(k) => k.clone(),
                    None => {
                        let (k, fs) = self.env.known(v.as_str()).unwrap();
                        (k.to_string(), fs.to_vec())
                    }
                };
                let i = alts
                    .iter()
                    .position(|a| matches!(a, Alt::Con(k, vars, _) if k == &con && vars.len() == fields.len()))
                    .or_else(|| alts.iter().position(|a| matches!(a, Alt::Default(_))))?;
                if let Alt::Con(_, vars, body) = &alts[i] {
                    let limit = tuning().inline_pragma_size;
                    for (x, f) in vars.iter().zip(&fields) {
                        if !is_atom(f) && mentions(body, x) {
                            if !is_safe_dict_field(f) || size(f, limit + 1) > limit {
                                return None;
                            }
                        }
                    }
                }
                let v = Core::Var(v.clone());
                let (vars, mut body) = match alts.swap_remove(i) {
                    Alt::Con(_, vars, body) => (vars, body),
                    other => (Vec::new(), alt_body(other)),
                };
                let mut let_binds = Vec::new();
                for (x, f) in vars.iter().zip(&fields) {
                    if is_atom(f) {
                        subst(&mut body, x, f);
                    } else if mentions(&body, x) {
                        *self.fresh += 1;
                        let mut copy = f.clone();
                        freshen(&mut copy, &format!("~d{}", self.fresh), &mut HashMap::default());
                        if occurrences_of(&body, x) == 1 {
                            subst(&mut body, x, &copy);
                        } else {
                            let_binds.push((x.clone(), copy));
                        }
                    }
                }
                subst(&mut body, binder, &v);
                Some(if let_binds.is_empty() { body } else { Core::Let(let_binds, Box::new(body)) })
            }
            Core::Con(con, args) => {
                let i = alts
                    .iter()
                    .position(|a| matches!(a, Alt::Con(k, vars, _) if k == con && vars.len() == args.len()))
                    .or_else(|| alts.iter().position(|a| matches!(a, Alt::Default(_))))?;
                let con = con.clone();
                let Core::Con(_, args) = take(s) else { unreachable!() };
                let (vars, body) = match alts.swap_remove(i) {
                    Alt::Con(_, vars, body) => (vars, body),
                    other => {
                        // A default: the fields get fresh names, for the binder's constructor.
                        *self.fresh += 1;
                        let vars = (0..args.len()).map(|k| format!("{binder}~f{}_{k}", self.fresh)).collect();
                        (vars, alt_body(other))
                    }
                };
                let mut binds: Vec<(String, Core)> = vars.iter().cloned().zip(args).collect();
                if mentions(&body, binder) {
                    binds.push((binder.clone(), Core::Con(con, vars.into_iter().map(Core::Var).collect())));
                }
                Some(if binds.is_empty() { body } else { Core::Let(binds, Box::new(body)) })
            }
            Core::Var(v) if self.known_enum_tags.contains_key(v.as_str()) => {
                let tag = self.known_enum_tags[v.as_str()];
                let mut has_con = false;
                let mut all_bool = true;
                let mut all_ord = true;
                for a in alts.iter() {
                    match a {
                        Alt::Con(k, vars, _) => {
                            if !vars.is_empty() {
                                return None;
                            }
                            has_con = true;
                            if k != TRUE && k != FALSE {
                                all_bool = false;
                            }
                            if !matches!(k.as_str(), "GHC.Types.LT" | "GHC.Types.EQ" | "GHC.Types.GT") {
                                all_ord = false;
                            }
                        }
                        Alt::Default(_) => {}
                        Alt::Lit(..) => return None,
                    }
                }
                if !has_con {
                    return None;
                }
                let con = if all_bool && (0..=1).contains(&tag) {
                    if tag == 0 { FALSE } else { TRUE }
                } else if all_ord && (0..=2).contains(&tag) {
                    match tag {
                        0 => "GHC.Types.LT",
                        1 => "GHC.Types.EQ",
                        _ => "GHC.Types.GT",
                    }
                } else {
                    return None;
                };
                let i = alts
                    .iter()
                    .position(|a| matches!(a, Alt::Con(k, vars, _) if k == con && vars.is_empty()))
                    .or_else(|| alts.iter().position(|a| matches!(a, Alt::Default(_))))?;
                let mut body = alt_body(alts.swap_remove(i));
                subst(&mut body, binder, &Core::Con(con.to_string(), Vec::new()));
                Some(body)
            }
            Core::Var(v) if self.env.literal(v.as_str()).is_some() => {
                let l = self.env.literal(v.as_str()).unwrap().clone();
                **s = Core::Lit(l);
                self.select(c)
            }
            Core::Lit(l @ (Lit::Int(_) | Lit::Char(_))) => {
                let i = alts
                    .iter()
                    .position(|a| matches!(a, Alt::Lit(k, _) if k == l))
                    .or_else(|| alts.iter().position(|a| matches!(a, Alt::Default(_))))?;
                let l = Core::Lit(l.clone());
                let mut body = alt_body(alts.swap_remove(i));
                subst(&mut body, binder, &l);
                Some(body)
            }
            _ => None,
        }
    }

    /// Flattens a nested `case` in the default branch when it scrutinises the same value as the
    /// enclosing `case` (`case s as b1 of { Con1 -> e1; _ -> case b1 as b2 of { Con2 -> e2; ... } }`
    /// or `case e as a of { _ -> case a as b of alts }`). This collapses multi-constructor pattern
    /// matches into a single `case` (one tag load in native codegen) and exposes `tagToEnum#` cases.
    fn merge_same_scrutinee_case(&mut self, c: &mut Core) -> bool {
        let Core::Case(s, b1, alts) = c else { return false };
        // Preserve 1-alt default shells around raw primitives and calls (`case rawPrim as r of _ -> case r of ...`),
        // which STG lowering relies on to keep `r` unboxed. Only merge 1-alt shells for `tagToEnum#`.
        if alts.len() == 1 && !matches!(&**s, Core::Prim(p, _) if p == "tagToEnum#") {
            return false;
        }
        let can_merge = |s: &Core, b1: &str, alts: &[Alt], renames: &HashMap<String, String>, outer_has_con: bool, outer_has_lit: bool| -> bool {
            let Some(Alt::Default(Core::Case(s2, _, inner_alts))) = alts.last() else {
                return false;
            };
            let Core::Var(v) = &**s2 else { return false };
            let same = v == b1
                || matches!(s, Core::Var(sv) if sv == v)
                || renames.contains_key(v.as_str());
            if !same {
                return false;
            }
            let inner_has_con = inner_alts.iter().any(|a| matches!(a, Alt::Con(..)));
            let inner_has_lit = inner_alts.iter().any(|a| matches!(a, Alt::Lit(..)));
            !((outer_has_con && inner_has_lit) || (outer_has_lit && inner_has_con))
        };
        let outer_prefix = &alts[..alts.len().saturating_sub(1)];
        let mut outer_has_con = outer_prefix.iter().any(|a| matches!(a, Alt::Con(..)));
        let mut outer_has_lit = outer_prefix.iter().any(|a| matches!(a, Alt::Lit(..)));
        let mut renames: HashMap<String, String> = HashMap::default();
        if !can_merge(s, b1, alts, &renames, outer_has_con, outer_has_lit) {
            return false;
        }
        let mut seen_cons: HashSet<String> = HashSet::default();
        let mut seen_ints: HashSet<i64> = HashSet::default();
        let mut seen_chars: HashSet<char> = HashSet::default();
        let mut seen_other_lits: Vec<Lit> = Vec::new();
        for a in &alts[..alts.len().saturating_sub(1)] {
            match a {
                Alt::Con(k, _, _) => {
                    seen_cons.insert(k.clone());
                }
                Alt::Lit(Lit::Int(n), _) => {
                    seen_ints.insert(*n);
                }
                Alt::Lit(Lit::Char(ch), _) => {
                    seen_chars.insert(*ch);
                }
                Alt::Lit(l, _) => seen_other_lits.push(l.clone()),
                Alt::Default(_) => {}
            }
        }
        let mut shadowed: HashMap<String, usize> = HashMap::default();
        while can_merge(s, b1, alts, &renames, outer_has_con, outer_has_lit) {
            let Some(Alt::Default(Core::Case(_, b2, inner_alts))) = alts.pop() else {
                unreachable!()
            };
            if b2 != *b1 {
                renames.insert(b2, b1.clone());
            }
            for a in inner_alts {
                match a {
                    Alt::Con(k, vs, mut body) => {
                        outer_has_con = true;
                        if seen_cons.insert(k.clone()) {
                            if !renames.is_empty() {
                                let mut added = Vec::new();
                                for v in &vs {
                                    if renames.contains_key(v.as_str()) {
                                        *shadowed.entry(v.clone()).or_insert(0) += 1;
                                        added.push(v.clone());
                                    }
                                }
                                rename_free_many(&mut body, &renames, &mut shadowed);
                                for v in added {
                                    let e = shadowed.get_mut(v.as_str()).unwrap();
                                    *e -= 1;
                                    if *e == 0 {
                                        shadowed.remove(v.as_str());
                                    }
                                }
                            }
                            alts.push(Alt::Con(k, vs, body));
                        }
                    }
                    Alt::Lit(l, mut body) => {
                        outer_has_lit = true;
                        let is_new = match &l {
                            Lit::Int(n) => seen_ints.insert(*n),
                            Lit::Char(ch) => seen_chars.insert(*ch),
                            other => {
                                if seen_other_lits.contains(other) {
                                    false
                                } else {
                                    seen_other_lits.push(other.clone());
                                    true
                                }
                            }
                        };
                        if is_new {
                            if !renames.is_empty() {
                                rename_free_many(&mut body, &renames, &mut shadowed);
                            }
                            alts.push(Alt::Lit(l, body));
                        }
                    }
                    Alt::Default(body) => {
                        alts.push(Alt::Default(body));
                        break;
                    }
                }
            }
        }
        if !renames.is_empty() {
            if let Some(Alt::Default(body)) = alts.last_mut() {
                rename_free_many(body, &renames, &mut shadowed);
            }
        }
        true
    }

    /// `case tagToEnum# e as b of` with Bool alternatives, as a case on the `Int#` `e`; the binder
    /// becomes the constructor each alternative selects.
    fn tag_to_enum(&mut self, c: &mut Core) {
        let Core::Case(s, binder, alts) = c else { return };
        let Core::Prim(p, args) = &**s else { return };
        if p != "tagToEnum#" || args.len() != 1 {
            return;
        }
        let bool_alt = |a: &Alt| match a {
            Alt::Con(k, vars, _) => vars.is_empty() && (k == TRUE || k == FALSE),
            Alt::Default(_) => true,
            Alt::Lit(..) => false,
        };
        if !alts.iter().all(bool_alt) || alts.is_empty() {
            return;
        }
        let explicit: Vec<&str> = alts
            .iter()
            .filter_map(|a| match a {
                Alt::Con(k, _, _) => Some(k.as_str()),
                _ => None,
            })
            .collect();
        let rest = match (explicit.contains(&TRUE), explicit.contains(&FALSE)) {
            (true, true) => None,
            (true, false) => Some(FALSE),
            (false, true) => Some(TRUE),
            (false, false) => return,
        };
        let mut new_alts = Vec::new();
        for a in std::mem::take(alts) {
            match a {
                Alt::Con(k, _, mut body) => {
                    subst(&mut body, binder, &Core::Con(k.clone(), Vec::new()));
                    new_alts.push(Alt::Lit(Lit::Int((k == TRUE) as i64), body));
                }
                Alt::Default(mut body) => {
                    if let Some(k) = rest {
                        subst(&mut body, binder, &Core::Con(k.to_string(), Vec::new()));
                        new_alts.push(Alt::Default(body));
                    }
                }
                Alt::Lit(..) => unreachable!(),
            }
        }
        // A True and a False alternative: the second becomes the default.
        if rest.is_none() {
            if let Some(Alt::Lit(_, body)) = new_alts.pop() {
                new_alts.push(Alt::Default(body));
            }
        }
        let Core::Prim(_, mut args) = take(s) else { unreachable!() };
        **s = args.pop().expect("one argument");
        *binder = format!("{binder}~t");
        *alts = new_alts;
        self.changed = true;
    }
}

/// Splits a multi-binding `Core::Let` group into nested `Core::Let`s in topological SCC order
/// (dependencies outer, dependents inner), enabling `strict_let` and `float_let_into_case` on
/// non-recursive bindings inside `let`/`where` blocks.
fn split_let_groups(c: &mut Core) -> bool {
    let Core::Let(binds, _) = c else { return false };
    let n = binds.len();
    if n <= 1 {
        return false;
    }
    let mut idx_of: HashMap<&str, usize> = crate::fx::map_with_capacity(n);
    for (i, (name, _)) in binds.iter().enumerate() {
        if idx_of.insert(name.as_str(), i).is_some() {
            return false;
        }
    }
    fn collect_deps(e: &Core, idx_of: &HashMap<&str, usize>, out: &mut Vec<usize>) {
        match e {
            Core::Var(v) => {
                if let Some(&j) = idx_of.get(v.as_str()) {
                    out.push(j);
                }
            }
            Core::Lit(_) | Core::Fail(_) => {}
            Core::App(f, a) => {
                collect_deps(f, idx_of, out);
                collect_deps(a, idx_of, out);
            }
            Core::Lam(_, b) => collect_deps(b, idx_of, out),
            Core::Let(bs, b) => {
                for (_, r) in bs {
                    collect_deps(r, idx_of, out);
                }
                collect_deps(b, idx_of, out);
            }
            Core::Case(s, _, alts) => {
                collect_deps(s, idx_of, out);
                for a in alts {
                    match a {
                        Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => collect_deps(b, idx_of, out),
                    }
                }
            }
            Core::Con(_, args) | Core::Prim(_, args) => {
                for a in args {
                    collect_deps(a, idx_of, out);
                }
            }
        }
    }
    let mut deps: Vec<Vec<usize>> = Vec::with_capacity(n);
    for (_, rhs) in binds.iter() {
        let mut d = Vec::new();
        collect_deps(rhs, &idx_of, &mut d);
        d.sort_unstable();
        d.dedup();
        deps.push(d);
    }
    // Tarjan's SCC: components are emitted in reverse topological order (dependencies first).
    struct Tarjan<'a> {
        deps: &'a [Vec<usize>],
        next: usize,
        index: Vec<usize>,
        low: Vec<usize>,
        on_stack: Vec<bool>,
        stack: Vec<usize>,
        sccs: Vec<Vec<usize>>,
    }
    impl Tarjan<'_> {
        fn visit(&mut self, v: usize) {
            self.next += 1;
            self.index[v] = self.next;
            self.low[v] = self.next;
            self.stack.push(v);
            self.on_stack[v] = true;
            for &w in &self.deps[v] {
                if self.index[w] == 0 {
                    self.visit(w);
                    self.low[v] = self.low[v].min(self.low[w]);
                } else if self.on_stack[w] {
                    self.low[v] = self.low[v].min(self.index[w]);
                }
            }
            if self.low[v] == self.index[v] {
                let mut comp = Vec::new();
                while let Some(w) = self.stack.pop() {
                    self.on_stack[w] = false;
                    comp.push(w);
                    if w == v {
                        break;
                    }
                }
                comp.sort_unstable();
                self.sccs.push(comp);
            }
        }
    }
    let mut t = Tarjan {
        deps: &deps,
        next: 0,
        index: vec![0; n],
        low: vec![0; n],
        on_stack: vec![false; n],
        stack: Vec::with_capacity(n),
        sccs: Vec::new(),
    };
    for v in 0..n {
        if t.index[v] == 0 {
            t.visit(v);
        }
    }
    if t.sccs.len() <= 1 {
        return false;
    }
    let Core::Let(binds, body) = take(c) else { unreachable!() };
    let mut slots: Vec<Option<(String, Core)>> = binds.into_iter().map(Some).collect();
    let mut cur = *body;
    for comp in t.sccs.into_iter().rev() {
        let group: Vec<(String, Core)> = comp
            .into_iter()
            .map(|i| slots[i].take().expect("binding in one SCC"))
            .collect();
        cur = Core::Let(group, Box::new(cur));
    }
    *c = cur;
    true
}

/// A let group with banged bindings, `let x = e; strict%x = x; .. in case strict%x of _ -> ..
/// body`, as its lazy bindings around a case for each banged one, in dependency order:
/// `let lazy in case e as x of _ -> .. body`. Every banged binding is evaluated before the body
/// either way. Left alone (false) when a lazy binding refers to a banged one, or the banged
/// ones depend on each other in a cycle.
fn bang_lets(c: &mut Core) -> bool {
    use crate::tc::expr::STRICT_BIND;
    let Core::Let(binds, body) = c else { return false };
    let names: HashSet<&str> = binds.iter().map(|(n, _)| n.as_str()).collect();
    // The chain of cases forcing the aliases.
    let mut forced = Vec::new();
    let mut cur = &**body;
    while let Core::Case(s, _, alts) = cur {
        let (Core::Var(v), [Alt::Default(next)]) = (&**s, &alts[..]) else { break };
        let Some(x) = v.strip_prefix(STRICT_BIND) else { break };
        if !names.contains(v.as_str()) || !binds.iter().any(|(n, r)| n == v && matches!(r, Core::Var(y) if y == x)) {
            break;
        }
        forced.push((v.clone(), x.to_string()));
        cur = next;
    }
    if forced.is_empty() {
        return false;
    }
    let strict: HashSet<&str> = forced.iter().map(|(_, x)| x.as_str()).collect();
    let aliases: HashSet<&str> = forced.iter().map(|(a, _)| a.as_str()).collect();
    if !strict.iter().all(|x| names.contains(x)) {
        return false;
    }
    // Every binding after those it mentions; aliases may not be mentioned at all.
    let members: Vec<&str> = binds.iter().map(|(n, _)| n.as_str()).filter(|n| !aliases.contains(n)).collect();
    let rhs: HashMap<&str, &Core> = binds.iter().map(|(n, r)| (n.as_str(), r)).collect();
    if members.iter().any(|n| aliases.iter().any(|a| mentions(rhs[n], a))) {
        return false;
    }
    let mut order: Vec<String> = Vec::new();
    let mut placed: HashSet<&str> = HashSet::default();
    while order.len() < members.len() {
        let next = members.iter().copied().find(|x| {
            !placed.contains(x) && members.iter().all(|y| placed.contains(y) || !mentions(rhs[x], y))
        });
        let Some(x) = next else { return false };
        placed.insert(x);
        order.push(x.to_string());
    }
    let Core::Let(binds, body) = take(c) else { unreachable!() };
    // The body under the chain of cases.
    let mut inner = *body;
    for _ in 0..forced.len() {
        let Core::Case(_, _, mut alts) = inner else { unreachable!() };
        inner = alt_body(alts.pop().expect("one alternative"));
    }
    let mut table: HashMap<String, Core> = binds.into_iter().collect();
    let mut e = inner;
    for x in order.into_iter().rev() {
        let r = table.remove(&x).expect("binding");
        e = if strict.contains(x.as_str()) {
            Core::Case(Box::new(r), x, vec![Alt::Default(e)])
        } else {
            Core::Let(vec![(x, r)], Box::new(e))
        };
    }
    *c = e;
    true
}

/// Specialises local functions on arguments that are the same global at every call (the
/// dictionaries of a local polymorphic function used at one type): `let f = \d x -> e in .. f
/// D a ..` becomes `let f = \x -> e[d := D] in .. f a ..`. Recursive calls may pass the
/// parameter itself. Every use of `f` must be a call with the parameter's argument.
/// The calls of a binding's local functions, found by one walk (its binders are unique), and the
/// parameters already replaced by globals: a use's argument named by one of those stands for the
/// global. Walking each `let`'s body for its own calls took time quadratic in the nesting
/// (cabal-install's Main, thousands of nested local functions).
#[derive(Clone, PartialEq)]
enum ConstArg {
    Var(String),
    Int(i64),
    Char(char),
    Double(u64),
    ClosedLam(Core),
}

fn is_closed_over_globals<G: GlobalLookup>(c: &Core, globals: &G) -> bool {
    fn go<'a, G: GlobalLookup>(c: &'a Core, globals: &G, bound: &mut Vec<&'a str>) -> bool {
        match c {
            Core::Var(v) => bound.contains(&v.as_str()) || globals.contains_global(v.as_str()),
            Core::Lit(_) | Core::Fail(_) => true,
            Core::App(f, a) => go(f, globals, bound) && go(a, globals, bound),
            Core::Lam(x, b) => {
                bound.push(x.as_str());
                let ok = go(b, globals, bound);
                bound.pop();
                ok
            }
            Core::Let(bs, body) => {
                let n = bound.len();
                for (x, _) in bs {
                    bound.push(x.as_str());
                }
                let ok = bs.iter().all(|(_, r)| go(r, globals, bound)) && go(body, globals, bound);
                bound.truncate(n);
                ok
            }
            Core::Case(s, b, alts) => {
                if !go(s, globals, bound) {
                    return false;
                }
                bound.push(b.as_str());
                let ok = alts.iter().all(|a| match a {
                    Alt::Con(_, vs, e) => {
                        let n = bound.len();
                        bound.extend(vs.iter().map(String::as_str));
                        let r = go(e, globals, bound);
                        bound.truncate(n);
                        r
                    }
                    Alt::Lit(_, e) | Alt::Default(e) => go(e, globals, bound),
                });
                bound.pop();
                ok
            }
            Core::Con(_, args) | Core::Prim(_, args) => args.iter().all(|a| go(a, globals, bound)),
        }
    }
    go(c, globals, &mut Vec::new())
}

impl ConstArg {
    fn from_core<G: GlobalLookup>(e: &Core, globals: &G) -> Option<Self> {
        match e {
            Core::Var(x) => Some(ConstArg::Var(x.clone())),
            Core::Lit(Lit::Int(n)) => Some(ConstArg::Int(*n)),
            Core::Lit(Lit::Char(c)) => Some(ConstArg::Char(*c)),
            Core::Lit(Lit::Double(d)) if !d.is_nan() => Some(ConstArg::Double(d.to_bits())),
            Core::Lam(..) if size(e, 17) <= 16 && is_closed_over_globals(e, globals) => {
                Some(ConstArg::ClosedLam(e.clone()))
            }
            _ => None,
        }
    }

    fn to_core(&self) -> Core {
        match self {
            ConstArg::Var(v) => Core::Var(v.clone()),
            ConstArg::Int(n) => Core::Lit(Lit::Int(*n)),
            ConstArg::Char(c) => Core::Lit(Lit::Char(*c)),
            ConstArg::Double(bits) => Core::Lit(Lit::Double(f64::from_bits(*bits))),
            ConstArg::ClosedLam(lam) => lam.clone(),
        }
    }
}

struct Uses {
    calls: HashMap<String, Vec<Option<Vec<Option<ConstArg>>>>>,
    replaced: HashMap<String, ConstArg>,
}

fn constant_args_in<G: GlobalLookup>(c: &mut Core, globals: &G) {
    let mut candidates = HashSet::default();
    let_functions(c, &mut candidates);
    if candidates.is_empty() {
        return;
    }
    let mut calls = HashMap::default();
    uses_of(c, &candidates, globals, &mut calls);
    let mut uses = Uses { calls, replaced: HashMap::default() };
    constant_args(c, globals, &mut uses);
}

/// The binders of single-binding `let`s whose right side is a function.
fn let_functions(c: &Core, out: &mut HashSet<String>) {
    match c {
        Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
        Core::App(f, a) => {
            let_functions(f, out);
            let_functions(a, out);
        }
        Core::Lam(_, b) => let_functions(b, out),
        Core::Let(binds, body) => {
            if let [(f, Core::Lam(..))] = binds.as_slice() {
                out.insert(f.clone());
            }
            binds.iter().for_each(|(_, r)| let_functions(r, out));
            let_functions(body, out);
        }
        Core::Case(s, _, alts) => {
            let_functions(s, out);
            for a in alts {
                match a {
                    Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => let_functions(b, out),
                }
            }
        }
        Core::Con(_, args) | Core::Prim(_, args) => args.iter().for_each(|a| let_functions(a, out)),
    }
}

/// Every use of the candidates in `e`: a call (its arguments' variable names or primitive
/// literals, None for others) where the candidate heads an application, else None.
fn uses_of<G: GlobalLookup>(
    e: &Core,
    candidates: &HashSet<String>,
    globals: &G,
    out: &mut HashMap<String, Vec<Option<Vec<Option<ConstArg>>>>>,
) {
    match e {
        Core::Var(v) => {
            if candidates.contains(v) {
                out.entry(v.clone()).or_default().push(None);
            }
        }
        Core::Lit(_) | Core::Fail(_) => {}
        Core::App(..) => {
            let mut args = Vec::new();
            let mut head = e;
            while let Core::App(g, a) = head {
                args.push(&**a);
                head = g;
            }
            args.reverse();
            match head {
                Core::Var(v) if candidates.contains(v) => {
                    let call = args.iter().map(|a| ConstArg::from_core(a, globals)).collect();
                    out.entry(v.clone()).or_default().push(Some(call));
                }
                other => uses_of(other, candidates, globals, out),
            }
            for a in args {
                uses_of(a, candidates, globals, out);
            }
        }
        Core::Lam(_, b) => uses_of(b, candidates, globals, out),
        Core::Let(binds, body) => {
            binds.iter().for_each(|(_, r)| uses_of(r, candidates, globals, out));
            uses_of(body, candidates, globals, out);
        }
        Core::Case(s, _, alts) => {
            uses_of(s, candidates, globals, out);
            for a in alts {
                match a {
                    Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => uses_of(b, candidates, globals, out),
                }
            }
        }
        Core::Con(_, args) | Core::Prim(_, args) => args.iter().for_each(|a| uses_of(a, candidates, globals, out)),
    }
}

fn constant_args<G: GlobalLookup>(c: &mut Core, globals: &G, uses: &mut Uses) {
    match c {
        Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
        Core::App(f, a) => {
            constant_args(f, globals, uses);
            constant_args(a, globals, uses);
        }
        Core::Lam(_, b) => constant_args(b, globals, uses),
        Core::Let(binds, body) => {
            for (_, r) in binds.iter_mut() {
                constant_args(r, globals, uses);
            }
            constant_args(body, globals, uses);
            if binds.len() == 1 {
                specialise_let(binds, body, globals, uses);
            }
        }
        Core::Case(s, _, alts) => {
            constant_args(s, globals, uses);
            for a in alts {
                match a {
                    Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => constant_args(b, globals, uses),
                }
            }
        }
        Core::Con(_, args) | Core::Prim(_, args) => args.iter_mut().for_each(|a| constant_args(a, globals, uses)),
    }
}

fn count_non_self_param_uses(c: &Core, f: &str, p: &str, param_idx: usize) -> usize {
    match c {
        Core::Var(v) => usize::from(v == p),
        Core::Lit(_) | Core::Fail(_) => 0,
        Core::App(..) => {
            let mut args = Vec::new();
            let mut head = c;
            while let Core::App(g, a) = head {
                args.push(&**a);
                head = g;
            }
            args.reverse();
            let is_self = matches!(head, Core::Var(v) if v == f);
            let mut count = if is_self { 0 } else { count_non_self_param_uses(head, f, p, param_idx) };
            for (i, a) in args.iter().enumerate() {
                if is_self && i == param_idx && matches!(a, Core::Var(v) if v == p) {
                    continue;
                }
                count += count_non_self_param_uses(a, f, p, param_idx);
            }
            count
        }
        Core::Lam(_, b) => count_non_self_param_uses(b, f, p, param_idx),
        Core::Let(bs, body) => {
            bs.iter().map(|(_, r)| count_non_self_param_uses(r, f, p, param_idx)).sum::<usize>()
                + count_non_self_param_uses(body, f, p, param_idx)
        }
        Core::Case(s, _, alts) => {
            count_non_self_param_uses(s, f, p, param_idx)
                + alts
                    .iter()
                    .map(|a| {
                        let (Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b)) = a;
                        count_non_self_param_uses(b, f, p, param_idx)
                    })
                    .sum::<usize>()
        }
        Core::Con(_, args) | Core::Prim(_, args) => {
            args.iter().map(|a| count_non_self_param_uses(a, f, p, param_idx)).sum()
        }
    }
}

fn specialise_let<G: GlobalLookup>(binds: &mut [(String, Core)], body: &mut Core, globals: &G, uses: &mut Uses) {
    let (f, rhs) = &binds[0];
    let mut params = Vec::new();
    let mut rhs_inner = rhs;
    while let Core::Lam(x, b) = rhs_inner {
        params.push(x.clone());
        rhs_inner = b;
    }
    if params.is_empty() {
        return;
    }
    // A parameter already replaced by a global or literal since the walk stands for that value.
    let now = |a: &ConstArg| -> ConstArg {
        let mut cur = a.clone();
        while let ConstArg::Var(v) = &cur {
            match uses.replaced.get(v) {
                Some(g) => cur = g.clone(),
                None => break,
            }
        }
        cur
    };
    let calls: Vec<Option<Vec<Option<ConstArg>>>> = uses
        .calls
        .get(f)
        .map(|cs| cs.iter().map(|c| c.as_ref().map(|args| args.iter().map(|a| a.as_ref().map(&now)).collect())).collect())
        .unwrap_or_default();
    if calls.is_empty() || calls.iter().any(|c| c.is_none()) {
        return;
    }
    let calls: Vec<Vec<Option<ConstArg>>> = calls.into_iter().flatten().collect();
    let mut constant: Vec<Option<ConstArg>> = vec![None; params.len()];
    for (i, p) in params.iter().enumerate() {
        let mut val: Option<&ConstArg> = None;
        let mut ok = true;
        for call in &calls {
            match call.get(i) {
                Some(Some(ConstArg::Var(v))) if v == p => {}
                Some(Some(arg @ ConstArg::Var(v)))
                    if globals.contains_global(v.as_str()) && val.is_none_or(|g| g == arg) =>
                {
                    val = Some(arg);
                }
                Some(Some(arg @ (ConstArg::Int(_) | ConstArg::Char(_) | ConstArg::Double(_))))
                    if val.is_none_or(|g| g == arg) =>
                {
                    val = Some(arg);
                }
                Some(Some(arg @ ConstArg::ClosedLam(_))) if val.is_none() => {
                    val = Some(arg);
                }
                _ => {
                    ok = false;
                    break;
                }
            }
        }
        if ok {
            if let Some(ConstArg::ClosedLam(_)) = val {
                // Only inline a closed lambda when `p` occurs at most once outside self-calls,
                // preserving unique binders without freshening and avoiding code duplication.
                if count_non_self_param_uses(rhs_inner, f, p, i) <= 1 {
                    constant[i] = val.cloned();
                }
            } else {
                constant[i] = val.cloned();
            }
        }
    }
    // At least one parameter must remain: dropping them all would make `f` a shared thunk
    // where each call recomputed it (and could keep a large result alive).
    if constant.iter().all(|c| c.is_none()) || constant.iter().all(|c| c.is_some()) {
        return;
    }
    let f = f.clone();
    // The function without those parameters, the global or literal in their place.
    let rhs = &mut binds[0].1;
    let mut lams = Vec::new();
    let mut cur = take(rhs);
    while let Core::Lam(x, b) = cur {
        lams.push(x);
        cur = *b;
    }
    let mut inner = cur;
    drop_args(&mut inner, &f, &constant);
    for (x, k) in lams.iter().zip(&constant) {
        if let Some(arg) = k {
            subst(&mut inner, x, &arg.to_core());
            if !matches!(arg, ConstArg::ClosedLam(_)) {
                uses.replaced.insert(x.clone(), arg.clone());
            }
        }
    }
    for (x, k) in lams.into_iter().zip(&constant).rev() {
        if k.is_none() {
            inner = Core::Lam(x, Box::new(inner));
        }
    }
    *rhs = inner;
    drop_args(body, &f, &constant);
}

/// Removes, from every call of `f`, the arguments at the positions `constant` marks. A spine
/// whose head is `f` is one call: only its arguments are walked, not its partial applications.
fn drop_args(c: &mut Core, f: &str, constant: &[Option<ConstArg>]) {
    let is_call = {
        let mut head = &*c;
        while let Core::App(g, _) = head {
            head = g;
        }
        matches!(c, Core::App(..)) && matches!(head, Core::Var(v) if v == f)
    };
    if is_call {
        let mut args = Vec::new();
        let mut cur = take(c);
        while let Core::App(g, a) = cur {
            args.push(*a);
            cur = *g;
        }
        args.reverse();
        let mut e = cur;
        for (i, mut a) in args.into_iter().enumerate() {
            if constant.get(i).is_some_and(|k| k.is_some()) {
                continue;
            }
            drop_args(&mut a, f, constant);
            e = Core::App(Box::new(e), Box::new(a));
        }
        *c = e;
        return;
    }
    match c {
        Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
        Core::App(g, a) => {
            drop_args(g, f, constant);
            drop_args(a, f, constant);
        }
        Core::Lam(_, b) => drop_args(b, f, constant),
        Core::Let(binds, body) => {
            binds.iter_mut().for_each(|(_, r)| drop_args(r, f, constant));
            drop_args(body, f, constant);
        }
        Core::Case(s, _, alts) => {
            drop_args(s, f, constant);
            for a in alts {
                match a {
                    Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => drop_args(b, f, constant),
                }
            }
        }
        Core::Con(_, args) | Core::Prim(_, args) => args.iter_mut().for_each(|a| drop_args(a, f, constant)),
    }
}

/// The let-bound locals of an expression whose right sides are values: lambdas, or globals
/// applied to atoms (partial applications), whose copies cost no repeated work.
fn let_values(e: &Core, arity: &dyn Fn(&str) -> usize, moving: &HashSet<String>) -> HashSet<String> {
    // A lambda, or a global applied to fewer arguments than it takes (a partial application:
    // no work), each argument a value itself or an atom that is not moving (whose work would
    // otherwise move along).
    fn value(e: &Core, arity: &dyn Fn(&str) -> usize, moving: &HashSet<String>) -> bool {
        match e {
            Core::Lam(..) => true,
            Core::App(..) => {
                let mut h = e;
                let mut n = 0;
                while let Core::App(f, a) = h {
                    let ok = (is_atom(a) && !matches!(&**a, Core::Var(v) if moving.contains(v.as_str())))
                        || (!is_atom(a) && value(a, arity, moving));
                    if !ok {
                        return false;
                    }
                    n += 1;
                    h = f;
                }
                matches!(h, Core::Var(v) if arity(v.as_str()) > n)
            }
            _ => false,
        }
    }
    let is_value = |e: &Core| value(e, arity, moving);
    fn go(e: &Core, is_value: &dyn Fn(&Core) -> bool, out: &mut HashSet<String>) {
        match e {
            Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
            Core::App(f, a) => {
                go(f, is_value, out);
                go(a, is_value, out);
            }
            Core::Lam(_, b) => go(b, is_value, out),
            Core::Let(binds, body) => {
                for (x, r) in binds {
                    if is_value(r) {
                        out.insert(x.clone());
                    }
                    go(r, is_value, out);
                }
                go(body, is_value, out);
            }
            Core::Case(s, _, alts) => {
                go(s, is_value, out);
                for a in alts {
                    match a {
                        Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => go(b, is_value, out),
                    }
                }
            }
            Core::Con(_, args) | Core::Prim(_, args) => args.iter().for_each(|a| go(a, is_value, out)),
        }
    }
    let mut out = HashSet::default();
    go(e, &is_value, &mut out);
    out
}

/// Whether the use of `x` in `e` is under no lambda but those of `build`'s or `augment`'s
/// argument (which run once): moving an expression there repeats no work.
fn one_shot_use(e: &Core, x: &str, under: bool) -> bool {
    match e {
        Core::Var(v) => v != x || !under,
        Core::Lit(_) | Core::Fail(_) => true,
        Core::App(f, a) => {
            let builder = matches!(&**f, Core::Var(g) if g == "GHC.Internal.Base.build" || g == "GHC.Internal.Base.augment")
                || matches!(&**f, Core::App(ff, _) if matches!(&**ff, Core::Var(g) if g == "GHC.Internal.Base.augment"));
            if builder {
                // The argument's own lambdas run once.
                let mut body = &**a;
                while let Core::Lam(_, b) = body {
                    body = b;
                }
                return one_shot_use(f, x, under) && one_shot_use(body, x, under);
            }
            one_shot_use(f, x, under) && one_shot_use(a, x, under)
        }
        Core::Lam(_, b) => one_shot_use(b, x, true),
        Core::Let(binds, body) => binds.iter().all(|(_, r)| one_shot_use(r, x, true)) && one_shot_use(body, x, under),
        Core::Case(s, _, alts) => {
            one_shot_use(s, x, under)
                && alts.iter().all(|a| match a {
                    Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => one_shot_use(b, x, under),
                })
        }
        Core::Con(_, args) | Core::Prim(_, args) => args.iter().all(|a| one_shot_use(a, x, true)),
    }
}

/// The occurrences of a variable in an expression.
fn occurrences_of(e: &Core, x: &str) -> usize {
    match e {
        Core::Var(v) => (v == x) as usize,
        Core::Lit(_) | Core::Fail(_) => 0,
        Core::App(f, a) => occurrences_of(f, x) + occurrences_of(a, x),
        Core::Lam(_, b) => occurrences_of(b, x),
        Core::Let(binds, body) => binds.iter().map(|(_, r)| occurrences_of(r, x)).sum::<usize>() + occurrences_of(body, x),
        Core::Case(s, _, alts) => {
            occurrences_of(s, x)
                + alts
                    .iter()
                    .map(|a| match a {
                        Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => occurrences_of(b, x),
                    })
                    .sum::<usize>()
        }
        Core::Con(_, args) | Core::Prim(_, args) => args.iter().map(|a| occurrences_of(a, x)).sum(),
    }
}

/// `GHC.Magic.oneShot`: marks a lambda called at most once (never inlined, so the marker
/// stays for `into_one_shot`; removed after the last pass).
const ONE_SHOT: &str = "GHC.Magic.oneShot";
const MAGIC_RUN_RW: &str = "GHC.Magic.runRW#";
const MAGIC_LAZY: &str = "GHC.Magic.lazy";
const MAGIC_NOINLINE: &str = "GHC.Magic.noinline";
const PRIM_REAL_WORLD: &str = "GHC.Prim.realWorld#";

/// The lambda of `oneShot (\x -> e)`, if `e` is that.
fn one_shot_lambda(e: &Core) -> Option<&Core> {
    match e {
        Core::App(f, a) if matches!(&**f, Core::Var(v) if v == ONE_SHOT) && matches!(**a, Core::Lam(..)) => Some(a),
        _ => None,
    }
}

/// The number of parameters of a function, counting those of lambdas under `oneShot`.
fn value_arity(mut e: &Core) -> usize {
    let mut n = 0;
    loop {
        if let Some(l) = one_shot_lambda(e) {
            e = l;
        }
        let Core::Lam(_, b) = e else { return n };
        n += 1;
        e = b;
    }
}

/// The let-bound lambdas of an expression, with their numbers of parameters.
fn local_arities(e: &Core, out: &mut HashMap<String, usize>) {
    match e {
        Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
        Core::App(f, a) => {
            local_arities(f, out);
            local_arities(a, out);
        }
        Core::Lam(_, b) => local_arities(b, out),
        Core::Let(binds, body) => {
            for (x, r) in binds {
                let n = value_arity(r);
                if n > 0 {
                    out.insert(x.clone(), n);
                }
                local_arities(r, out);
            }
            local_arities(body, out);
        }
        Core::Case(s, _, alts) => {
            local_arities(s, out);
            for a in alts {
                match a {
                    Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => local_arities(b, out),
                }
            }
        }
        Core::Con(_, args) | Core::Prim(_, args) => args.iter().for_each(|a| local_arities(a, out)),
    }
}

/// The most results of an inner case an outer case body is copied to (the body's size limits are
/// `Tuning::push_size` and `push_call_size`).
const PUSH_RESULTS: usize = 4;

/// If `e` (skipping leading non-shadowing `Let`s) immediately scrutinizes a variable with at
/// least one constructor alternative (`case v of Con ... -> ...`), returns `Some(v)`.
fn immediate_case_scrut(mut e: &Core) -> Option<&str> {
    let mut let_bound: Vec<&str> = Vec::new();
    while let Core::Let(bs, body) = e {
        for (n, _) in bs {
            let_bound.push(n.as_str());
        }
        e = body;
    }
    let Core::Case(scrut, _, alts) = e else { return None };
    let Core::Var(v) = scrut.as_ref() else { return None };
    if let_bound.contains(&v.as_str()) {
        return None;
    }
    alts.iter().any(|a| matches!(a, Alt::Con(..))).then_some(v.as_str())
}

/// Whether `var` appears in the function head of an application inside `e`.
fn app_head_mentions(e: &Core, var: &str) -> bool {
    match e {
        Core::App(f, a) => {
            let mut h: &Core = f;
            while let Core::App(f2, _) = h {
                h = f2;
            }
            matches!(h, Core::Var(v) if v == var) || app_head_mentions(f, var) || app_head_mentions(a, var)
        }
        Core::Lam(x, b) => x != var && app_head_mentions(b, var),
        Core::Let(bs, body) => {
            !bs.iter().any(|(n, _)| n == var)
                && (bs.iter().any(|(_, r)| app_head_mentions(r, var)) || app_head_mentions(body, var))
        }
        Core::Case(s, b, alts) => {
            app_head_mentions(s, var)
                || (b != var
                    && alts.iter().any(|a| match a {
                        Alt::Con(_, vs, body) => !vs.iter().any(|v| v == var) && app_head_mentions(body, var),
                        Alt::Lit(_, body) | Alt::Default(body) => app_head_mentions(body, var),
                    }))
        }
        Core::Con(_, args) | Core::Prim(_, args) => args.iter().any(|a| app_head_mentions(a, var)),
        Core::Var(_) | Core::Lit(_) | Core::Fail(_) => false,
    }
}

/// Whether `e` scrutinises `var` in a single-live-constructor non-dictionary `Case` and applies
/// one of the unpacked constructor fields (e.g. `primBounded` unpacking `BP !Int fn` inside a
/// `let`/lambda and calling `fn`), ignoring bottom/cold branches.
fn unpacks_applied_field(e: &Core, var: &str) -> bool {
    match e {
        Core::Case(s, b, alts) => {
            if matches!(s.as_ref(), Core::Var(v) if v == var) {
                let mut live = alts.iter().filter(|a| {
                    let (Alt::Con(_, _, body) | Alt::Lit(_, body) | Alt::Default(body)) = a;
                    !is_bottom_expr(body)
                });
                if let (Some(Alt::Con(con, vars, body)), None) = (live.next(), live.next()) {
                    if !is_dict_con(con) && vars.iter().any(|f| app_head_mentions(body, f)) {
                        return true;
                    }
                }
            }
            unpacks_applied_field(s, var)
                || (b != var
                    && alts.iter().any(|a| match a {
                        Alt::Con(_, vs, body) => {
                            !is_bottom_expr(body)
                                && !vs.iter().any(|v| v == var)
                                && unpacks_applied_field(body, var)
                        }
                        Alt::Lit(_, body) | Alt::Default(body) => {
                            !is_bottom_expr(body) && unpacks_applied_field(body, var)
                        }
                    }))
        }
        Core::Lam(x, b) => x != var && unpacks_applied_field(b, var),
        Core::Let(bs, body) => {
            !bs.iter().any(|(n, _)| n == var)
                && (bs.iter().any(|(_, r)| unpacks_applied_field(r, var))
                    || unpacks_applied_field(body, var))
        }
        Core::App(f, a) => unpacks_applied_field(f, var) || unpacks_applied_field(a, var),
        Core::Con(_, args) | Core::Prim(_, args) => {
            args.iter().any(|a| unpacks_applied_field(a, var))
        }
        Core::Var(_) | Core::Lit(_) | Core::Fail(_) => false,
    }
}

fn contains_unsafe_io_or_trace(e: &Core) -> bool {
    match e {
        Core::Var(v) => {
            let base = v.rsplit('.').next().unwrap_or(v);
            matches!(
                base,
                "unsafePerformIO"
                    | "unsafeDupablePerformIO"
                    | "unsafeInterleaveIO"
                    | "accursedUnutterablePerformIO"
            ) || base.starts_with("trace")
        }
        Core::App(f, a) => contains_unsafe_io_or_trace(f) || contains_unsafe_io_or_trace(a),
        Core::Lam(_, b) => contains_unsafe_io_or_trace(b),
        Core::Let(bs, body) => {
            bs.iter().any(|(_, r)| contains_unsafe_io_or_trace(r)) || contains_unsafe_io_or_trace(body)
        }
        Core::Case(s, _, alts) => {
            contains_unsafe_io_or_trace(s)
                || alts.iter().any(|a| match a {
                    Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => contains_unsafe_io_or_trace(b),
                })
        }
        Core::Con(_, args) | Core::Prim(_, args) => args.iter().any(contains_unsafe_io_or_trace),
        Core::Lit(_) | Core::Fail(_) => false,
    }
}

/// Whether `rhs` is an application `m a ...` whose spine head `m` is an enclosing lambda parameter
/// (monad-transformer unwrapping such as `StateT`/`ExceptT`/`ReaderT` `>>=`), and contains no
/// `unsafePerformIO` / `trace*` anywhere in its arguments.
fn is_linear_io_action_rhs(rhs: &Core, lam_params: &[String]) -> bool {
    let mut nargs = 0usize;
    let mut h = rhs;
    while let Core::App(f, _) = h {
        nargs += 1;
        h = f;
    }
    if nargs == 0 {
        return false;
    }
    let Core::Var(head) = h else { return false };
    lam_params.iter().any(|p| p == head) && !contains_unsafe_io_or_trace(rhs)
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum SingleApp {
    Zero,
    One,
    Bad,
}

impl SingleApp {
    fn combine(self, other: Self) -> Self {
        match (self, other) {
            (Self::Zero, x) | (x, Self::Zero) => x,
            _ => Self::Bad,
        }
    }
}

/// Whether `name` occurs strictly once in `e`, outside any nested `Lam` or `Let` RHS, directly as
/// the application `(name arg)` (where `arg` is not shadowed).
fn single_applied_to(e: &Core, name: &str, arg: &str) -> bool {
    count_applied_to(e, name, arg) == SingleApp::One
}

fn count_applied_to(e: &Core, name: &str, arg: &str) -> SingleApp {
    match e {
        Core::App(f, a) => {
            if matches!(f.as_ref(), Core::Var(v) if v == name)
                && matches!(a.as_ref(), Core::Var(v) if v == arg)
            {
                SingleApp::One
            } else {
                count_applied_to(f, name, arg).combine(count_applied_to(a, name, arg))
            }
        }
        Core::Var(v) => {
            if v == name {
                SingleApp::Bad
            } else {
                SingleApp::Zero
            }
        }
        Core::Lam(x, b) => {
            if x != name && mentions(b, name) {
                SingleApp::Bad
            } else {
                SingleApp::Zero
            }
        }
        Core::Let(bs, body) => {
            if bs.iter().any(|(n, _)| n == name) {
                return SingleApp::Zero;
            }
            if bs.iter().any(|(_, r)| mentions(r, name)) {
                return SingleApp::Bad;
            }
            if bs.iter().any(|(n, _)| n == arg) {
                return if mentions(body, name) { SingleApp::Bad } else { SingleApp::Zero };
            }
            count_applied_to(body, name, arg)
        }
        Core::Case(s, b, alts) => {
            let mut acc = count_applied_to(s, name, arg);
            if acc == SingleApp::Bad || b == name {
                return acc;
            }
            if b == arg {
                return if alts.iter().any(|a| match a {
                    Alt::Con(_, vs, body) => !vs.iter().any(|v| v == name) && mentions(body, name),
                    Alt::Lit(_, body) | Alt::Default(body) => mentions(body, name),
                }) {
                    SingleApp::Bad
                } else {
                    acc
                };
            }
            for a in alts {
                let sub = match a {
                    Alt::Con(_, vs, body) => {
                        if vs.iter().any(|v| v == name) {
                            SingleApp::Zero
                        } else if vs.iter().any(|v| v == arg) {
                            if mentions(body, name) { SingleApp::Bad } else { SingleApp::Zero }
                        } else {
                            count_applied_to(body, name, arg)
                        }
                    }
                    Alt::Lit(_, body) | Alt::Default(body) => count_applied_to(body, name, arg),
                };
                acc = acc.combine(sub);
                if acc == SingleApp::Bad {
                    return SingleApp::Bad;
                }
            }
            acc
        }
        Core::Con(_, args) | Core::Prim(_, args) => {
            let mut acc = SingleApp::Zero;
            for a in args {
                acc = acc.combine(count_applied_to(a, name, arg));
                if acc == SingleApp::Bad {
                    return SingleApp::Bad;
                }
            }
            acc
        }
        Core::Lit(_) | Core::Fail(_) => SingleApp::Zero,
    }
}

/// The results of an expression (the ends of its cases and lets), counted until past `limit`.
fn results(e: &Core, limit: usize) -> usize {
    if is_bottom_expr(e) {
        return 0;
    }
    match e {
        Core::Case(_, _, alts) => {
            let mut n = 0;
            for a in alts {
                let (Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b)) = a;
                n += results(b, limit - n.min(limit));
                if n > limit {
                    break;
                }
            }
            n
        }
        Core::Let(_, b) => results(b, limit),
        Core::Fail(_) => 0,
        _ => 1,
    }
}

/// Applies `f` at each result of an expression (diverging expressions are left untouched).
fn at_results(e: &mut Core, f: &mut dyn FnMut(&mut Core)) {
    if is_bottom_expr(e) {
        return;
    }
    match e {
        Core::Case(_, _, alts) => {
            for a in alts {
                match a {
                    Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => at_results(b, f),
                }
            }
        }
        Core::Let(_, b) => at_results(b, f),
        Core::Fail(_) => {}
        _ => f(e),
    }
}

/// The rewrites a binding may take in one round (rules could otherwise rewrite each other's
/// results forever).
const RULE_BUDGET: usize = 256;

/// Whether a top-level binding is a rewrite rule (see `rename::RULE_PREFIX`).
fn is_rule_binding(name: &str) -> bool {
    name.contains(".$rule%")
}

/// When a rule is active, in the phases 2, 1, 0 (see `syntax::ast::Activation`).
#[derive(Clone, Copy, Debug, PartialEq)]
enum Act {
    Always,
    From(u32),
    Before(u32),
    Never,
}

/// A rewrite rule: `head args = rhs`, with its variables (free in `args` and `rhs`).
#[derive(Clone, Debug)]
struct RuleDef {
    name: String,
    act: Act,
    vars: Vec<String>,
    head: String,
    args: Vec<Core>,
    rhs: Core,
}

impl RuleDef {
    fn active(&self, phase: u32) -> bool {
        self.act.active(phase)
    }
}

impl Act {
    fn active(self, phase: u32) -> bool {
        match self {
            Act::Always => true,
            Act::From(n) => phase <= n,
            Act::Before(n) => phase > n,
            Act::Never => false,
        }
    }

    fn code(self) -> String {
        match self {
            Act::Always => "A".into(),
            Act::Never => "N".into(),
            Act::From(n) => format!("F{n}"),
            Act::Before(n) => format!("B{n}"),
        }
    }

    /// The activation a marker name ends with (see `rename::activation_code`).
    fn parse(code: &str) -> Option<Act> {
        match code {
            "A" => Some(Act::Always),
            "N" => Some(Act::Never),
            t if t.starts_with('F') => t[1..].parse().ok().map(Act::From),
            t if t.starts_with('B') => t[1..].parse().ok().map(Act::Before),
            _ => None,
        }
    }
}

/// The target, pragma kind and activation code encoded in an inline marker.
fn inline_marker_parts(name: &str) -> Option<(&str, &str, &str)> {
    let (_, rest) = name.split_once(".$rule%inl")?;
    let mut parts = rest.rsplitn(3, '%');
    let (act, kind, target) = (parts.next()?, parts.next()?, parts.next()?);
    Some((target.split_once('%')?.1, kind, act))
}

/// A source INLINE arity counts value arguments. Add the leading evidence arguments
/// present in Core so the saturation check counts the same arguments as the call.
fn extract_inlines(binds: &[TopBind]) -> HashMap<String, (bool, Act, usize)> {
    let markers: HashMap<_, _> = binds.iter()
        .filter_map(|b| inline_marker_parts(&b.name).map(|(name, kind, act)| (name, (kind, act))))
        .collect();
    binds.iter().filter_map(|b| {
        let &(kind, act) = markers.get(b.name.as_str())?;
        let act = Act::parse(act)?;
        let pragma = match kind {
            "N" => (false, if act == Act::Always { Act::Never } else { act }, 0),
            "I" => (true, act, lambdas(&b.body).0),
            _ => {
                let lhs = kind.strip_prefix('I')?.parse::<usize>().ok()?;
                let mut inner = &b.body;
                let mut evidence = 0;
                while let Core::Lam(param, body) = inner {
                    if !dict_param(param) {
                        break;
                    }
                    evidence += 1;
                    inner = body;
                }
                (true, act, lhs + evidence)
            }
        };
        Some((b.name.clone(), pragma))
    }).collect()
}

/// The pragma suffixes we can carry from a dictionary builder to its expanded fields.
fn inline_markers(binds: &[TopBind]) -> HashMap<String, String> {
    binds.iter().filter_map(|b| {
        let (target, kind, act) = inline_marker_parts(&b.name)?;
        Some((target.to_string(), format!("{kind}%{act}")))
    }).collect()
}

fn inline_marker(target: &str, suffix: &str) -> TopBind {
    TopBind { name: format!("hsc.$rule%inlc%{target}%{suffix}"), body: Core::Lit(Lit::Char('i')) }
}

/// The rules by the function their left sides apply, and every global those sides mention.
struct Rules {
    by_head: HashMap<String, Vec<RuleDef>>,
    protected: HashSet<String>,
    /// INLINE and NOINLINE pragmas (see `extract_inlines`).
    inlines: HashMap<String, (bool, Act, usize)>,
}

impl Rules {
    fn new(mut rules: Vec<RuleDef>) -> Rules {
        rules.extend(builtin_rules());
        let mut by_head: HashMap<String, Vec<RuleDef>> = HashMap::default();
        let mut protected = HashSet::default();
        for r in rules {
            protected.insert(r.head.clone());
            for a in &r.args {
                globals_in(a, &r.vars, &mut protected);
            }
            by_head.entry(r.head.clone()).or_default().push(r);
        }
        Rules { by_head, protected, inlines: HashMap::default() }
    }
}

/// The global variables an expression mentions (those not among `locals`, nor bound in it).
fn globals_in(e: &Core, locals: &[String], out: &mut HashSet<String>) {
    match e {
        Core::Var(v) => {
            if v.contains('.') && !locals.contains(v) {
                out.insert(v.clone());
            }
        }
        Core::Lit(_) | Core::Fail(_) => {}
        Core::App(f, a) => {
            globals_in(f, locals, out);
            globals_in(a, locals, out);
        }
        Core::Lam(_, b) => globals_in(b, locals, out),
        Core::Let(binds, body) => {
            binds.iter().for_each(|(_, r)| globals_in(r, locals, out));
            globals_in(body, locals, out);
        }
        Core::Case(s, _, alts) => {
            globals_in(s, locals, out);
            for a in alts {
                match a {
                    Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => globals_in(b, locals, out),
                }
            }
        }
        Core::Con(_, args) | Core::Prim(_, args) => args.iter().for_each(|a| globals_in(a, locals, out)),
    }
}

/// The rules among the bindings: `\vars -> [lhs, rhs]` (the parameters' alias lets resolved),
/// with a left side that applies a global.
fn extract_rules(binds: &[TopBind]) -> Vec<RuleDef> {
    let mut out = Vec::new();
    for b in binds {
        if !is_rule_binding(&b.name) {
            continue;
        }
        let act = match b.name.rsplit('%').next() {
            Some("A") => Act::Always,
            Some("N") => Act::Never,
            Some(t) if t.starts_with('F') => t[1..].parse().map(Act::From).unwrap_or(Act::Never),
            Some(t) if t.starts_with('B') => t[1..].parse().map(Act::Before).unwrap_or(Act::Never),
            _ => continue,
        };
        let mut vars = Vec::new();
        let mut cur = b.body.clone();
        // Peel parameter/dictionary lambdas, the typechecker's polymorphic-binding dictionary
        // wrapper (`let { $rule = inner; d1 = dq; ... } in $rule`), parameter/dictionary alias
        // lets, and `let g = g` polymorphic (rank-2) rule binders declared in a `where` (see
        // `rename::rule_binding`).
        loop {
            match cur {
                Core::Lam(x, inner) => {
                    vars.push(x);
                    cur = *inner;
                }
                Core::Let(bs, body)
                    if matches!(body.as_ref(), Core::Var(n) if *n == b.name)
                        && bs.iter().filter(|(x, _)| *x == b.name).count() == 1
                        && bs.iter().all(|(x, rhs)| {
                            *x == b.name || matches!(rhs, Core::Var(y) if y != x && *y != b.name)
                        }) =>
                {
                    let mut inner = None;
                    let mut aliases = Vec::new();
                    for (x, rhs) in bs {
                        if x == b.name {
                            inner = Some(rhs);
                        } else {
                            let Core::Var(y) = rhs else { unreachable!() };
                            aliases.push((x, y));
                        }
                    }
                    let mut inner = inner.unwrap();
                    for (x, y) in &aliases {
                        let mut target = y.as_str();
                        for _ in 0..aliases.len() {
                            match aliases.iter().find(|(k, _)| k == target) {
                                Some((_, next)) => target = next.as_str(),
                                None => break,
                            }
                        }
                        subst(&mut inner, x, &Core::Var(target.to_string()));
                    }
                    cur = inner;
                }
                Core::Let(bs, mut body)
                    if !bs.is_empty()
                        && bs.iter().all(|(x, rhs)| matches!(rhs, Core::Var(y) if x == y || vars.contains(y))) =>
                {
                    for (x, rhs) in bs {
                        let Core::Var(y) = rhs else { unreachable!() };
                        if x == y {
                            vars.push(x);
                        } else {
                            subst(&mut body, &x, &Core::Var(y));
                        }
                    }
                    cur = *body;
                }
                other => {
                    cur = other;
                    break;
                }
            }
        }
        let Core::Con(cons, sides) = &cur else { continue };
        let (lhs, rhs) = match (cons.as_str(), &sides[..]) {
            ("Builtin.:", [lhs, rest]) => match rest {
                Core::Con(c2, more) if c2 == "Builtin.:" && more.len() == 2 => (lhs.clone(), more[0].clone()),
                _ => continue,
            },
            _ => continue,
        };
        let mut args = Vec::new();
        let mut h = &lhs;
        while let Core::App(f, a) = h {
            args.push((**a).clone());
            h = f;
        }
        args.reverse();
        let Core::Var(head) = h else { continue };
        if vars.contains(head) || args.is_empty() {
            continue;
        }
        out.push(RuleDef { name: b.name.clone(), act, vars, head: head.clone(), args, rhs });
    }
    out
}

/// Work allowed for one `used_only_in_bottom` query.
const USED_ONLY_IN_BOTTOM_FUEL: usize = 4096;

/// The longest explicit list "foldr/literal" unrolls.
const FOLDR_LITERAL_MAX: usize = 8;

/// Recognizes a self-recursive list-copying identity loop:
/// `name = \xs -> case xs of { Builtin.[] -> []; Builtin.: x xs' -> x : name xs'; [_ -> bottom] }`,
/// returning `Some(xs)` when `name` is coinductively identical to `\xs -> xs`.
fn is_list_identity_loop(name: &str, rhs: &Core) -> Option<String> {
    let Core::Lam(xs, body) = rhs else { return None };
    let Core::Case(scrut, _, alts) = body.as_ref() else { return None };
    if !matches!(scrut.as_ref(), Core::Var(v) if v == xs) {
        return None;
    }
    let mut saw_nil = false;
    let mut saw_cons = false;
    for alt in alts {
        match alt {
            Alt::Con(c, fs, b) if c == "Builtin.[]" && fs.is_empty() => {
                let nil_body = matches!(b, Core::Con(k, args) if k == "Builtin.[]" && args.is_empty())
                    || matches!(b, Core::Var(k) if k == "Builtin.[]")
                    || matches!(b, Core::Lit(Lit::Str(s)) if s.is_empty());
                if !nil_body {
                    return None;
                }
                saw_nil = true;
            }
            Alt::Con(c, fs, b) if c == "Builtin.:" && fs.len() == 2 => {
                let (x, xs_tail) = (&fs[0], &fs[1]);
                if x == xs_tail || x == name || xs_tail == name {
                    return None;
                }
                let Core::Con(k, args) = b else { return None };
                if k != "Builtin.:" || args.len() != 2 {
                    return None;
                }
                let head_ok = matches!(&args[0], Core::Var(v) if v == x);
                let tail_ok = matches!(
                    &args[1],
                    Core::App(f, a) if matches!(f.as_ref(), Core::Var(fv) if fv == name)
                        && matches!(a.as_ref(), Core::Var(av) if av == xs_tail)
                );
                if !(head_ok && tail_ok) {
                    return None;
                }
                saw_cons = true;
            }
            Alt::Default(b) if is_bottom_expr(b) => {}
            _ => return None,
        }
    }
    (saw_nil && saw_cons).then(|| xs.clone())
}

/// The list parameter of a recursive local function `f` that a "list unroll" template can
/// unroll: the body is `case p_i of` with a cons alternative `x : xs`, and every occurrence of
/// `f` is a call with at least `ps.len()` arguments whose `i`th is `xs` (so each unrolled step
/// consumes a cell and the unrolling ends with the explicit list).
fn list_unroll_param(f: &str, ps: &[&str], inner: &Core) -> Option<usize> {
    let Core::Case(scrut, _, alts) = inner else { return None };
    let Core::Var(v) = scrut.as_ref() else { return None };
    let i = ps.iter().position(|p| p == v)?;
    let tail = alts.iter().find_map(|a| match a {
        Alt::Con(c, fs, _) if c == "Builtin.:" && fs.len() == 2 => Some(fs[1].as_str()),
        _ => None,
    })?;
    fn ok(e: &Core, f: &str, n: usize, i: usize, tail: &str) -> bool {
        let mut args = Vec::new();
        let mut h = e;
        while let Core::App(g, a) = h {
            args.push(&**a);
            h = g;
        }
        if let Core::Var(g) = h {
            if g == f {
                args.reverse();
                return args.len() >= n
                    && matches!(args[i], Core::Var(t) if t == tail)
                    && args.iter().all(|a| ok(a, f, n, i, tail));
            }
        }
        match e {
            Core::Var(g) => g != f,
            Core::Lit(_) | Core::Fail(_) => true,
            Core::App(g, a) => ok(g, f, n, i, tail) && ok(a, f, n, i, tail),
            Core::Lam(x, b) => x != f && ok(b, f, n, i, tail),
            Core::Let(bs, b) => bs.iter().all(|(x, r)| x != f && ok(r, f, n, i, tail)) && ok(b, f, n, i, tail),
            Core::Case(s, _, alts) => {
                ok(s, f, n, i, tail)
                    && alts.iter().all(|a| match a {
                        Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => ok(b, f, n, i, tail),
                    })
            }
            Core::Con(_, xs) | Core::Prim(_, xs) => xs.iter().all(|x| ok(x, f, n, i, tail)),
        }
    }
    ok(inner, f, ps.len(), i, tail).then_some(i)
}

/// The elements of an explicit list `[x1, .., xn]` (`n <= max`) built from constructors.
fn literal_list(mut e: &Core, max: usize) -> Option<Vec<&Core>> {
    let mut out = Vec::new();
    loop {
        match e {
            Core::Con(c, fs) if c == "Builtin.[]" && fs.is_empty() => return Some(out),
            Core::Var(c) if c == "Builtin.[]" => return Some(out),
            Core::Con(c, fs) if c == "Builtin.:" && fs.len() == 2 && out.len() < max => {
                out.push(&fs[0]);
                e = &fs[1];
            }
            _ => return None,
        }
    }
}

/// "fold/build" and "foldr/augment", whose `g` has a rank-2 type the checker cannot give a rule
/// binder: built in, as base states them.
fn builtin_rules() -> Vec<RuleDef> {
    let v = |n: &str| Core::Var(n.to_string());
    let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
    let foldr = "GHC.Internal.Base.foldr";
    vec![
        RuleDef {
            name: "fold/build".into(),
            act: Act::Always,
            vars: vec!["k%rule".into(), "z%rule".into(), "g%rule".into()],
            head: foldr.into(),
            args: vec![v("k%rule"), v("z%rule"), app(v("GHC.Internal.Base.build"), v("g%rule"))],
            rhs: app(app(v("g%rule"), v("k%rule")), v("z%rule")),
        },
        RuleDef {
            name: "foldr/augment".into(),
            act: Act::Always,
            vars: vec!["k%rule".into(), "z%rule".into(), "g%rule".into(), "xs%rule".into()],
            head: foldr.into(),
            args: vec![v("k%rule"), v("z%rule"), app(app(v("GHC.Internal.Base.augment"), v("g%rule")), v("xs%rule"))],
            rhs: app(app(v("g%rule"), v("k%rule")), app(app(app(v(foldr), v("k%rule")), v("z%rule")), v("xs%rule"))),
        },
        // GHC.List's "foldr2/left" (its `g` has a rank-2 type, which a rule binding cannot
        // check): `zip [1 ..] ys` and the like fuse with their left list.
        RuleDef {
            name: "foldr2/left".into(),
            act: Act::Always,
            vars: vec!["k%rule".into(), "z%rule".into(), "g%rule".into(), "ys%rule".into()],
            head: "GHC.Internal.List.foldr2".into(),
            args: vec![v("k%rule"), v("z%rule"), app(v("GHC.Internal.Base.build"), v("g%rule")), v("ys%rule")],
            rhs: app(
                app(
                    app(v("g%rule"), app(app(v("GHC.Internal.List.foldr2_left"), v("k%rule")), v("z%rule"))),
                    Core::Lam("_%rule".into(), Box::new(v("z%rule"))),
                ),
                v("ys%rule"),
            ),
        },
    ]
}

/// Matches a rule's argument pattern against an expression: the rule's variables match
/// anything (the same expression at each occurrence), lambdas up to the names they bind.
fn match_core<'e>(
    p: &Core,
    e: &'e Core,
    vars: &HashSet<&str>,
    sub: &mut HashMap<String, &'e Core>,
    bound: &mut Vec<(String, String)>,
) -> bool {
    match (p, e) {
        (Core::Var(v), _) if vars.contains(v.as_str()) => {
            // An expression mentioning a variable the pattern's lambdas bind cannot be a match.
            if bound.iter().any(|(_, ev)| mentions(e, ev)) {
                return false;
            }
            match sub.get(v.as_str()) {
                Some(prev) => *prev == e,
                None => {
                    sub.insert(v.clone(), e);
                    true
                }
            }
        }
        (Core::Var(v), Core::Var(w)) => match bound.iter().rev().find(|(pv, _)| pv == v) {
            Some((_, ev)) => ev == w,
            None => v == w && !bound.iter().any(|(_, ev)| ev == w),
        },
        (Core::Lit(a), Core::Lit(b)) => a == b,
        (Core::App(f1, a1), Core::App(f2, a2)) => match_core(f1, f2, vars, sub, bound) && match_core(a1, a2, vars, sub, bound),
        (Core::Lam(x, b1), Core::Lam(y, b2)) => {
            bound.push((x.clone(), y.clone()));
            let ok = match_core(b1, b2, vars, sub, bound);
            bound.pop();
            ok
        }
        (Core::Con(c1, a1), Core::Con(c2, a2)) | (Core::Prim(c1, a1), Core::Prim(c2, a2)) => {
            c1 == c2 && a1.len() == a2.len() && a1.iter().zip(a2).all(|(x, y)| match_core(x, y, vars, sub, bound))
        }
        _ => false,
    }
}

/// The value of an `Int#` primitive applied to literals (as the runtime computes it).
fn fold(p: &str, args: &[Core]) -> Option<i64> {
    let lit = |k: usize| match args.get(k) {
        Some(Core::Lit(Lit::Int(i))) => Some(*i),
        _ => None,
    };
    let a = lit(0)?;
    if args.len() == 1 {
        return match p {
            "negateInt#" => Some(a.wrapping_neg()),
            "notI#" | "not#" => Some(!a),
            "narrow8Int#" | "intToInt8#" | "word8ToInt8#" | "int8ToInt8#" => Some((a as i8) as i64),
            "narrow16Int#" | "intToInt16#" | "word16ToInt16#" | "int16ToInt16#" => Some((a as i16) as i64),
            "narrow32Int#" | "intToInt32#" | "word32ToInt32#" | "int32ToInt32#" => Some((a as i32) as i64),
            "narrow8Word#" | "wordToWord8#" | "int8ToWord8#" | "word8ToWord8#" => Some((a as u8) as i64),
            "narrow16Word#" | "wordToWord16#" | "int16ToWord16#" | "word16ToWord16#" => Some((a as u16) as i64),
            "narrow32Word#" | "wordToWord32#" | "int32ToWord32#" | "word32ToWord32#" => Some((a as u32) as i64),
            _ => None,
        };
    }
    let b = lit(1)?;
    if args.len() != 2 {
        return None;
    }
    Some(match p {
        "+#" => a.wrapping_add(b),
        "-#" => a.wrapping_sub(b),
        "*#" => a.wrapping_mul(b),
        "quotInt#" if b != 0 => a.wrapping_div(b),
        "remInt#" if b != 0 => a.wrapping_rem(b),
        "quotWord#" if b != 0 => ((a as u64) / (b as u64)) as i64,
        "remWord#" if b != 0 => ((a as u64) % (b as u64)) as i64,
        "andI#" => a & b,
        "orI#" => a | b,
        "xorI#" => a ^ b,
        "==#" => (a == b) as i64,
        "/=#" => (a != b) as i64,
        "<#" => (a < b) as i64,
        "plusWord#" => (a as u64).wrapping_add(b as u64) as i64,
        "minusWord#" => (a as u64).wrapping_sub(b as u64) as i64,
        "timesWord#" => (a as u64).wrapping_mul(b as u64) as i64,
        "and#" => a & b,
        "or#" => a | b,
        "xor#" => a ^ b,
        "eqWord#" => (a == b) as i64,
        "neWord#" => (a != b) as i64,
        "ltWord#" => ((a as u64) < (b as u64)) as i64,
        "leWord#" => ((a as u64) <= (b as u64)) as i64,
        "gtWord#" => ((a as u64) > (b as u64)) as i64,
        "geWord#" => ((a as u64) >= (b as u64)) as i64,
        "<=#" => (a <= b) as i64,
        ">#" => (a > b) as i64,
        ">=#" => (a >= b) as i64,
        _ => return None,
    })
}

/// A pure, non-failing primitive operation (regardless of whether its arguments are atoms).
fn is_total_prim_op(p: &str, args: &[Core]) -> bool {
    const TOTAL: &[&str] = &[
        "+#", "-#", "*#", "andI#", "orI#", "xorI#", "notI#", "negateInt#", "==#", "/=#", "<#", "<=#", ">#", ">=#",
        "plusWord#", "minusWord#", "timesWord#", "and#", "or#", "xor#", "not#", "eqWord#", "neWord#", "ltWord#",
        "leWord#", "gtWord#", "geWord#", "eqChar#", "neChar#", "ltChar#", "leChar#", "gtChar#", "geChar#", "ord#",
        "int2Word#", "word2Int#", "uncheckedIShiftL#", "uncheckedIShiftRA#", "uncheckedIShiftRL#",
        "uncheckedShiftL#", "uncheckedShiftRL#",
        "+##", "-##", "*##", "/##", "==##", "/=##", "<##", "<=##", ">##", ">=##",
        "sqrtDouble#", "negateDouble#", "fabsDouble#", "int2Double#", "double2Int#", "word2Double#",
        "plusFloat#", "minusFloat#", "timesFloat#", "divideFloat#", "eqFloat#", "neFloat#", "ltFloat#", "leFloat#",
        "gtFloat#", "geFloat#", "sqrtFloat#", "negateFloat#", "fabsFloat#", "int2Float#", "float2Int#",
        "word2Float#", "float2Double#", "double2Float#",
        "narrow8Int#", "narrow16Int#", "narrow32Int#", "narrow8Word#", "narrow16Word#", "narrow32Word#",
        "intToInt8#", "int8ToInt#", "word8ToInt8#", "int8ToInt8#", "int8ToWord8#", "wordToWord8#",
        "word8ToWord#", "word8ToWord8#", "word8ToInt#", "intToWord8#",
        "intToInt16#", "int16ToInt#", "word16ToInt16#", "int16ToInt16#", "int16ToWord16#", "wordToWord16#",
        "word16ToWord#", "word16ToWord16#", "word16ToInt#", "intToWord16#",
        "intToInt32#", "int32ToInt#", "word32ToInt32#", "int32ToInt32#", "int32ToWord32#", "wordToWord32#",
        "word32ToWord#", "word32ToWord32#", "word32ToInt#", "intToWord32#",
        "intToInt64#", "int64ToInt#", "word64ToInt64#", "int64ToInt64#", "int64ToWord64#", "wordToWord64#",
        "word64ToWord#", "word64ToWord64#", "word64ToInt#", "int64ToWord#",
        "clz#", "clz8#", "clz16#", "clz32#", "clz64#", "ctz#", "ctz8#", "ctz16#", "ctz32#", "ctz64#",
        "popCnt#", "popCnt8#", "popCnt16#", "popCnt32#", "popCnt64#",
        "byteSwap#", "byteSwap16#", "byteSwap32#", "byteSwap64#",
        "bitReverse#", "bitReverse8#", "bitReverse16#", "bitReverse32#", "bitReverse64#",
        "nullAddr#", "plusAddr#", "minusAddr#", "addr2Int#", "int2Addr#",
        "eqAddr#", "neAddr#", "ltAddr#", "leAddr#", "gtAddr#", "geAddr#",
        "sizeofArray#", "sizeofSmallArray#", "sizeofByteArray#",
    ];
    let divides = (matches!(p, "quotInt#" | "remInt#")
        && matches!(args.get(1), Some(Core::Lit(Lit::Int(d))) if *d != 0 && *d != -1))
        || (matches!(p, "quotWord#" | "remWord#")
            && matches!(args.get(1), Some(Core::Lit(Lit::Int(d))) if *d != 0));
    let tag_to_enum = p == "tagToEnum#" && matches!(args, [Core::Lit(Lit::Int(0 | 1))]);
    TOTAL.contains(&p) || divides || tag_to_enum
}

/// A primitive without effects that cannot fail, on atoms: its result unused, it can go.
fn is_total_prim(p: &str, args: &[Core]) -> bool {
    is_total_prim_op(p, args) && args.iter().all(is_atom)
}

/// A pure, O(1) primitive cheap enough to allow eta-expansion across a `case` scrutinising it
/// (matching GHC's `primOpIsCheap`): total primops plus immutable array reads and sizes.
fn is_cheap_arity_prim(p: &str, args: &[Core]) -> bool {
    let immutable_array = matches!(
        p,
        "indexArray#"
            | "indexSmallArray#"
            | "sizeofArray#"
            | "sizeofSmallArray#"
            | "sizeofByteArray#"
            | "sizeofMutableArray#"
            | "sizeofSmallMutableArray#"
            | "sizeofMutableByteArray#"
            | "plusAddr#"
            | "minusAddr#"
            | "remAddr#"
            | "addr2Int#"
            | "int2Addr#"
            | "eqAddr#"
            | "neAddr#"
            | "ltAddr#"
            | "leAddr#"
            | "gtAddr#"
            | "geAddr#"
            | "chr#"
            | "clz#"
            | "clz8#"
            | "clz16#"
            | "clz32#"
            | "clz64#"
            | "ctz#"
            | "ctz8#"
            | "ctz16#"
            | "ctz32#"
            | "ctz64#"
            | "popCnt#"
            | "popCnt8#"
            | "popCnt16#"
            | "popCnt32#"
            | "popCnt64#"
            | "byteSwap#"
            | "byteSwap16#"
            | "byteSwap32#"
            | "byteSwap64#"
            | "narrow8Int#"
            | "narrow16Int#"
            | "narrow32Int#"
            | "narrow8Word#"
            | "narrow16Word#"
            | "narrow32Word#"
            | "word8ToWord#"
            | "wordToWord8#"
            | "word16ToWord#"
            | "wordToWord16#"
            | "word32ToWord#"
            | "wordToWord32#"
            | "int8ToInt#"
            | "intToInt8#"
            | "int16ToInt#"
            | "intToInt16#"
            | "int32ToInt#"
            | "intToInt32#"
            | "word8ToInt#"
            | "intToWord8#"
            | "word16ToInt#"
            | "intToWord16#"
            | "word32ToInt#"
            | "intToWord32#"
            | "reallyUnsafePtrEquality#"
    ) || (p.starts_with("index") && (p.ends_with("Array#") || p.ends_with("OffAddr#")));
    (is_total_prim_op(p, args) || immutable_array) && args.iter().all(is_atom)
}

fn is_safe_integer_value(e: &Core) -> bool {
    match e {
        Core::Lit(Lit::Integer(_)) => true,
        Core::Var(v) => v == "GHC.Num.Integer.integerOne" || v == "GHC.Num.Integer.integerZero",
        Core::Con(k, fields) => k == "GHC.Num.Integer.IS" && fields.len() == 1 && is_atom(&fields[0]),
        Core::Prim(p, args) => p == "intToInteger" && args.len() == 1 && is_atom(&args[0]),
        _ => false,
    }
}

/// Whether `e` is a non-bottom `Integer` guaranteed to be congruent to `0 (mod 2^64)`.
fn is_zero_mod_2_64(e: &Core) -> bool {
    matches!(
        e,
        Core::Prim(sh, args)
            if sh == "integerShiftL"
                && matches!(&args[..], [base, Core::Lit(Lit::Int(n))] if *n >= 64 && is_safe_integer_value(base))
    )
}

fn can_fold_integer_to_word64(e: &Core) -> bool {
    fn go(e: &Core, depth: usize) -> bool {
        match e {
            Core::Lit(Lit::Integer(t)) => t.parse::<i64>().is_ok(),
            Core::Con(k, fields) => k == "GHC.Num.Integer.IS" && fields.len() == 1,
            Core::Prim(p, args) if p == "intToInteger" && args.len() == 1 => true,
            Core::App(f, _) => matches!(&**f, Core::Var(v) if v == "GHC.Num.Integer.integerFromWord#"),
            Core::Prim(p, args) if (p == "integerAdd" || p == "integerSub") && args.len() == 2 => {
                is_zero_mod_2_64(&args[1]) || (p == "integerAdd" && is_zero_mod_2_64(&args[0]))
            }
            Core::Fail(_) => true,
            Core::Prim(p, args) if p == "raise#" && args.len() == 1 => true,
            Core::Let(_, body) if depth > 0 => go(body, depth - 1),
            Core::Case(_, _, alts) if depth > 0 && !alts.is_empty() => alts.iter().all(|a| {
                let (Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b)) = a;
                go(b, depth - 1)
            }),
            _ => false,
        }
    }
    go(e, 8)
}

/// Folds `integerToInt` / `integerToWord` (low 64 bits) applied to `e` when `e` is an `Int#`/`Word#`
/// round-trip (`intToInteger`, `IS`, `integerFromWord#`, literal), diverging (`Fail`/`raise#`),
/// or shifts by `>= 64` bits.
fn fold_integer_to_word64(e: &mut Core, outer_prim: &str) -> Option<Core> {
    match e {
        Core::Lit(Lit::Integer(t)) => t.parse::<i64>().ok().map(|i| Core::Lit(Lit::Int(i))),
        Core::Con(k, fields) if k == "GHC.Num.Integer.IS" && fields.len() == 1 => fields.pop(),
        Core::Prim(p, args) if p == "intToInteger" && args.len() == 1 => args.pop(),
        Core::App(f, a) if matches!(&**f, Core::Var(v) if v == "GHC.Num.Integer.integerFromWord#") => {
            Some(take(a))
        }
        Core::Fail(_) => Some(take(e)),
        Core::Prim(p, args) if p == "raise#" && args.len() == 1 => Some(take(e)),
        Core::Prim(p, args) if (p == "integerAdd" || p == "integerSub") && args.len() == 2 => {
            if is_zero_mod_2_64(&args[1]) {
                Some(
                    fold_integer_to_word64(&mut args[0], outer_prim)
                        .unwrap_or_else(|| Core::Prim(outer_prim.to_string(), vec![take(&mut args[0])])),
                )
            } else if p == "integerAdd" && is_zero_mod_2_64(&args[0]) {
                Some(
                    fold_integer_to_word64(&mut args[1], outer_prim)
                        .unwrap_or_else(|| Core::Prim(outer_prim.to_string(), vec![take(&mut args[1])])),
                )
            } else {
                None
            }
        }
        _ => None,
    }
}

/// Maximum Core node size of an expression eligible for speculation.
const SPECULATE_SIZE: usize = 24;

/// True when `e` is a small, pure, non-failing primitive computation whose free operands are all
/// already in WHNF (`evaluated`, `extra_whnf`, or atomic literals), so evaluating it eagerly cannot
/// change termination or exception semantics and avoids allocating a thunk.
fn ok_for_speculation(e: &Core, evaluated: &HashSet<String>) -> bool {
    ok_for_speculation_with(e, evaluated, None)
}

fn ok_for_speculation_with(
    e: &Core,
    evaluated: &HashSet<String>,
    extra_whnf: Option<&HashSet<String>>,
) -> bool {
    fn go<'a>(
        e: &'a Core,
        evaluated: &HashSet<String>,
        extra_whnf: Option<&HashSet<String>>,
        extra: &mut Vec<&'a str>,
        depth: usize,
    ) -> bool {
        if depth == 0 {
            return false;
        }
        match e {
            Core::Lit(Lit::Int(_) | Lit::Char(_) | Lit::Double(_)) => true,
            Core::Var(x) => {
                evaluated.contains(x.as_str())
                    || extra_whnf.is_some_and(|w| w.contains(x.as_str()))
                    || extra.contains(&x.as_str())
            }
            Core::Prim(p, args) => {
                is_total_prim_op(p, args) && args.iter().all(|a| go(a, evaluated, extra_whnf, extra, depth - 1))
            }
            Core::Case(s, b, alts) => {
                let [Alt::Default(body)] = &alts[..] else { return false };
                if !go(s, evaluated, extra_whnf, extra, depth - 1) {
                    return false;
                }
                extra.push(b.as_str());
                let ok = go(body, evaluated, extra_whnf, extra, depth - 1);
                extra.pop();
                ok
            }
            _ => false,
        }
    }
    let mut extra = Vec::new();
    size(e, SPECULATE_SIZE + 1) <= SPECULATE_SIZE && go(e, evaluated, extra_whnf, &mut extra, 16)
}

/// Primitives that unconditionally force all their arguments left-to-right before returning or
/// failing.
fn is_left_to_right_strict_prim(p: &str) -> bool {
    is_strict_prim(p)
        || matches!(
            p,
            "intToInteger"
                | "integerToInt"
                | "integerToWord"
                | "integerAdd"
                | "integerSub"
                | "integerMul"
                | "integerQuot"
                | "integerRem"
                | "integerDiv"
                | "integerMod"
                | "integerQuotRem"
                | "integerDivMod"
                | "integerNegate"
                | "integerAbs"
                | "integerSignum"
                | "integerEq"
                | "integerLt"
                | "integerLe"
        )
}

/// True when evaluating `a` cannot diverge, throw, or perform effects.
fn is_strict_whnf_arg(a: &Core, evaluated: &HashSet<String>) -> bool {
    match a {
        Core::Lit(_) => true,
        Core::Var(x) => evaluated.contains(x.as_str()),
        Core::Prim(p, args) => {
            is_total_prim(p, args) && args.iter().all(|x| is_strict_whnf_arg(x, evaluated))
        }
        _ => false,
    }
}

/// True when evaluating `e` unconditionally forces `v` (or `b`) before any other potentially
/// diverging/failing evaluation or effect.
fn forces_var_first(e: &Core, v: &str, b: &str, evaluated: &HashSet<String>) -> bool {
    let is_target = |x: &str| x == v || x == b;
    match e {
        Core::Var(x) => is_target(x),
        Core::Case(s, _, _) => forces_var_first(s, v, b, evaluated),
        Core::Let(bs, body) => {
            !bs.iter().any(|(n, _)| is_target(n)) && forces_var_first(body, v, b, evaluated)
        }
        Core::Prim(p, args) if is_left_to_right_strict_prim(p) => {
            for a in args {
                if forces_var_first(a, v, b, evaluated) {
                    return true;
                }
                if !is_strict_whnf_arg(a, evaluated) {
                    return false;
                }
            }
            false
        }
        _ => false,
    }
}

/// An `Int#`, `Word#`, or `Char#` primitive on atoms that answers one of them, or a literal,
/// whatever the other is: `x +# 0#` is `x`, `andI# x 0#` is `0#`, `orI# x x` is `x`, and
/// `x <=# x` is `1#` when `x` is already evaluated.
fn identity(p: &str, args: &[Core], evaluated: &HashSet<String>) -> Option<Core> {
    let [a, b] = args else { return None };
    let lit = |c: &Core| match c {
        Core::Lit(Lit::Int(i)) => Some(*i),
        _ => None,
    };
    let is_eval = |c: &Core| match c {
        Core::Lit(_) => true,
        Core::Var(x) => evaluated.contains(x.as_str()),
        _ => false,
    };
    let same = matches!((a, b), (Core::Var(x), Core::Var(y)) if x == y);
    let same_eval = matches!((a, b), (Core::Var(x), Core::Var(y)) if x == y && evaluated.contains(x.as_str()));
    // `x op k`, either way round for the commutative ones.
    let with = |k: i64, commutes: bool| -> Option<&Core> {
        if lit(b) == Some(k) {
            Some(a)
        } else if commutes && lit(a) == Some(k) {
            Some(b)
        } else {
            None
        }
    };
    let zero = Core::Lit(Lit::Int(0));
    let one = Core::Lit(Lit::Int(1));
    match p {
        "+#" | "plusWord#" | "orI#" | "or#" | "xorI#" | "xor#" if with(0, true).is_some() => with(0, true).cloned(),
        "-#" | "minusWord#" | "uncheckedIShiftL#" | "uncheckedIShiftRA#" | "uncheckedIShiftRL#" | "uncheckedShiftL#" | "uncheckedShiftRL#"
            if with(0, false).is_some() =>
        {
            with(0, false).cloned()
        }
        "plusAddr#"
            if with(0, false).is_some_and(|a| is_atom(a) || matches!(a, Core::Lit(Lit::Addr(_)))) =>
        {
            with(0, false).cloned()
        }
        "*#" | "timesWord#" if with(1, true).is_some() => with(1, true).cloned(),
        "*#" | "timesWord#" | "andI#" | "and#" if with(0, true).is_some_and(is_eval) => Some(zero),
        "andI#" | "and#" if with(-1, true).is_some() => with(-1, true).cloned(),
        "orI#" | "or#" if with(-1, true).is_some_and(is_eval) => Some(Core::Lit(Lit::Int(-1))),
        "andI#" | "and#" | "orI#" | "or#" if same => Some(a.clone()),
        "xorI#" | "xor#" | "-#" | "minusWord#" if same_eval => Some(zero),
        "==#" | "<=#" | ">=#" | "eqWord#" | "leWord#" | "geWord#" | "eqChar#" | "leChar#" | "geChar#" if same_eval => Some(one),
        "/=#" | "<#" | ">#" | "neWord#" | "ltWord#" | "gtWord#" | "neChar#" | "ltChar#" | "gtChar#" if same_eval => Some(zero),
        _ => None,
    }
}

/// Primops whose first argument is an `Addr#` and whose second argument is an unscaled byte offset
/// (`scale == 1`), so `(plusAddr# base off, idx)` is equivalent to `(base, off +# idx)`.
fn is_byte_stride_off_addr_prim(p: &str) -> bool {
    if p == "plusAddr#" {
        return true;
    }
    let Some(rest) = p
        .strip_prefix("index")
        .or_else(|| p.strip_prefix("read"))
        .or_else(|| p.strip_prefix("write"))
    else {
        return false;
    };
    matches!(rest, "Word8OffAddr#" | "Int8OffAddr#" | "CharOffAddr#")
        || (rest.starts_with("Word8OffAddrAs") && rest.ends_with('#'))
}

/// Whether `e` unconditionally evaluates `op binder 0#` as its very first strict operation (before
/// any branch, lambda, let, or effect), guaranteeing `base` and `off` are still forced first in
/// left-to-right order when `plusAddr# base off` is folded into `binder`.
fn forces_plus_addr_binder_first(e: &Core, binder: &str) -> bool {
    match e {
        Core::Prim(op, args)
            if is_byte_stride_off_addr_prim(op)
                && (op == "plusAddr#" || op.starts_with("index"))
                && args.len() >= 2 =>
        {
            matches!(&args[0], Core::Var(v) if v == binder)
                && matches!(&args[1], Core::Lit(Lit::Int(0)))
        }
        Core::Case(scrut, _, _) => forces_plus_addr_binder_first(scrut, binder),
        _ => false,
    }
}

/// Folds `case <plusAddr# base off> as u of _ -> body` into `body` when every free occurrence of
/// `u` is `args[0]` of a byte-stride `OffAddr#` / `plusAddr#` primop (so no heap `ADDR` cell is
/// allocated for the intermediate pointer) without weakening strictness or introducing thunks.
fn fold_plus_addr_case(c: &mut Core, evaluated: &HashSet<String>) -> bool {
    let Core::Case(s, binder, alts) = c else { return false };
    let [Alt::Default(body)] = &alts[..] else { return false };
    let Core::Prim(p, args) = &**s else { return false };
    if p != "plusAddr#" || args.len() != 2 {
        return false;
    }
    let base = &args[0];
    let off = &args[1];
    if !(is_atom(base) || matches!(base, Core::Lit(Lit::Addr(_)))) || !is_atom(off) {
        return false;
    }
    let is_eval_atom = |e: &Core| match e {
        Core::Lit(_) => true,
        Core::Var(v) => evaluated.contains(v),
        _ => false,
    };
    if !(is_eval_atom(base) && is_eval_atom(off)) && !forces_plus_addr_binder_first(body, binder) {
        return false;
    }
    let base_var = match base {
        Core::Var(v) => Some(v.as_str()),
        _ => None,
    };
    let off_var = match off {
        Core::Var(v) => Some(v.as_str()),
        _ => None,
    };
    if base_var == Some(binder.as_str()) || off_var == Some(binder.as_str()) {
        return false;
    }
    let off_lit = match off {
        Core::Lit(Lit::Int(n)) => Some(*n),
        _ => None,
    };

    #[allow(clippy::too_many_arguments)]
    fn check(
        e: &Core,
        binder: &str,
        base_var: Option<&str>,
        off_var: Option<&str>,
        off_lit: Option<i64>,
        base_shadowed: bool,
        off_shadowed: bool,
        under_lam: bool,
        uses: &mut usize,
        adds: &mut usize,
    ) -> bool {
        match e {
            Core::Var(v) => v != binder,
            Core::Lit(_) | Core::Fail(_) => true,
            Core::App(f, a) => {
                check(f, binder, base_var, off_var, off_lit, base_shadowed, off_shadowed, under_lam, uses, adds)
                    && check(a, binder, base_var, off_var, off_lit, base_shadowed, off_shadowed, under_lam, uses, adds)
            }
            Core::Lam(p, b) => {
                if p == binder {
                    return true;
                }
                check(
                    b,
                    binder,
                    base_var,
                    off_var,
                    off_lit,
                    base_shadowed || base_var == Some(p.as_str()),
                    off_shadowed || off_var == Some(p.as_str()),
                    true,
                    uses,
                    adds,
                )
            }
            Core::Let(bs, b) => {
                if bs.iter().any(|(n, _)| n == binder) {
                    return true;
                }
                let bs_s = base_shadowed || bs.iter().any(|(n, _)| base_var == Some(n.as_str()));
                let os_s = off_shadowed || bs.iter().any(|(n, _)| off_var == Some(n.as_str()));
                for (_, r) in bs {
                    if !check(r, binder, base_var, off_var, off_lit, bs_s, os_s, true, uses, adds) {
                        return false;
                    }
                }
                check(b, binder, base_var, off_var, off_lit, bs_s, os_s, under_lam, uses, adds)
            }
            Core::Case(scrut, cb, alts) => {
                if !check(scrut, binder, base_var, off_var, off_lit, base_shadowed, off_shadowed, under_lam, uses, adds) {
                    return false;
                }
                if cb == binder {
                    return true;
                }
                let bs1 = base_shadowed || base_var == Some(cb.as_str());
                let os1 = off_shadowed || off_var == Some(cb.as_str());
                for a in alts {
                    match a {
                        Alt::Con(_, vs, b) => {
                            if vs.iter().any(|v| v == binder) {
                                continue;
                            }
                            let bs2 = bs1 || vs.iter().any(|v| base_var == Some(v.as_str()));
                            let os2 = os1 || vs.iter().any(|v| off_var == Some(v.as_str()));
                            if !check(b, binder, base_var, off_var, off_lit, bs2, os2, under_lam, uses, adds) {
                                return false;
                            }
                        }
                        Alt::Lit(_, b) | Alt::Default(b) => {
                            if !check(b, binder, base_var, off_var, off_lit, bs1, os1, under_lam, uses, adds) {
                                return false;
                            }
                        }
                    }
                }
                true
            }
            Core::Con(_, args) => args
                .iter()
                .all(|a| check(a, binder, base_var, off_var, off_lit, base_shadowed, off_shadowed, under_lam, uses, adds)),
            Core::Prim(op, args) => {
                if is_byte_stride_off_addr_prim(op)
                    && args.len() >= 2
                    && matches!(&args[0], Core::Var(v) if v == binder)
                {
                    if base_shadowed || off_shadowed {
                        return false;
                    }
                    for a in &args[1..] {
                        if !check(a, binder, base_var, off_var, off_lit, base_shadowed, off_shadowed, under_lam, uses, adds) {
                            return false;
                        }
                    }
                    let idx_lit = match &args[1] {
                        Core::Lit(Lit::Int(j)) => Some(*j),
                        _ => None,
                    };
                    let needs_add = !(idx_lit == Some(0)
                        || off_lit == Some(0)
                        || (off_lit.is_some() && idx_lit.is_some()));
                    if needs_add {
                        // `read*`/`write*` are not in `is_strict_prim`, so a nested `Prim("+#", ..)`
                        // in `args[1]` would not be ANF-lifted and would allocate a thunk in STG.
                        if under_lam
                            || *adds >= 8
                            || op.starts_with("read")
                            || op.starts_with("write")
                        {
                            return false;
                        }
                        *adds += 1;
                    }
                    *uses += 1;
                    true
                } else {
                    args.iter().all(|a| {
                        check(a, binder, base_var, off_var, off_lit, base_shadowed, off_shadowed, under_lam, uses, adds)
                    })
                }
            }
        }
    }

    let mut uses = 0usize;
    let mut adds = 0usize;
    if !check(body, binder, base_var, off_var, off_lit, false, false, false, &mut uses, &mut adds)
        || uses == 0
    {
        return false;
    }

    fn rewrite(e: &mut Core, binder: &str, base: &Core, off: &Core, off_lit: Option<i64>) {
        match e {
            Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
            Core::App(f, a) => {
                rewrite(f, binder, base, off, off_lit);
                rewrite(a, binder, base, off, off_lit);
            }
            Core::Lam(p, b) => {
                if p != binder {
                    rewrite(b, binder, base, off, off_lit);
                }
            }
            Core::Let(bs, b) => {
                if !bs.iter().any(|(n, _)| n == binder) {
                    for (_, r) in bs.iter_mut() {
                        rewrite(r, binder, base, off, off_lit);
                    }
                    rewrite(b, binder, base, off, off_lit);
                }
            }
            Core::Case(scrut, cb, alts) => {
                rewrite(scrut, binder, base, off, off_lit);
                if cb == binder {
                    return;
                }
                for a in alts {
                    match a {
                        Alt::Con(_, vs, b) => {
                            if !vs.iter().any(|v| v == binder) {
                                rewrite(b, binder, base, off, off_lit);
                            }
                        }
                        Alt::Lit(_, b) | Alt::Default(b) => rewrite(b, binder, base, off, off_lit),
                    }
                }
            }
            Core::Con(_, args) => {
                for a in args {
                    rewrite(a, binder, base, off, off_lit);
                }
            }
            Core::Prim(op, args) => {
                if is_byte_stride_off_addr_prim(op)
                    && args.len() >= 2
                    && matches!(&args[0], Core::Var(v) if v == binder)
                {
                    for a in &mut args[1..] {
                        rewrite(a, binder, base, off, off_lit);
                    }
                    args[0] = base.clone();
                    match (&args[1], off_lit) {
                        (Core::Lit(Lit::Int(0)), _) => {
                            args[1] = off.clone();
                        }
                        (_, Some(0)) => {}
                        (Core::Lit(Lit::Int(j)), Some(o)) => {
                            args[1] = Core::Lit(Lit::Int(o.wrapping_add(*j)));
                        }
                        _ => {
                            let idx = take(&mut args[1]);
                            args[1] = Core::Prim("+#".to_string(), vec![off.clone(), idx]);
                        }
                    }
                } else {
                    for a in args {
                        rewrite(a, binder, base, off, off_lit);
                    }
                }
            }
        }
    }

    let Core::Case(s, binder, mut alts) = take(c) else { unreachable!() };
    let Core::Prim(_, mut args) = *s else { unreachable!() };
    let off = args.pop().expect("two args");
    let base = args.pop().expect("two args");
    let Some(Alt::Default(mut body)) = alts.pop() else { unreachable!() };
    rewrite(&mut body, &binder, &base, &off, off_lit);
    *c = body;
    true
}

/// A variable or a number or character literal: passed and substituted as it is.
fn is_atom(c: &Core) -> bool {
    matches!(c, Core::Var(_) | Core::Lit(Lit::Int(_) | Lit::Char(_) | Lit::Double(_)))
}

fn take(c: &mut Core) -> Core {
    std::mem::replace(c, Core::Fail(String::new()))
}

fn alt_body(a: Alt) -> Core {
    match a {
        Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => b,
    }
}

/// The leading parameters of an expression, and what is under them.
fn lambdas(e: &Core) -> (usize, &Core) {
    let mut n = 0;
    let mut cur = e;
    while let Core::Lam(_, b) = cur {
        n += 1;
        cur = b;
    }
    (n, cur)
}

/// The number of nodes of an expression, counting up to `limit`.
fn size(e: &Core, limit: usize) -> usize {
    fn go(e: &Core, n: &mut usize, limit: usize) {
        *n += 1;
        if *n > limit {
            return;
        }
        match e {
            Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
            Core::App(f, a) => {
                go(f, n, limit);
                go(a, n, limit);
            }
            Core::Lam(_, b) => go(b, n, limit),
            Core::Let(binds, body) => {
                binds.iter().for_each(|(_, r)| go(r, n, limit));
                go(body, n, limit);
            }
            Core::Case(s, _, alts) => {
                go(s, n, limit);
                alts.iter().for_each(|a| match a {
                    Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => go(b, n, limit),
                });
            }
            Core::Con(_, args) | Core::Prim(_, args) => args.iter().for_each(|a| go(a, n, limit)),
        }
    }
    let mut n = 0;
    go(e, &mut n, limit);
    n
}

/// Like `size`, but counts cold unconditionally diverging subtrees (`error`, `raise#`, `Fail`)
/// as a single node so bounds-check error messages do not prevent inlining small hot loops.
fn hot_size(e: &Core, limit: usize) -> usize {
    fn go(e: &Core, n: &mut usize, limit: usize) {
        *n += 1;
        if *n > limit || is_bottom_expr(e) {
            return;
        }
        match e {
            Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
            Core::App(f, a) => {
                go(f, n, limit);
                go(a, n, limit);
            }
            Core::Lam(_, b) => go(b, n, limit),
            Core::Let(binds, body) => {
                binds.iter().for_each(|(_, r)| go(r, n, limit));
                go(body, n, limit);
            }
            Core::Case(s, _, alts) => {
                go(s, n, limit);
                alts.iter().for_each(|a| match a {
                    Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => go(b, n, limit),
                });
            }
            Core::Con(_, args) | Core::Prim(_, args) => args.iter().for_each(|a| go(a, n, limit)),
        }
    }
    let mut n = 0;
    go(e, &mut n, limit);
    n
}

/// Whether a variable occurs in an expression (shadowing ignored: a conservative answer).
fn mentions(e: &Core, x: &str) -> bool {
    match e {
        Core::Var(v) => v == x,
        Core::Lit(_) | Core::Fail(_) => false,
        Core::App(f, a) => mentions(f, x) || mentions(a, x),
        Core::Lam(_, b) => mentions(b, x),
        Core::Let(binds, body) => binds.iter().any(|(_, r)| mentions(r, x)) || mentions(body, x),
        Core::Case(s, _, alts) => {
            mentions(s, x)
                || alts.iter().any(|a| match a {
                    Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => mentions(b, x),
                })
        }
        Core::Con(_, args) | Core::Prim(_, args) => args.iter().any(|a| mentions(a, x)),
    }
}

/// Replaces the occurrences of a (uniquely bound) local by an atom.
fn subst(c: &mut Core, x: &str, by: &Core) {
    match c {
        Core::Var(v) => {
            if v == x {
                *c = by.clone();
            }
        }
        Core::Lit(_) | Core::Fail(_) => {}
        Core::App(f, a) => {
            subst(f, x, by);
            subst(a, x, by);
        }
        Core::Lam(_, b) => subst(b, x, by),
        Core::Let(binds, body) => {
            binds.iter_mut().for_each(|(_, r)| subst(r, x, by));
            subst(body, x, by);
        }
        Core::Case(s, _, alts) => {
            subst(s, x, by);
            for a in alts {
                match a {
                    Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => subst(b, x, by),
                }
            }
        }
        Core::Con(_, args) | Core::Prim(_, args) => args.iter_mut().for_each(|a| subst(a, x, by)),
    }
}

/// Renames every binder of a closed expression (with unique binders) by adding a suffix, and
/// its occurrences with it.
fn freshen(c: &mut Core, suffix: &str, map: &mut HashMap<String, String>) {
    let rename = |x: &mut String, map: &mut HashMap<String, String>| {
        let new = format!("{x}{suffix}");
        map.insert(x.clone(), new.clone());
        *x = new;
    };
    match c {
        Core::Var(v) => {
            if let Some(n) = map.get(v.as_str()) {
                *v = n.clone();
            }
        }
        Core::Lit(_) | Core::Fail(_) => {}
        Core::App(f, a) => {
            freshen(f, suffix, map);
            freshen(a, suffix, map);
        }
        Core::Lam(x, b) => {
            rename(x, map);
            freshen(b, suffix, map);
        }
        Core::Let(binds, body) => {
            for (x, _) in binds.iter_mut() {
                rename(x, map);
            }
            binds.iter_mut().for_each(|(_, r)| freshen(r, suffix, map));
            freshen(body, suffix, map);
        }
        Core::Case(s, b, alts) => {
            freshen(s, suffix, map);
            rename(b, map);
            for a in alts {
                match a {
                    Alt::Con(_, vars, body) => {
                        vars.iter_mut().for_each(|v| rename(v, map));
                        freshen(body, suffix, map);
                    }
                    Alt::Lit(_, body) | Alt::Default(body) => freshen(body, suffix, map),
                }
            }
        }
        Core::Con(_, args) | Core::Prim(_, args) => args.iter_mut().for_each(|a| freshen(a, suffix, map)),
    }
}

trait GlobalLookup {
    fn contains_global(&self, name: &str) -> bool;
}

impl GlobalLookup for HashSet<String> {
    #[inline]
    fn contains_global(&self, name: &str) -> bool {
        self.contains(name)
    }
}

impl GlobalLookup for HashSet<&str> {
    #[inline]
    fn contains_global(&self, name: &str) -> bool {
        self.contains(name)
    }
}

impl<V> GlobalLookup for HashMap<&str, V> {
    #[inline]
    fn contains_global(&self, name: &str) -> bool {
        self.contains_key(name)
    }
}

/// Renames binders apart: a binder whose name was already bound in the body (or is a global)
/// gets a fresh name in its scope. `env` maps the names renamed in the current scope.
fn uniquify<G: GlobalLookup>(
    c: &mut Core,
    globals: &G,
    seen: &mut HashSet<String>,
    env: &mut HashMap<String, String>,
    fresh: &mut u64,
) {
    // Binds a name: answers the previous mapping, to restore at the end of the scope.
    fn bind<G: GlobalLookup>(
        x: &mut String,
        globals: &G,
        seen: &mut HashSet<String>,
        env: &mut HashMap<String, String>,
        fresh: &mut u64,
    ) -> (String, Option<String>) {
        let old = x.clone();
        let prev = if globals.contains_global(x.as_str()) || !seen.insert(x.clone()) {
            *fresh += 1;
            let new = format!("{x}~u{fresh}");
            seen.insert(new.clone());
            *x = new.clone();
            env.insert(old.clone(), new)
        } else {
            env.remove(&old)
        };
        (old, prev)
    }
    fn restore(env: &mut HashMap<String, String>, saved: Vec<(String, Option<String>)>) {
        for (old, prev) in saved.into_iter().rev() {
            match prev {
                Some(p) => env.insert(old, p),
                None => env.remove(&old),
            };
        }
    }
    match c {
        Core::Var(v) => {
            if let Some(n) = env.get(v.as_str()) {
                *v = n.clone();
            }
        }
        Core::Lit(_) | Core::Fail(_) => {}
        Core::App(f, a) => {
            uniquify(f, globals, seen, env, fresh);
            uniquify(a, globals, seen, env, fresh);
        }
        Core::Lam(x, b) => {
            let saved = vec![bind(x, globals, seen, env, fresh)];
            uniquify(b, globals, seen, env, fresh);
            restore(env, saved);
        }
        Core::Let(binds, body) => {
            let saved: Vec<_> = binds.iter_mut().map(|(x, _)| bind(x, globals, seen, env, fresh)).collect();
            binds.iter_mut().for_each(|(_, r)| uniquify(r, globals, seen, env, fresh));
            uniquify(body, globals, seen, env, fresh);
            restore(env, saved);
        }
        Core::Case(s, b, alts) => {
            uniquify(s, globals, seen, env, fresh);
            let saved = vec![bind(b, globals, seen, env, fresh)];
            for a in alts.iter_mut() {
                match a {
                    Alt::Con(_, vars, body) => {
                        let inner: Vec<_> = vars.iter_mut().map(|v| bind(v, globals, seen, env, fresh)).collect();
                        uniquify(body, globals, seen, env, fresh);
                        restore(env, inner);
                    }
                    Alt::Lit(_, body) | Alt::Default(body) => uniquify(body, globals, seen, env, fresh),
                }
            }
            restore(env, saved);
        }
        Core::Con(_, args) | Core::Prim(_, args) => args.iter_mut().for_each(|a| uniquify(a, globals, seen, env, fresh)),
    }
}

#[derive(Default)]
struct Occ {
    count: u32,
    ext_count: u32,
    under_lambda: bool,
    recursive: bool,
    scrutinised: bool,
}

fn unique_binders<'a, G: GlobalLookup>(c: &'a Core, globals: &G, names: &mut HashSet<&'a str>) -> bool {
    fn bind<'a, G: GlobalLookup>(name: &'a str, globals: &G, names: &mut HashSet<&'a str>) -> bool {
        !globals.contains_global(name) && names.insert(name)
    }
    match c {
        Core::Var(_) | Core::Lit(_) | Core::Fail(_) => true,
        Core::App(f, a) => unique_binders(f, globals, names) && unique_binders(a, globals, names),
        Core::Lam(name, body) => bind(name, globals, names) && unique_binders(body, globals, names),
        Core::Let(bindings, body) => {
            bindings.iter().all(|(name, _)| bind(name, globals, names))
                && bindings.iter().all(|(_, rhs)| unique_binders(rhs, globals, names))
                && unique_binders(body, globals, names)
        }
        Core::Case(scrut, binder, alts) => {
            unique_binders(scrut, globals, names)
                && bind(binder, globals, names)
                && alts.iter().all(|alt| match alt {
                    Alt::Con(_, vars, body) => {
                        vars.iter().all(|v| bind(v, globals, names)) && unique_binders(body, globals, names)
                    }
                    Alt::Lit(_, body) | Alt::Default(body) => unique_binders(body, globals, names),
                })
        }
        Core::Con(_, args) | Core::Prim(_, args) => args.iter().all(|a| unique_binders(a, globals, names)),
    }
}

/// Counts the uses of each let-bound local. `depth` maps a let-bound name in scope to the lambda
/// depth of its binding, whether its own RHS is being walked (for `recursive`), and whether any
/// RHS in its `Let` group is being walked (for `ext_count`, which detects dead recursive groups).
fn occurrences(c: &Core, lam: i32, depth: &mut HashMap<String, (i32, bool, bool)>, occ: &mut HashMap<String, Occ>) {
    match c {
        Core::Var(v) => {
            if let Some(&(d, in_own_rhs, in_group_rhs)) = depth.get(v) {
                let o = occ.entry(v.clone()).or_default();
                o.count += 1;
                if !in_group_rhs {
                    o.ext_count += 1;
                }
                o.under_lambda |= lam > d;
                o.recursive |= in_own_rhs;
            }
        }
        Core::Lit(_) | Core::Fail(_) => {}
        Core::App(f, a) => {
            occurrences(f, lam, depth, occ);
            occurrences(a, lam, depth, occ);
        }
        Core::Lam(_, b) => occurrences(b, lam + 1, depth, occ),
        Core::Let(bindings, body) => {
            for (name, _) in bindings {
                depth.insert(name.clone(), (lam, false, true));
                occ.entry(name.clone()).or_default();
            }
            for (name, rhs) in bindings {
                depth.insert(name.clone(), (lam, true, true));
                occurrences(rhs, lam, depth, occ);
                depth.insert(name.clone(), (lam, false, true));
            }
            for (name, _) in bindings {
                depth.insert(name.clone(), (lam, false, false));
            }
            occurrences(body, lam, depth, occ);
            // If no binder in this Let group is referenced anywhere in `body`, the entire group
            // (including self-recursive or mutually recursive bindings) is unreachable and dead.
            if bindings.iter().all(|(name, _)| occ.get(name).is_none_or(|o| o.ext_count == 0)) {
                for (name, _) in bindings {
                    if let Some(o) = occ.get_mut(name) {
                        o.count = 0;
                    }
                }
            }
        }
        Core::Case(s, _, alts) => {
            if let Core::Var(v) = &**s {
                if alts.iter().any(|a| matches!(a, Alt::Con(..))) && depth.contains_key(v) {
                    occ.entry(v.clone()).or_default().scrutinised = true;
                }
            }
            occurrences(s, lam, depth, occ);
            for a in alts {
                match a {
                    Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => occurrences(b, lam, depth, occ),
                }
            }
        }
        Core::Con(_, args) | Core::Prim(_, args) => args.iter().for_each(|a| occurrences(a, lam, depth, occ)),
    }
}

/// Strictness of global functions, and calls by value: a parameter is strict when every
/// alternative of the function's body that returns evaluates it. A pattern-match failure is
/// bottom (it constrains nothing, as GHC takes `patError`), so an argument may be evaluated
/// before a call that would fail; calls of functions that raise count as evaluating nothing.
/// The analysis starts with every parameter strict and weakens to a fixpoint. A saturated
/// call's non-atomic argument for a strict parameter is then evaluated before the call
/// (`case a as v of _ -> f .. v ..`) instead of being allocated as a thunk.
/// Answers the bindings it changed.
fn call_by_value(binds: &mut [TopBind]) -> HashSet<String> {
    let mut strict: HashMap<String, Vec<bool>> = HashMap::default();
    let mut worklist: VecDeque<usize> = VecDeque::new();
    let mut in_queue: Vec<bool> = vec![false; binds.len()];
    for (idx, b) in binds.iter().enumerate() {
        let (n, _) = lambdas(&b.body);
        if n > 0 {
            strict.insert(b.name.clone(), vec![true; n]);
            worklist.push_back(idx);
            in_queue[idx] = true;
        }
    }
    // Reverse dependency map: callee name -> binding indices that call/mention it inside their body.
    fn collect_strict_deps<'a>(
        e: &'a Core,
        strict: &HashMap<String, Vec<bool>>,
        out: &mut HashSet<&'a str>,
    ) {
        match e {
            Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
            Core::App(..) => {
                let mut cur = e;
                while let Core::App(f, a) = cur {
                    collect_strict_deps(a, strict, out);
                    cur = f;
                }
                match cur {
                    Core::Var(f) => {
                        if strict.contains_key(f.as_str()) {
                            out.insert(f.as_str());
                        }
                    }
                    other => collect_strict_deps(other, strict, out),
                }
            }
            Core::Lam(_, b) => collect_strict_deps(b, strict, out),
            Core::Let(bs, b) => {
                for (_, r) in bs {
                    collect_strict_deps(r, strict, out);
                }
                collect_strict_deps(b, strict, out);
            }
            Core::Case(s, _, alts) => {
                collect_strict_deps(s, strict, out);
                for a in alts {
                    let (Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b)) = a;
                    collect_strict_deps(b, strict, out);
                }
            }
            Core::Con(_, args) | Core::Prim(_, args) => {
                for a in args {
                    collect_strict_deps(a, strict, out);
                }
            }
        }
    }
    let mut callers: HashMap<&str, Vec<usize>> = HashMap::default();
    for (idx, b) in binds.iter().enumerate() {
        if !in_queue[idx] {
            continue;
        }
        let (_, body) = lambdas(&b.body);
        let mut deps = HashSet::default();
        collect_strict_deps(body, &strict, &mut deps);
        for callee in deps {
            callers.entry(callee).or_default().push(idx);
        }
    }
    // Marks only weaken, so this ends; stopping early would keep unproven marks.
    while let Some(idx) = worklist.pop_front() {
        in_queue[idx] = false;
        let b = &binds[idx];
        let Some(old) = strict.get(&b.name) else { continue };
        let mut params = Vec::new();
        let mut cur = &b.body;
        while let Core::Lam(x, inner) = cur {
            params.push(x.as_str());
            cur = inner;
        }
        let forced = forced(cur, &strict);
        let new: Vec<bool> = params.iter().zip(old).map(|(p, o)| *o && forced.contains(*p)).collect();
        if &new != old {
            strict.insert(b.name.clone(), new);
            if let Some(cs) = callers.get(b.name.as_str()) {
                for &caller_idx in cs {
                    if !in_queue[caller_idx] {
                        in_queue[caller_idx] = true;
                        worklist.push_back(caller_idx);
                    }
                }
            }
        }
    }
    strict.retain(|_, s| s.iter().any(|x| *x));
    let mut fresh = FRESH.load(std::sync::atomic::Ordering::Relaxed);
    let mut changed = HashSet::default();
    for b in binds.iter_mut() {
        // The body's local functions (this relies on its binders being unique, as `uniquify`
        // makes them; a function name bound twice, or named like a global, is left out): their strictness, with the globals', to a fixpoint.
        let mut locals = Vec::new();
        local_functions(&b.body, &mut locals);
        let mut count: HashMap<&str, usize> = HashMap::default();
        for (x, _) in &locals {
            *count.entry(x).or_default() += 1;
        }
        locals.retain(|(x, _)| count[x] == 1 && !strict.contains_key(*x));
        let names: Vec<String> = locals.iter().map(|(x, _)| x.to_string()).collect();
        for (x, r) in &locals {
            strict.insert(x.to_string(), vec![true; params(r).0.len()]);
        }
        loop {
            let mut changed = false;
            for (x, r) in &locals {
                let (ps, body) = params(r);
                let forced = forced(body, &strict);
                let old = &strict[*x];
                let new: Vec<bool> = ps.iter().zip(old).map(|(p, o)| *o && forced.contains(*p)).collect();
                if &new != old {
                    strict.insert(x.to_string(), new);
                    changed = true;
                }
            }
            if !changed {
                break;
            }
        }
        for x in &names {
            if !strict[x].iter().any(|s| *s) {
                strict.remove(x);
            }
        }
        let before = fresh;
        by_value(&mut b.body, &strict, &mut fresh);
        if fresh != before {
            changed.insert(b.name.clone());
        }
        for x in &names {
            strict.remove(x);
        }
    }
    FRESH.store(fresh, std::sync::atomic::Ordering::Relaxed);
    changed
}

#[derive(Clone)]
enum CallbackDemand {
    Unseen,
    Strict(Vec<bool>),
    Unknown,
}

impl CallbackDemand {
    fn merge(&mut self, incoming: &Self) -> bool {
        match (&mut *self, incoming) {
            (_, Self::Unseen) | (Self::Unknown, _) => false,
            (Self::Strict(old), Self::Strict(new)) if old.len() == new.len() => {
                let mut changed = false;
                for (old, &new) in old.iter_mut().zip(new) {
                    changed |= *old && !new;
                    *old &= new;
                }
                changed
            }
            (Self::Unseen, _) => {
                *self = incoming.clone();
                true
            }
            _ => {
                *self = Self::Unknown;
                true
            }
        }
    }
}

/// After native lambda lifting, captured callbacks are explicit parameters. If every caller
/// supplies a function strict in an argument, evaluate that argument at the indirect call site.
/// A partial application tells us about its captured prefix. Its remaining arguments, and all
/// arguments of an escaping or runtime entry function, must be treated as unknown.
pub(crate) fn evaluate_strict_callback_args(binds: &mut [TopBind]) {
    let globals: HashSet<_> = binds.iter().map(|b| b.name.clone()).collect();
    let indexes: HashMap<_, _> = binds.iter().enumerate().map(|(i, b)| (b.name.as_str(), i)).collect();
    let unique: Vec<_> = binds
        .iter()
        .map(|b| unique_binders(&b.body, &globals, &mut HashSet::default()))
        .collect();
    let demand: Vec<_> = binds
        .iter()
        .zip(&unique)
        .map(|(b, &unique)| {
            let (ps, body) = params(&b.body);
            if unique && !ps.is_empty() {
                let forced = forced(body, &HashMap::default());
                CallbackDemand::Strict(ps.iter().map(|p| forced.contains(*p)).collect())
            } else {
                CallbackDemand::Unknown
            }
        })
        .collect();
    let mut incoming: Vec<Vec<_>> = binds
        .iter()
        .map(|b| {
            let initial = if is_external_entry(&b.name) {
                CallbackDemand::Unknown
            } else {
                CallbackDemand::Unseen
            };
            vec![initial; lambdas(&b.body).0]
        })
        .collect();
    let mut forwards = Vec::new();

    for (caller, b) in binds.iter().enumerate() {
        let (ps, body) = params(&b.body);
        let parameters: HashMap<_, _> = ps.iter().enumerate().map(|(i, &p)| (p, i)).collect();
        // Visit each complete application once; a bare variable occurrence is a call with an
        // empty known prefix for the purpose of collecting unknown inputs.
        let mut pending = vec![body];
        while let Some(e) = pending.pop() {
            match e {
                Core::Var(_) | Core::App(..) => {
                    let mut head = e;
                    let mut args = Vec::new();
                    while let Core::App(f, a) = head {
                        args.push(a.as_ref());
                        head = f;
                    }
                    if let Core::Var(f) = head {
                        if let Some(&callee) = indexes.get(f.as_str()) {
                            // On a body with shadowed binders, conservative unknown inputs
                            // are enough. Even spurious references to globals only lose facts.
                            let mut args = args.iter().rev();
                            for (i, slot) in incoming[callee].iter_mut().enumerate() {
                                if let Some(Core::Var(v)) = args.next() {
                                    if unique[caller] {
                                        if let Some(&j) = parameters.get(v.as_str()) {
                                            forwards.push(((caller, j), (callee, i)));
                                            continue;
                                        }
                                        if let Some(&target) = indexes.get(v.as_str()) {
                                            slot.merge(&demand[target]);
                                            continue;
                                        }
                                    }
                                }
                                slot.merge(&CallbackDemand::Unknown);
                            }
                        }
                    } else {
                        pending.push(head);
                    }
                    pending.extend(args);
                }
                Core::Lam(_, body) => pending.push(body),
                Core::Let(bs, body) => {
                    pending.extend(bs.iter().map(|(_, r)| r));
                    pending.push(body);
                }
                Core::Case(s, _, alts) => {
                    pending.push(s);
                    pending.extend(alts.iter().map(|a| match a {
                        Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => b,
                    }));
                }
                Core::Con(_, args) | Core::Prim(_, args) => pending.extend(args),
                Core::Lit(_) | Core::Fail(_) => {}
            }
        }
    }
    loop {
        let mut changed = false;
        for &((caller, from), (callee, to)) in &forwards {
            if (caller, from) != (callee, to) {
                let demand = incoming[caller][from].clone();
                changed |= incoming[callee][to].merge(&demand);
            }
        }
        if !changed {
            break;
        }
    }
    let mut fresh = FRESH.load(std::sync::atomic::Ordering::Relaxed);
    for ((b, unique), incoming) in binds.iter_mut().zip(unique).zip(incoming) {
        if !unique {
            continue;
        }
        let (ps, _) = params(&b.body);
        let strict: HashMap<_, _> = ps
            .into_iter()
            .zip(incoming)
            .filter_map(|(p, demand)| match demand {
                CallbackDemand::Strict(flags) if flags.iter().any(|&s| s) => Some((p.to_string(), flags)),
                _ => None,
            })
            .collect();
        if !strict.is_empty() {
            by_value(&mut b.body, &strict, &mut fresh);
        }
    }
    FRESH.store(fresh, std::sync::atomic::Ordering::Relaxed);
    let strict_cons = LAST_STRICT_CONS
        .lock()
        .ok()
        .and_then(|g| g.clone())
        .unwrap_or_else(|| extract_strict_cons(binds));
    hoist_double_operands(binds, &strict_cons);
}

/// Pre-evaluates operands of inline `Double#` primitives outside an enclosing `case Prim(...) of`
/// so `native::strict_ops::evaluate_double_operands` does not wrap the `Prim` in a nested `Case`
/// (which would break raw `Double#` slot binding and emit heap `DOUBLE` boxes + join points).
/// Also reuses already-evaluated `case v as b of _ -> ...` binders for `Double#` operands.
fn hoist_double_operands(binds: &mut [TopBind], strict_cons: &HashMap<String, Vec<bool>>) {
    fn is_double_strict_prim(p: &str) -> bool {
        matches!(
            p,
            "+##"
                | "-##"
                | "*##"
                | "/##"
                | "==##"
                | "/=##"
                | "<##"
                | "<=##"
                | ">##"
                | ">=##"
                | "sqrtDouble#"
                | "negateDouble#"
                | "fabsDouble#"
        )
    }

    struct HoistCx<'a> {
        fresh: u64,
        strict: &'a HashMap<String, Vec<bool>>,
        /// Variables known to `native::strict_ops::evaluate_double_operands` as already in WHNF
        /// (case binders and strict constructor pattern variables in the current top-level bind).
        evaluated: HashSet<String>,
        /// Map from an already-evaluated variable `v` to its in-scope `Case` binder `b`
        /// (from an enclosing `case v as b of ...`).
        eval_alias: HashMap<String, String>,
    }

    impl HoistCx<'_> {
        fn remove_shadowed(&mut self, name: &str) -> (bool, Option<String>, Vec<(String, String)>) {
            let was_eval = self.evaluated.remove(name);
            let old_key = self.eval_alias.remove(name);
            let mut old_vals = Vec::new();
            self.eval_alias.retain(|k, v| {
                if v == name {
                    old_vals.push((k.clone(), v.clone()));
                    false
                } else {
                    true
                }
            });
            (was_eval, old_key, old_vals)
        }

        fn restore_shadowed(
            &mut self,
            name: &str,
            was_eval: bool,
            old_key: Option<String>,
            old_vals: Vec<(String, String)>,
        ) {
            if was_eval {
                self.evaluated.insert(name.to_string());
            } else {
                self.evaluated.remove(name);
            }
            if let Some(v) = old_key {
                self.eval_alias.insert(name.to_string(), v);
            } else {
                self.eval_alias.remove(name);
            }
            for (k, v) in old_vals {
                self.eval_alias.insert(k, v);
            }
        }

        fn expr(&mut self, c: &mut Core) {
            match c {
                Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
                Core::App(f, a) => {
                    self.expr(f);
                    self.expr(a);
                }
                Core::Lam(p, body) => {
                    let saved = self.remove_shadowed(p);
                    self.expr(body);
                    self.restore_shadowed(p, saved.0, saved.1, saved.2);
                }
                Core::Let(bs, body) => {
                    let mut saved = Vec::with_capacity(bs.len());
                    for (n, _) in bs.iter() {
                        saved.push((n.clone(), self.remove_shadowed(n)));
                    }
                    for (_, rhs) in bs.iter_mut() {
                        self.expr(rhs);
                    }
                    self.expr(body);
                    for (n, (we, ok, ov)) in saved.into_iter().rev() {
                        self.restore_shadowed(&n, we, ok, ov);
                    }
                }
                Core::Case(scrut, binder, alts) => {
                    let is_dbl_prim =
                        matches!(&**scrut, Core::Prim(p, _) if is_double_strict_prim(p));
                    let mut wraps: Vec<(String, String)> = Vec::new();
                    if is_dbl_prim {
                        if let Core::Prim(_, args) = scrut.as_mut() {
                            for a in args.iter_mut() {
                                self.expr(a);
                            }
                            for a in args.iter_mut() {
                                let Core::Var(v) = a else { continue };
                                if let Some((_, nb)) = wraps.iter().find(|(w, _)| w == v) {
                                    *v = nb.clone();
                                    continue;
                                }
                                if self.evaluated.contains(v.as_str()) {
                                    continue;
                                }
                                if let Some(b) = self.eval_alias.get(v.as_str()) {
                                    if self.evaluated.contains(b.as_str()) {
                                        *v = b.clone();
                                        continue;
                                    }
                                }
                                self.fresh += 1;
                                let nb = format!("{v}~dov{}", self.fresh);
                                wraps.push((v.clone(), nb.clone()));
                                *v = nb;
                            }
                        }
                    } else {
                        self.expr(scrut);
                    }

                    // Record hoisted wrappers and the case binder while traversing alternatives.
                    let mut wrap_saved: Vec<(String, Option<String>, String)> = Vec::new();
                    for (orig_v, nb) in &wraps {
                        self.evaluated.insert(nb.clone());
                        let prev = self.eval_alias.insert(orig_v.clone(), nb.clone());
                        wrap_saved.push((orig_v.clone(), prev, nb.clone()));
                    }

                    let scrut_var = match scrut.as_ref() {
                        Core::Var(v) if !binder.is_empty() && v != binder => Some(v.clone()),
                        _ => None,
                    };
                    let b_saved = self.remove_shadowed(binder);
                    let b_added = if !binder.is_empty() {
                        self.evaluated.insert(binder.clone())
                    } else {
                        false
                    };
                    let scrut_alias_prev = scrut_var
                        .as_ref()
                        .map(|v| (v.clone(), self.eval_alias.insert(v.clone(), binder.clone())));

                    for alt in alts.iter_mut() {
                        match alt {
                            Alt::Con(con, vars, body) => {
                                let mut vsaved = Vec::with_capacity(vars.len());
                                for v in vars.iter() {
                                    vsaved.push((v.clone(), self.remove_shadowed(v)));
                                }
                                if let Some(flags) = self.strict.get(con.as_str()) {
                                    for (v, &f) in vars.iter().zip(flags) {
                                        if f {
                                            self.evaluated.insert(v.clone());
                                        }
                                    }
                                }
                                self.expr(body);
                                for (v, (we, ok, ov)) in vsaved.into_iter().rev() {
                                    self.restore_shadowed(&v, we, ok, ov);
                                }
                            }
                            Alt::Lit(_, body) | Alt::Default(body) => self.expr(body),
                        }
                    }

                    if let Some((v, prev)) = scrut_alias_prev {
                        if let Some(p) = prev {
                            self.eval_alias.insert(v, p);
                        } else {
                            self.eval_alias.remove(&v);
                        }
                    }
                    if b_added {
                        self.evaluated.remove(binder.as_str());
                    }
                    self.restore_shadowed(binder, b_saved.0, b_saved.1, b_saved.2);
                    for (orig_v, prev, nb) in wrap_saved.into_iter().rev() {
                        self.evaluated.remove(&nb);
                        if let Some(p) = prev {
                            self.eval_alias.insert(orig_v, p);
                        } else {
                            self.eval_alias.remove(&orig_v);
                        }
                    }

                    if !wraps.is_empty() {
                        let mut out = std::mem::replace(c, Core::Fail(String::new()));
                        for (v, nb) in wraps.into_iter().rev() {
                            out = Core::Case(Box::new(Core::Var(v)), nb, vec![Alt::Default(out)]);
                        }
                        *c = out;
                    }
                }
                Core::Con(_, args) => args.iter_mut().for_each(|a| self.expr(a)),
                Core::Prim(name, args) => {
                    for a in args.iter_mut() {
                        self.expr(a);
                    }
                    if is_double_strict_prim(name) {
                        for a in args.iter_mut() {
                            let Core::Var(v) = a else { continue };
                            if !self.evaluated.contains(v.as_str()) {
                                if let Some(b) = self.eval_alias.get(v.as_str()) {
                                    if self.evaluated.contains(b.as_str()) {
                                        *v = b.clone();
                                    }
                                }
                            }
                        }
                    }
                }
            }
        }
    }

    let mut fresh = FRESH.load(std::sync::atomic::Ordering::Relaxed);
    for b in binds.iter_mut() {
        let mut cx = HoistCx {
            fresh,
            strict: strict_cons,
            evaluated: HashSet::default(),
            eval_alias: HashMap::default(),
        };
        cx.expr(&mut b.body);
        fresh = cx.fresh;
    }
    FRESH.store(fresh, std::sync::atomic::Ordering::Relaxed);
}

/// Bindings referenced directly by the runtime or program entry (must not assume closed-world callers).
fn is_external_entry(name: &str) -> bool {
    name == "Main.main"
        || name == crate::core::MAIN_ENTRY
        || name == "hsc$main"
        || name == "GHC.Internal.TopHandler.runMainIO"
        || name == "GHC.Internal.TopHandler.flushStdHandles"
        || name == "GHC.Internal.Base.thenIO"
        || name == "GHC.Internal.Exception.Type.displayException"
        || crate::native::RTS_GLOBALS.contains(&name)
        || crate::core::foreign_export(name).is_some()
}

/// Whole-program caller-strict product-result analysis.
///
/// Finds non-escaping top-level functions `f` (`arity > 0`) whose every non-bottom tail path
/// returns the same constructor `C` of arity `1 <= m <= 4` (directly or via tail calls to peer
/// functions), computes via greatest fixed point which fields `i` of `C` are certainly evaluated
/// by every caller of `f`, and wraps non-WHNF arguments in those field positions in
/// `case arg as sf of _ -> C ... sf ...` so inner thunks are evaluated before returning `C`.
fn caller_strict_result_fields(
    binds: &mut [TopBind],
    strict_cons: &HashMap<String, Vec<bool>>,
) -> HashSet<String> {
    let direct: HashMap<&str, &Core> = binds.iter().map(|b| (b.name.as_str(), &b.body)).collect();
    let global_arities: HashMap<String, usize> = binds
        .iter()
        .filter_map(|b| {
            let (n, _) = lambdas(&b.body);
            (n > 0).then(|| (b.name.clone(), n))
        })
        .collect();

    // Top-level bindings guaranteed to already be in WHNF.
    let mut whnf_globals: HashSet<String> = HashSet::default();
    for b in binds.iter() {
        let mut cur = &b.body;
        for _ in 0..8 {
            match cur {
                Core::Var(v) => match direct.get(v.as_str()) {
                    Some(next) if v != &b.name => cur = next,
                    _ => break,
                },
                Core::Lit(_) | Core::Con(..) | Core::Lam(..) => {
                    whnf_globals.insert(b.name.clone());
                    break;
                }
                Core::App(..) => {
                    let mut n = 0usize;
                    let mut all_atom = true;
                    let mut h = cur;
                    while let Core::App(f, a) = h {
                        if !is_atom(a) {
                            all_atom = false;
                            break;
                        }
                        n += 1;
                        h = f;
                    }
                    if all_atom
                        && matches!(h, Core::Var(g) if global_arities.get(g.as_str()).is_some_and(|&a| a > n))
                    {
                        whnf_globals.insert(b.name.clone());
                    }
                    break;
                }
                _ => break,
            }
        }
    }

    // Greatest fixed point of top-level bindings whose evaluation cannot perform IO side effects
    // (no effectful primops and no calls to unknown/effectful functions). Used only to avoid the
    // conservative IO hack on `case pureFn args of (x, s) -> ...`.
    let is_pure_prim = |p: &str| {
        is_strict_prim(p)
            || matches!(p, "seq" | "lazy" | "oneShot" | "inline" | "noinline" | "raise#")
    };
    let global_idx: HashMap<&str, usize> = binds.iter().enumerate().map(|(i, b)| (b.name.as_str(), i)).collect();
    #[allow(clippy::too_many_arguments)]
    fn scan_purity<'a>(
        e: &'a Core,
        global_idx: &HashMap<&str, usize>,
        local_lams: &mut HashSet<&'a str>,
        shadowed: &mut HashMap<&'a str, usize>,
        is_pure_prim: &impl Fn(&str) -> bool,
        deps: &mut Vec<usize>,
    ) -> bool {
        match e {
            Core::Lit(_) | Core::Fail(_) => true,
            Core::Var(v) => {
                if shadowed.get(v.as_str()).copied().unwrap_or(0) > 0 {
                    true
                } else {
                    if let Some(&idx) = global_idx.get(v.as_str()) {
                        deps.push(idx);
                    }
                    true
                }
            }
            Core::Lam(p, b) => {
                *shadowed.entry(p.as_str()).or_default() += 1;
                let ok = scan_purity(b, global_idx, local_lams, shadowed, is_pure_prim, deps);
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
                            local_lams.contains(v.as_str())
                        } else if is_diverging_error_call(v, nargs) {
                            true
                        } else if let Some(&idx) = global_idx.get(v.as_str()) {
                            deps.push(idx);
                            true
                        } else {
                            false
                        }
                    }
                    Core::Lam(..) => scan_purity(head, global_idx, local_lams, shadowed, is_pure_prim, deps),
                    _ => false,
                };
                if !head_ok {
                    return false;
                }
                let mut cur = e;
                while let Core::App(f, a) = cur {
                    if !scan_purity(a, global_idx, local_lams, shadowed, is_pure_prim, deps) {
                        return false;
                    }
                    cur = f;
                }
                true
            }
            Core::Let(bs, body) => {
                let mut saved_lams: Vec<(&'a str, bool)> = Vec::with_capacity(bs.len());
                for (n, rhs) in bs {
                    *shadowed.entry(n.as_str()).or_default() += 1;
                    let was_lam = local_lams.contains(n.as_str());
                    saved_lams.push((n.as_str(), was_lam));
                    if lambdas(rhs).0 > 0 {
                        local_lams.insert(n.as_str());
                    } else {
                        local_lams.remove(n.as_str());
                    }
                }
                let ok = bs
                    .iter()
                    .all(|(_, r)| scan_purity(r, global_idx, local_lams, shadowed, is_pure_prim, deps))
                    && scan_purity(body, global_idx, local_lams, shadowed, is_pure_prim, deps);
                for (n, was_lam) in saved_lams.into_iter().rev() {
                    if was_lam {
                        local_lams.insert(n);
                    } else {
                        local_lams.remove(n);
                    }
                    *shadowed.get_mut(n).unwrap() -= 1;
                }
                ok
            }
            Core::Case(s, b, alts) => {
                if !scan_purity(s, global_idx, local_lams, shadowed, is_pure_prim, deps) {
                    return false;
                }
                *shadowed.entry(b.as_str()).or_default() += 1;
                let b_was_lam = local_lams.remove(b.as_str());
                let ok = alts.iter().all(|alt| match alt {
                    Alt::Con(_, vars, rhs) => {
                        let mut saved_vars: Vec<(&'a str, bool)> = Vec::with_capacity(vars.len());
                        for v in vars {
                            *shadowed.entry(v.as_str()).or_default() += 1;
                            saved_vars.push((v.as_str(), local_lams.remove(v.as_str())));
                        }
                        let r = scan_purity(rhs, global_idx, local_lams, shadowed, is_pure_prim, deps);
                        for (v, was_lam) in saved_vars.into_iter().rev() {
                            if was_lam {
                                local_lams.insert(v);
                            }
                            *shadowed.get_mut(v).unwrap() -= 1;
                        }
                        r
                    }
                    Alt::Lit(_, rhs) | Alt::Default(rhs) => {
                        scan_purity(rhs, global_idx, local_lams, shadowed, is_pure_prim, deps)
                    }
                });
                if b_was_lam {
                    local_lams.insert(b.as_str());
                }
                *shadowed.get_mut(b.as_str()).unwrap() -= 1;
                ok
            }
            Core::Con(_, args) => args
                .iter()
                .all(|a| scan_purity(a, global_idx, local_lams, shadowed, is_pure_prim, deps)),
            Core::Prim(p, args) => {
                is_pure_prim(p)
                    && args
                        .iter()
                        .all(|a| scan_purity(a, global_idx, local_lams, shadowed, is_pure_prim, deps))
            }
        }
    }
    let mut is_pure: Vec<bool> = vec![false; binds.len()];
    let mut rev_deps: Vec<Vec<usize>> = vec![Vec::new(); binds.len()];
    let mut impure_queue: VecDeque<usize> = VecDeque::new();
    let mut local_lams = HashSet::default();
    let mut shadowed = HashMap::default();
    let mut deps = Vec::new();
    for (idx, b) in binds.iter().enumerate() {
        if is_rule_binding(&b.name) {
            impure_queue.push_back(idx);
            continue;
        }
        local_lams.clear();
        shadowed.clear();
        deps.clear();
        if scan_purity(&b.body, &global_idx, &mut local_lams, &mut shadowed, &is_pure_prim, &mut deps) {
            is_pure[idx] = true;
            deps.sort_unstable();
            deps.dedup();
            for &callee in &deps {
                rev_deps[callee].push(idx);
            }
        } else {
            impure_queue.push_back(idx);
        }
    }
    while let Some(u) = impure_queue.pop_front() {
        for &caller in &rev_deps[u] {
            if is_pure[caller] {
                is_pure[caller] = false;
                impure_queue.push_back(caller);
            }
        }
    }
    let pure_globals: HashSet<String> = binds
        .iter()
        .enumerate()
        .filter(|(i, _)| is_pure[*i])
        .map(|(_, b)| b.name.clone())
        .collect();

    // Non-escaping top-level candidate functions (arity > 0, called only saturated at exact arity).
    let mut cands: HashMap<String, usize> = HashMap::default();
    for b in binds.iter() {
        if is_rule_binding(&b.name) || is_external_entry(&b.name) {
            continue;
        }
        let (n, _) = lambdas(&b.body);
        if n > 0 {
            cands.insert(b.name.clone(), n);
        }
    }
    let mut escaped: HashSet<String> = HashSet::default();
    let mut calls: HashMap<String, usize> = HashMap::default();
    fn scan_escapes(
        e: &Core,
        cands: &HashMap<String, usize>,
        escaped: &mut HashSet<String>,
        calls: &mut HashMap<String, usize>,
        shadowed: &mut HashMap<String, usize>,
    ) {
        match e {
            Core::Var(v) => {
                if shadowed.get(v.as_str()).copied().unwrap_or(0) == 0 && cands.contains_key(v.as_str()) {
                    escaped.insert(v.clone());
                }
            }
            Core::Lit(_) | Core::Fail(_) => {}
            Core::App(..) => {
                let mut args = Vec::new();
                let mut head = e;
                while let Core::App(f, a) = head {
                    args.push(&**a);
                    head = f;
                }
                match head {
                    Core::Var(v) => {
                        if shadowed.get(v.as_str()).copied().unwrap_or(0) == 0 {
                            if let Some(&arity) = cands.get(v.as_str()) {
                                if args.len() == arity {
                                    *calls.entry(v.clone()).or_default() += 1;
                                } else {
                                    escaped.insert(v.clone());
                                }
                            }
                        }
                    }
                    other => scan_escapes(other, cands, escaped, calls, shadowed),
                }
                for a in args {
                    scan_escapes(a, cands, escaped, calls, shadowed);
                }
            }
            Core::Lam(p, b) => {
                *shadowed.entry(p.clone()).or_default() += 1;
                scan_escapes(b, cands, escaped, calls, shadowed);
                *shadowed.get_mut(p.as_str()).unwrap() -= 1;
            }
            Core::Let(bs, body) => {
                for (n, _) in bs {
                    *shadowed.entry(n.clone()).or_default() += 1;
                }
                for (_, r) in bs {
                    scan_escapes(r, cands, escaped, calls, shadowed);
                }
                scan_escapes(body, cands, escaped, calls, shadowed);
                for (n, _) in bs {
                    *shadowed.get_mut(n.as_str()).unwrap() -= 1;
                }
            }
            Core::Case(s, b, alts) => {
                scan_escapes(s, cands, escaped, calls, shadowed);
                *shadowed.entry(b.clone()).or_default() += 1;
                for alt in alts {
                    match alt {
                        Alt::Con(_, vars, rhs) => {
                            for v in vars {
                                *shadowed.entry(v.clone()).or_default() += 1;
                            }
                            scan_escapes(rhs, cands, escaped, calls, shadowed);
                            for v in vars {
                                *shadowed.get_mut(v.as_str()).unwrap() -= 1;
                            }
                        }
                        Alt::Lit(_, rhs) | Alt::Default(rhs) => {
                            scan_escapes(rhs, cands, escaped, calls, shadowed);
                        }
                    }
                }
                *shadowed.get_mut(b.as_str()).unwrap() -= 1;
            }
            Core::Con(_, args) | Core::Prim(_, args) => {
                for a in args {
                    scan_escapes(a, cands, escaped, calls, shadowed);
                }
            }
        }
    }
    for b in binds.iter() {
        if is_rule_binding(&b.name) {
            continue;
        }
        let mut shadowed = HashMap::default();
        scan_escapes(&b.body, &cands, &mut escaped, &mut calls, &mut shadowed);
    }
    cands.retain(|k, _| !escaped.contains(k) && calls.get(k).copied().unwrap_or(0) > 0);
    if cands.is_empty() {
        return HashSet::default();
    }

    // Collect tail exits of each non-escaping candidate to find those returning a single
    // constructor `(con, m)` with `1 <= m <= 4` on every non-bottom path.
    enum TailExit {
        Con(String, usize),
        Call(String),
    }
    fn collect_exits(
        e: &Core,
        cands: &HashMap<String, usize>,
        shadowed: &mut HashMap<String, usize>,
        out: &mut Vec<TailExit>,
    ) -> bool {
        match e {
            Core::Fail(_) => true,
            Core::Prim(p, args) if p == "raise#" && args.len() == 1 => true,
            Core::Con(con, args) if !args.is_empty() && args.len() <= 4 => {
                out.push(TailExit::Con(con.clone(), args.len()));
                true
            }
            Core::App(..) => {
                let mut nargs = 0usize;
                let mut head = e;
                while let Core::App(f, _) = head {
                    nargs += 1;
                    head = f;
                }
                match head {
                    Core::Fail(_) => true,
                    Core::Prim(p, args) if p == "raise#" && args.len() == 1 => true,
                    Core::Var(v) if shadowed.get(v.as_str()).copied().unwrap_or(0) == 0 => {
                        if is_diverging_error_call(v, nargs) {
                            true
                        } else if cands.get(v.as_str()).is_some_and(|&ar| ar == nargs) {
                            out.push(TailExit::Call(v.clone()));
                            true
                        } else {
                            false
                        }
                    }
                    _ => false,
                }
            }
            Core::Prim(p, args) if p == "seq" && args.len() == 2 => {
                collect_exits(&args[1], cands, shadowed, out)
            }
            Core::Prim(p, args)
                if matches!(p.as_str(), "lazy" | "oneShot" | "inline" | "noinline")
                    && args.len() == 1 =>
            {
                collect_exits(&args[0], cands, shadowed, out)
            }
            Core::Let(bs, body) => {
                for (n, _) in bs {
                    *shadowed.entry(n.clone()).or_default() += 1;
                }
                let ok = collect_exits(body, cands, shadowed, out);
                for (n, _) in bs {
                    *shadowed.get_mut(n.as_str()).unwrap() -= 1;
                }
                ok
            }
            Core::Case(_, b, alts) => {
                *shadowed.entry(b.clone()).or_default() += 1;
                let ok = alts.iter().all(|alt| match alt {
                    Alt::Con(_, vars, rhs) => {
                        for v in vars {
                            *shadowed.entry(v.clone()).or_default() += 1;
                        }
                        let r = collect_exits(rhs, cands, shadowed, out);
                        for v in vars {
                            *shadowed.get_mut(v.as_str()).unwrap() -= 1;
                        }
                        r
                    }
                    Alt::Lit(_, rhs) | Alt::Default(rhs) => collect_exits(rhs, cands, shadowed, out),
                });
                *shadowed.get_mut(b.as_str()).unwrap() -= 1;
                ok
            }
            _ => false,
        }
    }

    let mut fn_exits: HashMap<String, Vec<TailExit>> = HashMap::default();
    let mut ret_con: HashMap<String, Option<(String, usize)>> = HashMap::default();
    for b in binds.iter() {
        let Some(&ar) = cands.get(&b.name) else { continue };
        let mut cur = &b.body;
        let mut shadowed = HashMap::default();
        for _ in 0..ar {
            if let Core::Lam(p, inner) = cur {
                *shadowed.entry(p.clone()).or_default() += 1;
                cur = inner;
            }
        }
        let mut exits = Vec::new();
        if !collect_exits(cur, &cands, &mut shadowed, &mut exits) {
            continue;
        }
        let mut shape: Option<(String, usize)> = None;
        let mut conflict = false;
        for ex in &exits {
            if let TailExit::Con(con, m) = ex {
                match &shape {
                    None => shape = Some((con.clone(), *m)),
                    Some((c0, m0)) if c0 == con && *m0 == *m => {}
                    _ => {
                        conflict = true;
                        break;
                    }
                }
            }
        }
        if !conflict && !exits.is_empty() {
            fn_exits.insert(b.name.clone(), exits);
            ret_con.insert(b.name.clone(), shape);
        }
    }
    loop {
        let mut changed = false;
        let keys: Vec<String> = ret_con.keys().cloned().collect();
        for f in keys {
            let Some(mut shape) = ret_con.get(&f).cloned() else { continue };
            let mut bad = false;
            for ex in &fn_exits[&f] {
                if let TailExit::Call(g) = ex {
                    let Some(g_shape) = ret_con.get(g) else {
                        bad = true;
                        break;
                    };
                    if let Some(gs) = g_shape {
                        match &shape {
                            None => {
                                shape = Some(gs.clone());
                                changed = true;
                            }
                            Some(s) if s == gs => {}
                            _ => {
                                bad = true;
                                break;
                            }
                        }
                    }
                }
            }
            if bad {
                ret_con.remove(&f);
                changed = true;
            } else {
                ret_con.insert(f, shape);
            }
        }
        if !changed {
            break;
        }
    }
    let ret_con: HashMap<String, (String, usize)> = ret_con
        .into_iter()
        .filter_map(|(k, v)| v.map(|s| (k, s)))
        .collect();
    if ret_con.is_empty() {
        return HashSet::default();
    }

    // Strict parameters of top-level functions (2 rounds of `forced_d`).
    let mut global_strict: HashMap<String, Vec<bool>> = HashMap::default();
    for _ in 0..2 {
        let mut next = HashMap::default();
        for b in binds.iter() {
            if is_rule_binding(&b.name) {
                continue;
            }
            let mut params = Vec::new();
            let mut cur = &b.body;
            while let Core::Lam(p, inner) = cur {
                params.push(p.as_str());
                cur = inner;
            }
            if params.is_empty() {
                continue;
            }
            let f = forced(cur, &global_strict);
            let flags: Vec<bool> = params.iter().map(|p| f.contains(*p)).collect();
            if flags.iter().any(|&x| x) {
                next.insert(b.name.clone(), flags);
            }
        }
        global_strict = next;
    }

    // Pure-aware demand analysis that also knows local `let`-bound function strictness and
    // demanded fields of an enclosing candidate function's tail constructor.
    #[allow(clippy::too_many_arguments)]
    fn demanded_vars(
        e: &Core,
        tail_fn: Option<&str>,
        ret_con: &HashMap<String, (String, usize)>,
        strict_fields: &HashMap<String, Vec<bool>>,
        global_strict: &HashMap<String, Vec<bool>>,
        local_strict: &HashMap<String, Vec<bool>>,
        pure_globals: &HashSet<String>,
        local_pure: &HashSet<String>,
    ) -> (HashSet<String>, bool) {
        let mut out = HashSet::default();
        let mut fails = false;
        match e {
            Core::Var(v) => {
                out.insert(v.clone());
            }
            Core::Fail(_) => fails = true,
            Core::Lit(_) | Core::Lam(..) => {}
            Core::Con(con, args) => {
                if let Some(g) = tail_fn {
                    if let Some((g_con, g_m)) = ret_con.get(g) {
                        if con == g_con && args.len() == *g_m {
                            if let Some(sf) = strict_fields.get(g) {
                                for (a, &is_s) in args.iter().zip(sf) {
                                    if is_s {
                                        let (d, fa) = demanded_vars(
                                            a,
                                            None,
                                            ret_con,
                                            strict_fields,
                                            global_strict,
                                            local_strict,
                                            pure_globals,
                                            local_pure,
                                        );
                                        out.extend(d);
                                        fails |= fa;
                                    }
                                }
                            }
                        }
                    }
                }
            }
            Core::App(..) => {
                let mut args = Vec::new();
                let mut head = e;
                while let Core::App(f, a) = head {
                    args.push(&**a);
                    head = f;
                }
                args.reverse();
                if let Core::Fail(_) = head {
                    fails = true;
                } else if let Core::Var(f) = head {
                    if is_diverging_error_call(f, args.len()) {
                        fails = true;
                    } else {
                        out.insert(f.clone());
                        let s_opt = local_strict.get(f.as_str()).or_else(|| global_strict.get(f.as_str()));
                        if let Some(s) = s_opt {
                            if args.len() >= s.len() {
                                for (a, &st) in args.iter().zip(s) {
                                    if st {
                                        let (d, _) = demanded_vars(
                                            a,
                                            None,
                                            ret_con,
                                            strict_fields,
                                            global_strict,
                                            local_strict,
                                            pure_globals,
                                            local_pure,
                                        );
                                        out.extend(d);
                                    }
                                }
                            }
                        }
                    }
                }
            }
            Core::Let(bs, body) => {
                let mut next_local = local_strict.clone();
                let mut next_pure = local_pure.clone();
                for (name, rhs) in bs {
                    next_local.remove(name.as_str());
                    next_pure.remove(name.as_str());
                    let mut params = Vec::new();
                    let mut cur = rhs;
                    while let Core::Lam(p, inner) = cur {
                        params.push(p.as_str());
                        cur = inner;
                    }
                    if !params.is_empty() {
                        let f = forced(cur, global_strict);
                        let flags: Vec<bool> = params.iter().map(|p| f.contains(*p)).collect();
                        if flags.iter().any(|&x| x) {
                            next_local.insert(name.clone(), flags);
                        }
                    }
                }
                (out, fails) = demanded_vars(
                    body,
                    tail_fn,
                    ret_con,
                    strict_fields,
                    global_strict,
                    &next_local,
                    pure_globals,
                    &next_pure,
                );
                for (x, _) in bs {
                    out.remove(x);
                }
            }
            Core::Case(s, b, alts) => {
                let is_pure_scrut_call = if let Core::App(..) = &**s {
                    let mut head = &**s;
                    while let Core::App(f, _) = head {
                        head = f;
                    }
                    matches!(head, Core::Var(v) if pure_globals.contains(v.as_str()) || local_pure.contains(v.as_str()))
                } else {
                    false
                };
                let io_hack = matches!(&**s, Core::Prim(p, _) if !is_strict_prim(p))
                    || (matches!(&**s, Core::App(..))
                        && !is_pure_scrut_call
                        && alts.iter().any(|a| matches!(a, Alt::Con(k, _, _) if is_builtin_tuple(k))));
                if io_hack {
                    (out, fails) = demanded_vars(
                        s,
                        None,
                        ret_con,
                        strict_fields,
                        global_strict,
                        local_strict,
                        pure_globals,
                        local_pure,
                    );
                } else {
                    let mut common: Option<HashSet<String>> = None;
                    let mut next_local = local_strict.clone();
                    let mut next_pure = local_pure.clone();
                    next_local.remove(b.as_str());
                    next_pure.remove(b.as_str());
                    for a in alts {
                        let (vars, body): (&[String], &Core) = match a {
                            Alt::Con(_, vars, body) => (vars, body),
                            Alt::Lit(_, body) | Alt::Default(body) => (&[], body),
                        };
                        let mut alt_local = next_local.clone();
                        let mut alt_pure = next_pure.clone();
                        for v in vars {
                            alt_local.remove(v.as_str());
                            alt_pure.remove(v.as_str());
                        }
                        let (mut f, alt_fails) = demanded_vars(
                            body,
                            tail_fn,
                            ret_con,
                            strict_fields,
                            global_strict,
                            &alt_local,
                            pure_globals,
                            &alt_pure,
                        );
                        if alt_fails {
                            continue;
                        }
                        for v in vars {
                            f.remove(v);
                        }
                        common = Some(match common {
                            None => f,
                            Some(c) => c.intersection(&f).cloned().collect(),
                        });
                    }
                    fails = common.is_none() && !alts.is_empty();
                    out = common.unwrap_or_default();
                    out.remove(b);
                    let (sf, s_fails) = demanded_vars(
                        s,
                        None,
                        ret_con,
                        strict_fields,
                        global_strict,
                        local_strict,
                        pure_globals,
                        local_pure,
                    );
                    out.extend(sf);
                    fails |= s_fails;
                }
            }
            Core::Prim(p, args) if p == "seq" && args.len() == 2 => {
                let (a, fa) = demanded_vars(
                    &args[0],
                    None,
                    ret_con,
                    strict_fields,
                    global_strict,
                    local_strict,
                    pure_globals,
                    local_pure,
                );
                let (b, fb) = demanded_vars(
                    &args[1],
                    tail_fn,
                    ret_con,
                    strict_fields,
                    global_strict,
                    local_strict,
                    pure_globals,
                    local_pure,
                );
                out = a;
                out.extend(b);
                fails = fa || fb;
            }
            Core::Prim(p, args)
                if matches!(p.as_str(), "lazy" | "oneShot" | "inline" | "noinline")
                    && args.len() == 1 =>
            {
                (out, fails) = demanded_vars(
                    &args[0],
                    tail_fn,
                    ret_con,
                    strict_fields,
                    global_strict,
                    local_strict,
                    pure_globals,
                    local_pure,
                );
            }
            Core::Prim(p, args) if p == "raise#" && args.len() == 1 => {
                fails = true;
            }
            Core::Prim(p, args) if is_strict_prim(p) => {
                for a in args {
                    let (f, fa) = demanded_vars(
                        a,
                        None,
                        ret_con,
                        strict_fields,
                        global_strict,
                        local_strict,
                        pure_globals,
                        local_pure,
                    );
                    out.extend(f);
                    fails |= fa;
                }
            }
            Core::Prim(..) => {}
        }
        (out, fails)
    }

    // Identify pure top-level recursive/shallow constructor consumers: functions `h` whose body
    // immediately scrutinizes `params[param_idx]` via `Case(Var(params[param_idx]), _, alts)`,
    // recording for each matched constructor `(con, m)` which fields are unconditionally demanded
    // (`shallow`) and which are unconditionally passed recursively back to `h` at `param_idx`
    // (`deep`).
    type ConsumerEntry = (usize, usize, HashMap<(String, usize), (Vec<bool>, Vec<bool>)>);

    #[allow(clippy::too_many_arguments)]
    fn demanded_self_args(
        e: &Core,
        target_fn: &str,
        param_idx: usize,
        target_arity: usize,
        global_strict: &HashMap<String, Vec<bool>>,
        local_strict: &HashMap<String, Vec<bool>>,
        pure_globals: &HashSet<String>,
    ) -> (HashSet<String>, bool) {
        let mut out = HashSet::default();
        let mut fails = false;
        match e {
            Core::Var(_) | Core::Lit(_) | Core::Lam(..) | Core::Con(..) => {}
            Core::Fail(_) => fails = true,
            Core::App(..) => {
                let mut args = Vec::new();
                let mut head = e;
                while let Core::App(f, a) = head {
                    args.push(&**a);
                    head = f;
                }
                args.reverse();
                if let Core::Fail(_) = head {
                    fails = true;
                } else if let Core::Var(f) = head {
                    if is_diverging_error_call(f, args.len()) {
                        fails = true;
                    } else {
                        if f == target_fn && args.len() >= target_arity {
                            if let Core::Var(arg_v) = args[param_idx] {
                                out.insert(arg_v.clone());
                            }
                        }
                        let s_opt = local_strict.get(f.as_str()).or_else(|| global_strict.get(f.as_str()));
                        if let Some(s) = s_opt {
                            if args.len() >= s.len() {
                                for (a, &st) in args.iter().zip(s) {
                                    if st {
                                        let (d, _) = demanded_self_args(
                                            a,
                                            target_fn,
                                            param_idx,
                                            target_arity,
                                            global_strict,
                                            local_strict,
                                            pure_globals,
                                        );
                                        out.extend(d);
                                    }
                                }
                            }
                        }
                    }
                }
            }
            Core::Let(bs, body) => {
                if bs.iter().any(|(n, _)| n == target_fn) {
                    return (out, false);
                }
                let mut next_local = local_strict.clone();
                for (name, rhs) in bs {
                    next_local.remove(name.as_str());
                    let mut params = Vec::new();
                    let mut cur = rhs;
                    while let Core::Lam(p, inner) = cur {
                        params.push(p.as_str());
                        cur = inner;
                    }
                    if !params.is_empty() {
                        let f = forced(cur, global_strict);
                        let flags: Vec<bool> = params.iter().map(|p| f.contains(*p)).collect();
                        if flags.iter().any(|&x| x) {
                            next_local.insert(name.clone(), flags);
                        }
                    }
                }
                (out, fails) = demanded_self_args(
                    body,
                    target_fn,
                    param_idx,
                    target_arity,
                    global_strict,
                    &next_local,
                    pure_globals,
                );
                for (x, _) in bs {
                    out.remove(x);
                }
            }
            Core::Case(s, b, alts) => {
                let is_pure_scrut_call = if let Core::App(..) = &**s {
                    let mut head = &**s;
                    while let Core::App(f, _) = head {
                        head = f;
                    }
                    matches!(head, Core::Var(v) if pure_globals.contains(v.as_str()))
                } else {
                    false
                };
                let io_hack = matches!(&**s, Core::Prim(p, _) if !is_strict_prim(p))
                    || (matches!(&**s, Core::App(..))
                        && !is_pure_scrut_call
                        && alts.iter().any(|a| matches!(a, Alt::Con(k, _, _) if is_builtin_tuple(k))));
                let (sf, s_fails) = demanded_self_args(
                    s,
                    target_fn,
                    param_idx,
                    target_arity,
                    global_strict,
                    local_strict,
                    pure_globals,
                );
                if io_hack || b == target_fn {
                    return (sf, s_fails);
                }
                let mut common: Option<HashSet<String>> = None;
                let mut next_local = local_strict.clone();
                next_local.remove(b.as_str());
                for a in alts {
                    let (vars, body): (&[String], &Core) = match a {
                        Alt::Con(_, vars, body) => (vars, body),
                        Alt::Lit(_, body) | Alt::Default(body) => (&[], body),
                    };
                    let (mut f, alt_fails) = if vars.iter().any(|v| v == target_fn) {
                        (HashSet::default(), false)
                    } else {
                        let mut alt_local = next_local.clone();
                        for v in vars {
                            alt_local.remove(v.as_str());
                        }
                        demanded_self_args(
                            body,
                            target_fn,
                            param_idx,
                            target_arity,
                            global_strict,
                            &alt_local,
                            pure_globals,
                        )
                    };
                    if alt_fails {
                        continue;
                    }
                    for v in vars {
                        f.remove(v);
                    }
                    common = Some(match common {
                        None => f,
                        Some(c) => c.intersection(&f).cloned().collect(),
                    });
                }
                fails = s_fails || (common.is_none() && !alts.is_empty());
                out = common.unwrap_or_default();
                out.remove(b);
                out.extend(sf);
            }
            Core::Prim(p, args) if p == "seq" && args.len() == 2 => {
                let (a, fa) = demanded_self_args(
                    &args[0],
                    target_fn,
                    param_idx,
                    target_arity,
                    global_strict,
                    local_strict,
                    pure_globals,
                );
                let (b, fb) = demanded_self_args(
                    &args[1],
                    target_fn,
                    param_idx,
                    target_arity,
                    global_strict,
                    local_strict,
                    pure_globals,
                );
                out = a;
                out.extend(b);
                fails = fa || fb;
            }
            Core::Prim(p, args)
                if matches!(p.as_str(), "lazy" | "oneShot" | "inline" | "noinline")
                    && args.len() == 1 =>
            {
                (out, fails) = demanded_self_args(
                    &args[0],
                    target_fn,
                    param_idx,
                    target_arity,
                    global_strict,
                    local_strict,
                    pure_globals,
                );
            }
            Core::Prim(p, args) if p == "raise#" && args.len() == 1 => {
                fails = true;
            }
            Core::Prim(p, args) if is_strict_prim(p) => {
                for a in args {
                    let (f, fa) = demanded_self_args(
                        a,
                        target_fn,
                        param_idx,
                        target_arity,
                        global_strict,
                        local_strict,
                        pure_globals,
                    );
                    out.extend(f);
                    fails |= fa;
                }
            }
            Core::Prim(..) => {}
        }
        (out, fails)
    }

    let mut consumers_by_fn: HashMap<String, ConsumerEntry> = HashMap::default();
    {
        let empty_ret = HashMap::default();
        let empty_sf = HashMap::default();
        let empty_local = HashMap::default();
        let empty_pure = HashSet::default();
        for b in binds.iter() {
            if is_rule_binding(&b.name) || !pure_globals.contains(&b.name) {
                continue;
            }
            let mut params = Vec::new();
            let mut cur = &b.body;
            while let Core::Lam(p, inner) = cur {
                params.push(p.as_str());
                cur = inner;
            }
            if params.is_empty() || params.contains(&b.name.as_str()) {
                continue;
            }
            let Core::Case(scrut, binder, alts) = cur else { continue };
            let Core::Var(scrut_v) = scrut.as_ref() else { continue };
            let Some(param_idx) = params.iter().position(|&p| p == scrut_v.as_str()) else { continue };
            if params[param_idx + 1..].iter().any(|&p| p == scrut_v.as_str()) {
                continue;
            }
            let mut con_map: HashMap<(String, usize), (Vec<bool>, Vec<bool>)> = HashMap::default();
            for alt in alts {
                match alt {
                    Alt::Con(con, vars, rhs) => {
                        if vars.is_empty()
                            || vars.len() > 4
                            || con_map.contains_key(&(con.clone(), vars.len()))
                        {
                            continue;
                        }
                        let (dem, alt_fails) = demanded_vars(
                            rhs,
                            None,
                            &empty_ret,
                            &empty_sf,
                            &global_strict,
                            &empty_local,
                            &pure_globals,
                            &empty_pure,
                        );
                        if alt_fails {
                            con_map.insert(
                                (con.clone(), vars.len()),
                                (vec![true; vars.len()], vec![false; vars.len()]),
                            );
                            continue;
                        }
                        let (self_args, _) =
                            if binder == &b.name || vars.iter().any(|v| v == &b.name) {
                                (HashSet::default(), false)
                            } else {
                                demanded_self_args(
                                    rhs,
                                    &b.name,
                                    param_idx,
                                    params.len(),
                                    &global_strict,
                                    &empty_local,
                                    &pure_globals,
                                )
                            };
                        let mut shallow = vec![false; vars.len()];
                        let mut deep = vec![false; vars.len()];
                        for i in 0..vars.len() {
                            let shadowed_later = vars[i + 1..].iter().any(|v| v == &vars[i]);
                            if !shadowed_later {
                                if self_args.contains(&vars[i]) {
                                    deep[i] = true;
                                    shallow[i] = true;
                                } else if dem.contains(&vars[i]) {
                                    shallow[i] = true;
                                }
                            }
                        }
                        if shallow.iter().any(|&x| x) {
                            con_map.insert((con.clone(), vars.len()), (shallow, deep));
                        }
                    }
                    Alt::Default(_) => break,
                    Alt::Lit(..) => {}
                }
            }
            if !con_map.is_empty() {
                consumers_by_fn.insert(b.name.clone(), (params.len(), param_idx, con_map));
            }
        }
    }

    fn or_consumer_flags(
        acc: &mut Option<(Vec<bool>, Vec<bool>)>,
        other: Option<(Vec<bool>, Vec<bool>)>,
    ) {
        let Some((sh, dp)) = other else { return };
        match acc {
            None => *acc = Some((sh, dp)),
            Some((a_sh, a_dp)) => {
                for (a, b) in a_sh.iter_mut().zip(sh) {
                    *a |= b;
                }
                for (a, b) in a_dp.iter_mut().zip(dp) {
                    *a |= b;
                }
            }
        }
    }

    fn and_consumer_flags(
        a: Option<(Vec<bool>, Vec<bool>)>,
        b: Option<(Vec<bool>, Vec<bool>)>,
    ) -> Option<(Vec<bool>, Vec<bool>)> {
        let (Some((mut a_sh, mut a_dp)), Some((b_sh, b_dp))) = (a, b) else {
            return None;
        };
        for (x, y) in a_sh.iter_mut().zip(b_sh) {
            *x &= y;
        }
        for (x, y) in a_dp.iter_mut().zip(b_dp) {
            *x &= y;
        }
        if a_sh.iter().any(|&x| x) {
            Some((a_sh, a_dp))
        } else {
            None
        }
    }

    #[allow(clippy::too_many_arguments)]
    fn demanded_consumers_of_var(
        e: &Core,
        target_var: &str,
        con: &str,
        m: usize,
        consumers_by_fn: &HashMap<String, ConsumerEntry>,
        global_strict: &HashMap<String, Vec<bool>>,
        local_strict: &HashMap<String, Vec<bool>>,
        pure_globals: &HashSet<String>,
        shadowed: &mut HashMap<String, usize>,
    ) -> (Option<(Vec<bool>, Vec<bool>)>, bool) {
        let mut out: Option<(Vec<bool>, Vec<bool>)> = None;
        let mut fails = false;
        match e {
            Core::Var(_) | Core::Lit(_) | Core::Lam(..) | Core::Con(..) => {}
            Core::Fail(_) => fails = true,
            Core::App(..) => {
                let mut args = Vec::new();
                let mut head = e;
                while let Core::App(f, a) = head {
                    args.push(&**a);
                    head = f;
                }
                args.reverse();
                if let Core::Fail(_) = head {
                    fails = true;
                } else if let Core::Var(f) = head {
                    let is_global = shadowed.get(f.as_str()).copied().unwrap_or(0) == 0;
                    if is_global && is_diverging_error_call(f, args.len()) {
                        fails = true;
                    } else {
                        if is_global {
                            if let Some((arity, param_idx, con_map)) = consumers_by_fn.get(f.as_str()) {
                                if args.len() >= *arity
                                    && matches!(args[*param_idx], Core::Var(ref v) if v == target_var)
                                {
                                    if let Some((sh, dp)) = con_map.get(&(con.to_string(), m)) {
                                        or_consumer_flags(&mut out, Some((sh.clone(), dp.clone())));
                                    }
                                }
                            }
                        }
                        let s_opt = local_strict.get(f.as_str()).or_else(|| {
                            if is_global {
                                global_strict.get(f.as_str())
                            } else {
                                None
                            }
                        });
                        if let Some(s) = s_opt {
                            if args.len() >= s.len() {
                                for (a, &st) in args.iter().zip(s) {
                                    if st {
                                        let (d, _) = demanded_consumers_of_var(
                                            a,
                                            target_var,
                                            con,
                                            m,
                                            consumers_by_fn,
                                            global_strict,
                                            local_strict,
                                            pure_globals,
                                            shadowed,
                                        );
                                        or_consumer_flags(&mut out, d);
                                    }
                                }
                            }
                        }
                    }
                }
            }
            Core::Let(bs, body) => {
                if bs.iter().any(|(n, _)| n == target_var) {
                    return (None, false);
                }
                let mut next_local = local_strict.clone();
                for (name, rhs) in bs {
                    *shadowed.entry(name.clone()).or_default() += 1;
                    next_local.remove(name.as_str());
                    let mut params = Vec::new();
                    let mut cur = rhs;
                    while let Core::Lam(p, inner) = cur {
                        params.push(p.as_str());
                        cur = inner;
                    }
                    if !params.is_empty() {
                        let f = forced(cur, global_strict);
                        let flags: Vec<bool> = params.iter().map(|p| f.contains(*p)).collect();
                        if flags.iter().any(|&x| x) {
                            next_local.insert(name.clone(), flags);
                        }
                    }
                }
                (out, fails) = demanded_consumers_of_var(
                    body,
                    target_var,
                    con,
                    m,
                    consumers_by_fn,
                    global_strict,
                    &next_local,
                    pure_globals,
                    shadowed,
                );
                for (name, _) in bs {
                    *shadowed.get_mut(name.as_str()).unwrap() -= 1;
                }
            }
            Core::Case(s, b, alts) => {
                let is_pure_scrut_call = if let Core::App(..) = &**s {
                    let mut head = &**s;
                    while let Core::App(f, _) = head {
                        head = f;
                    }
                    matches!(head, Core::Var(v)
                        if shadowed.get(v.as_str()).copied().unwrap_or(0) == 0
                            && pure_globals.contains(v.as_str()))
                } else {
                    false
                };
                let io_hack = matches!(&**s, Core::Prim(p, _) if !is_strict_prim(p))
                    || (matches!(&**s, Core::App(..))
                        && !is_pure_scrut_call
                        && alts.iter().any(|a| matches!(a, Alt::Con(k, _, _) if is_builtin_tuple(k))));
                let (s_res, s_fails) = demanded_consumers_of_var(
                    s,
                    target_var,
                    con,
                    m,
                    consumers_by_fn,
                    global_strict,
                    local_strict,
                    pure_globals,
                    shadowed,
                );
                if io_hack || b == target_var {
                    return (s_res, s_fails);
                }
                *shadowed.entry(b.clone()).or_default() += 1;
                let mut next_local = local_strict.clone();
                next_local.remove(b.as_str());
                let mut common: Option<Option<(Vec<bool>, Vec<bool>)>> = None;
                for a in alts {
                    let (vars, body): (&[String], &Core) = match a {
                        Alt::Con(_, vars, body) => (vars, body),
                        Alt::Lit(_, body) | Alt::Default(body) => (&[], body),
                    };
                    let (res, alt_fails) = if vars.iter().any(|v| v == target_var) {
                        (None, false)
                    } else {
                        let mut alt_local = next_local.clone();
                        for v in vars {
                            *shadowed.entry(v.clone()).or_default() += 1;
                            alt_local.remove(v.as_str());
                        }
                        let r = demanded_consumers_of_var(
                            body,
                            target_var,
                            con,
                            m,
                            consumers_by_fn,
                            global_strict,
                            &alt_local,
                            pure_globals,
                            shadowed,
                        );
                        for v in vars {
                            *shadowed.get_mut(v.as_str()).unwrap() -= 1;
                        }
                        r
                    };
                    if alt_fails {
                        continue;
                    }
                    common = Some(match common {
                        None => res,
                        Some(c) => and_consumer_flags(c, res),
                    });
                }
                *shadowed.get_mut(b.as_str()).unwrap() -= 1;
                fails = s_fails || (common.is_none() && !alts.is_empty());
                out = common.flatten();
                or_consumer_flags(&mut out, s_res);
            }
            Core::Prim(p, args) if p == "seq" && args.len() == 2 => {
                let (a, fa) = demanded_consumers_of_var(
                    &args[0],
                    target_var,
                    con,
                    m,
                    consumers_by_fn,
                    global_strict,
                    local_strict,
                    pure_globals,
                    shadowed,
                );
                let (b, fb) = demanded_consumers_of_var(
                    &args[1],
                    target_var,
                    con,
                    m,
                    consumers_by_fn,
                    global_strict,
                    local_strict,
                    pure_globals,
                    shadowed,
                );
                out = a;
                or_consumer_flags(&mut out, b);
                fails = fa || fb;
            }
            Core::Prim(p, args)
                if matches!(p.as_str(), "lazy" | "oneShot" | "inline" | "noinline")
                    && args.len() == 1 =>
            {
                (out, fails) = demanded_consumers_of_var(
                    &args[0],
                    target_var,
                    con,
                    m,
                    consumers_by_fn,
                    global_strict,
                    local_strict,
                    pure_globals,
                    shadowed,
                );
            }
            Core::Prim(p, args) if p == "raise#" && args.len() == 1 => {
                fails = true;
            }
            Core::Prim(p, args) if is_strict_prim(p) => {
                for a in args {
                    let (d, fa) = demanded_consumers_of_var(
                        a,
                        target_var,
                        con,
                        m,
                        consumers_by_fn,
                        global_strict,
                        local_strict,
                        pure_globals,
                        shadowed,
                    );
                    or_consumer_flags(&mut out, d);
                    fails |= fa;
                }
            }
            Core::Prim(..) => {}
        }
        (out, fails)
    }

    // Greatest fixed point for `strict_fields` and `deep_strict_fields`: start assuming all fields
    // of each candidate are strictly demanded by callers (and deeply demanded for pure functions),
    // then clear any field not demanded at any call site.
    let mut strict_fields: HashMap<String, Vec<bool>> = ret_con
        .iter()
        .map(|(f, (_, m))| (f.clone(), vec![true; *m]))
        .collect();
    let mut deep_strict_fields: HashMap<String, Vec<bool>> = ret_con
        .iter()
        .map(|(f, (_, m))| (f.clone(), vec![pure_globals.contains(f); *m]))
        .collect();

    struct RefineCx<'a> {
        cands: &'a HashMap<String, usize>,
        ret_con: &'a HashMap<String, (String, usize)>,
        global_strict: &'a HashMap<String, Vec<bool>>,
        pure_globals: &'a HashSet<String>,
        consumers_by_fn: &'a HashMap<String, ConsumerEntry>,
    }

    #[allow(clippy::too_many_arguments)]
    fn refine_call_sites(
        e: &Core,
        tail_fn: Option<&str>,
        cx: &RefineCx<'_>,
        local_strict: &HashMap<String, Vec<bool>>,
        shadowed: &mut HashMap<String, usize>,
        strict_fields: &mut HashMap<String, Vec<bool>>,
        deep_strict_fields: &mut HashMap<String, Vec<bool>>,
        changed: &mut bool,
    ) {
        match e {
            Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
            Core::Case(scrut, binder, alts) => {
                let mut handled_scrut = false;
                if let Core::App(..) = &**scrut {
                    let mut args = Vec::new();
                    let mut head = &**scrut;
                    while let Core::App(f, a) = head {
                        args.push(&**a);
                        head = f;
                    }
                    if let Core::Var(f) = head {
                        if shadowed.get(f.as_str()).copied().unwrap_or(0) == 0
                            && cx.ret_con.contains_key(f.as_str())
                            && cx.cands.get(f.as_str()).is_some_and(|&ar| ar == args.len())
                        {
                            handled_scrut = true;
                            for a in args {
                                refine_call_sites(
                                    a,
                                    None,
                                    cx,
                                    local_strict,
                                    shadowed,
                                    strict_fields,
                                    deep_strict_fields,
                                    changed,
                                );
                            }
                            let (con, m) = &cx.ret_con[f.as_str()];
                            let mut next_local = local_strict.clone();
                            next_local.remove(binder.as_str());
                            let mut keep = strict_fields[f.as_str()].clone();
                            let mut keep_deep = deep_strict_fields[f.as_str()].clone();
                            *shadowed.entry(binder.clone()).or_default() += 1;
                            for alt in alts {
                                match alt {
                                    Alt::Con(c, vars, rhs) if c == con && vars.len() == *m => {
                                        let mut alt_local = next_local.clone();
                                        for v in vars {
                                            alt_local.remove(v.as_str());
                                        }
                                        let (dem, alt_fails) = demanded_vars(
                                            rhs,
                                            tail_fn,
                                            cx.ret_con,
                                            strict_fields,
                                            cx.global_strict,
                                            &alt_local,
                                            cx.pure_globals,
                                            &HashSet::default(),
                                        );
                                        if !alt_fails {
                                            for i in 0..*m {
                                                let shadowed_later = vars[i + 1..].iter().any(|v| v == &vars[i]);
                                                if shadowed_later || !dem.contains(&vars[i]) {
                                                    keep[i] = false;
                                                }
                                                keep_deep[i] = false;
                                            }
                                        }
                                    }
                                    Alt::Default(rhs) => {
                                        if !is_bottom_expr(rhs) {
                                            let (cons_res, alt_fails) = demanded_consumers_of_var(
                                                rhs,
                                                binder,
                                                con,
                                                *m,
                                                cx.consumers_by_fn,
                                                cx.global_strict,
                                                &next_local,
                                                cx.pure_globals,
                                                shadowed,
                                            );
                                            if !alt_fails {
                                                match cons_res {
                                                    Some((sh, dp)) => {
                                                        for i in 0..*m {
                                                            keep[i] &= sh[i];
                                                            keep_deep[i] &= dp[i];
                                                        }
                                                    }
                                                    None => {
                                                        keep.fill(false);
                                                        keep_deep.fill(false);
                                                    }
                                                }
                                            }
                                        }
                                    }
                                    Alt::Con(_, _, rhs) | Alt::Lit(_, rhs) => {
                                        if !is_bottom_expr(rhs) {
                                            keep.fill(false);
                                            keep_deep.fill(false);
                                        }
                                    }
                                }
                            }
                            *shadowed.get_mut(binder.as_str()).unwrap() -= 1;
                            if let Some(cur) = strict_fields.get_mut(f.as_str()) {
                                for (c, k) in cur.iter_mut().zip(keep) {
                                    if *c && !k {
                                        *c = false;
                                        *changed = true;
                                    }
                                }
                            }
                            if let Some(cur) = deep_strict_fields.get_mut(f.as_str()) {
                                for (c, k) in cur.iter_mut().zip(keep_deep) {
                                    if *c && !k {
                                        *c = false;
                                        *changed = true;
                                    }
                                }
                            }
                        }
                    }
                }
                if !handled_scrut {
                    refine_call_sites(
                        scrut,
                        None,
                        cx,
                        local_strict,
                        shadowed,
                        strict_fields,
                        deep_strict_fields,
                        changed,
                    );
                }
                *shadowed.entry(binder.clone()).or_default() += 1;
                let mut next_local = local_strict.clone();
                next_local.remove(binder.as_str());
                for alt in alts {
                    match alt {
                        Alt::Con(_, vars, rhs) => {
                            let mut alt_local = next_local.clone();
                            for v in vars {
                                *shadowed.entry(v.clone()).or_default() += 1;
                                alt_local.remove(v.as_str());
                            }
                            refine_call_sites(
                                rhs,
                                tail_fn,
                                cx,
                                &alt_local,
                                shadowed,
                                strict_fields,
                                deep_strict_fields,
                                changed,
                            );
                            for v in vars {
                                *shadowed.get_mut(v.as_str()).unwrap() -= 1;
                            }
                        }
                        Alt::Lit(_, rhs) | Alt::Default(rhs) => {
                            refine_call_sites(
                                rhs,
                                tail_fn,
                                cx,
                                &next_local,
                                shadowed,
                                strict_fields,
                                deep_strict_fields,
                                changed,
                            );
                        }
                    }
                }
                *shadowed.get_mut(binder.as_str()).unwrap() -= 1;
            }
            Core::App(..) => {
                let mut args = Vec::new();
                let mut head = e;
                while let Core::App(f, a) = head {
                    args.push(&**a);
                    head = f;
                }
                match head {
                    Core::Var(f)
                        if shadowed.get(f.as_str()).copied().unwrap_or(0) == 0
                            && cx.ret_con.contains_key(f.as_str()) =>
                    {
                        let same_tail = tail_fn.filter(|g| {
                            cx.cands.get(f.as_str()).is_some_and(|&ar| ar == args.len())
                                && cx.ret_con.get(*g) == cx.ret_con.get(f.as_str())
                        });
                        let inherited = same_tail.and_then(|g| strict_fields.get(g).cloned());
                        let inherited_deep = same_tail.and_then(|g| deep_strict_fields.get(g).cloned());
                        if let Some(cur) = strict_fields.get_mut(f.as_str()) {
                            match inherited {
                                Some(inh) => {
                                    for (c, k) in cur.iter_mut().zip(inh) {
                                        if *c && !k {
                                            *c = false;
                                            *changed = true;
                                        }
                                    }
                                }
                                None => {
                                    for c in cur.iter_mut() {
                                        if *c {
                                            *c = false;
                                            *changed = true;
                                        }
                                    }
                                }
                            }
                        }
                        if let Some(cur) = deep_strict_fields.get_mut(f.as_str()) {
                            match inherited_deep {
                                Some(inh) => {
                                    for (c, k) in cur.iter_mut().zip(inh) {
                                        if *c && !k {
                                            *c = false;
                                            *changed = true;
                                        }
                                    }
                                }
                                None => {
                                    for c in cur.iter_mut() {
                                        if *c {
                                            *c = false;
                                            *changed = true;
                                        }
                                    }
                                }
                            }
                        }
                    }
                    other => refine_call_sites(
                        other,
                        None,
                        cx,
                        local_strict,
                        shadowed,
                        strict_fields,
                        deep_strict_fields,
                        changed,
                    ),
                }
                for a in args {
                    refine_call_sites(
                        a,
                        None,
                        cx,
                        local_strict,
                        shadowed,
                        strict_fields,
                        deep_strict_fields,
                        changed,
                    );
                }
            }
            Core::Lam(p, body) => {
                *shadowed.entry(p.clone()).or_default() += 1;
                let mut next_local = local_strict.clone();
                next_local.remove(p.as_str());
                refine_call_sites(
                    body,
                    None,
                    cx,
                    &next_local,
                    shadowed,
                    strict_fields,
                    deep_strict_fields,
                    changed,
                );
                *shadowed.get_mut(p.as_str()).unwrap() -= 1;
            }
            Core::Let(bs, body) => {
                let mut next_local = local_strict.clone();
                for (n, rhs) in bs {
                    *shadowed.entry(n.clone()).or_default() += 1;
                    next_local.remove(n.as_str());
                    let mut params = Vec::new();
                    let mut cur = rhs;
                    while let Core::Lam(p, inner) = cur {
                        params.push(p.as_str());
                        cur = inner;
                    }
                    if !params.is_empty() {
                        let f = forced(cur, cx.global_strict);
                        let flags: Vec<bool> = params.iter().map(|p| f.contains(*p)).collect();
                        if flags.iter().any(|&x| x) {
                            next_local.insert(n.clone(), flags);
                        }
                    }
                }
                for (_, r) in bs {
                    refine_call_sites(
                        r,
                        None,
                        cx,
                        &next_local,
                        shadowed,
                        strict_fields,
                        deep_strict_fields,
                        changed,
                    );
                }
                refine_call_sites(
                    body,
                    tail_fn,
                    cx,
                    &next_local,
                    shadowed,
                    strict_fields,
                    deep_strict_fields,
                    changed,
                );
                for (n, _) in bs {
                    *shadowed.get_mut(n.as_str()).unwrap() -= 1;
                }
            }
            Core::Prim(p, args) if p == "seq" && args.len() == 2 => {
                refine_call_sites(
                    &args[0],
                    None,
                    cx,
                    local_strict,
                    shadowed,
                    strict_fields,
                    deep_strict_fields,
                    changed,
                );
                refine_call_sites(
                    &args[1],
                    tail_fn,
                    cx,
                    local_strict,
                    shadowed,
                    strict_fields,
                    deep_strict_fields,
                    changed,
                );
            }
            Core::Prim(p, args)
                if matches!(p.as_str(), "lazy" | "oneShot" | "inline" | "noinline")
                    && args.len() == 1 =>
            {
                refine_call_sites(
                    &args[0],
                    tail_fn,
                    cx,
                    local_strict,
                    shadowed,
                    strict_fields,
                    deep_strict_fields,
                    changed,
                );
            }
            Core::Con(con, args) => {
                let matching_tail = tail_fn.filter(|g| {
                    cx.pure_globals.contains(*g)
                        && cx
                            .ret_con
                            .get(*g)
                            .is_some_and(|(gc, gm)| gc == con && *gm == args.len())
                });
                for (k, a) in args.iter().enumerate() {
                    let field_tail = matching_tail.filter(|g| {
                        deep_strict_fields
                            .get(*g)
                            .and_then(|d| d.get(k))
                            .copied()
                            .unwrap_or(false)
                    });
                    refine_call_sites(
                        a,
                        field_tail,
                        cx,
                        local_strict,
                        shadowed,
                        strict_fields,
                        deep_strict_fields,
                        changed,
                    );
                }
            }
            Core::Prim(_, args) => {
                for a in args {
                    refine_call_sites(
                        a,
                        None,
                        cx,
                        local_strict,
                        shadowed,
                        strict_fields,
                        deep_strict_fields,
                        changed,
                    );
                }
            }
        }
    }

    let refine_cx = RefineCx {
        cands: &cands,
        ret_con: &ret_con,
        global_strict: &global_strict,
        pure_globals: &pure_globals,
        consumers_by_fn: &consumers_by_fn,
    };

    loop {
        let mut changed = false;
        for b in binds.iter() {
            if is_rule_binding(&b.name) {
                continue;
            }
            let mut shadowed = HashMap::default();
            if let Some(&ar) = cands.get(&b.name).filter(|_| ret_con.contains_key(&b.name)) {
                let mut cur = &b.body;
                for _ in 0..ar {
                    if let Core::Lam(p, inner) = cur {
                        *shadowed.entry(p.clone()).or_default() += 1;
                        cur = inner;
                    }
                }
                refine_call_sites(
                    cur,
                    Some(&b.name),
                    &refine_cx,
                    &HashMap::default(),
                    &mut shadowed,
                    &mut strict_fields,
                    &mut deep_strict_fields,
                    &mut changed,
                );
            } else {
                refine_call_sites(
                    &b.body,
                    None,
                    &refine_cx,
                    &HashMap::default(),
                    &mut shadowed,
                    &mut strict_fields,
                    &mut deep_strict_fields,
                    &mut changed,
                );
            }
        }
        if !changed {
            break;
        }
    }

    strict_fields.retain(|_, flags| flags.iter().any(|&x| x));
    if strict_fields.is_empty() {
        return HashSet::default();
    }

    // Rewrite every tail `Core::Con(con, args)` in each winning candidate so each caller-strict
    // field `i` not already known WHNF is evaluated via `case arg as sf of _ -> Con(...)`.
    #[allow(clippy::too_many_arguments)]
    fn rewrite_tail(
        e: &mut Core,
        target_con: &str,
        flags: &[bool],
        strict_cons: &HashMap<String, Vec<bool>>,
        whnf_globals: &HashSet<String>,
        global_arities: &HashMap<String, usize>,
        eval_vars: &mut HashSet<String>,
        shadowed: &mut HashMap<String, usize>,
        fresh: &mut u64,
        modified: &mut bool,
    ) {
        let is_whnf = |arg: &Core, eval_vars: &HashSet<String>, shadowed: &HashMap<String, usize>| match arg {
            Core::Lit(_) | Core::Con(..) | Core::Lam(..) => true,
            Core::Var(v) => {
                if shadowed.get(v.as_str()).copied().unwrap_or(0) > 0 {
                    eval_vars.contains(v.as_str())
                } else {
                    whnf_globals.contains(v.as_str())
                }
            }
            Core::App(..) => {
                let mut n = 0usize;
                let mut h = arg;
                while let Core::App(f, a) = h {
                    if !is_atom(a) {
                        return false;
                    }
                    n += 1;
                    h = f;
                }
                matches!(h, Core::Var(g) if shadowed.get(g.as_str()).copied().unwrap_or(0) == 0
                    && global_arities.get(g.as_str()).is_some_and(|&a| a > n))
            }
            _ => false,
        };
        match e {
            Core::Con(con, args) if con == target_con && args.len() == flags.len() => {
                let mut cases: Vec<(String, Core)> = Vec::new();
                for (i, (&is_strict, arg)) in flags.iter().zip(args.iter_mut()).enumerate() {
                    let _ = i;
                    if is_strict && !is_whnf(arg, eval_vars, shadowed) {
                        *fresh += 1;
                        let name = format!("sf~{}", *fresh);
                        let orig = std::mem::replace(arg, Core::Var(name.clone()));
                        cases.push((name, orig));
                    }
                }
                if !cases.is_empty() {
                    *modified = true;
                    let mut wrapped = std::mem::replace(e, Core::Fail(String::new()));
                    for (name, orig) in cases.into_iter().rev() {
                        wrapped = Core::Case(Box::new(orig), name, vec![Alt::Default(wrapped)]);
                    }
                    *e = wrapped;
                }
            }
            Core::Let(bs, body) => {
                let mut saved_eval = Vec::with_capacity(bs.len());
                for (n, rhs) in bs.iter() {
                    *shadowed.entry(n.clone()).or_default() += 1;
                    let was = eval_vars.contains(n.as_str());
                    saved_eval.push((n.clone(), was));
                    if matches!(rhs, Core::Lam(..) | Core::Lit(_)) {
                        eval_vars.insert(n.clone());
                    } else {
                        eval_vars.remove(n.as_str());
                    }
                }
                rewrite_tail(
                    body,
                    target_con,
                    flags,
                    strict_cons,
                    whnf_globals,
                    global_arities,
                    eval_vars,
                    shadowed,
                    fresh,
                    modified,
                );
                for (n, was) in saved_eval {
                    *shadowed.get_mut(n.as_str()).unwrap() -= 1;
                    if was {
                        eval_vars.insert(n);
                    } else {
                        eval_vars.remove(&n);
                    }
                }
            }
            Core::Case(scrut, binder, alts) => {
                let scrut_var = match scrut.as_ref() {
                    Core::Var(v) => Some(v.clone()),
                    _ => None,
                };
                let scrut_was = scrut_var.as_ref().map(|v| eval_vars.contains(v.as_str()));
                if let Some(v) = &scrut_var {
                    eval_vars.insert(v.clone());
                }
                *shadowed.entry(binder.clone()).or_default() += 1;
                let binder_was = eval_vars.insert(binder.clone());
                for alt in alts {
                    match alt {
                        Alt::Con(c, vars, rhs) => {
                            let sflags = strict_cons.get(c.as_str());
                            let mut saved = Vec::with_capacity(vars.len());
                            for (i, v) in vars.iter().enumerate() {
                                *shadowed.entry(v.clone()).or_default() += 1;
                                let was = eval_vars.contains(v.as_str());
                                saved.push((v.clone(), was));
                                if sflags.and_then(|fs| fs.get(i)).copied().unwrap_or(false) {
                                    eval_vars.insert(v.clone());
                                } else {
                                    eval_vars.remove(v.as_str());
                                }
                            }
                            rewrite_tail(
                                rhs,
                                target_con,
                                flags,
                                strict_cons,
                                whnf_globals,
                                global_arities,
                                eval_vars,
                                shadowed,
                                fresh,
                                modified,
                            );
                            for (v, was) in saved {
                                *shadowed.get_mut(v.as_str()).unwrap() -= 1;
                                if was {
                                    eval_vars.insert(v);
                                } else {
                                    eval_vars.remove(&v);
                                }
                            }
                        }
                        Alt::Lit(_, rhs) | Alt::Default(rhs) => {
                            rewrite_tail(
                                rhs,
                                target_con,
                                flags,
                                strict_cons,
                                whnf_globals,
                                global_arities,
                                eval_vars,
                                shadowed,
                                fresh,
                                modified,
                            );
                        }
                    }
                }
                *shadowed.get_mut(binder.as_str()).unwrap() -= 1;
                if !binder_was {
                    eval_vars.remove(binder.as_str());
                }
                if let (Some(v), Some(false)) = (scrut_var, scrut_was) {
                    eval_vars.remove(&v);
                }
            }
            Core::Prim(p, args) if p == "seq" && args.len() == 2 => {
                let s_var = match &args[0] {
                    Core::Var(v) => Some(v.clone()),
                    _ => None,
                };
                let was = s_var.as_ref().map(|v| eval_vars.contains(v.as_str()));
                if let Some(v) = &s_var {
                    eval_vars.insert(v.clone());
                }
                rewrite_tail(
                    &mut args[1],
                    target_con,
                    flags,
                    strict_cons,
                    whnf_globals,
                    global_arities,
                    eval_vars,
                    shadowed,
                    fresh,
                    modified,
                );
                if let (Some(v), Some(false)) = (s_var, was) {
                    eval_vars.remove(&v);
                }
            }
            Core::Prim(p, args)
                if matches!(p.as_str(), "lazy" | "oneShot" | "inline" | "noinline")
                    && args.len() == 1 =>
            {
                rewrite_tail(
                    &mut args[0],
                    target_con,
                    flags,
                    strict_cons,
                    whnf_globals,
                    global_arities,
                    eval_vars,
                    shadowed,
                    fresh,
                    modified,
                );
            }
            _ => {}
        }
    }

    let mut fresh = FRESH.load(std::sync::atomic::Ordering::Relaxed);
    let mut changed_binds = HashSet::default();
    for b in binds.iter_mut() {
        let Some(flags) = strict_fields.get(&b.name) else { continue };
        let (target_con, _) = &ret_con[&b.name];
        let ar = cands[&b.name];
        let mut cur = &mut b.body;
        let mut shadowed = HashMap::default();
        for _ in 0..ar {
            if let Core::Lam(p, inner) = cur {
                *shadowed.entry(p.clone()).or_default() += 1;
                cur = inner;
            }
        }
        let mut eval_vars = HashSet::default();
        let mut modified = false;
        rewrite_tail(
            cur,
            target_con,
            flags,
            strict_cons,
            &whnf_globals,
            &global_arities,
            &mut eval_vars,
            &mut shadowed,
            &mut fresh,
            &mut modified,
        );
        if modified {
            changed_binds.insert(b.name.clone());
        }
    }
    FRESH.store(fresh, std::sync::atomic::Ordering::Relaxed);
    changed_binds
}

/// Greatest-fixed-point caller-WHNF parameter analysis and call-site speculation.
///
/// Finds non-escaping functions (top-level when `whole_program`, plus local `let`-bound functions
/// in uniquely-bound bodies) whose callers only ever pass WHNF values or `ok_for_speculation` total
/// primitive expressions in parameter position `i`, then wraps every speculable call-site argument
/// in `case arg as sp of _ -> f ... sp ...` so the WHNF invariant holds strictly before `pass`
/// uses those parameters to enable further speculation inside the callee.
fn caller_whnf_speculate(
    binds: &mut [TopBind],
    strict_cons: &HashMap<String, Vec<bool>>,
    whole_program: bool,
) -> (
    HashMap<String, Vec<bool>>,
    HashMap<String, HashMap<String, Vec<bool>>>,
    HashSet<String>,
) {
    let globals: HashSet<String> = binds.iter().map(|b| b.name.clone()).collect();
    let direct: HashMap<&str, &Core> = binds.iter().map(|b| (b.name.as_str(), &b.body)).collect();
    let global_arities: HashMap<String, usize> = binds
        .iter()
        .filter_map(|b| {
            let (n, _) = lambdas(&b.body);
            (n > 0).then(|| (b.name.clone(), n))
        })
        .collect();

    // Top-level bindings guaranteed to already be in WHNF (literals, constructors, lambdas, or
    // atomic-arg partial applications of known functions).
    let mut whnf_globals: HashSet<String> = HashSet::default();
    for b in binds.iter() {
        let mut cur = &b.body;
        for _ in 0..8 {
            match cur {
                Core::Var(v) => match direct.get(v.as_str()) {
                    Some(next) if v != &b.name => cur = next,
                    _ => break,
                },
                Core::Lit(_) | Core::Con(..) | Core::Lam(..) => {
                    whnf_globals.insert(b.name.clone());
                    break;
                }
                Core::App(..) => {
                    let mut n = 0usize;
                    let mut all_atom = true;
                    let mut h = cur;
                    while let Core::App(f, a) = h {
                        if !is_atom(a) {
                            all_atom = false;
                            break;
                        }
                        n += 1;
                        h = f;
                    }
                    if all_atom && matches!(h, Core::Var(g) if global_arities.get(g.as_str()).is_some_and(|&a| a > n)) {
                        whnf_globals.insert(b.name.clone());
                    }
                    break;
                }
                _ => break,
            }
        }
    }

    // Collect candidate top-level functions (whole-program only) and local functions (per binding).
    let mut global_cands: HashMap<String, usize> = HashMap::default();
    if whole_program {
        for b in binds.iter() {
            if is_rule_binding(&b.name) || is_external_entry(&b.name) {
                continue;
            }
            let (n, _) = lambdas(&b.body);
            if n > 0 {
                global_cands.insert(b.name.clone(), n);
            }
        }
    }

    fn collect_local_lams<'a>(e: &'a Core, out: &mut HashMap<String, usize>) {
        match e {
            Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
            Core::App(f, a) => {
                collect_local_lams(f, out);
                collect_local_lams(a, out);
            }
            Core::Lam(_, b) => collect_local_lams(b, out),
            Core::Let(bs, body) => {
                for (x, r) in bs {
                    let (n, _) = lambdas(r);
                    if n > 0 {
                        out.insert(x.clone(), n);
                    }
                    collect_local_lams(r, out);
                }
                collect_local_lams(body, out);
            }
            Core::Case(s, _, alts) => {
                collect_local_lams(s, out);
                for a in alts {
                    let (Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b)) = a;
                    collect_local_lams(b, out);
                }
            }
            Core::Con(_, args) | Core::Prim(_, args) => {
                for a in args {
                    collect_local_lams(a, out);
                }
            }
        }
    }

    let mut local_cands: Vec<HashMap<String, usize>> = Vec::with_capacity(binds.len());
    for b in binds.iter() {
        let mut lc = HashMap::default();
        if !is_rule_binding(&b.name) && unique_binders(&b.body, &globals, &mut HashSet::default()) {
            collect_local_lams(&b.body, &mut lc);
        }
        local_cands.push(lc);
    }

    // Scan all bindings for escaped (non-saturated / higher-order) occurrences and call counts.
    let mut global_escaped: HashSet<String> = HashSet::default();
    let mut global_calls: HashMap<String, usize> = HashMap::default();
    let mut local_escaped: Vec<HashSet<String>> = vec![HashSet::default(); binds.len()];
    let mut local_calls: Vec<HashMap<String, usize>> = vec![HashMap::default(); binds.len()];

    struct EscapeCtx<'a> {
        global_cands: &'a HashMap<String, usize>,
        local_cands: &'a HashMap<String, usize>,
        global_escaped: &'a mut HashSet<String>,
        global_calls: &'a mut HashMap<String, usize>,
        local_escaped: &'a mut HashSet<String>,
        local_calls: &'a mut HashMap<String, usize>,
        shadowed: HashMap<String, usize>,
    }

    fn scan_escapes(e: &Core, ctx: &mut EscapeCtx<'_>) {
        match e {
            Core::Var(v) => {
                if ctx.shadowed.get(v.as_str()).copied().unwrap_or(0) == 0 {
                    if ctx.global_cands.contains_key(v.as_str()) {
                        ctx.global_escaped.insert(v.clone());
                    }
                } else if ctx.local_cands.contains_key(v.as_str()) {
                    ctx.local_escaped.insert(v.clone());
                }
            }
            Core::Lit(_) | Core::Fail(_) => {}
            Core::App(..) => {
                let mut args = Vec::new();
                let mut head = e;
                while let Core::App(f, a) = head {
                    args.push(&**a);
                    head = f;
                }
                match head {
                    Core::Var(v) => {
                        if ctx.shadowed.get(v.as_str()).copied().unwrap_or(0) == 0 {
                            if let Some(&arity) = ctx.global_cands.get(v.as_str()) {
                                if args.len() >= arity {
                                    *ctx.global_calls.entry(v.clone()).or_default() += 1;
                                } else {
                                    ctx.global_escaped.insert(v.clone());
                                }
                            }
                        } else if let Some(&arity) = ctx.local_cands.get(v.as_str()) {
                            if args.len() >= arity {
                                *ctx.local_calls.entry(v.clone()).or_default() += 1;
                            } else {
                                ctx.local_escaped.insert(v.clone());
                            }
                        }
                    }
                    other => scan_escapes(other, ctx),
                }
                for a in args {
                    scan_escapes(a, ctx);
                }
            }
            Core::Lam(p, b) => {
                *ctx.shadowed.entry(p.clone()).or_default() += 1;
                scan_escapes(b, ctx);
                *ctx.shadowed.get_mut(p.as_str()).unwrap() -= 1;
            }
            Core::Let(bs, body) => {
                for (n, _) in bs {
                    *ctx.shadowed.entry(n.clone()).or_default() += 1;
                }
                for (_, r) in bs {
                    scan_escapes(r, ctx);
                }
                scan_escapes(body, ctx);
                for (n, _) in bs {
                    *ctx.shadowed.get_mut(n.as_str()).unwrap() -= 1;
                }
            }
            Core::Case(s, b, alts) => {
                scan_escapes(s, ctx);
                *ctx.shadowed.entry(b.clone()).or_default() += 1;
                for alt in alts {
                    match alt {
                        Alt::Con(_, vars, rhs) => {
                            for v in vars {
                                *ctx.shadowed.entry(v.clone()).or_default() += 1;
                            }
                            scan_escapes(rhs, ctx);
                            for v in vars {
                                *ctx.shadowed.get_mut(v.as_str()).unwrap() -= 1;
                            }
                        }
                        Alt::Lit(_, rhs) | Alt::Default(rhs) => scan_escapes(rhs, ctx),
                    }
                }
                *ctx.shadowed.get_mut(b.as_str()).unwrap() -= 1;
            }
            Core::Con(_, args) | Core::Prim(_, args) => {
                for a in args {
                    scan_escapes(a, ctx);
                }
            }
        }
    }

    for (idx, b) in binds.iter().enumerate() {
        if is_rule_binding(&b.name) {
            continue;
        }
        let mut ctx = EscapeCtx {
            global_cands: &global_cands,
            local_cands: &local_cands[idx],
            global_escaped: &mut global_escaped,
            global_calls: &mut global_calls,
            local_escaped: &mut local_escaped[idx],
            local_calls: &mut local_calls[idx],
            shadowed: HashMap::default(),
        };
        scan_escapes(&b.body, &mut ctx);
    }

    let mut global_whnf: HashMap<String, Vec<bool>> = global_cands
        .into_iter()
        .filter(|(k, _)| !global_escaped.contains(k) && global_calls.get(k).copied().unwrap_or(0) > 0)
        .map(|(k, n)| (k, vec![true; n]))
        .collect();
    let mut local_whnf: Vec<HashMap<String, Vec<bool>>> = local_cands
        .into_iter()
        .enumerate()
        .map(|(idx, lc)| {
            lc.into_iter()
                .filter(|(k, _)| !local_escaped[idx].contains(k) && local_calls[idx].get(k).copied().unwrap_or(0) > 0)
                .map(|(k, n)| (k, vec![true; n]))
                .collect()
        })
        .collect();

    if global_whnf.is_empty() && local_whnf.iter().all(|m| m.is_empty()) {
        return (HashMap::default(), HashMap::default(), HashSet::default());
    }

    #[derive(Default)]
    struct Scope {
        evaluated: HashSet<String>,
        shadowed: HashMap<String, usize>,
        local_arities: HashMap<String, usize>,
    }

    impl Scope {
        fn is_local(&self, v: &str) -> bool {
            self.shadowed.get(v).copied().unwrap_or(0) > 0
        }

        fn push_binder(&mut self, name: &str, is_eval: bool, arity: Option<usize>) -> (bool, Option<usize>) {
            let prev_eval = self.evaluated.contains(name);
            if is_eval {
                self.evaluated.insert(name.to_string());
            } else {
                self.evaluated.remove(name);
            }
            *self.shadowed.entry(name.to_string()).or_default() += 1;
            let prev_arity = match arity {
                Some(n) => self.local_arities.insert(name.to_string(), n),
                None => self.local_arities.remove(name),
            };
            (prev_eval, prev_arity)
        }

        fn pop_binder(&mut self, name: &str, saved: (bool, Option<usize>)) {
            if saved.0 {
                self.evaluated.insert(name.to_string());
            } else {
                self.evaluated.remove(name);
            }
            *self.shadowed.get_mut(name).unwrap() -= 1;
            match saved.1 {
                Some(n) => {
                    self.local_arities.insert(name.to_string(), n);
                }
                None => {
                    self.local_arities.remove(name);
                }
            }
        }
    }

    fn is_already_whnf(
        e: &Core,
        scope: &Scope,
        whnf_globals: &HashSet<String>,
        global_arities: &HashMap<String, usize>,
    ) -> bool {
        match e {
            Core::Lit(_) | Core::Con(..) | Core::Lam(..) => true,
            Core::Var(v) => {
                if scope.is_local(v) {
                    scope.evaluated.contains(v.as_str())
                } else {
                    whnf_globals.contains(v.as_str())
                }
            }
            Core::App(..) => {
                let mut n = 0usize;
                let mut h = e;
                while let Core::App(f, a) = h {
                    if !is_atom(a) {
                        return false;
                    }
                    n += 1;
                    h = f;
                }
                match h {
                    Core::Var(g) => {
                        let arity = if scope.is_local(g) {
                            scope.local_arities.get(g.as_str()).copied().unwrap_or(0)
                        } else {
                            global_arities.get(g.as_str()).copied().unwrap_or(0)
                        };
                        arity > n
                    }
                    _ => false,
                }
            }
            _ => false,
        }
    }

    fn arg_whnf_or_spec(
        arg: &Core,
        scope: &Scope,
        whnf_globals: &HashSet<String>,
        global_arities: &HashMap<String, usize>,
    ) -> bool {
        is_already_whnf(arg, scope, whnf_globals, global_arities)
            || (!is_atom(arg) && ok_for_speculation(arg, &scope.evaluated))
    }

    #[allow(clippy::too_many_arguments)]
    fn refine_expr(
        e: &Core,
        scope: &mut Scope,
        strict_cons: &HashMap<String, Vec<bool>>,
        whnf_globals: &HashSet<String>,
        global_arities: &HashMap<String, usize>,
        bind_index: &HashMap<&str, usize>,
        global_whnf: &mut HashMap<String, Vec<bool>>,
        local_whnf: &mut HashMap<String, Vec<bool>>,
        local_changed: &mut bool,
        dirty_globals: &mut Vec<usize>,
    ) {
        match e {
            Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
            Core::App(..) => {
                let mut nargs = 0usize;
                let mut head = e;
                while let Core::App(f, _) = head {
                    nargs += 1;
                    head = f;
                }
                match head {
                    Core::Var(v) => {
                        let is_local = scope.is_local(v);
                        let flags_opt = if is_local {
                            local_whnf.get_mut(v.as_str())
                        } else {
                            global_whnf.get_mut(v.as_str())
                        };
                        if let Some(flags) = flags_opt {
                            if nargs >= flags.len() {
                                let mut flipped = false;
                                let mut cur = e;
                                let mut idx = nargs;
                                while let Core::App(f, a) = cur {
                                    idx -= 1;
                                    if idx < flags.len()
                                        && flags[idx]
                                        && !arg_whnf_or_spec(a, scope, whnf_globals, global_arities)
                                    {
                                        flags[idx] = false;
                                        flipped = true;
                                    }
                                    cur = f;
                                }
                                if flipped {
                                    if is_local {
                                        *local_changed = true;
                                    } else if let Some(&bi) = bind_index.get(v.as_str()) {
                                        dirty_globals.push(bi);
                                    }
                                }
                            }
                        }
                    }
                    other => refine_expr(
                        other,
                        scope,
                        strict_cons,
                        whnf_globals,
                        global_arities,
                        bind_index,
                        global_whnf,
                        local_whnf,
                        local_changed,
                        dirty_globals,
                    ),
                }
                let mut cur = e;
                while let Core::App(f, a) = cur {
                    refine_expr(
                        a,
                        scope,
                        strict_cons,
                        whnf_globals,
                        global_arities,
                        bind_index,
                        global_whnf,
                        local_whnf,
                        local_changed,
                        dirty_globals,
                    );
                    cur = f;
                }
            }
            Core::Lam(p, body) => {
                let saved = scope.push_binder(p, false, None);
                refine_expr(
                    body,
                    scope,
                    strict_cons,
                    whnf_globals,
                    global_arities,
                    bind_index,
                    global_whnf,
                    local_whnf,
                    local_changed,
                    dirty_globals,
                );
                scope.pop_binder(p, saved);
            }
            Core::Let(bs, body) => {
                let group_whnf: Vec<bool> = bs
                    .iter()
                    .map(|(_, rhs)| match rhs {
                        Core::Lam(..) | Core::Lit(_) => true,
                        Core::Con(..) => !bs.iter().any(|(n, _)| mentions(rhs, n)),
                        Core::Var(y) => {
                            !bs.iter().any(|(n, _)| n == y)
                                && is_already_whnf(rhs, scope, whnf_globals, global_arities)
                        }
                        _ => false,
                    })
                    .collect();
                let mut saved = Vec::with_capacity(bs.len());
                for (name, rhs) in bs {
                    let ar = lambdas(rhs).0;
                    let is_lam = matches!(rhs, Core::Lam(..));
                    saved.push(scope.push_binder(name, is_lam, (ar > 0).then_some(ar)));
                }
                for (name, rhs) in bs {
                    if let Some(flags) = local_whnf.get(name.as_str()).cloned() {
                        let mut p_saved = Vec::with_capacity(flags.len());
                        let mut cur = rhs;
                        for &is_w in &flags {
                            let Core::Lam(p, inner) = cur else { break };
                            p_saved.push((p.as_str(), scope.push_binder(p, is_w, None)));
                            cur = inner;
                        }
                        refine_expr(
                            cur,
                            scope,
                            strict_cons,
                            whnf_globals,
                            global_arities,
                            bind_index,
                            global_whnf,
                            local_whnf,
                            local_changed,
                            dirty_globals,
                        );
                        for (p, s) in p_saved.into_iter().rev() {
                            scope.pop_binder(p, s);
                        }
                    } else {
                        refine_expr(
                            rhs,
                            scope,
                            strict_cons,
                            whnf_globals,
                            global_arities,
                            bind_index,
                            global_whnf,
                            local_whnf,
                            local_changed,
                            dirty_globals,
                        );
                    }
                }
                for ((name, _), &is_w) in bs.iter().zip(&group_whnf) {
                    if is_w {
                        scope.evaluated.insert(name.clone());
                    }
                }
                refine_expr(
                    body,
                    scope,
                    strict_cons,
                    whnf_globals,
                    global_arities,
                    bind_index,
                    global_whnf,
                    local_whnf,
                    local_changed,
                    dirty_globals,
                );
                for ((name, _), s) in bs.iter().zip(saved).rev() {
                    scope.pop_binder(name, s);
                }
            }
            Core::Case(s, binder, alts) => {
                refine_expr(
                    s,
                    scope,
                    strict_cons,
                    whnf_globals,
                    global_arities,
                    bind_index,
                    global_whnf,
                    local_whnf,
                    local_changed,
                    dirty_globals,
                );
                let mut extra_eval: Vec<(&str, bool)> = Vec::new();
                match s.as_ref() {
                    Core::Var(v) if scope.is_local(v) => {
                        let prev = scope.evaluated.contains(v.as_str());
                        extra_eval.push((v.as_str(), prev));
                    }
                    Core::Prim(p, args) if is_strict_prim(p) => {
                        for a in args {
                            if let Core::Var(v) = a {
                                if scope.is_local(v) && !extra_eval.iter().any(|(n, _)| *n == v.as_str()) {
                                    let prev = scope.evaluated.contains(v.as_str());
                                    extra_eval.push((v.as_str(), prev));
                                }
                            }
                        }
                    }
                    _ => {}
                }
                for (v, _) in &extra_eval {
                    scope.evaluated.insert((*v).to_string());
                }
                let saved_b = scope.push_binder(binder, true, None);
                for alt in alts {
                    match alt {
                        Alt::Con(con, vars, rhs) => {
                            let flags = strict_cons.get(con.as_str());
                            let mut v_saved = Vec::with_capacity(vars.len());
                            for (i, v) in vars.iter().enumerate() {
                                let is_strict = flags.and_then(|f| f.get(i)).copied().unwrap_or(false);
                                v_saved.push(scope.push_binder(v, is_strict, None));
                            }
                            refine_expr(
                                rhs,
                                scope,
                                strict_cons,
                                whnf_globals,
                                global_arities,
                                bind_index,
                                global_whnf,
                                local_whnf,
                                local_changed,
                                dirty_globals,
                            );
                            for (v, s) in vars.iter().zip(v_saved).rev() {
                                scope.pop_binder(v, s);
                            }
                        }
                        Alt::Lit(_, rhs) | Alt::Default(rhs) => refine_expr(
                            rhs,
                            scope,
                            strict_cons,
                            whnf_globals,
                            global_arities,
                            bind_index,
                            global_whnf,
                            local_whnf,
                            local_changed,
                            dirty_globals,
                        ),
                    }
                }
                scope.pop_binder(binder, saved_b);
                for (v, prev) in extra_eval.into_iter().rev() {
                    if prev {
                        scope.evaluated.insert(v.to_string());
                    } else {
                        scope.evaluated.remove(v);
                    }
                }
            }
            Core::Con(_, args) | Core::Prim(_, args) => {
                for a in args {
                    refine_expr(
                        a,
                        scope,
                        strict_cons,
                        whnf_globals,
                        global_arities,
                        bind_index,
                        global_whnf,
                        local_whnf,
                        local_changed,
                        dirty_globals,
                    );
                }
            }
        }
    }

    // Iterate to greatest fixed point via worklist: a binding only needs re-scanning when its own
    // `global_whnf[b.name]` or `local_whnf[idx]` flags weaken (true -> false).
    let bind_index: HashMap<&str, usize> = binds.iter().enumerate().map(|(i, b)| (b.name.as_str(), i)).collect();
    let mut worklist: VecDeque<usize> = VecDeque::with_capacity(binds.len());
    let mut in_queue: Vec<bool> = vec![false; binds.len()];
    for (idx, b) in binds.iter().enumerate() {
        if !is_rule_binding(&b.name) {
            worklist.push_back(idx);
            in_queue[idx] = true;
        }
    }
    let mut dirty_globals: Vec<usize> = Vec::new();
    while let Some(idx) = worklist.pop_front() {
        in_queue[idx] = false;
        let b = &binds[idx];
        let mut scope = Scope::default();
        let mut cur = &b.body;
        let mut p_saved = Vec::new();
        if let Some(flags) = global_whnf.get(&b.name).cloned() {
            for &is_w in &flags {
                let Core::Lam(p, inner) = cur else { break };
                p_saved.push((p.as_str(), scope.push_binder(p.as_str(), is_w, None)));
                cur = inner;
            }
        }
        let mut local_changed = false;
        dirty_globals.clear();
        refine_expr(
            cur,
            &mut scope,
            strict_cons,
            &whnf_globals,
            &global_arities,
            &bind_index,
            &mut global_whnf,
            &mut local_whnf[idx],
            &mut local_changed,
            &mut dirty_globals,
        );
        for (p, s) in p_saved.into_iter().rev() {
            scope.pop_binder(p, s);
        }
        if local_changed && !in_queue[idx] {
            in_queue[idx] = true;
            worklist.push_back(idx);
        }
        for &gi in &dirty_globals {
            if !in_queue[gi] {
                in_queue[gi] = true;
                worklist.push_back(gi);
            }
        }
    }

    global_whnf.retain(|_, fs| fs.iter().any(|&f| f));
    for m in &mut local_whnf {
        m.retain(|_, fs| fs.iter().any(|&f| f));
    }
    if global_whnf.is_empty() && local_whnf.iter().all(|m| m.is_empty()) {
        return (HashMap::default(), HashMap::default(), HashSet::default());
    }

    // Rewrite every speculable call-site argument of a proven caller-WHNF parameter into
    // `case arg as sp~N of _ -> f ... sp~N ...` so the WHNF invariant holds strictly on entry.
    #[allow(clippy::too_many_arguments)]
    fn speculate_calls(
        e: &mut Core,
        scope: &mut Scope,
        strict_cons: &HashMap<String, Vec<bool>>,
        whnf_globals: &HashSet<String>,
        global_arities: &HashMap<String, usize>,
        global_whnf: &HashMap<String, Vec<bool>>,
        local_whnf: &HashMap<String, Vec<bool>>,
        fresh: &mut u64,
    ) {
        match e {
            Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
            Core::App(..) => {
                // Unwind spine mutably to recurse post-order into arguments and (non-Var) head.
                let mut nargs = 0usize;
                let mut cur: &Core = e;
                while let Core::App(f, _) = cur {
                    nargs += 1;
                    cur = f;
                }
                let target_flags: Option<Vec<bool>> = match cur {
                    Core::Var(v) => {
                        let map = if scope.is_local(v) { local_whnf } else { global_whnf };
                        map.get(v.as_str()).filter(|fs| nargs >= fs.len()).cloned()
                    }
                    _ => None,
                };
                // Recurse into every argument (and non-Var head) first.
                {
                    let mut cur_mut: &mut Core = e;
                    while let Core::App(f, a) = cur_mut {
                        speculate_calls(
                            a,
                            scope,
                            strict_cons,
                            whnf_globals,
                            global_arities,
                            global_whnf,
                            local_whnf,
                            fresh,
                        );
                        cur_mut = f;
                    }
                    if !matches!(cur_mut, Core::Var(_)) {
                        speculate_calls(
                            cur_mut,
                            scope,
                            strict_cons,
                            whnf_globals,
                            global_arities,
                            global_whnf,
                            local_whnf,
                            fresh,
                        );
                    }
                }
                let Some(flags) = target_flags else { return };
                // Walk the spine right-to-left (outermost arg index = nargs - 1 down to 0) and
                // replace any non-WHNF speculable argument for a `flags[i]` parameter.
                let mut cases: Vec<(String, Core)> = Vec::new();
                let mut idx = nargs;
                let mut cur_mut: &mut Core = e;
                while let Core::App(f, a) = cur_mut {
                    idx -= 1;
                    if idx < flags.len() && flags[idx] {
                        if !is_already_whnf(a, scope, whnf_globals, global_arities) {
                            debug_assert!(
                                !is_atom(a) && ok_for_speculation(a, &scope.evaluated),
                                "caller_whnf_speculate invariant violated for arg {idx}: {a:?}"
                            );
                            if !is_atom(a) && ok_for_speculation(a, &scope.evaluated) {
                                *fresh += 1;
                                let sp = format!("sp~{}", *fresh);
                                cases.push((sp.clone(), std::mem::replace(&mut **a, Core::Var(sp))));
                            }
                        }
                    }
                    cur_mut = f;
                }
                if !cases.is_empty() {
                    let mut wrapped = take(e);
                    // `cases` is right-to-left, so iterating wraps leftmost arg outermost.
                    for (sp, arg) in cases {
                        wrapped = Core::Case(Box::new(arg), sp, vec![Alt::Default(wrapped)]);
                    }
                    *e = wrapped;
                }
            }
            Core::Lam(p, body) => {
                let p_name = p.clone();
                let saved = scope.push_binder(&p_name, false, None);
                speculate_calls(
                    body,
                    scope,
                    strict_cons,
                    whnf_globals,
                    global_arities,
                    global_whnf,
                    local_whnf,
                    fresh,
                );
                scope.pop_binder(&p_name, saved);
            }
            Core::Let(bs, body) => {
                let group_whnf: Vec<bool> = bs
                    .iter()
                    .map(|(_, rhs)| match rhs {
                        Core::Lam(..) | Core::Lit(_) => true,
                        Core::Con(..) => !bs.iter().any(|(n, _)| mentions(rhs, n)),
                        Core::Var(y) => {
                            !bs.iter().any(|(n, _)| n == y)
                                && is_already_whnf(rhs, scope, whnf_globals, global_arities)
                        }
                        _ => false,
                    })
                    .collect();
                let mut saved = Vec::with_capacity(bs.len());
                for (name, rhs) in bs.iter() {
                    let ar = lambdas(rhs).0;
                    let is_lam = matches!(rhs, Core::Lam(..));
                    saved.push((name.clone(), scope.push_binder(name, is_lam, (ar > 0).then_some(ar))));
                }
                for (name, rhs) in bs.iter_mut() {
                    if let Some(flags) = local_whnf.get(name.as_str()) {
                        let mut p_saved = Vec::with_capacity(flags.len());
                        let mut cur: &mut Core = rhs;
                        for &is_w in flags {
                            let Core::Lam(p, inner) = cur else { break };
                            let p_name = p.clone();
                            p_saved.push((p_name.clone(), scope.push_binder(&p_name, is_w, None)));
                            cur = inner;
                        }
                        speculate_calls(
                            cur,
                            scope,
                            strict_cons,
                            whnf_globals,
                            global_arities,
                            global_whnf,
                            local_whnf,
                            fresh,
                        );
                        for (p, s) in p_saved.into_iter().rev() {
                            scope.pop_binder(&p, s);
                        }
                    } else {
                        speculate_calls(
                            rhs,
                            scope,
                            strict_cons,
                            whnf_globals,
                            global_arities,
                            global_whnf,
                            local_whnf,
                            fresh,
                        );
                    }
                }
                for ((name, _), &is_w) in bs.iter().zip(&group_whnf) {
                    if is_w {
                        scope.evaluated.insert(name.clone());
                    }
                }
                speculate_calls(
                    body,
                    scope,
                    strict_cons,
                    whnf_globals,
                    global_arities,
                    global_whnf,
                    local_whnf,
                    fresh,
                );
                for (name, s) in saved.into_iter().rev() {
                    scope.pop_binder(&name, s);
                }
            }
            Core::Case(s, binder, alts) => {
                speculate_calls(
                    s,
                    scope,
                    strict_cons,
                    whnf_globals,
                    global_arities,
                    global_whnf,
                    local_whnf,
                    fresh,
                );
                let mut extra_eval: Vec<(String, bool)> = Vec::new();
                match s.as_ref() {
                    Core::Var(v) if scope.is_local(v) => {
                        let prev = scope.evaluated.contains(v.as_str());
                        extra_eval.push((v.clone(), prev));
                    }
                    Core::Prim(p, args) if is_strict_prim(p) => {
                        for a in args {
                            if let Core::Var(v) = a {
                                if scope.is_local(v) && !extra_eval.iter().any(|(n, _)| n == v) {
                                    let prev = scope.evaluated.contains(v.as_str());
                                    extra_eval.push((v.clone(), prev));
                                }
                            }
                        }
                    }
                    _ => {}
                }
                for (v, _) in &extra_eval {
                    scope.evaluated.insert(v.clone());
                }
                let b_name = binder.clone();
                let saved_b = scope.push_binder(&b_name, true, None);
                for alt in alts.iter_mut() {
                    match alt {
                        Alt::Con(con, vars, rhs) => {
                            let flags = strict_cons.get(con.as_str());
                            let mut v_saved = Vec::with_capacity(vars.len());
                            for (i, v) in vars.iter().enumerate() {
                                let is_strict = flags.and_then(|f| f.get(i)).copied().unwrap_or(false);
                                v_saved.push((v.clone(), scope.push_binder(v, is_strict, None)));
                            }
                            speculate_calls(
                                rhs,
                                scope,
                                strict_cons,
                                whnf_globals,
                                global_arities,
                                global_whnf,
                                local_whnf,
                                fresh,
                            );
                            for (v, s) in v_saved.into_iter().rev() {
                                scope.pop_binder(&v, s);
                            }
                        }
                        Alt::Lit(_, rhs) | Alt::Default(rhs) => speculate_calls(
                            rhs,
                            scope,
                            strict_cons,
                            whnf_globals,
                            global_arities,
                            global_whnf,
                            local_whnf,
                            fresh,
                        ),
                    }
                }
                scope.pop_binder(&b_name, saved_b);
                for (v, prev) in extra_eval.into_iter().rev() {
                    if prev {
                        scope.evaluated.insert(v);
                    } else {
                        scope.evaluated.remove(&v);
                    }
                }
            }
            Core::Con(_, args) | Core::Prim(_, args) => {
                for a in args.iter_mut() {
                    speculate_calls(
                        a,
                        scope,
                        strict_cons,
                        whnf_globals,
                        global_arities,
                        global_whnf,
                        local_whnf,
                        fresh,
                    );
                }
            }
        }
    }

    let mut fresh = FRESH.load(std::sync::atomic::Ordering::Relaxed);
    let mut changed_binds = HashSet::default();
    let mut local_whnf_by_name: HashMap<String, HashMap<String, Vec<bool>>> = HashMap::default();
    for (idx, b) in binds.iter_mut().enumerate() {
        if is_rule_binding(&b.name) {
            continue;
        }
        let before = fresh;
        let mut scope = Scope::default();
        let mut cur: &mut Core = &mut b.body;
        let mut p_saved = Vec::new();
        if let Some(flags) = global_whnf.get(&b.name) {
            for &is_w in flags {
                let Core::Lam(p, inner) = cur else { break };
                let p_name = p.clone();
                p_saved.push((p_name.clone(), scope.push_binder(&p_name, is_w, None)));
                cur = inner;
            }
        }
        speculate_calls(
            cur,
            &mut scope,
            strict_cons,
            &whnf_globals,
            &global_arities,
            &global_whnf,
            &local_whnf[idx],
            &mut fresh,
        );
        for (p, s) in p_saved.into_iter().rev() {
            scope.pop_binder(&p, s);
        }
        if fresh != before {
            changed_binds.insert(b.name.clone());
        }
        if !local_whnf[idx].is_empty() {
            local_whnf_by_name.insert(b.name.clone(), std::mem::take(&mut local_whnf[idx]));
        }
    }
    FRESH.store(fresh, std::sync::atomic::Ordering::Relaxed);
    (global_whnf, local_whnf_by_name, changed_binds)
}

/// The let-bound functions of an expression, with their right sides.
fn local_functions<'a>(e: &'a Core, out: &mut Vec<(&'a str, &'a Core)>) {
    match e {
        Core::Var(_) | Core::Lit(_) | Core::Fail(_) => {}
        Core::App(f, a) => {
            local_functions(f, out);
            local_functions(a, out);
        }
        Core::Lam(_, b) => local_functions(b, out),
        Core::Let(binds, body) => {
            for (x, r) in binds {
                if value_arity(r) > 0 {
                    out.push((x, r));
                }
                local_functions(r, out);
            }
            local_functions(body, out);
        }
        Core::Case(s, _, alts) => {
            local_functions(s, out);
            for a in alts {
                match a {
                    Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => local_functions(b, out),
                }
            }
        }
        Core::Con(_, args) | Core::Prim(_, args) => args.iter().for_each(|a| local_functions(a, out)),
    }
}

/// A function's parameters (those of lambdas under `oneShot` too) and its body.
fn params(mut e: &Core) -> (Vec<&str>, &Core) {
    let mut ps = Vec::new();
    loop {
        if let Some(l) = one_shot_lambda(e) {
            e = l;
        }
        let Core::Lam(x, b) = e else { return (ps, e) };
        ps.push(x.as_str());
        e = b;
    }
}

/// The variables an expression certainly evaluates when its value is demanded.
fn forced<'a>(e: &'a Core, strict: &HashMap<String, Vec<bool>>) -> HashSet<&'a str> {
    forced_d(e, strict, true, &mut Vec::new()).0
}

/// The variables an expression certainly evaluates when its value is demanded (failures are
/// bottom, calls of unknown functions evaluate only the function): for the native back end's
/// choice of parameters to pass unboxed.
pub fn certainly_evaluated(e: &Core) -> HashSet<String> {
    forced(e, &HashMap::default())
        .into_iter()
        .map(str::to_string)
        .collect()
}

/// Linear-time check whether `e` certainly evaluates `target` when failing alternatives count as
/// evaluating nothing. Tracks the small set of variables whose evaluation forces `target` downward
/// through single-binding `Let`s so each AST node is visited at most once (avoiding O(2^depth)
/// blowup on deep `Let` chains).
fn is_forced_total(e: &Core, target: &str) -> bool {
    fn remove_var<'a>(derived: &mut Vec<&'a str>, name: &str) -> Option<&'a str> {
        if let Some(pos) = derived.iter().position(|&v| v == name) {
            Some(derived.swap_remove(pos))
        } else {
            None
        }
    }

    fn is_forced_any<'a>(e: &'a Core, derived: &mut Vec<&'a str>) -> bool {
        if derived.is_empty() {
            return false;
        }
        match e {
            Core::Var(v) => derived.contains(&v.as_str()),
            Core::Fail(_) | Core::Lit(_) | Core::Lam(..) | Core::Con(..) => false,
            Core::App(..) => {
                let mut head = e;
                while let Core::App(f, _) = head {
                    head = f;
                }
                matches!(head, Core::Var(f) if derived.contains(&f.as_str()))
            }
            Core::Let(binds, body) => {
                if let [(y, r)] = &binds[..] {
                    let removed = remove_var(derived, y.as_str());
                    if derived.is_empty() {
                        if let Some(prev) = removed {
                            derived.push(prev);
                        }
                        return false;
                    }
                    let y_forces = !mentions(r, y) && is_forced_any(r, derived);
                    if y_forces {
                        derived.push(y.as_str());
                    }
                    let res = is_forced_any(body, derived);
                    if y_forces {
                        derived.pop();
                    }
                    if let Some(prev) = removed {
                        derived.push(prev);
                    }
                    res
                } else {
                    let forced_set = forced_d(e, &HashMap::default(), false, &mut Vec::new()).0;
                    derived.iter().any(|t| forced_set.contains(t))
                }
            }
            Core::Case(s, _, alts)
                if matches!(effect_form(s), Core::Prim(p, _) if !is_strict_prim(p))
                    || (matches!(effect_form(s), Core::App(..))
                        && alts.iter().any(|a| matches!(a, Alt::Con(k, _, _) if is_builtin_tuple(k)))) =>
            {
                is_forced_any(s, derived)
            }
            Core::Case(s, b, alts) => {
                if matches!(&**s, Core::Case(..) | Core::Let(..))
                    && alts.iter().any(|a| matches!(a, Alt::Con(..)))
                {
                    let forced_set = forced_d(e, &HashMap::default(), false, &mut Vec::new()).0;
                    return derived.iter().any(|t| forced_set.contains(t));
                }
                if is_forced_any(s, derived) {
                    return true;
                }
                if alts.is_empty() {
                    return false;
                }
                let removed_b = remove_var(derived, b.as_str());
                let res = if derived.is_empty() {
                    false
                } else {
                    let mut all_force = true;
                    for a in alts {
                        let forced_alt = match a {
                            Alt::Con(_, vars, body) => {
                                let mut removed_vars: Vec<&'a str> = Vec::new();
                                for v in vars {
                                    if let Some(prev) = remove_var(derived, v.as_str()) {
                                        removed_vars.push(prev);
                                    }
                                }
                                let ok = !derived.is_empty() && is_forced_any(body, derived);
                                derived.extend(removed_vars);
                                ok
                            }
                            Alt::Lit(_, body) | Alt::Default(body) => is_forced_any(body, derived),
                        };
                        if !forced_alt {
                            all_force = false;
                            break;
                        }
                    }
                    all_force
                };
                if let Some(prev) = removed_b {
                    derived.push(prev);
                }
                res
            }
            Core::Prim(p, args) if p == "seq" && args.len() == 2 => {
                is_forced_any(&args[0], derived) || is_forced_any(&args[1], derived)
            }
            Core::Prim(p, args) if is_strict_prim(p) => {
                args.iter().any(|a| is_forced_any(a, derived))
            }
            Core::Prim(..) => false,
        }
    }

    let mut derived = Vec::with_capacity(4);
    derived.push(target);
    is_forced_any(e, &mut derived)
}

/// Whether `f` is a compiler-generated pattern-match failure function (`patError`, etc.).
fn is_pat_error_call(f: &str) -> bool {
    let Some((mod_name, base)) = f.rsplit_once('.') else { return false };
    matches!(
        mod_name,
        "GHC.Internal.Control.Exception.Base"
            | "Control.Exception.Base"
            | "GHC.Control.Exception.Base"
    ) && matches!(
        base,
        "patError"
            | "irrefutPatError"
            | "nonExhaustiveGuardsError"
            | "recSelError"
            | "recConError"
            | "recUpdError"
    )
}

/// Minimum argument count at which calling `f` unconditionally diverges (error/pattern-failure),
/// or `None` if `f` is not a known diverging error function.
pub(crate) fn diverging_error_arity(f: &str) -> Option<usize> {
    if is_pat_error_call(f) {
        return Some(1);
    }
    let (mod_name, base) = f.rsplit_once('.')?;
    match (mod_name, base) {
        ("GHC.Internal.Err" | "GHC.Err" | "Prelude", "error") => Some(2),
        ("GHC.Internal.Err" | "GHC.Err" | "Prelude", "errorWithoutStackTrace" | "undefined") => {
            Some(1)
        }
        ("GHC.Internal.Err" | "GHC.Err", "absentErr") => Some(0),
        ("GHC.Internal.Ix" | "GHC.Ix", "indexError") => Some(4),
        ("GHC.Prim", "raise#") => Some(1),
        _ => None,
    }
}

/// Whether `f` applied to `nargs` arguments is a saturated call to a diverging error function.
fn is_diverging_error_call(f: &str, nargs: usize) -> bool {
    diverging_error_arity(f).is_some_and(|min| nargs >= min)
}

/// Whether `name` is a cold exception/backtrace helper that should not be inlined into hot code.
fn is_cold_error_fn(name: &str) -> bool {
    let Some((mod_name, base)) = name.rsplit_once('.') else { return false };
    matches!(
        (mod_name, base),
        (
            "GHC.Internal.Exception" | "GHC.Exception",
            "errorCallWithCallStackException" | "errorCallException"
        ) | (
            "GHC.Internal.Exception.Backtrace" | "GHC.Exception.Backtrace",
            "collectBacktraces" | "collectBacktraces'"
        ) | (
            "GHC.Internal.Exception.Type" | "GHC.Exception.Type",
            "toExceptionWithBacktrace"
        )
    )
}

/// Whether evaluating `e` unconditionally diverges (pattern failure, `raise#`, or saturated
/// diverging error call), peeling enclosing `Let`s and `App`s.
fn is_bottom_expr(e: &Core) -> bool {
    is_bottom_expr_with_opt(e, None)
}

fn is_bottom_expr_with(e: &Core, env: &GlobalEnv<'_>) -> bool {
    is_bottom_expr_with_opt(e, Some(env))
}

fn is_bottom_expr_with_opt(mut e: &Core, env: Option<&GlobalEnv<'_>>) -> bool {
    loop {
        match e {
            Core::Let(_, b) => e = b,
            Core::Fail(_) => return true,
            Core::Prim(p, args) if p == "raise#" && args.len() == 1 => return true,
            Core::App(..) => {
                let mut nargs = 0usize;
                let mut head = e;
                while let Core::App(f, _) = head {
                    nargs += 1;
                    head = f;
                }
                return match head {
                    Core::Fail(_) => true,
                    Core::Prim(p, args) if p == "raise#" && args.len() == 1 => true,
                    Core::Var(v) => {
                        is_diverging_error_call(v, nargs)
                            || env
                                .and_then(|e| e.bottom_arity(v.as_str()))
                                .is_some_and(|min| nargs >= min)
                    }
                    _ => false,
                };
            }
            Core::Var(v) => {
                return is_diverging_error_call(v, 0)
                    || env.and_then(|e| e.bottom_arity(v.as_str())).is_some_and(|min| min == 0);
            }
            _ => return false,
        }
    }
}

/// What `forced` answers, and whether the expression certainly fails (a pattern-match failure
/// is bottom, as GHC takes it: a failing alternative constrains nothing). Calls of functions that
/// raise are not counted as failing.
fn forced_d<'a>(
    e: &'a Core,
    strict: &HashMap<String, Vec<bool>>,
    bottom: bool,
    shadowed: &mut Vec<&'a str>,
) -> (HashSet<&'a str>, bool) {
    let mut out: HashSet<&'a str> = HashSet::default();
    let mut fails = false;
    match e {
        Core::Var(v) => {
            out.insert(v.as_str());
        }
        Core::Fail(_) => fails = bottom,
        Core::Lit(_) | Core::Lam(..) | Core::Con(..) => {}
        Core::App(..) => {
            let mut nargs = 0usize;
            let mut head = e;
            while let Core::App(f, _) = head {
                nargs += 1;
                head = f;
            }
            if let Core::Fail(_) = head {
                fails = bottom;
            } else if let Core::Var(f) = head {
                if bottom && nargs > 0 && is_pat_error_call(f) {
                    fails = true;
                } else {
                    out.insert(f.as_str());
                    if let Some(s) = strict.get(f.as_str()) {
                        if nargs >= s.len() {
                            let mut cur = e;
                            let mut idx = nargs;
                            while let Core::App(fn_part, a) = cur {
                                idx -= 1;
                                if idx < s.len() && s[idx] {
                                    out.extend(forced_d(a, strict, true, shadowed).0);
                                }
                                cur = fn_part;
                            }
                        }
                    }
                }
            }
        }
        Core::Let(binds, body) => {
            let saved = shadowed.len();
            for (x, _) in binds {
                shadowed.push(x.as_str());
            }
            (out, fails) = forced_d(body, strict, bottom, shadowed);
            // A binding the body certainly evaluates is evaluated with it, and so is what its
            // right-hand side certainly evaluates (`let y = acc + x in g y`: `acc` too). A
            // binding of the group, or one its right-hand side mentions, is left out: a cycle.
            let mut done: Vec<bool> = vec![false; binds.len()];
            loop {
                let mut more = false;
                for (i, (x, r)) in binds.iter().enumerate() {
                    if done[i] || !out.contains(x.as_str()) || binds.iter().any(|(y, _)| mentions(r, y)) {
                        continue;
                    }
                    done[i] = true;
                    more = true;
                    let (f, rf) = forced_d(r, strict, bottom, shadowed);
                    out.extend(f);
                    fails |= rf;
                }
                if !more {
                    break;
                }
            }
            shadowed.truncate(saved);
            for (x, _) in binds {
                out.remove(x.as_str());
            }
        }
        // After an effect (a primitive with one, or an application answering a pair, as IO
        // actions do), what the continuation evaluates is not certain to be evaluated: it may
        // raise or loop first. Only the scrutinee counts (GHC's "IO hack"). The effect may sit
        // under the bindings and evaluated arguments a call by value puts before it
        // (`case (case g z as v of _ -> act v s) of (s', r) -> k`).
        Core::Case(s, _, alts)
            if matches!(effect_form(s), Core::Prim(p, _) if !is_strict_prim(p))
                || (matches!(effect_form(s), Core::App(..))
                    && alts.iter().any(|a| matches!(a, Alt::Con(k, _, _) if is_builtin_tuple(k)))) =>
        {
            (out, fails) = forced_d(s, strict, bottom, shadowed);
        }
        Core::Case(s, b, alts) => {
            let need_scrut_paths = matches!(&**s, Core::Case(..) | Core::Let(..))
                && alts.iter().any(|a| matches!(a, Alt::Con(..)));
            let mut common: Option<HashSet<&'a str>> = None;
            let saved_case = shadowed.len();
            shadowed.push(b.as_str());
            if !need_scrut_paths {
                for a in alts {
                    let (vars, body): (&[String], &Core) = match a {
                        Alt::Con(_, vars, body) => (vars, body),
                        Alt::Lit(_, body) | Alt::Default(body) => (&[], body),
                    };
                    let s2 = shadowed.len();
                    shadowed.extend(vars.iter().map(String::as_str));
                    let (mut ext_f, alt_fails) = forced_d(body, strict, bottom, shadowed);
                    shadowed.truncate(s2);
                    if !alt_fails {
                        ext_f.remove(b.as_str());
                        for v in vars {
                            ext_f.remove(v.as_str());
                        }
                        match &mut common {
                            None => common = Some(ext_f),
                            Some(c) => c.retain(|x| ext_f.contains(x)),
                        }
                        if common.as_ref().is_some_and(HashSet::is_empty) {
                            break;
                        }
                    }
                }
                shadowed.truncate(saved_case);
                // Every alternative fails: so does the case.
                fails = common.is_none() && !alts.is_empty();
                out = common.unwrap_or_default();
                let (sf, s_fails) = forced_d(s, strict, bottom, shadowed);
                out.extend(sf);
                fails |= s_fails;
            } else {
                let mut alt_info: Vec<(HashSet<&'a str>, HashSet<&'a str>, bool)> = Vec::with_capacity(alts.len());
                for a in alts {
                    let (vars, body): (&[String], &Core) = match a {
                        Alt::Con(_, vars, body) => (vars, body),
                        Alt::Lit(_, body) | Alt::Default(body) => (&[], body),
                    };
                    let s2 = shadowed.len();
                    shadowed.extend(vars.iter().map(String::as_str));
                    let (mut raw_f, alt_fails) = forced_d(body, strict, bottom, shadowed);
                    shadowed.truncate(s2);
                    raw_f.remove(b.as_str());
                    let mut ext_f = raw_f.clone();
                    for v in vars {
                        ext_f.remove(v.as_str());
                    }
                    if !alt_fails {
                        match &mut common {
                            None => common = Some(ext_f.clone()),
                            Some(c) => c.retain(|x| ext_f.contains(x)),
                        }
                    }
                    alt_info.push((raw_f, ext_f, alt_fails));
                }
                shadowed.truncate(saved_case);
                let outer_all_fail = common.is_none() && !alts.is_empty();
                #[allow(clippy::too_many_arguments)]
                fn forced_scrut_paths<'a>(
                    e: &'a Core,
                    outer_b: &str,
                    outer_alts: &[Alt],
                    alt_info: &[(HashSet<&'a str>, HashSet<&'a str>, bool)],
                    common_outer: Option<&HashSet<&'a str>>,
                    outer_all_fail: bool,
                    strict: &HashMap<String, Vec<bool>>,
                    bottom: bool,
                    shadowed: &mut Vec<&'a str>,
                    depth: usize,
                ) -> (HashSet<&'a str>, bool) {
                    if depth == 0 {
                        let (mut sf, sfails) = forced_d(e, strict, bottom, shadowed);
                        if let Some(co) = common_outer {
                            sf.extend(co.iter().copied());
                        }
                        return (sf, sfails || outer_all_fail);
                    }
                    match e {
                        Core::Var(con) if !shadowed.iter().any(|s| *s == con.as_str()) => {
                            if let Some(idx) = outer_alts
                                .iter()
                                .position(|a| matches!(a, Alt::Con(c, vs, _) if c == con && vs.is_empty()))
                            {
                                let (_, ext_f, af) = &alt_info[idx];
                                return (ext_f.clone(), *af);
                            }
                            let (mut sf, sfails) = forced_d(e, strict, bottom, shadowed);
                            if let Some(co) = common_outer {
                                sf.extend(co.iter().copied());
                            }
                            (sf, sfails || outer_all_fail)
                        }
                        Core::Con(con, args) => {
                            let matched = outer_alts
                                .iter()
                                .position(|a| matches!(a, Alt::Con(c, vs, _) if c == con && vs.len() == args.len()))
                                .or_else(|| outer_alts.iter().position(|a| matches!(a, Alt::Default(_))));
                            if let Some(idx) = matched {
                                let (raw_f, ext_f, af) = &alt_info[idx];
                                let mut out = ext_f.clone();
                                let mut fails = *af;
                                if let Alt::Con(_, vars, _) = &outer_alts[idx] {
                                    for (k, v) in vars.iter().enumerate() {
                                        if v != outer_b
                                            && !vars[k + 1..].iter().any(|u| u == v)
                                            && raw_f.contains(v.as_str())
                                        {
                                            let (arg_f, arg_fails) = forced_d(&args[k], strict, bottom, shadowed);
                                            out.extend(arg_f);
                                            fails |= arg_fails;
                                        }
                                    }
                                }
                                return (out, fails);
                            }
                            let (mut sf, sfails) = forced_d(e, strict, bottom, shadowed);
                            if let Some(co) = common_outer {
                                sf.extend(co.iter().copied());
                            }
                            (sf, sfails || outer_all_fail)
                        }
                        Core::Let(binds, body)
                            if !binds.iter().any(|(x, _)| {
                                alt_info.iter().any(|(_, ef, _)| ef.contains(x.as_str()))
                                    || common_outer.is_some_and(|co| co.contains(x.as_str()))
                            }) =>
                        {
                            let saved = shadowed.len();
                            for (x, _) in binds {
                                shadowed.push(x.as_str());
                            }
                            let (mut out, mut fails) = forced_scrut_paths(
                                body,
                                outer_b,
                                outer_alts,
                                alt_info,
                                common_outer,
                                outer_all_fail,
                                strict,
                                bottom,
                                shadowed,
                                depth - 1,
                            );
                            let mut done: Vec<bool> = vec![false; binds.len()];
                            loop {
                                let mut more = false;
                                for (i, (x, r)) in binds.iter().enumerate() {
                                    if done[i]
                                        || !out.contains(x.as_str())
                                        || binds.iter().any(|(y, _)| mentions(r, y))
                                    {
                                        continue;
                                    }
                                    done[i] = true;
                                    more = true;
                                    let (f, rf) = forced_d(r, strict, bottom, shadowed);
                                    out.extend(f);
                                    fails |= rf;
                                }
                                if !more {
                                    break;
                                }
                            }
                            shadowed.truncate(saved);
                            for (x, _) in binds {
                                out.remove(x.as_str());
                            }
                            (out, fails)
                        }
                        Core::Case(s1, b1, alts1)
                            if !(matches!(effect_form(s1), Core::Prim(p, _) if !is_strict_prim(p))
                                || (matches!(effect_form(s1), Core::App(..))
                                    && alts1.iter().any(|a| matches!(a, Alt::Con(k, _, _) if is_builtin_tuple(k))))) =>
                        {
                            let saved = shadowed.len();
                            shadowed.push(b1.as_str());
                            let mut inner_common: Option<HashSet<&'a str>> = None;
                            for a in alts1 {
                                let (vars, body): (&[String], &Core) = match a {
                                    Alt::Con(_, vars, body) => (vars, body),
                                    Alt::Lit(_, body) | Alt::Default(body) => (&[], body),
                                };
                                let s2 = shadowed.len();
                                shadowed.extend(vars.iter().map(String::as_str));
                                let (mut f, alt_fails) = forced_scrut_paths(
                                    body,
                                    outer_b,
                                    outer_alts,
                                    alt_info,
                                    common_outer,
                                    outer_all_fail,
                                    strict,
                                    bottom,
                                    shadowed,
                                    depth - 1,
                                );
                                shadowed.truncate(s2);
                                if alt_fails {
                                    continue;
                                }
                                for v in vars {
                                    f.remove(v.as_str());
                                }
                                match &mut inner_common {
                                    None => inner_common = Some(f),
                                    Some(c) => c.retain(|x| f.contains(x)),
                                }
                            }
                            shadowed.truncate(saved);
                            let mut fails = inner_common.is_none() && !alts1.is_empty();
                            let mut out = inner_common.unwrap_or_default();
                            out.remove(b1.as_str());
                            let (sf, s_fails) = forced_d(s1, strict, bottom, shadowed);
                            out.extend(sf);
                            fails |= s_fails;
                            (out, fails)
                        }
                        _ => {
                            let (mut sf, sfails) = forced_d(e, strict, bottom, shadowed);
                            if let Some(co) = common_outer {
                                sf.extend(co.iter().copied());
                            }
                            (sf, sfails || outer_all_fail)
                        }
                    }
                }
                (out, fails) = forced_scrut_paths(
                    s,
                    b,
                    alts,
                    &alt_info,
                    common.as_ref(),
                    outer_all_fail,
                    strict,
                    bottom,
                    shadowed,
                    6,
                );
            }
        }
        Core::Prim(p, args) if p == "seq" && args.len() == 2 => {
            let (a, fa) = forced_d(&args[0], strict, bottom, shadowed);
            let (b, fb) = forced_d(&args[1], strict, bottom, shadowed);
            out = a;
            out.extend(b);
            fails = fa || fb;
        }
        Core::Prim(p, args) if is_strict_prim(p) => {
            for a in args {
                let (f, fa) = forced_d(a, strict, bottom, shadowed);
                out.extend(f);
                fails |= fa;
            }
        }
        Core::Prim(..) => {}
    }
    (out, fails)
}

/// A tuple constructor of two or more fields (`Builtin.(,)`, `Builtin.(,,)`, ...): what an IO action
/// answers, its state token with its results (unboxed tuples of every size become these).
fn is_builtin_tuple(k: &str) -> bool {
    k.strip_prefix("Builtin.(").and_then(|r| r.strip_suffix(')')).is_some_and(|c| !c.is_empty() && c.chars().all(|ch| ch == ','))
}

/// The expression a scrutinee answers with, under the bindings and evaluated arguments put
/// before it (`let`s, and `case e as v of _ -> ..` with a single default alternative).
fn effect_form(mut e: &Core) -> &Core {
    loop {
        match e {
            Core::Let(_, b) => e = b,
            Core::Case(_, _, alts) if matches!(&alts[..], [Alt::Default(_)]) => {
                let [Alt::Default(b)] = &alts[..] else { unreachable!() };
                e = b;
            }
            _ => return e,
        }
    }
}

fn by_value(c: &mut Core, strict: &HashMap<String, Vec<bool>>, fresh: &mut u64) {
    match c {
        Core::Var(_) | Core::Lit(_) | Core::Fail(_) => return,
        Core::App(f, a) => {
            by_value(f, strict, fresh);
            by_value(a, strict, fresh);
        }
        Core::Lam(_, b) => by_value(b, strict, fresh),
        Core::Let(binds, body) => {
            // What the body certainly evaluates, taken before its calls are rewritten.
            let strict_binder = match &binds[..] {
                [(x, e)] => {
                    !matches!(e, Core::Lam(..) | Core::Con(..) | Core::Lit(_) | Core::Var(_))
                        && !mentions(e, x)
                        && !app_head_mentions(body, x)
                        && forced(body, strict).contains(x.as_str())
                }
                _ => false,
            };
            binds.iter_mut().for_each(|(_, r)| by_value(r, strict, fresh));
            by_value(body, strict, fresh);
            // A thunk the body certainly evaluates (through the strict functions it calls) is
            // evaluated first instead of allocated: `let y = acc * 3 + x in g (f y x)` with `f`
            // strict in its first argument and `g` in its. A binding the body calls is a
            // function (an IO or ST action): it is left for the simplifier to inline at its call
            // (evaluating it first only builds the closure).
            if strict_binder {
                let Core::Let(mut bs, body) = take(c) else { unreachable!() };
                let (x, e) = bs.pop().expect("one binding");
                *fresh += 1;
                *c = Core::Case(Box::new(e), x, vec![Alt::Default(*body)]);
            }
            return;
        }
        Core::Case(s, _, alts) => {
            by_value(s, strict, fresh);
            for a in alts {
                match a {
                    Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => by_value(b, strict, fresh),
                }
            }
        }
        Core::Con(_, args) | Core::Prim(_, args) => args.iter_mut().for_each(|a| by_value(a, strict, fresh)),
    }
    let Core::App(..) = c else { return };
    let mut n = 0;
    let mut head = &*c;
    while let Core::App(f, _) = head {
        n += 1;
        head = f;
    }
    let Core::Var(f) = head else { return };
    let Some(s) = strict.get(f) else { return };
    if n < s.len() {
        return;
    }
    // The arguments, first to last, of the spine.
    let mut spine: Vec<&mut Core> = Vec::with_capacity(n);
    let mut cur = &mut *c;
    while let Core::App(f, a) = cur {
        spine.push(&mut **a);
        cur = &mut **f;
    }
    spine.reverse();
    let mut cases = Vec::new();
    for (a, st) in spine.into_iter().zip(s) {
        if *st && !is_atom(a) && !matches!(a, Core::Lam(..)) {
            *fresh += 1;
            let v = format!("v~{fresh}");
            cases.push((v.clone(), std::mem::replace(a, Core::Var(v))));
        }
    }
    let mut e = take(c);
    for (v, a) in cases.into_iter().rev() {
        e = Core::Case(Box::new(a), v, vec![Alt::Default(e)]);
    }
    *c = e;
}

#[cfg(test)]
mod rule_tests {
    use super::*;

    fn v(n: &str) -> Core {
        Core::Var(n.into())
    }

    fn app(f: Core, args: Vec<Core>) -> Core {
        args.into_iter().fold(f, |f, a| Core::App(Box::new(f), Box::new(a)))
    }

    #[test]
    fn lifted_callback_demand_meets_partial_application_callers() {
        let fun = |name: &str, ps: &[&str], body| TopBind {
            name: name.into(),
            body: ps.iter().rev().fold(body, |body, p| Core::Lam((*p).into(), Box::new(body))),
        };
        let computation = Core::Prim("+#".into(), vec![v("n"), Core::Lit(Lit::Int(1))]);
        let mut binds = vec![
            fun("T.left", &["x", "y"], v("x")),
            fun("T.right", &["x", "y"], v("y")),
            fun("T.worker", &["callback", "n"], app(v("callback"), vec![computation.clone(), computation])),
            fun("T.wrap", &["f"], app(v("T.worker"), vec![v("f")])),
            fun("T.runLeft", &[], app(v("T.wrap"), vec![v("T.left")])),
            fun("T.runRight", &[], app(v("T.wrap"), vec![v("T.right")])),
        ];
        let original = binds[2].body.clone();
        evaluate_strict_callback_args(&mut binds);
        assert_eq!(binds[2].body, original, "neither argument is strict at every call");

        binds.pop();
        binds.push(fun("T.escape", &[], v("T.wrap")));
        evaluate_strict_callback_args(&mut binds);
        assert_eq!(binds[2].body, original, "an escaping wrapper takes unknown callbacks");

        binds.pop();
        evaluate_strict_callback_args(&mut binds);
        let (_, body) = params(&binds[2].body);
        let Core::Case(scrut, binder, alts) = body else { panic!("expected strict callback argument: {body:?}") };
        let [Alt::Default(call)] = &alts[..] else { panic!("expected a default case") };
        assert_eq!(*call, app(v("callback"), vec![v(binder), (**scrut).clone()]));
    }

    fn rule(vars: &[&str], head: &str, args: Vec<Core>, rhs: Core, act: Act) -> RuleDef {
        RuleDef { name: "t".into(), act, vars: vars.iter().map(|s| s.to_string()).collect(), head: head.into(), args, rhs }
    }

    fn rewrite_with(rules: Vec<RuleDef>, phase: u32, mut e: Core) -> Option<Core> {
        let rules = Rules { by_head: rules.into_iter().fold(HashMap::default(), |mut m: HashMap<String, Vec<RuleDef>>, r| { m.entry(r.head.clone()).or_default().push(r); m }), protected: HashSet::default(), inlines: HashMap::default() };
        let (once, dead, scrutinised) = (HashSet::default(), HashSet::default(), HashSet::default());
        let eager = EagerGlobalEnv {
            known: HashMap::default(),
            aliases: HashMap::default(),
            literals: HashMap::default(),
            arities: HashMap::default(),
            templates: HashMap::default(),
            bottom_fns: HashMap::default(),
        };
        let env = GlobalEnv::Eager(&eager);
        let mut fresh = 0;
        let no_strict_cons = HashMap::default();
        let no_local_whnf = HashMap::default();
        let mut s = Simp {
            once: &once, dead: &dead, scrutinised: &scrutinised, pending: HashMap::default(), env: &env, local_known: HashMap::default(), known_enum_tags: HashMap::default(), local_templates: HashMap::default(),
            this: "Test.x", rules: &rules, strict_cons: &no_strict_cons, phase, rule_budget: RULE_BUDGET, atoms: HashMap::default(), evaluated: HashSet::default(), caller_whnf: HashSet::default(), local_whnf: &no_local_whnf, local_arities: HashMap::default(),
            fresh: &mut fresh, budget: 0, changed: false, eval_pos: false, in_app_head: false, lam_params: Vec::new(), chr_src: HashMap::default(), word8_vars: HashSet::default(), tune: O1,
        };
        s.rewrite(&mut e).then_some(e)
    }

    #[test]
    fn fold_build_rewrites_with_further_arguments() {
        let r = builtin_rules().remove(0);
        let e = app(v("GHC.Internal.Base.foldr"), vec![v("k"), v("z"), app(v("GHC.Internal.Base.build"), vec![v("g")]), v("extra")]);
        let out = rewrite_with(vec![r], 2, e).expect("fires");
        assert_eq!(out, app(v("g"), vec![v("k"), v("z"), v("extra")]));
    }

    #[test]
    fn repeated_variables_must_match_the_same_expression() {
        // f x x = x
        let r = rule(&["x"], "T.f", vec![v("x"), v("x")], v("x"), Act::Always);
        assert!(rewrite_with(vec![r.clone()], 0, app(v("T.f"), vec![v("a"), v("a")])).is_some());
        assert!(rewrite_with(vec![r], 0, app(v("T.f"), vec![v("a"), v("b")])).is_none());
    }

    #[test]
    fn lambda_patterns_match_up_to_renaming_and_activation_is_respected() {
        // mapFB c (\y -> y) = c, active before phase 1 only
        let lam = |x: &str| Core::Lam(x.into(), Box::new(v(x)));
        let r = rule(&["c"], "T.mapFB", vec![v("c"), lam("y")], v("c"), Act::Before(1));
        let e = app(v("T.mapFB"), vec![v("k"), lam("q")]);
        assert_eq!(rewrite_with(vec![r.clone()], 2, e.clone()), Some(v("k")));
        assert!(rewrite_with(vec![r.clone()], 1, e.clone()).is_none());
        // A lambda that is not the identity does not match.
        let other = app(v("T.mapFB"), vec![v("k"), Core::Lam("q".into(), Box::new(v("w")))]);
        assert!(rewrite_with(vec![r], 2, other).is_none());
    }

    #[test]
    fn non_atomic_matches_are_shared_through_a_let() {
        // dup x = pair x x, applied to a call: the call is bound once.
        let pair = |a: Core, b: Core| Core::Con("T.P".into(), vec![a, b]);
        let r = rule(&["x"], "T.dup", vec![v("x")], pair(v("x"), v("x")), Act::Always);
        let out = rewrite_with(vec![r], 0, app(v("T.dup"), vec![app(v("T.g"), vec![v("a")])])).expect("fires");
        let Core::Let(bs, body) = out else { panic!("{out:?}") };
        assert_eq!(bs[0].1, app(v("T.g"), vec![v("a")]));
        assert_eq!(*body, pair(v(&bs[0].0), v(&bs[0].0)));
    }

    #[test]
    fn extract_rules_handles_rank2_and_constrained_wrappers() {
        let list2 = |lhs: Core, rhs: Core| {
            Core::Con(
                "Builtin.:".into(),
                vec![lhs, Core::Con("Builtin.:".into(), vec![rhs, Core::Con("Builtin.[]".into(), vec![])])],
            )
        };
        // Rank-2 binder without class constraints: `let g = g in [T.and (T.build g), g T.c T.t]`.
        let plain = TopBind {
            name: "T.$rule%0%A".into(),
            body: Core::Let(
                vec![("g".into(), v("g"))],
                Box::new(list2(
                    app(v("T.and"), vec![app(v("T.build"), vec![v("g")])]),
                    app(v("g"), vec![v("T.c"), v("T.t")]),
                )),
            ),
        };
        // Class-constrained rank-2 rule as emitted by the typechecker:
        // `\dq -> let { $rule = \arg -> let x = arg in let g = g in [T.elem d1 x (T.build g), g (T.eq d2 x) T.f]; d1 = dq; d2 = dq } in $rule`
        let inner = Core::Lam(
            "arg".into(),
            Box::new(Core::Let(
                vec![("x".into(), v("arg"))],
                Box::new(Core::Let(
                    vec![("g".into(), v("g"))],
                    Box::new(list2(
                        app(v("T.elem"), vec![v("d1"), v("x"), app(v("T.build"), vec![v("g")])]),
                        app(v("g"), vec![app(v("T.eq"), vec![v("d2"), v("x")]), v("T.f")]),
                    )),
                )),
            )),
        );
        let constrained = TopBind {
            name: "T.$rule%1%A".into(),
            body: Core::Lam(
                "dq".into(),
                Box::new(Core::Let(
                    vec![("T.$rule%1%A".into(), inner), ("d1".into(), v("dq")), ("d2".into(), v("dq"))],
                    Box::new(v("T.$rule%1%A")),
                )),
            ),
        };
        let rules = extract_rules(&[plain, constrained]);
        assert_eq!(rules.len(), 2);
        let out_and = rewrite_with(rules.clone(), 2, app(v("T.and"), vec![app(v("T.build"), vec![v("k")])]))
            .expect("and/build fires");
        assert_eq!(out_and, app(v("k"), vec![v("T.c"), v("T.t")]));
        let out_elem = rewrite_with(
            rules,
            2,
            app(v("T.elem"), vec![v("T.dEq"), v("a"), app(v("T.build"), vec![v("k")])]),
        )
        .expect("elem/build fires");
        assert_eq!(out_elem, app(v("k"), vec![app(v("T.eq"), vec![v("T.dEq"), v("a")]), v("T.f")]));
    }

    #[test]
    fn strict_con_fields_eliminate_redundant_inner_case() {
        // data Box = Box !Int  => wrapper: \x -> case x of _ -> Con("T.Box", [x])
        // consumer: \b -> case b of Box x -> case x of _ -> x
        let wrapper = TopBind {
            name: "T.Box".into(),
            body: Core::Lam(
                "x".into(),
                Box::new(Core::Case(
                    Box::new(v("x")),
                    "b0".into(),
                    vec![Alt::Default(Core::Con("T.Box".into(), vec![v("x")]))],
                )),
            ),
        };
        let consumer = TopBind {
            name: "T.get".into(),
            body: Core::Lam(
                "b".into(),
                Box::new(Core::Case(
                    Box::new(v("b")),
                    "b1".into(),
                    vec![Alt::Con(
                        "T.Box".into(),
                        vec!["y".into()],
                        Core::Case(Box::new(v("y")), "b2".into(), vec![Alt::Default(v("y"))]),
                    )],
                )),
            ),
        };
        let mut binds = vec![wrapper, consumer];
        simplify(&mut binds);
        let get_body = &binds.iter().find(|b| b.name == "T.get").expect("T.get").body;
        let Core::Lam(_, body) = get_body else { panic!("expected lam: {get_body:?}") };
        let Core::Case(_, _, alts) = body.as_ref() else { panic!("expected outer case: {body:?}") };
        let Alt::Con(_, vars, inner) = &alts[0] else { panic!("expected con alt: {alts:?}") };
        assert_eq!(inner, &v(&vars[0]), "redundant inner case on strict field should be eliminated");
    }

    #[test]
    fn float_let_into_single_case_alt_exposes_direct_forcing() {
        // \x -> let z = T.work x in case x of T.A -> T.use z; T.B -> 0#
        // `z` is only used in `T.A`, so it floats into `T.A` and avoids allocating a thunk in `T.B`.
        let mut binds = vec![TopBind {
            name: "T.f".into(),
            body: Core::Lam(
                "x".into(),
                Box::new(Core::Let(
                    vec![("z".into(), app(v("T.work"), vec![v("x")]))],
                    Box::new(Core::Case(
                        Box::new(v("x")),
                        "b0".into(),
                        vec![
                            Alt::Con("T.A".into(), vec![], app(v("T.use"), vec![v("z")])),
                            Alt::Con("T.B".into(), vec![], Core::Lit(Lit::Int(0))),
                        ],
                    )),
                )),
            ),
        }];
        simplify(&mut binds);
        let Core::Lam(_, body) = &binds[0].body else { panic!("expected lam: {:?}", binds[0].body) };
        assert!(
            matches!(body.as_ref(), Core::Case(..)),
            "expected let to float inside case alt: {body:?}",
        );
    }

    #[test]
    fn expanded_builder_ties_its_self_call_only_at_its_own_dictionaries() {
        let monad = "GHC.Internal.Base.D:Monad";
        let applic = "GHC.Internal.Base.D:Applicative";
        let functor = "GHC.Internal.Base.D:Functor";
        // The Functor of the Applicative of a Monad parameter `dm`.
        let proj = |d: &str| {
            Core::Case(
                Box::new(v(d)),
                "b1".into(),
                vec![Alt::Con(
                    monad.into(),
                    vec!["a".into(), "m2".into()],
                    Core::Case(Box::new(v("a")), "b2".into(), vec![Alt::Con(applic.into(), vec!["f".into(), "p".into()], v("f"))]),
                )],
            )
        };
        // T.$fA = \df dm -> let this = [D:Applicative (T.$fA (Functor of dm) dm) df] in this
        let builder = || TopBind {
            name: "T.$fA".into(),
            body: Core::Lam(
                "df".into(),
                Box::new(Core::Lam(
                    "dm".into(),
                    Box::new(Core::Let(
                        vec![("this".into(), Core::Con(applic.into(), vec![app(v("T.$fA"), vec![proj("dm"), v("dm")]), v("df")]))],
                        Box::new(v("this")),
                    )),
                )),
            ),
        };
        // Known instances: a Functor, an Applicative whose superclass is it, a Monad of that.
        let dicts = |use_call: Core| {
            vec![
                builder(),
                TopBind { name: "T.fun".into(), body: Core::Con(functor.into(), vec![v("T.fmap")]) },
                TopBind { name: "T.fun2".into(), body: Core::Con(functor.into(), vec![v("T.fmap")]) },
                TopBind { name: "T.app".into(), body: Core::Con(applic.into(), vec![v("T.fun"), v("T.pure")]) },
                TopBind { name: "T.mon".into(), body: Core::Con(monad.into(), vec![v("T.app"), v("T.bind")]) },
                TopBind { name: "T.use".into(), body: use_call },
            ]
        };
        // Expanded at the Functor that is the Monad's own: the self-call is the dictionary itself.
        let mut binds = dicts(app(v("T.$fA"), vec![v("T.fun"), v("T.mon")]));
        expand_closed_dict_apps(&mut binds, 0);
        let used = &binds.iter().find(|b| b.name == "T.use").unwrap().body;
        assert!(matches!(used, Core::Con(..)) && !mentions(used, "T.$fA") && mentions(used, "T.use"), "{used:?}");
        // At another Functor (the self-call is another instance's dictionary): the call is kept.
        let mut binds = dicts(app(v("T.$fA"), vec![v("T.fun2"), v("T.mon")]));
        expand_closed_dict_apps(&mut binds, 0);
        let used = &binds.iter().find(|b| b.name == "T.use").unwrap().body;
        assert!(matches!(used, Core::Con(..)) && mentions(used, "T.$fA"), "{used:?}");
        // The builder itself is left as it is.
        assert!(mentions(&binds[0].body, "T.$fA"));
    }

    #[test]
    fn demand_flows_through_let_bindings() {
        // let y = <+# acc x> in T.f y: with `T.f` strict, `acc` and `x` are certainly evaluated.
        let e = Core::Let(
            vec![("y".into(), Core::Prim("+#".into(), vec![v("acc"), v("x")]))],
            Box::new(app(v("T.f"), vec![v("y")])),
        );
        let strict: HashMap<String, Vec<bool>> = [("T.f".to_string(), vec![true])].into_iter().collect();
        let f = forced(&e, &strict);
        assert!(f.contains("acc") && f.contains("x") && !f.contains("y"), "{f:?}");
        // A lazy callee demands nothing of the binding.
        assert!(!forced(&e, &HashMap::default()).contains("acc"));
        // A recursive binding is not looked through.
        let r = Core::Let(
            vec![("y".into(), Core::Con("T.C".into(), vec![v("y"), v("acc")]))],
            Box::new(Core::Case(Box::new(v("y")), "b".into(), vec![Alt::Default(v("y"))])),
        );
        assert!(!forced(&r, &HashMap::default()).contains("acc"));
    }

    #[test]
    fn nothing_after_an_effect_is_certain_even_under_evaluated_arguments() {
        // case (case T.g z as v of _ -> T.act v s) of (s', r) -> k: only `z` (and the action)
        // count, not `k`, which runs after the effect.
        let e = Core::Case(
            Box::new(Core::Case(
                Box::new(app(v("T.g"), vec![v("z")])),
                "v".into(),
                vec![Alt::Default(app(v("T.act"), vec![v("v"), v("s")]))],
            )),
            "b".into(),
            vec![Alt::Con("Builtin.(,)".into(), vec!["s1".into(), "r".into()], v("k"))],
        );
        let strict: HashMap<String, Vec<bool>> = [("T.g".to_string(), vec![true])].into_iter().collect();
        let f = forced(&e, &strict);
        assert!(f.contains("z") && !f.contains("k"), "{f:?}");
        // The same before the call is rewritten.
        let e = Core::Case(
            Box::new(app(v("T.act"), vec![app(v("T.g"), vec![v("z")]), v("s")])),
            "b".into(),
            vec![Alt::Con("Builtin.(,)".into(), vec!["s1".into(), "r".into()], v("k"))],
        );
        assert!(!forced(&e, &strict).contains("k"));
    }

    #[test]
    fn strict_lets_become_cases_and_lazy_ones_stay() {
        // let y = T.g a in T.f y  (f strict): y is evaluated first.
        let mk = || Core::Let(vec![("y".into(), app(v("T.g"), vec![v("a")]))], Box::new(app(v("T.f"), vec![v("y")])));
        let strict: HashMap<String, Vec<bool>> = [("T.f".to_string(), vec![true])].into_iter().collect();
        let mut e = mk();
        let mut fresh = 0;
        by_value(&mut e, &strict, &mut fresh);
        assert!(matches!(&e, Core::Case(s, b, _) if b == "y" && matches!(&**s, Core::App(..))), "{e:?}");
        // f lazy in its argument: the binding stays a let.
        let lazy: HashMap<String, Vec<bool>> = [("T.f".to_string(), vec![false])].into_iter().collect();
        let mut e = mk();
        by_value(&mut e, &lazy, &mut fresh);
        assert!(matches!(e, Core::Let(..)), "{e:?}");
        // A binding the body calls (an action `k s`) is left to be inlined at its call.
        let mut e = Core::Let(vec![("k".into(), app(v("T.g"), vec![v("a")]))], Box::new(app(v("k"), vec![v("s")])));
        by_value(&mut e, &strict, &mut fresh);
        assert!(matches!(e, Core::Let(..)), "{e:?}");
        // Used before a user error only on one branch: stays a let.
        let mut e = Core::Let(
            vec![("y".into(), app(v("T.g"), vec![v("a")]))],
            Box::new(Core::Case(
                Box::new(v("c")),
                "b".into(),
                vec![
                    Alt::Con(TRUE.into(), vec![], app(v("T.f"), vec![v("y")])),
                    Alt::Default(app(v("GHC.Internal.Err.error"), vec![v("d"), Core::Lit(Lit::Str("no".into()))])),
                ],
            )),
        );
        by_value(&mut e, &strict, &mut fresh);
        assert!(matches!(e, Core::Let(..)), "{e:?}");
    }

    #[test]
    fn certainly_evaluated_treats_pat_error_alt_as_bottom() {
        // case x of T.A -> y; _ -> patError "non-exhaustive"
        // Because the fallback is `patError`, `y` is certainly evaluated.
        let e = Core::Case(
            Box::new(v("x")),
            "b0".into(),
            vec![
                Alt::Con("T.A".into(), vec![], v("y")),
                Alt::Default(app(
                    v("GHC.Internal.Control.Exception.Base.patError"),
                    vec![Core::Lit(Lit::Str("x".into()))],
                )),
            ],
        );
        let eval = certainly_evaluated(&e);
        assert!(eval.contains("x") && eval.contains("y"), "expected both x and y evaluated: {eval:?}");
    }

    #[test]
    fn fail_application_and_case_simplify_and_propagate_strictness() {
        // App(Fail, x) -> Fail; Case(Fail, _, _) -> Fail; and App(Fail, _) is bottom in certainly_evaluated.
        let mut binds = vec![
            TopBind {
                name: "T.appFail".into(),
                body: Core::Lam(
                    "x".into(),
                    Box::new(Core::App(Box::new(Core::Fail("boom".into())), Box::new(v("x")))),
                ),
            },
            TopBind {
                name: "T.caseFail".into(),
                body: Core::Case(
                    Box::new(Core::Fail("boom".into())),
                    "b0".into(),
                    vec![Alt::Default(Core::Lit(Lit::Int(1)))],
                ),
            },
        ];
        simplify(&mut binds);
        assert!(matches!(&binds[0].body, Core::Lam(_, b) if matches!(b.as_ref(), Core::Fail(_))));
        assert!(matches!(&binds[1].body, Core::Fail(_)));

        let e = Core::Case(
            Box::new(v("x")),
            "b0".into(),
            vec![
                Alt::Con("T.A".into(), vec![], v("y")),
                Alt::Default(Core::App(Box::new(Core::Fail("pat".into())), Box::new(v("z")))),
            ],
        );
        let eval = certainly_evaluated(&e);
        assert!(eval.contains("x") && eval.contains("y"), "expected x and y evaluated: {eval:?}");
    }

    #[test]
    fn specialise_static_args_creates_direct_specialisation_for_recursive_hof() {
        // myDropWhile p xs = case xs of [] -> []; (:) h t -> case p h of True -> myDropWhile p t; _ -> xs
        // pred c = c
        // use ys = myDropWhile pred ys
        let hof = TopBind {
            name: "T.myDropWhile".into(),
            body: Core::Lam(
                "p".into(),
                Box::new(Core::Lam(
                    "xs".into(),
                    Box::new(Core::Case(
                        Box::new(v("xs")),
                        "b0".into(),
                        vec![
                            Alt::Con("Builtin.[]".into(), vec![], Core::Con("Builtin.[]".into(), vec![])),
                            Alt::Con(
                                "Builtin.:".into(),
                                vec!["h".into(), "t".into()],
                                Core::Case(
                                    Box::new(app(v("p"), vec![v("h")])),
                                    "b1".into(),
                                    vec![
                                        Alt::Con(
                                            "GHC.Types.True".into(),
                                            vec![],
                                            app(v("T.myDropWhile"), vec![v("p"), v("t")]),
                                        ),
                                        Alt::Default(v("xs")),
                                    ],
                                ),
                            ),
                        ],
                    )),
                )),
            ),
        };
        let pred = TopBind {
            name: "T.pred".into(),
            body: Core::Lam(
                "c".into(),
                Box::new(Core::Case(
                    Box::new(v("c")),
                    "bc".into(),
                    vec![Alt::Default(Core::Con("GHC.Types.True".into(), vec![]))],
                )),
            ),
        };
        let caller = TopBind {
            name: "T.use".into(),
            body: Core::Lam("ys".into(), Box::new(app(v("T.myDropWhile"), vec![v("T.pred"), v("ys")]))),
        };
        let mut binds = vec![hof, pred, caller];
        simplify(&mut binds);
        let spec = binds.iter().find(|b| b.name.contains("$spec$"));
        assert!(spec.is_some(), "expected static-arg specialisation binding in {:?}", binds.iter().map(|b| &b.name).collect::<Vec<_>>());
    }

    #[test]
    fn quotrem_pair_decomposes_and_strict_arg_case_floats() {
        // 1. case quotRemInt# x 10# of (q, r) -> q +# r  =>  no quotRemInt#, uses quotInt#
        let qr_bind = TopBind {
            name: "T.qr".into(),
            body: Core::Lam(
                "x".into(),
                Box::new(Core::Case(
                    Box::new(Core::Prim("quotRemInt#".into(), vec![v("x"), Core::Lit(Lit::Int(10))])),
                    "pair".into(),
                    vec![Alt::Con(
                        "Builtin.(,)".into(),
                        vec!["q".into(), "r".into()],
                        Core::Prim("+#".into(), vec![v("q"), v("r")]),
                    )],
                )),
            ),
        };
        // 2. Strict-first-arg function `f` applied to a `case a of _ -> b` argument floats the case outside `f`.
        //    Make `f` recursive so it is not trivially inlined into `T.caller`.
        let strict_fn = TopBind {
            name: "T.f".into(),
            body: Core::Lam(
                "n".into(),
                Box::new(Core::Case(
                    Box::new(v("n")),
                    "bn".into(),
                    vec![
                        Alt::Lit(Lit::Int(0), Core::Lit(Lit::Int(0))),
                        Alt::Default(app(v("T.f"), vec![Core::Prim("-#".into(), vec![v("n"), Core::Lit(Lit::Int(1))])])),
                    ],
                )),
            ),
        };
        let caller = TopBind {
            name: "T.caller".into(),
            body: Core::Lam(
                "x".into(),
                Box::new(app(
                    v("T.f"),
                    vec![Core::Case(
                        Box::new(v("x")),
                        "bx".into(),
                        vec![Alt::Default(Core::Prim("+#".into(), vec![v("x"), Core::Lit(Lit::Int(1))]))],
                    )],
                )),
            ),
        };
        let mut binds = vec![qr_bind, strict_fn, caller];
        simplify(&mut binds);
        fn has_prim(e: &Core, name: &str) -> bool {
            match e {
                Core::Prim(p, args) => p == name || args.iter().any(|a| has_prim(a, name)),
                Core::App(f, a) => has_prim(f, name) || has_prim(a, name),
                Core::Lam(_, b) => has_prim(b, name),
                Core::Let(bs, b) => bs.iter().any(|(_, r)| has_prim(r, name)) || has_prim(b, name),
                Core::Case(s, _, alts) => {
                    has_prim(s, name)
                        || alts.iter().any(|a| match a {
                            Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => has_prim(b, name),
                        })
                }
                Core::Con(_, args) => args.iter().any(|a| has_prim(a, name)),
                _ => false,
            }
        }
        assert!(!has_prim(&binds[0].body, "quotRemInt#"), "expected quotRemInt# decomposed: {:?}", binds[0].body);
        assert!(has_prim(&binds[0].body, "quotInt#"), "expected quotInt# after decomposition: {:?}", binds[0].body);
        assert!(
            matches!(&binds[2].body, Core::Lam(_, b) if matches!(b.as_ref(), Core::Case(s, _, _) if matches!(s.as_ref(), Core::Prim(p, _) if p == "+#"))),
            "expected Case(+#) floated out of strict call argument: {:?}",
            binds[2].body,
        );
    }

    #[test]
    fn double_prims_turn_demanded_lets_into_strict_cases() {
        let v = |s: &str| Core::Var(s.into());
        // \x y -> let dx = x -## y in dx *## dx
        let bind = TopBind {
            name: "T.sqDiff".into(),
            body: Core::Lam(
                "x".into(),
                Box::new(Core::Lam(
                    "y".into(),
                    Box::new(Core::Let(
                        vec![("dx".into(), Core::Prim("-##".into(), vec![v("x"), v("y")]))],
                        Box::new(Core::Prim("*##".into(), vec![v("dx"), v("dx")])),
                    )),
                )),
            ),
        };
        let mut binds = vec![bind];
        simplify(&mut binds);
        fn has_let(e: &Core) -> bool {
            match e {
                Core::Let(..) => true,
                Core::App(f, a) => has_let(f) || has_let(a),
                Core::Lam(_, b) => has_let(b),
                Core::Case(s, _, alts) => {
                    has_let(s)
                        || alts.iter().any(|a| match a {
                            Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => has_let(b),
                        })
                }
                Core::Con(_, args) | Core::Prim(_, args) => args.iter().any(has_let),
                _ => false,
            }
        }
        assert!(!has_let(&binds[0].body), "expected demanded Double# let to become a strict case: {:?}", binds[0].body);
    }

    #[test]
    fn split_let_groups_enables_strict_let_on_where_block() {
        let v = |s: &str| Core::Var(s.into());
        // \x y -> let { d2 = dx *## dx +## dy *## dy; dx = x -## y; dy = x +## y } in d2
        let bind = TopBind {
            name: "T.whereBlock".into(),
            body: Core::Lam(
                "x".into(),
                Box::new(Core::Lam(
                    "y".into(),
                    Box::new(Core::Let(
                        vec![
                            (
                                "d2".into(),
                                Core::Prim(
                                    "+##".into(),
                                    vec![
                                        Core::Prim("*##".into(), vec![v("dx"), v("dx")]),
                                        Core::Prim("*##".into(), vec![v("dy"), v("dy")]),
                                    ],
                                ),
                            ),
                            ("dx".into(), Core::Prim("-##".into(), vec![v("x"), v("y")])),
                            ("dy".into(), Core::Prim("+##".into(), vec![v("x"), v("y")])),
                        ],
                        Box::new(v("d2")),
                    )),
                )),
            ),
        };
        let mut binds = vec![bind];
        simplify(&mut binds);
        fn has_let(e: &Core) -> bool {
            match e {
                Core::Let(..) => true,
                Core::App(f, a) => has_let(f) || has_let(a),
                Core::Lam(_, b) => has_let(b),
                Core::Case(s, _, alts) => {
                    has_let(s)
                        || alts.iter().any(|a| match a {
                            Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => has_let(b),
                        })
                }
                Core::Con(_, args) | Core::Prim(_, args) => args.iter().any(has_let),
                _ => false,
            }
        }
        assert!(
            !has_let(&binds[0].body),
            "expected multi-binding where-block lets to split and turn into strict cases: {:?}",
            binds[0].body
        );
    }

    #[test]
    fn local_dict_with_lambda_methods_cancels_case_selection() {
        let v = |s: &str| Core::Var(s.into());
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        // let d = (let this = D:Cls (\x -> x) (T.dm this) in this)
        // in \a -> (case d of D:Cls f _ -> f a) +# (case d of D:Cls f _ -> f a)
        let dict_rhs = Core::Let(
            vec![(
                "this".into(),
                Core::Con(
                    "T.D:Cls".into(),
                    vec![
                        Core::Lam("x".into(), Box::new(v("x"))),
                        app(v("T.dm"), v("this")),
                    ],
                ),
            )],
            Box::new(v("this")),
        );
        let sel = |f_name: &str, cb: &str| {
            Core::Case(
                Box::new(v("d")),
                cb.into(),
                vec![Alt::Con(
                    "T.D:Cls".into(),
                    vec![f_name.into(), format!("{f_name}_u")],
                    app(v(f_name), v("a")),
                )],
            )
        };
        let bind = TopBind {
            name: "T.useDict".into(),
            body: Core::Let(
                vec![("d".into(), dict_rhs)],
                Box::new(Core::Lam(
                    "a".into(),
                    Box::new(Core::Prim("+#".into(), vec![sel("f1", "cb1"), sel("f2", "cb2")])),
                )),
            ),
        };
        let mut binds = vec![bind];
        simplify(&mut binds);
        fn has_case(e: &Core) -> bool {
            match e {
                Core::Case(..) => true,
                Core::App(f, a) => has_case(f) || has_case(a),
                Core::Lam(_, b) => has_case(b),
                Core::Let(bs, b) => bs.iter().any(|(_, r)| has_case(r)) || has_case(b),
                Core::Con(_, args) | Core::Prim(_, args) => args.iter().any(has_case),
                _ => false,
            }
        }
        assert!(
            !has_case(&binds[0].body),
            "expected local dictionary selectors to cancel completely: {:?}",
            binds[0].body
        );
    }

    #[test]
    fn float_top_level_self_recursive_dict_exposes_lambda_and_known_fields() {
        let v = |s: &str| Core::Var(s.into());
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        // topFn = let d = D:Cls (\x -> x) (T.dm d) in \a -> case d of D:Cls f _ -> f a
        let bind = TopBind {
            name: "T.topFn".into(),
            body: Core::Let(
                vec![(
                    "d".into(),
                    Core::Con(
                        "T.D:Cls".into(),
                        vec![
                            Core::Lam("x".into(), Box::new(v("x"))),
                            app(v("T.dm"), v("d")),
                        ],
                    ),
                )],
                Box::new(Core::Lam(
                    "a".into(),
                    Box::new(Core::Case(
                        Box::new(v("d")),
                        "cb".into(),
                        vec![Alt::Con("T.D:Cls".into(), vec!["f".into(), "u".into()], app(v("f"), v("a")))],
                    )),
                )),
            ),
        };
        let mut binds = vec![bind];
        simplify(&mut binds);
        assert!(
            matches!(binds[0].body, Core::Lam(..)),
            "expected floating top-level dict to expose outer lambda: {:?}",
            binds[0].body
        );
    }

    #[test]
    fn eta_expand_through_pat_error_and_let_fn() {
        let v = |s: &str| Core::Var(s.into());
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        // f = \x -> case x of
        //   T.A a -> let g = \s -> s in case a of _ -> g
        //   _ -> GHC.Internal.Control.Exception.Base.patError "err"
        let bind = TopBind {
            name: "T.f".into(),
            body: Core::Lam(
                "x".into(),
                Box::new(Core::Case(
                    Box::new(v("x")),
                    "cb".into(),
                    vec![
                        Alt::Con(
                            "T.A".into(),
                            vec!["a".into()],
                            Core::Let(
                                vec![("g".into(), Core::Lam("s".into(), Box::new(v("s"))))],
                                Box::new(Core::Case(
                                    Box::new(v("a")),
                                    "sq".into(),
                                    vec![Alt::Default(v("g"))],
                                )),
                            ),
                        ),
                        Alt::Default(app(
                            v("GHC.Internal.Control.Exception.Base.patError"),
                            Core::Lit(Lit::Str("err".into())),
                        )),
                    ],
                )),
            ),
        };
        let mut binds = vec![bind];
        simplify(&mut binds);
        assert_eq!(
            value_arity(&binds[0].body),
            2,
            "expected T.f to eta-expand to arity 2 through patError and let-bound g: {:?}",
            binds[0].body
        );
    }

    #[test]
    fn lambda_arguments_take_the_arguments_their_parameter_is_always_given() {
        let v = |s: &str| Core::Var(s.into());
        let app = |f: Core, args: Vec<Core>| args.into_iter().fold(f, |f, a| Core::App(Box::new(f), Box::new(a)));
        let lam = |xs: &[&str], b: Core| xs.iter().rev().fold(b, |b, x| Core::Lam((*x).into(), Box::new(b)));
        // T.bind = \m k s ok -> m s (\x s2 -> k x s2 ok): `k` always gets three arguments.
        let bind = TopBind {
            name: "T.bind".into(),
            body: lam(&["m", "k", "s", "ok"], app(v("m"), vec![v("s"), lam(&["x", "s2"], app(v("k"), vec![v("x"), v("s2"), v("ok")]))])),
        };
        // T.wrap = \p f -> T.bind p f passes `f` on; T.keep = \k -> Just k lets `k` escape.
        let wrap = TopBind { name: "T.wrap".into(), body: lam(&["p", "f"], app(v("T.bind"), vec![v("p"), v("f")])) };
        let keep = TopBind { name: "T.keep".into(), body: lam(&["k"], Core::Con("T.Just".into(), vec![v("k")])) };
        // T.use = \p -> T.wrap p (\x -> T.ret (T.g x)): the argument of T.ret is a call.
        let use_ = TopBind {
            name: "T.use".into(),
            body: lam(&["p"], app(v("T.wrap"), vec![v("p"), lam(&["x"], app(v("T.ret"), vec![app(v("T.g"), vec![v("x")])]))])),
        };
        let mut binds = vec![bind, wrap, keep, use_];
        let calls = param_call_arities(&binds);
        assert_eq!(calls.get("T.bind"), Some(&vec![2, 3, 0, 0]));
        assert_eq!(calls.get("T.wrap"), Some(&vec![2, 3]));
        assert_eq!(calls.get("T.keep"), None);
        let rules = Rules { by_head: HashMap::default(), protected: HashSet::default(), inlines: HashMap::default() };
        eta_expand(&mut binds, None, &rules);
        fn find<'a>(e: &'a Core, x: &str) -> Option<&'a Core> {
            match e {
                Core::Lam(y, _) if y == x => Some(e),
                Core::Lam(_, b) => find(b, x),
                Core::App(f, a) => find(f, x).or_else(|| find(a, x)),
                _ => None,
            }
        }
        let k = find(&binds[3].body, "x").expect("the continuation");
        assert_eq!(value_arity(k), 3, "{k:?}");
    }

    #[test]
    fn float_closed_dict_app_exposes_outer_lambda() {
        let v = |s: &str| Core::Var(s.into());
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        // f = let d = GHC.Classes.$fOrd_10 GHC.Classes.$fOrdChar_11 in \x -> T.use d x
        let bind = TopBind {
            name: "T.f".into(),
            body: Core::Let(
                vec![("d".into(), app(v("GHC.Classes.$fOrd_10"), v("GHC.Classes.$fOrdChar_11")))],
                Box::new(Core::Lam("x".into(), Box::new(app(app(v("T.use"), v("d")), v("x"))))),
            ),
        };
        let mut binds = vec![bind];
        simplify(&mut binds);
        assert!(
            matches!(binds[0].body, Core::Lam(..)),
            "expected closed $f dict application to float out of T.f: {:?}",
            binds[0].body
        );
        assert!(
            binds.iter().any(|b| b.name.starts_with("T.f%dict")),
            "expected floated dict TopBind for T.f: {:?}",
            binds
        );
    }

    #[test]
    fn cold_error_not_inlined_and_args_not_bloated() {
        let v = |s: &str| Core::Var(s.into());
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        // error = \cs msg -> <raise# (errorCallWithCallStackException msg cs)>
        // T.fmt = \x -> T.work x x
        // T.caller = \cs x -> GHC.Internal.Err.error cs (T.fmt x)
        let err_bind = TopBind {
            name: "GHC.Internal.Err.error".into(),
            body: Core::Lam(
                "cs".into(),
                Box::new(Core::Lam(
                    "msg".into(),
                    Box::new(Core::Prim(
                        "raise#".into(),
                        vec![app(
                            app(v("GHC.Internal.Exception.errorCallWithCallStackException"), v("msg")),
                            v("cs"),
                        )],
                    )),
                )),
            ),
        };
        let fmt_bind = TopBind {
            name: "T.fmt".into(),
            body: Core::Lam("x".into(), Box::new(app(app(v("T.work"), v("x")), v("x")))),
        };
        let caller = TopBind {
            name: "T.caller".into(),
            body: Core::Lam(
                "cs".into(),
                Box::new(Core::Lam(
                    "x".into(),
                    Box::new(app(app(v("GHC.Internal.Err.error"), v("cs")), app(v("T.fmt"), v("x")))),
                )),
            ),
        };
        let mut binds = vec![err_bind, fmt_bind, caller];
        simplify(&mut binds);
        let body = &binds[2].body;
        assert!(
            mentions(body, "GHC.Internal.Err.error"),
            "expected GHC.Internal.Err.error not to be inlined: {:?}",
            body
        );
        assert!(
            mentions(body, "T.fmt"),
            "expected T.fmt inside cold error argument not to be inlined: {:?}",
            body
        );
    }

    #[test]
    fn case_of_case_with_error_and_app_of_raise_collapse() {
        let v = |s: &str| Core::Var(s.into());
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        // T.f = \c y cs -> case (case c of GHC.Types.True -> y; _ -> GHC.Internal.Err.error cs "oob") as i of _ -> T.use i
        let f_bind = TopBind {
            name: "T.f".into(),
            body: Core::Lam(
                "c".into(),
                Box::new(Core::Lam(
                    "y".into(),
                    Box::new(Core::Lam(
                        "cs".into(),
                        Box::new(Core::Case(
                            Box::new(Core::Case(
                                Box::new(v("c")),
                                "cb".into(),
                                vec![
                                    Alt::Con("GHC.Types.True".into(), vec![], v("y")),
                                    Alt::Default(app(
                                        app(v("GHC.Internal.Err.error"), v("cs")),
                                        Core::Lit(Lit::Str("oob".into())),
                                    )),
                                ],
                            )),
                            "i".into(),
                            vec![Alt::Default(app(v("T.use"), v("i")))],
                        )),
                    )),
                )),
            ),
        };
        // T.g = \e x -> (<raise# e>) x
        let g_bind = TopBind {
            name: "T.g".into(),
            body: Core::Lam(
                "e".into(),
                Box::new(Core::Lam(
                    "x".into(),
                    Box::new(app(Core::Prim("raise#".into(), vec![v("e")]), v("x"))),
                )),
            ),
        };
        let mut binds = vec![f_bind, g_bind];
        simplify(&mut binds);
        // Outer case pushed only into the True branch; T.use appears once.
        assert_eq!(
            occurrences_of(&binds[0].body, "T.use"),
            1,
            "expected outer case pushed only into live branch: {:?}",
            binds[0].body
        );
        // (<raise# e>) x collapses to <raise# e>.
        let Core::Lam(_, inner) = &binds[1].body else { panic!() };
        let Core::Lam(_, body) = inner.as_ref() else { panic!() };
        assert!(
            matches!(body.as_ref(), Core::Prim(p, args) if p == "raise#" && args.len() == 1),
            "expected (<raise# e>) x to collapse to <raise# e>: {:?}",
            body
        );
    }

    #[test]
    fn inline_higher_order_local_lambda_into_loop() {
        let v = |s: &str| Core::Var(s.into());
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        // T.f = \n s0 ->
        //   let step = \j k s -> case <write# j s> as s' of _ -> k s'
        //   in let done = \s -> s
        //   in let go = \i s -> case <==# i n> as b of
        //        1# -> step i done s
        //        _  -> step i (go <+# i 1#>) s
        //   in go 0# s0
        let step_rhs = Core::Lam(
            "j".into(),
            Box::new(Core::Lam(
                "k".into(),
                Box::new(Core::Lam(
                    "s".into(),
                    Box::new(Core::Case(
                        Box::new(Core::Prim("write#".into(), vec![v("j"), v("s")])),
                        "s'".into(),
                        vec![Alt::Default(app(v("k"), v("s'")))],
                    )),
                )),
            )),
        );
        let done_rhs = Core::Lam("sd".into(), Box::new(v("sd")));
        let go_rhs = Core::Lam(
            "i".into(),
            Box::new(Core::Lam(
                "sg".into(),
                Box::new(Core::Case(
                    Box::new(Core::Prim("==#".into(), vec![v("i"), v("n")])),
                    "b".into(),
                    vec![
                        Alt::Lit(
                            Lit::Int(1),
                            app(app(app(v("step"), v("i")), v("done")), v("sg")),
                        ),
                        Alt::Default(app(
                            app(
                                app(v("step"), v("i")),
                                app(v("go"), Core::Prim("+#".into(), vec![v("i"), Core::Lit(Lit::Int(1))])),
                            ),
                            v("sg"),
                        )),
                    ],
                )),
            )),
        );
        let bind = TopBind {
            name: "T.f".into(),
            body: Core::Lam(
                "n".into(),
                Box::new(Core::Lam(
                    "s0".into(),
                    Box::new(Core::Let(
                        vec![("step".into(), step_rhs)],
                        Box::new(Core::Let(
                            vec![("done".into(), done_rhs)],
                            Box::new(Core::Let(
                                vec![("go".into(), go_rhs)],
                                Box::new(app(app(v("go"), Core::Lit(Lit::Int(0))), v("s0"))),
                            )),
                        )),
                    )),
                )),
            ),
        };
        let mut binds = vec![bind];
        simplify(&mut binds);
        assert!(
            !mentions(&binds[0].body, "step"),
            "expected local higher-order lambda `step` to be inlined and dropped: {:?}",
            binds[0].body
        );
        assert!(
            !mentions(&binds[0].body, "done"),
            "expected tiny local lambda `done` to be inlined and dropped: {:?}",
            binds[0].body
        );
    }

    #[test]
    fn float_let_out_of_foldr_enables_fold_build() {
        let v = |s: &str| Core::Var(s.into());
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        // T.f = \k z -> foldr k z (let s = T.mk 1# in build (\c n -> T.gen s c n))
        let body = Core::Lam(
            "k".into(),
            Box::new(Core::Lam(
                "z".into(),
                Box::new(app(
                    app(
                        app(v("GHC.Internal.Base.foldr"), v("k")),
                        v("z"),
                    ),
                    Core::Let(
                        vec![("s".into(), app(v("T.mk"), Core::Lit(Lit::Int(1))))],
                        Box::new(app(
                            v("GHC.Internal.Base.build"),
                            Core::Lam(
                                "c".into(),
                                Box::new(Core::Lam(
                                    "n".into(),
                                    Box::new(app(app(app(v("T.gen"), v("s")), v("c")), v("n"))),
                                )),
                            ),
                        )),
                    ),
                )),
            )),
        );
        let mut binds = vec![TopBind { name: "T.f".into(), body }];
        simplify(&mut binds);
        assert!(
            !mentions(&binds[0].body, "GHC.Internal.Base.foldr")
                && !mentions(&binds[0].body, "GHC.Internal.Base.build"),
            "expected fold/build to fire after floating let out of foldr: {:?}",
            binds[0].body
        );
    }

    #[test]
    fn float_cold_callstack_let_exposes_arity_and_eta_expansion() {
        let v = |s: &str| Core::Var(s.into());
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        // T.neg = \d -> error d "neg"
        let neg = TopBind {
            name: "T.neg".into(),
            body: Core::Lam(
                "d".into(),
                Box::new(app(
                    app(v("GHC.Internal.Err.error"), v("d")),
                    Core::Lit(Lit::Str("neg".into())),
                )),
            ),
        };
        // T.index = \dg ->
        //   let d1 = case dg as c1 of Freeze _ -> dg; _ -> Push "a" dg in
        //   let d2 = case dg as c2 of Freeze _ -> dg; _ -> Push "b" dg in
        //   \xs -> \n ->
        //     case (<# n 0#) as b of
        //       1# -> T.neg d2
        //       _ -> let err = let d3 = case d1 as c3 of Freeze _ -> d1; _ -> Push "c" d1
        //                      in \_ -> error d3 "oob" in
        //            let go = \ys -> case ys as c4 of
        //              [] -> err
        //              (:) x xs' -> let r = go xs' in \m -> case (==# m 0#) as b2 of 1# -> x; _ -> r (-# m 1#)
        //            in go xs n
        let push_case = |src: &str, c: &str, tag: &str| {
            Core::Case(
                Box::new(v(src)),
                c.into(),
                vec![
                    Alt::Con("Freeze".into(), vec!["p".into()], v(src)),
                    Alt::Default(Core::Con("Push".into(), vec![Core::Lit(Lit::Str(tag.into())), v(src)])),
                ],
            )
        };
        let go_rhs = Core::Lam(
            "ys".into(),
            Box::new(Core::Case(
                Box::new(v("ys")),
                "c4".into(),
                vec![
                    Alt::Con("Builtin.[]".into(), vec![], v("err")),
                    Alt::Con(
                        "Builtin.:".into(),
                        vec!["x".into(), "xs'".into()],
                        Core::Let(
                            vec![("r".into(), app(v("go"), v("xs'")))],
                            Box::new(Core::Lam(
                                "m".into(),
                                Box::new(Core::Case(
                                    Box::new(Core::Prim("==#".into(), vec![v("m"), Core::Lit(Lit::Int(0))])),
                                    "b2".into(),
                                    vec![
                                        Alt::Lit(Lit::Int(1), v("x")),
                                        Alt::Default(app(
                                            v("r"),
                                            Core::Prim("-#".into(), vec![v("m"), Core::Lit(Lit::Int(1))]),
                                        )),
                                    ],
                                )),
                            )),
                        ),
                    ),
                ],
            )),
        );
        let err_rhs = Core::Let(
            vec![("d3".into(), push_case("d1", "c3", "c"))],
            Box::new(Core::Lam(
                "u".into(),
                Box::new(app(
                    app(v("GHC.Internal.Err.error"), v("d3")),
                    Core::Lit(Lit::Str("oob".into())),
                )),
            )),
        );
        let index_body = Core::Lam(
            "dg".into(),
            Box::new(Core::Let(
                vec![("d1".into(), push_case("dg", "c1", "a"))],
                Box::new(Core::Let(
                    vec![("d2".into(), push_case("dg", "c2", "b"))],
                    Box::new(Core::Lam(
                        "xs".into(),
                        Box::new(Core::Lam(
                            "n".into(),
                            Box::new(Core::Case(
                                Box::new(Core::Prim("<#".into(), vec![v("n"), Core::Lit(Lit::Int(0))])),
                                "b".into(),
                                vec![
                                    Alt::Lit(Lit::Int(1), app(v("T.neg"), v("d2"))),
                                    Alt::Default(Core::Let(
                                        vec![("err".into(), err_rhs)],
                                        Box::new(Core::Let(
                                            vec![("go".into(), go_rhs)],
                                            Box::new(app(app(v("go"), v("xs")), v("n"))),
                                        )),
                                    )),
                                ],
                            )),
                        )),
                    )),
                )),
            )),
        );
        let mut binds = vec![neg, TopBind { name: "T.index".into(), body: index_body }];
        simplify(&mut binds);
        let (arity, _) = lambdas(&binds[1].body);
        assert_eq!(arity, 3, "expected T.index to float cold lets and expose arity 3: {:?}", binds[1].body);
        // Check that `go` eta-expanded to arity 2.
        let mut go_arity = None;
        fn find_go(e: &Core, out: &mut Option<usize>) {
            match e {
                Core::Lam(_, b) => find_go(b, out),
                Core::Let(bs, b) => {
                    for (n, r) in bs {
                        if n == "go" {
                            *out = Some(lambdas(r).0);
                        }
                        find_go(r, out);
                    }
                    find_go(b, out);
                }
                Core::Case(s, _, alts) => {
                    find_go(s, out);
                    for a in alts {
                        let (Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b)) = a;
                        find_go(b, out);
                    }
                }
                Core::App(f, a) => {
                    find_go(f, out);
                    find_go(a, out);
                }
                _ => {}
            }
        }
        find_go(&binds[1].body, &mut go_arity);
        assert_eq!(go_arity, Some(2), "expected inner `go` to eta-expand to arity 2: {:?}", binds[1].body);
    }

    #[test]
    fn merges_nested_same_scrutinee_cases_and_default_wrappers() {
        // case x as b1 of { A p -> p; _ -> case x as b2 of { B q -> q; _ -> case b2 as b3 of { C -> 0#; _ -> FAIL } } }
        let body = Core::Lam(
            "x".into(),
            Box::new(Core::Case(
                Box::new(v("x")),
                "b1".into(),
                vec![
                    Alt::Con("T.A".into(), vec!["p".into()], v("p")),
                    Alt::Default(Core::Case(
                        Box::new(v("x")),
                        "b2".into(),
                        vec![
                            Alt::Con("T.B".into(), vec!["q".into()], v("q")),
                            Alt::Default(Core::Case(
                                Box::new(v("b2")),
                                "b3".into(),
                                vec![
                                    Alt::Con("T.C".into(), vec![], Core::Lit(Lit::Int(0))),
                                    Alt::Default(Core::Fail("nope".into())),
                                ],
                            )),
                        ],
                    )),
                ],
            )),
        );
        let mut binds = vec![TopBind { name: "T.f".into(), body }];
        simplify(&mut binds);
        let Core::Lam(_, inner) = &binds[0].body else { panic!("expected lam") };
        let Core::Case(_, _, alts) = &**inner else { panic!("expected single case: {:?}", inner) };
        assert_eq!(alts.len(), 4, "expected A, B, C, Default in one case: {:?}", alts);
        assert!(matches!(&alts[0], Alt::Con(k, _, _) if k == "T.A"));
        assert!(matches!(&alts[1], Alt::Con(k, _, _) if k == "T.B"));
        assert!(matches!(&alts[2], Alt::Con(k, _, _) if k == "T.C"));
        assert!(matches!(&alts[3], Alt::Default(Core::Fail(_))));
    }

    #[test]
    fn folds_known_tag_to_enum_literal_in_nested_bool_case() {
        // Mirrors `div` overflow guard:
        // case tagToEnum# 0# as a of _ -> case (case a of True -> f x; _ -> case a of False -> False; _ -> FAIL) as b of { True -> err; _ -> ok }
        let inner_and = Core::Case(
            Box::new(v("a")),
            "cb1".into(),
            vec![
                Alt::Con(TRUE.into(), vec![], Core::App(Box::new(v("T.f")), Box::new(v("x")))),
                Alt::Default(Core::Case(
                    Box::new(v("a")),
                    "cb2".into(),
                    vec![
                        Alt::Con(FALSE.into(), vec![], Core::Con(FALSE.into(), vec![])),
                        Alt::Default(Core::Fail("and".into())),
                    ],
                )),
            ],
        );
        let body = Core::Lam(
            "x".into(),
            Box::new(Core::Case(
                Box::new(Core::Prim("tagToEnum#".into(), vec![Core::Lit(Lit::Int(0))])),
                "a".into(),
                vec![Alt::Default(Core::Case(
                    Box::new(inner_and),
                    "b".into(),
                    vec![
                        Alt::Con(TRUE.into(), vec![], Core::Fail("overflow".into())),
                        Alt::Default(v("x")),
                    ],
                ))],
            )),
        );
        let mut binds = vec![TopBind { name: "T.g".into(), body }];
        simplify(&mut binds);
        assert_eq!(binds[0].body, Core::Lam("x".into(), Box::new(v("x"))));
    }

    #[test]
    fn eliminates_redundant_inner_case_inside_alt_con() {
        // case x as b1 of { Pair p q -> case x as b2 of { Pair r s -> r +# s; _ -> 0# }; _ -> 1# }
        let body = Core::Lam(
            "x".into(),
            Box::new(Core::Case(
                Box::new(v("x")),
                "b1".into(),
                vec![
                    Alt::Con(
                        "T.Pair".into(),
                        vec!["p".into(), "q".into()],
                        Core::Case(
                            Box::new(v("x")),
                            "b2".into(),
                            vec![
                                Alt::Con(
                                    "T.Pair".into(),
                                    vec!["r".into(), "s".into()],
                                    Core::Prim("+#".into(), vec![v("r"), v("s")]),
                                ),
                                Alt::Default(Core::Lit(Lit::Int(0))),
                            ],
                        ),
                    ),
                    Alt::Default(Core::Lit(Lit::Int(1))),
                ],
            )),
        );
        let mut binds = vec![TopBind { name: "T.h".into(), body }];
        simplify(&mut binds);
        let Core::Lam(_, inner) = &binds[0].body else { panic!("expected lam") };
        let Core::Case(_, _, alts) = &**inner else { panic!("expected case") };
        let Alt::Con(_, _, branch) = &alts[0] else { panic!("expected Con alt") };
        assert_eq!(*branch, Core::Prim("+#".into(), vec![v("p"), v("q")]));
    }

    #[test]
    fn ties_dict_builder_knot_and_specialises_closed_dict_apps() {
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        // Base dict: T.$fOrdChar = [T.D:Ord T.cmpChar]
        let ord_char = TopBind {
            name: "T.$fOrdChar".into(),
            body: Core::Con("T.D:Ord".into(), vec![v("T.cmpChar")]),
        };
        let cmp_char = TopBind {
            name: "T.cmpChar".into(),
            body: Core::Lam(
                "x".into(),
                Box::new(Core::Lam(
                    "y".into(),
                    Box::new(Core::Prim("==#".into(), vec![v("x"), v("y")])),
                )),
            ),
        };
        // Parametric dict builder with recursive self-call:
        // T.$fOrdList = \di -> let this = [T.D:Ord (let d = T.$fOrdList di in \xs ys ->
        //   case xs of { (x:xs') -> case ys of { (y:ys') ->
        //     case di of D:Ord cmp_a -> case cmp_a x y of { 1# -> case d of D:Ord cmp_xs -> cmp_xs xs' ys'; _ -> 0# }; _ -> 0# }; _ -> 1# })] in this
        let rec_body = Core::Lam(
            "xs".into(),
            Box::new(Core::Lam(
                "ys".into(),
                Box::new(Core::Case(
                    Box::new(v("xs")),
                    "bx".into(),
                    vec![
                        Alt::Con(
                            "Builtin.:".into(),
                            vec!["x".into(), "xs'".into()],
                            Core::Case(
                                Box::new(v("ys")),
                                "by".into(),
                                vec![
                                    Alt::Con(
                                        "Builtin.:".into(),
                                        vec!["y".into(), "ys'".into()],
                                        Core::Case(
                                            Box::new(v("di")),
                                            "bd".into(),
                                            vec![Alt::Con(
                                                "T.D:Ord".into(),
                                                vec!["cmp_a".into()],
                                                Core::Case(
                                                    Box::new(app(app(v("cmp_a"), v("x")), v("y"))),
                                                    "r".into(),
                                                    vec![
                                                        Alt::Lit(
                                                            Lit::Int(1),
                                                            Core::Case(
                                                                Box::new(v("d")),
                                                                "bd2".into(),
                                                                vec![Alt::Con(
                                                                    "T.D:Ord".into(),
                                                                    vec!["cmp_xs".into()],
                                                                    app(app(v("cmp_xs"), v("xs'")), v("ys'")),
                                                                )],
                                                            ),
                                                        ),
                                                        Alt::Default(Core::Lit(Lit::Int(0))),
                                                    ],
                                                ),
                                            )],
                                        ),
                                    ),
                                    Alt::Default(Core::Lit(Lit::Int(0))),
                                ],
                            ),
                        ),
                        Alt::Default(Core::Lit(Lit::Int(1))),
                    ],
                )),
            )),
        );
        let ord_list = TopBind {
            name: "T.$fOrdList".into(),
            body: Core::Lam(
                "di".into(),
                Box::new(Core::Let(
                    vec![(
                        "this".into(),
                        Core::Con(
                            "T.D:Ord".into(),
                            vec![Core::Let(
                                vec![("d".into(), app(v("T.$fOrdList"), v("di")))],
                                Box::new(rec_body),
                            )],
                        ),
                    )],
                    Box::new(v("this")),
                )),
            ),
        };
        // Two closed dict applications that should expand once and deduplicate.
        let dict1 = TopBind { name: "T.dict1".into(), body: app(v("T.$fOrdList"), v("T.$fOrdChar")) };
        let dict2 = TopBind { name: "T.dict2".into(), body: app(v("T.$fOrdList"), v("T.$fOrdChar")) };
        let user = TopBind {
            name: "T.use".into(),
            body: Core::Lam(
                "a".into(),
                Box::new(Core::Lam(
                    "b".into(),
                    Box::new(Core::Case(
                        Box::new(v("T.dict2")),
                        "bu".into(),
                        vec![Alt::Con("T.D:Ord".into(), vec!["cmp".into()], app(app(v("cmp"), v("a")), v("b")))],
                    )),
                )),
            ),
        };
        let mut binds = vec![ord_char, cmp_char, ord_list, dict1, dict2, user];
        simplify(&mut binds);
        // 1. Builder no longer mentions itself (knot tied).
        let builder = binds.iter().find(|b| b.name == "T.$fOrdList").unwrap();
        assert!(!mentions(&builder.body, "T.$fOrdList"), "knot should eliminate self-call: {:?}", builder.body);
        // 2. dict1 expanded to known D:Ord constructor of atoms; dict2 deduplicated to dict1.
        let d1 = binds.iter().find(|b| b.name == "T.dict1").unwrap();
        let Core::Con(con, fields) = &d1.body else { panic!("expected D:Ord con: {:?}", d1.body) };
        assert_eq!(con, "T.D:Ord");
        let Core::Var(method_name) = &fields[0] else { panic!("expected floated method atom: {:?}", fields) };
        let d2 = binds.iter().find(|b| b.name == "T.dict2").unwrap();
        assert_eq!(d2.body, v("T.dict1"), "expected duplicate closed dict to alias dict1");
        // 3. Specialized method calls itself directly (no D:Ord unpack on recursive step) and inlines ==#.
        let method = binds.iter().find(|b| b.name == *method_name).unwrap();
        assert!(mentions(&method.body, method_name), "expected direct self-recursion in {}: {:?}", method_name, method.body);
        assert!(!mentions(&method.body, "T.dict1"), "expected no D:Ord unpack in {}: {:?}", method_name, method.body);
        // 4. Caller T.use calls the specialized method directly with no D:Ord unpack.
        let u = binds.iter().find(|b| b.name == "T.use").unwrap();
        assert!(mentions(&u.body, method_name), "expected T.use to call {} directly: {:?}", method_name, u.body);
        assert!(!mentions(&u.body, "T.dict2"), "expected T.use to eliminate dict2 unpack: {:?}", u.body);
    }

    #[test]
    fn recursive_local_dict_does_not_infinitely_unfold() {
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        // \y -> let d = [T.D:Loop (\x -> case d of T.D:Loop f -> f (x +# y))] in case d of T.D:Loop g -> g 1#
        let rec_field = Core::Lam(
            "x".into(),
            Box::new(Core::Case(
                Box::new(v("d")),
                "b1".into(),
                vec![Alt::Con(
                    "T.D:Loop".into(),
                    vec!["f".into()],
                    app(v("f"), Core::Prim("+#".into(), vec![v("x"), v("y")])),
                )],
            )),
        );
        let body = Core::Lam(
            "y".into(),
            Box::new(Core::Let(
                vec![("d".into(), Core::Con("T.D:Loop".into(), vec![rec_field]))],
                Box::new(Core::Case(
                    Box::new(v("d")),
                    "b2".into(),
                    vec![Alt::Con("T.D:Loop".into(), vec!["g".into()], app(v("g"), Core::Lit(Lit::Int(1))))],
                )),
            )),
        );
        let mut binds = vec![TopBind { name: "T.loop".into(), body }];
        simplify(&mut binds);
        assert_eq!(binds.len(), 1);
    }

    #[test]
    fn inline_pragma_case_of_parameter_inlines_at_known_constructor_only() {
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        // T.big {-# INLINE #-} = \m x -> case m of Nothing -> T.G (T.g x) x x ..; Just y -> T.H
        // (T.h y) y y ..: larger than the INLINE limit, but each alternative fits it (wide, not
        // deep: debug builds recurse on a small stack).
        let chain = |g: &str, a: &str| {
            let mut fields = vec![app(v(g), v(a))];
            fields.extend((0..80).map(|_| v(a)));
            Core::Con(format!("{}C", g.to_uppercase()), fields)
        };
        let big = Core::Lam(
            "m".into(),
            Box::new(Core::Lam(
                "x".into(),
                Box::new(Core::Case(
                    Box::new(v("m")),
                    "b".into(),
                    vec![
                        Alt::Con("GHC.Internal.Maybe.Nothing".into(), vec![], chain("T.g", "x")),
                        Alt::Con("GHC.Internal.Maybe.Just".into(), vec!["y".into()], chain("T.h", "y")),
                    ],
                )),
            )),
        );
        assert!(size(&big, usize::MAX) > tuning().inline_pragma_size);
        let nothing = Core::Con("GHC.Internal.Maybe.Nothing".into(), vec![]);
        let mut binds = vec![
            TopBind { name: "T.$rule%inli0%T.big%I2%A".into(), body: Core::Lit(Lit::Char('i')) },
            TopBind { name: "T.big".into(), body: big },
            TopBind { name: "T.known".into(), body: Core::Lam("z".into(), Box::new(app(app(v("T.big"), nothing), v("z")))) },
            TopBind {
                name: "T.unknown".into(),
                body: Core::Lam("n".into(), Box::new(Core::Lam("z".into(), Box::new(app(app(v("T.big"), v("n")), v("z")))))),
            },
        ];
        simplify(&mut binds);
        let body = |n: &str| binds.iter().find(|b| b.name == n).map(|b| b.body.clone()).unwrap();
        let known = body("T.known");
        assert!(!mentions(&known, "T.big") && mentions(&known, "T.g") && !mentions(&known, "T.h"), "{}", super::super::pretty::show(&known));
        assert!(mentions(&body("T.unknown"), "T.big"));
    }

    #[test]
    fn inline_pragma_applying_a_parameter_inlines_where_given_a_lambda() {
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        // T.bind {-# INLINE #-} = \m k -> T.C (k m) m m .. (over the limit, under twice it).
        let n = tuning().inline_pragma_size * 3 / 2;
        let mut fields = vec![app(v("k"), v("m"))];
        fields.extend((0..n).map(|_| v("m")));
        let body = Core::Con("T.C".into(), fields);
        let bind = Core::Lam("m".into(), Box::new(Core::Lam("k".into(), Box::new(body))));
        assert!(size(&bind, usize::MAX) > tuning().inline_pragma_size);
        let lam = Core::Lam("x".into(), Box::new(app(v("T.h"), v("x"))));
        let mut binds = vec![
            TopBind { name: "T.$rule%inli0%T.bind%I2%A".into(), body: Core::Lit(Lit::Char('i')) },
            TopBind { name: "T.bind".into(), body: bind },
            TopBind { name: "T.lam".into(), body: Core::Lam("z".into(), Box::new(app(app(v("T.bind"), v("z")), lam))) },
            TopBind { name: "T.opaque".into(), body: Core::Lam("z".into(), Box::new(Core::Lam("f".into(), Box::new(app(app(v("T.bind"), v("z")), v("f")))))) },
        ];
        simplify(&mut binds);
        let body = |n: &str| binds.iter().find(|b| b.name == n).map(|b| b.body.clone()).unwrap();
        assert!(!mentions(&body("T.lam"), "T.bind"), "{}", super::super::pretty::show(&body("T.lam")));
        assert!(mentions(&body("T.opaque"), "T.bind"));
    }

    #[test]
    fn inline_pragma_large_higher_order_template_inlines_with_multiple_fn_args() {
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        // T.merge {-# INLINE #-} = \f g x -> T.C (f x) (g x) x .. (over 2x inline_pragma_size,
        // under 10x): inlines when >=2 applied parameters receive functions, stays a call with 1 or 0.
        let n = tuning().inline_pragma_size * 4;
        let mut fields = vec![app(v("f"), v("x")), app(v("g"), v("x"))];
        fields.extend((0..n).map(|_| v("x")));
        let body = Core::Con("T.C".into(), fields);
        let merge = Core::Lam("f".into(), Box::new(Core::Lam("g".into(), Box::new(Core::Lam("x".into(), Box::new(body))))));
        assert!(size(&merge, usize::MAX) > 2 * tuning().inline_pragma_size);
        let lam1 = Core::Lam("a".into(), Box::new(app(v("T.h1"), v("a"))));
        let lam2 = Core::Lam("b".into(), Box::new(app(v("T.h2"), v("b"))));
        let mut binds = vec![
            TopBind { name: "T.$rule%inli0%T.merge%I3%A".into(), body: Core::Lit(Lit::Char('i')) },
            TopBind { name: "T.merge".into(), body: merge },
            TopBind {
                name: "T.twoFns".into(),
                body: Core::Lam("z".into(), Box::new(app(app(app(v("T.merge"), lam1.clone()), lam2), v("z")))),
            },
            TopBind {
                name: "T.oneFn".into(),
                body: Core::Lam("g".into(), Box::new(Core::Lam("z".into(), Box::new(app(app(app(v("T.merge"), lam1), v("g")), v("z")))))),
            },
            TopBind {
                name: "T.zeroFns".into(),
                body: Core::Lam("f".into(), Box::new(Core::Lam("g".into(), Box::new(Core::Lam("z".into(), Box::new(app(app(app(v("T.merge"), v("f")), v("g")), v("z")))))))),
            },
        ];
        simplify(&mut binds);
        let body = |n: &str| binds.iter().find(|b| b.name == n).map(|b| b.body.clone()).unwrap();
        assert!(!mentions(&body("T.twoFns"), "T.merge"), "{}", super::super::pretty::show(&body("T.twoFns")));
        assert!(mentions(&body("T.oneFn"), "T.merge"));
        assert!(mentions(&body("T.zeroFns"), "T.merge"));
    }

    #[test]
    fn ordinary_function_inlines_where_a_parameter_it_applies_is_given_a_function() {
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        // T.walk = \f x -> T.C (f x) x .. (over the inline limit, under the INLINE one, no
        // pragma): `analyze f g i` at `doAnalysis`. Given a lambda for f it inlines; given an
        // unknown f it stays a call.
        let mut fields = vec![app(v("f"), v("x"))];
        fields.extend((0..60).map(|_| v("x")));
        let walk = Core::Lam("f".into(), Box::new(Core::Lam("x".into(), Box::new(Core::Con("T.C".into(), fields)))));
        let lam = Core::Lam("y".into(), Box::new(app(v("T.h"), v("y"))));
        let mut binds = vec![
            TopBind { name: "T.walk".into(), body: walk },
            TopBind { name: "T.known".into(), body: Core::Lam("z".into(), Box::new(app(app(v("T.walk"), lam), v("z")))) },
            TopBind { name: "T.unknown".into(), body: Core::Lam("g".into(), Box::new(Core::Lam("z".into(), Box::new(app(app(v("T.walk"), v("g")), v("z")))))) },
            TopBind { name: "T.unknown2".into(), body: Core::Lam("g".into(), Box::new(Core::Lam("z".into(), Box::new(app(app(v("T.walk"), v("g")), v("z")))))) },
        ];
        simplify(&mut binds);
        let body = |n: &str| binds.iter().find(|b| b.name == n).map(|b| b.body.clone()).unwrap();
        assert!(!mentions(&body("T.known"), "T.walk"), "{}", super::super::pretty::show(&body("T.known")));
        assert!(mentions(&body("T.unknown"), "T.walk"));
    }

    #[test]
    fn interesting_argument_inlining_does_not_unroll_mutual_recursion() {
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        // T.ping k n = case n of 0 -> []; _ -> T.C (k n) n .. (T.pong k n), T.pong the same
        // calling T.ping: each is a small function applying k, called with lambdas from many
        // places. Inlining them there would unroll the cycle (review of #176: -O2 compile 8 s ->
        // 56 s); they stay calls.
        let side = |me: &str, other: &str| {
            let mut fields = vec![app(v("k"), v("n")), app(app(v(other), v("k")), v("n"))];
            fields.extend((0..45).map(|_| v("n")));
            let _ = me;
            Core::Lam("k".into(), Box::new(Core::Lam("n".into(), Box::new(Core::Case(
                Box::new(v("n")),
                "b".into(),
                vec![
                    Alt::Lit(Lit::Int(0), Core::Con("Builtin.[]".into(), vec![])),
                    Alt::Default(Core::Con("T.C".into(), fields)),
                ],
            )))))
        };
        let mut binds = vec![
            TopBind { name: "T.ping".into(), body: side("T.ping", "T.pong") },
            TopBind { name: "T.pong".into(), body: side("T.pong", "T.ping") },
        ];
        for i in 0..10 {
            let lam = Core::Lam("x".into(), Box::new(Core::Prim("*#".into(), vec![v("x"), Core::Lit(Lit::Int(i))])));
            binds.push(TopBind { name: format!("T.h{i}"), body: Core::Lam("m".into(), Box::new(app(app(v("T.ping"), lam), v("m")))) });
        }
        simplify(&mut binds);
        let total: usize = binds.iter().map(|b| size(&b.body, usize::MAX)).sum();
        for b in binds.iter().filter(|b| b.name.starts_with("T.h")) {
            assert!(mentions(&b.body, "T.ping") || mentions(&b.body, "T.pong"), "{} = {}", b.name, super::super::pretty::show(&b.body));
        }
        assert!(total < 600, "program grew to {total} nodes");
    }

    #[test]
    fn inline_pragma_inlines_at_the_arguments_its_definition_names() {
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        // The original two lambdas name m and k. Simplification exposes the two
        // returned lambdas, as in Parsec's `parserBind m k = ParsecT $ \s .. -> ...`.
        // The INLINE binding inlines with m and k alone, while the plain binding stays a call.
        let body = |k: &str| {
            let mut fields = vec![app(v(k), app(v("m"), v("s")))];
            // Above the ordinary function limit, within the INLINE function-argument limit.
            fields.extend((0..150).map(|_| v("t")));
            let run = Core::Lam("s".into(), Box::new(Core::Lam("t".into(), Box::new(Core::Con("T.C".into(), fields)))));
            let rhs = Core::Let(vec![("run".into(), run)], Box::new(v("run")));
            Core::Lam("m".into(), Box::new(Core::Lam(k.into(), Box::new(rhs))))
        };
        let lam = || Core::Lam("x".into(), Box::new(app(v("T.h"), v("x"))));
        let mut binds = vec![
            TopBind { name: "T.$rule%inli0%T.bind%I2%A".into(), body: Core::Lit(Lit::Char('i')) },
            TopBind { name: "T.bind".into(), body: body("k") },
            TopBind { name: "T.plain".into(), body: body("k") },
            TopBind { name: "T.use".into(), body: Core::Lam("z".into(), Box::new(app(app(v("T.bind"), v("z")), lam()))) },
            TopBind { name: "T.usePlain".into(), body: Core::Lam("z".into(), Box::new(app(app(v("T.plain"), v("z")), lam()))) },
            TopBind { name: "T.usePlain2".into(), body: Core::Lam("z".into(), Box::new(app(app(v("T.plain"), v("z")), v("T.h")))) },
        ];
        simplify(&mut binds);
        let body = |n: &str| binds.iter().find(|b| b.name == n).map(|b| b.body.clone()).unwrap();
        assert!(!mentions(&body("T.use"), "T.bind"), "{}", super::super::pretty::show(&body("T.use")));
        assert!(mentions(&body("T.usePlain"), "T.plain"));
    }

    #[test]
    fn inline_instance_signature_counts_evidence_before_source_arguments() {
        let method = "T.$fC%mi";
        let result = app(v("T.use"), vec![v("imd%1"), v("x"), v("y")]);
        let body = ["imd%1", "x", "y", "z", "w"].into_iter().rev()
            .fold(result, |body, p| Core::Lam(p.into(), Box::new(body)));
        let partial = app(v(method), vec![v("T.evidence"), v("T.x")]);
        let mut binds = vec![
            inline_marker(method, "I2%F0"),
            TopBind { name: method.into(), body },
            TopBind { name: "T.partial".into(), body: partial.clone() },
            TopBind { name: "T.saturated".into(), body: app(partial, vec![v("T.y")]) },
        ];

        assert_eq!(extract_inlines(&binds).get(method), Some(&(true, Act::From(0), 3)));
        simplify(&mut binds);
        assert!(mentions(&binds[2].body, method));
        assert!(!mentions(&binds[3].body, method));
    }

    #[test]
    fn expanded_dictionary_fields_keep_their_own_inline_markers() {
        let method = || Core::Lam("x".into(), Box::new(Core::Lam("y".into(), Box::new(v("x")))));
        let mut binds = vec![
            TopBind { name: "T.evidence".into(), body: Core::Con("T.D:Evidence".into(), vec![]) },
            TopBind {
                name: "T.$fClass".into(),
                body: Core::Lam("di%1".into(), Box::new(Core::Con("T.D:Class".into(), vec![method(), method()]))),
            },
            TopBind { name: "T.dict".into(), body: app(v("T.$fClass"), vec![v("T.evidence")]) },
            inline_marker(&crate::rename::inline_field_target("T.$fClass", 0), "I1%F0"),
            inline_marker(&crate::rename::inline_field_target("T.$fClass", 1), "I0%B1"),
        ];
        expand_closed_dict_apps(&mut binds, 0);
        let mut budget = usize::MAX;
        float_con_fields(&mut binds, 0, &mut budget);

        let pragmas = extract_inlines(&binds);
        assert_eq!(pragmas.get("T.dict%f0"), Some(&(true, Act::From(0), 1)));
        assert_eq!(pragmas.get("T.dict%f1"), Some(&(true, Act::Before(1), 0)));
    }

    #[test]
    fn inline_pragma_keeps_arity_when_an_earlier_phase_exposes_lambdas() {
        let lam = |p: &str, body| Core::Lam(p.into(), Box::new(body));
        let app = |f, a| Core::App(Box::new(f), Box::new(a));
        // Phase 2 reduces the beta redex and exposes three extra lambdas before INLINE
        // activates in phase 1. Only the call supplying both original arguments can inline.
        let result = Core::Con("T.Result".into(), ["x", "y", "a", "b", "c"].map(v).to_vec());
        let returned = lam("a", lam("b", lam("c", result)));
        let f = lam("first", lam("y", app(lam("x", returned), v("first"))));
        let partial = app(v("T.f"), v("T.arg"));
        let mut binds = vec![
            TopBind { name: "T.$rule%inli0%T.f%I2%F1".into(), body: Core::Lit(Lit::Char('i')) },
            TopBind { name: "T.f".into(), body: f },
            TopBind { name: "T.partial".into(), body: partial.clone() },
            TopBind { name: "T.saturated".into(), body: app(partial, v("T.arg")) },
        ];
        simplify(&mut binds);

        assert!(mentions(&binds[2].body, "T.f"));
        assert!(!mentions(&binds[3].body, "T.f"));
        assert_eq!(lambdas(&binds[3].body).0, 3);
    }

    #[test]
    fn eta_expands_through_a_let_of_nested_constructors() {
        // T.f = \xs -> case xs of [] -> \s -> s; c : cs -> let j = Just (c, cs) in \s -> (s, j):
        // building `j` is only allocation, so `f` takes `s` too (parsec's inlined `uncons`).
        let pair = Core::Con("Builtin.(,)".into(), vec![v("c"), v("cs")]);
        let body = Core::Lam(
            "xs".into(),
            Box::new(Core::Case(
                Box::new(v("xs")),
                "b".into(),
                vec![
                    Alt::Con("Builtin.[]".into(), vec![], Core::Lam("s".into(), Box::new(v("s")))),
                    Alt::Con(
                        "Builtin.:".into(),
                        vec!["c".into(), "cs".into()],
                        Core::Let(
                            vec![("j".into(), Core::Con("GHC.Internal.Maybe.Just".into(), vec![pair]))],
                            Box::new(Core::Lam("s2".into(), Box::new(Core::Con("Builtin.(,)".into(), vec![v("s2"), v("j")])))),
                        ),
                    ),
                ],
            )),
        );
        let mut binds = vec![TopBind { name: "T.f".into(), body }];
        let rules = Rules { by_head: HashMap::default(), protected: HashSet::default(), inlines: HashMap::default() };
        let changed = eta_expand(&mut binds, None, &rules);
        assert!(changed.contains("T.f"));
        assert_eq!(params(&binds[0].body).0.len(), 2, "{}", super::super::pretty::show(&binds[0].body));
    }

    #[test]
    fn inlines_known_scrutinee_join_points_into_single_case() {
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        // Simulates GHC's list `compare` pattern-match chain:
        // \xs ys ->
        //   let k1 = \u1 ->
        //     let k2 = \u2 -> case xs of
        //       Builtin.: x xs' -> case ys of { Builtin.: y ys' -> app(app(T.step, x), y); _ -> Fail }
        //       _ -> Fail
        //     in case xs of
        //       Builtin.: _ _ -> case ys of { Builtin.[] -> GHC.Types.GT; _ -> k2 () }
        //       _ -> k2 ()
        //   in case xs of
        //     Builtin.[] -> case ys of { Builtin.[] -> GHC.Types.EQ; _ -> k1 () }
        //     _ -> k1 ()
        let unit = Core::Con("Builtin.()".into(), vec![]);
        let k2_body = Core::Lam(
            "u2".into(),
            Box::new(Core::Case(
                Box::new(v("xs")),
                "b_k2x".into(),
                vec![
                    Alt::Con(
                        "Builtin.:".into(),
                        vec!["x".into(), "xs'".into()],
                        Core::Case(
                            Box::new(v("ys")),
                            "b_k2y".into(),
                            vec![
                                Alt::Con(
                                    "Builtin.:".into(),
                                    vec!["y".into(), "ys'".into()],
                                    app(app(v("T.step"), v("x")), v("y")),
                                ),
                                Alt::Default(Core::Fail("exhaust".into())),
                            ],
                        ),
                    ),
                    Alt::Default(Core::Fail("exhaust".into())),
                ],
            )),
        );
        let k1_body = Core::Lam(
            "u1".into(),
            Box::new(Core::Let(
                vec![("k2".into(), k2_body)],
                Box::new(Core::Case(
                    Box::new(v("xs")),
                    "b_k1x".into(),
                    vec![
                        Alt::Con(
                            "Builtin.:".into(),
                            vec!["x1".into(), "xs1".into()],
                            Core::Case(
                                Box::new(v("ys")),
                                "b_k1y".into(),
                                vec![
                                    Alt::Con("Builtin.[]".into(), vec![], Core::Con("GHC.Types.GT".into(), vec![])),
                                    Alt::Default(app(v("k2"), unit.clone())),
                                ],
                            ),
                        ),
                        Alt::Default(app(v("k2"), unit.clone())),
                    ],
                )),
            )),
        );
        let outer = Core::Lam(
            "xs".into(),
            Box::new(Core::Lam(
                "ys".into(),
                Box::new(Core::Let(
                    vec![("k1".into(), k1_body)],
                    Box::new(Core::Case(
                        Box::new(v("xs")),
                        "b_ox".into(),
                        vec![
                            Alt::Con(
                                "Builtin.[]".into(),
                                vec![],
                                Core::Case(
                                    Box::new(v("ys")),
                                    "b_oy".into(),
                                    vec![
                                        Alt::Con("Builtin.[]".into(), vec![], Core::Con("GHC.Types.EQ".into(), vec![])),
                                        Alt::Default(app(v("k1"), unit.clone())),
                                    ],
                                ),
                            ),
                            Alt::Default(app(v("k1"), unit)),
                        ],
                    )),
                )),
            )),
        );
        let mut binds = vec![TopBind { name: "T.cmp".into(), body: outer }];
        simplify(&mut binds);
        let body = &binds[0].body;
        assert!(!mentions(body, "k1"), "expected k1 join point to be eliminated: {:?}", body);
        assert!(!mentions(body, "k2"), "expected k2 join point to be eliminated: {:?}", body);
        // Should now be `\xs ys -> case xs of { [] -> ...; (:) -> ... }` with no Let.
        let Core::Lam(_, b1) = body else { panic!("expected Lam") };
        let Core::Lam(_, b2) = b1.as_ref() else { panic!("expected Lam") };
        let Core::Case(s, _, alts) = b2.as_ref() else { panic!("expected single outer Case: {:?}", b2) };
        assert_eq!(**s, v("xs"));
        assert!(alts.iter().any(|a| matches!(a, Alt::Con(k, _, _) if k == "Builtin.[]")));
        assert!(alts.iter().any(|a| matches!(a, Alt::Con(k, _, _) if k == "Builtin.:")));
    }

    #[test]
    fn pushes_small_multi_alt_case_into_known_constructor_results() {
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        // \u v xs ys ->
        //   case (case u of { 1# -> EQ; _ -> case v of { 1# -> LT; _ -> GT } }) as scrut of
        //     EQ -> T.rec xs ys
        //     _  -> scrut
        let inner = Core::Case(
            Box::new(v("u")),
            "bu".into(),
            vec![
                Alt::Lit(Lit::Int(1), Core::Con("GHC.Types.EQ".into(), vec![])),
                Alt::Default(Core::Case(
                    Box::new(v("v")),
                    "bv".into(),
                    vec![
                        Alt::Lit(Lit::Int(1), Core::Con("GHC.Types.LT".into(), vec![])),
                        Alt::Default(Core::Con("GHC.Types.GT".into(), vec![])),
                    ],
                )),
            ],
        );
        let outer = Core::Case(
            Box::new(inner),
            "scrut".into(),
            vec![
                Alt::Con("GHC.Types.EQ".into(), vec![], app(app(v("T.rec"), v("xs")), v("ys"))),
                Alt::Default(v("scrut")),
            ],
        );
        let body = Core::Lam(
            "u".into(),
            Box::new(Core::Lam(
                "v".into(),
                Box::new(Core::Lam("xs".into(), Box::new(Core::Lam("ys".into(), Box::new(outer))))),
            )),
        );
        let mut binds = vec![TopBind { name: "T.rec".into(), body }];
        simplify(&mut binds);
        let (_, inner_res) = params(&binds[0].body);
        let Core::Case(s, _, alts) = inner_res else { panic!("expected outer Case on u: {:?}", inner_res) };
        assert_eq!(**s, v("u"));
        // Branch `1#` must directly call `T.rec xs ys` without constructing `GHC.Types.EQ`.
        let eq_alt = alts.iter().find(|a| matches!(a, Alt::Lit(Lit::Int(1), _))).expect("1# alt");
        let Alt::Lit(_, eq_body) = eq_alt else { unreachable!() };
        assert_eq!(*eq_body, app(app(v("T.rec"), v("xs")), v("ys")));
    }

    #[test]
    fn case_of_case_with_distinct_known_results_pushes_any_size() {
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        // case (case T.p c of True -> Just c; _ -> Nothing) of Just x -> <big>; Nothing -> <big>:
        // each outer alternative is selected once, so it is pushed whatever its size and no
        // `Just` is built.
        let big = |g: &str, a: &str| {
            let mut fields = vec![app(v(g), v(a))];
            fields.extend((0..60).map(|_| v(a)));
            Core::Con(format!("{}C", g.to_uppercase()), fields)
        };
        let inner = Core::Case(
            Box::new(app(v("T.p"), v("c"))),
            "bi".into(),
            vec![
                Alt::Con("GHC.Types.True".into(), vec![], Core::Con("GHC.Internal.Maybe.Just".into(), vec![v("c")])),
                Alt::Default(Core::Con("GHC.Internal.Maybe.Nothing".into(), vec![])),
            ],
        );
        let outer = Core::Case(
            Box::new(inner),
            "bo".into(),
            vec![
                Alt::Con("GHC.Internal.Maybe.Just".into(), vec!["x".into()], big("T.g", "x")),
                Alt::Con("GHC.Internal.Maybe.Nothing".into(), vec![], big("T.h", "c")),
                Alt::Default(Core::Fail("exhaust".into())),
            ],
        );
        let mut binds = vec![TopBind { name: "T.f".into(), body: Core::Lam("c".into(), Box::new(outer)) }];
        simplify(&mut binds);
        let shown = super::super::pretty::show(&binds[0].body);
        assert!(!shown.contains("Maybe.Just") && !shown.contains("Maybe.Nothing"), "{shown}");
    }

    #[test]
    fn case_of_case_routes_through_a_case_of_a_field() {
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        // Parsec's inlined `uncons`: case (case xs of [] -> (s, Nothing); c : cs -> (s, Just (c,
        // cs))) of (s', r) -> case r of Nothing -> <big>; Just p -> <big>. Both results select
        // the pair alternative, but different alternatives of `case r`: nothing is built.
        let big = |g: &str, a: &str| {
            let mut fields = vec![app(v(g), v(a))];
            fields.extend((0..60).map(|_| v(a)));
            Core::Con(format!("{}C", g.to_uppercase()), fields)
        };
        let pair = |a: Core, b: Core| Core::Con("Builtin.(,)".into(), vec![a, b]);
        let inner = Core::Case(
            Box::new(v("xs")),
            "bx".into(),
            vec![
                Alt::Con("Builtin.[]".into(), vec![], pair(v("s"), Core::Con("GHC.Internal.Maybe.Nothing".into(), vec![]))),
                Alt::Con(
                    "Builtin.:".into(),
                    vec!["c".into(), "cs".into()],
                    pair(v("s"), Core::Con("GHC.Internal.Maybe.Just".into(), vec![pair(v("c"), v("cs"))])),
                ),
            ],
        );
        let outer = Core::Case(
            Box::new(inner),
            "bo".into(),
            vec![Alt::Con(
                "Builtin.(,)".into(),
                vec!["s2".into(), "r".into()],
                Core::Case(
                    Box::new(v("r")),
                    "br".into(),
                    vec![
                        Alt::Con("GHC.Internal.Maybe.Nothing".into(), vec![], big("T.g", "s2")),
                        Alt::Con("GHC.Internal.Maybe.Just".into(), vec!["p".into()], big("T.h", "p")),
                    ],
                ),
            )],
        );
        let body = Core::Lam("xs".into(), Box::new(Core::Lam("s".into(), Box::new(outer))));
        let mut binds = vec![TopBind { name: "T.f".into(), body }];
        simplify(&mut binds);
        let shown = super::super::pretty::show(&binds[0].body);
        assert!(!shown.contains("Maybe.Just") && !shown.contains("Maybe.Nothing"), "{shown}");
        assert_eq!(shown.matches("T.g").count(), 1, "{shown}");
    }

    #[test]
    fn push_small_case_skips_bottom_and_pushes_one_level_for_when() {
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        // Simulates `when cond bigAction >> next` in an ST/IO loop:
        // case (case cond of
        //   True -> <inner case with 5 non-bottom leaves + bottom error arms>
        //   False -> [Builtin.(,) s ()]) of
        //   Builtin.(,) s' _ -> T.next s'
        // Even though the True branch has > PUSH_RESULTS leaves, pushing one level cancels the
        // False-branch tuple allocation `[Builtin.(,) s ()]` directly into `T.next s`.
        let err = app(app(v("GHC.Internal.Err.error"), v("cs")), Core::Lit(Lit::Str("oob".into())));
        let mk_branch = |tag: i64| app(v("T.step"), Core::Lit(Lit::Int(tag)));
        let big_arm = Core::Case(
            Box::new(v("k")),
            "bk".into(),
            vec![
                Alt::Lit(Lit::Int(1), mk_branch(1)),
                Alt::Lit(Lit::Int(2), mk_branch(2)),
                Alt::Lit(Lit::Int(3), mk_branch(3)),
                Alt::Lit(Lit::Int(4), mk_branch(4)),
                Alt::Lit(Lit::Int(5), mk_branch(5)),
                Alt::Default(err.clone()),
            ],
        );
        let when_expr = Core::Case(
            Box::new(v("cond")),
            "bc".into(),
            vec![
                Alt::Con("GHC.Types.True".into(), vec![], big_arm),
                Alt::Con(
                    "GHC.Types.False".into(),
                    vec![],
                    Core::Con("Builtin.(,)".into(), vec![v("s"), Core::Con("Builtin.()".into(), vec![])]),
                ),
            ],
        );
        let outer = Core::Case(
            Box::new(when_expr),
            "cb".into(),
            vec![Alt::Con("Builtin.(,)".into(), vec!["s'".into(), "u".into()], app(v("T.next"), v("s'")))],
        );
        let body = Core::Lam(
            "cond".into(),
            Box::new(Core::Lam(
                "k".into(),
                Box::new(Core::Lam("s".into(), Box::new(outer))),
            )),
        );
        let mut binds = vec![
            TopBind { name: "T.loop".into(), body },
            TopBind { name: "T.next".into(), body: Core::Lam("x".into(), Box::new(app(v("T.ext"), v("x")))) },
            TopBind { name: "T.step".into(), body: Core::Lam("x".into(), Box::new(app(v("T.ext"), v("x")))) },
        ];
        simplify(&mut binds);
        let (_, inner_res) = params(&binds[0].body);
        let Core::Case(s, _, alts) = inner_res else { panic!("expected outer Case on cond: {:?}", inner_res) };
        assert_eq!(**s, v("cond"));
        let false_alt = alts
            .iter()
            .find(|a| matches!(a, Alt::Con(c, _, _) if c == "GHC.Types.False"))
            .expect("False alt");
        let Alt::Con(_, _, false_body) = false_alt else { unreachable!() };
        assert_eq!(
            *false_body,
            app(v("T.ext"), v("s")),
            "False branch must cancel Builtin.(,) allocation directly into T.next s"
        );
    }

    #[test]
    fn speculate_whnf_let_and_con_args_flattens_double_chain() {
        // Inside a lambda, after forcing d2, dx, ax, ay, mass:
        // let f = case <sqrtDouble# d2> as u1 of _ -> </## mass u1>
        // in [Builtin.(,) (case <*## f dx> as u2 of _ -> <+## ax u2>) ay]
        // Both `f` and the first pair field must be speculated into flat `Core::Case` chains
        // with atomic arguments to `Builtin.(,)`.
        let sqrt_e = Core::Case(
            Box::new(Core::Prim("sqrtDouble#".into(), vec![v("d2")])),
            "u1".into(),
            vec![Alt::Default(Core::Prim("/##".into(), vec![v("mass"), v("u1")]))],
        );
        let field1 = Core::Case(
            Box::new(Core::Prim("*##".into(), vec![v("f"), v("dx")])),
            "u2".into(),
            vec![Alt::Default(Core::Prim("+##".into(), vec![v("ax"), v("u2")]))],
        );
        let let_e = Core::Let(
            vec![("f".into(), sqrt_e)],
            Box::new(Core::Con("Builtin.(,)".into(), vec![field1, v("ay")])),
        );
        let wrap_force = |var: &str, inner: Core| {
            Core::Case(Box::new(v(var)), format!("b_{var}"), vec![Alt::Default(inner)])
        };
        let body = Core::Lam(
            "d2".into(),
            Box::new(Core::Lam(
                "dx".into(),
                Box::new(Core::Lam(
                    "ax".into(),
                    Box::new(Core::Lam(
                        "ay".into(),
                        Box::new(Core::Lam(
                            "mass".into(),
                            Box::new(wrap_force(
                                "d2",
                                wrap_force(
                                    "dx",
                                    wrap_force("ax", wrap_force("ay", wrap_force("mass", let_e))),
                                ),
                            )),
                        )),
                    )),
                )),
            )),
        );
        let mut binds = vec![TopBind { name: "T.pull".into(), body }];
        simplify(&mut binds);
        fn assert_no_let_and_atomic_con(e: &Core) {
            match e {
                Core::Let(..) => panic!("unexpected Let remaining after speculation: {e:?}"),
                Core::Con(k, args) => {
                    assert_eq!(k, "Builtin.(,)");
                    assert!(args.iter().all(is_atom), "expected atomic Con args, got: {args:?}");
                }
                Core::Case(_, _, alts) => {
                    for a in alts {
                        let (Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b)) = a;
                        assert_no_let_and_atomic_con(b);
                    }
                }
                Core::Lam(_, b) => assert_no_let_and_atomic_con(b),
                _ => {}
            }
        }
        assert_no_let_and_atomic_con(&binds[0].body);
    }

    #[test]
    fn speculate_does_not_force_unevaluated_operands() {
        // `a` is NOT evaluated: speculating `a +# 1#` inside a lazy pair would change semantics
        // if `a` diverges and the first component is never demanded.
        let pair = Core::Con(
            "Builtin.(,)".into(),
            vec![Core::Prim("+#".into(), vec![v("a"), Core::Lit(Lit::Int(1))]), v("b")],
        );
        let body = Core::Lam("a".into(), Box::new(Core::Lam("b".into(), Box::new(pair))));
        let mut binds = vec![TopBind { name: "T.lazy_pair".into(), body }];
        simplify(&mut binds);
        let (_, inner) = params(&binds[0].body);
        assert!(
            matches!(inner, Core::Con(k, _) if k == "Builtin.(,)"),
            "must not hoist primop on unevaluated operand out of Con: {inner:?}"
        );
    }

    #[test]
    fn speculate_does_not_turn_let_bound_con_into_thunk() {
        // `let p = Just (x +# 1#) in T.use p p` where `x` is evaluated:
        // `p` is a value (Core::Con) bound in a non-eval position; we must not wrap `p`'s RHS in
        // a `Core::Case`, which would turn `p` from a WHNF constructor into a thunk.
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        let p_rhs = Core::Con(
            "GHC.Maybe.Just".into(),
            vec![Core::Prim("+#".into(), vec![v("x"), Core::Lit(Lit::Int(1))])],
        );
        let inner = Core::Let(
            vec![("p".into(), p_rhs)],
            Box::new(app(app(v("T.use"), v("p")), v("p"))),
        );
        let body = Core::Lam(
            "x".into(),
            Box::new(Core::Case(Box::new(v("x")), "bx".into(), vec![Alt::Default(inner)])),
        );
        let mut binds = vec![TopBind { name: "T.keep_con".into(), body }];
        simplify(&mut binds);
        fn find_p_rhs(e: &Core) -> Option<&Core> {
            match e {
                Core::Lam(_, b) => find_p_rhs(b),
                Core::Case(_, _, alts) => alts.iter().find_map(|a| {
                    let (Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b)) = a;
                    find_p_rhs(b)
                }),
                Core::Let(bs, body) => bs
                    .iter()
                    .find(|(n, _)| n == "p")
                    .map(|(_, r)| r)
                    .or_else(|| find_p_rhs(body)),
                _ => None,
            }
        }
        let rhs = find_p_rhs(&binds[0].body).expect("let binding p should remain");
        assert!(
            matches!(rhs, Core::Con(k, _) if k == "GHC.Maybe.Just"),
            "let-bound constructor must remain a Core::Con value, got: {rhs:?}"
        );
    }

    #[test]
    fn case_of_atomic_literal_default_eliminates() {
        // `case 0.01## as bb of _ -> <+## x bb>` simplifies to `<+## x 0.01##>`.
        let expr = Core::Case(
            Box::new(Core::Lit(Lit::Double(0.01))),
            "bb".into(),
            vec![Alt::Default(Core::Prim("+##".into(), vec![v("x"), v("bb")]))],
        );
        let body = Core::Lam("x".into(), Box::new(expr));
        let mut binds = vec![TopBind { name: "T.lit_case".into(), body }];
        simplify(&mut binds);
        let (_, inner) = params(&binds[0].body);
        assert_eq!(
            *inner,
            Core::Prim("+##".into(), vec![v("x"), Core::Lit(Lit::Double(0.01))]),
            "atomic literal default case must fold away"
        );
    }

    #[test]
    fn whole_program_caller_whnf_speculates_lazy_recursive_tree_args() {
        // Recursive bintrees-style builder: `v` is never forced in `build`, only stored in
        // `Tip v` / `Node v ...` and used in arithmetic inside lazy child thunks. Under
        // whole-program simplification, `Main.main` passes literal `1#` and recursive calls pass
        // `2*v` / `2*v+1`, so the arithmetic is speculated inside each child thunk while the
        // `Node` children themselves remain lazy.
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        let build_body = Core::Lam(
            "d".into(),
            Box::new(Core::Lam(
                "v".into(),
                Box::new(Core::Case(
                    Box::new(Core::Prim("<=#".into(), vec![v("d"), Core::Lit(Lit::Int(0))])),
                    "c".into(),
                    vec![
                        Alt::Lit(Lit::Int(1), Core::Con("Main.Tip".into(), vec![v("v")])),
                        Alt::Default(Core::Con(
                            "Main.Node".into(),
                            vec![
                                v("v"),
                                app(
                                    app(
                                        v("Main.build"),
                                        Core::Prim("-#".into(), vec![v("d"), Core::Lit(Lit::Int(1))]),
                                    ),
                                    Core::Prim("*#".into(), vec![Core::Lit(Lit::Int(2)), v("v")]),
                                ),
                                app(
                                    app(
                                        v("Main.build"),
                                        Core::Prim("-#".into(), vec![v("d"), Core::Lit(Lit::Int(1))]),
                                    ),
                                    Core::Prim(
                                        "+#".into(),
                                        vec![
                                            Core::Prim("*#".into(), vec![Core::Lit(Lit::Int(2)), v("v")]),
                                            Core::Lit(Lit::Int(1)),
                                        ],
                                    ),
                                ),
                            ],
                        )),
                    ],
                )),
            )),
        );
        let main_body = app(
            app(v("Main.build"), Core::Lit(Lit::Int(10))),
            Core::Lit(Lit::Int(1)),
        );
        let mut binds = vec![
            TopBind { name: "Main.build".into(), body: build_body },
            TopBind { name: "Main.main".into(), body: main_body },
        ];
        simplify_whole_program(&mut binds);

        let build = binds
            .iter()
            .find(|b| b.name == "Main.build")
            .expect("Main.build should remain");

        fn find_node(e: &Core) -> Option<&[Core]> {
            match e {
                Core::Con(k, args) if k == "Main.Node" => Some(args),
                Core::Lam(_, b) => find_node(b),
                Core::Let(_, b) => find_node(b),
                Core::Case(_, _, alts) => alts.iter().find_map(|a| {
                    let (Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b)) = a;
                    find_node(b)
                }),
                _ => None,
            }
        }
        fn has_unspeculated_prim_arg_to(e: &Core, callee: &str) -> bool {
            let mut head = e;
            let mut args = Vec::new();
            while let Core::App(f, a) = head {
                args.push(a.as_ref());
                head = f;
            }
            if matches!(head, Core::Var(n) if n == callee)
                && args.iter().any(|a| matches!(a, Core::Prim(..)))
            {
                return true;
            }
            match e {
                Core::App(f, a) => {
                    has_unspeculated_prim_arg_to(f, callee) || has_unspeculated_prim_arg_to(a, callee)
                }
                Core::Lam(_, b) => has_unspeculated_prim_arg_to(b, callee),
                Core::Let(bs, b) => {
                    bs.iter().any(|(_, r)| has_unspeculated_prim_arg_to(r, callee))
                        || has_unspeculated_prim_arg_to(b, callee)
                }
                Core::Case(s, _, alts) => {
                    has_unspeculated_prim_arg_to(s, callee)
                        || alts.iter().any(|a| {
                            let (Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b)) = a;
                            has_unspeculated_prim_arg_to(b, callee)
                        })
                }
                Core::Con(_, xs) | Core::Prim(_, xs) => {
                    xs.iter().any(|x| has_unspeculated_prim_arg_to(x, callee))
                }
                Core::Var(_) | Core::Lit(_) | Core::Fail(_) => false,
            }
        }

        let node_args = find_node(&build.body).expect("Main.Node should remain in Main.build");
        assert_eq!(node_args.len(), 3);
        // Both child thunks stay inside Main.Node and speculate their arithmetic args.
        assert!(
            matches!(node_args[1], Core::Case(..)),
            "left child thunk should speculate arithmetic before recursive call, got: {:?}",
            node_args[1]
        );
        assert!(
            matches!(node_args[2], Core::Case(..)),
            "right child thunk should speculate arithmetic before recursive call, got: {:?}",
            node_args[2]
        );
        assert!(
            !has_unspeculated_prim_arg_to(&build.body, "Main.build"),
            "no unspeculated primop args should remain in calls to Main.build: {:?}",
            build.body
        );
    }

    #[test]
    fn whole_program_caller_whnf_skips_escaping_function() {
        // `Main.f` escapes as a first-class value to `Main.higher`, so `v` is NOT guaranteed
        // WHNF even though one call passes `1#`. Speculating `+# v 1#` would be unsound.
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        let f_body = Core::Lam(
            "v".into(),
            Box::new(Core::Con(
                "Main.Wrap".into(),
                vec![app(
                    v("Main.f"),
                    Core::Prim("+#".into(), vec![v("v"), Core::Lit(Lit::Int(1))]),
                )],
            )),
        );
        let main_body = Core::Con(
            "Builtin.(,)".into(),
            vec![
                app(v("Main.f"), Core::Lit(Lit::Int(1))),
                app(v("Main.higher"), v("Main.f")),
            ],
        );
        let mut binds = vec![
            TopBind { name: "Main.f".into(), body: f_body },
            TopBind { name: "Main.main".into(), body: main_body },
        ];
        simplify_whole_program(&mut binds);
        let f = binds.iter().find(|b| b.name == "Main.f").expect("Main.f should remain");
        let (_, inner) = params(&f.body);
        let Core::Con(k, args) = inner else {
            panic!("expected Main.Wrap constructor, got: {inner:?}");
        };
        assert_eq!(k, "Main.Wrap");
        assert!(
            !matches!(args[0], Core::Case(..)),
            "escaping function must not speculate arithmetic on unforced param: {:?}",
            args[0]
        );
    }

    #[test]
    fn package_simplify_skips_top_level_caller_whnf_but_analyzes_local_let() {
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        // 1) Top-level T.build in package-only simplify: external callers are unknown, so `v`
        //    cannot be assumed WHNF.
        let build_body = Core::Lam(
            "d".into(),
            Box::new(Core::Lam(
                "v".into(),
                Box::new(Core::Case(
                    Box::new(Core::Prim("<=#".into(), vec![v("d"), Core::Lit(Lit::Int(0))])),
                    "c".into(),
                    vec![
                        Alt::Lit(Lit::Int(1), Core::Con("T.Tip".into(), vec![v("v")])),
                        Alt::Default(Core::Con(
                            "T.Node".into(),
                            vec![
                                v("v"),
                                app(
                                    app(
                                        v("T.build"),
                                        Core::Prim("-#".into(), vec![v("d"), Core::Lit(Lit::Int(1))]),
                                    ),
                                    Core::Prim("*#".into(), vec![Core::Lit(Lit::Int(2)), v("v")]),
                                ),
                            ],
                        )),
                    ],
                )),
            )),
        );
        let entry_body = app(
            app(v("T.build"), Core::Lit(Lit::Int(10))),
            Core::Lit(Lit::Int(1)),
        );
        let mut pkg_binds = vec![
            TopBind { name: "T.build".into(), body: build_body },
            TopBind { name: "T.entry".into(), body: entry_body },
        ];
        simplify(&mut pkg_binds);
        let build = pkg_binds.iter().find(|b| b.name == "T.build").unwrap();
        let (_, inner) = params(&build.body);
        let Core::Case(_, _, alts) = inner else { panic!("expected case: {inner:?}") };
        let Alt::Default(Core::Con(_, node_args)) = &alts[1] else {
            panic!("expected T.Node in default alt: {alts:?}");
        };
        fn contains_prim_arg_to(e: &Core, callee: &str, prim: &str) -> bool {
            let mut head = e;
            let mut args = Vec::new();
            while let Core::App(f, a) = head {
                args.push(a.as_ref());
                head = f;
            }
            if matches!(head, Core::Var(n) if n == callee)
                && args.iter().any(|a| matches!(a, Core::Prim(p, _) if p == prim))
            {
                return true;
            }
            match e {
                Core::App(f, a) => {
                    contains_prim_arg_to(f, callee, prim) || contains_prim_arg_to(a, callee, prim)
                }
                Core::Lam(_, b) => contains_prim_arg_to(b, callee, prim),
                Core::Let(bs, b) => {
                    bs.iter().any(|(_, r)| contains_prim_arg_to(r, callee, prim))
                        || contains_prim_arg_to(b, callee, prim)
                }
                Core::Case(s, _, alts) => {
                    contains_prim_arg_to(s, callee, prim)
                        || alts.iter().any(|a| {
                            let (Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b)) = a;
                            contains_prim_arg_to(b, callee, prim)
                        })
                }
                Core::Con(_, xs) | Core::Prim(_, xs) => {
                    xs.iter().any(|x| contains_prim_arg_to(x, callee, prim))
                }
                Core::Var(_) | Core::Lit(_) | Core::Fail(_) => false,
            }
        }
        // `d` is forced by `<=# d 0#` so `-# d 1#` may speculate, but `v` is NOT assumed
        // caller-WHNF in package-only mode, so `*# 2# v` must remain unspeculated.
        assert!(
            contains_prim_arg_to(&node_args[1], "T.build", "*#"),
            "package-only simplify must not assume top-level caller WHNF for v: {:?}",
            node_args[1]
        );

        // 2) Non-escaping local `let go = ...` in package-only simplify: all call sites are
        //    visible, so `v` IS proven caller-WHNF and `*# 2# v` IS speculated.
        let go_rhs = Core::Lam(
            "d".into(),
            Box::new(Core::Lam(
                "v".into(),
                Box::new(Core::Case(
                    Box::new(Core::Prim("<=#".into(), vec![v("d"), Core::Lit(Lit::Int(0))])),
                    "c".into(),
                    vec![
                        Alt::Lit(Lit::Int(1), Core::Con("T.Tip".into(), vec![v("v")])),
                        Alt::Default(Core::Con(
                            "T.Node".into(),
                            vec![
                                v("v"),
                                app(
                                    app(
                                        v("go"),
                                        Core::Prim("-#".into(), vec![v("d"), Core::Lit(Lit::Int(1))]),
                                    ),
                                    Core::Prim("*#".into(), vec![Core::Lit(Lit::Int(2)), v("v")]),
                                ),
                            ],
                        )),
                    ],
                )),
            )),
        );
        let local_body = Core::Let(
            vec![("go".into(), go_rhs)],
            Box::new(app(
                app(v("go"), Core::Lit(Lit::Int(10))),
                Core::Lit(Lit::Int(1)),
            )),
        );
        let mut local_binds = vec![TopBind { name: "T.local".into(), body: local_body }];
        simplify(&mut local_binds);
        let Core::Let(bs, _) = &local_binds[0].body else {
            panic!("expected local let go: {:?}", local_binds[0].body);
        };
        let (_, go_inner) = params(&bs[0].1);
        let Core::Case(_, _, go_alts) = go_inner else { panic!("expected case: {go_inner:?}") };
        let Alt::Default(Core::Con(_, go_node_args)) = &go_alts[1] else {
            panic!("expected T.Node in local go: {go_alts:?}");
        };
        assert!(
            !contains_prim_arg_to(&go_node_args[1], "go", "*#"),
            "local non-escaping let should speculate caller-WHNF `*# 2# v` arg: {:?}",
            go_node_args[1]
        );
    }

    #[test]
    fn speculate_app_args_does_not_turn_pap_in_non_eval_pos_into_thunk() {
        // `let f = T.add (bx +# 1#) in T.use f f` where `T.add` is a recursive arity-2 function
        // (so it won't be inlined): `f` is a PAP (WHNF value) in a non-eval position; we must NOT
        // wrap its RHS in a `Core::Case`, which would turn a PAP into a thunk.
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        let add_body = Core::Lam(
            "a".into(),
            Box::new(Core::Lam(
                "b".into(),
                Box::new(Core::Case(
                    Box::new(Core::Prim("<=#".into(), vec![v("a"), Core::Lit(Lit::Int(0))])),
                    "c".into(),
                    vec![
                        Alt::Lit(Lit::Int(1), v("b")),
                        Alt::Default(app(
                            app(
                                v("T.add"),
                                Core::Prim("-#".into(), vec![v("a"), Core::Lit(Lit::Int(1))]),
                            ),
                            Core::Prim("+#".into(), vec![v("b"), Core::Lit(Lit::Int(1))]),
                        )),
                    ],
                )),
            )),
        );
        let make_pap = Core::Lam(
            "x".into(),
            Box::new(Core::Case(
                Box::new(v("x")),
                "bx".into(),
                vec![Alt::Default(Core::Let(
                    vec![(
                        "f".into(),
                        app(
                            v("T.add"),
                            Core::Prim("+#".into(), vec![v("bx"), Core::Lit(Lit::Int(1))]),
                        ),
                    )],
                    Box::new(app(app(v("T.use"), v("f")), v("f"))),
                ))],
            )),
        );
        let mut binds = vec![
            TopBind { name: "T.add".into(), body: add_body },
            TopBind { name: "T.make_pap".into(), body: make_pap },
        ];
        simplify(&mut binds);
        fn find_f_rhs(e: &Core) -> Option<&Core> {
            match e {
                Core::Lam(_, b) => find_f_rhs(b),
                Core::Case(_, _, alts) => alts.iter().find_map(|a| {
                    let (Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b)) = a;
                    find_f_rhs(b)
                }),
                Core::Let(bs, body) => bs
                    .iter()
                    .find(|(n, _)| n == "f")
                    .map(|(_, r)| r)
                    .or_else(|| find_f_rhs(body)),
                _ => None,
            }
        }
        let rhs = find_f_rhs(&binds[1].body).expect("let binding f should remain");
        assert!(
            matches!(rhs, Core::App(..)),
            "PAP in non-eval let must stay a Core::App value, not a Case thunk: {rhs:?}"
        );
    }

    #[test]
    fn specialise_static_args_handles_dict_and_closed_lambda_in_local_loop() {
        // Wrapper with a local recursive loop taking a dictionary (`D:Ord`) and a combining
        // function `f`, called with a known global dict and a small closed lambda.
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        let cmp_fn = Core::Lam(
            "a".into(),
            Box::new(Core::Lam(
                "b".into(),
                Box::new(Core::Prim("<#".into(), vec![v("a"), v("b")])),
            )),
        );
        let dict = Core::Con("GHC.Classes.D:Ord".into(), vec![v("T.cmpInt")]);
        // go d f x t = case t of Tip -> x; Bin k v l r -> case d of D:Ord cmp ->
        //   case cmp x k of 1# -> go d f x l; _ -> f x v
        let go_body = Core::Case(
            Box::new(v("t")),
            "cb".into(),
            vec![
                Alt::Con("T.Tip".into(), vec![], v("x")),
                Alt::Con(
                    "T.Bin".into(),
                    vec!["k".into(), "val".into(), "l".into(), "r".into()],
                    Core::Case(
                        Box::new(v("gd")),
                        "db".into(),
                        vec![Alt::Con(
                            "GHC.Classes.D:Ord".into(),
                            vec!["cmp".into()],
                            Core::Case(
                                Box::new(app(app(v("cmp"), v("x")), v("k"))),
                                "c".into(),
                                vec![
                                    Alt::Lit(
                                        Lit::Int(1),
                                        app(
                                            app(app(app(v("go"), v("gd")), v("gf")), v("x")),
                                            v("l"),
                                        ),
                                    ),
                                    Alt::Lit(
                                        Lit::Int(0),
                                        app(
                                            app(app(app(v("go"), v("gd")), v("gf")), v("x")),
                                            v("r"),
                                        ),
                                    ),
                                    Alt::Default(app(app(v("gf"), v("x")), v("val"))),
                                ],
                            ),
                        )],
                    ),
                ),
            ],
        );
        let go_rhs = Core::Lam(
            "gd".into(),
            Box::new(Core::Lam(
                "gf".into(),
                Box::new(Core::Lam("x".into(), Box::new(Core::Lam("t".into(), Box::new(go_body))))),
            )),
        );
        let ins_body = Core::Lam(
            "d".into(),
            Box::new(Core::Lam(
                "f".into(),
                Box::new(Core::Lam(
                    "x".into(),
                    Box::new(Core::Lam(
                        "t".into(),
                        Box::new(Core::Let(
                            vec![("go".into(), go_rhs)],
                            Box::new(app(app(app(app(v("go"), v("d")), v("f")), v("x")), v("t"))),
                        )),
                    )),
                )),
            )),
        );
        let closed_add = Core::Lam(
            "u".into(),
            Box::new(Core::Lam(
                "w".into(),
                Box::new(Core::Prim("+#".into(), vec![v("u"), v("w")])),
            )),
        );
        let caller_body = Core::Lam(
            "k".into(),
            Box::new(Core::Lam(
                "m".into(),
                Box::new(Core::Con(
                    "Builtin.(,)".into(),
                    vec![
                        app(
                            app(app(app(v("T.ins"), v("T.dOrdInt")), closed_add.clone()), v("k")),
                            v("m"),
                        ),
                        app(
                            app(app(app(v("T.ins"), v("T.dOrdInt")), closed_add), v("k")),
                            v("m"),
                        ),
                    ],
                )),
            )),
        );
        let mut binds = vec![
            TopBind { name: "T.cmpInt".into(), body: cmp_fn },
            TopBind { name: "T.dOrdInt".into(), body: dict },
            TopBind { name: "T.ins".into(), body: ins_body },
            TopBind { name: "T.caller".into(), body: caller_body },
        ];
        simplify(&mut binds);
        let spec = binds
            .iter()
            .find(|b| b.name.starts_with("T.ins$spec$"))
            .expect("expected specialized T.ins$spec$ binding");
        let (ps, _) = params(&spec.body);
        assert_eq!(ps.len(), 2, "specialized T.ins should drop both dict and closed-lambda params: {:?}", spec.body);
        let rendered = format!("{:?}", spec.body);
        assert!(
            !rendered.contains("D:Ord"),
            "dictionary case should fold away inside specialized binding: {rendered}"
        );
        assert!(
            rendered.contains("+#"),
            "closed lambda body should inline into specialized binding: {rendered}"
        );
    }

    #[test]
    fn specialises_overloaded_function_at_known_dictionary() {
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        // T.loop = \dg -> \n -> case dg of D:Mon bind -> bind n (T.loop dg)
        let loop_body = Core::Lam(
            "dg%1".into(),
            Box::new(Core::Lam(
                "n".into(),
                Box::new(Core::Case(
                    Box::new(v("dg%1")),
                    "db".into(),
                    vec![Alt::Con(
                        "T.D:Mon".into(),
                        vec!["bind".into()],
                        app(app(v("bind"), v("n")), app(v("T.loop"), v("dg%1"))),
                    )],
                )),
            )),
        );
        let bind_impl = Core::Lam("m".into(), Box::new(Core::Lam("k".into(), Box::new(app(v("k"), v("m"))))));
        let mut binds = vec![
            TopBind { name: "T.bindImpl".into(), body: bind_impl },
            TopBind { name: "T.dMon".into(), body: Core::Con("T.D:Mon".into(), vec![v("T.bindImpl")]) },
            TopBind { name: "T.loop".into(), body: loop_body },
            TopBind { name: "T.main".into(), body: app(app(v("T.loop"), v("T.dMon")), Core::Lit(Lit::Int(3))) },
        ];
        simplify_whole_program(&mut binds);
        let spec = binds.iter().find(|b| b.name.starts_with("T.loop%dspec")).expect("expected a copy of T.loop at T.dMon");
        let rendered = format!("{:?}", spec.body);
        assert!(!rendered.contains("dg%1") && !rendered.contains("D:Mon"), "the dictionary should be gone: {rendered}");
        assert!(rendered.contains("T.loop%dspec"), "the copy should call itself: {rendered}");
    }

    #[test]
    fn does_not_specialise_overloaded_value_at_known_dictionary() {
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        // T.nums = \dg -> case dg of D:Mon from -> from 1 : T.nums dg (an overloaded list): a
        // global copy at T.dMon would keep the list alive for good.
        let nums = Core::Lam(
            "dg%1".into(),
            Box::new(Core::Case(
                Box::new(v("dg%1")),
                "db".into(),
                vec![Alt::Con(
                    "T.D:Mon".into(),
                    vec!["from".into()],
                    Core::Con("Builtin.:".into(), vec![app(v("from"), Core::Lit(Lit::Int(1))), app(v("T.nums"), v("dg%1"))]),
                )],
            )),
        );
        let id = Core::Lam("m".into(), Box::new(v("m")));
        let mut binds = vec![
            TopBind { name: "T.from".into(), body: id },
            TopBind { name: "T.dMon".into(), body: Core::Con("T.D:Mon".into(), vec![v("T.from")]) },
            TopBind { name: "T.nums".into(), body: nums },
            TopBind { name: "T.main".into(), body: app(v("T.nums"), v("T.dMon")) },
        ];
        simplify_whole_program(&mut binds);
        assert!(!binds.iter().any(|b| b.name.starts_with("T.nums%dspec")), "an overloaded value should not be copied");
    }

    #[test]
    fn specialises_overloaded_value_its_type_says_is_a_function() {
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        // T.parser = \dg -> case dg of D:Mon bind -> bind (T.parser dg) T.k: not a lambda after
        // its dictionary, but its type (a parser, a newtype of a function) says it is a function,
        // so a copy at T.dMon is a constant holding a closure, and is made.
        let parser = Core::Lam(
            "dg%1".into(),
            Box::new(Core::Case(
                Box::new(v("dg%1")),
                "db".into(),
                vec![Alt::Con("T.D:Mon".into(), vec!["bind".into()], app(app(v("bind"), app(v("T.parser"), v("dg%1"))), v("T.k")))],
            )),
        );
        let bind = Core::Lam("m".into(), Box::new(Core::Lam("k".into(), Box::new(Core::Lam("s".into(), Box::new(app(v("k"), app(v("m"), v("s")))))))));
        let mut binds = vec![
            TopBind { name: "T.bind".into(), body: bind },
            TopBind { name: "T.k".into(), body: Core::Lam("x".into(), Box::new(v("x"))) },
            TopBind { name: "T.dMon".into(), body: Core::Con("T.D:Mon".into(), vec![v("T.bind")]) },
            TopBind { name: "T.parser".into(), body: parser },
            TopBind { name: "T.main".into(), body: app(v("T.parser"), v("T.dMon")) },
        ];
        set_function_valued(["T.parser".to_string()].into_iter().collect());
        simplify_whole_program(&mut binds);
        set_function_valued(HashSet::default());
        assert!(binds.iter().any(|b| b.name.starts_with("T.parser%dspec")), "{:?}", binds.iter().map(|b| &b.name).collect::<Vec<_>>());
    }

    #[test]
    fn specialises_a_recursive_group_of_function_values_as_a_unit() {
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        // T.f$grp = \dg -> let f = \x -> g x; g = \x -> bind dg (f x) <big> in (f, g) (tc::bind's
        // shared group), its members selecting from it: called at T.dMon, the group is copied
        // once for both members, as their types say they are functions.
        // Large, as the parser's is: a small group is inlined into its members instead.
        let big = || Core::Con("T.Big".into(), (0..400).map(|_| v("T.k")).collect());
        let bind_of = |d: &str| Core::Case(Box::new(v(d)), "db".into(), vec![Alt::Con("T.D:Mon".into(), vec!["bind".into()], v("bind"))]);
        let grp = Core::Lam(
            "dg%1".into(),
            Box::new(Core::Let(
                vec![
                    ("T.f".into(), Core::Lam("x".into(), Box::new(app(v("T.g"), v("x"))))),
                    ("T.g".into(), Core::Lam("y".into(), Box::new(app(app(bind_of("dg%1"), app(v("T.f"), v("y"))), big())))),
                ],
                Box::new(Core::Con("Builtin.(,)".into(), vec![v("T.f"), v("T.g")])),
            )),
        );
        let member = |i: usize| {
            let fields = vec!["s0".to_string(), "s1".to_string()];
            Core::Lam("dg%1".into(), Box::new(Core::Case(Box::new(app(v("T.f$grp"), v("dg%1"))), "t".into(), vec![Alt::Con("Builtin.(,)".into(), fields.clone(), v(&fields[i]))])))
        };
        let bind = Core::Lam("m".into(), Box::new(Core::Lam("k".into(), Box::new(app(v("k"), v("m"))))));
        let binds = vec![
            TopBind { name: "T.bind".into(), body: bind },
            TopBind { name: "T.k".into(), body: Core::Lam("x".into(), Box::new(v("x"))) },
            TopBind { name: "T.dMon".into(), body: Core::Con("T.D:Mon".into(), vec![v("T.bind")]) },
            TopBind { name: "T.f$grp".into(), body: grp },
            TopBind { name: "T.f".into(), body: member(0) },
            TopBind { name: "T.g".into(), body: member(1) },
            TopBind { name: "Main.main".into(), body: Core::Con("Builtin.(,)".into(), vec![
                app(app(v("T.f"), v("T.dMon")), Core::Lit(Lit::Int(1))),
                app(app(v("T.g"), v("T.dMon")), Core::Lit(Lit::Int(2))),
            ]) },
        ];
        for all_functions in [false, true] {
            let mut binds = binds.clone();
            let mut functions: HashSet<String> = ["T.f".to_owned()].into_iter().collect();
            if all_functions {
                functions.insert("T.g".to_owned());
            }
            set_function_valued(functions);
            simplify_whole_program(&mut binds);
            set_function_valued(HashSet::default());

            let mut copies = binds.iter().filter(|b| b.name.starts_with("T.f$grp%dspec"));
            assert_eq!(copies.clone().count(), usize::from(all_functions));
            if let Some(copy) = copies.next() {
                let body = crate::core::pretty::show(&copy.body);
                assert!(!body.contains("D:Mon") && !body.contains("dg%1"), "{body}");
                assert!(body.matches("T.f~").count() > 1 && body.matches("T.g~").count() > 1, "{body}");
                assert!(binds.iter().filter(|b| b.name.starts_with("T.f%dspec") || b.name.starts_with("T.g%dspec"))
                    .all(|entry| mentions(&entry.body, &copy.name)));
            }
        }
    }

    #[test]
    fn dictionary_copies_allow_inline_and_skip_noinline() {
        let app = |f, a| Core::App(Box::new(f), Box::new(a));
        let body = Core::Lam("dg%1".into(), Box::new(Core::Lam(
            "x".into(), Box::new(app(app(v("T.use"), v("dg%1")), v("x"))),
        )));
        let mut binds = vec![
            TopBind { name: "T.dict".into(), body: Core::Con("T.D:Class".into(), vec![]) },
            TopBind { name: "T.$rule%inli0%T.inline%I1%F0".into(), body: Core::Lit(Lit::Char('i')) },
            TopBind { name: "T.$rule%inli1%T.noinline%N%A".into(), body: Core::Lit(Lit::Char('i')) },
            TopBind { name: "T.inline".into(), body: body.clone() },
            TopBind { name: "T.noinline".into(), body },
            TopBind { name: "Main.main".into(), body: app(
                app(v("T.use"), app(v("T.inline"), v("T.dict"))),
                app(v("T.noinline"), v("T.dict")),
            ) },
        ];
        let mut rules = Rules::new(vec![]);
        rules.inlines = extract_inlines(&binds);
        specialise_dict_rounds(&mut binds, &mut rules, &DictGroups::default(), 2);

        let copy = binds.iter().find(|b| b.name.starts_with("T.inline%dspec")).unwrap();
        assert_eq!(lambdas(&copy.body).0, 1);
        assert_eq!(rules.inlines.get(&copy.name), Some(&(true, Act::From(0), 1)));
        assert!(mentions(&copy.body, "T.dict"));
        assert!(mentions(&binds[5].body, &copy.name));
        assert!(mentions(&binds[5].body, "T.noinline"));
        assert!(!binds.iter().any(|b| b.name.starts_with("T.noinline%dspec")));
    }

    #[test]
    fn dictionary_copies_follow_live_calls_and_limit_polymorphic_recursion() {
        let call = |name: &str, evidence: Core, n: Core| app(v(name), vec![evidence, n]);
        let lam = |p: &str, body| Core::Lam(p.to_owned(), Box::new(body));
        let bind = |name: &str, body| TopBind { name: name.into(), body };
        let mut binds = vec![
            bind("T.io", Core::Con("T.D:Monad".into(), vec![])),
            bind("T.$fState", lam("di%1", Core::Con("T.D:Monad".into(), vec![v("di%1")]))),
            bind("T.shared", lam("dg%2", lam("x", app(v("T.use"), vec![v("dg%2"), v("x")])))),
            bind("T.f", lam("dg%3", lam("n", Core::Case(
                Box::new(v("n")),
                "count".into(),
                vec![
                    Alt::Lit(Lit::Int(0), call("T.shared", v("T.io"), Core::Lit(Lit::Int(7)))),
                    Alt::Default(Core::Let(
                        vec![("next".into(), app(v("T.$fState"), vec![v("dg%3")]))],
                        Box::new(call("T.f", v("next"), Core::Prim("-#".into(), vec![v("n"), Core::Lit(Lit::Int(1))]))),
                    )),
                ],
            )))),
            bind("T.dead", call("T.f", v("T.unused"), Core::Lit(Lit::Int(100)))),
            bind("T.unused", Core::Con("T.D:Monad".into(), vec![v("T.unused")])),
            bind("Main.main", Core::Con("Builtin.(,)".into(), vec![
                call("T.f", v("T.io"), Core::Lit(Lit::Int(1))),
                call("T.shared", v("T.io"), Core::Lit(Lit::Int(1))),
            ])),
        ];
        specialise_dict_rounds(&mut binds, &mut Rules::new(vec![]), &DictGroups::default(), 2);
        let count = |name: &str| {
            binds.iter().filter(|b| b.name.strip_prefix(name)
                .is_some_and(|suffix| !suffix.is_empty() && suffix.bytes().all(|b| b.is_ascii_digit())))
                .count()
        };
        assert!((2..=4).contains(&count("T.f%dspec")));
        // The dead caller remains generic. The base case reuses the copy from Main.main
        // when it is first visited in a later round.
        let dead = binds.iter().find(|b| b.name == "T.dead").unwrap();
        assert!(mentions(&dead.body, "T.f"));
        assert_eq!(count("T.shared%dspec"), 1);
    }

    #[test]
    fn specialises_at_a_dictionary_built_in_place_from_known_ones() {
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        // T.f = \dg n -> case dg of D:Mon bind -> bind (T.f dg (n - 1)) T.k, called at
        // `T.f [T.D:Mon T.bind] 3`: the dictionary is built in place (a copy's superclass record)
        // but closed, so the call is specialised like one at a named global.
        let f = Core::Lam("dg%1".into(), Box::new(Core::Lam("n".into(), Box::new(Core::Case(
            Box::new(v("dg%1")),
            "db".into(),
            vec![Alt::Con("T.D:Mon".into(), vec!["bind".into()], app(app(v("bind"), app(app(v("T.f"), v("dg%1")), Core::Prim("-#".into(), vec![v("n"), Core::Lit(Lit::Int(1))]))), v("T.k")))],
        )))));
        let bind = Core::Lam("m".into(), Box::new(Core::Lam("k".into(), Box::new(app(v("k"), v("m"))))));
        let mut binds = vec![
            TopBind { name: "T.bind".into(), body: bind },
            TopBind { name: "T.k".into(), body: Core::Lam("x".into(), Box::new(v("x"))) },
            TopBind { name: "T.f".into(), body: f },
            TopBind { name: "Main.main".into(), body: app(app(v("T.f"), Core::Con("T.D:Mon".into(), vec![v("T.bind")])), Core::Lit(Lit::Int(3))) },
        ];
        specialise_dict_rounds(&mut binds, &mut Rules::new(vec![]), &DictGroups::default(), 2);
        assert!(binds.iter().any(|b| b.name.starts_with("T.f%dspec")), "{:?}", binds.iter().map(|b| &b.name).collect::<Vec<_>>());
    }

    mod dictionary_evidence {
        use super::*;
        use crate::core::lint::lint_program;

        fn bind(name: &str, body: Core) -> TopBind {
            TopBind { name: name.into(), body }
        }

        fn lam(p: &str, body: Core) -> Core {
            Core::Lam(p.into(), Box::new(body))
        }

        fn con(name: &str, fields: Vec<Core>) -> Core {
            Core::Con(name.into(), fields)
        }

        fn int(n: i64) -> Core {
            Core::Lit(Lit::Int(n))
        }

        fn select(dict: &str, con: &str, field: &str, body: Core) -> Core {
            Core::Case(Box::new(v(dict)), format!("{field}%case"), vec![
                Alt::Con(con.into(), vec![field.into()], body),
            ])
        }

        fn recursive(name: &str, base: Core) -> TopBind {
            bind(name, lam("dg%1", lam("n", Core::Case(Box::new(v("n")), "count".into(), vec![
                Alt::Lit(Lit::Int(0), base),
                Alt::Default(app(v(name), vec![v("dg%1"), Core::Prim("-#".into(), vec![v("n"), int(1)])])),
            ]))))
        }

        #[test]
        fn hoisted_record_uses_global_superclass() {
            let mut binds = vec![
                bind("T.foo", int(42)),
                bind("T.da", con("T.D:A", vec![v("T.foo")])),
                bind("T.db", con("T.D:B", vec![v("T.da")])),
                recursive("T.f", select("dg%1", "T.D:B", "super", app(v("T.g"), vec![
                    con("T.D:C", vec![v("super")]), v("n"),
                ]))),
                recursive("T.g", select("dg%1", "T.D:C", "a", select("a", "T.D:A", "method", v("method")))),
                bind("Main.main", app(v("T.f"), vec![v("T.db"), int(1)])),
            ];
            assert_eq!(lint_program(&binds), Ok(()));
            simplify_whole_program(&mut binds);
            assert_eq!(lint_program(&binds), Ok(()));
            assert!(binds.iter().any(|b| b.name.starts_with("T.g%dspec")));
        }

        #[test]
        fn floated_method_uses_copy_context_limit() {
            let mut method = app(v("T.use"), vec![v("dg%1"), v("x")]);
            for i in 0..6 {
                let call = app(v("T.h"), vec![con("T.D:C", vec![int(i)]), v("x")]);
                method = Core::Prim("+#".into(), vec![call, method]);
            }
            let mut binds = vec![
                bind("T.da", con("T.D:A", vec![int(1)])),
                bind("T.use", lam("dg%1", lam("x", select("dg%1", "T.D:A", "value",
                    Core::Prim("+#".into(), vec![v("value"), v("x")]),
                )))),
                recursive("T.f", app(v("T.g"), vec![con("T.D:B", vec![lam("x", method)]), v("n")])),
                recursive("T.g", select("dg%1", "T.D:B", "method", app(v("method"), vec![v("n")]))),
                recursive("T.h", select("dg%1", "T.D:C", "value", v("value"))),
                bind("Main.main", app(v("T.f"), vec![v("T.da"), int(1)])),
            ];
            assert_eq!(lint_program(&binds), Ok(()));
            simplify_whole_program(&mut binds);
            assert_eq!(lint_program(&binds), Ok(()));
            assert_eq!(binds.iter().filter(|b| b.name.starts_with("T.h%dspec")).count(), 4);
        }

        #[test]
        fn evidence_budget_counts_new_records_and_copies_stay_bounded() {
            // 64 distinct dictionaries built in place, each with its own method: each is named
            // once (64 of the run's budget; their method fields are moved to globals of their
            // own, which does not grow the program and is not charged), and the copies stay
            // within the context limits: `T.f` at most 64 direct contexts (a small template) plus
            // 4 from copies, `T.g` (called only from copies) at most 4.
            let calls = (0..64).fold(int(0), |sum, i| {
                let method = lam("x", Core::Prim("+#".into(), vec![v("x"), int(i)]));
                let call = app(v("T.f"), vec![con("T.D:A", vec![method]), int(1)]);
                Core::Prim("+#".into(), vec![sum, call])
            });
            let mut binds = vec![
                recursive("T.f", app(v("T.g"), vec![con("T.D:B", vec![v("dg%1")]), v("n")])),
                recursive("T.g", select("dg%1", "T.D:B", "a", v("a"))),
                bind("Main.main", calls),
            ];
            specialise_dict_rounds(&mut binds, &mut Rules::new(vec![]), &DictGroups::default(), 2);
            assert_eq!(lint_program(&binds), Ok(()));
            let count = |p: &str| binds.iter().filter(|b| b.name.starts_with(p)).count();
            assert!(count("Main.main%dict_") <= 2 * 64, "{}", count("Main.main%dict_"));
            assert!(count("T.f%dspec") <= 64 + 4, "{}", count("T.f%dspec"));
            assert!(count("T.g%dspec") <= 4, "{}", count("T.g%dspec"));
        }

        #[test]
        fn evidence_budget_spans_rounds() {
            // More distinct dictionaries than the run's budget: at most MAX_NEW_EVIDENCE are named.
            let calls = (0..200).fold(int(0), |sum, i| {
                let method = lam("x", Core::Prim("+#".into(), vec![v("x"), int(i)]));
                let call = app(v("T.f"), vec![con("T.D:A", vec![method]), int(1)]);
                Core::Prim("+#".into(), vec![sum, call])
            });
            let mut binds = vec![
                recursive("T.f", app(v("T.g"), vec![con("T.D:B", vec![v("dg%1")]), v("n")])),
                recursive("T.g", select("dg%1", "T.D:B", "a", v("a"))),
                bind("Main.main", calls),
            ];
            specialise_dict_rounds(&mut binds, &mut Rules::new(vec![]), &DictGroups::default(), 2);
            assert_eq!(lint_program(&binds), Ok(()));
            let records = binds.iter().filter(|b| b.name.starts_with("Main.main%dict_") && matches!(b.body, Core::Con(..))).count();
            assert!(records <= MAX_NEW_EVIDENCE, "{records}");
            assert!(binds.iter().filter(|b| b.name.starts_with("T.f%dspec")).count() <= 64 + 4);
        }

        #[test]
        fn floated_dicts_deduplicate_across_rounds_before_field_floating() {
            // Round 1 specialises `T.f` at `T.da`, creating a copy that floats `$fB T.da`,
            // expands it, and floats its method field. Round 2 specialises `T.g` at `T.da`,
            // which floats the same `$fB T.da` in a later round. Deduplicating before expansion
            // and field floating ensures `T.h` is specialised once instead of twice.
            let builder = bind(
                "T.$fB",
                lam("di%1", con("T.D:B", vec![lam("x", Core::Prim("+#".into(), vec![v("x"), int(1)]))])),
            );
            let let_b = |body: Core| {
                Core::Let(vec![("db".into(), app(v("T.$fB"), vec![v("dg%1")]))], Box::new(body))
            };
            let mut binds = vec![
                bind("T.da", con("T.D:A", vec![int(1)])),
                builder,
                recursive("T.f", let_b(app(v("T.g"), vec![v("dg%1"), app(v("T.h"), vec![v("db"), v("n")])]))),
                recursive("T.g", let_b(app(v("T.h"), vec![v("db"), v("n")]))),
                recursive("T.h", select("dg%1", "T.D:B", "m", app(v("m"), vec![v("n")]))),
                bind("Main.main", app(v("T.f"), vec![v("T.da"), int(1)])),
            ];
            assert_eq!(lint_program(&binds), Ok(()));
            specialise_dict_rounds(&mut binds, &mut Rules::new(vec![]), &DictGroups::default(), 2);
            assert_eq!(lint_program(&binds), Ok(()));
            let expanded_b = binds
                .iter()
                .filter(|b| matches!(&b.body, Core::Con(k, _) if k == "T.D:B"))
                .count();
            assert_eq!(expanded_b, 1, "duplicate floated dictionaries should share one expanded record");
            assert_eq!(binds.iter().filter(|b| b.name.starts_with("T.h%dspec")).count(), 1);
        }

        #[test]
        fn non_recursive_small_helper_specialises_beyond_four_copy_contexts() {
            let mut method = app(v("T.use"), vec![v("dg%1"), v("x")]);
            for i in 0..6 {
                let call = app(v("T.h"), vec![con("T.D:C", vec![int(i)]), v("x")]);
                method = Core::Prim("+#".into(), vec![call, method]);
            }
            let mut binds = vec![
                bind("T.da", con("T.D:A", vec![int(1)])),
                bind("T.use", lam("dg%1", lam("x", select("dg%1", "T.D:A", "value",
                    Core::Prim("+#".into(), vec![v("value"), v("x")]),
                )))),
                recursive("T.f", app(v("T.g"), vec![con("T.D:B", vec![lam("x", method)]), v("n")])),
                recursive("T.g", select("dg%1", "T.D:B", "method", app(v("method"), vec![v("n")]))),
                // Non-recursive small helper (unlike `floated_method_uses_copy_context_limit`).
                bind("T.h", lam("dg%1", lam("n", select("dg%1", "T.D:C", "value",
                    Core::Prim("+#".into(), vec![v("value"), v("n")]),
                )))),
                bind("Main.main", app(v("T.f"), vec![v("T.da"), int(1)])),
            ];
            assert_eq!(lint_program(&binds), Ok(()));
            specialise_dict_rounds(&mut binds, &mut Rules::new(vec![]), &DictGroups::default(), 2);
            assert_eq!(lint_program(&binds), Ok(()));
            assert_eq!(binds.iter().filter(|b| b.name.starts_with("T.h%dspec")).count(), 6);
        }
    }

    #[test]
    fn closed_constants_built_from_literals_float_to_top_level() {
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        let s = |t: &str| Core::Lit(Lit::Str(t.into()));
        let lam = |x: &str, b: Core| Core::Lam(x.into(), Box::new(b));
        let base = || vec![
            TopBind { name: "T.mk".into(), body: lam("p", v("p")) },
            TopBind { name: "T.two".into(), body: lam("a", lam("b", v("a"))) },
            TopBind { name: "T.use".into(), body: lam("r", lam("x", v("x"))) },
            TopBind { name: "GHC.Internal.Enum.enumFrom".into(), body: lam("d", lam("n", v("n"))) },
            TopBind { name: "GHC.Internal.Enum.$fEnumInt_8%mi%1".into(), body: lam("n", v("n")) },
            TopBind { name: "GHC.Internal.Stack.Types.pushCallStack".into(), body: lam("l", lam("c", v("c"))) },
            TopBind { name: "T.boom".into(), body: lam("m", app(v("GHC.Internal.Err.errorWithoutStackTrace"), v("m"))) },
        ];
        let floated = |body: Core| {
            let mut binds = base();
            binds.push(TopBind { name: "T.f".into(), body });
            let n = float_closed_constants(&mut binds);
            (n, binds)
        };
        // `\x -> use (mk "lit") x`: built once, as `T.f%cf1`.
        let (n, binds) = floated(lam("x", app(app(v("T.use"), app(v("T.mk"), s("^a+$"))), v("x"))));
        assert_eq!(n, 1);
        let f = binds.iter().find(|b| b.name == "T.f").unwrap();
        assert_eq!(f.body, lam("x", app(app(v("T.use"), v("T.f%cf1")), v("x"))));
        assert_eq!(binds.iter().find(|b| b.name == "T.f%cf1").unwrap().body, app(v("T.mk"), s("^a+$")));
        // Not floated: a free local, no string literal, a partial application, an unbounded
        // producer, a large integer, a call not under a lambda, and a head bound locally under a
        // global's name (a recursive group's member).
        for body in [
            lam("x", app(app(v("T.two"), s("a")), v("x"))),
            lam("x", app(app(v("T.use"), app(v("T.mk"), Core::Lit(Lit::Int(3)))), v("x"))),
            lam("x", app(app(v("T.use"), app(v("T.two"), s("a"))), v("x"))),
            lam("x", app(app(v("T.use"), app(app(v("GHC.Internal.Enum.enumFrom"), v("T.mk")), s("a"))), v("x"))),
            lam("x", app(app(v("T.use"), app(app(v("T.two"), s("a")), app(v("GHC.Internal.Enum.$fEnumInt_8%mi%1"), Core::Lit(Lit::Int(1))))), v("x"))),
            lam("x", app(app(v("T.use"), app(app(v("T.two"), s("a")), Core::Lit(Lit::Int(1 << 20)))), v("x"))),
            app(v("T.mk"), s("a")),
            lam("x", Core::Let(vec![("T.mk".into(), lam("p", v("x")))], Box::new(app(v("T.mk"), s("a"))))),
            // Call-stack evidence and a call that only fails (nothing to gain, see `candidate`),
            // and anything inside a failing call's arguments.
            lam("x", app(app(v("T.use"), app(app(v("GHC.Internal.Stack.Types.pushCallStack"), s("loc")), v("T.mk"))), v("x"))),
            lam("x", app(app(v("T.use"), app(v("T.boom"), s("Int"))), v("x"))),
            lam("x", app(v("T.boom"), app(v("T.mk"), s("msg")))),
        ] {
            let (n, _) = floated(body.clone());
            assert_eq!(n, 0, "{}", super::super::pretty::show(&body));
        }
    }

    #[test]
    fn dict_key_tells_literal_bits_apart_and_ignores_binder_names() {
        let lam = |x: &str| Core::Lam(x.into(), Box::new(Core::Con("T.D:C".into(), vec![v(x), v("T.g")])));
        assert_eq!(dict_key(&lam("a~1")), dict_key(&lam("b~2")));
        let nan = |bits: u64| Core::Con("T.D:C".into(), vec![Core::Lit(Lit::Double(f64::from_bits(bits)))]);
        assert_ne!(dict_key(&nan(0x7ff8_0000_0000_0001)), dict_key(&nan(0x7ff8_0000_0000_0002)));
        assert_ne!(dict_key(&lam("a")), dict_key(&Core::Lam("a".into(), Box::new(Core::Con("T.D:C".into(), vec![v("T.g"), v("a")])))));
    }

    #[test]
    fn dictionaries_tied_to_themselves_floated_apart_have_one_key() {
        // `d0 = [D:C T.g (case d0 of ..)]` and `d6`, the same knot under another name, are
        // equal; a dictionary naming another global is not.
        let knot = |other: &str| {
            Core::Con("T.D:C".into(), vec![v("T.g"), Core::Case(Box::new(v(other)), "s".into(), vec![Alt::Con("T.D:C".into(), vec!["a".into(), "b".into()], v("a"))])])
        };
        assert_eq!(dict_key_of("T.d0", &knot("T.d0")), dict_key_of("T.d6", &knot("T.d6")));
        assert_ne!(dict_key_of("T.d0", &knot("T.d0")), dict_key_of("T.d6", &knot("T.d0")));
        // Without a self-reference, the key is the plain one (evidence keys agree).
        assert_eq!(dict_key_of("T.d6", &knot("T.d0")), dict_key(&knot("T.d0")));
    }

    #[test]
    fn local_overloaded_values_stay_unshared() {
        // `xs :: forall b. C b => [Int]` as a local: all its parameters are dictionaries, so
        // dropping them would make one shared thunk of it (kept alive between uses, evaluated
        // once): left alone. A function, or a variable, after its dictionaries is taken.
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        let globals: HashSet<String> = ["T.d", "T.mk"].iter().map(|s| s.to_string()).collect();
        let prog = |rhs: Core| Core::Let(vec![("xs".into(), Core::Lam("dg%1".into(), Box::new(rhs)))], Box::new(app(v("xs"), v("T.d"))));
        let mut value = prog(app(v("T.mk"), v("dg%1")));
        assert_eq!(specialise_local_dict_funs(&mut value, &globals, &HashMap::default()), 0);
        let mut function = prog(Core::Lam("n".into(), Box::new(app(v("T.mk"), v("dg%1")))));
        assert_eq!(specialise_local_dict_funs(&mut function, &globals, &HashMap::default()), 1);
        let mut variable = prog(v("dg%1"));
        assert_eq!(specialise_local_dict_funs(&mut variable, &globals, &HashMap::default()), 1);
        // A partial application of a global (a parser such as `try p`) is a value too; a
        // saturated call is work, and is left alone.
        let arity: HashMap<String, usize> = [("T.mk".to_string(), 2)].into_iter().collect();
        let mut partial = prog(app(v("T.mk"), v("dg%1")));
        assert_eq!(specialise_local_dict_funs(&mut partial, &globals, &arity), 1);
        let mut saturated = prog(app(app(v("T.mk"), v("dg%1")), Core::Lit(Lit::Int(1))));
        assert_eq!(specialise_local_dict_funs(&mut saturated, &globals, &arity), 0);
        // A partial application whose argument is work (`add2 (tick n)`): sharing it would share
        // that work. Left alone; with a partial application as its argument, taken.
        let mut work_arg = prog(app(v("T.mk"), app(app(v("T.mk"), v("dg%1")), Core::Lit(Lit::Int(1)))));
        assert_eq!(specialise_local_dict_funs(&mut work_arg, &globals, &arity), 0);
        let mut value_arg = prog(app(v("T.mk"), app(v("T.mk"), v("dg%1"))));
        assert_eq!(specialise_local_dict_funs(&mut value_arg, &globals, &arity), 1);
        // A data constructor bound before it is not a dictionary: left alone.
        let mut data = prog(Core::Let(vec![("xs".into(), Core::Con("T.Cons".into(), vec![Core::Lit(Lit::Int(1))]))], Box::new(app(v("T.mk"), v("xs")))));
        assert_eq!(specialise_local_dict_funs(&mut data, &globals, &arity), 0);
    }

    #[test]
    fn local_specialisation_is_linear_in_nested_lets() {
        // `let f_i = \dg -> dg in (.., f_i T.d)`, nested n deep: one scan for all candidates.
        let program = |n: usize| {
            let mut body = Core::Lit(Lit::Int(0));
            for i in 0..n {
                let rhs = Core::Lam(format!("dg%{i}"), Box::new(v(&format!("dg%{i}"))));
                let call = Core::App(Box::new(v(&format!("f{i}"))), Box::new(v("T.d")));
                body = Core::Let(vec![(format!("f{i}"), rhs)], Box::new(Core::Con("T.Pair".into(), vec![body, call])));
            }
            body
        };
        let globals: HashSet<String> = ["T.d".to_string()].into_iter().collect();
        let time = move |n: usize| {
            (0..3)
                .map(|_| {
                    let mut c = program(n);
                    let start = std::time::Instant::now();
                    assert_eq!(specialise_local_dict_funs(&mut c, &globals, &HashMap::default()), n);
                    start.elapsed()
                })
                .min()
                .unwrap()
        };
        // Deeply nested: a thread with room for the recursion (and the tree's drop).
        let (small, large) = std::thread::Builder::new()
            .stack_size(256 << 20)
            .spawn(move || (time(300), time(2400)))
            .unwrap()
            .join()
            .unwrap();
        // Linear: about 8x for 8x the size (quadratic would be about 64x); slack for noise from
        // the tests running beside it.
        assert!(large < small * 24 + std::time::Duration::from_millis(10), "{small:?} -> {large:?}");
    }

    #[test]
    fn local_overloaded_function_takes_its_one_context() {
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        let globals: HashSet<String> = ["T.dMon", "T.dOther", "T.step"].iter().map(|s| s.to_string()).collect();
        // \dg%o -> let go = \dg%1 -> \n -> T.step dg%1 (go dg%1 n) in go dg%o 3
        let go_rhs = |rec_ev: &str| {
            Core::Lam("dg%1".into(), Box::new(Core::Lam("n".into(), Box::new(app(app(v("T.step"), v("dg%1")), app(app(v("go"), v(rec_ev)), v("n")))))))
        };
        let prog = |rec_ev: &str, outside: Core| Core::Lam("dg%o".into(), Box::new(Core::Let(vec![("go".into(), go_rhs(rec_ev))], Box::new(outside))));
        let call = |ev: &str| app(app(v("go"), v(ev)), Core::Lit(Lit::Int(3)));

        // The enclosing function's own dictionary (in scope at the let): taken.
        let mut c = prog("dg%1", call("dg%o"));
        assert_eq!(specialise_local_dict_funs(&mut c, &globals, &HashMap::default()), 1);
        let Core::Lam(_, b) = &c else { panic!() };
        let Core::Let(bs, body) = &**b else { panic!() };
        assert_eq!(bs[0].1, Core::Lam("n".into(), Box::new(app(app(v("T.step"), v("dg%o")), app(v("go"), v("n"))))));
        assert_eq!(**body, app(v("go"), Core::Lit(Lit::Int(3))));

        // A global dictionary: taken.
        let mut c = prog("dg%1", call("T.dMon"));
        assert_eq!(specialise_local_dict_funs(&mut c, &globals, &HashMap::default()), 1);

        // Two contexts from outside, a recursive call at another dictionary (polymorphic
        // recursion), or one bound after the let: left alone.
        let mut c = prog("dg%1", app(app(v("T.pair"), call("T.dMon")), call("T.dOther")));
        assert_eq!(specialise_local_dict_funs(&mut c, &globals, &HashMap::default()), 0);
        let mut c = prog("T.dOther", call("T.dMon"));
        assert_eq!(specialise_local_dict_funs(&mut c, &globals, &HashMap::default()), 0);
        let mut c = prog("dg%1", Core::Lam("dl".into(), Box::new(call("dl"))));
        assert_eq!(specialise_local_dict_funs(&mut c, &globals, &HashMap::default()), 0);
        // Used other than called with its dictionaries: left alone.
        let mut c = prog("dg%1", app(v("T.keep"), v("go")));
        assert_eq!(specialise_local_dict_funs(&mut c, &globals, &HashMap::default()), 0);
    }

    #[test]
    fn specialise_static_args_handles_direct_recursive_dict() {
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        let eq_fn = Core::Lam(
            "a".into(),
            Box::new(Core::Lam(
                "b".into(),
                Box::new(Core::Prim("==#".into(), vec![v("a"), v("b")])),
            )),
        );
        let dict = Core::Con("GHC.Classes.D:Eq".into(), vec![v("T.eqInt")]);
        let elem_body = Core::Lam(
            "d".into(),
            Box::new(Core::Lam(
                "x".into(),
                Box::new(Core::Lam(
                    "xs".into(),
                    Box::new(Core::Case(
                        Box::new(v("xs")),
                        "cb".into(),
                        vec![
                            Alt::Con("Builtin.[]".into(), vec![], Core::Con(FALSE.into(), vec![])),
                            Alt::Con(
                                "Builtin.:".into(),
                                vec!["h".into(), "t".into()],
                                Core::Case(
                                    Box::new(v("d")),
                                    "db".into(),
                                    vec![Alt::Con(
                                        "GHC.Classes.D:Eq".into(),
                                        vec!["eq".into()],
                                        Core::Case(
                                            Box::new(app(app(v("eq"), v("x")), v("h"))),
                                            "c".into(),
                                            vec![
                                                Alt::Lit(Lit::Int(1), Core::Con(TRUE.into(), vec![])),
                                                Alt::Default(app(
                                                    app(app(v("T.elem"), v("d")), v("x")),
                                                    v("t"),
                                                )),
                                            ],
                                        ),
                                    )],
                                ),
                            ),
                        ],
                    )),
                )),
            )),
        );
        let caller = Core::Lam(
            "x".into(),
            Box::new(Core::Lam(
                "xs".into(),
                Box::new(app(app(app(v("T.elem"), v("T.dEqInt")), v("x")), v("xs"))),
            )),
        );
        let mut binds = vec![
            TopBind { name: "T.eqInt".into(), body: eq_fn },
            TopBind { name: "T.dEqInt".into(), body: dict },
            TopBind { name: "T.elem".into(), body: elem_body },
            TopBind { name: "T.caller".into(), body: caller },
        ];
        simplify(&mut binds);
        let spec = binds
            .iter()
            .find(|b| b.name.starts_with("T.elem$spec$"))
            .expect("expected specialized T.elem$spec$ binding");
        let (ps, _) = params(&spec.body);
        assert_eq!(ps.len(), 2, "specialized T.elem should drop static D:Eq param: {:?}", spec.body);
        let rendered = format!("{:?}", spec.body);
        assert!(
            !rendered.contains("D:Eq"),
            "D:Eq case should fold away in specialized T.elem: {rendered}"
        );
    }

    #[test]
    fn literal_list_and_list_unroll_param() {
        let cons = |h: Core, t: Core| Core::Con("Builtin.:".into(), vec![h, t]);
        let nil = || Core::Con("Builtin.[]".into(), vec![]);
        let l = cons(v("a"), cons(v("b"), nil()));
        assert_eq!(literal_list(&l, 8).map(|e| e.len()), Some(2));
        assert!(literal_list(&l, 1).is_none());
        assert!(literal_list(&cons(v("a"), v("xs")), 8).is_none());
        // go xs = case xs of [] -> z; y : ys -> k y (go ys)
        let body = |rec_arg: Core| {
            Core::Case(
                Box::new(v("xs")),
                "cb".into(),
                vec![
                    Alt::Con("Builtin.[]".into(), vec![], v("z")),
                    Alt::Con("Builtin.:".into(), vec!["y".into(), "ys".into()], app(v("k"), vec![v("y"), app(v("go"), vec![rec_arg])])),
                ],
            )
        };
        assert_eq!(list_unroll_param("go", &["xs"], &body(v("ys"))), Some(0));
        // Recursing on anything but the tail (here a growing list) must not unroll.
        assert_eq!(list_unroll_param("go", &["xs"], &body(cons(v("y"), v("ys")))), None);
        assert_eq!(list_unroll_param("go", &["xs"], &body(v("xs"))), None);
    }

    #[test]
    fn caller_strict_result_fields_forces_strict_pair_field_and_skips_lazy_field() {
        // Pure state-monad-style evaluator returning `(Int, s)`:
        //   eval e s = case e of
        //     Lit n -> (n, s)
        //     Add a b -> case eval a s of (v1, s1) -> case eval b s1 of (v2, s2) -> (v1 +# v2, s2)
        //   main e s = case eval e s of (v, _) -> case v +# 1 of r -> r
        // Every caller of `eval` strictly forces field 0 (`v`), never field 1 (`s`).
        // `caller_strict_result_fields` should force `n` in `Lit n` and `v1 +# v2` in `Add`,
        // leaving `s`/`s2` untouched.
        let eval_body = Core::Lam(
            "e".into(),
            Box::new(Core::Lam(
                "s".into(),
                Box::new(Core::Case(
                    Box::new(v("e")),
                    "eb".into(),
                    vec![
                        Alt::Con(
                            "T.Lit".into(),
                            vec!["n".into()],
                            Core::Con("Builtin.(,)".into(), vec![v("n"), v("s")]),
                        ),
                        Alt::Con(
                            "T.Add".into(),
                            vec!["a".into(), "b".into()],
                            Core::Case(
                                Box::new(app(v("T.eval"), vec![v("a"), v("s")])),
                                "p1".into(),
                                vec![Alt::Con(
                                    "Builtin.(,)".into(),
                                    vec!["v1".into(), "s1".into()],
                                    Core::Case(
                                        Box::new(app(v("T.eval"), vec![v("b"), v("s1")])),
                                        "p2".into(),
                                        vec![Alt::Con(
                                            "Builtin.(,)".into(),
                                            vec!["v2".into(), "s2".into()],
                                            Core::Con(
                                                "Builtin.(,)".into(),
                                                vec![
                                                    Core::Prim("+#".into(), vec![v("v1"), v("v2")]),
                                                    v("s2"),
                                                ],
                                            ),
                                        )],
                                    ),
                                )],
                            ),
                        ),
                    ],
                )),
            )),
        );
        let main_body = Core::Lam(
            "e".into(),
            Box::new(Core::Lam(
                "s".into(),
                Box::new(Core::Case(
                    Box::new(app(v("T.eval"), vec![v("e"), v("s")])),
                    "pm".into(),
                    vec![Alt::Con(
                        "Builtin.(,)".into(),
                        vec!["v".into(), "st".into()],
                        Core::Prim("+#".into(), vec![v("v"), Core::Lit(Lit::Int(1))]),
                    )],
                )),
            )),
        );
        let mut binds = vec![
            TopBind { name: "T.eval".into(), body: eval_body },
            TopBind { name: "Main.main".into(), body: main_body },
        ];
        let rewritten = caller_strict_result_fields(&mut binds, &HashMap::default());
        assert!(rewritten.contains("T.eval"), "expected caller_strict_result_fields to rewrite T.eval");
        let eval = &binds[0].body;
        let rendered = format!("{eval:?}");
        // `Lit n` must force `n` via `Case(Var("n"), sf, [Default(Con("Builtin.(,)", [Var(sf), Var("s")]))])`
        assert!(
            rendered.contains("Case(Var(\"n\"), \"sf~"),
            "expected Lit arm to force field 0 `n`: {rendered}"
        );
        assert!(
            rendered.contains("Case(Prim(\"+#\", [Var(\"v1\"), Var(\"v2\")]), \"sf~"),
            "expected Add arm to force field 0 `v1 +# v2`: {rendered}"
        );
        assert!(
            !rendered.contains("Case(Var(\"s\")") && !rendered.contains("Case(Var(\"s2\")"),
            "field 1 should remain lazy and not be forced: {rendered}"
        );
    }

    #[test]
    fn dict_specialised_copy_meets_phase_2_rules() {
        // `T.f` is too large to inline before dict specialisation (make it self-recursive) and
        // invokes a method from dictionary `dg%0`. Once specialised to `T.d = D:C T.slow`, the
        // phase-2-only rule `T.slow x = T.fast x` (`b1` = Before(1) = phase 2 only) must fire in
        // the specialised copy.
        let mut binds = vec![
            TopBind { name: "T.d".into(), body: Core::Con("D:C".into(), vec![v("T.slow")]) },
            TopBind {
                name: "T.slow".into(),
                body: Core::Lam("x".into(), Box::new(Core::Prim("+#".into(), vec![v("x"), Core::Lit(Lit::Int(1))]))),
            },
            TopBind {
                name: "T.fast".into(),
                body: Core::Lam("x".into(), Box::new(Core::Prim("+#".into(), vec![v("x"), Core::Lit(Lit::Int(2))]))),
            },
            TopBind {
                name: "T.$rule%0%B1".into(),
                body: Core::Lam(
                    "x".into(),
                    Box::new(Core::Con(
                        "Builtin.:".into(),
                        vec![
                            app(v("T.slow"), vec![v("x")]),
                            Core::Con("Builtin.:".into(), vec![app(v("T.fast"), vec![v("x")]), Core::Con("Builtin.[]".into(), vec![])]),
                        ],
                    )),
                ),
            },
            TopBind {
                name: "T.f".into(),
                body: Core::Lam(
                    "dg%0".into(),
                    Box::new(Core::Lam(
                        "n".into(),
                        Box::new(Core::Case(
                            Box::new(v("n")),
                            "nb".into(),
                            vec![
                                Alt::Lit(Lit::Int(0), Core::Lit(Lit::Int(0))),
                                Alt::Default(Core::Case(
                                    Box::new(v("dg%0")),
                                    "db".into(),
                                    vec![Alt::Con(
                                        "D:C".into(),
                                        vec!["m".into()],
                                        Core::Prim(
                                            "+#".into(),
                                            vec![
                                                app(v("m"), vec![v("nb")]),
                                                app(v("T.f"), vec![v("dg%0"), Core::Prim("-#".into(), vec![v("nb"), Core::Lit(Lit::Int(1))])]),
                                            ],
                                        ),
                                    )],
                                )),
                            ],
                        )),
                    )),
                ),
            },
            TopBind {
                name: "Main.main".into(),
                body: Core::Lam("k".into(), Box::new(app(v("T.f"), vec![v("T.d"), v("k")]))),
            },
        ];
        simplify_whole_program(&mut binds);
        let spec = binds
            .iter()
            .find(|b| b.name.starts_with("T.f%dspec"))
            .expect("expected dictionary-specialised copy of T.f");
        let rendered = format!("{:?}", spec.body);
        assert!(
            rendered.contains("T.fast") || rendered.contains("Lit(Int(2))"),
            "expected phase-2 rule `T.slow -> T.fast` to fire inside specialised copy: {rendered}"
        );
        assert!(
            !rendered.contains("T.slow") && !rendered.contains("Lit(Int(1))\n"),
            "expected T.slow to be rewritten by phase-2 rule in specialised copy: {rendered}"
        );
    }

    #[test]
    fn integer_to_int_folds_round_trips_and_word_to_int_conversion() {
        let lam = |x: &str, b: Core| Core::Lam(x.into(), Box::new(b));
        let prim = |p: &str, args: Vec<Core>| Core::Prim(p.into(), args);
        // Expanded `fromIntegral :: Word -> Int` via `integerFromWord#`:
        // `case >=# w 0# as u of _ -> integerToInt (case u of { 1# -> intToInteger w; _ -> integerAdd (intToInteger w) (integerShiftL integerOne 64#) })`
        let word_to_int = |shift_bits: i64| {
            lam(
                "w",
                Core::Case(
                    Box::new(prim(">=#", vec![v("w"), Core::Lit(Lit::Int(0))])),
                    "u".into(),
                    vec![Alt::Default(prim(
                        "integerToInt",
                        vec![Core::Case(
                            Box::new(v("u")),
                            "b".into(),
                            vec![
                                Alt::Lit(Lit::Int(1), prim("intToInteger", vec![v("w")])),
                                Alt::Default(prim(
                                    "integerAdd",
                                    vec![
                                        prim("intToInteger", vec![v("w")]),
                                        prim(
                                            "integerShiftL",
                                            vec![v("GHC.Num.Integer.integerOne"), Core::Lit(Lit::Int(shift_bits))],
                                        ),
                                    ],
                                )),
                            ],
                        )],
                    ))],
                ),
            )
        };
        let mut binds = vec![
            TopBind { name: "T.fromWord64".into(), body: word_to_int(64) },
            TopBind { name: "T.fromWord63".into(), body: word_to_int(63) },
            TopBind {
                name: "T.fromInt".into(),
                body: lam("x", prim("integerToInt", vec![prim("intToInteger", vec![v("x")])])),
            },
        ];
        simplify(&mut binds);
        assert_eq!(binds[0].body, lam("w", v("w")), "Word->Int via 2^64 should collapse to identity");
        assert_ne!(binds[1].body, lam("w", v("w")), "shift by < 64 must not be dropped");
        assert_eq!(binds[2].body, lam("x", v("x")), "integerToInt (intToInteger x) should collapse to x");
    }

    #[test]
    fn specialise_static_args_allows_rule_heads_only_post_rules() {
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        let eq_fn = Core::Lam(
            "a".into(),
            Box::new(Core::Lam(
                "b".into(),
                Box::new(Core::Prim("==#".into(), vec![v("a"), v("b")])),
            )),
        );
        let dict = Core::Con("GHC.Classes.D:Eq".into(), vec![v("T.eqInt")]);
        let elem_body = Core::Lam(
            "d".into(),
            Box::new(Core::Lam(
                "x".into(),
                Box::new(Core::Lam(
                    "xs".into(),
                    Box::new(Core::Case(
                        Box::new(v("xs")),
                        "cb".into(),
                        vec![
                            Alt::Con("Builtin.[]".into(), vec![], Core::Con(FALSE.into(), vec![])),
                            Alt::Con(
                                "Builtin.:".into(),
                                vec!["h".into(), "t".into()],
                                Core::Case(
                                    Box::new(v("d")),
                                    "db".into(),
                                    vec![Alt::Con(
                                        "GHC.Classes.D:Eq".into(),
                                        vec!["eq".into()],
                                        Core::Case(
                                            Box::new(app(app(v("eq"), v("x")), v("h"))),
                                            "c".into(),
                                            vec![
                                                Alt::Lit(Lit::Int(1), Core::Con(TRUE.into(), vec![])),
                                                Alt::Default(app(
                                                    app(app(v("T.elem"), v("d")), v("x")),
                                                    v("t"),
                                                )),
                                            ],
                                        ),
                                    )],
                                ),
                            ),
                        ],
                    )),
                )),
            )),
        );
        let caller = Core::Lam(
            "x".into(),
            Box::new(Core::Lam(
                "xs".into(),
                Box::new(app(app(app(v("T.elem"), v("T.dEqInt")), v("x")), v("xs"))),
            )),
        );
        let make_binds = || {
            vec![
                TopBind { name: "T.eqInt".into(), body: eq_fn.clone() },
                TopBind { name: "T.dEqInt".into(), body: dict.clone() },
                TopBind { name: "T.elem".into(), body: elem_body.clone() },
                TopBind { name: "T.caller".into(), body: caller.clone() },
            ]
        };
        let mut by_head = HashMap::default();
        by_head.insert("T.elem".to_string(), Vec::new());
        let rules = Rules { by_head, protected: HashSet::default(), inlines: HashMap::default() };

        let mut before = make_binds();
        let changed_before = specialise_static_args(&mut before, &rules, false);
        assert!(changed_before.is_empty(), "rule-headed fn must not be specialised before phase 0");

        let mut after = make_binds();
        let changed_after = specialise_static_args(&mut after, &rules, true);
        assert!(!changed_after.is_empty(), "rule-headed fn should be specialised after phase 0");
        assert!(after.iter().any(|b| b.name.starts_with("T.elem$spec$")));
    }

    #[test]
    fn specialise_static_args_handles_partial_applications() {
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        let pred = Core::Lam("x".into(), Box::new(Core::Con(TRUE.into(), vec![])));
        let filter_body = Core::Lam(
            "p".into(),
            Box::new(Core::Lam(
                "xs".into(),
                Box::new(Core::Case(
                    Box::new(v("xs")),
                    "cb".into(),
                    vec![
                        Alt::Con("Builtin.[]".into(), vec![], Core::Con("Builtin.[]".into(), vec![])),
                        Alt::Con(
                            "Builtin.:".into(),
                            vec!["h".into(), "t".into()],
                            Core::Case(
                                Box::new(app(v("p"), v("h"))),
                                "b".into(),
                                vec![
                                    Alt::Con(
                                        TRUE.into(),
                                        vec![],
                                        Core::Con(
                                            "Builtin.:".into(),
                                            vec![v("h"), app(app(v("T.filter"), v("p")), v("t"))],
                                        ),
                                    ),
                                    Alt::Default(app(app(v("T.filter"), v("p")), v("t"))),
                                ],
                            ),
                        ),
                    ],
                )),
            )),
        );
        let mut binds = vec![
            TopBind { name: "T.pred".into(), body: pred },
            TopBind { name: "T.filter".into(), body: filter_body },
            TopBind { name: "T.usePartial".into(), body: app(v("T.filter"), v("T.pred")) },
        ];
        let rules = Rules { by_head: HashMap::default(), protected: HashSet::default(), inlines: HashMap::default() };
        let changed = specialise_static_args(&mut binds, &rules, true);
        assert!(changed.contains("T.usePartial"));
        let spec_name = binds
            .iter()
            .find(|b| b.name.starts_with("T.filter$spec$"))
            .expect("expected partial-app specialisation of T.filter")
            .name
            .clone();
        let use_body = &binds.iter().find(|b| b.name == "T.usePartial").unwrap().body;
        assert_eq!(*use_body, Core::Var(spec_name));
    }

    #[test]
    fn specialise_static_args_prioritizes_frequent_call_sites() {
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        let filter_body = Core::Lam(
            "p".into(),
            Box::new(Core::Lam(
                "xs".into(),
                Box::new(Core::Case(
                    Box::new(v("xs")),
                    "cb".into(),
                    vec![
                        Alt::Con("Builtin.[]".into(), vec![], Core::Con("Builtin.[]".into(), vec![])),
                        Alt::Con(
                            "Builtin.:".into(),
                            vec!["h".into(), "t".into()],
                            Core::Case(
                                Box::new(app(v("p"), v("h"))),
                                "b".into(),
                                vec![
                                    Alt::Con(
                                        TRUE.into(),
                                        vec![],
                                        Core::Con(
                                            "Builtin.:".into(),
                                            vec![v("h"), app(app(v("T.filter"), v("p")), v("t"))],
                                        ),
                                    ),
                                    Alt::Default(app(app(v("T.filter"), v("p")), v("t"))),
                                ],
                            ),
                        ),
                    ],
                )),
            )),
        );
        let mut binds = vec![TopBind { name: "T.filter".into(), body: filter_body }];
        // `T.hot` is defined early (visited last in reverse order) but called 5 times;
        // 16 cold predicates are defined later (visited first in reverse order) and called once.
        binds.push(TopBind {
            name: "T.hot".into(),
            body: Core::Lam("x".into(), Box::new(Core::Con(TRUE.into(), vec![]))),
        });
        binds.push(TopBind {
            name: "T.hotCaller".into(),
            body: Core::Lam(
                "xs".into(),
                Box::new(Core::Con(
                    "Builtin.(,,,,)".into(),
                    (0..5).map(|_| app(app(v("T.filter"), v("T.hot")), v("xs"))).collect(),
                )),
            ),
        });
        for i in 0..16 {
            let pname = format!("T.cold{i}");
            binds.push(TopBind {
                name: pname.clone(),
                body: Core::Lam("x".into(), Box::new(Core::Con(FALSE.into(), vec![]))),
            });
            binds.push(TopBind {
                name: format!("T.coldCaller{i}"),
                body: Core::Lam("xs".into(), Box::new(app(app(v("T.filter"), v(&pname)), v("xs")))),
            });
        }
        let rules = Rules { by_head: HashMap::default(), protected: HashSet::default(), inlines: HashMap::default() };
        let changed = specialise_static_args(&mut binds, &rules, true);
        assert!(changed.contains("T.hotCaller"), "frequent call site T.hot must win specialisation budget");
    }

    #[test]
    fn prune_reachable_drops_dead_globals_and_keeps_rules_markers_and_cons() {
        let list2 = |lhs: Core, rhs: Core| {
            Core::Con(
                "Builtin.:".into(),
                vec![lhs, Core::Con("Builtin.:".into(), vec![rhs, Core::Con("Builtin.[]".into(), vec![])])],
            )
        };
        let binds = vec![
            TopBind {
                name: "Main.main".into(),
                body: Core::Con("T.Box".into(), vec![app(v("T.used"), vec![v("T.arg")])]),
            },
            TopBind {
                name: "T.used".into(),
                body: Core::Lam("x".into(), Box::new(v("x"))),
            },
            TopBind {
                name: "T.arg".into(),
                body: Core::Lit(Lit::Int(1)),
            },
            // Constructor wrapper referenced via Core::Con("T.Box", ..).
            TopBind {
                name: "T.Box".into(),
                body: Core::Lam("x".into(), Box::new(Core::Con("T.Box".into(), vec![v("x")]))),
            },
            // INLINE marker for a reachable binding must be kept.
            TopBind {
                name: "T.$rule%inl0%T.used%I%A".into(),
                body: Core::Lit(Lit::Int(0)),
            },
            // Rewrite rule whose LHS head is reachable must keep its RHS dependency too.
            TopBind {
                name: "T.$rule%0%A".into(),
                body: Core::Lam("x".into(), Box::new(list2(app(v("T.used"), vec![v("x")]), app(v("T.ruleRhs"), vec![v("x")])))),
            },
            TopBind {
                name: "T.ruleRhs".into(),
                body: Core::Lam("x".into(), Box::new(v("x"))),
            },
            // Unreachable binding, its INLINE marker, and a rule for an unreachable head must be dropped.
            TopBind {
                name: "T.dead".into(),
                body: Core::Lit(Lit::Int(99)),
            },
            TopBind {
                name: "T.$rule%inl1%T.dead%I%A".into(),
                body: Core::Lit(Lit::Int(0)),
            },
            TopBind {
                name: "T.$rule%1%A".into(),
                body: Core::Lam("x".into(), Box::new(list2(app(v("T.dead"), vec![v("x")]), v("T.deadRhs")))),
            },
            TopBind {
                name: "T.deadRhs".into(),
                body: Core::Lit(Lit::Int(7)),
            },
        ];
        let kept = prune_reachable(binds, &["Main.main"]);
        let names: HashSet<String> = kept.into_iter().map(|b| b.name).collect();
        for want in [
            "Main.main",
            "T.used",
            "T.arg",
            "T.Box",
            "T.$rule%inl0%T.used%I%A",
            "T.$rule%0%A",
            "T.ruleRhs",
        ] {
            assert!(names.contains(want), "expected {want} to be kept");
        }
        for drop_name in ["T.dead", "T.$rule%inl1%T.dead%I%A", "T.$rule%1%A", "T.deadRhs"] {
            assert!(!names.contains(drop_name), "expected {drop_name} to be pruned");
        }
    }

    #[test]
    fn param_call_arities_tracks_direct_and_transitive_ho_calls() {
        let binds = vec![
            // direct k x = k x 1  => k called with 2 args, x with 0
            TopBind {
                name: "T.direct".into(),
                body: Core::Lam(
                    "k".into(),
                    Box::new(Core::Lam(
                        "x".into(),
                        Box::new(app(v("k"), vec![v("x"), Core::Lit(Lit::Int(1))])),
                    )),
                ),
            },
            // forward f y = T.direct f y  => f transitively called with 2 args
            TopBind {
                name: "T.forward".into(),
                body: Core::Lam(
                    "f".into(),
                    Box::new(Core::Lam(
                        "y".into(),
                        Box::new(app(v("T.direct"), vec![v("f"), v("y")])),
                    )),
                ),
            },
            // escape g = (g, g 1) => g escapes unapplied, so arity must be 0 (not recorded)
            TopBind {
                name: "T.escape".into(),
                body: Core::Lam(
                    "g".into(),
                    Box::new(Core::Con("Builtin.(,)".into(), vec![v("g"), app(v("g"), vec![Core::Lit(Lit::Int(1))])])),
                ),
            },
        ];
        let calls = param_call_arities(&binds);
        assert_eq!(calls.get("T.direct"), Some(&vec![2, 0]));
        assert_eq!(calls.get("T.forward"), Some(&vec![2, 0]));
        assert!(!calls.contains_key("T.escape"));
    }

    #[test]
    fn ordinary_known_con_inlines_on_constructor_arg() {
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        // Build a 3-way case whose total size exceeds O1::inline_size (40) and O2::inline_size
        // (80) while each individual alternative stays under inline_size.
        let make_arm = |seed: i64| {
            let mut e = Core::Prim("+#".into(), vec![v("x"), Core::Lit(Lit::Int(seed))]);
            for k in 1..=9 {
                e = Core::Prim("+#".into(), vec![e, Core::Lit(Lit::Int(k))]);
            }
            e
        };
        let dispatch_body = Core::Lam(
            "m".into(),
            Box::new(Core::Case(
                Box::new(v("m")),
                "cb".into(),
                vec![
                    Alt::Con("T.A".into(), vec!["x".into()], make_arm(1)),
                    Alt::Con("T.B".into(), vec!["x".into()], make_arm(2)),
                    Alt::Con("T.C".into(), vec!["x".into()], make_arm(3)),
                ],
            )),
        );
        let mut binds = vec![
            TopBind { name: "T.dispatch".into(), body: dispatch_body },
            TopBind {
                name: "T.knownCaller".into(),
                body: Core::Lam(
                    "y".into(),
                    Box::new(app(v("T.dispatch"), Core::Con("T.A".into(), vec![v("y")]))),
                ),
            },
            TopBind {
                name: "T.unknownCaller".into(),
                body: Core::Lam("u".into(), Box::new(app(v("T.dispatch"), v("u")))),
            },
        ];
        simplify(&mut binds);
        let known = &binds.iter().find(|b| b.name == "T.knownCaller").unwrap().body;
        let unknown = &binds.iter().find(|b| b.name == "T.unknownCaller").unwrap().body;
        assert!(
            !mentions(known, "T.dispatch"),
            "T.dispatch should inline at known-constructor call site, got: {known:?}"
        );
        assert!(
            mentions(unknown, "T.dispatch"),
            "T.dispatch should not inline at unknown-argument call site, got: {unknown:?}"
        );
    }

    #[test]
    fn whole_program_single_use_global_inlines_at_saturated_call() {
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        // Build a non-recursive body larger than O2::inline_size (80) but well under 2 * inline_pragma_size.
        let make_large_fn = |param: &str| {
            let mut e = v(param);
            for k in 1..=35 {
                e = Core::Prim("+#".into(), vec![e, Core::Lit(Lit::Int(k))]);
            }
            Core::Lam(param.into(), Box::new(e))
        };
        let mut binds = vec![
            TopBind { name: "Main.onceHelper".into(), body: make_large_fn("a") },
            TopBind { name: "Main.sharedHelper".into(), body: make_large_fn("b") },
            TopBind {
                name: "Main.main".into(),
                body: Core::Lam(
                    "n".into(),
                    Box::new(Core::Con(
                        "Builtin.(,,)".into(),
                        vec![
                            app(v("Main.onceHelper"), v("n")),
                            app(v("Main.sharedHelper"), v("n")),
                            app(v("Main.sharedHelper"), Core::Lit(Lit::Int(7))),
                        ],
                    )),
                ),
            },
        ];
        simplify_whole_program(&mut binds);
        let main_body = &binds.iter().find(|b| b.name == "Main.main").unwrap().body;
        assert!(
            !mentions(main_body, "Main.onceHelper"),
            "single-use Main.onceHelper should inline into Main.main, got: {main_body:?}"
        );
        assert!(
            mentions(main_body, "Main.sharedHelper"),
            "multi-use Main.sharedHelper must not inline into Main.main, got: {main_body:?}"
        );
    }

    #[test]
    fn whole_program_single_use_global_does_not_inline_into_recursive_loops() {
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        let make_large_fn = |param: &str| {
            let mut e = v(param);
            for k in 1..=35 {
                e = Core::Prim("+#".into(), vec![e, Core::Lit(Lit::Int(k))]);
            }
            Core::Lam(param.into(), Box::new(e))
        };
        let top_rec = Core::Lam(
            "x".into(),
            Box::new(Core::Case(
                Box::new(v("x")),
                "bx".into(),
                vec![
                    Alt::Lit(Lit::Int(0), Core::Lit(Lit::Int(0))),
                    Alt::Default(Core::Prim(
                        "+#".into(),
                        vec![
                            app(v("Main.inTopRec"), v("bx")),
                            app(v("Main.topRec"), Core::Prim("-#".into(), vec![v("bx"), Core::Lit(Lit::Int(1))])),
                        ],
                    )),
                ],
            )),
        );
        let local_rec = Core::Lam(
            "y".into(),
            Box::new(Core::Let(
                vec![(
                    "go".into(),
                    Core::Lam(
                        "k".into(),
                        Box::new(Core::Case(
                            Box::new(v("k")),
                            "bk".into(),
                            vec![
                                Alt::Lit(Lit::Int(0), Core::Lit(Lit::Int(0))),
                                Alt::Default(Core::Prim(
                                    "+#".into(),
                                    vec![
                                        app(v("Main.inLocalRec"), v("bk")),
                                        app(v("go"), Core::Prim("-#".into(), vec![v("bk"), Core::Lit(Lit::Int(1))])),
                                    ],
                                )),
                            ],
                        )),
                    ),
                )],
                Box::new(app(v("go"), v("y"))),
            )),
        );
        let mut binds = vec![
            TopBind { name: "Main.inTopRec".into(), body: make_large_fn("a") },
            TopBind { name: "Main.inLocalRec".into(), body: make_large_fn("b") },
            TopBind { name: "Main.topRec".into(), body: top_rec },
            TopBind { name: "Main.localRec".into(), body: local_rec },
            TopBind {
                name: "Main.main".into(),
                body: Core::Lam(
                    "n".into(),
                    Box::new(Core::Con(
                        "Builtin.(,)".into(),
                        vec![app(v("Main.topRec"), v("n")), app(v("Main.localRec"), v("n"))],
                    )),
                ),
            },
        ];
        simplify_whole_program(&mut binds);
        let top_rec_body = &binds.iter().find(|b| b.name == "Main.topRec").unwrap().body;
        let local_rec_body = &binds.iter().find(|b| b.name == "Main.localRec").unwrap().body;
        assert!(
            mentions(top_rec_body, "Main.inTopRec"),
            "large single-use global must not inline into top-level recursive owner, got: {top_rec_body:?}"
        );
        assert!(
            mentions(local_rec_body, "Main.inLocalRec"),
            "large single-use global must not inline into local recursive let, got: {local_rec_body:?}"
        );
    }

    #[test]
    fn call_arity_expands_fused_case_continuation() {
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        let k_rhs = Core::Case(
            Box::new(Core::Prim("==#".into(), vec![v("i"), Core::Lit(Lit::Int(10))])),
            "u".into(),
            vec![
                Alt::Lit(Lit::Int(1), v("GHC.Internal.Base.id")),
                Alt::Default(app(
                    v("go"),
                    Core::Prim("+#".into(), vec![v("i"), Core::Lit(Lit::Int(1))]),
                )),
            ],
        );
        let go_rhs = Core::Lam(
            "i".into(),
            Box::new(Core::Let(
                vec![("k".into(), k_rhs)],
                Box::new(Core::Lam(
                    "acc".into(),
                    Box::new(app(
                        v("k"),
                        Core::Prim("+#".into(), vec![v("acc"), v("i")]),
                    )),
                )),
            )),
        );
        let let_body = app(app(v("go"), Core::Lit(Lit::Int(1))), Core::Lit(Lit::Int(0)));
        assert_eq!(call_arity_expand_by_one(&go_rhs, "go", &let_body), Some(1));
    }

    #[test]
    fn constant_args_inlines_single_call_closed_lambda() {
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        let comb_lam = Core::Lam(
            "a".into(),
            Box::new(Core::Lam(
                "b".into(),
                Box::new(Core::Prim("+#".into(), vec![v("a"), v("b")])),
            )),
        );
        let go_rhs = Core::Lam(
            "comb".into(),
            Box::new(Core::Lam(
                "x".into(),
                Box::new(Core::Case(
                    Box::new(v("x")),
                    "cb".into(),
                    vec![
                        Alt::Lit(
                            Lit::Int(0),
                            app(app(v("comb"), Core::Lit(Lit::Int(1))), Core::Lit(Lit::Int(2))),
                        ),
                        Alt::Default(app(
                            app(v("go"), v("comb")),
                            Core::Prim("-#".into(), vec![v("x"), Core::Lit(Lit::Int(1))]),
                        )),
                    ],
                )),
            )),
        );
        let mut expr = Core::Let(
            vec![("go".into(), go_rhs)],
            Box::new(app(app(v("go"), comb_lam), v("n"))),
        );
        constant_args_in(&mut expr, &HashSet::<String>::default());
        let Core::Let(bs, body) = &expr else { panic!("expected Let") };
        assert_eq!(
            lambdas(&bs[0].1).0,
            1,
            "go should drop its constant closed-lambda parameter, got: {:?}",
            bs[0].1
        );
        assert!(
            !mentions(&bs[0].1, "comb") && !mentions(body, "comb"),
            "comb should be substituted and removed, got: {expr:?}"
        );
    }

    #[test]
    fn expand_by_k_handles_multistep_underapplied_rec_and_ungrounded_loop() {
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        let globals = HashMap::default();
        let mut local = HashMap::default();

        // Multi-step grounded recursion: `f x = case x of 0 -> \a b -> a +# b; _ -> f (x -# 1)`
        let multi_rhs = Core::Lam(
            "x".into(),
            Box::new(Core::Case(
                Box::new(v("x")),
                "xb".into(),
                vec![
                    Alt::Lit(
                        Lit::Int(0),
                        Core::Lam(
                            "a".into(),
                            Box::new(Core::Lam("b".into(), Box::new(Core::Prim("+#".into(), vec![v("a"), v("b")])))),
                        ),
                    ),
                    Alt::Default(Core::Case(
                        Box::new(Core::Prim("-#".into(), vec![v("x"), Core::Lit(Lit::Int(1))])),
                        "x'".into(),
                        vec![Alt::Default(app(v("f"), v("x'")))],
                    )),
                ],
            )),
        );
        assert_eq!(expand_by_k(&multi_rhs, "f", &globals, &mut local), Some((1, 2)));

        // Under-applied non-tail recursive call inside Let (`interp`/`sieve` pattern):
        // `eval e = case e of 0 -> \s -> s; _ -> let sub = eval e in \s -> sub s`
        let eval_rhs = Core::Lam(
            "e".into(),
            Box::new(Core::Case(
                Box::new(v("e")),
                "eb".into(),
                vec![
                    Alt::Lit(Lit::Int(0), Core::Lam("s".into(), Box::new(v("s")))),
                    Alt::Default(Core::Let(
                        vec![("sub".into(), app(v("eval"), v("e")))],
                        Box::new(Core::Lam("s".into(), Box::new(app(v("sub"), v("s"))))),
                    )),
                ],
            )),
        );
        assert_eq!(expand_by_k(&eval_rhs, "eval", &globals, &mut local), Some((1, 1)));

        // Ungrounded self-loop: `loop x = loop x` must NOT expand.
        let loop_rhs = Core::Lam("x".into(), Box::new(app(v("loop"), v("x"))));
        assert_eq!(expand_by_k(&loop_rhs, "loop", &globals, &mut local), None);
    }

    #[test]
    fn whole_program_eta_expands_escaping_inline_method() {
        // A StateT method builds a result before returning the function that takes the IO
        // token. It escapes as a value, so call-arity analysis cannot add that parameter.
        let pair = |a, b| Core::Con("Builtin.(,)".into(), vec![a, b]);
        let result = Core::Let(
            vec![("result".into(), pair(v("value"), v("state")))],
            Box::new(Core::Lam(
                "token".into(),
                Box::new(pair(v("token"), pair(v("result"), v("result")))),
            )),
        );
        let method = "T.stateMethod";
        let mut binds = vec![
            TopBind {
                name: method.into(),
                body: Core::Lam(
                    "value".into(),
                    Box::new(Core::Lam("state".into(), Box::new(result))),
                ),
            },
            inline_marker(method, "I2%A"),
            TopBind {
                name: "Main.main".into(),
                body: pair(v(method), Core::Lit(Lit::Int(0))),
            },
        ];
        simplify_whole_program(&mut binds);
        let method = binds.iter().find(|b| b.name == method).unwrap();
        assert_eq!(lambdas(&method.body).0, 3);
    }

    #[test]
    fn call_arity_expands_saturated_calls_and_inline_eta_preserves_strict_cases() {
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        let mut binds = vec![
            TopBind {
                name: "M.monadic".into(),
                body: Core::Lam(
                    "x".into(),
                    Box::new(Core::Case(
                        Box::new(app(v("M.effect"), v("x"))),
                        "r".into(),
                        vec![Alt::Default(Core::Lam("s".into(), Box::new(v("s"))))],
                    )),
                ),
            },
            TopBind {
                name: "M.escaping".into(),
                body: Core::Lam(
                    "x".into(),
                    Box::new(Core::Case(
                        Box::new(app(v("M.effect"), v("x"))),
                        "r".into(),
                        vec![Alt::Default(Core::Lam("s".into(), Box::new(v("s"))))],
                    )),
                ),
            },
            TopBind {
                name: "Main.main".into(),
                body: Core::Con(
                    "Builtin.(,)".into(),
                    vec![
                        app(app(v("M.monadic"), Core::Lit(Lit::Int(1))), Core::Lit(Lit::Int(2))),
                        v("M.escaping"),
                    ],
                ),
            },
        ];
        let changed = global_call_arity_eta_expand(&mut binds);
        assert!(changed.contains("M.monadic"), "non-escaping over-applied helper should eta-expand");
        assert!(!changed.contains("M.escaping"), "escaping helper must not eta-expand");
        assert_eq!(lambdas(&binds[0].body).0, 2);
        assert_eq!(lambdas(&binds[1].body).0, 1);

        let mut inl_binds = vec![TopBind {
            name: "M.wrap".into(),
            body: Core::Lam(
                "x".into(),
                Box::new(Core::Case(
                    Box::new(v("x")),
                    "xb".into(),
                    vec![Alt::Default(Core::Lam("s".into(), Box::new(Core::Prim("+#".into(), vec![v("xb"), v("s")]))))],
                )),
            ),
        }];
        let mut rules = Rules {
            by_head: HashMap::default(),
            protected: HashSet::default(),
            inlines: HashMap::default(),
        };
        rules.inlines.insert("M.wrap".into(), (true, Act::Always, 1));
        assert!(eta_expand_ex(&mut inl_binds, None, &rules, false).is_empty());
        assert_eq!(lambdas(&inl_binds[0].body).0, 1);
        // A partial application must still force x before answering a function.
        assert!(eta_expand_ex(&mut inl_binds, None, &rules, true).is_empty());
        assert_eq!(lambdas(&inl_binds[0].body).0, 1);
    }

    #[test]
    fn integer_to_int_folds_through_nested_case_let_and_fail() {
        let expr = Core::Prim(
            "integerToInt".into(),
            vec![Core::Case(
                Box::new(v("c")),
                "cb".into(),
                vec![
                    Alt::Con(
                        "GHC.Internal.Word.W8#".into(),
                        vec!["w".into()],
                        Core::Let(
                            vec![("unused".into(), Core::Lit(Lit::Int(1)))],
                            Box::new(Core::Case(
                                Box::new(v("w")),
                                "w1".into(),
                                vec![Alt::Default(Core::Con(
                                    "GHC.Num.Integer.IS".into(),
                                    vec![v("w1")],
                                ))],
                            )),
                        ),
                    ),
                    Alt::Default(Core::Fail("non-exhaustive".into())),
                ],
            )],
        );
        let mut binds = vec![TopBind {
            name: "Main.main".into(),
            body: Core::Lam("c".into(), Box::new(expr)),
        }];
        simplify_whole_program(&mut binds);
        let s = format!("{:?}", binds[0].body);
        assert!(!s.contains("GHC.Num.Integer.IS"), "IS should fold away: {s}");
        assert!(!s.contains("integerToInt"), "integerToInt should fold away: {s}");
    }

    #[test]
    fn inline_pragma_single_callback_above_2x_inlines_with_lambda_arg() {
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        // Build a flat multi-branch non-recursive INLINE function whose body is ~350 Core nodes
        // (> 2*120, <= 6*120) and applies its single parameter `f`.
        let mut alts: Vec<Alt> = (0..70i64)
            .map(|i| {
                Alt::Lit(
                    Lit::Int(i),
                    Core::Prim("+#".into(), vec![app(v("f"), Core::Lit(Lit::Int(i))), Core::Lit(Lit::Int(i + 1))]),
                )
            })
            .collect();
        alts.push(Alt::Default(Core::Lit(Lit::Int(0))));
        let big = Core::Case(Box::new(app(v("f"), Core::Lit(Lit::Int(0)))), "c0".into(), alts);
        let big_sz = size(&big, 800);
        assert!(big_sz > 240 && big_sz <= 720, "unexpected big_sz={big_sz}");
        let mut binds = vec![
            TopBind {
                name: "M.decode".into(),
                body: Core::Lam("f".into(), Box::new(big)),
            },
            inline_marker("M.decode", "I1%A"),
            TopBind {
                name: "M.withLam".into(),
                body: Core::Lam(
                    "x".into(),
                    Box::new(app(
                        v("M.decode"),
                        Core::Lam("i".into(), Box::new(Core::Prim("+#".into(), vec![v("x"), v("i")]))),
                    )),
                ),
            },
            TopBind {
                name: "M.knownTop".into(),
                body: Core::Lam("i".into(), Box::new(Core::Prim("+#".into(), vec![v("i"), Core::Lit(Lit::Int(1))]))),
            },
            TopBind {
                name: "M.withTop".into(),
                body: Core::Lam("_x".into(), Box::new(app(v("M.decode"), v("M.knownTop")))),
            },
            TopBind {
                name: "M.withVar".into(),
                body: Core::Lam("g".into(), Box::new(app(v("M.decode"), v("g")))),
            },
            TopBind {
                name: "Main.main".into(),
                body: Core::Con("Builtin.(,,)".into(), vec![v("M.withLam"), v("M.withTop"), v("M.withVar")]),
            },
        ];
        simplify_whole_program(&mut binds);
        let with_lam = binds.iter().find(|b| b.name == "M.withLam").unwrap();
        let with_top = binds.iter().find(|b| b.name == "M.withTop").unwrap();
        let with_var = binds.iter().find(|b| b.name == "M.withVar").unwrap();
        assert!(!mentions(&with_lam.body, "M.decode"), "literal lambda arg should inline M.decode");
        assert!(mentions(&with_top.body, "M.decode"), "top-level function arg must not inline >2*limit M.decode");
        assert!(mentions(&with_var.body, "M.decode"), "unknown var arg must not inline M.decode");
    }

    #[test]
    fn factor_join_case_collapses_nested_con_match_chain() {
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        let unit = || Core::Con("Builtin.()".into(), vec![]);
        let l_arm = |idx: usize, tok: &str, res: i64, fail: Core| -> Core {
            Core::Case(
                Box::new(v("term")),
                format!("cb{idx}"),
                vec![
                    Alt::Con(
                        "M.L".into(),
                        vec![format!("loc{idx}"), format!("tok{idx}")],
                        Core::Case(
                            Box::new(v(&format!("tok{idx}"))),
                            format!("tb{idx}"),
                            vec![
                                Alt::Con(tok.into(), vec![], Core::Lit(Lit::Int(res))),
                                Alt::Default(fail.clone()),
                            ],
                        ),
                    ),
                    Alt::Default(fail),
                ],
            )
        };
        let mut chain = l_arm(4, "M.T4", 4, Core::Lit(Lit::Int(-1)));
        for (idx, tok, res) in [(3, "M.T3", 3), (2, "M.T2", 2), (1, "M.T1", 1)] {
            let k = format!("k{idx}");
            let u = format!("u{idx}");
            let call_k = app(v(&k), unit());
            chain = Core::Let(
                vec![(k, Core::Lam(u, Box::new(chain)))],
                Box::new(l_arm(idx, tok, res, call_k)),
            );
        }
        let mut binds = vec![TopBind {
            name: "Main.main".into(),
            body: Core::Lam("term".into(), Box::new(chain)),
        }];
        simplify_whole_program(&mut binds);
        let Core::Lam(_, body) = &binds[0].body else { panic!("{:?}", binds[0].body) };
        let Core::Case(scrut, _, outer_alts) = &**body else { panic!("{body:?}") };
        assert!(matches!(&**scrut, Core::Var(x) if x == "term"));
        assert_eq!(outer_alts.len(), 2, "expected single L + Default: {outer_alts:?}");
        let Alt::Con(con, _, inner) = &outer_alts[0] else { panic!("{outer_alts:?}") };
        assert_eq!(con, "M.L");
        let Core::Case(_, _, tok_alts) = inner else { panic!("expected flat inner token case: {inner:?}") };
        assert_eq!(tok_alts.len(), 5, "expected 4 token constructors + Default: {tok_alts:?}");
    }

    #[test]
    fn call_arity_expands_medium_body_above_200_nodes() {
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        // Build a ~310-node non-escaping function (above the old 200-node cap, within 800) that
        // takes 1 param and returns a lambda, called everywhere with 2 args.
        let mut guard_expr = v("x");
        for i in 0..150 {
            guard_expr = Core::Prim("+#".into(), vec![guard_expr, Core::Lit(Lit::Int(i))]);
        }
        let body = Core::Case(
            Box::new(guard_expr),
            "r".into(),
            vec![Alt::Default(Core::Lam("s".into(), Box::new(Core::Prim("+#".into(), vec![v("r"), v("s")]))))],
        );
        let body_sz = size(&body, 900);
        assert!(body_sz > 200 && body_sz <= 800, "unexpected body_sz={body_sz}");
        let mut binds = vec![
            TopBind {
                name: "M.dispatch".into(),
                body: Core::Lam("x".into(), Box::new(body)),
            },
            TopBind {
                name: "Main.main".into(),
                body: app(app(v("M.dispatch"), Core::Lit(Lit::Int(1))), Core::Lit(Lit::Int(2))),
            },
        ];
        let changed = global_call_arity_eta_expand(&mut binds);
        assert!(changed.contains("M.dispatch"));
        assert_eq!(lambdas(&binds[0].body).0, 2);
    }

    #[test]
    fn strict_prim_offaddr_forces_args_and_folds_narrow_ops() {
        assert!(is_strict_prim("indexInt32OffAddr#"));
        assert!(is_strict_prim("plusAddr#"));
        assert!(is_strict_prim("narrow8Word#"));
        assert!(!is_strict_prim("integerAdd"));
        assert!(is_total_prim_op("narrow8Word#", &[]));
        assert!(is_total_prim_op("plusAddr#", &[]));
        assert!(!is_total_prim_op("indexInt32OffAddr#", &[]));
        assert!(!is_total_prim_op("remAddr#", &[]));
        // Constant folding for narrow*, not#, quotWord#, remWord#.
        assert_eq!(fold("narrow8Word#", &[Core::Lit(Lit::Int(300))]), Some(44));
        assert_eq!(fold("narrow8Int#", &[Core::Lit(Lit::Int(255))]), Some(-1));
        assert_eq!(fold("not#", &[Core::Lit(Lit::Int(0))]), Some(-1));
        assert_eq!(fold("quotWord#", &[Core::Lit(Lit::Int(17)), Core::Lit(Lit::Int(5))]), Some(3));
        assert_eq!(fold("remWord#", &[Core::Lit(Lit::Int(17)), Core::Lit(Lit::Int(5))]), Some(2));
        // ANF-evaluating a lazy expression passed to indexInt32OffAddr# unboxes it via Case
        // rather than leaving an unevaluated thunk argument inside Prim.
        let mut binds = vec![
            TopBind {
                name: "M.idx".into(),
                body: Core::Lam(
                    "a".into(),
                    Box::new(Core::Lam(
                        "x".into(),
                        Box::new(Core::Prim(
                            "indexInt32OffAddr#".into(),
                            vec![v("a"), Core::App(Box::new(v("M.ext")), Box::new(v("x")))],
                        )),
                    )),
                ),
            },
            TopBind {
                name: "Main.main".into(),
                body: v("M.idx"),
            },
        ];
        simplify_whole_program(&mut binds);
        let idx = binds.iter().find(|b| b.name == "M.idx").unwrap();
        let s = format!("{:?}", idx.body);
        assert!(s.contains("Case(App(Var(\"M.ext\")"), "expected strict ANF Case on indexInt32OffAddr# arg: {s}");
        // Static Lit::Addr arguments must stay inline (not hoisted into a dead Case).
        let mut lit_binds = vec![
            TopBind {
                name: "M.litIdx".into(),
                body: Core::Lam(
                    "i".into(),
                    Box::new(Core::Prim(
                        "indexWord8OffAddr#".into(),
                        vec![Core::Lit(Lit::Addr("abc".into())), v("i")],
                    )),
                ),
            },
            TopBind {
                name: "Main.main".into(),
                body: v("M.litIdx"),
            },
        ];
        simplify_whole_program(&mut lit_binds);
        let lit_idx = lit_binds.iter().find(|b| b.name == "M.litIdx").unwrap();
        assert!(
            matches!(&lit_idx.body, Core::Lam(_, body) if matches!(&**body, Core::Prim(p, args) if p == "indexWord8OffAddr#" && matches!(&args[0], Core::Lit(Lit::Addr(_))))),
            "Lit::Addr must remain inline in indexWord8OffAddr#: {:?}",
            lit_idx.body
        );
    }

    #[test]
    fn coreprep_expands_runrw_lazy_and_strips_noinline() {
        let app = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        let make_binds = || {
            vec![
                TopBind { name: "GHC.Prim.realWorld#".into(), body: Core::Prim("realWorld#".into(), vec![]) },
                TopBind {
                    name: "GHC.Magic.runRW#".into(),
                    body: Core::Lam("m".into(), Box::new(app(v("m"), v("GHC.Prim.realWorld#")))),
                },
                TopBind { name: "GHC.Magic.lazy".into(), body: Core::Lam("x".into(), Box::new(v("x"))) },
                TopBind { name: "GHC.Magic.noinline".into(), body: Core::Lam("x".into(), Box::new(v("x"))) },
                TopBind { name: "GHC.Magic.$rule%inl0%GHC.Magic.runRW#%N%A".into(), body: Core::Lit(Lit::Char('i')) },
                TopBind { name: "GHC.Magic.$rule%inl1%GHC.Magic.lazy%N%A".into(), body: Core::Lit(Lit::Char('i')) },
                TopBind { name: "GHC.Magic.$rule%inl2%GHC.Magic.noinline%N%A".into(), body: Core::Lit(Lit::Char('i')) },
                TopBind {
                    name: "M.small".into(),
                    body: Core::Lam("x".into(), Box::new(Core::Prim("+#".into(), vec![v("x"), Core::Lit(Lit::Int(1))]))),
                },
                TopBind {
                    name: "M.peek".into(),
                    body: Core::Lam(
                        "addr".into(),
                        Box::new(Core::Lam(
                            "fp".into(),
                            Box::new(Core::Case(
                                Box::new(app(
                                    v("GHC.Magic.runRW#"),
                                    Core::Lam(
                                        "rw".into(),
                                        Box::new(Core::Case(
                                            Box::new(Core::Prim(
                                                "readWord8OffAddr#".into(),
                                                vec![v("addr"), Core::Lit(Lit::Int(0)), v("rw")],
                                            )),
                                            "r".into(),
                                            vec![Alt::Con(
                                                "Builtin.(,)".into(),
                                                vec!["rw1".into(), "b".into()],
                                                Core::Case(
                                                    Box::new(Core::Prim("touch#".into(), vec![v("fp"), v("rw1")])),
                                                    "rw2".into(),
                                                    vec![Alt::Default(Core::Con(
                                                        "Builtin.(,)".into(),
                                                        vec![v("rw2"), v("b")],
                                                    ))],
                                                ),
                                            )],
                                        )),
                                    ),
                                )),
                                "res".into(),
                                vec![Alt::Con(
                                    "Builtin.(,)".into(),
                                    vec!["_s".into(), "val".into()],
                                    app(v("GHC.Magic.lazy"), v("val")),
                                )],
                            )),
                        )),
                    ),
                },
                TopBind {
                    name: "M.noinlUse".into(),
                    body: Core::Lam("x".into(), Box::new(app(app(v("GHC.Magic.noinline"), v("M.small")), v("x")))),
                },
                TopBind {
                    name: "Main.main".into(),
                    body: Core::Con("Builtin.(,)".into(), vec![v("M.peek"), v("M.noinlUse")]),
                },
            ]
        };

        // Package mode must keep runRW#, lazy, and noinline intact for link-time floating.
        let mut pkg = make_binds();
        simplify(&mut pkg);
        let pkg_peek = format!("{:?}", pkg.iter().find(|b| b.name == "M.peek").unwrap().body);
        assert!(pkg_peek.contains("GHC.Magic.runRW#"), "package mode must keep runRW#: {pkg_peek}");
        let pkg_noinl = format!("{:?}", pkg.iter().find(|b| b.name == "M.noinlUse").unwrap().body);
        assert!(pkg_noinl.contains("GHC.Magic.noinline"), "package mode must keep noinline: {pkg_noinl}");

        // Whole-program mode expands runRW# + lazy (collapsing the state pair while keeping touch#)
        // and strips noinline after simplification without inlining M.small.
        let mut wp = make_binds();
        simplify_whole_program(&mut wp);
        let peek = format!("{:?}", wp.iter().find(|b| b.name == "M.peek").unwrap().body);
        assert!(!peek.contains("GHC.Magic.runRW#"), "runRW# should expand in whole-program mode: {peek}");
        assert!(!peek.contains("GHC.Magic.lazy"), "lazy should expand in whole-program mode: {peek}");
        assert!(peek.contains("touch#"), "touch# barrier must remain: {peek}");
        assert_eq!(
            peek.matches("Con(\"Builtin.(,)\"").count(),
            1,
            "outer state pair and case should cancel, leaving only readWord8OffAddr# return match: {peek}"
        );
        assert!(peek.contains("Default(Var(\"b\"))"), "touch# should return b directly: {peek}");
        let noinl = format!("{:?}", wp.iter().find(|b| b.name == "M.noinlUse").unwrap().body);
        assert!(!noinl.contains("GHC.Magic.noinline"), "noinline wrapper should be stripped: {noinl}");
        assert!(noinl.contains("M.small"), "noinline must still block inlining of M.small: {noinl}");
    }

    #[test]
    fn fold_plus_addr_case_eliminates_addr_alloc_for_byte_ops_only() {
        let mut binds = vec![
            // Byte-stride 0# and non-zero 1# (UTF-8 style) both fold and eliminate plusAddr#.
            TopBind {
                name: "M.utf8".into(),
                body: Core::Lam(
                    "a".into(),
                    Box::new(Core::Lam(
                        "off".into(),
                        Box::new(Core::Case(
                            Box::new(Core::Prim("plusAddr#".into(), vec![v("a"), v("off")])),
                            "u".into(),
                            vec![Alt::Default(Core::Case(
                                Box::new(Core::Prim(
                                    "indexWord8OffAddr#".into(),
                                    vec![v("u"), Core::Lit(Lit::Int(0))],
                                )),
                                "b0".into(),
                                vec![Alt::Default(Core::Case(
                                    Box::new(Core::Prim(
                                        "indexWord8OffAddr#".into(),
                                        vec![v("u"), Core::Lit(Lit::Int(1))],
                                    )),
                                    "b1".into(),
                                    vec![Alt::Default(Core::Prim("+#".into(), vec![v("b0"), v("b1")]))],
                                ))],
                            ))],
                        )),
                    )),
                ),
            },
            // Scaled 4-byte indexInt32OffAddr# must NOT fold plusAddr# (offset scale != 1).
            TopBind {
                name: "M.scaled".into(),
                body: Core::Lam(
                    "a".into(),
                    Box::new(Core::Lam(
                        "off".into(),
                        Box::new(Core::Case(
                            Box::new(Core::Prim("plusAddr#".into(), vec![v("a"), v("off")])),
                            "u".into(),
                            vec![Alt::Default(Core::Prim(
                                "indexInt32OffAddr#".into(),
                                vec![v("u"), Core::Lit(Lit::Int(0))],
                            ))],
                        )),
                    )),
                ),
            },
            // plusAddr# a 0# simplifies to a via identity().
            TopBind {
                name: "M.zero".into(),
                body: Core::Lam(
                    "a".into(),
                    Box::new(Core::Prim("plusAddr#".into(), vec![v("a"), Core::Lit(Lit::Int(0))])),
                ),
            },
            TopBind {
                name: "Main.main".into(),
                body: Core::Con(
                    "Builtin.(,,)".into(),
                    vec![v("M.utf8"), v("M.scaled"), v("M.zero")],
                ),
            },
        ];
        simplify_whole_program(&mut binds);
        let utf8 = format!("{:?}", binds.iter().find(|b| b.name == "M.utf8").unwrap().body);
        assert!(!utf8.contains("plusAddr#"), "byte-stride OffAddr# uses should fold plusAddr#: {utf8}");
        assert!(utf8.contains("indexWord8OffAddr#"), "expected indexWord8OffAddr#: {utf8}");
        let scaled = format!("{:?}", binds.iter().find(|b| b.name == "M.scaled").unwrap().body);
        assert!(scaled.contains("plusAddr#"), "scaled indexInt32OffAddr# must keep plusAddr#: {scaled}");
        let zero = format!("{:?}", binds.iter().find(|b| b.name == "M.zero").unwrap().body);
        assert!(!zero.contains("plusAddr#"), "plusAddr# a 0# should fold to a: {zero}");

        let eval_both: HashSet<String> = ["a".to_string(), "off".to_string()].into_iter().collect();
        let empty_eval: HashSet<String> = HashSet::default();

        // Directly verify shadowing of `off` blocks fold_plus_addr_case (before alpha-renaming).
        let mut shadow_case = Core::Case(
            Box::new(Core::Prim("plusAddr#".into(), vec![v("a"), v("off")])),
            "u".into(),
            vec![Alt::Default(Core::Lam(
                "off".into(),
                Box::new(Core::Prim(
                    "indexWord8OffAddr#".into(),
                    vec![v("u"), Core::Lit(Lit::Int(0))],
                )),
            ))],
        );
        assert!(!fold_plus_addr_case(&mut shadow_case, &eval_both), "shadowed offset variable must block fold");

        // Directly verify a non-zero offset under a lambda blocks fold_plus_addr_case.
        let mut under_lam_case = Core::Case(
            Box::new(Core::Prim("plusAddr#".into(), vec![v("a"), v("off")])),
            "u".into(),
            vec![Alt::Default(Core::Lam(
                "k".into(),
                Box::new(Core::Prim(
                    "indexWord8OffAddr#".into(),
                    vec![v("u"), Core::Lit(Lit::Int(1))],
                )),
            ))],
        );
        assert!(!fold_plus_addr_case(&mut under_lam_case, &eval_both), "non-zero offset under lambda must block fold");

        // Unevaluated base/off with zero uses or conditional use must NOT fold (strictness soundness).
        let mut dead_case = Core::Case(
            Box::new(Core::Prim("plusAddr#".into(), vec![v("a"), v("off")])),
            "u".into(),
            vec![Alt::Default(Core::Lit(Lit::Int(42)))],
        );
        assert!(!fold_plus_addr_case(&mut dead_case, &empty_eval), "zero uses must not fold");
        assert!(!fold_plus_addr_case(&mut dead_case, &eval_both), "zero uses must not fold even if eval");

        let mut branch_case = Core::Case(
            Box::new(Core::Prim("plusAddr#".into(), vec![v("a"), v("off")])),
            "u".into(),
            vec![Alt::Default(Core::Case(
                Box::new(v("cond")),
                "c".into(),
                vec![
                    Alt::Lit(Lit::Int(1), Core::Lit(Lit::Int(0))),
                    Alt::Default(Core::Prim("indexWord8OffAddr#".into(), vec![v("u"), Core::Lit(Lit::Int(0))])),
                ],
            ))],
        );
        assert!(!fold_plus_addr_case(&mut branch_case, &empty_eval), "unevaluated branch must not fold");
        assert!(fold_plus_addr_case(&mut branch_case, &eval_both), "evaluated branch may fold");

        // `read*OffAddr#` with non-zero variable offset must NOT fold (would create non-ANF thunk),
        // while zero offset folds cleanly to an atom.
        let mut read_add = Core::Case(
            Box::new(Core::Prim("plusAddr#".into(), vec![v("a"), v("off")])),
            "u".into(),
            vec![Alt::Default(Core::Prim(
                "readWord8OffAddr#".into(),
                vec![v("u"), Core::Lit(Lit::Int(1)), v("rw")],
            ))],
        );
        assert!(!fold_plus_addr_case(&mut read_add, &eval_both), "read* with needs_add must not fold");

        let mut read_zero = Core::Case(
            Box::new(Core::Prim("plusAddr#".into(), vec![v("a"), v("off")])),
            "u".into(),
            vec![Alt::Default(Core::Prim(
                "readWord8OffAddr#".into(),
                vec![v("u"), Core::Lit(Lit::Int(0)), v("rw")],
            ))],
        );
        assert!(fold_plus_addr_case(&mut read_zero, &eval_both), "read* with 0# offset should fold");
    }

    #[test]
    fn float_let_into_case_descends_into_outer_case_scrutinee() {
        // Make the outer case too large for `push_small_case` and have two inner arms return `Just`
        // (so `no_dup` is false), ensuring the outer `Case` survives `self.expr(body)` and
        // `float_let_into_case` actually descends into its scrutinee (`case_depth > 0`).
        let mut big_just = v("a");
        for k in 0..30 {
            big_just = Core::App(Box::new(Core::App(Box::new(v("T.comb")), Box::new(big_just))), Box::new(Core::Lit(Lit::Int(k))));
        }
        let body = Core::Lam(
            "st".into(),
            Box::new(Core::Lam(
                "i".into(),
                Box::new(Core::Let(
                    vec![("off".into(), Core::Prim("+#".into(), vec![v("st"), v("i")]))],
                    Box::new(Core::Case(
                        Box::new(Core::Case(
                            Box::new(v("i")),
                            "c".into(),
                            vec![
                                Alt::Lit(
                                    Lit::Int(1),
                                    Core::Con(
                                        "Just".into(),
                                        vec![Core::Prim("+#".into(), vec![v("off"), Core::Lit(Lit::Int(1))])],
                                    ),
                                ),
                                Alt::Lit(Lit::Int(2), Core::Con("Just".into(), vec![Core::Lit(Lit::Int(7))])),
                                Alt::Default(v("Nothing")),
                            ],
                        )),
                        "r".into(),
                        vec![
                            Alt::Con("Just".into(), vec!["a".into()], big_just),
                            Alt::Con("Nothing".into(), vec![], Core::Lit(Lit::Int(0))),
                        ],
                    )),
                )),
            )),
        );
        let mut binds = vec![TopBind { name: "f".into(), body }];
        simplify(&mut binds);
        fn has_let_above_outer_case(e: &Core) -> bool {
            let (_, body) = lambdas(e);
            matches!(body, Core::Let(..))
        }
        assert!(
            !has_let_above_outer_case(&binds[0].body),
            "let off should float into the 1# arm of the inner scrutinee case, got: {:?}",
            binds[0].body
        );
    }

    #[test]
    fn forced_tracks_path_sensitive_strictness_through_case_of_case() {
        // `happyDoAction` strictness shape:
        // `case (case i >=# 0# of 1# -> Just (st +# i); _ -> Nothing) of Just a -> a; Nothing -> st +# 1#`
        // Both paths force `st` (the `1#` path via `Just a -> a` forcing `st +# i`, and the `_` path
        // via `Nothing -> st +# 1#`), even though the outer alts' blind intersection is empty.
        let expr = Core::Case(
            Box::new(Core::Case(
                Box::new(Core::Prim(">=#".into(), vec![v("i"), Core::Lit(Lit::Int(0))])),
                "c".into(),
                vec![
                    Alt::Lit(Lit::Int(1), Core::Con("Just".into(), vec![Core::Prim("+#".into(), vec![v("st"), v("i")])])),
                    Alt::Default(Core::Con("Nothing".into(), vec![])),
                ],
            )),
            "r".into(),
            vec![
                Alt::Con("Just".into(), vec!["a".into()], v("a")),
                Alt::Con("Nothing".into(), vec![], Core::Prim("+#".into(), vec![v("st"), Core::Lit(Lit::Int(1))])),
            ],
        );
        let f = forced(&expr, &HashMap::default());
        assert!(f.contains("st"), "st is forced on both paths through case-of-case, got: {f:?}");
        assert!(f.contains("i"), "i is forced by inner scrutinee, got: {f:?}");

        // Negative case: when `Just a` ignores `a`, `st` is NOT forced on the `1#` path.
        let lazy_expr = Core::Case(
            Box::new(Core::Case(
                Box::new(Core::Prim(">=#".into(), vec![v("i"), Core::Lit(Lit::Int(0))])),
                "c".into(),
                vec![
                    Alt::Lit(Lit::Int(1), Core::Con("Just".into(), vec![Core::Prim("+#".into(), vec![v("st"), v("i")])])),
                    Alt::Default(Core::Con("Nothing".into(), vec![])),
                ],
            )),
            "r".into(),
            vec![
                Alt::Con("Just".into(), vec!["a".into()], Core::Lit(Lit::Int(99))),
                Alt::Con("Nothing".into(), vec![], Core::Prim("+#".into(), vec![v("st"), Core::Lit(Lit::Int(1))])),
            ],
        );
        let f_lazy = forced(&lazy_expr, &HashMap::default());
        assert!(!f_lazy.contains("st"), "st must NOT be considered forced when Just ignores its payload");
    }

    #[test]
    fn forced_tracks_nullary_con_var_in_case_of_case() {
        // Real Core represents nullary constructors like `GHC.Internal.Maybe.Nothing` as `Core::Var`.
        let expr = Core::Case(
            Box::new(Core::Case(
                Box::new(Core::Prim(">=#".into(), vec![v("i"), Core::Lit(Lit::Int(0))])),
                "c".into(),
                vec![
                    Alt::Lit(
                        Lit::Int(1),
                        Core::Con("GHC.Internal.Maybe.Just".into(), vec![Core::Prim("+#".into(), vec![v("st"), v("i")])]),
                    ),
                    Alt::Default(v("GHC.Internal.Maybe.Nothing")),
                ],
            )),
            "r".into(),
            vec![
                Alt::Con("GHC.Internal.Maybe.Just".into(), vec!["a".into()], v("a")),
                Alt::Con(
                    "GHC.Internal.Maybe.Nothing".into(),
                    vec![],
                    Core::Prim("+#".into(), vec![v("st"), Core::Lit(Lit::Int(1))]),
                ),
            ],
        );
        let f = forced(&expr, &HashMap::default());
        assert!(f.contains("st"), "st is forced on both paths when Nothing is Core::Var, got: {f:?}");

        // Shadowed local variable inside scrutinee must NOT match the nullary constructor alt.
        let shadowed_inner = Core::Case(
            Box::new(Core::Let(
                vec![("GHC.Internal.Maybe.Nothing".into(), v("unknown"))],
                Box::new(v("GHC.Internal.Maybe.Nothing")),
            )),
            "r".into(),
            vec![
                Alt::Con("GHC.Internal.Maybe.Just".into(), vec!["a".into()], Core::Lit(Lit::Int(0))),
                Alt::Con(
                    "GHC.Internal.Maybe.Nothing".into(),
                    vec![],
                    Core::Prim("+#".into(), vec![v("st"), Core::Lit(Lit::Int(1))]),
                ),
            ],
        );
        let f_shad_inner = forced(&shadowed_inner, &HashMap::default());
        assert!(!f_shad_inner.contains("st"), "inner shadowed local var must not match nullary constructor alt");

        // Enclosing-scope shadowed local variable ABOVE the outer Case must ALSO NOT match.
        let shadowed_enclosing = Core::Let(
            vec![("GHC.Internal.Maybe.Nothing".into(), v("unknown"))],
            Box::new(Core::Case(
                Box::new(Core::Case(
                    Box::new(v("i")),
                    "c".into(),
                    vec![
                        Alt::Lit(Lit::Int(1), v("GHC.Internal.Maybe.Nothing")),
                        Alt::Default(v("GHC.Internal.Maybe.Nothing")),
                    ],
                )),
                "r".into(),
                vec![
                    Alt::Con("GHC.Internal.Maybe.Just".into(), vec!["a".into()], Core::Lit(Lit::Int(0))),
                    Alt::Con(
                        "GHC.Internal.Maybe.Nothing".into(),
                        vec![],
                        Core::Prim("+#".into(), vec![v("st"), Core::Lit(Lit::Int(1))]),
                    ),
                ],
            )),
        );
        let f_shad_enc = forced(&shadowed_enclosing, &HashMap::default());
        assert!(!f_shad_enc.contains("st"), "enclosing shadowed local var must not match nullary constructor alt");
    }

    #[test]
    fn float_closed_dicts_floats_bare_saturated_dict_app_inside_lambda() {
        // Inside `\x -> T.use (T.$fStream T.$fMonadIO) x`, the bare saturated closed dict app
        // `T.$fStream T.$fMonadIO` must float to a top-level CAF, while a partial prefix or
        // an app mentioning local `x` must not.
        let mut binds = vec![
            TopBind {
                name: "T.$fStream".into(),
                body: Core::Lam("m".into(), Box::new(Core::Con("T.D:Stream".into(), vec![v("m")]))),
            },
            TopBind {
                name: "T.$fPair".into(),
                body: Core::Lam(
                    "a".into(),
                    Box::new(Core::Lam("b".into(), Box::new(Core::Con("T.D:Pair".into(), vec![v("a"), v("b")])))),
                ),
            },
            TopBind {
                name: "T.caller".into(),
                body: Core::Lam(
                    "x".into(),
                    Box::new(Core::App(
                        Box::new(Core::App(
                            Box::new(v("T.use")),
                            Box::new(Core::App(Box::new(v("T.$fStream")), Box::new(v("T.$fMonadIO")))),
                        )),
                        Box::new(Core::App(
                            Box::new(Core::App(Box::new(v("T.$fPair")), Box::new(v("T.$fMonadIO")))),
                            Box::new(v("x")),
                        )),
                    )),
                ),
            },
        ];
        let mut budget = usize::MAX;
        float_closed_dicts(&mut binds, 0, &mut budget);
        let floated: Vec<&TopBind> = binds.iter().filter(|b| b.name.starts_with("T.caller%dict0_")).collect();
        assert_eq!(floated.len(), 1, "exactly the saturated closed $fStream app should float, got: {floated:?}");
        assert_eq!(
            floated[0].body,
            Core::App(Box::new(v("T.$fStream")), Box::new(v("T.$fMonadIO")))
        );
    }

    #[test]
    fn expand_closed_dict_apps_floats_inline_dict_knot_arg() {
        // `$fB (let this = D:A this in this)` should float the inline knot to a top-level
        // self-recursive CAF and expand `$fB` against it.
        let knot = Core::Let(
            vec![("this".into(), Core::Con("T.D:A".into(), vec![v("this")]))],
            Box::new(v("this")),
        );
        let mut binds = vec![
            TopBind {
                name: "T.$fB".into(),
                body: Core::Lam("da".into(), Box::new(Core::Con("T.D:B".into(), vec![v("da")]))),
            },
            TopBind {
                name: "T.d".into(),
                body: Core::App(Box::new(v("T.$fB")), Box::new(knot)),
            },
        ];
        expand_closed_dict_apps(&mut binds, 0);
        let td = binds.iter().find(|b| b.name == "T.d").unwrap();
        assert!(
            matches!(&td.body, Core::Con(k, args) if k == "T.D:B" && args.len() == 1 && matches!(&args[0], Core::Var(_))),
            "T.d should expand to T.D:B <floated_knot>, got: {:?}",
            td.body
        );
        let floated = binds.iter().find(|b| b.name.starts_with("T.d%arg")).expect("inline knot floated");
        assert!(
            matches!(&floated.body, Core::Con(k, args) if k == "T.D:A" && args == &[Core::Var(floated.name.clone())]),
            "floated knot should self-reference its top-level name, got: {:?}",
            floated.body
        );
    }

    #[test]
    fn push_small_case_routes_through_let_and_strict_default_case() {
        // Multi-alt inner case so `sink_scrut` cannot fire, with oversized outer alternatives so
        // only `no_dup` (via `route` peeling `Let` and strict single-default `Case`) permits pushing.
        let mut big_right = v("p");
        for k in 0..30 {
            big_right = Core::App(Box::new(Core::App(Box::new(v("T.comb")), Box::new(big_right))), Box::new(Core::Lit(Lit::Int(k))));
        }
        let inner = Core::Case(
            Box::new(v("flag")),
            "fb".into(),
            vec![
                Alt::Lit(
                    Lit::Int(1),
                    Core::Let(
                        vec![("x".into(), Core::App(Box::new(v("f")), Box::new(v("io1"))))],
                        Box::new(Core::Case(
                            Box::new(v("io2")),
                            "r2".into(),
                            vec![Alt::Default(Core::Con(
                                "Right".into(),
                                vec![Core::Con("Pair".into(), vec![v("x"), v("r2")])],
                            ))],
                        )),
                    ),
                ),
                Alt::Default(Core::Con("Left".into(), vec![Core::Lit(Lit::Int(0))])),
            ],
        );
        let expr = Core::Lam(
            "flag".into(),
            Box::new(Core::Lam(
                "io1".into(),
                Box::new(Core::Lam(
                    "io2".into(),
                    Box::new(Core::Lam(
                        "f".into(),
                        Box::new(Core::Case(
                            Box::new(inner),
                            "res".into(),
                            vec![
                                Alt::Con("Right".into(), vec!["p".into()], big_right),
                                Alt::Con("Left".into(), vec!["e".into()], v("e")),
                            ],
                        )),
                    )),
                )),
            )),
        );
        let mut binds = vec![TopBind { name: "T.run".into(), body: expr }];
        simplify(&mut binds);
        fn mentions_con(e: &Core, name: &str) -> bool {
            match e {
                Core::Con(k, args) => k == name || args.iter().any(|a| mentions_con(a, name)),
                Core::App(f, a) => mentions_con(f, name) || mentions_con(a, name),
                Core::Lam(_, b) => mentions_con(b, name),
                Core::Let(bs, body) => bs.iter().any(|(_, r)| mentions_con(r, name)) || mentions_con(body, name),
                Core::Case(s, _, alts) => {
                    mentions_con(s, name)
                        || alts.iter().any(|a| match a {
                            Alt::Con(k, _, b) => k == name || mentions_con(b, name),
                            Alt::Lit(_, b) | Alt::Default(b) => mentions_con(b, name),
                        })
                }
                Core::Prim(_, args) => args.iter().any(|a| mentions_con(a, name)),
                Core::Var(_) | Core::Lit(_) | Core::Fail(_) => false,
            }
        }
        assert!(
            !mentions_con(&binds[0].body, "Right"),
            "outer Right/Left case should push via no_dup route through let + strict default case, got: {:?}",
            binds[0].body
        );
    }

    #[test]
    fn into_one_shot_floats_linear_io_inside_lambda_but_not_caf_or_unsafe() {
        let one_shot = |x: &str, body: Core| {
            Core::App(Box::new(v(ONE_SHOT)), Box::new(Core::Lam(x.into(), Box::new(body))))
        };
        let app2 = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        let linear_bind = TopBind {
            name: "T.bindStateIO".into(),
            body: Core::Lam(
                "m".into(),
                Box::new(Core::Lam(
                    "s".into(),
                    Box::new(Core::Let(
                        vec![("act".into(), app2(v("m"), v("s")))],
                        Box::new(one_shot(
                            "rw",
                            Core::Case(
                                Box::new(app2(v("act"), v("rw"))),
                                "cb".into(),
                                vec![Alt::Default(v("cb"))],
                            ),
                        )),
                    )),
                )),
            ),
        };
        let caf_bind = TopBind {
            name: "T.sharedCaf".into(),
            body: Core::Let(
                vec![("act".into(), app2(v("T.mk"), Core::Lit(Lit::Int(1))))],
                Box::new(one_shot("rw", app2(v("act"), v("rw")))),
            ),
        };
        let unsafe_bind = TopBind {
            name: "T.withUnsafe".into(),
            body: Core::Lam(
                "k".into(),
                Box::new(Core::Let(
                    vec![("act".into(), app2(v("GHC.Internal.IO.Unsafe.unsafePerformIO"), v("k")))],
                    Box::new(one_shot("rw", app2(v("act"), v("rw")))),
                )),
            ),
        };
        let mut binds = vec![linear_bind, caf_bind, unsafe_bind];
        simplify(&mut binds);
        assert_eq!(value_arity(&binds[0].body), 3, "linear StateT/IO bind should have arity 3: {:?}", binds[0].body);
        assert_eq!(value_arity(&binds[1].body), 0, "0-arity shared IO CAF must not float into oneShot: {:?}", binds[1].body);
        assert_eq!(value_arity(&binds[2].body), 1, "unsafePerformIO binding must not float into oneShot: {:?}", binds[2].body);
    }

    #[test]
    fn eta_expands_through_cheap_prim_inside_constructor() {
        let app2 = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        let ret_bind = TopBind {
            name: "T.ret".into(),
            body: Core::Lam(
                "a".into(),
                Box::new(Core::Lam(
                    "s".into(),
                    Box::new(Core::Lam(
                        "rw".into(),
                        Box::new(Core::Con(
                            "Builtin.(,)".into(),
                            vec![v("rw"), Core::Con("Builtin.(,)".into(), vec![v("a"), v("s")])],
                        )),
                    )),
                )),
            ),
        };
        let next_src = Core::Con(
            "T.Source".into(),
            vec![v("cs"), Core::Prim("+#".into(), vec![v("pos"), Core::Lit(Lit::Int(1))])],
        );
        let uncons_bind = TopBind {
            name: "T.uncons".into(),
            body: Core::Lam(
                "src".into(),
                Box::new(Core::Case(
                    Box::new(v("src")),
                    "cb".into(),
                    vec![Alt::Con(
                        "T.Source".into(),
                        vec!["cs".into(), "pos".into()],
                        Core::Let(
                            vec![(
                                "r".into(),
                                app2(v("T.ret"), Core::Con("GHC.Internal.Maybe.Just".into(), vec![next_src])),
                            )],
                            Box::new(Core::Lam(
                                "s".into(),
                                Box::new(Core::Lam("rw".into(), Box::new(app2(app2(v("r"), v("s")), v("rw"))))),
                            )),
                        ),
                    )],
                )),
            ),
        };
        let mut binds = vec![ret_bind, uncons_bind];
        let rules = Rules { by_head: HashMap::default(), protected: HashSet::default(), inlines: HashMap::default() };
        let changed = eta_expand(&mut binds, None, &rules);
        assert!(changed.contains("T.uncons"));
        assert_eq!(params(&binds[1].body).0.len(), 3, "{:?}", binds[1].body);
    }

    #[test]
    fn post_eta_and_late_alias_re_simplifies_callers() {
        let app2 = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        let caller = TopBind {
            name: "T.caller".into(),
            body: Core::Lam(
                "x".into(),
                Box::new(Core::Lam(
                    "s".into(),
                    Box::new(Core::Lam("rw".into(), Box::new(app2(app2(app2(v("T.alias"), v("x")), v("s")), v("rw"))))),
                )),
            ),
        };
        let alias = TopBind {
            name: "T.alias".into(),
            body: Core::Case(
                Box::new(v("T.dict")),
                "d".into(),
                vec![Alt::Con("T.D".into(), vec!["m".into()], v("m"))],
            ),
        };
        let dict = TopBind {
            name: "T.dict".into(),
            body: Core::Con("T.D".into(), vec![v("T.ret")]),
        };
        let ret = TopBind {
            name: "T.ret".into(),
            body: Core::Lam(
                "a".into(),
                Box::new(Core::Lam(
                    "s".into(),
                    Box::new(Core::Lam(
                        "rw".into(),
                        Box::new(Core::Con(
                            "Builtin.(,)".into(),
                            vec![v("rw"), Core::Con("Builtin.(,)".into(), vec![v("a"), v("s")])],
                        )),
                    )),
                )),
            ),
        };
        let mut binds = vec![caller, alias, dict, ret];
        simplify(&mut binds);
        assert!(
            !mentions(&binds[0].body, "T.alias") && !mentions(&binds[0].body, "T.ret"),
            "T.caller should inline late-exposed alias T.alias -> T.ret, got: {:?}",
            binds[0].body
        );
    }

    #[test]
    fn inline_pragma_unpacking_applied_field_inlines_at_known_con() {
        let app2 = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        // Wide constructor exceeds `inline_pragma_size` (120) at shallow depth while staying under 3x.
        let mut fields: Vec<Core> = (0..130).map(|i| Core::Lit(Lit::Int(i))).collect();
        fields.push(app2(v("fn"), v("x")));
        let padded = Core::Con("T.Big".into(), fields);
        let prim_bounded = TopBind {
            name: "T.primBounded".into(),
            body: Core::Lam(
                "bp".into(),
                Box::new(Core::Lam(
                    "x".into(),
                    Box::new(Core::Lam(
                        "k".into(),
                        Box::new(Core::Case(
                            Box::new(v("bp")),
                            "cb".into(),
                            vec![Alt::Con(
                                "T.BP".into(),
                                vec!["sz".into(), "fn".into()],
                                app2(v("k"), padded),
                            )],
                        )),
                    )),
                )),
            ),
        };
        let marker = TopBind {
            name: "T.$rule%inl0%T.primBounded%I2%A".into(),
            body: Core::Lit(Lit::Char('i')),
        };
        let caller = TopBind {
            name: "T.useBP".into(),
            body: Core::Lam(
                "x".into(),
                Box::new(Core::Lam(
                    "k".into(),
                    Box::new(app2(
                        app2(
                            app2(
                                v("T.primBounded"),
                                Core::Con("T.BP".into(), vec![Core::Lit(Lit::Int(3)), v("T.step")]),
                            ),
                            v("x"),
                        ),
                        v("k"),
                    )),
                )),
            ),
        };
        let mut binds = vec![prim_bounded, marker, caller];
        simplify(&mut binds);
        let use_bp = binds.iter().find(|b| b.name == "T.useBP").unwrap();
        assert!(
            !mentions(&use_bp.body, "T.primBounded"),
            "T.primBounded should inline at known T.BP call site, got: {:?}",
            use_bp.body
        );
    }

    #[test]
    fn cancels_ord_of_chr_and_redundant_word8_narrow_respecting_shadowing() {
        let w8_chain = |a: &str, w: &str| {
            Core::Case(
                Box::new(Core::Prim("ord#".into(), vec![v("cf")])),
                a.into(),
                vec![Alt::Default(Core::Case(
                    Box::new(Core::Prim("wordToWord8#".into(), vec![v(a)])),
                    w.into(),
                    vec![Alt::Default(Core::Con("W8#".into(), vec![v(w)]))],
                ))],
            )
        };
        let body = Core::Lam(
            "p".into(),
            Box::new(Core::Lam(
                "i".into(),
                Box::new(Core::Case(
                    Box::new(Core::Prim("indexWord8OffAddr#".into(), vec![v("p"), v("i")])),
                    "u".into(),
                    vec![Alt::Default(Core::Case(
                        Box::new(Core::Prim("chr#".into(), vec![v("u")])),
                        "cf".into(),
                        vec![
                            Alt::Lit(Lit::Char('\n'), w8_chain("a1", "w1")),
                            Alt::Default(w8_chain("a2", "w2")),
                        ],
                    ))],
                )),
            )),
        );
        // Inner case shadows `u` with a different value `q`, so `ord# cf` must NOT resolve to inner `u`.
        let shadowed = Core::Lam(
            "p".into(),
            Box::new(Core::Lam(
                "i".into(),
                Box::new(Core::Lam(
                    "q".into(),
                    Box::new(Core::Case(
                        Box::new(Core::Prim("indexWord8OffAddr#".into(), vec![v("p"), v("i")])),
                        "u".into(),
                        vec![Alt::Default(Core::Case(
                            Box::new(Core::Prim("chr#".into(), vec![v("u")])),
                            "cf".into(),
                            vec![Alt::Default(Core::Case(
                                Box::new(Core::App(Box::new(v("T.ext")), Box::new(v("q")))),
                                "u".into(),
                                vec![Alt::Default(Core::Prim(
                                    "+#".into(),
                                    vec![Core::Prim("ord#".into(), vec![v("cf")]), v("u")],
                                ))],
                            ))],
                        ))],
                    )),
                )),
            )),
        );
        let mut binds = vec![TopBind { name: "T.byte".into(), body }];
        simplify(&mut binds);
        // Test `Simp::expr` directly (bypassing `uniquify`) so inner `u` truly shadows outer `u`.
        let rules = Rules { by_head: HashMap::default(), protected: HashSet::default(), inlines: HashMap::default() };
        let (once, dead, scrutinised) = (HashSet::default(), HashSet::default(), HashSet::default());
        let eager = EagerGlobalEnv {
            known: HashMap::default(),
            aliases: HashMap::default(),
            literals: HashMap::default(),
            arities: HashMap::default(),
            templates: HashMap::default(),
            bottom_fns: HashMap::default(),
        };
        let env = GlobalEnv::Eager(&eager);
        let mut fresh = 0;
        let no_strict_cons = HashMap::default();
        let no_local_whnf = HashMap::default();
        let mut s = Simp {
            once: &once, dead: &dead, scrutinised: &scrutinised, pending: HashMap::default(), env: &env, local_known: HashMap::default(), known_enum_tags: HashMap::default(), local_templates: HashMap::default(),
            this: "T.shadow", rules: &rules, strict_cons: &no_strict_cons, phase: 0, rule_budget: RULE_BUDGET, atoms: HashMap::default(), evaluated: HashSet::default(), caller_whnf: HashSet::default(), local_whnf: &no_local_whnf, local_arities: HashMap::default(),
            fresh: &mut fresh, budget: 0, changed: false, eval_pos: false, in_app_head: false, lam_params: Vec::new(), chr_src: HashMap::default(), word8_vars: HashSet::default(), tune: O1,
        };
        let mut shadowed_expr = shadowed;
        s.expr(&mut shadowed_expr);
        fn mentions_prim(e: &Core, name: &str) -> bool {
            match e {
                Core::Prim(p, args) => p == name || args.iter().any(|a| mentions_prim(a, name)),
                Core::App(f, a) => mentions_prim(f, name) || mentions_prim(a, name),
                Core::Lam(_, b) => mentions_prim(b, name),
                Core::Let(bs, b) => bs.iter().any(|(_, r)| mentions_prim(r, name)) || mentions_prim(b, name),
                Core::Case(s, _, alts) => {
                    mentions_prim(s, name)
                        || alts.iter().any(|a| match a {
                            Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => mentions_prim(b, name),
                        })
                }
                Core::Con(_, args) => args.iter().any(|a| mentions_prim(a, name)),
                Core::Var(_) | Core::Lit(_) | Core::Fail(_) => false,
            }
        }
        assert!(!mentions_prim(&binds[0].body, "ord#"), "ord# (chr# u) should cancel: {:?}", binds[0].body);
        assert!(!mentions_prim(&binds[0].body, "wordToWord8#"), "redundant wordToWord8# should cancel: {:?}", binds[0].body);
        assert!(mentions_prim(&shadowed_expr, "ord#"), "shadowed u must keep ord# cf: {:?}", shadowed_expr);

        // Out-of-u32-range values must NOT drop `ord# (chr# x)` (chr# truncates to u32).
        let neg_bind = TopBind {
            name: "T.neg".into(),
            body: Core::Prim("ord#".into(), vec![Core::Prim("chr#".into(), vec![Core::Lit(Lit::Int(-1))])]),
        };
        let big_bind = TopBind {
            name: "T.big".into(),
            body: Core::Prim("ord#".into(), vec![Core::Prim("chr#".into(), vec![Core::Lit(Lit::Int(0x1_0000_0041))])]),
        };
        let arb_bind = TopBind {
            name: "T.arb".into(),
            body: Core::Lam(
                "x".into(),
                Box::new(Core::Case(
                    Box::new(Core::Prim("chr#".into(), vec![v("x")])),
                    "cf".into(),
                    vec![Alt::Default(Core::Prim("ord#".into(), vec![v("cf")]))],
                )),
            ),
        };
        let mut range_binds = vec![neg_bind, big_bind, arb_bind];
        simplify(&mut range_binds);
        assert!(mentions_prim(&range_binds[0].body, "ord#"), "ord# (chr# -1#) must not cancel: {:?}", range_binds[0].body);
        assert!(mentions_prim(&range_binds[1].body, "ord#"), "ord# (chr# 0x1_0000_0041#) must not cancel: {:?}", range_binds[1].body);
        assert!(mentions_prim(&range_binds[2].body, "ord#"), "ord# (chr# arbitrary Int#) must not cancel: {:?}", range_binds[2].body);

        // Shadowing across `sink_case_into_scrut` (case-of-case where inner case binder rebinds `u`).
        let mut sink_expr = Core::Lam(
            "p".into(),
            Box::new(Core::Lam(
                "i".into(),
                Box::new(Core::Lam(
                    "q".into(),
                    Box::new(Core::Case(
                        Box::new(Core::Prim("indexWord8OffAddr#".into(), vec![v("p"), v("i")])),
                        "u".into(),
                        vec![Alt::Default(Core::Case(
                            Box::new(Core::Prim("chr#".into(), vec![v("u")])),
                            "cf".into(),
                            vec![Alt::Default(Core::Case(
                                Box::new(Core::Case(
                                    Box::new(Core::App(Box::new(v("T.ext")), Box::new(v("q")))),
                                    "u".into(),
                                    vec![Alt::Default(v("q"))],
                                )),
                                "r".into(),
                                vec![Alt::Default(Core::Prim(
                                    "+#".into(),
                                    vec![Core::Prim("ord#".into(), vec![v("cf")]), v("u")],
                                ))],
                            ))],
                        ))],
                    )),
                )),
            )),
        );
        s.expr(&mut sink_expr);
        assert!(mentions_prim(&sink_expr, "ord#"), "sink_case_into_scrut must shadow outer u: {:?}", sink_expr);
    }

    #[test]
    fn is_cheap_value_rejects_unsafe_memory_mutable_and_trapping_prims() {
        let globals = HashMap::default();
        let mut local = HashMap::default();
        for (prim, args) in [
            ("indexArray#", vec![v("arr"), Core::Lit(Lit::Int(0))]),
            ("indexWord8OffAddr#", vec![v("p"), Core::Lit(Lit::Int(0))]),
            ("sizeofMutableByteArray#", vec![v("mba")]),
            ("remAddr#", vec![v("p"), v("n")]),
            ("reallyUnsafePtrEquality#", vec![v("a"), v("b")]),
        ] {
            let e = Core::Prim(prim.into(), args);
            let mut fuel = CHEAP_ARITY_FUEL;
            assert!(
                !is_cheap_value(&e, &globals, &mut local, &mut fuel),
                "is_cheap_value must reject unsafe/non-total prim {prim}"
            );
        }
        let nested_pure = Core::Prim(
            "*#".into(),
            vec![Core::Prim("+#".into(), vec![v("pos"), Core::Lit(Lit::Int(1))]), Core::Lit(Lit::Int(2))],
        );
        let mut fuel = CHEAP_ARITY_FUEL;
        assert!(is_cheap_value(&nested_pure, &globals, &mut local, &mut fuel));
    }

    #[test]
    fn into_one_shot_blocks_unsafe_bypasses_closed_globals_and_local_zero_arity_actions() {
        let one_shot = |x: &str, body: Core| {
            Core::App(Box::new(v(ONE_SHOT)), Box::new(Core::Lam(x.into(), Box::new(body))))
        };
        let app2 = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        // 1. `($) unsafePerformIO k` inside lambda
        let dollar_unsafe = TopBind {
            name: "T.dollarUnsafe".into(),
            body: Core::Lam(
                "k".into(),
                Box::new(Core::Let(
                    vec![("act".into(), app2(app2(v("GHC.Internal.Base.$"), v("GHC.Internal.IO.Unsafe.unsafePerformIO")), v("k")))],
                    Box::new(one_shot("rw", app2(v("act"), v("rw")))),
                )),
            ),
        };
        // 2. `m (unsafePerformIO k)` (unsafePerformIO in argument!)
        let arg_unsafe = TopBind {
            name: "T.argUnsafe".into(),
            body: Core::Lam(
                "m".into(),
                Box::new(Core::Lam(
                    "k".into(),
                    Box::new(Core::Let(
                        vec![("act".into(), app2(v("m"), app2(v("GHC.Internal.IO.Unsafe.unsafePerformIO"), v("k"))))],
                        Box::new(one_shot("rw", app2(v("act"), v("rw")))),
                    )),
                )),
            ),
        };
        // 3. Closed global `T.mk 1#` inside `\unused -> ...`
        let closed_global = TopBind {
            name: "T.closedGlobal".into(),
            body: Core::Lam(
                "unused".into(),
                Box::new(Core::Let(
                    vec![("act".into(), app2(v("T.mk"), Core::Lit(Lit::Int(1))))],
                    Box::new(one_shot("rw", app2(v("act"), v("rw")))),
                )),
            ),
        };
        // 4. 0-arity local shared action inside `\m s -> let shared = let act = m s in oneShot (\rw -> act rw) in ...`
        let local_shared = TopBind {
            name: "T.localShared".into(),
            body: Core::Lam(
                "m".into(),
                Box::new(Core::Lam(
                    "s".into(),
                    Box::new(Core::Let(
                        vec![(
                            "shared".into(),
                            Core::Let(
                                vec![("act".into(), app2(v("m"), v("s")))],
                                Box::new(one_shot("rw", app2(v("act"), v("rw")))),
                            ),
                        )],
                        Box::new(app2(app2(v("T.runTwice"), v("shared")), v("shared"))),
                    )),
                )),
            ),
        };
        let mut binds = vec![dollar_unsafe, arg_unsafe, closed_global, local_shared];
        simplify(&mut binds);
        assert_eq!(value_arity(&binds[0].body), 1, "($) unsafePerformIO must not float: {:?}", binds[0].body);
        assert_eq!(value_arity(&binds[1].body), 2, "m (unsafePerformIO k) must not float: {:?}", binds[1].body);
        assert_eq!(value_arity(&binds[2].body), 1, "closed T.mk 1# must not float: {:?}", binds[2].body);
        let Core::Lam(_, ref b1) = binds[3].body else { panic!("expected Lam") };
        let Core::Lam(_, ref b2) = **b1 else { panic!("expected Lam") };
        let Core::Let(ref lbs, _) = **b2 else { panic!("expected Let for shared: {:?}", b2) };
        assert_eq!(value_arity(&lbs[0].1), 0, "0-arity local shared IO action must not float: {:?}", lbs[0].1);
    }

    #[test]
    fn unpacks_applied_field_skips_dictionaries_and_known_con_or_keeps_fun_arg() {
        let app2 = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        // Overloaded INLINE function (size 121..360) taking D:Monad dictionary `d` + callback `k`.
        let mut fields: Vec<Core> = (0..130).map(|i| Core::Lit(Lit::Int(i))).collect();
        fields.push(app2(v("bind"), v("k")));
        let padded_dict = Core::Con("T.Big".into(), fields);
        let overloaded = TopBind {
            name: "T.overloaded".into(),
            body: Core::Lam(
                "d".into(),
                Box::new(Core::Lam(
                    "k".into(),
                    Box::new(Core::Case(
                        Box::new(v("d")),
                        "cb".into(),
                        vec![Alt::Con("D:Monad".into(), vec!["bind".into()], app2(v("k"), padded_dict))],
                    )),
                )),
            ),
        };
        let m1 = TopBind { name: "T.$rule%inl0%T.overloaded%I2%A".into(), body: Core::Lit(Lit::Char('i')) };
        let dict_global = TopBind {
            name: "T.$fMonadIO".into(),
            body: Core::Con("D:Monad".into(), vec![v("T.bindIO")]),
        };
        // Polymorphic caller with lambda `k` MUST inline via FunArg; monomorphic caller with unknown `k` MUST NOT bloat.
        let poly_lam_caller = TopBind {
            name: "T.polyLam".into(),
            body: Core::Lam(
                "d".into(),
                Box::new(app2(app2(v("T.overloaded"), v("d")), Core::Lam("y".into(), Box::new(v("y"))))),
            ),
        };
        let mono_unknown_caller = TopBind {
            name: "T.monoUnknown".into(),
            body: Core::Lam("k".into(), Box::new(app2(app2(v("T.overloaded"), v("T.$fMonadIO")), v("k")))),
        };
        // Non-dict record `T.BP` + callback `k`: BOTH known-BP AND unknown-BP-with-lambda-k inline via KnownConOr.
        let mut bp_fields: Vec<Core> = (0..130).map(|i| Core::Lit(Lit::Int(i))).collect();
        bp_fields.push(app2(v("fn"), v("x")));
        let bp_fn = TopBind {
            name: "T.primB".into(),
            body: Core::Lam(
                "bp".into(),
                Box::new(Core::Lam(
                    "x".into(),
                    Box::new(Core::Lam(
                        "k".into(),
                        Box::new(Core::Case(
                            Box::new(v("bp")),
                            "cb".into(),
                            vec![Alt::Con("T.BP".into(), vec!["sz".into(), "fn".into()], app2(v("k"), Core::Con("T.Big".into(), bp_fields)))],
                        )),
                    )),
                )),
            ),
        };
        let m2 = TopBind { name: "T.$rule%inl0%T.primB%I3%A".into(), body: Core::Lit(Lit::Char('i')) };
        let bp_lam_caller = TopBind {
            name: "T.bpLam".into(),
            body: Core::Lam(
                "bp".into(),
                Box::new(Core::Lam(
                    "x".into(),
                    Box::new(app2(app2(app2(v("T.primB"), v("bp")), v("x")), Core::Lam("z".into(), Box::new(v("z"))))),
                )),
            ),
        };
        let mut binds = vec![overloaded, m1, dict_global, poly_lam_caller, mono_unknown_caller, bp_fn, m2, bp_lam_caller];
        simplify(&mut binds);
        let poly = binds.iter().find(|b| b.name == "T.polyLam").unwrap();
        let mono = binds.iter().find(|b| b.name == "T.monoUnknown").unwrap();
        let bp_lam = binds.iter().find(|b| b.name == "T.bpLam").unwrap();
        assert!(!mentions(&poly.body, "T.overloaded"), "polymorphic lambda caller should still inline via FunArg");
        assert!(mentions(&mono.body, "T.overloaded"), "monomorphic dict caller with unknown k should not bloat");
        assert!(!mentions(&bp_lam.body, "T.primB"), "unknown BP with lambda k should still inline via KnownConOr");
    }

    #[test]
    fn callers_of_new_small_aliases_handles_alias_chains_and_co_eta_callers() {
        let app2 = |f: Core, a: Core| Core::App(Box::new(f), Box::new(a));
        let rules = Rules { by_head: HashMap::default(), protected: HashSet::default(), inlines: HashMap::default() };
        // 1. Pre-existing alias chain `T.a -> T.b`, where `T.b` newly became `T.c` (small template).
        let binds = vec![
            TopBind { name: "T.caller".into(), body: Core::Lam("x".into(), Box::new(app2(v("T.a"), v("x")))) },
            TopBind { name: "T.a".into(), body: v("T.b") },
            TopBind { name: "T.b".into(), body: v("T.c") },
            TopBind { name: "T.c".into(), body: Core::Lam("y".into(), Box::new(v("y"))) },
        ];
        let mut pre = HashMap::default();
        pre.insert("T.a".into(), "T.b".into());
        let callers = callers_of_new_small_aliases(&binds, &rules, &pre, None);
        assert!(callers.contains("T.caller"), "pre-existing alias chain T.a -> T.b -> T.c should find T.caller: {:?}", callers);

        // 2. Both `T.f` and `T.g` eta-expanded (`eta_changed = {T.f, T.g}`) and `T.f` calls `T.g`.
        let binds2 = vec![
            TopBind { name: "T.f".into(), body: Core::Lam("x".into(), Box::new(app2(v("T.g"), v("x")))) },
            TopBind { name: "T.g".into(), body: Core::Lam("y".into(), Box::new(v("y"))) },
        ];
        let mut changed = HashSet::default();
        changed.insert("T.f".into());
        changed.insert("T.g".into());
        let callers2 = callers_of_new_small_aliases(&binds2, &rules, &HashMap::default(), Some(&changed));
        assert!(callers2.contains("T.f"), "eta-expanded caller T.f calling eta-expanded T.g must be included: {:?}", callers2);
        assert!(!callers2.contains("T.g"), "T.g does not call any other target: {:?}", callers2);
    }

    #[test]
    fn is_forced_total_handles_deep_nested_lets_linearly() {
        // 45 nested single-binding lets: O(2^depth) would take trillions of steps;
        // linear derived-target tracking finishes in microseconds.
        let mut expr = v("y44");
        for i in (0..45).rev() {
            let rhs = if i == 0 {
                Core::Prim("+#".into(), vec![v("target"), Core::Lit(Lit::Int(1))])
            } else {
                Core::Prim("+#".into(), vec![v(&format!("y{}", i - 1)), Core::Lit(Lit::Int(1))])
            };
            expr = Core::Let(vec![(format!("y{i}"), rhs)], Box::new(expr));
        }
        assert!(is_forced_total(&expr, "target"));
        assert!(!is_forced_total(&expr, "other"));
    }
}






