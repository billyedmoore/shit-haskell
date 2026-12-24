//! Native code for output programs: lowering to STG, code generation to x86-64 assembly, and the
//! assembly that starts a program and carries its payload.
//!
//! An output program is an object file generated here, linked with the hsc runtime (the static
//! library of this crate). The object's `main` hands the embedded program payload (the serialised
//! Core) to `hsc_native_main`.

pub mod codegen;
pub mod glue_elf;
pub mod lift;
pub mod objcache;
pub mod srt;
pub mod stg;
pub mod strict_ops;

use crate::fx::FxHashMap;

use crate::core::{Alt, Core, TopBind};

/// The library bindings the runtime itself uses, by name: they are kept in every program that has
/// them, and the program's table lists where they are.
pub const RTS_GLOBALS: &[&str] = &[
    "GHC.Internal.Control.Exception.Base.nonTerminationException",
    "GHC.Internal.Control.Exception.Base.patError",
    "GHC.Internal.Control.Exception.Base.nonExhaustiveGuardsError",
    "GHC.Internal.Control.Exception.Base.recSelError",
    "GHC.Internal.Control.Exception.Base.recConError",
    "GHC.Internal.Control.Exception.Base.noMethodBindingError",
    "GHC.Internal.Exception.errorCallException",
    "GHC.Internal.Exception.Type.underflowException",
    "GHC.Internal.Exception.Type.overflowException",
    "GHC.Internal.Exception.Type.divZeroException",
    "GHC.Internal.IO.Exception.blockedIndefinitelyOnMVar",
    "GHC.Internal.IO.Exception.blockedIndefinitelyOnSTM",
    "GHC.Internal.TopHandler.flushStdHandles",
    "GHC.Internal.Conc.Signal.hscRunPendingSignals",
];

/// The globals the runtime finds by name: `RTS_GLOBALS` and the foreign exports (which C calls).
pub fn runtime_globals(index: &FxHashMap<String, u32>) -> Vec<(&str, u32)> {
    let mut out: Vec<(&str, u32)> = RTS_GLOBALS.iter().filter_map(|n| index.get(*n).map(|i| (*n, *i))).collect();
    let mut exports: Vec<(&str, u32)> =
        index.iter().filter(|(n, _)| crate::core::foreign_export(n).is_some()).map(|(n, i)| (n.as_str(), *i)).collect();
    exports.sort_unstable();
    out.extend(exports);
    out
}

/// Maps a compiler-generated `Core::Fail` message to the corresponding
/// `GHC.Internal.Control.Exception.Base.*` error function and its UTF-8 `Addr#` argument.
pub(crate) fn fail_exception_call(msg: &str) -> Option<(&'static str, String)> {
    if let Some(rest) = msg.strip_prefix("Non-exhaustive guards in ") {
        return Some((
            "GHC.Internal.Control.Exception.Base.nonExhaustiveGuardsError",
            format!("|{rest}"),
        ));
    }
    if let Some(rest) = msg.strip_prefix("Non-exhaustive patterns in ") {
        return Some((
            "GHC.Internal.Control.Exception.Base.patError",
            format!("|{rest}"),
        ));
    }
    if msg == "Irrefutable pattern failed" {
        return Some((
            "GHC.Internal.Control.Exception.Base.patError",
            "|irrefutable pattern".to_string(),
        ));
    }
    if let Some(rest) = msg.strip_prefix("No match in record selector ") {
        return Some((
            "GHC.Internal.Control.Exception.Base.recSelError",
            rest.to_string(),
        ));
    }
    if let Some(rest) = msg.strip_prefix("Missing field in record construction ") {
        return Some((
            "GHC.Internal.Control.Exception.Base.recConError",
            format!("|{rest}"),
        ));
    }
    if let Some(rest) = msg.strip_prefix("No instance nor default method for class operation ") {
        return Some((
            "GHC.Internal.Control.Exception.Base.noMethodBindingError",
            format!("|{rest}"),
        ));
    }
    None
}

/// The constructors the runtime builds: each has an id in every program.
pub const RTS_CONS: &[&str] = &[
    "Builtin.()",
    "Builtin.(,)",
    "Builtin.(,,)",
    "Builtin.:",
    "Builtin.[]",
    "GHC.Internal.Exception.ErrorCall",
    "GHC.Internal.Maybe.Just",
    "GHC.Internal.Maybe.Nothing",
    "GHC.Internal.Real.:%",
    "GHC.Num.Integer.IN",
    "GHC.Num.Integer.IP",
    "GHC.Num.Integer.IS",
    "GHC.Types.False",
    "GHC.Types.True",
];

/// The global names an expression mentions.
pub(crate) fn mentions<'a>(e: &'a Core, out: &mut Vec<&'a str>) {
    match e {
        Core::Var(v) => out.push(v),
        Core::Lit(_) | Core::Fail(_) => {}
        Core::App(f, a) => {
            mentions(f, out);
            mentions(a, out);
        }
        Core::Lam(_, b) => mentions(b, out),
        Core::Let(binds, body) => {
            for (_, b) in binds {
                mentions(b, out);
            }
            mentions(body, out);
        }
        Core::Case(s, _, alts) => {
            mentions(s, out);
            for a in alts {
                match a {
                    Alt::Con(_, _, b) | Alt::Lit(_, b) | Alt::Default(b) => mentions(b, out),
                }
            }
        }
        Core::Con(_, args) | Core::Prim(_, args) => args.iter().for_each(|a| mentions(a, out)),
    }
}

/// The bindings a program needs: those reachable from its roots. The order is kept.
pub fn reachable(binds: Vec<TopBind>, roots: &[&str]) -> Vec<TopBind> {
    let keep = reachable_mask(&binds, roots);
    binds.into_iter().enumerate().filter(|(i, _)| keep[*i]).map(|(_, b)| b).collect()
}

/// The bindings reachable from `roots`, copied (the rest of the program is left alone).
pub fn reachable_cloned(binds: &[TopBind], roots: &[&str]) -> Vec<TopBind> {
    let keep = reachable_mask(binds, roots);
    binds.iter().enumerate().filter(|(i, _)| keep[*i]).map(|(_, b)| b.clone()).collect()
}

pub(crate) fn reachable_mask(binds: &[TopBind], roots: &[&str]) -> Vec<bool> {
    let n = binds.len();
    let mut index: FxHashMap<&str, usize> = FxHashMap::with_capacity_and_hasher(n, Default::default());
    for (i, b) in binds.iter().enumerate() {
        index.insert(b.name.as_str(), i);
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
    if n >= 512 && crate::pool::max_threads() > 1 {
        let adj: Vec<Vec<usize>> = crate::pool::par_map_chunks(binds, 64, 256, |_, chunk| {
            let mut out = Vec::with_capacity(chunk.len());
            let mut names = Vec::new();
            for b in chunk {
                names.clear();
                mentions(&b.body, &mut names);
                let mut edges = Vec::new();
                for &name in &names {
                    if let Some(&j) = index.get(name) {
                        edges.push(j);
                    }
                }
                out.push(edges);
            }
            out
        })
        .into_iter()
        .flatten()
        .collect();
        while let Some(i) = work.pop() {
            for &j in &adj[i] {
                if !keep[j] {
                    keep[j] = true;
                    work.push(j);
                }
            }
        }
        return keep;
    }
    let mut names = Vec::new();
    while let Some(i) = work.pop() {
        names.clear();
        mentions(&binds[i].body, &mut names);
        for &n in &names {
            // A local of the same name as a global does not occur: locals carry a `%N` suffix.
            if let Some(&j) = index.get(n) {
                if !keep[j] {
                    keep[j] = true;
                    work.push(j);
                }
            }
        }
    }
    keep
}

/// The assembly of a program's `main`, which passes the program's table to the runtime.
pub fn program_main() -> String {
    let mut s = String::new();
    s.push_str("    .text\n    .globl main\nmain:\n");
    s.push_str("    sub $8, %rsp\n");
    s.push_str("    lea hsc_table(%rip), %rdi\n");
    s.push_str("    call hsc_native_main\n");
    s.push_str("    add $8, %rsp\n    ret\n");
    s
}

