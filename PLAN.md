# Plan: compile libraries for real

## Where it stands

A library build (`church build`, `hsc -c`) checks each module and saves a module-cache entry
(interface, Core, type-environment delta, `~/.cache/hsc/modules/<compiler>/`). The code work
happens at the executable's link.

Two optimisers run at the link:

- **Whole-program** (the default): every loaded binding is pruned to what `main` reaches and
  optimised together (`core::simplify::simplify_whole_program`).
- **Separate** (`HSC_SEPARATE=1`, `driver::optimise_separately`): each package module is optimised
  on its own, as GHC compiles a module (`core::simplify::simplify_module`): its bindings are
  rewritten, while the bindings of the modules it imports are read-only inlining templates, rules
  and facts. Those are the imports as they were optimised (GHC's unfoldings), except INLINE
  functions, which keep their Core as written with atom bindings substituted (GHC's stable
  unfoldings after its simple optimiser), so rules and fusion still see their calls. Modules that
  import each other through SOURCE imports form one unit. A unit's optimised bindings are saved in
  the module cache (`<key>.opt`), keyed by its modules' keys, the optimisation level, the
  `HSC_NO_*` switches and the names of the globals of the unit and of the optimised units below
  it. Then the program's own modules are optimised together, with the
  whole-program passes (which change a function by what all its callers do) applied to them only;
  package bindings count as called from elsewhere. Globals a pass makes are named after their
  unit's first module.

Lowering and code generation are still whole-program (`driver::write_native_with`), with
per-module chunks cached by content (`native::objcache`). `hsc --info` says
"Per-module native objects: NO", so church uses its whole-program path.

hasktags exe link on hsc-box (busy box, warm caches): 17.4 s whole-program (optimise 12.6 s),
7.0 s separate (optimise 2.2 s, of which loading saved units 0.35 s). The first link with separate
optimisation optimises every package unit (157 s for hasktags' closure); later links reuse them.

## What we learned

- The optimiser takes inlining templates from the bindings in front of it. Feeding the
  whole-program optimiser already-optimised library Core was 4x slower (it re-simplifies
  already-inlined bodies). Separate optimisation never rewrites another unit's bindings.
- Imports seen as written hide facts the whole-program optimiser finds: `mod` on `Int` was
  neither inlined nor known strict (`strictness_through_let` overflowed the stack). Hence the
  optimised unfoldings above.
- Module cache entries must reproduce the same Core (the same `%N` names): base's
  `GHC.Internal.Real`, `Arr`, `Foreign.C.Types`, `Data.Map.Internal`, `Data.Complex` and
  `TH.Lift` were never saved (a rule binding's type had an open type variable), so every link
  checked them again. Rule bindings' open types are now dropped from the saved environment.
- `cache load` in `HSC_TIME` counts nested loads more than once.

## Next

1. Make separate optimisation the default after the runtime benchmarks (CI `runtime` job) and the
   ShellCheck job show no bad regression; keep whole-program behind a switch.
2. Per-module native objects: lower and generate each package unit on its own. Every analysis
   that assumes it sees all callers (`infer_numeric_params`, `evaluate_strict_callback_args`,
   `used_workers`, unboxed-constructor inference, `check_arity`) must take a unit's globals as
   called from elsewhere; calls of other units use their published calling conventions (arity,
   workers' raw parameters, raw and pair returns, numeric kinds, static values). Save each unit's
   object and `.meta` with its optimised Core; the link lowers only the program's modules and
   builds the glue from the metas of the units it reaches.
3. `hsc --info` says YES; church's per-module path (`config.rs` `per_module_native`,
   `simple.rs`, `store.rs`) then builds the units at library build time.
- Measuring: church `build -v2` with `HSC_TIME=1` shows hsc's phases; touch `Main` to relink.
  Set `XDG_CACHE_HOME` to a private directory so other agents' builds don't evict the cache.
