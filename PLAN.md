# Plan: compile libraries for real

## Where it stands

A library build (`church build`, `hsc -c`) only checks each module and saves a module-cache entry
(interface, Core, type-environment delta, `~/.cache/hsc/modules/<compiler>/`). All code work waits
for the executable's link, which loads every entry, prunes to what `main` reaches, runs the
whole-program optimiser (`core::simplify::simplify_whole_program`), lowers and generates code
(per-module chunks, cached by content: `native::objcache`) and links with gcc. `hsc --info` says
"Per-module native objects: NO", so church uses its whole-program path.

The packages' C sources (39 for hasktags: base's, text's, unix's, process's cbits) used to be
recompiled with `gcc -O2` at every link; their objects are now cached ccache-style
(`driver::c_object_cache`, `~/.cache/hsc/c-objects/`: keyed by source, arguments and gcc, and
checked against the contents of every header gcc read).

Link profile, hasktags (39k bindings loaded, 7k reachable), local, warm module and object caches:

| phase | before | now |
|---|---|---|
| load + check (module cache, Main; Core decode ~1 s of it) | ~3 s | ~3 s |
| optimise (simplify_whole_program) | ~8 s | ~8 s |
| codegen (222 of 224 chunks cached) | ~1.5 s | ~1.5 s |
| link: package C sources | 2.4 s | 0.1 s |
| link: the rest (gcc, nm, ar; noisy) | ~3.3 s | ~1.4 s |

commonmark on hsc-box: optimise 31 s, cache load 13 s (inclusive, see below), codegen 6 s, link 2 s.
The optimiser is now most of a warm link.

## What we learned

- The optimiser uses each global's current body as its inlining template, and most of its time
  is inlining. Feeding it library Core that was optimised beforehand makes it slower, not faster:
  on hasktags, simplifying the package code first (package mode) and then running the
  whole-program optimiser took 32 s against 8.8 s, even with the full passes skipped for the
  package bindings (dictionary specialisation 13.5 s, phase 0 8.5 s, on already-inlined bodies).
  So a library must keep two things: its original Core as unfoldings (inlining templates, rule
  and specialisation sources), and its optimised code. GHC keeps them apart for the same reason.
- `cache load` in `HSC_TIME` counts nested loads more than once; total minus the other phases is
  the real figure. Decoding the cache entries is ~1 s of it on hasktags, so loading only the
  reachable Core would save little for now.

## Design

1. Library-time optimisation (package mode). When a library module is compiled, run the
   simplifier on its bindings with its dependencies' unfoldings (original Core) as templates and
   their summaries (arity, strict parameters from `call_by_value`, strict constructor fields,
   bottoming functions) as facts. Save the optimised Core and the module's own summaries in its
   cache entry beside the original Core. Globals a pass creates (specialised copies, floated
   dictionaries and constants) get names prefixed by the module that creates them, so separately
   built modules cannot collide.
2. Separate link. The whole-program optimiser runs over the program's own modules only, with
   library unfoldings as templates and library summaries as facts; library code is taken as
   optimised in step 1, except copies the link makes (dictionary specialisation at the program's
   dictionaries, which the program owns). The closed-world analyses (caller WHNF speculation,
   caller-strict result fields, global call-arity eta, single-use inlining) then see the
   program's code only: measure the runtime cost per opt level and keep full whole-program mode
   where it pays (`-O2`).
3. Per-module native objects. Lower and generate each library module's optimised code at library
   build time into an object in the store (the objcache chunk format already is per module);
   `hsc --info` says YES and church takes its per-module path (`config.rs` `per_module_native`,
   `simple.rs`, `store.rs`). The link then generates only the program's code and glue.

## Next

- Step 1 above, measured on hasktags and commonmark (link time) and the runtime suite. Start by
  storing the package-mode optimised Core beside the original in the module cache entry, then
  teach the simplifier to take templates from a separate unfolding map instead of the bodies.
- Measuring locally: re-run an exe link from church's `hsc-exe.rsp` with a fresh `-o` and
  `HSC_TIME=1 HSC_PROGRESS=1`; set `XDG_CACHE_HOME` to a private directory so other agents'
  builds don't evict the module cache.
