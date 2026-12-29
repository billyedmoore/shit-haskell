# Native back end and runtime (milestone 5): design

Status: the output path links generated objects with the runtime library (`libhsc.a`); the program is
still run by the interpreter inside the runtime. This file is the design of the native machine that
replaces the interpreter for output programs.

The runtime is the `hsc-rts` crate (`crates/hsc-rts`): the `machine::…` modules named below are in
it, and `abi` holds what the code generator and the runtime must agree on (frame kinds, machine
record offsets, the constructors the runtime builds).

## Goals and the rule for each choice

- Output programs are machine code (x86-64, AT&T assembly text assembled by `gcc -c`, linked by gcc).
  Milestone 13 replaces gcc with our own encoder and linker.
- The machine follows the plan: STG-style, eval/apply, a Haskell stack separate from the C stack,
  tail calls as real jumps, a precise copying garbage collector, green threads, exceptions by
  stack unwinding.
- Core is untyped, so every runtime value is a uniformly boxed heap object (a pointer). Raw
  `Int#`/`Double#`/`Char#`/`Addr#` values are heap objects with a raw payload. This keeps the garbage
  collector precise without type information. Typed representations (unboxed values in registers and
  slots) are a later optimisation (milestone 8).

## Heap objects

All objects are 8-byte aligned. Word 0 is the header: `kind:8 | size:24 | aux:32` (size in words after
the header; aux is a kind-specific id).

| kind | words after header | layout |
|---|---|---|
| CON | n | aux = constructor id; n pointer fields |
| INT | 1 | raw i64 (also Char, with kind CHAR) |
| DOUBLE | 1 | raw f64 |
| INTEGER | k | sign + raw 64-bit limbs (bignum payload) |
| FUN | 1 + nfree | word 1 = code entry; aux = arity; pointer fields = free variables |
| PAP | 2 + n | word 1 = function object; aux = number of arguments held; pointer fields |
| THUNK | 1 + nfree | word 1 = code entry; pointer fields = free variables; min size 2 |
| IND | 1 | pointer to the value (a thunk after update) |
| BLACKHOLE | 1 | owner thread id (under evaluation) |
| REF (MutVar#) | 1 | pointer field |
| ARRAY | n | pointer fields (Array#, MutableArray#) |
| BYTES | k | raw bytes (ByteArray#, MutableByteArray#), length in aux |
| ADDR | 2 | pointer to a BYTES object, raw offset |
| MVAR | 2 | value pointer (or null when empty), queue pointer |
| TVAR | 2 | value pointer, version |
| WEAK / STABLE / THREAD | fixed | runtime-defined |

## Machine registers (generated code)

- `rbp`: Haskell stack pointer (the stack grows down; a chunk per thread, grown on demand).
- `r12`: heap allocation pointer; `r13`: heap limit.
- `rbx`: the machine record (`*mut Machine`: thread state, globals, stable pointer table).
- `r14`: R1, the value being returned or the closure being entered.
- `rsi`, `rdi`, `r8`–`r11`: raw (unboxed) numbers of the current body's raw slots, through
  straight-line arithmetic, cases of raw numbers and tail calls; stored to their slots before
  anything that calls out, allocates or jumps to code reached from elsewhere. Nothing is kept in
  them across a call or a return.
- The C stack is used only for calls into the runtime (Rust).

## Calling convention

- Arguments of a call are pushed on the Haskell stack by the caller, the first argument lowest (nearest the stack pointer).
  The callee pops them. A tail call reuses the caller's frame.
- Return: a value in R1 and a jump to the continuation at the top of the stack. A continuation
  frame is `[return code address][saved live pointers...]`. Each return address has an info word
  before it, `.quad frame_size; .quad pointer_bitmap`, read by the collector.
- Update frame: `[update code][thunk pointer]`. Catch frame: `[catch code][handler][mask state]`.
- Eval of a pointer: if it is a constructor or function (WHNF), continue; if it is a thunk, push an
  update frame and enter the thunk's code; if it is an IND, follow it; if it is a BLACKHOLE of the
  current thread, raise `<<loop>>`.
- Apply of an unknown function to n arguments: the generic `stg_ap_n` routine checks the function's
  arity: exact entry, PAP building for fewer arguments, or applying the result to the rest (over
  saturation pushes an apply frame).

## Garbage collection

Generational copying (Cheney) collector over a heap of 32 KB blocks carved from one reserved
address range (`machine::heap`): a block's flag byte, found from any address in it by a subtraction
and a shift, says whether it is nursery, survivor space, old generation or a large object. The
nursery and its two survivor spaces are one contiguous group (the inline write barrier on REF,
ARRAY, MVAR, TVAR and thunk updates is two compares against its bounds); the old generation is a
list of blocks that minor collections promote into, and a major collection, due when it has grown
to 3 times the data live after the last one (`HSC_GC_FACTOR`), copies the live data into fresh
blocks and frees the old ones. Objects over 1024 words have block groups of their own and are
never copied, only marked. Roots: the Haskell stacks, the machine record (globals, stable
pointers), and thread queues. Frames give their pointer slots through the info word. Objects give
their pointer fields through the header. On a deep stack, a minor collection does not walk the part of the running
thread's stack that an earlier one found clean (its frames point to old objects only): a
return-address barrier, `hsc_clean_ret`, marks where it starts and moves down when a return
reaches it (`machine::mod`).

Top-level constants (CAFs) are collected like GHC's: codegen emits static reference tables
(`native::srt`) listing, for each body, each return point and each runtime-call resume point, the
collectable globals (CAFs, and functions that can reach one) its code may still load. A major
collection does not take those globals' slots as roots: it keeps one when the code of a live
function or thunk, a frame's return address, or a thread's resume address (`Machine::resume`,
written by the `*_rt` stubs) lists it, and gives the others a fresh start-up object
(`machine::caf`). `HSC_KEEP_CAFS=1` keeps every slot a root; `HSC_CAF_TRACE=1` prints why each
global is kept; `HSC_CAF_POISON=1` makes a reset global stop the program if it is ever entered.
Two choices that matter: tables per body alone are too coarse (the frames of a long-running
`main` would keep everything it ever called, so return and resume points get their own), and the
tables are expanded inline as each function or thunk is scanned (copying in rounds took ~170
parallel rounds per major collection on ShellCheck). Constants floated out of functions (full
laziness, `core::simplify`) rely on this: one used only early is freed (`tests/run/
float_constant_freed.hs`, checked in CI's smoke job), while one used by code that stays callable
is kept for the run, as in GHC.

Large collections share roots and unscanned to-space ranges among GC workers. Workers allocate
into private old blocks or survivor chunks and park when idle. `HSC_GC_THREADS` caps the team
(default: available CPUs, up to eight). A setting of one uses the serial collector, as does a child
process that inherited a pool across a fork.
`HSC_GC_STATS` reports collection times and the number of workers used.

## Runtime services called from generated code (C ABI)

Allocation slow path, GC entry, blackhole/`<<loop>>` raising, primitive operations that do not
allocate in the generated code (called with the machine record), thread switching, `raise#`
unwinding, the FFI call stubs, and `hsc_native_main`. Primitive operations are implemented in Rust
over the raw object model (ported from the interpreter's `prims*.rs`, `ffi.rs`, `conc.rs`).

`foreign export ccall`: each export gets a C stub (`ccall::export_stubs`) that calls
`hsc_fexport_call`, which runs the export's binding on the runtime's own OS thread (native or
interpreted). Limit: a program with exports runs its safe C calls on that thread while holding
it, so a safe call that waits for another Haskell thread blocks; calls from other OS threads
are refused.

## Stages

1. Heap, objects, copying collector, machine record, with unit tests (crate `rts`, or the `interp::heap`
   module of the library).
2. STG lowering from Core (free variables, arities, let/letrec closures, case continuations).
3. Code generation to assembly for STG, with the generic apply and update routines in the emitted
   prelude. Hello world runs natively.
4. Port the primitive operations to the object model, family by family (the corpus decides order).
5. Exceptions (catch/raise/async), threads (green, scheduler on the machine record), MVar, STM
   (TVar with retry), IO through the FFI stubs, bignum (INTEGER objects), the stable pointer table.
6. Switch difftest to native output only (the interpreter stays for `--run` and, later, Template
   Haskell and GHCi); performance tracking against `ghc -O0`.
