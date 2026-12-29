//! The hsc runtime: what a compiled program runs on. The native back end's machine (heap, garbage
//! collector, scheduler, primitive operations) is in `machine`, and the pieces the interpreter
//! shares with it (C calls, signals, the I/O scheduler, numeric primitives, literal decoding) sit
//! beside it.
//!
//! The compiler (`hsc`) depends on this crate, never the other way round: what the code generator
//! and the runtime must agree on is in `abi`, and the interpreter reaches the runtime's C-callback
//! entries through hooks it sets (`ccall::set_interp_calls`).

pub mod abi;
pub mod bigint;
pub mod ccall;
pub mod filelock;
pub mod fx;
pub mod literals;
pub mod machine;
pub mod md5;
pub mod primops;
pub mod sched;
pub mod signals;
