//! The hsc library: the front end, the Core-to-code translation and the interpreter. The `hsc`
//! binary is the driver; an output program links this library (as a static library, which
//! includes the runtime, `hsc-rts`) with the object code generated for it.

pub mod cache;
pub mod cli;
pub mod core;
pub mod diagnostic;
pub mod driver;
pub mod hsc2hs;
pub mod interp;
pub mod native;
pub mod pkg;
pub mod pool;
pub mod rename;
pub mod syntax;
pub mod tc;
pub mod th;
pub mod version;

// The runtime, under the paths it had when it was part of this crate.
pub use hsc_rts::{ccall, filelock, fx, machine, sched, signals};
