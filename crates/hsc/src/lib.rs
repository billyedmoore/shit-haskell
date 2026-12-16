//! The hsc library: the front end, the Core-to-code translation and the runtime. The `hsc`
//! binary is the driver; an output program links this library (as a static library) with the
//! object code generated for it.

pub mod cache;
pub mod ccall;
pub mod cli;
pub mod core;
pub mod diagnostic;
pub mod driver;
pub mod filelock;
pub mod fx;
pub mod hsc2hs;
pub mod interp;
pub mod machine;
pub mod native;
pub mod pkg;
pub mod pool;
pub mod rename;
pub mod sched;
pub mod signals;
pub mod syntax;
pub mod tc;
pub mod th;
pub mod version;
