//! The interface between generated code and the runtime: the stack frame kinds, the offsets of
//! the machine record's fields, and the constructors the runtime builds. The code generator
//! (`hsc::native::codegen`) emits code against these; the runtime reads what it emitted.

/// Frame kinds, as the collector reads them from the info of a return address.
pub mod frame {
    /// A body's frame. Its size word is `words | raw << 32`: the lowest `raw` of its `words` hold
    /// raw (unboxed) numbers, the rest pointers. The same encoding gives the words at the top of
    /// the stack that the runtime is told about (`mach::TOP`).
    ///
    /// A return pushed while the body already has words pushed (a nested case) gives size 0, or
    /// raw words only (`preserve_rcx`): only the body's own frame names its pointer words. The
    /// runtime's clean-stack barrier (`machine::CLEAN_DEPTH`) relies on this to tell a body's
    /// frame, which nothing writes while it is suspended, from a nested case's.
    pub const BODY: u64 = 1;

    /// The words of a body frame (or of the top of the stack), from its size word.
    pub fn words(size: u64) -> u64 {
        size & 0xffff_ffff
    }

    /// The raw (non-pointer) words at its low end.
    pub fn raw(size: u64) -> u64 {
        size >> 32
    }
    /// An update frame: the thunk being evaluated (one pointer).
    pub const UPDATE: u64 = 2;
    /// A catch frame: the handler (one pointer, the other word is unused).
    pub const CATCH: u64 = 3;
    /// An apply frame: a count word, then that many pointers.
    pub const APPLY: u64 = 4;
    /// The bottom of a stack segment: returns to the runtime.
    pub const STOP: u64 = 5;
    /// A mask frame: the masking state to put back (one word, not a pointer).
    pub const MASK: u64 = 6;
    /// A body's frame with a liveness mask: as `BODY`, but only the words whose bit is set in the
    /// mask word (at -24 from the return address) hold pointers; the others may be garbage (slots
    /// not written yet), so they need not be cleared before the call.
    pub const BODY_MAP: u64 = 7;
    /// A large body's frame (up to 256 pointer words) with a multi-word liveness mask: as
    /// `BODY_MAP`, with `nwords = ceil((words - raw) / 64)` mask words at `-(24 + 8*w)` from the
    /// return address, where bit `b` of mask word `w` corresponds to stack word `raw + 64*w + b`.
    pub const BODY_MAP256: u64 = 8;
}

/// Machine record offsets (`machine::Machine` is `#[repr(C)]` with these fields).
pub mod mach {
    pub const HP: i64 = 0;
    pub const HPLIM: i64 = 8;
    pub const SP: i64 = 16;
    pub const TOP: i64 = 24;
    pub const GLOBALS: i64 = 32;
    pub const R1: i64 = 40;
    pub const NARGS: i64 = 48;
    pub const CODE: i64 = 56;
    pub const ARGS: i64 = 64;
    pub const TID: i64 = 192;
    pub const NURSERY_LO: i64 = 200;
    pub const NURSERY_LEN: i64 = 208;
    pub const REM_PTR: i64 = 216;
    pub const REM_END: i64 = 224;
    /// Where the generated code that last called the runtime (a `*_rt` stub) resumes.
    pub const RESUME: i64 = 248;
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
