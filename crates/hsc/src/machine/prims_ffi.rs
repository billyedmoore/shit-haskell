//! Foreign calls: the C and RTS functions base imports (by their entity names). A C result is
//! answered as `(# state, value #)`, and the typechecker takes the value out for a pure call or boxes
//! it by its declared type; the arguments arrive boxed (`CInt` is `I32#`, `Ptr` wraps an `Addr#`).

use super::heap::{self, kind, Word};
use super::prims::{con_value, force_arg, int_value};
use super::prims_mem::{state_pair, unit};
use super::Machine;

extern "C" {
    fn fork() -> i32;
    fn isatty(fd: i32) -> i32;
    fn write(fd: i32, buf: *const u8, n: usize) -> isize;
    fn read(fd: i32, buf: *mut u8, n: usize) -> isize;
    fn close(fd: i32) -> i32;
    fn lseek(fd: i32, off: i64, whence: i32) -> i64;
    fn getpid() -> i32;
    fn getppid() -> i32;
    // As C declares it (newer compilers check the runtime's own symbols): the mode is variadic.
    fn open(path: *const std::ffi::c_char, flags: i32, ...) -> i32;
    fn readlink(path: *const u8, buf: *mut u8, n: usize) -> isize;
    fn ftruncate(fd: i32, len: i64) -> i32;
    fn dup(fd: i32) -> i32;
    fn dup2(fd: i32, to: i32) -> i32;
    fn __errno_location() -> *mut i32;
    fn poll(fds: *mut PollFd, n: u64, timeout: i32) -> i32;
    fn memchr(s: *const u8, c: i32, n: usize) -> *mut u8;
    fn memcmp(s1: *const u8, s2: *const u8, n: usize) -> i32;
    fn strlen(s: *const u8) -> usize;
}

/// Pre-resolved hot C memory operations handled directly without string dispatch or `PRIM_SLACK`.
#[derive(Clone, Copy)]
pub enum OwnOp {
    Memcpy,
    Memmove,
    Memset,
    Memcmp,
    Memchr,
    Strlen,
}

impl OwnOp {
    pub fn from_sym(sym: &str) -> Option<Self> {
        Some(match sym {
            "memcpy" => Self::Memcpy,
            "memmove" => Self::Memmove,
            "memset" => Self::Memset,
            "memcmp" => Self::Memcmp,
            "memchr" => Self::Memchr,
            "strlen" => Self::Strlen,
            _ => return None,
        })
    }
}

/// `struct pollfd` for the readiness test.
#[repr(C)]
struct PollFd {
    fd: i32,
    events: i16,
    revents: i16,
}

const POLLIN: i16 = 1;

fn errno() -> i64 {
    // SAFETY: __errno_location returns this thread's errno cell.
    unsafe { *__errno_location() as i64 }
}

/// Per-thread allocation counters for `getThreadAllocationCounter#` / `setThreadAllocationCounter#`.
fn thread_alloc_counters() -> &'static std::sync::Mutex<std::collections::HashMap<Word, i64>> {
    static COUNTERS: std::sync::OnceLock<std::sync::Mutex<std::collections::HashMap<Word, i64>>> =
        std::sync::OnceLock::new();
    COUNTERS.get_or_init(|| std::sync::Mutex::new(std::collections::HashMap::new()))
}

/// An integer argument: a plain `Int#`, or a box around one (`I32#` and the like).
pub(super) fn int_arg(m: &mut Machine, k: usize) -> Option<i64> {
    let v = force_arg(m, k)?;
    let v = unbox(m, v)?;
    Some(m.heap_get(v, 1) as i64)
}

/// The object inside one-field boxes (`I32#`, `Ptr`), forced.
fn unbox(m: &mut Machine, v: Word) -> Option<Word> {
    let mut v = v;
    loop {
        let h = m.heap_get(v, 0);
        if heap::kind_of(h) != kind::CON || heap::size_of(h) != 1 || heap::raw_captures_of(h) != 0 {
            return Some(v);
        }
        let inner = m.heap_get(v, 1);
        v = m.force(inner)?;
    }
}

/// The address behind a pointer argument: its byte array and offset (`Ptr` wraps an `Addr#`).
pub(super) fn addr_arg(m: &mut Machine, k: usize) -> Option<(Word, i64)> {
    let v = force_arg(m, k)?;
    let v = unbox(m, v)?;
    // A byte array passed itself (an unsafe call's `ByteArray#` or `MutableByteArray#`
    // argument) stands for its first byte, as GHC passes it.
    if m.heap_get(v, 0) as u8 == kind::BYTES {
        return Some((v, 0));
    }
    if m.heap_get(v, 0) as u8 != kind::ADDR {
        // A null pointer from a literal address.
        return Some((0, 0));
    }
    let bytes = m.heap_get(v, 1);
    let off = m.heap_get(v, 2) as i64;
    Some((bytes, off))
}

/// The raw address of a byte position (bytes object data plus offset).
pub(super) fn raw(bytes: Word, off: i64) -> *mut u8 {
    let bytes = heap::untag(bytes);
    if bytes == 0 {
        // An address without an array is a raw machine address (null for the null address).
        return off as *mut u8;
    }
    (bytes as i64 + 8 + off) as *mut u8
}

#[inline(always)]
fn force_fast(m: &mut Machine, k: usize) -> Option<Word> {
    let v = m.args[k];
    if v == 0 || heap::is_tagged(v) {
        return Some(v);
    }
    if matches!(heap::kind_of(m.heap_get_acquire(v, 0)), kind::THUNK | kind::IND) {
        force_arg(m, k)
    } else {
        Some(v)
    }
}

/// An `Addr#` object for a position: in the byte array of one of the arguments when it points into
/// it (so that it follows the array when the collector moves it), else a raw address.
fn addr_result(m: &mut Machine, p: *mut u8, candidates: std::ops::Range<usize>) -> Word {
    let mut base_off: (Word, i64) = (0, p as i64);
    for k in candidates {
        let Some((b, _)) = addr_arg(m, k) else { continue };
        let b_raw = heap::untag(b);
        if b_raw == 0 {
            continue;
        }
        let start = b_raw as i64 + 8;
        let len = (m.heap_get(b_raw, 0) >> 32) as i64;
        if (p as i64) >= start && (p as i64) <= start + len {
            base_off = (b, p as i64 - start);
            break;
        }
    }
    let a = m.alloc(3);
    m.heap_set(a, heap::header(kind::ADDR, 2, 0));
    m.heap_set(a + 8, base_off.0);
    m.heap_set(a + 16, base_off.1 as Word);
    heap::tag_ptr(a, 1)
}

#[inline(always)]
fn ret_int(m: &mut Machine, n: i64) -> Word {
    if m.hp + 48 > m.hplim {
        m.reserve(8);
    }
    let v = int_value(m, n);
    state_pair(m, v)
}

#[inline(always)]
fn ret_unit(m: &mut Machine) -> Word {
    if m.hp + 32 > m.hplim {
        m.reserve(8);
    }
    let u = unit(m);
    state_pair(m, u)
}

#[inline(always)]
fn fast_int_arg(m: &mut Machine, k: usize) -> Option<i64> {
    let v = force_fast(m, k)?;
    let v = unbox(m, v)?;
    Some(m.heap_get(v, 1) as i64)
}

#[inline(always)]
fn fast_addr_arg(m: &mut Machine, k: usize) -> Option<(Word, i64)> {
    let v = force_fast(m, k)?;
    let v = unbox(m, v)?;
    let knd = heap::kind_of(m.heap_get(v, 0));
    if knd == kind::BYTES {
        return Some((v, 0));
    }
    if knd != kind::ADDR {
        return Some((0, 0));
    }
    Some((m.heap_get(v, 1), m.heap_get(v, 2) as i64))
}

#[inline(always)]
fn alloc_addr_pair(m: &mut Machine, base: Word, off: i64) -> Word {
    let a = m.alloc(3);
    m.heap_set(a, heap::header(kind::ADDR, 2, 0));
    m.heap_set(a + 8, base);
    m.heap_set(a + 16, off as Word);
    state_pair(m, heap::tag_ptr(a, 1))
}

/// Fast path for hot C memory calls (`memcpy`/`memmove`/`memset`/`memcmp`/`memchr`/`strlen`).
pub fn run_fast(op: OwnOp, m: &mut Machine) -> Option<Word> {
    Some(match op {
        OwnOp::Memcpy | OwnOp::Memmove => {
            let _ = fast_addr_arg(m, 0)?;
            let _ = fast_addr_arg(m, 1)?;
            let n = fast_int_arg(m, 2)?.max(0) as usize;
            if m.hp + 64 > m.hplim {
                m.reserve(8);
            }
            let (db, doff) = fast_addr_arg(m, 0)?;
            let (sb, soff) = fast_addr_arg(m, 1)?;
            if n > 0 {
                // SAFETY: caller passes valid buffers of at least `n` bytes; `copy` handles overlap.
                unsafe { std::ptr::copy(raw(sb, soff), raw(db, doff), n) };
            }
            alloc_addr_pair(m, db, doff)
        }
        OwnOp::Memset => {
            let _ = fast_addr_arg(m, 0)?;
            let c = fast_int_arg(m, 1)? as u8;
            let n = fast_int_arg(m, 2)?.max(0) as usize;
            if m.hp + 64 > m.hplim {
                m.reserve(8);
            }
            let (db, doff) = fast_addr_arg(m, 0)?;
            if n > 0 {
                // SAFETY: caller passes a valid buffer of at least `n` bytes.
                unsafe { std::ptr::write_bytes(raw(db, doff), c, n) };
            }
            alloc_addr_pair(m, db, doff)
        }
        OwnOp::Memcmp => {
            let _ = fast_addr_arg(m, 0)?;
            let _ = fast_addr_arg(m, 1)?;
            let n = fast_int_arg(m, 2)?.max(0) as usize;
            let r = if n == 0 {
                0i64
            } else {
                let (ab, ao) = fast_addr_arg(m, 0)?;
                let (bb, bo) = fast_addr_arg(m, 1)?;
                // SAFETY: caller passes valid buffers of at least `n` bytes; no GC during call.
                unsafe { memcmp(raw(ab, ao), raw(bb, bo), n) as i64 }
            };
            ret_int(m, r)
        }
        OwnOp::Memchr => {
            let _ = fast_addr_arg(m, 0)?;
            let c = fast_int_arg(m, 1)? as u8;
            let n = fast_int_arg(m, 2)?.max(0) as usize;
            if m.hp + 64 > m.hplim {
                m.reserve(8);
            }
            let (ab, ao) = fast_addr_arg(m, 0)?;
            let p = raw(ab, ao);
            if n == 0 || p.is_null() {
                alloc_addr_pair(m, 0, 0)
            } else {
                // SAFETY: caller passes a valid buffer of at least `n` bytes.
                let found = unsafe { memchr(p, c as i32, n) };
                if found.is_null() {
                    alloc_addr_pair(m, 0, 0)
                } else {
                    let ab_raw = heap::untag(ab);
                    if ab_raw != 0 {
                        alloc_addr_pair(m, ab, found as i64 - (ab_raw as i64 + 8))
                    } else {
                        alloc_addr_pair(m, 0, found as i64)
                    }
                }
            }
        }
        OwnOp::Strlen => {
            let (b, off) = fast_addr_arg(m, 0)?;
            let p = raw(b, off);
            let n = if p.is_null() {
                0i64
            } else {
                // SAFETY: C string is NUL-terminated within its buffer.
                unsafe { strlen(p) as i64 }
            };
            ret_int(m, n)
        }
    })
}

/// A C function called by its address with the arguments of a foreign import (see `crate::ccall`).
/// None when forcing an argument raised.
/// The answer of an address import: the symbol's address, as a C call would answer a pointer.
/// An `Addr#` value for the raw address `a`.
pub(super) fn addr_value(m: &mut Machine, a: u64) -> Word {
    m.reserve(8);
    addr_result(m, a as *mut u8, 0..0)
}

pub fn address_value(m: &mut Machine, a: u64) -> Word {
    m.reserve(8);
    let v = addr_result(m, a as *mut u8, 0..0);
    state_pair(m, v)
}

pub fn generic(m: &mut Machine, f: *mut std::ffi::c_void, sig: &str, ret: char, safe: bool) -> Option<Word> {
    generic_call(m, f, sig, ret, safe, false)
}

/// A `foreign import ccall "dynamic"` call: argument 0 is the `FunPtr`, and the rest are C args.
pub fn generic_dynamic(m: &mut Machine, sig: &str, ret: char, safe: bool, interruptible: bool) -> Option<Word> {
    let v = force_fast(m, 0)?;
    let v = unbox(m, v)?;
    let f = match heap::kind_of(m.heap_get(v, 0)) {
        kind::ADDR => raw(m.heap_get(v, 1), m.heap_get(v, 2) as i64) as *mut std::ffi::c_void,
        _ => m.heap_get(v, 1) as *mut std::ffi::c_void,
    };
    let rest_sig = sig.get(1..).unwrap_or("");
    generic_call_at(m, f, rest_sig, 1, ret, safe, interruptible)
}

/// A `foreign import ccall "wrapper"` allocator: roots argument 0 in the stable pointer table
/// and returns a freshly allocated executable C trampoline pointer.
pub fn make_wrapper(m: &mut Machine, sig: &str, ret: char, io: bool) -> Option<Word> {
    super::entry::HAS_FOREIGN_EXPORTS.store(true, std::sync::atomic::Ordering::Relaxed);
    let v = m.args[0];
    let stable_idx = if super::smp::is_active() {
        super::smp::make_stable_ptr(v)
    } else {
        if m.stable.is_empty() {
            m.stable.push(0);
        }
        m.stable.push(v);
        m.stable.len() - 1
    };
    match crate::ccall::alloc_wrapper(stable_idx, sig, ret, io) {
        Ok(addr) => Some(address_value(m, addr)),
        Err(msg) => {
            m.exc = m.error_value(&msg);
            m.prim_failed = true;
            None
        }
    }
}

/// The C value of an evaluated Haskell value of C class `class` (see `crate::ccall`): its bits, a
/// `double`'s for d and f. None when evaluating a field raised.
pub(super) fn c_word(m: &mut Machine, v: Word, class: char) -> Option<u64> {
    let v = unbox(m, v)?;
    let h = m.heap_get(v, 0);
    Some(match class {
        'd' | 'f' => {
            let x = if heap::kind_of(h) == kind::DOUBLE
                || (heap::kind_of(h) == kind::CON && heap::size_of(h) == 1 && heap::raw_captures_of(h) == 1)
            {
                f64::from_bits(m.heap_get(v, 1))
            } else {
                m.heap_get(v, 1) as i64 as f64
            };
            x.to_bits()
        }
        _ => match heap::kind_of(h) {
            kind::ADDR => raw(m.heap_get(v, 1), m.heap_get(v, 2) as i64) as u64,
            kind::BYTES | kind::ARRAY => heap::untag(v) + 8,
            kind::CON if heap::raw_captures_of(h) == 0 => {
                // Bool: True is `CON_TRUE` in `RTS_CONS`.
                (heap::aux_of(h) == super::prims::CON_TRUE) as u64
            }
            _ => m.heap_get(v, 1),
        },
    })
}

/// A C call by its signature; a safe call lets the other threads run, and an interruptible one
/// can be woken by an exception thrown to the thread.
pub fn generic_call(m: &mut Machine, f: *mut std::ffi::c_void, sig: &str, ret: char, safe: bool, interruptible: bool) -> Option<Word> {
    generic_call_at(m, f, sig, 0, ret, safe, interruptible)
}

fn generic_call_at(
    m: &mut Machine,
    f: *mut std::ffi::c_void,
    sig: &str,
    arg_offset: usize,
    ret: char,
    safe: bool,
    interruptible: bool,
) -> Option<Word> {
    // Fixed arrays, not vectors: a call allocates nothing on the Rust heap.
    // On x86-64 System V ABI, the first 6 integer args go in GP registers, the first 8 FP args
    // go in XMM registers, and any overflow arguments (int or FP) are placed on the stack in
    // left-to-right order.
    let (mut ints, mut ni) = ([0u64; 6], 0usize);
    let (mut floats, mut nf) = ([0f64; 8], 0usize);
    let (mut stack, mut ns) = ([0u64; crate::ccall::MAX_STACK_ARGS], 0usize);
    let nargs = sig.len();
    if arg_offset + nargs > m.args.len() {
        m.exc = m.error_value("FFI call exceeds maximum supported argument count");
        return Some(0);
    }
    // Pass 1: force and unbox every argument before extracting raw pointers so a GC triggered by
    // forcing a later thunk (or reserving output space for an unsafe call) cannot relocate an
    // unpinned `ByteArray#` whose raw pointer was already staged.
    for k in 0..nargs {
        let v = force_fast(m, arg_offset + k)?;
        unbox(m, v)?;
    }
    if !safe && m.hp + 128 > m.hplim {
        m.reserve(16);
    }
    for (k, class) in sig.bytes().enumerate() {
        let v = m.args[arg_offset + k];
        let w = c_word(m, v, class as char)?;
        match class {
            b'd' | b'f' => {
                let x = f64::from_bits(w);
                if nf < floats.len() {
                    floats[nf] = if class == b'f' { crate::ccall::float_arg(x) } else { x };
                    nf += 1;
                } else if ns < stack.len() {
                    stack[ns] = if class == b'f' { (x as f32).to_bits() as u64 } else { w };
                    ns += 1;
                }
            }
            _ => {
                if ni < ints.len() {
                    ints[ni] = w;
                    ni += 1;
                } else if ns < stack.len() {
                    stack[ns] = w;
                    ns += 1;
                }
            }
        }
    }
    let (ints, floats, stack) = (&ints[..ni], &floats[..nf], &stack[..ns]);
    // SAFETY: the foreign import declares the function's type; no collection happens during the call.
    // A safe call lets the other threads run meanwhile.
    let answer = if safe {
        let a = super::conc::foreign_call(m, interruptible, || unsafe { crate::ccall::call_args(f, ints, floats, stack, ret) });
        // An exception thrown to the thread during the call is raised as it returns (its result
        // is dropped), as GHC raises it on resuming the thread.
        if super::conc::check(m) {
            return Some(0);
        }
        if m.hp + 128 > m.hplim {
            m.reserve(16);
        }
        a
    } else {
        unsafe { crate::ccall::call_args(f, ints, floats, stack, ret) }
    };
    let value = match (answer, ret) {
        (_, 'v') => unit(m),
        (crate::ccall::Answer::Double(d), _) => super::prims_num::double_value(m, d),
        // A pointer answered into one of the arrays passed keeps that array (it moves with the
        // collector).
        (crate::ccall::Answer::Int(p), 'p') => addr_result(m, p as *mut u8, arg_offset..arg_offset + nargs),
        (crate::ccall::Answer::Int(i), _) => int_value(m, i),
    };
    Some(state_pair(m, value))
}

/// The C names base imports, as the machine answers them. None when `name` is not one of them.
pub fn run(m: &mut Machine, name: &str, nargs: usize) -> Option<Word> {
    let _ = nargs;
    let r = match name {
        "isatty" => {
            let fd = int_arg(m, 0)? as i32;
            // SAFETY: isatty reads the descriptor number.
            ret_int(m, unsafe { isatty(fd) } as i64)
        }
        "write" => {
            let fd = int_arg(m, 0)? as i32;
            let _ = addr_arg(m, 1)?;
            let n = int_arg(m, 2)?.max(0) as usize;
            let (b, off) = addr_arg(m, 1)?;
            // SAFETY: the buffer is a live byte array; no collection happens during the call.
            let r = unsafe { write(fd, raw(b, off), n) };
            let v = if r < 0 { -1 } else { r as i64 };
            ret_int(m, v)
        }
        "read" => {
            let fd = int_arg(m, 0)? as i32;
            let _ = addr_arg(m, 1)?;
            let n = int_arg(m, 2)?.max(0) as usize;
            let (b, off) = addr_arg(m, 1)?;
            // SAFETY: as for write.
            let r = unsafe { read(fd, raw(b, off), n) };
            let v = if r < 0 { -1 } else { r as i64 };
            ret_int(m, v)
        }
        "__hsbase_MD5Init" => {
            let _ = addr_arg(m, 0)?;
            let (ctx, co) = addr_arg(m, 0)?;
            // SAFETY: the context is a live byte array of the RTS's size, and no collection runs here.
            crate::interp::md5::init(unsafe { std::slice::from_raw_parts_mut(raw(ctx, co), crate::interp::md5::CONTEXT_SIZE) });
            ret_unit(m)
        }
        "__hsbase_MD5Update" => {
            // Both arguments are forced first: forcing may collect, so the addresses are read after.
            let _ = addr_arg(m, 0)?;
            let _ = addr_arg(m, 1)?;
            let n = int_arg(m, 2)?.max(0) as usize;
            let (ctx, co) = addr_arg(m, 0)?;
            let (data, doff) = addr_arg(m, 1)?;
            // SAFETY: both are live byte arrays of the stated sizes; no collection runs during the call.
            let (c, d) = unsafe {
                (
                    std::slice::from_raw_parts_mut(raw(ctx, co), crate::interp::md5::CONTEXT_SIZE),
                    std::slice::from_raw_parts(raw(data, doff), n),
                )
            };
            crate::interp::md5::update(c, d);
            ret_unit(m)
        }
        "__hsbase_MD5Final" => {
            let _ = addr_arg(m, 0)?;
            let _ = addr_arg(m, 1)?;
            let (digest, doff) = addr_arg(m, 0)?;
            let (ctx, co) = addr_arg(m, 1)?;
            // SAFETY: the digest is 16 bytes and the context is the RTS's size, both live byte arrays.
            unsafe {
                let c = std::slice::from_raw_parts_mut(raw(ctx, co), crate::interp::md5::CONTEXT_SIZE);
                let d = crate::interp::md5::finish(c);
                std::slice::from_raw_parts_mut(raw(digest, doff), 16).copy_from_slice(&d);
            }
            ret_unit(m)
        }
        "fdReady" => {
            // The RTS's readiness test: a write is always ready here; a read waits up to msecs.
            let fd = int_arg(m, 0)? as i32;
            let write = int_arg(m, 1)? != 0;
            let msecs = int_arg(m, 2)?;
            if write {
                ret_int(m, 1)
            } else {
                let mut pfd = PollFd { fd, events: POLLIN, revents: 0 };
                let timeout = msecs.clamp(-1, i32::MAX as i64) as i32;
                // SAFETY: pfd is a live, correctly laid out pollfd for one descriptor.
                let r = unsafe { poll(&mut pfd, 1, timeout) };
                ret_int(m, i64::from(r > 0))
            }
        }
        "close" => {
            let fd = int_arg(m, 0)? as i32;
            // SAFETY: close takes a descriptor number.
            ret_int(m, unsafe { close(fd) } as i64)
        }
        "lseek" => {
            let fd = int_arg(m, 0)? as i32;
            let off = int_arg(m, 1)?;
            let whence = int_arg(m, 2)? as i32;
            // SAFETY: lseek takes integers.
            ret_int(m, unsafe { lseek(fd, off, whence) })
        }
        "getpid" => {
            // SAFETY: no arguments.
            ret_int(m, unsafe { getpid() } as i64)
        }
        // forkProcess(stable): the child runs the IO action, flushes the standard handles and exits;
        // the parent answers the child's process id.
        "forkProcess" => {
            let v = force_arg(m, 0)?;
            let v = unbox(m, v)?;
            let idx = super::prims_misc::stable_ptr_index(m, v);
            let smp_was_active = super::smp::is_active();
            let action = if idx == 0 {
                0
            } else if smp_was_active {
                super::smp::deref_stable_ptr(idx)
            } else {
                m.stable.get(idx).copied().unwrap_or(0)
            };
            let pid = if smp_was_active {
                super::smp::fork_process(m)
            } else {
                // SAFETY: fork has no arguments; the child continues on this thread alone.
                unsafe { fork() }
            };
            if pid == 0 {
                if !smp_was_active {
                    super::conc::after_fork(m);
                } else {
                    super::conc::clear_workers_after_fork();
                }
                let child_action = if idx == 0 {
                    action
                } else {
                    m.stable.get(idx).copied().unwrap_or(action)
                };
                let _ = m.apply_nested(child_action, &[0]);
                if let Some(g) = m.rts_global("GHC.Internal.TopHandler.flushStdHandles") {
                    if let Some(f) = m.force(g) {
                        let _ = m.apply_nested(f, &[0]);
                    }
                }
                std::process::exit(0);
            }
            ret_int(m, pid as i64)
        }
        // System.Mem: a collection now.
        // (GHC's `performGC` is a major collection too.)
        "performGC" | "performMajorGC" | "performBlockingMajorGC" => {
            m.force_major = true;
            m.collect(0);
            ret_unit(m)
        }
        "getppid" => {
            // SAFETY: no arguments.
            ret_int(m, unsafe { getppid() } as i64)
        }
        "open" | "__hscore_open" => {
            let _ = addr_arg(m, 0)?;
            let flags = int_arg(m, 1)? as i32;
            let mode = int_arg(m, 2)? as u32;
            let (b, off) = addr_arg(m, 0)?;
            let mut bytes: Vec<u8> = Vec::new();
            let mut p = raw(b, off);
            if !p.is_null() {
                // SAFETY: the path is NUL-terminated within its array.
                unsafe {
                    while *p != 0 {
                        bytes.push(*p);
                        p = p.add(1);
                    }
                }
            }
            bytes.push(0);
            // SAFETY: the path is NUL-terminated and outlives the call.
            let fd = unsafe { open(bytes.as_ptr().cast(), flags, mode as std::ffi::c_uint) };
            ret_int(m, if fd < 0 { -1 } else { fd as i64 })
        }
        "readlink" => {
            let _ = addr_arg(m, 0)?;
            let _ = addr_arg(m, 1)?;
            let n = int_arg(m, 2)?.max(0) as usize;
            let (pb, poff) = addr_arg(m, 0)?;
            let (bb, boff) = addr_arg(m, 1)?;
            // SAFETY: the path is NUL-terminated within its array; the buffer holds `n` bytes.
            let r = unsafe { readlink(raw(pb, poff), raw(bb, boff), n) };
            ret_int(m, if r < 0 { -1 } else { r as i64 })
        }
        "ftruncate" | "__hscore_ftruncate" => {
            let fd = int_arg(m, 0)? as i32;
            let len = int_arg(m, 1)?;
            // SAFETY: ftruncate takes integers.
            ret_int(m, unsafe { ftruncate(fd, len) } as i64)
        }
        "dup" => {
            let fd = int_arg(m, 0)? as i32;
            // SAFETY: dup takes a descriptor.
            ret_int(m, unsafe { dup(fd) } as i64)
        }
        "dup2" => {
            let fd = int_arg(m, 0)? as i32;
            let to = int_arg(m, 1)? as i32;
            // SAFETY: dup2 takes descriptors.
            ret_int(m, unsafe { dup2(fd, to) } as i64)
        }
        "__hscore_get_errno" => ret_int(m, errno()),
        "__hscore_set_errno" => {
            let e = int_arg(m, 0)? as i32;
            // SAFETY: __errno_location returns this thread's errno cell.
            unsafe { *__errno_location() = e };
            ret_unit(m)
        }
        // Constants of the C headers (Linux values).
        "__hscore_o_rdonly" => ret_int(m, 0),
        "__hscore_o_wronly" => ret_int(m, 1),
        "__hscore_o_rdwr" => ret_int(m, 2),
        "__hscore_o_append" => ret_int(m, 0o2000),
        "__hscore_o_creat" => ret_int(m, 0o100),
        "__hscore_o_excl" => ret_int(m, 0o200),
        "__hscore_o_trunc" => ret_int(m, 0o1000),
        "__hscore_o_noctty" => ret_int(m, 0o400),
        "__hscore_o_nonblock" => ret_int(m, 0o4000),
        "__hscore_o_binary" => ret_int(m, 0),
        "__hscore_f_getfl" => ret_int(m, 3),
        "__hscore_f_setfl" => ret_int(m, 4),
        "__hscore_f_setfd" => ret_int(m, 2),
        "__hscore_fd_cloexec" => ret_int(m, 1),
        "__hscore_sizeof_stat" => ret_int(m, 144),
        "__hscore_setmode" => ret_int(m, 0),
        "lockFile" => {
            let (fd, dev, ino, w) = (int_arg(m, 0)?, int_arg(m, 1)?, int_arg(m, 2)?, int_arg(m, 3)?);
            let r = crate::filelock::lock_file(fd, dev as u64, ino as u64, w != 0);
            ret_int(m, r)
        }
        "unlockFile" => {
            let fd = int_arg(m, 0)?;
            ret_int(m, crate::filelock::unlock_file(fd))
        }
        "rtsSupportsBoundThreads" => {
            // hsc does not yet implement OS bound threads (`forkOS_createThread`) or GHC's
            // `Event.TimerManager`; keep `rtsSupportsBoundThreads` False so `System.Timeout.timeout`
            // uses the portable `forkIO`/`threadDelay` path and `forkOS`/`runInBoundThread` fail cleanly.
            ret_int(m, 0)
        }
        "rts_isThreaded" => {
            ret_int(m, i64::from(super::smp::is_threaded()))
        }
        "setNumCapabilities" => {
            let n = int_arg(m, 0)?.max(1) as usize;
            super::smp::set_num_capabilities(m, n);
            ret_unit(m)
        }
        "memcpy" | "memmove" => return run_fast(OwnOp::Memmove, m),
        "memset" => return run_fast(OwnOp::Memset, m),
        "memcmp" => return run_fast(OwnOp::Memcmp, m),
        "memchr" => return run_fast(OwnOp::Memchr, m),
        "base_strerror_r" => {
            let e = int_arg(m, 0)? as i32;
            let _ = addr_arg(m, 1)?;
            let len = int_arg(m, 2)?.max(0) as usize;
            let (b, off) = addr_arg(m, 1)?;
            let text = strerror(e);
            let n = text.len().min(len.saturating_sub(1));
            // SAFETY: the buffer holds `len` bytes (allocaBytes in the library).
            unsafe {
                let p = raw(b, off);
                std::ptr::copy_nonoverlapping(text.as_ptr(), p, n);
                *p.add(n) = 0;
            }
            ret_int(m, 0)
        }
        // A ThreadId# is the thread's number.
        "rts_getThreadId" => {
            let t = int_arg(m, 0)?;
            ret_int(m, t)
        }
        "eq_thread" => {
            let (a, b) = (int_arg(m, 0)?, int_arg(m, 1)?);
            ret_int(m, i64::from(a == b))
        }
        "cmp_thread" => {
            let (a, b) = (int_arg(m, 0)?, int_arg(m, 1)?);
            ret_int(m, a.cmp(&b) as i64)
        }
        "localeEncoding" => {
            // The locale's codeset name, as a C string.
            m.reserve(16);
            let bytes = super::prims::bytes_object(m, b"UTF-8");
            let a = m.alloc(3);
            m.heap_set(a, heap::header(kind::ADDR, 2, 0));
            m.heap_set(a + 8, bytes);
            m.heap_set(a + 16, 0);
            state_pair(m, heap::tag_ptr(a, 1))
        }
        "getNumberOfProcessors" => {
            let n = std::thread::available_parallelism().map(|n| n.get() as i64).unwrap_or(1);
            ret_int(m, n)
        }
        "rts_setMainThread" | "rts_enableThreadAllocationLimit" | "rts_disableThreadAllocationLimit" => {
            ret_unit(m)
        }
        "stg_getThreadAllocationCounterzh" | "getThreadAllocationCounter#" => {
            let ctr = thread_alloc_counters()
                .lock()
                .ok()
                .and_then(|map| map.get(&m.tid).copied())
                .unwrap_or(0);
            ret_int(m, ctr)
        }
        "stg_setThreadAllocationCounterzh" | "setThreadAllocationCounter#" => {
            let ctr = int_arg(m, 0)?;
            if let Ok(mut map) = thread_alloc_counters().lock() {
                map.insert(m.tid, ctr);
            }
            unit(m)
        }
        "strlen" => return run_fast(OwnOp::Strlen, m),
        // stat, fstat and lstat are the real C functions (the RTS shim's), which set errno.
        "__hscore_st_dev" | "__hscore_st_ino" | "__hscore_st_mode" | "__hscore_st_size" | "__hscore_st_mtime" => {
            let (b, off) = addr_arg(m, 0)?;
            let (at, width) = match name {
                "__hscore_st_dev" => (0, 8),
                "__hscore_st_ino" => (8, 8),
                "__hscore_st_mode" => (24, 4),
                "__hscore_st_size" => (48, 8),
                _ => (88, 8),
            };
            let src = raw(b, off);
            let mut bytes = [0u8; 8];
            // SAFETY: the stat buffer holds the field.
            unsafe { std::ptr::copy_nonoverlapping(src.add(at), bytes.as_mut_ptr(), width) };
            ret_int(m, i64::from_le_bytes(bytes))
        }
        "S_ISDIR" | "S_ISREG" | "S_ISCHR" | "S_ISBLK" | "S_ISFIFO" | "S_ISSOCK" => {
            let mode = int_arg(m, 0)? & 0o170000;
            let wanted = match name {
                "S_ISDIR" => 0o040000,
                "S_ISREG" => 0o100000,
                "S_ISCHR" => 0o020000,
                "S_ISBLK" => 0o060000,
                "S_ISFIFO" => 0o010000,
                _ => 0o140000,
            };
            ret_int(m, (mode == wanted) as i64)
        }
        "isDoubleNaN" | "isFloatNaN" | "isDoubleInfinite" | "isFloatInfinite" | "isDoubleDenormalized"
        | "isFloatDenormalized" | "isDoubleNegativeZero" | "isFloatNegativeZero" | "isDoubleFinite"
        | "isFloatFinite" => {
            let v = force_arg(m, 0)?;
            let x = f64::from_bits(m.heap_get(v, 1));
            let f = x as f32;
            let r = match name {
                "isDoubleNaN" => x.is_nan(),
                "isFloatNaN" => f.is_nan(),
                "isDoubleInfinite" => x.is_infinite(),
                "isFloatInfinite" => f.is_infinite(),
                "isDoubleDenormalized" => x.is_subnormal(),
                "isFloatDenormalized" => f.is_subnormal(),
                "isDoubleNegativeZero" => x == 0.0 && x.is_sign_negative(),
                "isFloatNegativeZero" => f == 0.0 && f.is_sign_negative(),
                "isDoubleFinite" => x.is_finite(),
                _ => f.is_finite(),
            };
            ret_int(m, r as i64)
        }
        "rintDouble" | "rintFloat" => {
            let v = force_arg(m, 0)?;
            let x = f64::from_bits(c_word(m, v, 'd')?);
            let r = if name == "rintFloat" {
                (x as f32).round_ties_even() as f64
            } else {
                x.round_ties_even()
            };
            if m.hp + 48 > m.hplim {
                m.reserve(8);
            }
            let p = m.alloc(2);
            m.heap_set(p, heap::header(kind::DOUBLE, 1, 0));
            m.heap_set(p + 8, r.to_bits());
            let dv = heap::tag_ptr(p, 1);
            state_pair(m, dv)
        }
        "errorBelch2" => {
            let _ = addr_arg(m, 0)?;
            let _ = addr_arg(m, 1)?;
            let (fb, fo) = addr_arg(m, 0)?;
            let (mb, mo) = addr_arg(m, 1)?;
            let fmt = c_string(raw(fb, fo));
            let msg = c_string(raw(mb, mo));
            let prog = m.prog_name().to_owned();
            eprintln!("{}: {}", prog, fmt.replacen("%s", &msg, 1));
            ret_unit(m)
        }
        "shutdownHaskellAndExit" | "shutdownHaskellAndSignal" => {
            let code = int_arg(m, 0)? as i32;
            let _ = std::io::Write::flush(&mut std::io::stdout());
            let status = if name == "shutdownHaskellAndSignal" { 128 + code } else { code };
            std::process::exit(status);
        }
        "hs_free_stable_ptr" => {
            let v = force_arg(m, 0)?;
            let v = unbox(m, v)?;
            let i = super::prims_misc::stable_ptr_index(m, v);
            if i != 0 {
                if super::smp::is_active() {
                    super::smp::free_stable_ptr(i);
                } else if let Some(s) = m.stable.get_mut(i) {
                    *s = 0;
                }
            }
            ret_unit(m)
        }
        "freeHaskellFunctionPtr" => {
            let v = force_arg(m, 0)?;
            let v = unbox(m, v)?;
            let ptr = match heap::kind_of(m.heap_get(v, 0)) {
                kind::ADDR => raw(m.heap_get(v, 1), m.heap_get(v, 2) as i64) as u64,
                _ => m.heap_get(v, 1),
            };
            if let Some(i) = crate::ccall::free_wrapper(ptr) {
                if i != 0 {
                    if super::smp::is_active() {
                        super::smp::free_stable_ptr(i);
                    } else if let Some(s) = m.stable.get_mut(i) {
                        *s = 0;
                    }
                }
            }
            ret_unit(m)
        }
        _ if name.starts_with("getOrSet") => {
            // The argument is a `Ptr`; the slot keeps and answers the raw address object, which the
            // typechecker boxes again by the declared result type.
            let v = force_arg(m, 0)?;
            let given = unbox(m, v)?;
            let result = if super::smp::is_active() {
                super::smp::get_or_set_named(name, given)
            } else {
                let named = m.named.get_or_insert_with(std::collections::HashMap::new);
                let stored = named.get(name).copied().unwrap_or(0);
                if stored == 0 {
                    named.insert(name.to_string(), given);
                    given
                } else {
                    stored
                }
            };
            super::prims_mem::state_pair_rooted(m, result)
        }
        _ => return None,
    };
    Some(r)
}

/// The text of a NUL-terminated C string.
fn c_string(p: *mut u8) -> String {
    if p.is_null() {
        return String::new();
    }
    let mut bytes = Vec::new();
    // SAFETY: a C string is NUL-terminated.
    unsafe {
        let mut q = p;
        while *q != 0 {
            bytes.push(*q);
            q = q.add(1);
        }
    }
    String::from_utf8_lossy(&bytes).into_owned()
}

#[allow(dead_code)]
fn unused() -> Word {
    con_value as usize as Word
}

/// The C library's message for an error number (as `strerror`).
pub fn strerror(e: i32) -> String {
    let text = std::io::Error::from_raw_os_error(e).to_string();
    match text.rfind(" (os error ") {
        Some(i) => text[..i].to_string(),
        None => text,
    }
}
