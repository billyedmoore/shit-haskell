//! Memory primitives: `MutVar#`, boxed arrays, byte arrays and `Addr#`. A byte array is a heap object
//! with its bytes after the header; an `Addr#` is an ADDR object: the byte array it points into and an
//! offset (so the collector can move the array, and the pointer follows).

use super::heap::{self, kind, Word};
use super::prims::{con_value, force_arg, int_value};
use super::Machine;

/// The state-passing answer `(# s, v #)`.
#[inline]
pub fn state_pair(m: &mut Machine, v: Word) -> Word {
    // `Builtin.(,)` is index 1 in `RTS_CONS`.
    let p = m.alloc(3);
    m.heap_set(p, heap::header(kind::CON, 2, 1));
    m.heap_set(p + 8, 0);
    m.heap_set(p + 16, v);
    heap::tag_ptr(p, 1)
}

/// `state_pair` for a value that was got by running Haskell code (or by another thread running),
/// which may have used up the room `hsc_prim` reserved: the pair's allocation may collect, so the
/// value is held in a spare argument slot (a root) meanwhile.
#[inline]
pub fn state_pair_rooted(m: &mut Machine, v: Word) -> Word {
    if m.hp + 24 <= m.hplim {
        let p = m.hp;
        m.hp += 24;
        m.heap_set(p, heap::header(kind::CON, 2, 1));
        m.heap_set(p + 8, 0);
        m.heap_set(p + 16, v);
        return heap::tag_ptr(p, 1);
    }
    let slot = super::ARG_SLOTS - 1;
    m.args[slot] = v;
    m.reserve(4);
    let v = m.args[slot];
    m.args[slot] = 0;
    state_pair(m, v)
}

/// The unit object (the answer of a state-only primitive).
#[inline(always)]
pub fn unit(_m: &mut Machine) -> Word {
    // `Builtin.()` is index 0 in `RTS_CONS`.
    super::prims::static_rts_nullary(0)
}

fn int_arg(m: &mut Machine, k: usize) -> Option<i64> {
    let v = force_arg(m, k)?;
    Some(m.heap_get(v, 1) as i64)
}

/// The size from which GHC allocates byte arrays pinned (a large object: 3276 bytes on 64 bits).
const LARGE_BYTES: i64 = 3277;

/// Pre-classified hot memory primitives dispatched directly from `hsc_prim` without `PRIM_SLACK`.
/// Every `MemOp` manages its own exact allocation/reservation and returns WHNF (or 0 on exception).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum MemOp {
    NewMutVar,
    ReadMutVar,
    WriteMutVar,
    AtomicSwapMutVar,
    CasMutVar,
    NewArray,
    ReadArray,
    WriteArray,
    IndexArray,
    CopyArray,
    CloneArray,
    CloneMutableArray,
    ShrinkSmallMutableArray,
    NewByteArray,
    NewPinnedByteArray,
    ResizeMutableByteArray,
    ShrinkMutableByteArray,
    SetByteArray,
    CopyByteArray,
    CopyByteArrayToAddr,
    CopyAddrToByteArray,
    CopyAddrToAddr,
    CompareByteArrays,
    ByteArrayContents,
    NullAddr,
    PlusAddr,
    EqAddr,
    NeAddr,
    LtAddr,
    LeAddr,
    GtAddr,
    GeAddr,
    MinusAddr,
    Addr2Int,
    Int2Addr,
    IndexWord8Array,
    ReadWord8Array,
    WriteWord8Array,
    IndexWord16Array,
    ReadWord16Array,
    WriteWord16Array,
    IndexWord32Array,
    ReadWord32Array,
    WriteWord32Array,
    IndexWordArray,
    ReadWordArray,
    WriteWordArray,
    IndexCharArray,
    ReadCharArray,
    WriteCharArray,
    IndexWideCharArray,
    ReadWideCharArray,
    WriteWideCharArray,
    IndexIntArray,
    ReadIntArray,
    WriteIntArray,
    IndexDoubleArray,
    ReadDoubleArray,
    WriteDoubleArray,
    IndexWord8OffAddr,
    ReadWord8OffAddr,
    WriteWord8OffAddr,
    IndexCharOffAddr,
    ReadCharOffAddr,
    WriteCharOffAddr,
    IndexWord16OffAddr,
    ReadWord16OffAddr,
    WriteWord16OffAddr,
    IndexIntOffAddr,
    ReadIntOffAddr,
    WriteIntOffAddr,
    IndexWordOffAddr,
    ReadWordOffAddr,
    WriteWordOffAddr,
    IndexWideCharOffAddr,
    ReadWideCharOffAddr,
    WriteWideCharOffAddr,
    IndexAddrOffAddr,
    ReadAddrOffAddr,
    WriteAddrOffAddr,
    SizeofArray,
    GetSizeofSmallMutableArray,
    SizeofByteArray,
    GetSizeofMutableByteArray,
    UnsafeFreezeThaw,
    Seq,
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

#[inline(always)]
fn int_arg_fast(m: &mut Machine, k: usize) -> Option<i64> {
    let v = force_fast(m, k)?;
    Some(m.heap_get(v, 1) as i64)
}

#[inline(always)]
fn raw_addr_forced(m: &Machine, a: Word) -> *mut u8 {
    match heap::kind_of(m.heap_get(a, 0)) {
        kind::ADDR => {
            let (base, off) = (heap::untag(m.heap_get(a, 1)), m.heap_get(a, 2) as i64);
            if base == 0 { off as *mut u8 } else { (base as i64 + 8 + off) as *mut u8 }
        }
        kind::INT => m.heap_get(a, 1) as *mut u8,
        _ => std::ptr::null_mut(),
    }
}

impl MemOp {
    pub(super) fn classify(name: &str) -> Option<Self> {
        let name = crate::interp::prims_ghc::small_alias(name).unwrap_or(name);
        Some(match name {
            "newMutVar#" => Self::NewMutVar,
            "readMutVar#" => Self::ReadMutVar,
            "writeMutVar#" => Self::WriteMutVar,
            "atomicSwapMutVar#" => Self::AtomicSwapMutVar,
            "casMutVar#" => Self::CasMutVar,
            "newArray#" => Self::NewArray,
            "readArray#" => Self::ReadArray,
            "writeArray#" => Self::WriteArray,
            "indexArray#" => Self::IndexArray,
            "copyArray#" | "copyMutableArray#" => Self::CopyArray,
            "cloneArray#" => Self::CloneArray,
            "cloneMutableArray#" | "freezeArray#" | "thawArray#" => Self::CloneMutableArray,
            "shrinkSmallMutableArray#" => Self::ShrinkSmallMutableArray,
            "newByteArray#" => Self::NewByteArray,
            "newPinnedByteArray#" => Self::NewPinnedByteArray,
            "resizeMutableByteArray#" => Self::ResizeMutableByteArray,
            "shrinkMutableByteArray#" => Self::ShrinkMutableByteArray,
            "setByteArray#" => Self::SetByteArray,
            "copyByteArray#" | "copyMutableByteArray#" | "copyMutableByteArrayNonOverlapping#" => Self::CopyByteArray,
            "copyByteArrayToAddr#" | "copyMutableByteArrayToAddr#" => Self::CopyByteArrayToAddr,
            "copyAddrToByteArray#" => Self::CopyAddrToByteArray,
            "copyAddrToAddr#" | "copyAddrToAddrNonOverlapping#" => Self::CopyAddrToAddr,
            "compareByteArrays#" => Self::CompareByteArrays,
            "byteArrayContents#" | "mutableByteArrayContents#" => Self::ByteArrayContents,
            "nullAddr#" => Self::NullAddr,
            "plusAddr#" => Self::PlusAddr,
            "eqAddr#" => Self::EqAddr,
            "neAddr#" => Self::NeAddr,
            "ltAddr#" => Self::LtAddr,
            "leAddr#" => Self::LeAddr,
            "gtAddr#" => Self::GtAddr,
            "geAddr#" => Self::GeAddr,
            "minusAddr#" => Self::MinusAddr,
            "addr2Int#" => Self::Addr2Int,
            "int2Addr#" => Self::Int2Addr,
            "indexWord8Array#" => Self::IndexWord8Array,
            "readWord8Array#" => Self::ReadWord8Array,
            "writeWord8Array#" => Self::WriteWord8Array,
            "indexWord16Array#" => Self::IndexWord16Array,
            "readWord16Array#" => Self::ReadWord16Array,
            "writeWord16Array#" => Self::WriteWord16Array,
            "indexWord32Array#" => Self::IndexWord32Array,
            "readWord32Array#" => Self::ReadWord32Array,
            "writeWord32Array#" => Self::WriteWord32Array,
            "indexWordArray#" | "indexWord64Array#" => Self::IndexWordArray,
            "readWordArray#" | "readWord64Array#" => Self::ReadWordArray,
            "writeWordArray#" | "writeWord64Array#" => Self::WriteWordArray,
            "indexCharArray#" => Self::IndexCharArray,
            "readCharArray#" => Self::ReadCharArray,
            "writeCharArray#" => Self::WriteCharArray,
            "indexWideCharArray#" => Self::IndexWideCharArray,
            "readWideCharArray#" => Self::ReadWideCharArray,
            "writeWideCharArray#" => Self::WriteWideCharArray,
            "indexIntArray#" | "indexInt64Array#" => Self::IndexIntArray,
            "readIntArray#" | "readInt64Array#" => Self::ReadIntArray,
            "writeIntArray#" | "writeInt64Array#" => Self::WriteIntArray,
            "indexDoubleArray#" => Self::IndexDoubleArray,
            "readDoubleArray#" => Self::ReadDoubleArray,
            "writeDoubleArray#" => Self::WriteDoubleArray,
            "indexWord8OffAddr#" => Self::IndexWord8OffAddr,
            "readWord8OffAddr#" => Self::ReadWord8OffAddr,
            "writeWord8OffAddr#" => Self::WriteWord8OffAddr,
            "indexCharOffAddr#" => Self::IndexCharOffAddr,
            "readCharOffAddr#" => Self::ReadCharOffAddr,
            "writeCharOffAddr#" => Self::WriteCharOffAddr,
            "indexWord16OffAddr#" => Self::IndexWord16OffAddr,
            "readWord16OffAddr#" => Self::ReadWord16OffAddr,
            "writeWord16OffAddr#" => Self::WriteWord16OffAddr,
            "indexIntOffAddr#" | "indexInt64OffAddr#" => Self::IndexIntOffAddr,
            "readIntOffAddr#" | "readInt64OffAddr#" => Self::ReadIntOffAddr,
            "writeIntOffAddr#" | "writeInt64OffAddr#" => Self::WriteIntOffAddr,
            "indexWordOffAddr#" | "indexWord64OffAddr#" => Self::IndexWordOffAddr,
            "readWordOffAddr#" | "readWord64OffAddr#" => Self::ReadWordOffAddr,
            "writeWordOffAddr#" | "writeWord64OffAddr#" => Self::WriteWordOffAddr,
            "indexWideCharOffAddr#" => Self::IndexWideCharOffAddr,
            "readWideCharOffAddr#" => Self::ReadWideCharOffAddr,
            "writeWideCharOffAddr#" => Self::WriteWideCharOffAddr,
            "indexAddrOffAddr#" | "indexStablePtrOffAddr#" => Self::IndexAddrOffAddr,
            "readAddrOffAddr#" | "readStablePtrOffAddr#" => Self::ReadAddrOffAddr,
            "writeAddrOffAddr#" | "writeStablePtrOffAddr#" => Self::WriteAddrOffAddr,
            "sizeofArray#" | "sizeofMutableArray#" => Self::SizeofArray,
            "getSizeofSmallMutableArray#" => Self::GetSizeofSmallMutableArray,
            "sizeofByteArray#" | "sizeofMutableByteArray#" => Self::SizeofByteArray,
            "getSizeofMutableByteArray#" => Self::GetSizeofMutableByteArray,
            "unsafeFreezeArray#" | "unsafeThawArray#" | "unsafeFreezeByteArray#" | "unsafeThawByteArray#" => {
                Self::UnsafeFreezeThaw
            }
            "seq#" => Self::Seq,
            _ => return None,
        })
    }

    #[inline]
    pub(super) fn run(self, m: &mut Machine) -> Word {
        match self {
            Self::NewMutVar => {
                if m.hp + 40 > m.hplim {
                    m.collect(5);
                }
                let v = m.args[0];
                let r = m.hp;
                let pair = r + 16;
                m.hp = pair + 24;
                m.heap_set(r, heap::header(kind::REF, 1, 0));
                m.heap_set(r + 8, v);
                m.heap_set(pair, heap::header(kind::CON, 2, 1));
                m.heap_set(pair + 8, 0);
                m.heap_set(pair + 16, heap::tag_ptr(r, 1));
                heap::tag_ptr(pair, 1)
            }
            Self::ReadMutVar => {
                let Some(r) = force_fast(m, 0) else { return 0 };
                let v = if super::smp::is_active() { m.heap_get_acquire(r, 1) } else { m.heap_get(r, 1) };
                state_pair_rooted(m, v)
            }
            Self::WriteMutVar => {
                let Some(r) = force_fast(m, 0) else { return 0 };
                let v = m.args[1];
                if super::smp::is_active() {
                    m.heap_write_release(r, 1, v);
                } else {
                    m.heap_write(r, 1, v);
                }
                unit(m)
            }
            Self::AtomicSwapMutVar => {
                let Some(r) = force_fast(m, 0) else { return 0 };
                let v = m.args[1];
                let old = if super::smp::is_active() {
                    // SAFETY: `r` is a live 8-byte aligned MutVar#; field 1 is its value slot.
                    let old = unsafe {
                        let slot = &*((heap::untag(r) as usize + 8) as *const std::sync::atomic::AtomicU64);
                        slot.swap(v, std::sync::atomic::Ordering::AcqRel)
                    };
                    m.maybe_remember(r, v);
                    old
                } else {
                    let old = m.heap_get(r, 1);
                    m.heap_write(r, 1, v);
                    old
                };
                state_pair_rooted(m, old)
            }
            Self::CasMutVar => {
                let Some(r) = force_fast(m, 0) else { return 0 };
                let expected = m.args[1];
                let (flag, out) = if super::smp::is_active() {
                    let new = m.args[2];
                    // SAFETY: `r` is a live 8-byte aligned MutVar#; field 1 is its value slot.
                    let slot = unsafe { &*((heap::untag(r) as usize + 8) as *const std::sync::atomic::AtomicU64) };
                    let mut cur = slot.load(std::sync::atomic::Ordering::Acquire);
                    loop {
                        if heap::untag(cur) == heap::untag(expected) {
                            match slot.compare_exchange_weak(
                                cur,
                                new,
                                std::sync::atomic::Ordering::AcqRel,
                                std::sync::atomic::Ordering::Acquire,
                            ) {
                                Ok(_) => {
                                    m.maybe_remember(r, new);
                                    break (0i64, new);
                                }
                                Err(actual) => cur = actual,
                            }
                        } else {
                            break (1i64, cur);
                        }
                    }
                } else {
                    let old = m.heap_get(r, 1);
                    if heap::untag(old) == heap::untag(expected) {
                        let new = m.args[2];
                        m.heap_write(r, 1, new);
                        (0i64, new)
                    } else {
                        (1i64, old)
                    }
                };
                let slot = super::ARG_SLOTS - 1;
                m.args[slot] = out;
                m.reserve(8);
                let out = m.args[slot];
                m.args[slot] = 0;
                let flag_v = int_value(m, flag);
                con_value(m, "Builtin.(,,)", 3, &[0, flag_v, out])
            }
            Self::NewArray => {
                let Some(n) = int_arg_fast(m, 0) else { return 0 };
                let n = n.max(0) as usize;
                m.reserve_object(1 + n, 4);
                let init = m.args[1];
                let may_young = n > 0 && init.wrapping_sub(m.nursery_lo) < m.nursery_len;
                let a = m.alloc_object(1 + n, may_young);
                let init = m.args[1];
                m.heap_set(a, heap::header(kind::ARRAY, n as u32, 0));
                for i in 0..n {
                    m.heap_set(a + 8 + 8 * i as Word, init);
                }
                state_pair(m, heap::tag_ptr(a, 1))
            }
            Self::ReadArray => {
                let Some(_) = force_fast(m, 0) else { return 0 };
                let Some(i) = int_arg_fast(m, 1) else { return 0 };
                let a = m.args[0];
                let v = if super::smp::is_active() {
                    m.heap_get_acquire(a, 1 + i as usize)
                } else {
                    m.heap_get(a, 1 + i as usize)
                };
                state_pair_rooted(m, v)
            }
            Self::WriteArray => {
                let Some(_) = force_fast(m, 0) else { return 0 };
                let Some(i) = int_arg_fast(m, 1) else { return 0 };
                let a = m.args[0];
                let v = m.args[2];
                if super::smp::is_active() {
                    m.heap_write_release(a, 1 + i as usize, v);
                } else {
                    m.heap_write(a, 1 + i as usize, v);
                }
                unit(m)
            }
            Self::IndexArray => {
                let Some(_) = force_fast(m, 0) else { return 0 };
                let Some(i) = int_arg_fast(m, 1) else { return 0 };
                let a = m.args[0];
                let v = if super::smp::is_active() {
                    m.heap_get_acquire(a, 1 + i as usize)
                } else {
                    m.heap_get(a, 1 + i as usize)
                };
                if v != 0 && !heap::is_tagged(v) && matches!(heap::kind_of(m.heap_get_acquire(v, 0)), kind::THUNK | kind::IND) {
                    m.force(v).unwrap_or(0)
                } else {
                    v
                }
            }
            Self::CopyArray => {
                let (Some(_), Some(so), Some(_), Some(dof), Some(n)) = (
                    force_fast(m, 0),
                    int_arg_fast(m, 1),
                    force_fast(m, 2),
                    int_arg_fast(m, 3),
                    int_arg_fast(m, 4),
                ) else {
                    return 0;
                };
                let (src, dst) = (heap::untag(m.args[0]), heap::untag(m.args[2]));
                let count = n.max(0) as usize;
                let so = so as usize;
                let dof = dof as usize;
                if count > 0 {
                    let smp = super::smp::is_active();
                    let dst_old = dst.wrapping_sub(m.nursery_lo) >= m.nursery_len;
                    let mut saw_young = false;
                    if src == dst && dof > so {
                        for i in (0..count).rev() {
                            let v = if smp { m.heap_get_acquire(src, 1 + so + i) } else { m.heap_get(src, 1 + so + i) };
                            // SAFETY: caller ensures indices lie within `dst`.
                            unsafe {
                                if smp {
                                    let slot = &*((dst as *const std::sync::atomic::AtomicU64).add(1 + dof + i));
                                    slot.store(v, std::sync::atomic::Ordering::Release);
                                } else {
                                    *((dst as *mut Word).add(1 + dof + i)) = v;
                                }
                            }
                            if dst_old && v.wrapping_sub(m.nursery_lo) < m.nursery_len {
                                saw_young = true;
                            }
                        }
                    } else {
                        for i in 0..count {
                            let v = if smp { m.heap_get_acquire(src, 1 + so + i) } else { m.heap_get(src, 1 + so + i) };
                            // SAFETY: caller ensures indices lie within `dst`.
                            unsafe {
                                if smp {
                                    let slot = &*((dst as *const std::sync::atomic::AtomicU64).add(1 + dof + i));
                                    slot.store(v, std::sync::atomic::Ordering::Release);
                                } else {
                                    *((dst as *mut Word).add(1 + dof + i)) = v;
                                }
                            }
                            if dst_old && v.wrapping_sub(m.nursery_lo) < m.nursery_len {
                                saw_young = true;
                            }
                        }
                    }
                    if saw_young {
                        m.remember(dst);
                    }
                }
                unit(m)
            }
            Self::CloneArray | Self::CloneMutableArray => {
                let (Some(_), Some(off), Some(n)) = (force_fast(m, 0), int_arg_fast(m, 1), int_arg_fast(m, 2))
                else {
                    return 0;
                };
                let n = n.max(0) as usize;
                let off = off as usize;
                m.reserve_object(1 + n, 4);
                let a = m.alloc_object(1 + n, n > 0);
                m.heap_set(a, heap::header(kind::ARRAY, n as u32, 0));
                let src = heap::untag(m.args[0]);
                if n > 0 {
                    if super::smp::is_active() {
                        for i in 0..n {
                            let v = m.heap_get_acquire(src, 1 + off + i);
                            m.heap_set(a + 8 + 8 * i as Word, v);
                        }
                    } else {
                        // SAFETY: `a` is freshly allocated (`alloc_object` already remembers large arrays).
                        unsafe {
                            std::ptr::copy_nonoverlapping(
                                (src as *const Word).add(1 + off),
                                (a as *mut Word).add(1),
                                n,
                            );
                        }
                    }
                }
                let a = heap::tag_ptr(a, 1);
                if matches!(self, Self::CloneArray) { a } else { state_pair(m, a) }
            }
            Self::ShrinkSmallMutableArray => {
                let (Some(_), Some(n)) = (force_fast(m, 0), int_arg_fast(m, 1)) else { return 0 };
                let a = heap::untag(m.args[0]);
                let h = m.heap_get(a, 0);
                let n = (n.max(0) as u32).min(heap::size_of(h));
                let shrunk = heap::header(heap::kind_of(h), n, heap::aux_of(h));
                m.heap_set(a, shrunk);
                let (old, new) = (heap::total_words(h), heap::total_words(shrunk));
                if old > new {
                    let tail = old - new;
                    let filler = if tail >= 2 {
                        heap::header(kind::BYTES, (tail - 1) as u32, ((tail - 1) * 8) as u32)
                    } else {
                        0
                    };
                    m.heap_set(a + (new as Word) * 8, filler);
                }
                unit(m)
            }
            Self::NewByteArray => {
                let Some(n) = int_arg_fast(m, 0) else { return 0 };
                let n = n.max(0) as usize;
                if n as i64 >= LARGE_BYTES {
                    let b = m.alloc_pinned_bytes(n, 16, false);
                    return state_pair_rooted(m, b);
                }
                let words = n.div_ceil(8);
                m.reserve(1 + words + 4);
                let b = m.alloc(1 + words);
                m.heap_set(b, heap::header(kind::BYTES, words as u32, n as u32));
                // SAFETY: `b` has `words` payload words after the header.
                unsafe { std::ptr::write_bytes((b + 8) as *mut u8, 0, words * 8) };
                state_pair(m, heap::tag_ptr(b, 1))
            }
            Self::NewPinnedByteArray => {
                let Some(n) = int_arg_fast(m, 0) else { return 0 };
                let b = m.alloc_pinned_bytes(n.max(0) as usize, 16, true);
                state_pair_rooted(m, b)
            }
            Self::ResizeMutableByteArray => {
                let (Some(_), Some(n)) = (force_fast(m, 0), int_arg_fast(m, 1)) else { return 0 };
                let n = n.max(0) as usize;
                let b = m.args[0];
                if n <= bytes_len(m, b) {
                    let h = m.heap_get(b, 0);
                    m.heap_set(b, heap::header(kind::BYTES, heap::size_of(h), n as u32));
                    return state_pair_rooted(m, b);
                }
                m.reserve(if n as i64 >= LARGE_BYTES { 4 } else { 1 + n.div_ceil(8) + 4 });
                let nb = new_byte_array(m, n);
                let old = heap::untag(m.args[0]);
                let k = n.min(bytes_len(m, old));
                // SAFETY: both ranges are inside their arrays.
                unsafe { std::ptr::copy_nonoverlapping((old + 8) as *const u8, (heap::untag(nb) + 8) as *mut u8, k) };
                state_pair(m, nb)
            }
            Self::ShrinkMutableByteArray => {
                let (Some(_), Some(n)) = (force_fast(m, 0), int_arg_fast(m, 1)) else { return 0 };
                let b = m.args[0];
                let h = m.heap_get(b, 0);
                let n = (n.max(0) as usize).min(bytes_len(m, b));
                m.heap_set(b, heap::header(kind::BYTES, heap::size_of(h), n as u32));
                unit(m)
            }
            Self::SetByteArray => {
                let (Some(_), Some(off), Some(n), Some(c)) =
                    (force_fast(m, 0), int_arg_fast(m, 1), int_arg_fast(m, 2), int_arg_fast(m, 3))
                else {
                    return 0;
                };
                let b = heap::untag(m.args[0]);
                let len = bytes_len(m, b);
                let (off, n) = clamp(off, n, len);
                // SAFETY: the range lies inside the array's bytes.
                unsafe { std::ptr::write_bytes(((b + 8) as *mut u8).add(off), c as u8, n) };
                unit(m)
            }
            Self::CopyByteArray => {
                let (Some(_), Some(so), Some(_), Some(dof), Some(n)) = (
                    force_fast(m, 0),
                    int_arg_fast(m, 1),
                    force_fast(m, 2),
                    int_arg_fast(m, 3),
                    int_arg_fast(m, 4),
                ) else {
                    return 0;
                };
                let (src, dst) = (heap::untag(m.args[0]), heap::untag(m.args[2]));
                let n = n.max(0) as usize;
                if (so as usize) + n <= bytes_len(m, src) && (dof as usize) + n <= bytes_len(m, dst) {
                    // SAFETY: both ranges were checked against the arrays' lengths; `copy` allows overlap.
                    unsafe {
                        std::ptr::copy(
                            ((src + 8) as *const u8).add(so as usize),
                            ((dst + 8) as *mut u8).add(dof as usize),
                            n,
                        );
                    }
                }
                unit(m)
            }
            Self::CopyByteArrayToAddr => {
                let (Some(_), Some(so), Some(_), Some(n)) =
                    (force_fast(m, 0), int_arg_fast(m, 1), force_fast(m, 2), int_arg_fast(m, 3))
                else {
                    return 0;
                };
                let src = heap::untag(m.args[0]);
                let dst = raw_addr_forced(m, m.args[2]);
                let n = n.max(0) as usize;
                // SAFETY: the source range is inside the array; the address names writable memory.
                unsafe { std::ptr::copy(((src + 8) as *const u8).add(so as usize), dst, n) };
                unit(m)
            }
            Self::CopyAddrToByteArray => {
                let (Some(_), Some(_), Some(dof), Some(n)) =
                    (force_fast(m, 0), force_fast(m, 1), int_arg_fast(m, 2), int_arg_fast(m, 3))
                else {
                    return 0;
                };
                let src = raw_addr_forced(m, m.args[0]);
                let dst = heap::untag(m.args[1]);
                let n = n.max(0) as usize;
                // SAFETY: caller ensures valid source address and destination range.
                unsafe { std::ptr::copy(src, ((dst + 8) as *mut u8).add(dof as usize), n) };
                unit(m)
            }
            Self::CopyAddrToAddr => {
                let (Some(_), Some(_), Some(n)) = (force_fast(m, 0), force_fast(m, 1), int_arg_fast(m, 2)) else {
                    return 0;
                };
                let src = raw_addr_forced(m, m.args[0]);
                let dst = raw_addr_forced(m, m.args[1]);
                // SAFETY: addresses name live memory of the program; `copy` allows overlap.
                unsafe { std::ptr::copy(src, dst, n.max(0) as usize) };
                unit(m)
            }
            Self::CompareByteArrays => {
                let (Some(_), Some(ao), Some(_), Some(bo), Some(n)) = (
                    force_fast(m, 0),
                    int_arg_fast(m, 1),
                    force_fast(m, 2),
                    int_arg_fast(m, 3),
                    int_arg_fast(m, 4),
                ) else {
                    return 0;
                };
                let (a, b) = (heap::untag(m.args[0]), heap::untag(m.args[2]));
                let n = n.max(0) as usize;
                // SAFETY: the ranges lie in the arrays (the library checks them).
                let (x, y) = unsafe {
                    (
                        std::slice::from_raw_parts(((a + 8) as *const u8).add(ao as usize), n),
                        std::slice::from_raw_parts(((b + 8) as *const u8).add(bo as usize), n),
                    )
                };
                let ord = match x.cmp(y) {
                    std::cmp::Ordering::Less => -1,
                    std::cmp::Ordering::Equal => 0,
                    std::cmp::Ordering::Greater => 1,
                };
                int_value(m, ord)
            }
            Self::ByteArrayContents => {
                let Some(_) = force_fast(m, 0) else { return 0 };
                let p = m.alloc(3);
                // Re-read after `m.alloc` in case a GC moved the array.
                let b = m.args[0];
                m.heap_set(p, heap::header(kind::ADDR, 2, 0));
                m.heap_set(p + 8, b);
                m.heap_set(p + 16, 0);
                heap::tag_ptr(p, 1)
            }
            Self::NullAddr => super::prims::static_null_addr(),
            Self::PlusAddr => {
                let (Some(_), Some(n)) = (force_fast(m, 0), int_arg_fast(m, 1)) else { return 0 };
                let p = m.alloc(3);
                // Re-read after `m.alloc` in case a GC moved `m.args[0]` or its base array.
                let a = m.args[0];
                let base = m.heap_get(a, 1);
                let off = m.heap_get(a, 2) as i64 + n;
                m.heap_set(p, heap::header(kind::ADDR, 2, 0));
                m.heap_set(p + 8, base);
                m.heap_set(p + 16, off as Word);
                heap::tag_ptr(p, 1)
            }
            Self::EqAddr | Self::NeAddr | Self::LtAddr | Self::LeAddr | Self::GtAddr | Self::GeAddr | Self::MinusAddr => {
                let (Some(_), Some(_)) = (force_fast(m, 0), force_fast(m, 1)) else { return 0 };
                let x = raw_addr_forced(m, m.args[0]) as usize;
                let y = raw_addr_forced(m, m.args[1]) as usize;
                let r = match self {
                    Self::EqAddr => (x == y) as i64,
                    Self::NeAddr => (x != y) as i64,
                    Self::LtAddr => (x < y) as i64,
                    Self::LeAddr => (x <= y) as i64,
                    Self::GtAddr => (x > y) as i64,
                    Self::GeAddr => (x >= y) as i64,
                    _ => (x as i64).wrapping_sub(y as i64),
                };
                int_value(m, r)
            }
            Self::Addr2Int => {
                let Some(a) = force_fast(m, 0) else { return 0 };
                int_value(m, raw_addr_forced(m, a) as i64)
            }
            Self::Int2Addr => {
                let Some(n) = int_arg_fast(m, 0) else { return 0 };
                let p = m.alloc(3);
                m.heap_set(p, heap::header(kind::ADDR, 2, 0));
                m.heap_set(p + 8, 0);
                m.heap_set(p + 16, n as Word);
                heap::tag_ptr(p, 1)
            }
            Self::IndexWord8Array | Self::ReadWord8Array => {
                let Some(_) = force_fast(m, 0) else { return 0 };
                let Some(i) = int_arg_fast(m, 1) else { return 0 };
                let b = heap::untag(m.args[0]);
                // SAFETY: index lies within the byte array.
                let byte = unsafe { *((b + 8) as *const u8).offset(i as isize) };
                // `byte` is 0..=255, always a static `SMALL_INTS` cell (zero allocation).
                let v = int_value(m, byte as i64);
                if matches!(self, Self::ReadWord8Array) { state_pair(m, v) } else { v }
            }
            Self::WriteWord8Array => {
                let Some(_) = force_fast(m, 0) else { return 0 };
                let Some(i) = int_arg_fast(m, 1) else { return 0 };
                let Some(v) = int_arg_fast(m, 2) else { return 0 };
                let b = heap::untag(m.args[0]);
                // SAFETY: index lies within the byte array.
                unsafe { *((b + 8) as *mut u8).offset(i as isize) = v as u8 };
                unit(m)
            }
            Self::IndexWord16Array | Self::ReadWord16Array => {
                let Some(_) = force_fast(m, 0) else { return 0 };
                let Some(i) = int_arg_fast(m, 1) else { return 0 };
                let b = heap::untag(m.args[0]);
                // SAFETY: index lies within the byte array.
                let val = unsafe { (((b + 8) as *const u8).offset((i * 2) as isize) as *const u16).read_unaligned() } as i64;
                if matches!(self, Self::ReadWord16Array) {
                    m.reserve(5);
                    let v = int_value(m, val);
                    state_pair(m, v)
                } else {
                    int_value(m, val)
                }
            }
            Self::WriteWord16Array => {
                let Some(_) = force_fast(m, 0) else { return 0 };
                let Some(i) = int_arg_fast(m, 1) else { return 0 };
                let Some(v) = int_arg_fast(m, 2) else { return 0 };
                let b = heap::untag(m.args[0]);
                // SAFETY: index lies within the byte array.
                unsafe { (((b + 8) as *mut u8).offset((i * 2) as isize) as *mut u16).write_unaligned(v as u16) };
                unit(m)
            }
            Self::IndexWord32Array | Self::ReadWord32Array => {
                let Some(_) = force_fast(m, 0) else { return 0 };
                let Some(i) = int_arg_fast(m, 1) else { return 0 };
                let b = heap::untag(m.args[0]);
                // SAFETY: index lies within the byte array.
                let val = unsafe { (((b + 8) as *const u8).offset((i * 4) as isize) as *const u32).read_unaligned() } as i64;
                if matches!(self, Self::ReadWord32Array) {
                    m.reserve(5);
                    let v = int_value(m, val);
                    state_pair(m, v)
                } else {
                    int_value(m, val)
                }
            }
            Self::WriteWord32Array => {
                let Some(_) = force_fast(m, 0) else { return 0 };
                let Some(i) = int_arg_fast(m, 1) else { return 0 };
                let Some(v) = int_arg_fast(m, 2) else { return 0 };
                let b = heap::untag(m.args[0]);
                // SAFETY: index lies within the byte array.
                unsafe { (((b + 8) as *mut u8).offset((i * 4) as isize) as *mut u32).write_unaligned(v as u32) };
                unit(m)
            }
            Self::IndexWordArray | Self::ReadWordArray | Self::IndexIntArray | Self::ReadIntArray => {
                let Some(_) = force_fast(m, 0) else { return 0 };
                let Some(i) = int_arg_fast(m, 1) else { return 0 };
                let b = heap::untag(m.args[0]);
                // SAFETY: index lies within the byte array.
                let val = unsafe { (((b + 8) as *const u8).offset((i * 8) as isize) as *const i64).read_unaligned() };
                if matches!(self, Self::ReadWordArray | Self::ReadIntArray) {
                    m.reserve(5);
                    let v = int_value(m, val);
                    state_pair(m, v)
                } else {
                    int_value(m, val)
                }
            }
            Self::WriteWordArray | Self::WriteIntArray => {
                let Some(_) = force_fast(m, 0) else { return 0 };
                let Some(i) = int_arg_fast(m, 1) else { return 0 };
                let Some(v) = int_arg_fast(m, 2) else { return 0 };
                let b = heap::untag(m.args[0]);
                // SAFETY: index lies within the byte array.
                unsafe { (((b + 8) as *mut u8).offset((i * 8) as isize) as *mut i64).write_unaligned(v) };
                unit(m)
            }
            Self::IndexCharArray | Self::ReadCharArray => {
                let Some(_) = force_fast(m, 0) else { return 0 };
                let Some(i) = int_arg_fast(m, 1) else { return 0 };
                let b = heap::untag(m.args[0]);
                // SAFETY: index lies within the byte array.
                let byte = unsafe { *((b + 8) as *const u8).offset(i as isize) };
                // `byte` is 0..=255, always a static `CHARLIKE` cell (zero allocation).
                let v = super::prims::char_code_value(m, byte as u32);
                if matches!(self, Self::ReadCharArray) { state_pair(m, v) } else { v }
            }
            Self::WriteCharArray => {
                let Some(_) = force_fast(m, 0) else { return 0 };
                let Some(i) = int_arg_fast(m, 1) else { return 0 };
                let Some(v) = int_arg_fast(m, 2) else { return 0 };
                let b = heap::untag(m.args[0]);
                // SAFETY: index lies within the byte array.
                unsafe { *((b + 8) as *mut u8).offset(i as isize) = v as u8 };
                unit(m)
            }
            Self::IndexWideCharArray | Self::ReadWideCharArray => {
                let Some(_) = force_fast(m, 0) else { return 0 };
                let Some(i) = int_arg_fast(m, 1) else { return 0 };
                let b = heap::untag(m.args[0]);
                // SAFETY: index lies within the byte array.
                let ch = unsafe { (((b + 8) as *const u8).offset((i * 4) as isize) as *const u32).read_unaligned() };
                if matches!(self, Self::ReadWideCharArray) {
                    m.reserve(5);
                    let v = super::prims::char_code_value(m, ch);
                    state_pair(m, v)
                } else {
                    super::prims::char_code_value(m, ch)
                }
            }
            Self::WriteWideCharArray => {
                let Some(_) = force_fast(m, 0) else { return 0 };
                let Some(i) = int_arg_fast(m, 1) else { return 0 };
                let Some(v) = int_arg_fast(m, 2) else { return 0 };
                let b = heap::untag(m.args[0]);
                // SAFETY: index lies within the byte array.
                unsafe { (((b + 8) as *mut u8).offset((i * 4) as isize) as *mut u32).write_unaligned(v as u32) };
                unit(m)
            }
            Self::IndexDoubleArray | Self::ReadDoubleArray => {
                let Some(_) = force_fast(m, 0) else { return 0 };
                let Some(i) = int_arg_fast(m, 1) else { return 0 };
                let b = heap::untag(m.args[0]);
                // SAFETY: index lies within the byte array.
                let bits = unsafe { (((b + 8) as *const u8).offset((i * 8) as isize) as *const u64).read_unaligned() };
                if matches!(self, Self::ReadDoubleArray) {
                    m.reserve(5);
                    let v = super::prims_num::double_value(m, f64::from_bits(bits));
                    state_pair(m, v)
                } else {
                    super::prims_num::double_value(m, f64::from_bits(bits))
                }
            }
            Self::WriteDoubleArray => {
                let Some(_) = force_fast(m, 0) else { return 0 };
                let Some(i) = int_arg_fast(m, 1) else { return 0 };
                let Some(v) = force_fast(m, 2) else { return 0 };
                let b = heap::untag(m.args[0]);
                let bits = m.heap_get(v, 1);
                // SAFETY: index lies within the byte array.
                unsafe { (((b + 8) as *mut u8).offset((i * 8) as isize) as *mut u64).write_unaligned(bits) };
                unit(m)
            }
            Self::IndexWord8OffAddr | Self::ReadWord8OffAddr => {
                let Some(_) = force_fast(m, 0) else { return 0 };
                let Some(i) = int_arg_fast(m, 1) else { return 0 };
                let p = raw_addr_forced(m, m.args[0]);
                // SAFETY: caller ensures valid memory at offset `i`.
                let byte = unsafe { *p.offset(i as isize) };
                let v = int_value(m, byte as i64);
                if matches!(self, Self::ReadWord8OffAddr) { state_pair(m, v) } else { v }
            }
            Self::WriteWord8OffAddr => {
                let Some(_) = force_fast(m, 0) else { return 0 };
                let Some(i) = int_arg_fast(m, 1) else { return 0 };
                let Some(v) = int_arg_fast(m, 2) else { return 0 };
                let p = raw_addr_forced(m, m.args[0]);
                // SAFETY: caller ensures valid memory at offset `i`.
                unsafe { *p.offset(i as isize) = v as u8 };
                unit(m)
            }
            Self::IndexCharOffAddr | Self::ReadCharOffAddr => {
                let Some(_) = force_fast(m, 0) else { return 0 };
                let Some(i) = int_arg_fast(m, 1) else { return 0 };
                let p = raw_addr_forced(m, m.args[0]);
                // SAFETY: caller ensures valid memory at offset `i`.
                let byte = unsafe { *p.offset(i as isize) };
                let v = super::prims::char_code_value(m, byte as u32);
                if matches!(self, Self::ReadCharOffAddr) { state_pair(m, v) } else { v }
            }
            Self::WriteCharOffAddr => {
                let Some(_) = force_fast(m, 0) else { return 0 };
                let Some(i) = int_arg_fast(m, 1) else { return 0 };
                let Some(v) = int_arg_fast(m, 2) else { return 0 };
                let p = raw_addr_forced(m, m.args[0]);
                // SAFETY: caller ensures valid memory at offset `i`.
                unsafe { *p.offset(i as isize) = v as u8 };
                unit(m)
            }
            Self::IndexWord16OffAddr | Self::ReadWord16OffAddr => {
                let Some(_) = force_fast(m, 0) else { return 0 };
                let Some(i) = int_arg_fast(m, 1) else { return 0 };
                let p = raw_addr_forced(m, m.args[0]);
                // SAFETY: caller ensures valid memory at element offset `i`.
                let val = unsafe { (p.offset((i * 2) as isize) as *const u16).read_unaligned() } as i64;
                if matches!(self, Self::ReadWord16OffAddr) {
                    m.reserve(5);
                    let v = int_value(m, val);
                    state_pair(m, v)
                } else {
                    int_value(m, val)
                }
            }
            Self::WriteWord16OffAddr => {
                let Some(_) = force_fast(m, 0) else { return 0 };
                let Some(i) = int_arg_fast(m, 1) else { return 0 };
                let Some(v) = int_arg_fast(m, 2) else { return 0 };
                let p = raw_addr_forced(m, m.args[0]);
                // SAFETY: caller ensures valid memory at element offset `i`.
                unsafe { (p.offset((i * 2) as isize) as *mut u16).write_unaligned(v as u16) };
                unit(m)
            }
            Self::IndexIntOffAddr | Self::ReadIntOffAddr | Self::IndexWordOffAddr | Self::ReadWordOffAddr => {
                let Some(_) = force_fast(m, 0) else { return 0 };
                let Some(i) = int_arg_fast(m, 1) else { return 0 };
                let p = raw_addr_forced(m, m.args[0]);
                // SAFETY: caller ensures valid memory at element offset `i`.
                let val = unsafe { (p.offset((i * 8) as isize) as *const i64).read_unaligned() };
                if matches!(self, Self::ReadIntOffAddr | Self::ReadWordOffAddr) {
                    m.reserve(5);
                    let v = int_value(m, val);
                    state_pair(m, v)
                } else {
                    int_value(m, val)
                }
            }
            Self::WriteIntOffAddr | Self::WriteWordOffAddr => {
                let Some(_) = force_fast(m, 0) else { return 0 };
                let Some(i) = int_arg_fast(m, 1) else { return 0 };
                let Some(v) = int_arg_fast(m, 2) else { return 0 };
                let p = raw_addr_forced(m, m.args[0]);
                // SAFETY: caller ensures valid memory at element offset `i`.
                unsafe { (p.offset((i * 8) as isize) as *mut i64).write_unaligned(v) };
                unit(m)
            }
            Self::IndexWideCharOffAddr | Self::ReadWideCharOffAddr => {
                let Some(_) = force_fast(m, 0) else { return 0 };
                let Some(i) = int_arg_fast(m, 1) else { return 0 };
                let p = raw_addr_forced(m, m.args[0]);
                // SAFETY: caller ensures valid memory at element offset `i`.
                let ch = unsafe { (p.offset((i * 4) as isize) as *const u32).read_unaligned() };
                if matches!(self, Self::ReadWideCharOffAddr) {
                    m.reserve(5);
                    let v = super::prims::char_code_value(m, ch);
                    state_pair(m, v)
                } else {
                    super::prims::char_code_value(m, ch)
                }
            }
            Self::WriteWideCharOffAddr => {
                let Some(_) = force_fast(m, 0) else { return 0 };
                let Some(i) = int_arg_fast(m, 1) else { return 0 };
                let Some(v) = int_arg_fast(m, 2) else { return 0 };
                let p = raw_addr_forced(m, m.args[0]);
                // SAFETY: caller ensures valid memory at element offset `i`.
                unsafe { (p.offset((i * 4) as isize) as *mut u32).write_unaligned(v as u32) };
                unit(m)
            }
            Self::IndexAddrOffAddr | Self::ReadAddrOffAddr => {
                let Some(_) = force_fast(m, 0) else { return 0 };
                let Some(i) = int_arg_fast(m, 1) else { return 0 };
                let p = raw_addr_forced(m, m.args[0]);
                // SAFETY: caller ensures valid memory at element offset `i`.
                let bits = unsafe { (p.offset((i * 8) as isize) as *const Word).read_unaligned() };
                if matches!(self, Self::ReadAddrOffAddr) {
                    m.reserve(6);
                    let a = m.alloc(3);
                    m.heap_set(a, heap::header(kind::ADDR, 2, 0));
                    m.heap_set(a + 8, 0);
                    m.heap_set(a + 16, bits);
                    state_pair(m, heap::tag_ptr(a, 1))
                } else {
                    let a = m.alloc(3);
                    m.heap_set(a, heap::header(kind::ADDR, 2, 0));
                    m.heap_set(a + 8, 0);
                    m.heap_set(a + 16, bits);
                    heap::tag_ptr(a, 1)
                }
            }
            Self::WriteAddrOffAddr => {
                let Some(_) = force_fast(m, 0) else { return 0 };
                let Some(i) = int_arg_fast(m, 1) else { return 0 };
                let Some(v) = force_fast(m, 2) else { return 0 };
                let p = raw_addr_forced(m, m.args[0]);
                let bits = if heap::kind_of(m.heap_get(v, 0)) == kind::ADDR {
                    raw_addr_forced(m, v) as Word
                } else {
                    m.heap_get(v, 1)
                };
                // SAFETY: caller ensures valid memory at element offset `i`.
                unsafe { (p.offset((i * 8) as isize) as *mut Word).write_unaligned(bits) };
                unit(m)
            }
            Self::SizeofArray => {
                let Some(a) = force_fast(m, 0) else { return 0 };
                let n = heap::size_of(m.heap_get(a, 0)) as i64;
                int_value(m, n)
            }
            Self::GetSizeofSmallMutableArray => {
                let Some(a) = force_fast(m, 0) else { return 0 };
                let n = heap::size_of(m.heap_get(a, 0)) as i64;
                m.reserve(5);
                let v = int_value(m, n);
                state_pair(m, v)
            }
            Self::SizeofByteArray => {
                let Some(b) = force_fast(m, 0) else { return 0 };
                let n = (m.heap_get(b, 0) >> 32) as i64;
                int_value(m, n)
            }
            Self::GetSizeofMutableByteArray => {
                let Some(b) = force_fast(m, 0) else { return 0 };
                let n = (m.heap_get(b, 0) >> 32) as i64;
                m.reserve(5);
                let v = int_value(m, n);
                state_pair(m, v)
            }
            Self::UnsafeFreezeThaw => {
                let Some(a) = force_fast(m, 0) else { return 0 };
                state_pair_rooted(m, a)
            }
            Self::Seq => {
                let Some(v) = force_fast(m, 0) else { return 0 };
                state_pair_rooted(m, v)
            }
        }
    }
}

/// Runs a memory primitive, if `name` is one.
pub fn run(m: &mut Machine, name: &str) -> Option<Word> {
    let r = match name {
        "newMutVar#" => {
            let v = m.args[0];
            let r = m.alloc(2);
            m.heap_set(r, heap::header(kind::REF, 1, 0));
            m.heap_set(r + 8, v);
            state_pair(m, heap::tag_ptr(r, 1))
        }
        "readMutVar#" => {
            let Some(r) = force_arg(m, 0) else { return Some(0) };
            let v = if super::smp::is_active() { m.heap_get_acquire(r, 1) } else { m.heap_get(r, 1) };
            state_pair(m, v)
        }
        "writeMutVar#" => {
            let Some(r) = force_arg(m, 0) else { return Some(0) };
            let v = m.args[1];
            if super::smp::is_active() {
                m.heap_write_release(r, 1, v);
            } else {
                m.heap_write(r, 1, v);
            }
            unit(m)
        }
        "atomicModifyMutVar2#" => {
            // f applied to the old contents; the contents become the pair's first component.
            let Some(_) = force_arg(m, 0) else { return Some(0) };
            let r = m.args[0];
            let old = m.heap_get(r, 1);
            m.args[2] = old;
            let f = m.args[1];
            let Some(res) = m.apply_nested(f, &[old]) else { return Some(0) };
            // The collector may have moved everything, and the answer's allocation may collect
            // again: `res` is rooted, the room reserved, and the roots read again.
            m.args[3] = res;
            m.reserve(8);
            let (r, old, res) = (m.args[0], m.args[2], m.args[3]);
            let new_contents = m.heap_get(res, 1);
            m.heap_write(r, 1, new_contents);
            con_value(m, "Builtin.(,,)", 3, &[0, old, res])
        }
        "atomicModifyMutVar_#" => {
            // The contents become `f old`; the answer is (# s, old, new #).
            let Some(_) = force_arg(m, 0) else { return Some(0) };
            let r = m.args[0];
            let old = m.heap_get(r, 1);
            m.args[2] = old;
            let f = m.args[1];
            let Some(new) = m.apply_nested(f, &[old]) else { return Some(0) };
            m.args[3] = new;
            m.reserve(8);
            let (r, old, new) = (m.args[0], m.args[2], m.args[3]);
            m.heap_write(r, 1, new);
            con_value(m, "Builtin.(,,)", 3, &[0, old, new])
        }
        "newArray#" => {
            let Some(n) = int_arg(m, 0) else { return Some(0) };
            let n = n.max(0) as usize;
            m.reserve_object(1 + n, 4);
            let init = m.args[1];
            let may_young = n > 0 && init.wrapping_sub(m.nursery_lo) < m.nursery_len;
            let a = m.alloc_object(1 + n, may_young);
            let init = m.args[1];
            m.heap_set(a, heap::header(kind::ARRAY, n as u32, 0));
            for i in 0..n {
                m.heap_set(a + 8 + 8 * i as Word, init);
            }
            state_pair(m, heap::tag_ptr(a, 1))
        }
        "readArray#" => {
            let (Some(_), Some(i)) = (force_arg(m, 0), int_arg(m, 1)) else { return Some(0) };
            let a = m.args[0];
            let v = m.heap_get(a, 1 + i as usize);
            state_pair(m, v)
        }
        "writeArray#" => {
            let (Some(_), Some(i)) = (force_arg(m, 0), int_arg(m, 1)) else { return Some(0) };
            let a = m.args[0];
            let v = m.args[2];
            m.heap_write(a, 1 + i as usize, v);
            unit(m)
        }
        "indexArray#" => {
            let (Some(_), Some(i)) = (force_arg(m, 0), int_arg(m, 1)) else { return Some(0) };
            let a = m.args[0];
            m.heap_get(a, 1 + i as usize)
        }
        "sizeofArray#" | "sizeofMutableArray#" => {
            let Some(a) = force_arg(m, 0) else { return Some(0) };
            let n = heap::size_of(m.heap_get(a, 0)) as i64;
            int_value(m, n)
        }
        "getSizeofSmallMutableArray#" => {
            let Some(a) = force_arg(m, 0) else { return Some(0) };
            let n = heap::size_of(m.heap_get(a, 0)) as i64;
            let v = int_value(m, n);
            state_pair(m, v)
        }
        // The array's header is given the smaller size, and the words it gives up become a filler
        // (a byte array, or a zero word for a single one), so that walks of the heap from object
        // to object (the censuses) stay in step.
        "shrinkSmallMutableArray#" => {
            let (Some(_), Some(n)) = (force_arg(m, 0), int_arg(m, 1)) else { return Some(0) };
            let a = heap::untag(m.args[0]);
            let h = m.heap_get(a, 0);
            let n = (n.max(0) as u32).min(heap::size_of(h));
            let shrunk = heap::header(heap::kind_of(h), n, heap::aux_of(h));
            m.heap_set(a, shrunk);
            let (old, new) = (heap::total_words(h), heap::total_words(shrunk));
            if old > new {
                let tail = old - new;
                let filler = if tail >= 2 { heap::header(kind::BYTES, (tail - 1) as u32, ((tail - 1) * 8) as u32) } else { 0 };
                m.heap_set(a + (new as Word) * 8, filler);
            }
            unit(m)
        }
        "unsafeFreezeArray#" | "unsafeThawArray#" | "unsafeFreezeByteArray#" | "unsafeThawByteArray#" => {
            let Some(a) = force_arg(m, 0) else { return Some(0) };
            state_pair(m, a)
        }
        // Pinned arrays are allocated where they never move, and so are large unpinned ones (as
        // GHC never moves a large object), though they do not report themselves pinned.
        "newPinnedByteArray#" | "newAlignedPinnedByteArray#" => {
            let Some(n) = int_arg(m, 0) else { return Some(0) };
            let align = if name == "newAlignedPinnedByteArray#" { int_arg(m, 1)?.max(1) as usize } else { 16 };
            let b = m.alloc_pinned_bytes(n.max(0) as usize, align, true);
            state_pair(m, b)
        }
        "newByteArray#" => {
            let Some(n) = int_arg(m, 0) else { return Some(0) };
            let b = new_byte_array(m, n.max(0) as usize);
            state_pair(m, b)
        }
        "sizeofByteArray#" | "sizeofMutableByteArray#" | "getSizeofMutableByteArray#" => {
            let Some(b) = force_arg(m, 0) else { return Some(0) };
            let n = m.heap_get(b, 0) >> 32;
            let v = int_value(m, n as i64);
            if name == "getSizeofMutableByteArray#" { state_pair(m, v) } else { v }
        }
        "byteArrayContents#" | "mutableByteArrayContents#" => {
            let Some(_) = force_arg(m, 0) else { return Some(0) };
            let p = m.alloc(3);
            let b = m.args[0];
            m.heap_set(p, heap::header(kind::ADDR, 2, 0));
            m.heap_set(p + 8, b);
            m.heap_set(p + 16, 0);
            heap::tag_ptr(p, 1)
        }
        "nullAddr#" => {
            let p = m.alloc(3);
            m.heap_set(p, heap::header(kind::ADDR, 2, 0));
            m.heap_set(p + 8, 0);
            m.heap_set(p + 16, 0);
            heap::tag_ptr(p, 1)
        }
        "plusAddr#" => {
            let (Some(_), Some(n)) = (force_arg(m, 0), int_arg(m, 1)) else { return Some(0) };
            let a = m.args[0];
            let base = m.heap_get(a, 1);
            let off = m.heap_get(a, 2) as i64 + n;
            let p = m.alloc(3);
            m.heap_set(p, heap::header(kind::ADDR, 2, 0));
            m.heap_set(p + 8, base);
            m.heap_set(p + 16, off as Word);
            heap::tag_ptr(p, 1)
        }
        // Addresses compare (and subtract) as machine addresses, however they were made.
        "eqAddr#" | "minusAddr#" => {
            let (Some(x), Some(y)) = (addr_ptr(m, 0), addr_ptr(m, 1)) else { return Some(0) };
            let (x, y) = (x as i64, y as i64);
            int_value(m, if name == "eqAddr#" { (x == y) as i64 } else { x - y })
        }
        // An address as an integer is its machine address (stable for pinned arrays, as in GHC),
        // and an integer as an address is a raw machine address.
        "addr2Int#" => {
            let Some(x) = addr_ptr(m, 0) else { return Some(0) };
            int_value(m, x as i64)
        }
        "int2Addr#" => {
            let Some(n) = int_arg(m, 0) else { return Some(0) };
            let p = m.alloc(3);
            m.heap_set(p, heap::header(kind::ADDR, 2, 0));
            m.heap_set(p + 8, 0);
            m.heap_set(p + 16, n as Word);
            heap::tag_ptr(p, 1)
        }
        "setByteArray#" => {
            // setByteArray# arr off n c
            let (Some(_), Some(off), Some(n), Some(c)) = (force_arg(m, 0), int_arg(m, 1), int_arg(m, 2), int_arg(m, 3)) else { return Some(0) };
            let b = heap::untag(m.args[0]);
            let len = bytes_len(m, b);
            let (off, n) = clamp(off, n, len);
            // SAFETY: the range lies inside the array's bytes.
            unsafe { std::ptr::write_bytes(((b + 8) as *mut u8).add(off), c as u8, n) };
            unit(m)
        }
        "copyByteArray#" | "copyMutableByteArray#" | "copyMutableByteArrayNonOverlapping#" => {
            // copy src srcOff dst dstOff n
            let (Some(_), Some(so), Some(_), Some(dof), Some(n)) =
                (force_arg(m, 0), int_arg(m, 1), force_arg(m, 2), int_arg(m, 3), int_arg(m, 4))
            else {
                return Some(0);
            };
            let (src, dst) = (heap::untag(m.args[0]), heap::untag(m.args[2]));
            let n = n.max(0) as usize;
            if (so as usize) + n <= bytes_len(m, src) && (dof as usize) + n <= bytes_len(m, dst) {
                // SAFETY: both ranges were checked against the arrays' lengths; `copy` allows overlap.
                unsafe { std::ptr::copy(((src + 8) as *const u8).add(so as usize), ((dst + 8) as *mut u8).add(dof as usize), n) };
            }
            unit(m)
        }
        "copyByteArrayToAddr#" | "copyMutableByteArrayToAddr#" => {
            // copy src srcOff addr n
            let (Some(_), Some(so), Some(n)) = (force_arg(m, 0), int_arg(m, 1), int_arg(m, 3)) else { return Some(0) };
            let Some(dst) = addr_ptr(m, 2) else { return Some(0) };
            let src = heap::untag(m.args[0]);
            let n = n.max(0) as usize;
            // SAFETY: the source range is inside the array; the address names writable memory of the program.
            unsafe { std::ptr::copy(((src + 8) as *const u8).add(so as usize), dst, n) };
            unit(m)
        }
        "copyAddrToAddr#" | "copyAddrToAddrNonOverlapping#" => {
            let Some(n) = int_arg(m, 2) else { return Some(0) };
            let (Some(src), Some(dst)) = (addr_ptr(m, 0), addr_ptr(m, 1)) else { return Some(0) };
            // SAFETY: the addresses name memory of the program; `copy` allows overlap.
            unsafe { std::ptr::copy(src, dst, n.max(0) as usize) };
            unit(m)
        }
        "setAddrRange#" => {
            let (Some(n), Some(c)) = (int_arg(m, 1), int_arg(m, 2)) else { return Some(0) };
            let Some(dst) = addr_ptr(m, 0) else { return Some(0) };
            // SAFETY: as above.
            unsafe { std::ptr::write_bytes(dst, c as u8, n.max(0) as usize) };
            unit(m)
        }
        "ltAddr#" | "leAddr#" | "gtAddr#" | "geAddr#" | "neAddr#" => {
            let (Some(x), Some(y)) = (addr_ptr(m, 0), addr_ptr(m, 1)) else { return Some(0) };
            let (x, y) = (x as usize, y as usize);
            let r = match name {
                "ltAddr#" => x < y,
                "leAddr#" => x <= y,
                "gtAddr#" => x > y,
                "geAddr#" => x >= y,
                _ => x != y,
            };
            int_value(m, r as i64)
        }
        "copyAddrToByteArray#" => {
            // copy addr dst dstOff n
            let (Some(_), Some(dof), Some(n)) = (force_arg(m, 1), int_arg(m, 2), int_arg(m, 3)) else { return Some(0) };
            let Some(src) = addr_ptr(m, 0) else { return Some(0) };
            let dst = heap::untag(m.args[1]);
            let n = n.max(0) as usize;
            // SAFETY: as above.
            unsafe { std::ptr::copy(src, ((dst + 8) as *mut u8).add(dof as usize), n) };
            unit(m)
        }
        "compareByteArrays#" => {
            // compareByteArrays# a aOff b bOff n
            let (Some(_), Some(ao), Some(_), Some(bo), Some(n)) =
                (force_arg(m, 0), int_arg(m, 1), force_arg(m, 2), int_arg(m, 3), int_arg(m, 4))
            else {
                return Some(0);
            };
            let (a, b) = (heap::untag(m.args[0]), heap::untag(m.args[2]));
            let n = n.max(0) as usize;
            // SAFETY: the ranges lie in the arrays (the library checks them).
            let (x, y) = unsafe {
                (
                    std::slice::from_raw_parts(((a + 8) as *const u8).add(ao as usize), n),
                    std::slice::from_raw_parts(((b + 8) as *const u8).add(bo as usize), n),
                )
            };
            let ord = match x.cmp(y) {
                std::cmp::Ordering::Less => -1,
                std::cmp::Ordering::Equal => 0,
                std::cmp::Ordering::Greater => 1,
            };
            int_value(m, ord)
        }
        "shrinkMutableByteArray#" => {
            let (Some(_), Some(n)) = (force_arg(m, 0), int_arg(m, 1)) else { return Some(0) };
            let b = m.args[0];
            let h = m.heap_get(b, 0);
            let n = (n.max(0) as usize).min(bytes_len(m, b));
            m.heap_set(b, heap::header(kind::BYTES, heap::size_of(h), n as u32));
            unit(m)
        }
        // As GHC does: a shrinking array shrinks in place (and stays pinned or not); a growing
        // one is copied into a new array, unpinned as `newByteArray#` makes it.
        "resizeMutableByteArray#" => {
            let (Some(_), Some(n)) = (force_arg(m, 0), int_arg(m, 1)) else { return Some(0) };
            let n = n.max(0) as usize;
            let b = m.args[0];
            if n <= bytes_len(m, b) {
                let h = m.heap_get(b, 0);
                m.heap_set(b, heap::header(kind::BYTES, heap::size_of(h), n as u32));
                return Some(state_pair(m, b));
            }
            // Room for the array (unless it is large) and the answer's pair after it.
            m.reserve(if n as i64 >= LARGE_BYTES { 4 } else { 1 + n.div_ceil(8) + 4 });
            let nb = new_byte_array(m, n);
            let old = heap::untag(m.args[0]);
            let k = n.min(bytes_len(m, old));
            // SAFETY: both ranges are inside their arrays.
            unsafe { std::ptr::copy_nonoverlapping((old + 8) as *const u8, (heap::untag(nb) + 8) as *mut u8, k) };
            state_pair(m, nb)
        }
        "isByteArrayPinned#" | "isMutableByteArrayPinned#" => {
            let Some(b) = force_arg(m, 0) else { return Some(0) };
            let pinned = if super::smp::is_active() {
                super::smp::is_pinned(heap::untag(b))
            } else {
                m.heap.is_pinned(heap::untag(b))
            };
            int_value(m, pinned as i64)
        }
        "copyArray#" | "copyMutableArray#" => {
            let (Some(_), Some(so), Some(_), Some(dof), Some(n)) =
                (force_arg(m, 0), int_arg(m, 1), force_arg(m, 2), int_arg(m, 3), int_arg(m, 4))
            else {
                return Some(0);
            };
            let (src, dst) = (heap::untag(m.args[0]), heap::untag(m.args[2]));
            let count = n.max(0) as usize;
            let so = so as usize;
            let dof = dof as usize;
            if count > 0 {
                let dst_old = dst.wrapping_sub(m.nursery_lo) >= m.nursery_len;
                let mut saw_young = false;
                if src == dst && dof > so {
                    for i in (0..count).rev() {
                        let v = m.heap_get(src, 1 + so + i);
                        // SAFETY: caller ensures indices lie within `dst`.
                        unsafe { *((dst as *mut Word).add(1 + dof + i)) = v };
                        if dst_old && v.wrapping_sub(m.nursery_lo) < m.nursery_len {
                            saw_young = true;
                        }
                    }
                } else {
                    for i in 0..count {
                        let v = m.heap_get(src, 1 + so + i);
                        // SAFETY: caller ensures indices lie within `dst`.
                        unsafe { *((dst as *mut Word).add(1 + dof + i)) = v };
                        if dst_old && v.wrapping_sub(m.nursery_lo) < m.nursery_len {
                            saw_young = true;
                        }
                    }
                }
                if saw_young {
                    m.remember(dst);
                }
            }
            unit(m)
        }
        "freezeArray#" | "thawArray#" | "cloneArray#" | "cloneMutableArray#" => {
            let (Some(_), Some(off), Some(n)) = (force_arg(m, 0), int_arg(m, 1), int_arg(m, 2)) else { return Some(0) };
            let n = n.max(0) as usize;
            m.reserve_object(1 + n, 4);
            let a = m.alloc_object(1 + n, false);
            m.heap_set(a, heap::header(kind::ARRAY, n as u32, 0));
            let src = m.args[0];
            for i in 0..n {
                let v = m.heap_get(src, 1 + off as usize + i);
                m.heap_write(a, 1 + i as usize, v);
            }
            let a = heap::tag_ptr(a, 1);
            if name.starts_with("clone") && name != "cloneMutableArray#" { a } else { state_pair(m, a) }
        }
        "eqStablePtr#" => {
            let (Some(x), Some(y)) = (addr_ptr(m, 0), addr_ptr(m, 1)) else { return Some(0) };
            int_value(m, (x == y) as i64)
        }
        "seq#" => {
            // Forcing runs Haskell code, which may use up the reserved room.
            let Some(v) = force_arg(m, 0) else { return Some(0) };
            state_pair_rooted(m, v)
        }
        _ => return atomic_access(m, name).or_else(|| element_access(m, name)),
    };
    Some(r)
}

/// A new zeroed byte array of `n` bytes (not pinned): a large one never moves, as GHC never
/// moves a large object. The caller has reserved room for what it allocates after it.
fn new_byte_array(m: &mut Machine, n: usize) -> Word {
    if n as i64 >= LARGE_BYTES {
        return m.alloc_pinned_bytes(n, 16, false);
    }
    let words = n.div_ceil(8);
    let b = m.alloc(1 + words);
    m.heap_set(b, heap::header(kind::BYTES, words as u32, n as u32));
    for i in 0..words {
        m.heap_set(b + 8 + 8 * i as Word, 0);
    }
    heap::tag_ptr(b, 1)
}

/// The length in bytes of a byte array object.
fn bytes_len(m: &Machine, b: Word) -> usize {
    (m.heap_get(b, 0) >> 32) as usize
}

/// An offset and count clamped to a length.
fn clamp(off: i64, n: i64, len: usize) -> (usize, usize) {
    let off = (off.max(0) as usize).min(len);
    (off, (n.max(0) as usize).min(len - off))
}

/// The machine address an `Addr#` (or coerced `StablePtr#`) argument names: a byte array's data
/// plus an offset, a raw address (an ADDR object without an array), or a raw word (INT).
fn addr_ptr(m: &mut Machine, k: usize) -> Option<*mut u8> {
    let a = force_arg(m, k)?;
    Some(raw_addr_forced(m, a))
}

/// The element types of byte arrays and addresses: the name, the width in bytes, the kind.
fn element(name: &str) -> Option<(usize, &'static str)> {
    Some(match name {
        "Char" => (1, "char8"),
        "WideChar" => (4, "char32"),
        "Int" | "Int64" => (8, "int"),
        "Int8" => (1, "int"),
        "Int16" => (2, "int"),
        "Int32" => (4, "int"),
        "Word" | "Word64" => (8, "word"),
        "Word8" => (1, "word"),
        "Word16" => (2, "word"),
        "Word32" => (4, "word"),
        "Double" => (8, "double"),
        "Float" => (4, "float"),
        "Addr" | "StablePtr" => (8, "addr"),
        _ => return None,
    })
}

/// The atomic operations on byte arrays, addresses and arrays. Threads switch only between
/// primitives, so each is a plain read and write.
fn atomic_access(m: &mut Machine, name: &str) -> Option<Word> {
    // The raw address of argument 0: a byte array's element `i` (of `width` bytes) or an address.
    fn place(m: &mut Machine, indexed: bool, width: usize) -> Option<*mut u8> {
        let i = if indexed { int_arg(m, 1)? } else { 0 };
        force_arg(m, 0)?;
        if indexed {
            return Some((heap::untag(m.args[0]) + 8 + (i * width as i64) as Word) as *mut u8);
        }
        let (b, o) = (heap::untag(m.heap_get(m.args[0], 1)), m.heap_get(m.args[0], 2) as i64);
        Some(if b == 0 { o as *mut u8 } else { (b as i64 + 8 + o) as *mut u8 })
    }
    fn load(p: *mut u8, width: usize) -> u64 {
        let mut buf = [0u8; 8];
        // SAFETY: the element lies within live memory the program addresses.
        unsafe { std::ptr::copy_nonoverlapping(p, buf.as_mut_ptr(), width) };
        u64::from_le_bytes(buf)
    }
    fn store(p: *mut u8, width: usize, v: u64) {
        // SAFETY: as for `load`.
        unsafe { std::ptr::copy_nonoverlapping(v.to_le_bytes().as_ptr(), p, width) };
    }
    fn mask(width: usize, v: u64) -> u64 {
        if width == 8 { v } else { v & ((1u64 << (8 * width)) - 1) }
    }
    // `fetch<Op>IntArray# a i v` and `fetch<Op>WordAddr# p v`: the old value.
    let fetch = name.strip_prefix("fetch").and_then(|r| {
        r.strip_suffix("IntArray#").map(|op| (op, true)).or_else(|| r.strip_suffix("WordAddr#").map(|op| (op, false)))
    });
    if let Some((op, indexed)) = fetch {
        // The numbers first: forcing one may collect, which would move the array.
        let v = int_arg(m, if indexed { 2 } else { 1 })? as u64;
        let p = place(m, indexed, 8)?;
        let old = load(p, 8);
        let new = match op {
            "Add" => old.wrapping_add(v),
            "Sub" => old.wrapping_sub(v),
            "And" => old & v,
            "Nand" => !(old & v),
            "Or" => old | v,
            "Xor" => old ^ v,
            _ => return None,
        };
        store(p, 8, new);
        let r = int_value(m, old as i64);
        return Some(state_pair(m, r));
    }
    // Compare and swap on bytes: the value before.
    let cas = match name {
        "casIntArray#" | "casInt64Array#" => Some((8, true)),
        "casInt32Array#" => Some((4, true)),
        "casInt16Array#" => Some((2, true)),
        "casInt8Array#" => Some((1, true)),
        "atomicCasWordAddr#" | "atomicCasWord64Addr#" => Some((8, false)),
        "atomicCasWord32Addr#" => Some((4, false)),
        "atomicCasWord16Addr#" => Some((2, false)),
        "atomicCasWord8Addr#" => Some((1, false)),
        _ => None,
    };
    if let Some((width, indexed)) = cas {
        let k = if indexed { 2 } else { 1 };
        let (old, new) = (int_arg(m, k)? as u64, int_arg(m, k + 1)? as u64);
        let p = place(m, indexed, width)?;
        let cur = load(p, width);
        if cur == mask(width, old) {
            store(p, width, new);
        }
        // Signed elements read back signed.
        let shift = 64 - 8 * width as u32;
        let prev = if indexed { ((cur << shift) as i64) >> shift } else { cur as i64 };
        let r = int_value(m, prev);
        return Some(state_pair(m, r));
    }
    match name {
        "atomicReadIntArray#" | "atomicReadWordAddr#" => {
            let p = place(m, name.ends_with("IntArray#"), 8)?;
            let r = int_value(m, load(p, 8) as i64);
            Some(state_pair(m, r))
        }
        "atomicWriteIntArray#" | "atomicWriteWordAddr#" => {
            let indexed = name.ends_with("IntArray#");
            let v = int_arg(m, if indexed { 2 } else { 1 })?;
            let p = place(m, indexed, 8)?;
            store(p, 8, v as u64);
            Some(unit(m))
        }
        "atomicExchangeWordAddr#" => {
            let v = int_arg(m, 1)?;
            let p = place(m, false, 8)?;
            let old = load(p, 8);
            store(p, 8, v as u64);
            let r = int_value(m, old as i64);
            Some(state_pair(m, r))
        }
        // `casArray# a i old new`: (# s, 0#, new #) when the element was `old` (the same object),
        // else (# s, 1#, the element #).
        "casArray#" | "casSmallArray#" => {
            force_arg(m, 0)?;
            let i = int_arg(m, 1)? as Word;
            // Forcing may have used up the room reserved for the result.
            m.reserve(8);
            let (a, old, new) = (m.args[0], m.args[2], m.args[3]);
            let slot = heap::untag(a) + 8 + 8 * i;
            let failed = heap::untag(m.heap_get(slot, 0)) != heap::untag(old);
            if !failed {
                m.heap_write(a, 1 + i as usize, new);
            }
            let f = int_value(m, failed as i64);
            // The allocation may have moved the array: the element is read again.
            let v = m.heap_get(heap::untag(m.args[0]) + 8 + 8 * i, 0);
            Some(con_value(m, "Builtin.(,,)", 3, &[0, f, v]))
        }
        // `atomicSwapMutVar# r v`: the old contents.
        "atomicSwapMutVar#" => {
            force_arg(m, 0)?;
            let r = m.args[0];
            let old = m.heap_get(r, 1);
            let v = m.args[1];
            m.heap_write(r, 1, v);
            Some(state_pair_rooted(m, old))
        }
        _ => None,
    }
}

/// `index/read/write <Elem>Array#` and `<Elem>OffAddr#`. Arguments are forced first; then the bytes
/// are read or written at a raw address, which holds until the next allocation (the result object is
/// built after the bytes are copied).
fn element_access(m: &mut Machine, name: &str) -> Option<Word> {
    let (access, rest) = ["index", "read", "write"].iter().find_map(|a| name.strip_prefix(a).map(|r| (*a, r)))?;
    // `Word8ArrayAs<Elem>#` and `Word8OffAddrAs<Elem>#` take a byte offset (unaligned access).
    let (elem, on_addr, unaligned) = if let Some(e) = rest.strip_prefix("Word8ArrayAs").and_then(|r| r.strip_suffix('#')) {
        (e, false, true)
    } else if let Some(e) = rest.strip_prefix("Word8OffAddrAs").and_then(|r| r.strip_suffix('#')) {
        (e, true, true)
    } else if let Some(e) = rest.strip_suffix("OffAddr#") {
        (e, true, false)
    } else if let Some(e) = rest.strip_suffix("Array#") {
        (e, false, false)
    } else {
        return None;
    };
    let (width, ekind) = element(elem)?;
    let scale = if unaligned { 1 } else { width as i64 };
    // Arguments: the array (or address), the index, and for writes the value.
    force_arg(m, 0)?;
    int_arg(m, 1)?;
    if access == "write" {
        force_arg(m, 2)?;
    }
    let target = m.args[0];
    let index = m.heap_get(m.args[1], 1) as i64;
    let (base, base_off) = if on_addr {
        (heap::untag(m.heap_get(target, 1)), m.heap_get(target, 2) as i64)
    } else {
        (heap::untag(target), 0)
    };
    // An address without an array is a raw machine address (memory from C).
    let addr = if base == 0 { base_off + index * scale } else { (base + 8) as i64 + base_off + index * scale };
    if access == "write" {
        let v = m.args[2];
        // An address is stored as the machine address it names.
        let bits = if ekind == "addr" && heap::kind_of(m.heap_get(v, 0)) == kind::ADDR {
            let (b, o) = (heap::untag(m.heap_get(v, 1)), m.heap_get(v, 2) as i64);
            if b == 0 { o as Word } else { (b as i64 + 8 + o) as Word }
        } else if ekind == "float" {
            // A Float is held as a double: its four bytes are the single-precision encoding.
            (f64::from_bits(m.heap_get(v, 1)) as f32).to_bits() as Word
        } else {
            m.heap_get(v, 1)
        };
        let bytes = bits.to_le_bytes();
        // SAFETY: the element lies within the byte array, which does not move during this copy.
        unsafe { std::ptr::copy_nonoverlapping(bytes.as_ptr(), addr as *mut u8, width) };
        return Some(unit(m));
    }
    // Read the bytes first: building the result may collect.
    let mut buf = [0u8; 8];
    // SAFETY: the element lies within the array, which is live (the arguments are roots).
    unsafe { std::ptr::copy_nonoverlapping(addr as *const u8, buf.as_mut_ptr(), width) };
    let bits = u64::from_le_bytes(buf);
    let v = match ekind {
        // An address read from memory is a raw machine address.
        "addr" => {
            let a = m.alloc(3);
            m.heap_set(a, heap::header(kind::ADDR, 2, 0));
            m.heap_set(a + 8, 0);
            m.heap_set(a + 16, bits);
            heap::tag_ptr(a, 1)
        }
        "char8" => char_object(m, bits as u8 as char),
        "char32" => super::prims::char_code_value(m, bits as u32),
        "int" => {
            let v = match width {
                1 => bits as u8 as i8 as i64,
                2 => bits as u16 as i16 as i64,
                4 => bits as u32 as i32 as i64,
                _ => bits as i64,
            };
            int_value(m, v)
        }
        "word" => {
            let v = match width {
                1 => bits as u8 as i64,
                2 => bits as u16 as i64,
                4 => bits as u32 as i64,
                _ => bits as i64,
            };
            int_value(m, v)
        }
        "double" => super::prims_num::double_value(m, f64::from_bits(bits)),
        _ => super::prims_num::double_value(m, f32::from_bits(bits as u32) as f64),
    };
    Some(if access == "read" { state_pair_rooted(m, v) } else { v })
}

/// A `Char#` object.
#[inline(always)]
fn char_object(m: &mut Machine, c: char) -> Word {
    super::prims::char_code_value(m, c as u32)
}

