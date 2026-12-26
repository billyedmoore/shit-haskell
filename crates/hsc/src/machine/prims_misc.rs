//! Control and state primitives: exceptions raised by primitives, stable pointers, weak pointers
//! and stable names, and the no-op primitives of the GHC runtime (threads are in `conc`).

use super::heap::{self, kind, Word};
use super::prims::{con_value, force_arg, int_value};
use super::prims_mem::{state_pair, state_pair_rooted, unit};
use super::Machine;

/// Extracts a `StablePtr#` table index from an evaluated `StablePtr#` (`ADDR` or `INT`).
pub(super) fn stable_ptr_index(m: &Machine, v: Word) -> usize {
    if heap::kind_of(m.heap_get(v, 0)) == kind::ADDR {
        m.heap_get(v, 2) as usize
    } else {
        m.heap_get(v, 1) as usize
    }
}

/// Runs a primitive of this family, if `name` is one.
pub fn run(m: &mut Machine, name: &str, nargs: usize) -> Option<Word> {
    let _ = nargs;
    let r = match name {
        "hsc_exit" => {
            // The program's own exit (the tests of the native machine use it to report a value).
            let v = force_arg(m, 0)?;
            std::process::exit(m.heap_get(v, 1) as i32);
        }
        "raise#" | "raiseIO#" => {
            m.exc = m.args[0];
            0
        }
        "raiseUnderflow#" | "raiseOverflow#" | "raiseDivZero#" => {
            let global = match name {
                "raiseUnderflow#" => "GHC.Internal.Exception.Type.underflowException",
                "raiseOverflow#" => "GHC.Internal.Exception.Type.overflowException",
                _ => "GHC.Internal.Exception.Type.divZeroException",
            };
            let exc = m
                .rts_global(global)
                .and_then(|g| m.force(g))
                .unwrap_or_else(|| m.error_value(name));
            m.exc = exc;
            0
        }
        "reallyUnsafePtrEquality#" | "reallyUnsafePtrEquality" | "unsafePtrEquality#" => {
            let same = heap::untag(m.args[0]) == heap::untag(m.args[1]);
            int_value(m, same as i64)
        }
        "noDuplicate#" | "touch#" | "realWorld#" | "proxy#" | "void#" | "labelThread#" => {
            unit(m)
        }
        "par#" => int_value(m, 1),
        "spark#" => state_pair_rooted(m, m.args[0]),
        "numSparks#" => {
            let z = int_value(m, 0);
            state_pair(m, z)
        }
        "getSpark#" => {
            let u = unit(m);
            let z = int_value(m, 0);
            con_value(m, "Builtin.(,,)", 3, &[0, z, u])
        }
        "uncheckedShiftRLInt8#" | "uncheckedShiftRLInt16#" | "uncheckedShiftRLInt32#" => {
            let a = force_arg(m, 0).map(|v| m.heap_get(v, 1) as i64)?;
            let b = force_arg(m, 1).map(|v| m.heap_get(v, 1) as i64)?;
            let s = b as u32;
            let res = match name {
                "uncheckedShiftRLInt8#" => {
                    if s >= 8 { 0 } else { ((a as u8) >> s) as i8 as i64 }
                }
                "uncheckedShiftRLInt16#" => {
                    if s >= 16 { 0 } else { ((a as u16) >> s) as i16 as i64 }
                }
                _ => {
                    if s >= 32 { 0 } else { ((a as u32) >> s) as i32 as i64 }
                }
            };
            int_value(m, res)
        }
        "fmaddFloat#" | "fmsubFloat#" | "fnmaddFloat#" | "fnmsubFloat#"
        | "fmaddDouble#" | "fmsubDouble#" | "fnmaddDouble#" | "fnmsubDouble#" => {
            let va = force_arg(m, 0)?;
            let a = f64::from_bits(m.heap_get(va, 1));
            let vb = force_arg(m, 1)?;
            let b = f64::from_bits(m.heap_get(vb, 1));
            let vc = force_arg(m, 2)?;
            let c = f64::from_bits(m.heap_get(vc, 1));
            let res = match name {
                "fmaddFloat#" => (a as f32).mul_add(b as f32, c as f32) as f64,
                "fmsubFloat#" => (a as f32).mul_add(b as f32, -(c as f32)) as f64,
                "fnmaddFloat#" => (-(a as f32)).mul_add(b as f32, c as f32) as f64,
                "fnmsubFloat#" => (-(a as f32)).mul_add(b as f32, -(c as f32)) as f64,
                "fmaddDouble#" => a.mul_add(b, c),
                "fmsubDouble#" => a.mul_add(b, -c),
                "fnmaddDouble#" => (-a).mul_add(b, c),
                _ => (-a).mul_add(b, -c),
            };
            super::prims_num::double_value(m, res)
        }
        "runRW#" => {
            // runRW# f: f applied to the state token, answering its result.
            let f = force_arg(m, 0)?;
            m.apply_nested(f, &[0])?
        }
        "unsafeCoerce" | "unsafeCoerce#" | "coerce" | "lazy" | "oneShot" | "inline" | "noinline" => {
            // Identity on the value: forced, as the caller demands the value.
            let v = force_arg(m, 0)?;
            v
        }
        "keepAlive#" => {
            // keepAlive# x s f: f applied to the state token.
            let f = m.args[2];
            m.apply_nested(f, &[0])?
        }
        "tagToEnum#" => {
            // Bool, as the library uses it: the answer is the constructor for the number.
            let Some(n) = force_arg(m, 0).map(|v| m.heap_get(v, 1) as i64) else { return Some(0) };
            super::prims::bool_value(n != 0)
        }
        "dataToTag#" => {
            let Some(v) = force_arg(m, 0) else { return Some(0) };
            let tag = crate::interp::prims::con_tag(m.con_name(v));
            int_value(m, tag)
        }
        // StablePtr# has AddrRep (identical layout to Addr# so castStablePtrToPtr and
        // read/writeStablePtrOffAddr# work without conversion). Slot 0 is reserved for NULL.
        "makeStablePtr#" => {
            let v = m.args[0];
            let idx = if super::smp::is_active() {
                super::smp::make_stable_ptr(v) as Word
            } else {
                if m.stable.is_empty() {
                    m.stable.push(0);
                }
                m.stable.push(v);
                (m.stable.len() - 1) as Word
            };
            let a = m.alloc(3);
            m.heap_set(a, heap::header(kind::ADDR, 2, 0));
            m.heap_set(a + 8, 0);
            m.heap_set(a + 16, idx);
            state_pair_rooted(m, heap::tag_ptr(a, 1))
        }
        "deRefStablePtr#" => {
            let p = force_arg(m, 0)?;
            let idx = stable_ptr_index(m, p);
            let v = if idx == 0 {
                0
            } else if super::smp::is_active() {
                super::smp::deref_stable_ptr(idx)
            } else {
                m.stable.get(idx).copied().unwrap_or(0)
            };
            if v == 0 {
                m.exc = m.error_value("deRefStablePtr: freed");
                return Some(0);
            }
            state_pair_rooted(m, v)
        }
        "eqStablePtr#" => {
            let a = force_arg(m, 0)?;
            let ia = stable_ptr_index(m, a);
            let b = force_arg(m, 1)?;
            let ib = stable_ptr_index(m, b);
            int_value(m, i64::from(ia == ib))
        }
        "makeStableName#" => {
            let mut v = m.args[0];
            for _ in 0..64 {
                if v != 0 && heap::tag_of(v) == 0 && heap::kind_of(m.heap_get(v, 0)) == kind::IND {
                    v = m.heap_get(v, 1);
                } else {
                    break;
                }
            }
            m.args[0] = v;
            let existing = if super::smp::is_active() {
                super::smp::lookup_stable_name(v)
            } else {
                let target = heap::untag(v);
                m.stable_names
                    .iter()
                    .find(|(obj, _)| heap::untag(*obj) == target)
                    .map(|(_, sn)| *sn)
            };
            let sn = if let Some(sn) = existing {
                sn
            } else {
                let p = m.alloc(2);
                let v = m.args[0];
                let id = (m.stable_names.len() as i64) + 1;
                m.heap_set(p, heap::header(kind::INT, 1, 0));
                m.heap_set(p + 8, id as Word);
                let sn = heap::tag_ptr(p, 1);
                if super::smp::is_active() {
                    super::smp::insert_stable_name(v, sn)
                } else {
                    m.stable_names.push((v, sn));
                    sn
                }
            };
            state_pair_rooted(m, sn)
        }
        "stableNameToInt#" => {
            let v = force_arg(m, 0)?;
            int_value(m, m.heap_get(v, 1) as i64)
        }
        // Weak pointers are never collected here, so a finalizer runs only when the program
        // finalizes the pointer (`finalizeWeak#`, as `finalizeForeignPtr` does). A weak object is
        // REF-shaped: its value and its Haskell finalizer (0 for none), the index of its state
        // (`Machine::weaks` or `smp::SharedMeta::weaks`) in the header.
        "mkWeakNoFinalizer#" | "mkWeak#" => {
            let id = if super::smp::is_active() {
                super::smp::alloc_weak()
            } else {
                let id = m.weaks.len() as u32;
                m.weaks.push(Default::default());
                id
            };
            let w = m.alloc(3);
            let (v, fin) = (m.args[1], if name == "mkWeak#" { m.args[2] } else { 0 });
            m.heap_set(w, heap::header(kind::REF, 2, id));
            m.heap_set(w + 8, v);
            m.heap_set(w + 16, fin);
            state_pair_rooted(m, heap::tag_ptr(w, 1))
        }
        "deRefWeak#" => {
            let Some(_) = force_arg(m, 0) else { return Some(0) };
            let w = m.args[0];
            let dead = if super::smp::is_active() {
                super::smp::is_weak_dead(m, w)
            } else {
                weak_state(m, w).is_some_and(|s| s.dead)
            };
            if dead {
                let u = unit(m);
                let t = int_value(m, 0);
                return Some(con_value(m, "Builtin.(,,)", 3, &[0, t, u]));
            }
            // The value itself: `deRefWeak` makes the `Just`.
            let t = int_value(m, 1);
            let v = m.heap_get(m.args[0], 1);
            con_value(m, "Builtin.(,,)", 3, &[0, t, v])
        }
        "addCFinalizerToWeak#" => {
            let (fb, fo) = super::prims_ffi::addr_arg(m, 0)?;
            let (pb, po) = super::prims_ffi::addr_arg(m, 1)?;
            let has_env = super::prims_ffi::int_arg(m, 2)? != 0;
            let (eb, eo) = super::prims_ffi::addr_arg(m, 3)?;
            let _ = force_arg(m, 4)?;
            let w = m.args[4];
            let entry = (
                super::prims_ffi::raw(fb, fo) as u64,
                super::prims_ffi::raw(pb, po) as u64,
                has_env,
                super::prims_ffi::raw(eb, eo) as u64,
            );
            let added = if super::smp::is_active() {
                super::smp::add_weak_c_finalizer(m, w, entry)
            } else {
                match weak_index(m, w) {
                    Some(i) if !m.weaks[i].dead => {
                        m.weaks[i].c_finalizers.push(entry);
                        1
                    }
                    _ => 0,
                }
            };
            let n = int_value(m, added);
            state_pair_rooted(m, n)
        }
        "finalizeWeak#" => {
            let _ = force_arg(m, 0)?;
            let w = m.args[0];
            let fins = if super::smp::is_active() {
                super::smp::finalize_weak(m, w)
            } else {
                weak_index(m, w).and_then(|i| m.weaks[i].finalize())
            };
            let alive = fins.is_some();
            crate::ccall::run_c_finalizers(fins.unwrap_or_default());
            let fin = m.heap_get(w, 2);
            let u = unit(m);
            if !alive || fin == 0 {
                let t = int_value(m, 0);
                con_value(m, "Builtin.(,,)", 3, &[0, t, u])
            } else {
                let fin = m.heap_get(m.args[0], 2);
                let t = int_value(m, 1);
                con_value(m, "Builtin.(,,)", 3, &[0, t, fin])
            }
        }
        _ => return None,
    };
    Some(r)
}

/// The index of a weak object's state (`Machine::weaks`), if it is one.
fn weak_index(m: &Machine, w: Word) -> Option<usize> {
    let h = m.heap_get(w, 0);
    let i = heap::aux_of(h) as usize;
    (heap::kind_of(h) == kind::REF && heap::size_of(h) == 2 && i < m.weaks.len()).then_some(i)
}

fn weak_state(m: &Machine, w: Word) -> Option<&crate::ccall::WeakState> {
    weak_index(m, w).map(|i| &m.weaks[i])
}
