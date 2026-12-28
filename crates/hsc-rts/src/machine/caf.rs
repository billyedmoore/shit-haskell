//! Collection of top-level constants (CAFs). A major collection does not take the slots of the
//! collectable globals as roots: a global is kept while the static reference table (SRT, see
//! `native::srt`) of some code that can still run lists it — the code of a live heap object
//! (a function or thunk), of a frame on a stack (its return point), or the code a thread resumes
//! at. The slot of a global no live code lists is given a fresh copy of its start-up object: no
//! code that can run reads it, so its value can go. `HSC_KEEP_CAFS=1` keeps every slot a root.

use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering::Relaxed};

use super::heap::{self, kind, Heap, Word};

/// The program's tables (`hsc_caf_*` in the generated code), as read by the runtime.
#[derive(Clone, Copy)]
pub struct Raw {
    pub pool: *const u32,
    pub sets: *const [u32; 2],
    pub nsets: usize,
    /// The set id of each body, in body-table order.
    pub body: *const u32,
    /// The body table: `[code_off: i32, ..]` relative to it, sorted by address.
    pub bodies: *const [u32; 3],
    pub nbodies: usize,
    pub rets: *const [u32; 2],
    pub nrets: usize,
    pub coll: *const u8,
    pub code_end: Word,
    /// The globals' start-up objects: `[kind_arity: i32, code_off: i32]` relative to the table.
    pub globals: *const [i32; 2],
    pub nglobals: usize,
}

// HSC_CAF_POISON: the code of the objects a reset slot gets (with %r14 the object): reports the
// global and stops, so that a reset global something still uses shows up in tests.
std::arch::global_asm!(
    ".text",
    ".globl hsc_caf_poisoned",
    "hsc_caf_poisoned:",
    "mov rdi, rbx",
    "mov rsi, r14",
    "and rsp, -16",
    "call {dead}",
    "ud2",
    dead = sym caf_poisoned,
);

extern "C" {
    fn hsc_caf_poisoned();
}

extern "C" fn caf_poisoned(m: *mut super::Machine, obj: Word) -> ! {
    // SAFETY: the code is entered with the machine record in %rbx.
    let m = unsafe { &*m };
    // SAFETY: a slot per global.
    let g = (0..m.prog.nglobals).find(|&g| heap::untag(unsafe { *m.globals.add(g) }) == heap::untag(obj));
    let name = g.map_or_else(|| "?".to_string(), |g| m.body_name(m.cafs.global_code(g)));
    eprintln!("hsc: global {name} was reset by the collector but is still used");
    std::process::abort();
}

/// Entries of the code-address cache (a power of two).
const CACHE: usize = 1 << 12;

#[derive(Default)]
pub struct Cafs {
    /// Collection of CAFs is on (tables present, `HSC_KEEP_CAFS` unset).
    pub on: bool,
    raw: Option<Raw>,
    loaded: bool,
    body_first: Word,
    rets_sorted: Option<Vec<(Word, u32)>>,
    ret_cache: crate::fx::FxHashMap<Word, Option<u32>>,
    ret_queries: usize,
    /// Code address -> set id + 1 (0: empty entry), used on the serial path.
    cache: Vec<(Word, u32)>,
    /// This collection: the globals kept, and the sets already expanded (atomic for lock-free
    /// parallel marking).
    pub live: Vec<AtomicBool>,
    done: Vec<AtomicBool>,
    /// Statistics of the last collection: globals kept, globals reset.
    pub kept: usize,
    pub reset: usize,
    pub lookups: AtomicUsize,
    /// HSC_CAF_TRACE: each global kept by the last collection, with the code that listed it.
    pub trace: Option<Vec<(usize, Word)>>,
    /// HSC_CAF_POISON: reset slots get objects that stop the program when entered (by object).
    poison: bool,
}

impl Cafs {
    /// Takes the program's tables; the collection is on unless `HSC_KEEP_CAFS` is set (to
    /// anything but "0").
    pub fn new(raw: Raw) -> Cafs {
        let keep = std::env::var("HSC_KEEP_CAFS").is_ok_and(|v| v != "0");
        let any_coll = if keep || raw.coll.is_null() || raw.nglobals == 0 {
            false
        } else {
            let nbytes = raw.nglobals.div_ceil(8);
            // SAFETY: the bitmap has a bit per global (codegen `hsc_caf_coll`).
            unsafe { std::slice::from_raw_parts(raw.coll, nbytes) }.iter().any(|&b| b != 0)
        };
        let on = !keep && any_coll;
        let trace = std::env::var_os("HSC_CAF_TRACE").map(|_| Vec::new());
        let poison = std::env::var_os("HSC_CAF_POISON").is_some();
        Cafs { on, raw: Some(raw), trace, poison, ..Cafs::default() }
    }

    /// Whether global `i` is collectable (reads the `.rodata` bitmap directly).
    #[inline(always)]
    pub fn is_collectable(&self, i: usize) -> bool {
        let Some(r) = self.raw else { return false };
        if r.coll.is_null() || i >= r.nglobals {
            return false;
        }
        // SAFETY: `r.coll` has a bit per global for `0..r.nglobals`.
        unsafe { *r.coll.add(i / 8) & (1 << (i % 8)) != 0 }
    }

    fn load(&mut self) {
        if self.loaded {
            return;
        }
        self.loaded = true;
        let Some(r) = self.raw else { return };
        if r.nbodies > 0 {
            let base = r.bodies as usize;
            // SAFETY: `r.bodies` is immutable `.rodata` sorted by code address.
            self.body_first = base.wrapping_add_signed(unsafe { (*r.bodies)[0] } as i32 as isize) as Word;
        }
        self.cache = vec![(0, 0); CACHE];
        self.live = (0..r.nglobals).map(|_| AtomicBool::new(false)).collect();
        self.done = (0..r.nsets).map(|_| AtomicBool::new(false)).collect();
    }

    fn build_rets_sorted(&mut self) {
        if self.rets_sorted.is_some() {
            return;
        }
        let Some(r) = self.raw else { return };
        let rbase = r.rets as usize;
        // SAFETY: `r.rets` is immutable `.rodata` with `r.nrets` entries.
        let mut v: Vec<(Word, u32)> = (0..r.nrets)
            .map(|i| {
                let [off, id] = unsafe { *r.rets.add(i) };
                (rbase.wrapping_add_signed(off as i32 as isize) as Word, id)
            })
            .collect();
        v.sort_unstable();
        self.rets_sorted = Some(v);
    }

    /// Batch-resolves return-point SRT overrides for a slice of stack return addresses without
    /// sorting the entire `.rodata` return table on the first major collection.
    pub fn prefetch_rets(&mut self, codes: &[Word]) {
        let Some(r) = self.raw else { return };
        if r.nbodies == 0 || r.nrets == 0 || self.rets_sorted.is_some() {
            return;
        }
        let mut missed: Vec<Word> = Vec::new();
        for &code in codes {
            if code < self.body_first || code >= r.code_end {
                continue;
            }
            if !self.ret_cache.contains_key(&code) {
                missed.push(code);
            }
        }
        if missed.is_empty() {
            return;
        }
        missed.sort_unstable();
        missed.dedup();
        self.ret_queries += missed.len();
        if r.nrets <= 4096 || self.ret_queries > 1024 {
            self.build_rets_sorted();
            return;
        }
        let mut bloom = 0u64;
        for &c in &missed {
            self.ret_cache.insert(c, None);
            bloom |= 1u64 << (((c >> 2) ^ (c >> 15)) & 63);
        }
        let rbase = r.rets as usize;
        // SAFETY: `r.rets` has `r.nrets` immutable entries in `.rodata`.
        for i in 0..r.nrets {
            let [off, id] = unsafe { *r.rets.add(i) };
            let a = rbase.wrapping_add_signed(off as i32 as isize) as Word;
            let bit = 1u64 << (((a >> 2) ^ (a >> 15)) & 63);
            if (bloom & bit) != 0 && missed.binary_search(&a).is_ok() {
                self.ret_cache.insert(a, Some(id));
            }
        }
    }

    /// The set id of a code address: a listed return point's, else its body's (0: none).
    fn lookup(&mut self, code: Word) -> u32 {
        let Some(r) = self.raw else { return 0 };
        if r.nbodies == 0 || code < self.body_first || code >= r.code_end {
            return 0;
        }
        if r.nrets > 0 {
            if let Some(ref sorted) = self.rets_sorted {
                if let Ok(i) = sorted.binary_search_by(|&(a, _)| a.cmp(&code)) {
                    return sorted[i].1;
                }
            } else {
                if !self.ret_cache.contains_key(&code) {
                    self.prefetch_rets(&[code]);
                    if let Some(ref sorted) = self.rets_sorted {
                        if let Ok(i) = sorted.binary_search_by(|&(a, _)| a.cmp(&code)) {
                            return sorted[i].1;
                        }
                    }
                }
                if let Some(&Some(id)) = self.ret_cache.get(&code) {
                    return id;
                }
            }
        }
        self.lookup_body(code)
    }

    /// Starts a major collection.
    pub fn begin(&mut self) {
        self.load();
        self.live.iter().for_each(|l| l.store(false, Relaxed));
        self.done.iter().for_each(|d| d.store(false, Relaxed));
        self.kept = 0;
        self.reset = 0;
        self.lookups.store(0, Relaxed);
        if let Some(t) = self.trace.as_mut() {
            t.clear();
        }
    }

    /// Whether diagnostic tracing (`HSC_CAF_TRACE`) is active.
    #[inline(always)]
    pub fn tracing(&self) -> bool {
        self.trace.is_some()
    }

    /// The start-up code address of global `g` (its entry), for diagnostics.
    pub fn global_code(&self, g: usize) -> Word {
        let Some(r) = self.raw else { return 0 };
        // SAFETY: one start-up entry per global.
        let [_, off] = unsafe { *r.globals.add(g) };
        (r.globals as usize).wrapping_add_signed(off as isize) as Word
    }

    /// The code at `code` can run: the globals of its set are kept, and the slots of those not
    /// kept before are pushed to `out` (roots for the collector to evacuate).
    pub fn reach(&mut self, code: Word, globals: *mut Word, out: &mut Vec<*mut Word>) {
        let h = ((code >> 2) ^ (code >> 14)) as usize & (CACHE - 1);
        let (c, e) = self.cache[h];
        let id = if c == code && e != 0 {
            e - 1
        } else {
            self.lookups.fetch_add(1, Relaxed);
            let id = self.lookup(code);
            self.cache[h] = (code, id + 1);
            id
        };
        if id == 0 || self.done[id as usize].load(Relaxed) {
            return;
        }
        self.done[id as usize].store(true, Relaxed);
        let Some(r) = self.raw else { return };
        // SAFETY: set ids index `sets`, whose ranges lie in the pool.
        let [off, len] = unsafe { *r.sets.add(id as usize) };
        for k in 0..len as usize {
            let g = unsafe { *r.pool.add(off as usize + k) } as usize;
            if g < self.live.len() && self.is_collectable(g) && !self.live[g].load(Relaxed) {
                self.live[g].store(true, Relaxed);
                if let Some(t) = self.trace.as_mut() {
                    t.push((g, code));
                }
                // SAFETY: the globals table has a slot per global.
                out.push(unsafe { globals.add(g) });
            }
        }
    }

    /// The set id of a body entry address (`FUN`/`THUNK` word 1): binary-searches `r.bodies`
    /// directly in `.rodata` without copying `body_starts`.
    fn lookup_body(&self, code: Word) -> u32 {
        let Some(r) = self.raw else { return 0 };
        if r.nbodies == 0 || code < self.body_first || code >= r.code_end {
            return 0;
        }
        let base = r.bodies as usize;
        let mut lo = 0usize;
        let mut hi = r.nbodies;
        while lo < hi {
            let mid = lo + ((hi - lo) >> 1);
            // SAFETY: `mid < r.nbodies`, and `r.bodies` is sorted by code address.
            let start = base.wrapping_add_signed(unsafe { (*r.bodies.add(mid))[0] } as i32 as isize) as Word;
            if start <= code {
                lo = mid + 1;
            } else {
                hi = mid;
            }
        }
        if lo == 0 {
            return 0;
        }
        // SAFETY: one id per body.
        unsafe { *r.body.add(lo - 1) }
    }

    /// Lock-free parallel reach: claims the set and its collectable globals atomically so
    /// concurrent GC workers do not contend on `caf_lock`. Only used when `tracing()` is false,
    /// and only for `FUN`/`THUNK` body entry addresses (stack return points run serially before).
    pub fn reach_parallel(&self, code: Word, globals: *mut Word, out: &mut Vec<*mut Word>) {
        let id = self.lookup_body(code);
        if id == 0 {
            return;
        }
        let d = &self.done[id as usize];
        if d.load(Relaxed) || d.swap(true, Relaxed) {
            return;
        }
        let Some(r) = self.raw else { return };
        // SAFETY: set ids index `sets`, whose ranges lie in the pool.
        let [off, len] = unsafe { *r.sets.add(id as usize) };
        for k in 0..len as usize {
            let g = unsafe { *r.pool.add(off as usize + k) } as usize;
            if g < self.live.len() && self.is_collectable(g) {
                let l = &self.live[g];
                if !l.load(Relaxed) && !l.swap(true, Relaxed) {
                    // SAFETY: the globals table has a slot per global.
                    out.push(unsafe { globals.add(g) });
                }
            }
        }
    }

    /// After the copy: each collectable global not kept gets a fresh start-up object in the old
    /// generation (the value it had is not reachable from any code that can run).
    pub fn reset_dead(&mut self, heap: &mut Heap, globals: *mut Word) {
        let Some(r) = self.raw else { return };

        let base = r.globals as usize;
        for g in 0..r.nglobals {
            if !self.is_collectable(g) {
                continue;
            }
            if self.live[g].load(Relaxed) {
                self.kept += 1;
                continue;
            }
            // SAFETY: one start-up entry per global; its code offset is relative to the table.
            let [kind_arity, off] = unsafe { *r.globals.add(g) };
            let mut code = base.wrapping_add_signed(off as isize) as Word;
            if self.poison {
                code = hsc_caf_poisoned as usize as Word;
            }
            let h = if kind_arity > 0 { heap::header(kind::FUN, 1, kind_arity as u32) } else { heap::header(kind::THUNK, 1, 0) };
            let p = heap.try_alloc(2, h).expect("old generation allocation");
            heap.set_word(p, 1, code);
            let tagged = if kind_arity > 0 { heap::tag_ptr(p, (kind_arity as u32).min(7) as u8) } else { p };
            // SAFETY: the globals table has a slot per global.
            unsafe { *globals.add(g) = tagged };
            self.reset += 1;
        }
    }
}

/// Entries of the per-worker seen-code cache (a power of two, 256 KB: fits in L2).
const NOTES_BITS: u32 = 15;
const NOTES_LEN: usize = 1 << NOTES_BITS;

/// The code words of the functions and thunks a copier scans: a small cache of those looked up
/// lately (most repeat), so that few go to `Cafs::reach`.
pub struct Notes {
    seen: Box<[Word; NOTES_LEN]>,
}

impl Default for Notes {
    fn default() -> Self {
        Notes { seen: Box::new([0; NOTES_LEN]) }
    }
}

impl Notes {
    /// The code of a function or thunk with header `h` at `obj`, unless seen lately.
    #[inline(always)]
    pub fn fresh(&mut self, h: Word, obj: *const Word) -> Option<Word> {
        let k = heap::kind_of(h);
        if k == kind::FUN || k == kind::THUNK {
            // SAFETY: a function or thunk has its code in word 1.
            let code = unsafe { *obj.add(1) };
            let i = (code.wrapping_mul(0x9e37_79b9_7f4a_7c15) >> (64 - NOTES_BITS)) as usize;
            if self.seen[i] != code {
                self.seen[i] = code;
                return Some(code);
            }
        }
        None
    }
}
