//! Collection of top-level constants (CAFs). A major collection does not take the slots of the
//! collectable globals as roots: a global is kept while the static reference table (SRT, see
//! `native::srt`) of some code that can still run lists it — the code of a live heap object
//! (a function or thunk), of a frame on a stack (its return point), or the code a thread resumes
//! at. The slot of a global no live code lists is given a fresh copy of its start-up object: no
//! code that can run reads it, so its value can go. `HSC_KEEP_CAFS=1` keeps every slot a root.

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

/// Entries of the code-address cache (a power of two).
const CACHE: usize = 1 << 12;

#[derive(Default)]
pub struct Cafs {
    /// Collection of CAFs is on (tables present, `HSC_KEEP_CAFS` unset).
    pub on: bool,
    raw: Option<Raw>,
    loaded: bool,
    body_starts: Vec<Word>,
    rets: Vec<(Word, u32)>,
    /// Collectable globals, by index.
    pub coll: Vec<bool>,
    /// Code address -> set id + 1 (0: empty entry).
    cache: Vec<(Word, u32)>,
    /// This collection: the globals kept, and the sets already expanded.
    pub live: Vec<bool>,
    done: Vec<bool>,
    /// Statistics of the last collection: globals kept, globals reset.
    pub kept: usize,
    pub reset: usize,
    /// HSC_CAF_TRACE: each global kept by the last collection, with the code that listed it.
    pub trace: Option<Vec<(usize, Word)>>,
}

impl Cafs {
    /// Takes the program's tables; the collection is on unless `HSC_KEEP_CAFS` is set (to
    /// anything but "0").
    pub fn new(raw: Raw) -> Cafs {
        let keep = std::env::var("HSC_KEEP_CAFS").is_ok_and(|v| v != "0");
        let coll: Vec<bool> = (0..raw.nglobals)
            // SAFETY: the bitmap has a bit per global (codegen `hsc_caf_coll`).
            .map(|i| !raw.coll.is_null() && unsafe { *raw.coll.add(i / 8) } & (1 << (i % 8)) != 0)
            .collect();
        let on = !keep && coll.iter().any(|&c| c);
        let trace = std::env::var_os("HSC_CAF_TRACE").map(|_| Vec::new());
        Cafs { on, raw: Some(raw), coll, trace, ..Cafs::default() }
    }

    fn load(&mut self) {
        if self.loaded {
            return;
        }
        self.loaded = true;
        let Some(r) = self.raw else { return };
        let base = r.bodies as usize;
        // SAFETY: the tables are immutable `.rodata` emitted by codegen with these lengths.
        unsafe {
            self.body_starts = (0..r.nbodies)
                .map(|i| base.wrapping_add_signed((*r.bodies.add(i))[0] as i32 as isize) as Word)
                .collect();
            let rbase = r.rets as usize;
            self.rets = (0..r.nrets)
                .map(|i| {
                    let [off, id] = *r.rets.add(i);
                    (rbase.wrapping_add_signed(off as i32 as isize) as Word, id)
                })
                .collect();
        }
        self.rets.sort_unstable();
        self.cache = vec![(0, 0); CACHE];
        self.live = vec![false; r.nglobals];
        self.done = vec![false; r.nsets];
    }

    /// The set id of a code address: a listed return point's, else its body's (0: none).
    fn lookup(&self, code: Word) -> u32 {
        let Some(r) = self.raw else { return 0 };
        if self.body_starts.is_empty() || code < self.body_starts[0] || code >= r.code_end {
            return 0;
        }
        if let Ok(i) = self.rets.binary_search_by(|&(a, _)| a.cmp(&code)) {
            return self.rets[i].1;
        }
        let i = self.body_starts.partition_point(|&s| s <= code) - 1;
        // SAFETY: one id per body.
        unsafe { *r.body.add(i) }
    }

    /// Starts a major collection.
    pub fn begin(&mut self) {
        self.load();
        self.live.iter_mut().for_each(|l| *l = false);
        self.done.iter_mut().for_each(|d| *d = false);
        self.kept = 0;
        self.reset = 0;
        if let Some(t) = self.trace.as_mut() {
            t.clear();
        }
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
            let id = self.lookup(code);
            self.cache[h] = (code, id + 1);
            id
        };
        if id == 0 || self.done[id as usize] {
            return;
        }
        self.done[id as usize] = true;
        let Some(r) = self.raw else { return };
        // SAFETY: set ids index `sets`, whose ranges lie in the pool.
        let [off, len] = unsafe { *r.sets.add(id as usize) };
        for k in 0..len as usize {
            let g = unsafe { *r.pool.add(off as usize + k) } as usize;
            if g < self.live.len() && self.coll[g] && !self.live[g] {
                self.live[g] = true;
                self.kept += 1;
                if let Some(t) = self.trace.as_mut() {
                    t.push((g, code));
                }
                // SAFETY: the globals table has a slot per global.
                out.push(unsafe { globals.add(g) });
            }
        }
    }

    /// After the copy: each collectable global not kept gets a fresh start-up object in the old
    /// generation (the value it had is not reachable from any code that can run).
    pub fn reset_dead(&mut self, heap: &mut Heap, globals: *mut Word) {
        let Some(r) = self.raw else { return };
        let base = r.globals as usize;
        for g in 0..r.nglobals {
            if !self.coll[g] || self.live[g] {
                continue;
            }
            // SAFETY: one start-up entry per global; its code offset is relative to the table.
            let [kind_arity, off] = unsafe { *r.globals.add(g) };
            let code = base.wrapping_add_signed(off as isize) as Word;
            let h = if kind_arity > 0 { heap::header(kind::FUN, 1, kind_arity as u32) } else { heap::header(kind::THUNK, 1, 0) };
            let p = heap.try_alloc(2, h).expect("old generation allocation");
            heap.set_word(p, 1, code);
            // SAFETY: the globals table has a slot per global.
            unsafe { *globals.add(g) = p };
            self.reset += 1;
        }
    }
}

/// The code words of the functions and thunks a copier scans, noted once each (a small cache
/// drops most repeats).
pub struct Notes {
    seen: Box<[Word; 256]>,
    pub codes: Vec<Word>,
}

impl Default for Notes {
    fn default() -> Self {
        Notes { seen: Box::new([0; 256]), codes: Vec::new() }
    }
}

impl Notes {
    #[inline(always)]
    pub fn note(&mut self, h: Word, obj: *const Word) {
        let k = heap::kind_of(h);
        if k == kind::FUN || k == kind::THUNK {
            // SAFETY: a function or thunk has its code in word 1.
            let code = unsafe { *obj.add(1) };
            let i = ((code >> 3) ^ (code >> 11)) as usize & 255;
            if self.seen[i] != code {
                self.seen[i] = code;
                self.codes.push(code);
            }
        }
    }
}
