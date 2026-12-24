//! Direct ELF64 relocatable object (`.o`) and assembly generation for per-program `glue.o`.
//!
//! `glue.o` links all ordered unit `.o` files together by defining `hsc_table`, `hsc_globals`,
//! `hsc_global_slots`, `hsc_body_table`, `hsc_nbodies`, `hsc_caf_*`, `hsc_selectors`,
//! `hsc_con_names`, `hsc_con_tags`, `hsc_prim_names`, `hs_c_*`, `hs_c0_*`, `hs_p_*`,
//! `hs_sw_*_{min,span,jt}`, and `hsc_code_end`.
//!
//! Because `glue.o` contains only static tables, a single `nop` in `.text`, `.bss` slots,
//! `SHN_ABS` constants, and standard `R_X86_64_PC32` / `R_X86_64_64` relocations, emitting the
//! ELF64 object directly in memory avoids formatting megabytes of `.s` text and spawning `as`.

use std::collections::BTreeSet;
use std::fmt::Write as _;

use crate::fx::{FxHashMap as HashMap, FxHashSet};

use super::codegen::{self, ProgramGlobalInfo};
use super::objcache::{self, UnitMeta};
use super::stg::SProgram;

/// Minimal read-only view of whole-program metadata needed to generate `glue.o`, so callers
/// with a fast-path cache do not need to materialize a full `SProgram::globals` vector.
pub(crate) struct GlueProgramView<'a> {
    pub global_names: &'a [String],
    pub global_arities: &'a [u32],
    pub index: &'a HashMap<String, u32>,
    pub con_tags: &'a HashMap<String, (u8, u32)>,
    pub con_groups: &'a [Vec<String>],
}

impl<'a> GlueProgramView<'a> {
    pub(crate) fn from_program(prog: &'a SProgram, info: &'a ProgramGlobalInfo, arities: &'a [u32]) -> Self {
        Self {
            global_names: &info.global_names,
            global_arities: arities,
            index: &prog.index,
            con_tags: &prog.con_tags,
            con_groups: &prog.con_groups,
        }
    }
}

struct GlueConSwitch<'a> {
    prefix: &'a str,
    min_id: u32,
    span: usize,
    targets: Vec<&'a str>,
}

struct GlueData<'a> {
    cons: Vec<String>,
    con_ids: HashMap<String, u32>,
    all_nullary_cons: BTreeSet<String>,
    prims: Vec<String>,
    bodies_count: usize,
    rts: Vec<(&'a str, u32)>,
    caf_sets: Vec<super::srt::Set>,
    caf_body_ids: Vec<u32>,
    caf_rets: Vec<(&'a str, u32)>,
    selectors: Vec<(&'a str, u32, u32)>,
    con_switches: Vec<GlueConSwitch<'a>>,
    main_index: u32,
}

fn prepare_glue_data<'a>(
    view: &'a GlueProgramView<'a>,
    info: &'a ProgramGlobalInfo,
    metas: &'a [UnitMeta],
) -> GlueData<'a> {
    // Assign whole-program constructor IDs (with `RTS_CONS` fixed at `0..RTS_CONS.len()`).
    // Intern referenced constructors in `con_groups` order first so every ADT's constructors
    // get contiguous IDs and static `>= 8`-alt jump tables stay compact in `.rodata`.
    let mut referenced: FxHashSet<&str> = FxHashSet::default();
    for c in &info.nullary_cons {
        referenced.insert(c.as_str());
    }
    for meta in metas {
        for c in &meta.cons {
            referenced.insert(c.as_str());
        }
        for c in &meta.nullary_cons {
            referenced.insert(c.as_str());
        }
        for (_, c, _) in &meta.selectors {
            referenced.insert(c.as_str());
        }
        for sw in &meta.con_switches {
            for (c, _) in &sw.entries {
                referenced.insert(c.as_str());
            }
        }
    }
    let mut con_ids: HashMap<String, u32> = HashMap::default();
    let mut cons: Vec<String> = Vec::new();
    let mut intern_con = |name: &str| -> u32 {
        if let Some(&id) = con_ids.get(name) {
            return id;
        }
        let id = cons.len() as u32;
        con_ids.insert(name.to_string(), id);
        cons.push(name.to_string());
        id
    };
    for &c in super::RTS_CONS {
        intern_con(c);
    }
    for group in view.con_groups {
        for c in group {
            if referenced.contains(c.as_str()) {
                intern_con(c);
            }
        }
    }
    for meta in metas {
        for sw in &meta.con_switches {
            for (c, _) in &sw.entries {
                intern_con(c);
            }
        }
    }
    let mut all_nullary_cons: BTreeSet<String> = BTreeSet::new();
    for c in &info.nullary_cons {
        intern_con(c);
        all_nullary_cons.insert(c.clone());
    }
    for meta in metas {
        for c in &meta.cons {
            intern_con(c);
        }
        for c in &meta.nullary_cons {
            intern_con(c);
            all_nullary_cons.insert(c.clone());
        }
        for (_, c, _) in &meta.selectors {
            intern_con(c);
        }
    }

    // Assign whole-program primitive IDs.
    let mut prim_ids: HashMap<String, u32> = HashMap::default();
    let mut prims: Vec<String> = Vec::new();
    for meta in metas {
        for p in &meta.prims {
            if !prim_ids.contains_key(p) {
                let id = prims.len() as u32;
                prim_ids.insert(p.clone(), id);
                prims.push(p.clone());
            }
        }
    }

    let bodies_count: usize = metas.iter().map(|m| m.bodies.len()).sum();
    let rts: Vec<(&'a str, u32)> = super::runtime_globals(view.index);

    // Filter per-unit unfiltered SRTs against this program's `info.caf_coll`.
    let empty_set: super::srt::Set = Vec::new().into();
    let mut caf_sets: Vec<super::srt::Set> = vec![empty_set.clone()];
    let mut caf_ids: HashMap<super::srt::Set, u32> = [(empty_set, 0)].into_iter().collect();
    let mut caf_id = |set: super::srt::Set| -> u32 {
        if let Some(&id) = caf_ids.get(&set) {
            return id;
        }
        let id = caf_sets.len() as u32;
        caf_ids.insert(set.clone(), id);
        caf_sets.push(set);
        id
    };
    let mut caf_body_ids: Vec<u32> = Vec::with_capacity(bodies_count);
    let mut caf_rets: Vec<(&'a str, u32)> = Vec::new();
    for meta in metas {
        let mapped: Vec<Option<u32>> = meta
            .global_names
            .iter()
            .map(|name| view.index.get(name).copied().filter(|&gi| info.caf_coll[gi as usize]))
            .collect();
        let mut body_lens: Vec<usize> = Vec::with_capacity(meta.bodies.len());
        for (_, _, raw_srt) in &meta.bodies {
            let mut v: Vec<u32> = raw_srt.iter().filter_map(|&idx| mapped[idx as usize]).collect();
            v.sort_unstable();
            v.dedup();
            body_lens.push(v.len());
            let id = caf_id(v.into());
            caf_body_ids.push(id);
        }
        for (ret_sym, body_idx, raw_ret_srt) in &meta.rets {
            let mut v: Vec<u32> =
                raw_ret_srt.iter().filter_map(|&idx| mapped[idx as usize]).collect();
            v.sort_unstable();
            v.dedup();
            if v.len() < body_lens[*body_idx as usize] {
                let id = caf_id(v.into());
                caf_rets.push((ret_sym.as_str(), id));
            }
        }
    }
    assert_eq!(caf_body_ids.len(), bodies_count, "internal: a body without its table");

    let mut selectors: Vec<(&'a str, u32, u32)> = Vec::new();
    for meta in metas {
        for (sym, con_name, field_word) in &meta.selectors {
            let cid = con_ids[con_name];
            selectors.push((sym.as_str(), cid, *field_word));
        }
    }

    let mut con_switches: Vec<GlueConSwitch<'a>> = Vec::new();
    for meta in metas {
        for sw in &meta.con_switches {
            if sw.entries.is_empty() {
                continue;
            }
            let mut min_id = u32::MAX;
            let mut max_id = 0u32;
            for (cname, _) in &sw.entries {
                let id = con_ids[cname];
                min_id = min_id.min(id);
                max_id = max_id.max(id);
            }
            let span = (max_id - min_id) as usize + 1;
            let mut targets = vec![sw.default_sym.as_str(); span];
            // Fill in reverse so earlier alternatives win on duplicate constructors.
            for (cname, alt_sym) in sw.entries.iter().rev() {
                let id = con_ids[cname];
                targets[(id - min_id) as usize] = alt_sym.as_str();
            }
            con_switches.push(GlueConSwitch {
                prefix: sw.prefix.as_str(),
                min_id,
                span,
                targets,
            });
        }
    }

    let main_index = view
        .index
        .get("hsc$main")
        .or_else(|| view.index.get(crate::core::MAIN_ENTRY))
        .or_else(|| view.index.get("Main.main"))
        .copied()
        .unwrap_or(0);

    GlueData {
        cons,
        con_ids,
        all_nullary_cons,
        prims,
        bodies_count,
        rts,
        caf_sets,
        caf_body_ids,
        caf_rets,
        selectors,
        con_switches,
        main_index,
    }
}

fn slot_sym_fast(name: &str, entry_sym: &str) -> String {
    if let Some(hex) = entry_sym.strip_prefix("hs_e_") {
        format!("hs_s_{hex}")
    } else {
        objcache::slot_sym(name)
    }
}

fn escape_ascii(s: &str) -> String {
    let mut out = String::with_capacity(s.len());
    for &b in s.as_bytes() {
        match b {
            b'"' => out.push_str("\\\""),
            b'\\' => out.push_str("\\\\"),
            0x20..=0x7e => out.push(b as char),
            _ => {
                let _ = write!(out, "\\{:03o}", b);
            }
        }
    }
    out
}

/// Generates text assembly for `glue.s` (used when `HSC_DEBUG` is enabled, on non-Linux-x86-64
/// targets, or when `HSC_NO_DIRECT_GLUE` is set).
pub(crate) fn gen_glue_asm(
    view: &GlueProgramView<'_>,
    info: &ProgramGlobalInfo,
    metas: &[UnitMeta],
) -> String {
    let data = prepare_glue_data(view, info, metas);
    let mut out = String::with_capacity((view.global_names.len() * 128).max(16384));

    out.push_str("    .text\n    .globl hsc_code_end\nhsc_code_end:\n    nop\n");

    for (id, name) in data.cons.iter().enumerate() {
        let sym = objcache::con_sym(name);
        let _ = writeln!(out, "    .globl {sym}\n    .set {sym}, {id}");
    }
    for (id, name) in data.prims.iter().enumerate() {
        let sym = objcache::prim_sym(name);
        let _ = writeln!(out, "    .globl {sym}\n    .set {sym}, {id}");
    }

    out.push_str("    .section .rodata\n    .p2align 3\n");
    out.push_str("hsc_globals:\n");
    for (&arity, entry_sym) in view.global_arities.iter().zip(&info.entry_syms) {
        let kind = if arity > 0 { arity as i32 } else { -1 };
        let _ = writeln!(out, "    .long {kind}, {entry_sym} - hsc_globals");
    }

    if !data.all_nullary_cons.is_empty() {
        out.push_str("    .p2align 3\n");
        for name in &data.all_nullary_cons {
            let id = data.con_ids[name];
            let sym = objcache::con0_sym(name);
            let hdr = codegen::header(codegen::CON, 0, id as u64);
            let _ = writeln!(out, "    .globl {sym}\n{sym}:\n    .quad {hdr}, 0");
        }
    }

    out.push_str("    .p2align 2\nhsc_con_names:\n");
    let mut off = data.cons.len() * 8;
    for n in &data.cons {
        let _ = writeln!(out, "    .long {off}, {}", n.len());
        off += n.len();
    }
    for n in &data.cons {
        if !n.is_empty() {
            let _ = writeln!(out, "    .ascii \"{}\"", escape_ascii(n));
        }
    }
    out.push_str("hsc_con_tags:\n");
    for chunk in data.cons.chunks(32) {
        let row: Vec<String> = chunk
            .iter()
            .map(|n| {
                view.con_tags
                    .get(n)
                    .map(|&(t, _)| t)
                    .unwrap_or_else(|| super::stg::default_con_tag(n).0)
                    .to_string()
            })
            .collect();
        let _ = writeln!(out, "    .byte {}", row.join(", "));
    }

    out.push_str("    .p2align 2\nhsc_prim_names:\n");
    let mut off = data.prims.len() * 8;
    for n in &data.prims {
        let _ = writeln!(out, "    .long {off}, {}", n.len());
        off += n.len();
    }
    for n in &data.prims {
        if !n.is_empty() {
            let _ = writeln!(out, "    .ascii \"{}\"", escape_ascii(n));
        }
    }

    out.push_str("    .p2align 2\n    .globl hsc_body_table\nhsc_body_table:\n");
    let mut off = data.bodies_count * 12;
    for meta in metas {
        for (sym, name, _) in &meta.bodies {
            let _ = writeln!(out, "    .long {sym} - hsc_body_table, {off}, {}", name.len());
            off += name.len();
        }
    }
    for meta in metas {
        for (_, name, _) in &meta.bodies {
            if !name.is_empty() {
                let _ = writeln!(out, "    .ascii \"{}\"", escape_ascii(name));
            }
        }
    }
    let _ = writeln!(
        out,
        "    .p2align 3\n    .globl hsc_nbodies\nhsc_nbodies:\n    .quad {}",
        data.bodies_count
    );

    out.push_str("    .p2align 2\nhsc_rts_globals:\n");
    let mut off = data.rts.len() * 12;
    for (n, idx) in &data.rts {
        let _ = writeln!(out, "    .long {off}, {}, {idx}", n.len());
        off += n.len();
    }
    for (n, _) in &data.rts {
        if !n.is_empty() {
            let _ = writeln!(out, "    .ascii \"{}\"", escape_ascii(n));
        }
    }

    out.push_str("    .p2align 2\nhsc_caf_pool:\n");
    for set in &data.caf_sets {
        for chunk in set.chunks(16) {
            let row: Vec<String> = chunk.iter().map(|x| x.to_string()).collect();
            let _ = writeln!(out, "    .long {}", row.join(", "));
        }
    }
    out.push_str("    .p2align 2\nhsc_caf_sets:\n");
    let mut off = 0usize;
    for set in &data.caf_sets {
        let _ = writeln!(out, "    .long {off}, {}", set.len());
        off += set.len();
    }
    out.push_str("    .p2align 2\nhsc_caf_body:\n");
    for chunk in data.caf_body_ids.chunks(16) {
        let row: Vec<String> = chunk.iter().map(|x| x.to_string()).collect();
        let _ = writeln!(out, "    .long {}", row.join(", "));
    }
    out.push_str("    .p2align 2\nhsc_caf_rets:\n");
    for (sym, id) in &data.caf_rets {
        let _ = writeln!(out, "    .long {sym} - hsc_caf_rets, {id}");
    }
    out.push_str("hsc_caf_coll:\n");
    for chunk in info.caf_coll.chunks(8 * 32) {
        let row: Vec<String> = chunk
            .chunks(8)
            .map(|bits| bits.iter().enumerate().fold(0u8, |b, (i, &on)| b | ((on as u8) << i)).to_string())
            .collect();
        let _ = writeln!(out, "    .byte {}", row.join(", "));
    }

    out.push_str("    .p2align 2\nhsc_selectors:\n");
    for (sym, cid, field_word) in &data.selectors {
        let _ = writeln!(out, "    .long {sym} - hsc_selectors, {cid}, {field_word}");
    }

    for sw in &data.con_switches {
        let _ = writeln!(out, "    .globl {0}_min\n    .set {0}_min, {1}", sw.prefix, sw.min_id);
        let _ = writeln!(out, "    .globl {0}_span\n    .set {0}_span, {1}", sw.prefix, sw.span);
        let _ = writeln!(out, "    .p2align 2\n    .globl {0}_jt\n{0}_jt:", sw.prefix);
        for target in &sw.targets {
            let _ = writeln!(out, "    .long {target} - {0}_jt", sw.prefix);
        }
    }

    out.push_str("    .section .bss\n    .p2align 3\nhsc_global_slots:\n");
    for (name, entry_sym) in view.global_names.iter().zip(&info.entry_syms) {
        let sym = slot_sym_fast(name, entry_sym);
        let _ = writeln!(out, "    .globl {sym}\n{sym}:\n    .zero 8");
    }

    out.push_str("    .section .data.rel.ro,\"aw\",@progbits\n    .p2align 3\n");
    let _ = writeln!(
        out,
        "    .globl hsc_table\nhsc_table:\n    .quad hsc_globals, {}, hsc_con_names, {}, hsc_prim_names, {}, {}, hsc_body_table, {}, hsc_rts_globals, {}, hsc_selectors, {}, hsc_caf_pool, hsc_caf_sets, {}, hsc_caf_body, hsc_caf_rets, {}, hsc_caf_coll, hsc_code_end, hsc_global_slots, hsc_con_tags",
        view.global_names.len(),
        data.cons.len(),
        data.prims.len(),
        data.main_index,
        data.bodies_count,
        data.rts.len(),
        data.selectors.len(),
        data.caf_sets.len(),
        data.caf_rets.len(),
    );
    out.push_str("    .section .note.GNU-stack,\"\",@progbits\n");
    out
}

// ----- direct ELF64 x86-64 relocatable object writer ---------------------------------------

const SHN_UNDEF: u16 = 0;
const SHN_ABS: u16 = 0xfff1;

const SEC_TEXT: u16 = 1;
const SEC_RODATA: u16 = 2;
const SEC_BSS: u16 = 3;
const SEC_DATA_REL_RO: u16 = 4;
// 5: .note.GNU-stack, 6: .rela.rodata, 7: .rela.data.rel.ro
const SEC_SYMTAB: u16 = 8;
const SEC_STRTAB: u16 = 9;
const SEC_SHSTRTAB: u16 = 10;
const NUM_SECTIONS: u16 = 11;

// 1: .text section sym, 4: .data.rel.ro section sym
const SYM_SEC_RODATA: u32 = 2;
const SYM_SEC_BSS: u32 = 3;
const FIRST_GLOBAL_SYM: u32 = 5;

const STB_LOCAL: u8 = 0;
const STB_GLOBAL: u8 = 1;
const STT_NOTYPE: u8 = 0;
const STT_SECTION: u8 = 3;

const SHT_NULL: u32 = 0;
const SHT_PROGBITS: u32 = 1;
const SHT_SYMTAB: u32 = 2;
const SHT_STRTAB: u32 = 3;
const SHT_RELA: u32 = 4;
const SHT_NOBITS: u32 = 8;

const SHF_WRITE: u64 = 0x1;
const SHF_ALLOC: u64 = 0x2;
const SHF_EXECINSTR: u64 = 0x4;
const SHF_INFO_LINK: u64 = 0x40;

const R_X86_64_64: u32 = 1;
const R_X86_64_PC32: u32 = 2;

struct ElfSym {
    name_off: u32,
    info: u8,
    shndx: u16,
    value: u64,
}

struct ElfRela {
    offset: u64,
    sym: u32,
    rtype: u32,
    addend: i64,
}

struct SymTable {
    syms: Vec<ElfSym>,
    strtab: Vec<u8>,
    externs: HashMap<String, u32>,
}

impl SymTable {
    fn new(est_syms: usize) -> Self {
        let mut syms = Vec::with_capacity(est_syms);
        // 0: STN_UNDEF
        syms.push(ElfSym { name_off: 0, info: 0, shndx: SHN_UNDEF, value: 0 });
        // 1..=4: local section symbols for .text, .rodata, .bss, .data.rel.ro
        for sec in [SEC_TEXT, SEC_RODATA, SEC_BSS, SEC_DATA_REL_RO] {
            syms.push(ElfSym {
                name_off: 0,
                info: (STB_LOCAL << 4) | STT_SECTION,
                shndx: sec,
                value: 0,
            });
        }
        let mut strtab = Vec::with_capacity(est_syms * 40);
        strtab.push(0);
        Self { syms, strtab, externs: crate::fx::map_with_capacity(est_syms) }
    }

    fn add_str(&mut self, s: &str) -> u32 {
        let off = self.strtab.len() as u32;
        self.strtab.extend_from_slice(s.as_bytes());
        self.strtab.push(0);
        off
    }

    fn define_global(&mut self, name: &str, shndx: u16, value: u64) -> u32 {
        let name_off = self.add_str(name);
        let idx = self.syms.len() as u32;
        self.syms.push(ElfSym {
            name_off,
            info: (STB_GLOBAL << 4) | STT_NOTYPE,
            shndx,
            value,
        });
        idx
    }

    fn intern_extern(&mut self, name: &str) -> u32 {
        if let Some(&idx) = self.externs.get(name) {
            return idx;
        }
        let name_off = self.add_str(name);
        let idx = self.syms.len() as u32;
        self.syms.push(ElfSym {
            name_off,
            info: (STB_GLOBAL << 4) | STT_NOTYPE,
            shndx: SHN_UNDEF,
            value: 0,
        });
        self.externs.insert(name.to_string(), idx);
        idx
    }
}

#[inline]
fn align_vec(buf: &mut Vec<u8>, align: usize) {
    let rem = buf.len() & (align - 1);
    if rem != 0 {
        buf.resize(buf.len() + (align - rem), 0);
    }
}

/// Emits a complete Linux x86-64 ELF64 relocatable object (`glue.o`) directly in memory,
/// eliminating assembly text formatting and spawning `as`.
pub(crate) fn gen_glue_elf64(
    view: &GlueProgramView<'_>,
    info: &ProgramGlobalInfo,
    metas: &[UnitMeta],
) -> Vec<u8> {
    let data = prepare_glue_data(view, info, metas);
    let n_globals = view.global_names.len();
    let est_syms = n_globals * 2 + data.bodies_count + data.cons.len() * 2 + data.prims.len() + 64;
    let mut symtab = SymTable::new(est_syms);

    // 1. `.text`: single `nop`, defining `hsc_code_end`.
    let text_bytes: [u8; 1] = [0x90];
    let sym_code_end = symtab.define_global("hsc_code_end", SEC_TEXT, 0);

    // 2. Absolute symbols (`SHN_ABS`) for constructor and primitive IDs.
    for (id, name) in data.cons.iter().enumerate() {
        let sym = objcache::con_sym(name);
        symtab.define_global(&sym, SHN_ABS, id as u64);
    }
    for (id, name) in data.prims.iter().enumerate() {
        let sym = objcache::prim_sym(name);
        symtab.define_global(&sym, SHN_ABS, id as u64);
    }

    // 3. `.rodata` + `.rela.rodata`.
    let mut rodata: Vec<u8> = Vec::with_capacity((n_globals * 32 + data.bodies_count * 48).max(4096));
    let mut rodata_relas: Vec<ElfRela> =
        Vec::with_capacity(n_globals + data.bodies_count + data.caf_rets.len() + data.selectors.len());

    // 3a. `hsc_globals`: `[i32 kind, i32 (entry_sym - hsc_globals)] * n_globals`
    let off_globals = rodata.len();
    for (&arity, entry_sym) in view.global_arities.iter().zip(&info.entry_syms) {
        let kind = if arity > 0 { arity as i32 } else { -1 };
        rodata.extend_from_slice(&kind.to_le_bytes());
        let rel_off = rodata.len();
        rodata.extend_from_slice(&0u32.to_le_bytes());
        let sym = symtab.intern_extern(entry_sym);
        rodata_relas.push(ElfRela {
            offset: rel_off as u64,
            sym,
            rtype: R_X86_64_PC32,
            addend: (rel_off - off_globals) as i64,
        });
    }

    // 3b. Static nullary constructor cells (`hs_c0_*`).
    if !data.all_nullary_cons.is_empty() {
        align_vec(&mut rodata, 8);
        for name in &data.all_nullary_cons {
            let id = data.con_ids[name];
            let sym = objcache::con0_sym(name);
            let sym_off = rodata.len() as u64;
            symtab.define_global(&sym, SEC_RODATA, sym_off);
            let hdr = codegen::header(codegen::CON, 0, id as u64);
            rodata.extend_from_slice(&hdr.to_le_bytes());
            rodata.extend_from_slice(&0u64.to_le_bytes());
        }
    }

    // 3c. `hsc_con_names` and `hsc_con_tags`.
    align_vec(&mut rodata, 4);
    let off_con_names = rodata.len();
    let mut str_off = data.cons.len() * 8;
    for n in &data.cons {
        rodata.extend_from_slice(&(str_off as u32).to_le_bytes());
        rodata.extend_from_slice(&(n.len() as u32).to_le_bytes());
        str_off += n.len();
    }
    for n in &data.cons {
        rodata.extend_from_slice(n.as_bytes());
    }
    let off_con_tags = rodata.len();
    for n in &data.cons {
        let tag = view
            .con_tags
            .get(n)
            .map(|&(t, _)| t)
            .unwrap_or_else(|| super::stg::default_con_tag(n).0);
        rodata.push(tag);
    }

    // 3d. `hsc_prim_names`.
    align_vec(&mut rodata, 4);
    let off_prim_names = rodata.len();
    let mut str_off = data.prims.len() * 8;
    for n in &data.prims {
        rodata.extend_from_slice(&(str_off as u32).to_le_bytes());
        rodata.extend_from_slice(&(n.len() as u32).to_le_bytes());
        str_off += n.len();
    }
    for n in &data.prims {
        rodata.extend_from_slice(n.as_bytes());
    }

    // 3e. `hsc_body_table` and `hsc_nbodies`.
    align_vec(&mut rodata, 4);
    let off_body_table = rodata.len();
    let sym_body_table = symtab.define_global("hsc_body_table", SEC_RODATA, off_body_table as u64);
    let mut str_off = data.bodies_count * 12;
    for meta in metas {
        for (sym_name, name, _) in &meta.bodies {
            let rel_off = rodata.len();
            rodata.extend_from_slice(&0u32.to_le_bytes());
            let sym = symtab.intern_extern(sym_name);
            rodata_relas.push(ElfRela {
                offset: rel_off as u64,
                sym,
                rtype: R_X86_64_PC32,
                addend: (rel_off - off_body_table) as i64,
            });
            rodata.extend_from_slice(&(str_off as u32).to_le_bytes());
            rodata.extend_from_slice(&(name.len() as u32).to_le_bytes());
            str_off += name.len();
        }
    }
    for meta in metas {
        for (_, name, _) in &meta.bodies {
            rodata.extend_from_slice(name.as_bytes());
        }
    }
    align_vec(&mut rodata, 8);
    let off_nbodies = rodata.len();
    symtab.define_global("hsc_nbodies", SEC_RODATA, off_nbodies as u64);
    rodata.extend_from_slice(&(data.bodies_count as u64).to_le_bytes());

    // 3f. `hsc_rts_globals`.
    align_vec(&mut rodata, 4);
    let off_rts_globals = rodata.len();
    let mut str_off = data.rts.len() * 12;
    for (n, idx) in &data.rts {
        rodata.extend_from_slice(&(str_off as u32).to_le_bytes());
        rodata.extend_from_slice(&(n.len() as u32).to_le_bytes());
        rodata.extend_from_slice(&idx.to_le_bytes());
        str_off += n.len();
    }
    for (n, _) in &data.rts {
        rodata.extend_from_slice(n.as_bytes());
    }

    // 3g. `hsc_caf_pool`, `hsc_caf_sets`, `hsc_caf_body`, `hsc_caf_rets`, `hsc_caf_coll`.
    align_vec(&mut rodata, 4);
    let off_caf_pool = rodata.len();
    for set in &data.caf_sets {
        for &x in set.iter() {
            rodata.extend_from_slice(&x.to_le_bytes());
        }
    }
    align_vec(&mut rodata, 4);
    let off_caf_sets = rodata.len();
    let mut pool_off = 0u32;
    for set in &data.caf_sets {
        rodata.extend_from_slice(&pool_off.to_le_bytes());
        rodata.extend_from_slice(&(set.len() as u32).to_le_bytes());
        pool_off += set.len() as u32;
    }
    align_vec(&mut rodata, 4);
    let off_caf_body = rodata.len();
    for &id in &data.caf_body_ids {
        rodata.extend_from_slice(&id.to_le_bytes());
    }
    align_vec(&mut rodata, 4);
    let off_caf_rets = rodata.len();
    for &(sym_name, id) in &data.caf_rets {
        let rel_off = rodata.len();
        rodata.extend_from_slice(&0u32.to_le_bytes());
        let sym = symtab.intern_extern(sym_name);
        rodata_relas.push(ElfRela {
            offset: rel_off as u64,
            sym,
            rtype: R_X86_64_PC32,
            addend: (rel_off - off_caf_rets) as i64,
        });
        rodata.extend_from_slice(&id.to_le_bytes());
    }
    let off_caf_coll = rodata.len();
    for bits in info.caf_coll.chunks(8) {
        let byte = bits.iter().enumerate().fold(0u8, |b, (i, &on)| b | ((on as u8) << i));
        rodata.push(byte);
    }

    // 3h. `hsc_selectors`.
    align_vec(&mut rodata, 4);
    let off_selectors = rodata.len();
    for &(sym_name, cid, field_word) in &data.selectors {
        let rel_off = rodata.len();
        rodata.extend_from_slice(&0u32.to_le_bytes());
        let sym = symtab.intern_extern(sym_name);
        rodata_relas.push(ElfRela {
            offset: rel_off as u64,
            sym,
            rtype: R_X86_64_PC32,
            addend: (rel_off - off_selectors) as i64,
        });
        rodata.extend_from_slice(&cid.to_le_bytes());
        rodata.extend_from_slice(&field_word.to_le_bytes());
    }

    // 3i. Constructor switch jump tables (`hs_sw_*_{min,span,jt}`).
    for sw in &data.con_switches {
        symtab.define_global(&format!("{}_min", sw.prefix), SHN_ABS, sw.min_id as u64);
        symtab.define_global(&format!("{}_span", sw.prefix), SHN_ABS, sw.span as u64);
        align_vec(&mut rodata, 4);
        let jt_off = rodata.len();
        symtab.define_global(&format!("{}_jt", sw.prefix), SEC_RODATA, jt_off as u64);
        for &target in &sw.targets {
            let rel_off = rodata.len();
            rodata.extend_from_slice(&0u32.to_le_bytes());
            let sym = symtab.intern_extern(target);
            rodata_relas.push(ElfRela {
                offset: rel_off as u64,
                sym,
                rtype: R_X86_64_PC32,
                addend: (rel_off - jt_off) as i64,
            });
        }
    }

    // 4. `.bss`: `hsc_global_slots` (`n_globals * 8` bytes, zero-initialized).
    let bss_size = (n_globals * 8) as u64;
    for (i, (name, entry_sym)) in view.global_names.iter().zip(&info.entry_syms).enumerate() {
        let sym = slot_sym_fast(name, entry_sym);
        symtab.define_global(&sym, SEC_BSS, (i * 8) as u64);
    }

    // 5. `.data.rel.ro` + `.rela.data.rel.ro`: `hsc_table` (23 u64 words = 184 bytes).
    symtab.define_global("hsc_table", SEC_DATA_REL_RO, 0);
    let mut data_rel_ro: Vec<u8> = Vec::with_capacity(23 * 8);
    let mut data_rel_ro_relas: Vec<ElfRela> = Vec::with_capacity(14);
    let push_ptr = |buf: &mut Vec<u8>, relas: &mut Vec<ElfRela>, sym: u32, addend: usize| {
        let off = buf.len() as u64;
        buf.extend_from_slice(&0u64.to_le_bytes());
        relas.push(ElfRela { offset: off, sym, rtype: R_X86_64_64, addend: addend as i64 });
    };
    let push_val = |buf: &mut Vec<u8>, v: u64| {
        buf.extend_from_slice(&v.to_le_bytes());
    };
    push_ptr(&mut data_rel_ro, &mut data_rel_ro_relas, SYM_SEC_RODATA, off_globals);
    push_val(&mut data_rel_ro, n_globals as u64);
    push_ptr(&mut data_rel_ro, &mut data_rel_ro_relas, SYM_SEC_RODATA, off_con_names);
    push_val(&mut data_rel_ro, data.cons.len() as u64);
    push_ptr(&mut data_rel_ro, &mut data_rel_ro_relas, SYM_SEC_RODATA, off_prim_names);
    push_val(&mut data_rel_ro, data.prims.len() as u64);
    push_val(&mut data_rel_ro, data.main_index as u64);
    push_ptr(&mut data_rel_ro, &mut data_rel_ro_relas, sym_body_table, 0);
    push_val(&mut data_rel_ro, data.bodies_count as u64);
    push_ptr(&mut data_rel_ro, &mut data_rel_ro_relas, SYM_SEC_RODATA, off_rts_globals);
    push_val(&mut data_rel_ro, data.rts.len() as u64);
    push_ptr(&mut data_rel_ro, &mut data_rel_ro_relas, SYM_SEC_RODATA, off_selectors);
    push_val(&mut data_rel_ro, data.selectors.len() as u64);
    push_ptr(&mut data_rel_ro, &mut data_rel_ro_relas, SYM_SEC_RODATA, off_caf_pool);
    push_ptr(&mut data_rel_ro, &mut data_rel_ro_relas, SYM_SEC_RODATA, off_caf_sets);
    push_val(&mut data_rel_ro, data.caf_sets.len() as u64);
    push_ptr(&mut data_rel_ro, &mut data_rel_ro_relas, SYM_SEC_RODATA, off_caf_body);
    push_ptr(&mut data_rel_ro, &mut data_rel_ro_relas, SYM_SEC_RODATA, off_caf_rets);
    push_val(&mut data_rel_ro, data.caf_rets.len() as u64);
    push_ptr(&mut data_rel_ro, &mut data_rel_ro_relas, SYM_SEC_RODATA, off_caf_coll);
    push_ptr(&mut data_rel_ro, &mut data_rel_ro_relas, sym_code_end, 0);
    push_ptr(&mut data_rel_ro, &mut data_rel_ro_relas, SYM_SEC_BSS, 0);
    push_ptr(&mut data_rel_ro, &mut data_rel_ro_relas, SYM_SEC_RODATA, off_con_tags);
    debug_assert_eq!(data_rel_ro.len(), 23 * 8);

    // 6. `.shstrtab`.
    const SHSTRTAB: &[u8] =
        b"\0.text\0.rodata\0.bss\0.data.rel.ro\0.note.GNU-stack\0.rela.rodata\0.rela.data.rel.ro\0.symtab\0.strtab\0.shstrtab\0";
    const OFF_TEXT_NAME: u32 = 1;
    const OFF_RODATA_NAME: u32 = 7;
    const OFF_BSS_NAME: u32 = 15;
    const OFF_DATA_REL_RO_NAME: u32 = 20;
    const OFF_NOTE_NAME: u32 = 33;
    const OFF_RELA_RODATA_NAME: u32 = 49;
    const OFF_RELA_DATA_REL_RO_NAME: u32 = 62;
    const OFF_SYMTAB_NAME: u32 = 80;
    const OFF_STRTAB_NAME: u32 = 88;
    const OFF_SHSTRTAB_NAME: u32 = 96;

    // 7. Compute file layout and serialize ELF64 bytes.
    let align_up = |v: usize, a: usize| (v + a - 1) & !(a - 1);
    const EHDR_SIZE: usize = 64;
    let text_off = EHDR_SIZE;
    let rodata_off = align_up(text_off + text_bytes.len(), 8);
    let data_rel_ro_off = align_up(rodata_off + rodata.len(), 8);
    let note_off = data_rel_ro_off + data_rel_ro.len();
    let rela_rodata_off = align_up(note_off, 8);
    let rela_rodata_size = rodata_relas.len() * 24;
    let rela_data_rel_ro_off = align_up(rela_rodata_off + rela_rodata_size, 8);
    let rela_data_rel_ro_size = data_rel_ro_relas.len() * 24;
    let symtab_off = align_up(rela_data_rel_ro_off + rela_data_rel_ro_size, 8);
    let symtab_size = symtab.syms.len() * 24;
    let strtab_off = symtab_off + symtab_size;
    let shstrtab_off = strtab_off + symtab.strtab.len();
    let shdrs_off = align_up(shstrtab_off + SHSTRTAB.len(), 8);
    let total_size = shdrs_off + (NUM_SECTIONS as usize) * 64;

    let mut buf = Vec::with_capacity(total_size);
    let push_u16 = |b: &mut Vec<u8>, v: u16| b.extend_from_slice(&v.to_le_bytes());
    let push_u32 = |b: &mut Vec<u8>, v: u32| b.extend_from_slice(&v.to_le_bytes());
    let push_u64 = |b: &mut Vec<u8>, v: u64| b.extend_from_slice(&v.to_le_bytes());
    let push_i64 = |b: &mut Vec<u8>, v: i64| b.extend_from_slice(&v.to_le_bytes());

    // Elf64_Ehdr
    buf.extend_from_slice(&[
        0x7f, b'E', b'L', b'F',
        2, // ELFCLASS64
        1, // ELFDATA2LSB
        1, // EV_CURRENT
        0, // ELFOSABI_NONE
        0, 0, 0, 0, 0, 0, 0, 0,
    ]);
    push_u16(&mut buf, 1); // ET_REL
    push_u16(&mut buf, 62); // EM_X86_64
    push_u32(&mut buf, 1); // EV_CURRENT
    push_u64(&mut buf, 0); // e_entry
    push_u64(&mut buf, 0); // e_phoff
    push_u64(&mut buf, shdrs_off as u64); // e_shoff
    push_u32(&mut buf, 0); // e_flags
    push_u16(&mut buf, EHDR_SIZE as u16); // e_ehsize
    push_u16(&mut buf, 0); // e_phentsize
    push_u16(&mut buf, 0); // e_phnum
    push_u16(&mut buf, 64); // e_shentsize
    push_u16(&mut buf, NUM_SECTIONS); // e_shnum
    push_u16(&mut buf, SEC_SHSTRTAB); // e_shstrndx
    debug_assert_eq!(buf.len(), text_off);

    // .text
    buf.extend_from_slice(&text_bytes);
    // .rodata
    buf.resize(rodata_off, 0);
    buf.extend_from_slice(&rodata);
    // .data.rel.ro
    buf.resize(data_rel_ro_off, 0);
    buf.extend_from_slice(&data_rel_ro);
    // .rela.rodata
    buf.resize(rela_rodata_off, 0);
    for r in &rodata_relas {
        push_u64(&mut buf, r.offset);
        push_u64(&mut buf, ((r.sym as u64) << 32) | (r.rtype as u64));
        push_i64(&mut buf, r.addend);
    }
    // .rela.data.rel.ro
    buf.resize(rela_data_rel_ro_off, 0);
    for r in &data_rel_ro_relas {
        push_u64(&mut buf, r.offset);
        push_u64(&mut buf, ((r.sym as u64) << 32) | (r.rtype as u64));
        push_i64(&mut buf, r.addend);
    }
    // .symtab
    buf.resize(symtab_off, 0);
    for s in &symtab.syms {
        push_u32(&mut buf, s.name_off);
        buf.push(s.info);
        buf.push(0); // STV_DEFAULT
        push_u16(&mut buf, s.shndx);
        push_u64(&mut buf, s.value);
        push_u64(&mut buf, 0); // st_size
    }
    // .strtab
    debug_assert_eq!(buf.len(), strtab_off);
    buf.extend_from_slice(&symtab.strtab);
    // .shstrtab
    debug_assert_eq!(buf.len(), shstrtab_off);
    buf.extend_from_slice(SHSTRTAB);
    // Section header table
    buf.resize(shdrs_off, 0);

    #[allow(clippy::too_many_arguments)]
    let push_shdr = |b: &mut Vec<u8>,
                     sh_name: u32,
                     sh_type: u32,
                     sh_flags: u64,
                     sh_offset: u64,
                     sh_size: u64,
                     sh_link: u32,
                     sh_info: u32,
                     sh_addralign: u64,
                     sh_entsize: u64| {
        push_u32(b, sh_name);
        push_u32(b, sh_type);
        push_u64(b, sh_flags);
        push_u64(b, 0); // sh_addr
        push_u64(b, sh_offset);
        push_u64(b, sh_size);
        push_u32(b, sh_link);
        push_u32(b, sh_info);
        push_u64(b, sh_addralign);
        push_u64(b, sh_entsize);
    };

    // 0: NULL
    push_shdr(&mut buf, 0, SHT_NULL, 0, 0, 0, 0, 0, 0, 0);
    // 1: .text
    push_shdr(&mut buf, OFF_TEXT_NAME, SHT_PROGBITS, SHF_ALLOC | SHF_EXECINSTR, text_off as u64, text_bytes.len() as u64, 0, 0, 1, 0);
    // 2: .rodata
    push_shdr(&mut buf, OFF_RODATA_NAME, SHT_PROGBITS, SHF_ALLOC, rodata_off as u64, rodata.len() as u64, 0, 0, 8, 0);
    // 3: .bss
    push_shdr(&mut buf, OFF_BSS_NAME, SHT_NOBITS, SHF_ALLOC | SHF_WRITE, note_off as u64, bss_size, 0, 0, 8, 0);
    // 4: .data.rel.ro
    push_shdr(&mut buf, OFF_DATA_REL_RO_NAME, SHT_PROGBITS, SHF_ALLOC | SHF_WRITE, data_rel_ro_off as u64, data_rel_ro.len() as u64, 0, 0, 8, 0);
    // 5: .note.GNU-stack
    push_shdr(&mut buf, OFF_NOTE_NAME, SHT_PROGBITS, 0, note_off as u64, 0, 0, 0, 1, 0);
    // 6: .rela.rodata
    push_shdr(&mut buf, OFF_RELA_RODATA_NAME, SHT_RELA, SHF_INFO_LINK, rela_rodata_off as u64, rela_rodata_size as u64, SEC_SYMTAB as u32, SEC_RODATA as u32, 8, 24);
    // 7: .rela.data.rel.ro
    push_shdr(&mut buf, OFF_RELA_DATA_REL_RO_NAME, SHT_RELA, SHF_INFO_LINK, rela_data_rel_ro_off as u64, rela_data_rel_ro_size as u64, SEC_SYMTAB as u32, SEC_DATA_REL_RO as u32, 8, 24);
    // 8: .symtab
    push_shdr(&mut buf, OFF_SYMTAB_NAME, SHT_SYMTAB, 0, symtab_off as u64, symtab_size as u64, SEC_STRTAB as u32, FIRST_GLOBAL_SYM, 8, 24);
    // 9: .strtab
    push_shdr(&mut buf, OFF_STRTAB_NAME, SHT_STRTAB, 0, strtab_off as u64, symtab.strtab.len() as u64, 0, 0, 1, 0);
    // 10: .shstrtab
    push_shdr(&mut buf, OFF_SHSTRTAB_NAME, SHT_STRTAB, 0, shstrtab_off as u64, SHSTRTAB.len() as u64, 0, 0, 1, 0);

    debug_assert_eq!(buf.len(), total_size);
    buf
}

/// Emits `glue.o` into `build_dir`, using direct ELF64 emission on Linux x86-64 when `!debug`
/// and `HSC_NO_DIRECT_GLUE` is unset, falling back to `gen_glue_asm` + `as` otherwise.
pub(crate) fn write_glue_obj(
    view: &GlueProgramView<'_>,
    info: &ProgramGlobalInfo,
    metas: &[UnitMeta],
    build_dir: &std::path::Path,
    debug: bool,
) -> Result<std::path::PathBuf, String> {
    let glue_o = build_dir.join("glue.o");
    #[cfg(all(target_os = "linux", target_arch = "x86_64"))]
    if !debug && std::env::var_os("HSC_NO_DIRECT_GLUE").is_none() {
        let bytes = gen_glue_elf64(view, info, metas);
        std::fs::write(&glue_o, &bytes).map_err(|e| e.to_string())?;
        return Ok(glue_o);
    }
    let glue_asm = gen_glue_asm(view, info, metas);
    let glue_s = build_dir.join("glue.s");
    std::fs::write(&glue_s, &glue_asm).map_err(|e| e.to_string())?;
    drop(glue_asm);
    objcache::assemble_file(&glue_s, &glue_o)?;
    if !debug {
        let _ = std::fs::remove_file(&glue_s);
    }
    Ok(glue_o)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::native::objcache::ConSwitchMeta;
    use crate::native::stg::{Atom, SClosure, SExpr, SGlobal, SLit};

    fn mk_closure(arity: u32, body: SExpr) -> SClosure {
        SClosure {
            arity,
            captures: Vec::new(),
            raw_captures: 0,
            nslots: arity + 1,
            nraw: 0,
            raw_args: Vec::new(),
            raw_free: Vec::new(),
            ret_raw: false,
            ret_tuple: None,
            ret_sum: None,
            uses_closure: false,
            single_entry: false,
            whnf_params: 0,
            body,
        }
    }

    #[test]
    #[cfg(all(target_os = "linux", target_arch = "x86_64"))]
    fn direct_glue_elf64_matches_assembler_sections_and_relocs() {
        let globals = vec![
            SGlobal {
                name: "ModA.id".into(),
                closure: mk_closure(1, SExpr::Atom(Atom::Slot(1))),
                worker: None,
            },
            SGlobal {
                name: "ModA.empty".into(),
                closure: mk_closure(0, SExpr::Con("Builtin.[]".into(), Vec::new())),
                worker: None,
            },
            SGlobal {
                name: "Main.main".into(),
                closure: mk_closure(0, SExpr::App(Atom::Global(0), vec![Atom::Lit(SLit::Int(7))])),
                worker: None,
            },
        ];
        let index: HashMap<String, u32> =
            globals.iter().enumerate().map(|(i, g)| (g.name.clone(), i as u32)).collect();
        let prog = SProgram {
            globals,
            index,
            con_raw: HashMap::default(),
            con_tags: HashMap::default(),
            con_groups: vec![vec!["Main.C0".into(), "Main.C1".into()]],
        };
        let info = codegen::analyze_program_globals(&prog);
        let metas = vec![UnitMeta {
            global_names: vec!["Main.main".into()],
            bodies: vec![
                (objcache::entry_sym("ModA.id"), "ModA.id".into(), vec![0]),
                (objcache::entry_sym("Main.main"), "Main.main".into(), vec![0]),
            ],
            rets: vec![("hs_k_test_0".into(), 1, vec![])],
            selectors: vec![("hs_u_sel_0".into(), "Builtin.(,)".into(), 1)],
            cons: vec!["Main.C0".into(), "Main.C1".into()],
            nullary_cons: vec!["Main.C0".into()],
            prims: vec!["+#".into()],
            con_switches: vec![ConSwitchMeta {
                prefix: "hs_sw_test_0".into(),
                default_sym: "hs_sw_test_0_d".into(),
                entries: vec![
                    ("Main.C0".into(), "hs_sw_test_0_a0".into()),
                    ("Main.C1".into(), "hs_sw_test_0_a1".into()),
                ],
            }],
        }];
        let arities: Vec<u32> = prog.globals.iter().map(|g| g.closure.arity).collect();
        let view = GlueProgramView::from_program(&prog, &info, &arities);

        let elf = gen_glue_elf64(&view, &info, &metas);
        assert_eq!(&elf[0..4], b"\x7fELF");
        assert_eq!(elf[4], 2); // ELFCLASS64
        assert_eq!(elf[5], 1); // ELFDATA2LSB

        // Assemble reference `glue.s` with `as` and parse both ELF64 files directly in Rust to
        // compare `.rodata` bytes, `.data.rel.ro` bytes, and all `.rela.*` entries without
        // invoking external tools beyond `as`.
        fn rd_u16(b: &[u8], off: usize) -> u16 {
            u16::from_le_bytes(b[off..off + 2].try_into().unwrap())
        }
        fn rd_u32(b: &[u8], off: usize) -> u32 {
            u32::from_le_bytes(b[off..off + 4].try_into().unwrap())
        }
        fn rd_u64(b: &[u8], off: usize) -> u64 {
            u64::from_le_bytes(b[off..off + 8].try_into().unwrap())
        }
        fn rd_i64(b: &[u8], off: usize) -> i64 {
            i64::from_le_bytes(b[off..off + 8].try_into().unwrap())
        }
        fn rd_cstr(tab: &[u8], off: usize) -> String {
            let end = tab[off..].iter().position(|&c| c == 0).unwrap_or(tab.len() - off);
            String::from_utf8_lossy(&tab[off..off + end]).into_owned()
        }
        struct ParsedElf {
            sections: std::collections::BTreeMap<String, Vec<u8>>,
            relocs: std::collections::BTreeMap<String, Vec<(u64, u32, String, i64)>>,
        }
        fn parse_elf(bytes: &[u8]) -> ParsedElf {
            let shoff = rd_u64(bytes, 40) as usize;
            let shentsize = rd_u16(bytes, 58) as usize;
            let shnum = rd_u16(bytes, 60) as usize;
            let shstrndx = rd_u16(bytes, 62) as usize;
            let sh = |i: usize| -> (usize, u32, usize, usize, u32, u32) {
                let o = shoff + i * shentsize;
                (
                    rd_u32(bytes, o) as usize,       // sh_name
                    rd_u32(bytes, o + 4),            // sh_type
                    rd_u64(bytes, o + 24) as usize,  // sh_offset
                    rd_u64(bytes, o + 32) as usize,  // sh_size
                    rd_u32(bytes, o + 40),           // sh_link
                    rd_u32(bytes, o + 44),           // sh_info
                )
            };
            let (_, _, shstr_off, shstr_sz, _, _) = sh(shstrndx);
            let shstr = &bytes[shstr_off..shstr_off + shstr_sz];
            let sec_names: Vec<String> = (0..shnum).map(|i| rd_cstr(shstr, sh(i).0)).collect();

            let mut symtab_off = 0;
            let mut symtab_sz = 0;
            let mut strtab: &[u8] = &[];
            let mut sections = std::collections::BTreeMap::new();
            for i in 0..shnum {
                let (_, ty, off, sz, link, _) = sh(i);
                if ty == SHT_SYMTAB {
                    symtab_off = off;
                    symtab_sz = sz;
                    let (_, _, soff, ssz, _, _) = sh(link as usize);
                    strtab = &bytes[soff..soff + ssz];
                }
                if ty == SHT_PROGBITS {
                    sections.insert(sec_names[i].clone(), bytes[off..off + sz].to_vec());
                }
            }
            let sym_name = |idx: usize| -> String {
                let o = symtab_off + idx * 24;
                assert!(o + 24 <= symtab_off + symtab_sz);
                let st_name = rd_u32(bytes, o) as usize;
                let st_info = bytes[o + 4];
                let st_shndx = rd_u16(bytes, o + 6) as usize;
                if (st_info & 0xf) == STT_SECTION {
                    sec_names[st_shndx].clone()
                } else {
                    rd_cstr(strtab, st_name)
                }
            };
            let mut relocs = std::collections::BTreeMap::new();
            for i in 0..shnum {
                let (_, ty, off, sz, _, _) = sh(i);
                if ty == SHT_RELA {
                    let mut rows = Vec::new();
                    let mut p = off;
                    while p < off + sz {
                        let r_offset = rd_u64(bytes, p);
                        let r_info = rd_u64(bytes, p + 8);
                        let r_addend = rd_i64(bytes, p + 16);
                        let r_sym = (r_info >> 32) as usize;
                        let r_type = (r_info & 0xffff_ffff) as u32;
                        rows.push((r_offset, r_type, sym_name(r_sym), r_addend));
                        p += 24;
                    }
                    relocs.insert(sec_names[i].clone(), rows);
                }
            }
            ParsedElf { sections, relocs }
        }

        let tmp = std::env::temp_dir().join(format!("hsc-glue-elf-test-{}", std::process::id()));
        let _ = std::fs::create_dir_all(&tmp);
        let asm_s = tmp.join("ref.s");
        let ref_o = tmp.join("ref.o");
        std::fs::write(&asm_s, gen_glue_asm(&view, &info, &metas)).unwrap();
        let as_ok = std::process::Command::new("as")
            .args(["-o", ref_o.to_str().unwrap(), asm_s.to_str().unwrap()])
            .status()
            .is_ok_and(|s| s.success());
        if as_ok {
            let ref_bytes = std::fs::read(&ref_o).unwrap();
            let direct_elf = parse_elf(&elf);
            let ref_elf = parse_elf(&ref_bytes);
            assert_eq!(
                direct_elf.sections.get(".rodata"),
                ref_elf.sections.get(".rodata"),
                ".rodata bytes differ from `as`"
            );
            assert_eq!(
                direct_elf.sections.get(".data.rel.ro"),
                ref_elf.sections.get(".data.rel.ro"),
                ".data.rel.ro bytes differ from `as`"
            );
            assert_eq!(
                direct_elf.relocs.get(".rela.rodata"),
                ref_elf.relocs.get(".rela.rodata"),
                ".rela.rodata relocations differ from `as`"
            );
            assert_eq!(
                direct_elf.relocs.get(".rela.data.rel.ro"),
                ref_elf.relocs.get(".rela.data.rel.ro"),
                ".rela.data.rel.ro relocations differ from `as`"
            );
        }
        let _ = std::fs::remove_dir_all(&tmp);
    }
}
