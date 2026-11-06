//! C++17 source emission backend for chipi.
//!
//! [`emit_cpp`] produces one self-contained C++17 header (`#pragma once`, `namespace chipi`).
//! It decodes and disassembles the same as the [`chipi_core`] oracle and emits the same
//! operand-signature `Ops` dispatch layer as the Rust backend (an abstract `Ops` base class plus
//! `dispatch_ops`/`run_ops`), plus the same stream features: a `DisasmCtx` interface with
//! per-operand stream accessors, `stream_len` and `disasm_ctx(pc, ctx)` for `fetch(N)` and
//! `:sym`/`:rel` specs, and `scan_prefixes`/`decode_stream` (with `classify_with(word, ctx)` when
//! guards read context fields) for prefix specs. It depends only on `<cstdint>`, `<cstdio>`,
//! `<string>` (plus `<utility>`/`<cstddef>` for the stream features) and GCC/Clang's native
//! `unsigned __int128` / `__int128`.

#![forbid(unsafe_code)]

mod exprgen;
mod names;

use chipi_core::accessor::computed_accessor_names;
use chipi_core::interp::{
    fetch_expr, fetch_has_expr, fetch_width, fetched_bytes, fetched_bytes_combo, is_fetch,
};
use chipi_core::model::*;
use chipi_core::render::{segs_have_sym, FmtSpec, Seg};
use chipi_core::tree::Tree;
use chipi_core::Isa;
use exprgen::{emit_cond, emit_prefix, emit_value, Scope};
use names::{c_string, cname, computed_method, mask_u64, pascal, ret_type, sanitize};

/// Re-exported so tests and tooling can reconstruct the exact handler-method names the `Ops`
/// dispatch layer emits (keyword-sanitised, e.g. `and` -> `and_`).
pub use names::ident;
use std::collections::{BTreeMap, HashMap, HashSet};

/// The deduplicated accessor function name for one instruction's computed operand.
fn comp_acc(acc: &HashMap<(String, String), String>, inst: &Insn, c: &Computed) -> String {
    computed_method(&acc[&(inst.name.clone(), c.name.clone())])
}
use std::fmt::Write as _;

/// Emit a self-contained C++17 decoder for `isa`.
pub fn emit_cpp(isa: &Isa) -> String {
    let m = Model::new(isa);

    // Refuse the few shapes this backend still cannot evaluate at runtime with a `#error` rather
    // than emit silently divergent code.
    if let Some(reason) = cpp_unsupported(isa, &m) {
        return format!(
            "{}#error \"chipi: the C++ backend does not support {reason}\"\n",
            header(isa)
        );
    }

    let mut s = String::new();
    s.push_str(&header(isa));
    s.push_str("#pragma once\n#include <cstdint>\n#include <cstdio>\n#include <string>\n");
    if m.needs_disasm_ctx || isa.prefix.is_some() {
        s.push_str("#include <cstddef>\n#include <utility>\n");
    }
    s.push('\n');
    s.push_str("namespace chipi {\n");
    s.push_str(&preamble(&m));
    s.push_str(&opcode_consts(isa));
    s.push_str(&tag_consts(isa));
    s.push_str(&axis_consts(isa));
    s.push_str(&user_fns(isa));

    if isa.prefix.is_some() {
        s.push_str(&context_struct(isa));
    }

    s.push_str(&classify(isa, &m));
    s.push_str(&field_accessors(isa));
    s.push_str(&computed_accessors(isa, &m));
    s.push_str(&length_and_decode(isa));
    s.push_str(&ops_dispatch(isa, &m));

    if isa.prefix.is_some() {
        s.push_str(&prefix_scan_cpp(isa, &m));
    }
    if m.needs_disasm_ctx {
        s.push_str(&disasm_ctx_support_cpp(isa, &m));
    }

    s.push_str(&sub_fns_cpp(isa));
    if m.emit_display {
        s.push_str(&disasm_fn(isa, &m));
    }
    if m.needs_disasm_ctx {
        s.push_str(&disasm_ctx_fn_cpp(isa, &m));
    }

    s.push_str("} // namespace chipi\n");
    s
}

/// A reason string if the spec uses a feature the C++ backend cannot emit yet, else `None`.
/// Mirrors the Rust backend's `unsupported_var_reads`.
fn cpp_unsupported(isa: &Isa, m: &Model) -> Option<&'static str> {
    if isa.display_reads_vars() && (!m.needs_disasm_ctx || m.emit_display) {
        return Some(
            "display conditions reading decode variables outside the contextual \
             disassembler path",
        );
    }
    if isa.length_reads_vars() {
        return Some("`length` arms reading decode variables");
    }
    None
}

/// Flags derived once.
struct Model {
    modal: bool,
    has_guard: bool,
    has_computed: bool,
    needs_preamble128: bool,
    /// A `fetch` operand or a `:sym`/`:rel` placeholder needs the `DisasmCtx` path.
    needs_disasm_ctx: bool,
    /// Whether the word-level `disasm` is emitted at all (mirrors the Rust backend's gate).
    emit_display: bool,
    /// Some guard reads a prefix-assigned context field, so a `classify_with(word, ctx)`
    /// entry point is emitted next to the default-context `classify(word)`.
    ctx_guards: bool,
}

impl Model {
    fn new(isa: &Isa) -> Self {
        let modal = !isa.modes.is_empty();
        let has_guard = isa.instrs.iter().any(|i| i.guard.is_some());
        let has_computed = isa.instrs.iter().any(|i| !i.computed.is_empty());
        let needs_preamble128 =
            has_computed || !isa.fns.is_empty() || isa.length.is_some() || has_guard;

        let has_fetch = isa
            .instrs
            .iter()
            .any(|i| i.computed.iter().any(|c| is_fetch(&c.expr)));
        let needs_sym = isa
            .instrs
            .iter()
            .any(|i| i.display.iter().any(|a| segs_have_sym(&a.segs)));
        let needs_disasm_ctx = has_fetch || needs_sym;
        // The word-level disassembler needs no host context. Non-modal ISAs get it whenever
        // nothing is fetched from the stream (a `:sym` field just renders unresolved). A modal
        // ISA gets it only when it needs no `DisasmCtx` at all; the contextual path already
        // covers modal rendering there.
        let emit_display = if modal { !needs_disasm_ctx } else { !has_fetch };

        let ctx_names: Vec<String> = isa.decoder.context.iter().map(|c| c.name.clone()).collect();
        let ctx_guards = !ctx_names.is_empty()
            && isa.prefix.is_some()
            && !modal
            && isa.instrs.iter().any(|i| {
                i.guard
                    .as_ref()
                    .is_some_and(|g| chipi_core::compute::expr_reads_any(g, &ctx_names))
            });

        Model {
            modal,
            has_guard,
            has_computed,
            needs_preamble128,
            needs_disasm_ctx,
            emit_display,
            ctx_guards,
        }
    }
}

/// Opcode-id constant for a tree id (id 0 is always `OP_INVALID`).
fn id_const(tree: &Tree, id: usize) -> String {
    format!("OP_{}", cname(&tree.opcodes[id].name))
}

/// The handle type for `isa`.
fn handle_ty(isa: &Isa) -> &'static str {
    match isa.handle_bits() {
        8 => "uint8_t",
        16 => "uint16_t",
        32 => "uint32_t",
        _ => "uint64_t",
    }
}

// ---------------------------------------------------------------- sections

fn header(isa: &Isa) -> String {
    format!(
        "// generated by chipi (C++ backend) for decoder `{}` ({}bit unit, {:?}, {:?}). DO NOT EDIT.\n",
        isa.decoder.name, isa.decoder.unit_bits, isa.decoder.bit_order, isa.decoder.endian
    )
}

const RUNTIME_PREAMBLE: &str = r#"// ---- runtime preamble ----
static inline int64_t sext64(uint64_t v, unsigned n) {
    if (n == 0 || n >= 64) return (int64_t)v;
    unsigned shift = 64 - n;
    return ((int64_t)(v << shift)) >> shift;
}
static inline uint64_t rotl64(uint64_t v, unsigned k, unsigned w) {
    if (w == 0) return 0;
    uint64_t m = (w >= 64) ? ~(uint64_t)0 : ((uint64_t)1 << w) - 1;
    v &= m; k %= w;
    if (k == 0) return v;
    return ((v << k) | (v >> (w - k))) & m;
}

"#;

const COMPUTE_PREAMBLE: &str = r#"// ---- computation-layer preamble (computed operands) ----
using u128 = unsigned __int128;
static inline u128 cmask128(uint16_t w) { return (w >= 128) ? (u128)(~(u128)0) : (((u128)1 << w) - 1); }
static inline u128 sext128(u128 v, uint16_t n) {
if (n == 0 || n >= 128) return v;
u128 m = cmask128(n);
u128 x = v & m;
if (((x >> (n - 1)) & 1) == 1) return x | ~m; else return x;
}
static inline u128 rotl128(u128 v, u128 n, uint16_t w, bool left) {
if (w == 0) return 0;
u128 m = cmask128(w);
v &= m;
unsigned nn = (unsigned)(n % (u128)w);
if (nn == 0) return v;
unsigned l, r;
if (left) { l = nn; r = (unsigned)w - nn; } else { l = (unsigned)w - nn; r = nn; }
return ((v << l) | (v >> r)) & m;
}
static inline u128 bitwidth128(u128 v) {
uint16_t i = 128;
while (i > 0 && ((v >> (i - 1)) & 1) == 0) i--;
return (u128)i;
}
static inline u128 ctz128(u128 v, uint16_t w) {
if (v == 0) return (u128)w;
uint16_t i = 0;
while (((v >> i) & 1) == 0) i++;
return (u128)i;
}
static inline u128 popcount128(u128 v) {
u128 c = 0;
while (v) { c += (u128)(v & 1); v >>= 1; }
return c;
}
static inline u128 replicate128(u128 v, uint16_t elem, uint16_t total) {
if (elem == 0 || total == 0) return 0;
u128 chunk = v & cmask128(elem);
u128 out = 0; uint16_t sh = 0;
while (sh < total) { out |= chunk << sh; sh += elem; }
return out & cmask128(total);
}
static inline u128 maskrange128(uint16_t b, uint16_t e, uint16_t w) {
u128 out = 0;
if (b <= e) {
uint16_t i = b; while (i <= e && i < w) { out |= (u128)1 << i; i++; }
} else {
uint16_t i = b; while (i < w) { out |= (u128)1 << i; i++; }
uint16_t j = 0; while (j <= e) { out |= (u128)1 << j; j++; }
}
return out & cmask128(w);
}

"#;

fn preamble(m: &Model) -> String {
    let mut s = String::from(RUNTIME_PREAMBLE);
    if m.needs_preamble128 {
        s.push_str(COMPUTE_PREAMBLE);
    }
    s
}

fn opcode_consts(isa: &Isa) -> String {
    let tree = &isa.tree;
    let mut s = String::new();

    let _ = writeln!(
        s,
        "static const int OPCODE_COUNT = {};\n",
        tree.opcode_count()
    );

    s.push_str("enum Opcode {\n");
    for (id, op) in tree.opcodes.iter().enumerate() {
        let _ = writeln!(s, "    OP_{} = {id},", cname(&op.name));
    }
    s.push_str("};\n");

    s.push_str("static const char* OPCODE_NAMES[] = {\n");
    for op in tree.opcodes.iter() {
        let _ = writeln!(s, "    {},", c_string(&op.name));
    }
    s.push_str("};\n\n");

    s
}

/// Tag metadata, mirroring the Rust backend's OPCODE_TAGS: a NULL-terminated tag-name list per
/// opcode id.
fn tag_consts(isa: &Isa) -> String {
    if isa.tags.is_empty() {
        return String::new();
    }
    let mut s = String::new();

    s.push_str("static const char* const NO_TAGS[] = { nullptr };\n");
    for (id, op) in isa.tree.opcodes.iter().enumerate() {
        if op.instr == usize::MAX {
            continue;
        }
        let tags = &isa.instrs[op.instr].tags;
        if tags.is_empty() {
            continue;
        }
        let list: Vec<String> = tags.iter().map(|t| c_string(t)).collect();
        let _ = writeln!(
            s,
            "static const char* const TAGS_{id}[] = {{ {}, nullptr }};",
            list.join(", ")
        );
    }

    s.push_str("static const char* const* OPCODE_TAGS[] = {\n");
    for (id, op) in isa.tree.opcodes.iter().enumerate() {
        let has = op.instr != usize::MAX && !isa.instrs[op.instr].tags.is_empty();
        if has {
            let _ = writeln!(s, "    TAGS_{id},");
        } else {
            s.push_str("    NO_TAGS,\n");
        }
    }
    s.push_str("};\n\n");
    s.push_str(
        "static inline const char* const* tags(int opcode) { return OPCODE_TAGS[opcode]; }\n\n",
    );
    s
}

/// Identity axes: for dotted leaf names, the Mnemonic/Form enums, name tables and per-opcode
/// lookup tables, mirroring what the Rust backend exposes. Accessors take the opcode id from
/// `classify`, so they work for modal and non-modal specs alike.
fn axis_consts(isa: &Isa) -> String {
    if !isa.has_axes() {
        return String::new();
    }
    let mnems = isa.mnemonics();
    let forms = isa.form_axes();
    let mut s = String::new();

    s.push_str("enum Mnemonic {\n    MN_INVALID = 0,\n");
    for mn in &mnems {
        let _ = writeln!(s, "    MN_{},", cname(mn));
    }
    s.push_str("};\n");
    s.push_str("static const char* MNEMONIC_NAMES[] = {\n    \"Invalid\",\n");
    for mn in &mnems {
        let _ = writeln!(s, "    {},", c_string(mn));
    }
    s.push_str("};\n\n");

    s.push_str("enum Form {\n    FORM_NONE = 0,\n");
    for f in &forms {
        let _ = writeln!(s, "    FORM_{},", cname(f));
    }
    s.push_str("};\n");
    s.push_str("static const char* FORM_NAMES[] = {\n    \"none\",\n");
    for f in &forms {
        let _ = writeln!(s, "    {},", c_string(f));
    }
    s.push_str("};\n\n");

    s.push_str("static const Mnemonic OPCODE_MNEMONIC[] = {\n");
    for op in isa.tree.opcodes.iter() {
        if op.instr == usize::MAX {
            s.push_str("    MN_INVALID,\n");
        } else {
            let _ = writeln!(s, "    MN_{},", cname(&isa.instrs[op.instr].mnemonic));
        }
    }
    s.push_str("};\n");

    s.push_str("static const Form OPCODE_FORM[] = {\n");
    for op in isa.tree.opcodes.iter() {
        let form = if op.instr == usize::MAX {
            None
        } else {
            isa.instrs[op.instr].form.as_deref()
        };
        match form {
            Some(f) => {
                let _ = writeln!(s, "    FORM_{},", cname(f));
            }
            None => s.push_str("    FORM_NONE,\n"),
        }
    }
    s.push_str("};\n\n");

    s.push_str("static inline Mnemonic mnemonic(int opcode) { return OPCODE_MNEMONIC[opcode]; }\n");
    s.push_str("static inline Form form(int opcode) { return OPCODE_FORM[opcode]; }\n\n");

    s
}

fn user_fns(isa: &Isa) -> String {
    if isa.fns.is_empty() {
        return String::new();
    }
    let mut s = String::from("// ---- user fns (computation layer) ----\n");

    for f in &isa.fns {
        let params: Vec<String> = f
            .params
            .iter()
            .map(|(n, _)| format!("u128 v_{}", sanitize(n)))
            .collect();
        let _ = writeln!(
            s,
            "static inline u128 fn_{}({}) {{",
            sanitize(&f.name),
            params.join(", ")
        );

        let mut widths: HashMap<String, u16> = f
            .params
            .iter()
            .map(|(n, ty)| (n.clone(), ty.width()))
            .collect();
        for (n, ty) in &f.params {
            let _ = writeln!(s, "    v_{} &= cmask128({});", sanitize(n), ty.width());
        }

        for (ln, le, lw) in &f.lets {
            let scope = Scope::Fn {
                widths: widths.clone(),
            };
            let _ = writeln!(
                s,
                "    u128 v_{} = {};",
                sanitize(ln),
                emit_value(le, &scope)
            );

            widths.insert(ln.clone(), *lw);
        }

        let scope = Scope::Fn { widths };
        let _ = writeln!(
            s,
            "    return ({}) & cmask128({});",
            emit_value(&f.ret_expr, &scope),
            f.ret.width()
        );

        s.push_str("}\n\n");
    }

    s
}

/// The element type of a primary table holding `opcode_count + residuals` distinct values.
fn elem_ty(values: usize) -> &'static str {
    if values <= u16::MAX as usize {
        "uint16_t"
    } else {
        "uint32_t"
    }
}

fn primary_table(isa: &Isa, tree: &Tree, suffix: &str) -> String {
    let base = tree.opcode_count();
    let mut s = String::new();

    if tree.residuals.is_empty() {
        let elem = elem_ty(base);
        let _ = writeln!(
            s,
            "static const {elem} PRIMARY{suffix}[{}] = {{",
            tree.slots.len()
        );
        s.push_str(&rows(
            tree.slots
                .iter()
                .map(|slot| slot.table_value(base).to_string()),
            16,
        ));
        s.push_str("};\n\n");
        return s;
    }

    let flat = tree.flatten();
    let id_ty = elem_ty(base + flat.code.len());
    let handle = handle_ty(isa);

    s.push_str(
        "// Primary slots: (lo1, w1, lo2, w2) gather the secondary key bits of a word and `off` locates\n\
         // the slot's block of secondary entries.\n",
    );
    let _ = writeln!(
        s,
        "struct PrimaryDesc{suffix} {{ uint8_t lo1, w1, lo2, w2; uint32_t off; }};"
    );
    let _ = writeln!(
        s,
        "static const PrimaryDesc{suffix} PRIMARY{suffix}[{}] = {{",
        flat.descs.len()
    );
    s.push_str(&rows(
        flat.descs
            .iter()
            .map(|d| format!("{{{},{},{},{},{}}}", d.lo1, d.w1, d.lo2, d.w2, d.off)),
        8,
    ));
    s.push_str("};\n\n");

    let _ = writeln!(
        s,
        "// Secondary entries: `id` when `(word & mask) == val`, else invalid. Ids of {base} or more\n\
         // select an entry that needs its own code (a chain, a guard or a nested table)."
    );
    let _ = writeln!(
        s,
        "struct SecEntry{suffix} {{ {handle} mask, val; {id_ty} id; }};"
    );
    let _ = writeln!(
        s,
        "static const SecEntry{suffix} SEC{suffix}[{}] = {{",
        flat.entries.len()
    );
    s.push_str(&rows(
        flat.entries
            .iter()
            .map(|e| format!("{{{:#x}u,{:#x}u,{}}}", e.mask, e.val, e.id)),
        8,
    ));
    s.push_str("};\n\n");
    s
}

/// Comma-separated items, `per_line` to a line, every line terminated.
fn rows(items: impl Iterator<Item = String>, per_line: usize) -> String {
    let mut row = String::new();
    let mut n = 0;
    for item in items {
        row.push_str(&item);
        row.push(',');
        n += 1;
        if n % per_line == 0 {
            row.push('\n');
        }
    }
    if !row.ends_with('\n') {
        row.push('\n');
    }
    row
}

/// The `&& guard` suffix of a chain arm's condition, or nothing when the arm is unguarded.
fn arm_guard(
    isa: &Isa,
    tree: &Tree,
    a: &chipi_core::tree::SparseArm,
    subst: &[(String, u64, u16)],
    ctx_vars: &[(String, String, u16)],
) -> String {
    isa.sparse_arm_guard(tree, a)
        .map(|g| {
            let inst = &isa.instrs[tree.opcodes[a.opcode].instr];
            let g = chipi_core::compute::subst_vars(g, subst);
            let scope = Scope::Computed {
                fields: &inst.fields,
                window: isa.window_bits(),
                base: "word",
                vars: ctx_vars,
            };
            format!(" && (({}) != 0)", emit_value(&g, &scope))
        })
        .unwrap_or_default()
}

/// The index expression of a secondary table key over `word`.
fn key_index(key: &chipi_core::tree::TableKey) -> String {
    let part = |p: &chipi_core::tree::SelKey| {
        format!(
            "(((uint64_t)word >> {}) & {:#x}u)",
            p.range.lo,
            mask_u64(p.range.width())
        )
    };
    match key.parts.as_slice() {
        [one] => part(one),
        [hi, lo] => format!("({} << {}) | {}", part(hi), lo.range.width(), part(lo)),
        _ => unreachable!("a table key has one or two parts"),
    }
}

/// The statements of one entry that needs more than a lookup (every path returns), indented
/// `depth` levels. Nested tables look up the shared `sec` array at their own offset.
#[allow(clippy::too_many_arguments)]
fn code_body(
    isa: &Isa,
    tree: &Tree,
    flat: &chipi_core::tree::Flat<'_>,
    sec: &str,
    j: usize,
    depth: usize,
    subst: &[(String, u64, u16)],
    ctx_vars: &[(String, String, u16)],
) -> String {
    use chipi_core::tree::Code;

    let base = tree.opcode_count();
    let ind = "    ".repeat(depth);
    let mut s = String::new();
    match &flat.code[j] {
        Code::Keyed { key, arms, default } => {
            let _ = writeln!(
                s,
                "{ind}switch (((uint64_t)word >> {}) & {:#x}u) {{ /* residual `{}` */",
                key.range.lo,
                mask_u64(key.range.width()),
                key.name
            );
            for (kv, id) in arms.iter() {
                let _ = writeln!(s, "{ind}case {kv:#x}: return {};", id_const(tree, *id));
            }
            let _ = writeln!(s, "{ind}default: return {};", id_const(tree, *default));
            let _ = writeln!(s, "{ind}}}");
        }
        Code::Chain(arms) => {
            for a in arms.iter() {
                let guard = arm_guard(isa, tree, a, subst, ctx_vars);
                let _ = writeln!(
                    s,
                    "{ind}if (((uint64_t)word & {:#x}u) == {:#x}u{guard}) return {};",
                    a.mask,
                    a.val,
                    id_const(tree, a.opcode)
                );
            }
            let _ = writeln!(s, "{ind}return OP_INVALID;");
        }
        Code::Table { key, off } => {
            let _ = writeln!(
                s,
                "{ind}uint64_t k{depth} = {}; /* nested table `{}` */",
                key_index(key),
                key.name()
            );
            let _ = writeln!(
                s,
                "{ind}const SecEntry{sfx}& e{depth} = {sec}[{off} + k{depth}];",
                sfx = &sec["SEC".len()..]
            );
            let _ = writeln!(
                s,
                "{ind}if (e{depth}.id < {base}) return (((uint64_t)word & e{depth}.mask) == e{depth}.val) ? (int)e{depth}.id : OP_INVALID;"
            );
            let _ = writeln!(s, "{ind}switch (e{depth}.id) {{");
            for sentinel in flat.sentinels(*off, 1 << key.width(), base) {
                let _ = writeln!(s, "{ind}case {sentinel}: {{");
                s.push_str(&code_body(
                    isa,
                    tree,
                    flat,
                    sec,
                    sentinel - base,
                    depth + 1,
                    subst,
                    ctx_vars,
                ));
                let _ = writeln!(s, "{ind}}}");
            }
            let _ = writeln!(s, "{ind}default: return OP_INVALID;");
            let _ = writeln!(s, "{ind}}}");
        }
    }
    s
}

/// The body of a classification routine for one tree (everything inside the `{ }`).
/// Decode-variable reads inside chain guards fold through `subst` (mode combo values, context
/// defaults); names left over resolve through `ctx_vars` as runtime expressions.
fn routing_body(
    isa: &Isa,
    tree: &Tree,
    table: &str,
    subst: &[(String, u64, u16)],
    ctx_vars: &[(String, String, u16)],
) -> String {
    let base = tree.opcode_count();
    let p_lo = tree.primary.range.lo;
    let p_mask = mask_u64(tree.primary.range.width());

    let mut s = String::new();
    let _ = writeln!(
        s,
        "    unsigned primary = ((uint64_t)word >> {p_lo}) & {p_mask:#x}u;"
    );
    if tree.residuals.is_empty() {
        let _ = writeln!(s, "    return (int){table}[primary];");
        return s;
    }

    let sec = table.replace("PRIMARY", "SEC");
    let sfx = &table["PRIMARY".len()..];
    let flat = tree.flatten();
    let _ = writeln!(s, "    const PrimaryDesc{sfx}& d = {table}[primary];");
    let _ = writeln!(
        s,
        "    uint64_t k = ((((uint64_t)word >> d.lo1) & ((1ull << d.w1) - 1)) << d.w2) | (((uint64_t)word >> d.lo2) & ((1ull << d.w2) - 1));"
    );
    let _ = writeln!(s, "    const SecEntry{sfx}& e = {sec}[d.off + k];");
    let _ = writeln!(
        s,
        "    if (e.id < {base}) return (((uint64_t)word & e.mask) == e.val) ? (int)e.id : OP_INVALID;"
    );
    s.push_str("    switch (e.id) {\n");
    for sentinel in flat.top_sentinels(base) {
        let _ = writeln!(s, "    case {sentinel}: {{");
        s.push_str(&code_body(
            isa,
            tree,
            &flat,
            &sec,
            sentinel - base,
            2,
            subst,
            ctx_vars,
        ));
        s.push_str("    }\n");
    }
    s.push_str("    default: return OP_INVALID;\n    }\n");
    s
}

/// The `switch (__id)` guard arms shared by every classify wrapper: decode variables fold
/// through `subst`, with any leftovers resolving through `ctx_vars` as runtime expressions.
fn guard_arms(
    isa: &Isa,
    subst: &[(String, u64, u16)],
    ctx_vars: &[(String, String, u16)],
) -> String {
    let mut s = String::new();
    for &idx in &isa.instr_order() {
        let inst = &isa.instrs[idx];
        if let Some(g) = &inst.guard {
            let g = chipi_core::compute::subst_vars(g, subst);
            let scope = Scope::Computed {
                fields: &inst.fields,
                window: isa.window_bits(),
                base: "word",
                vars: ctx_vars,
            };
            let _ = writeln!(
                s,
                "    case OP_{}: return (({}) != 0) ? __id : OP_INVALID;",
                cname(&inst.name),
                emit_value(&g, &scope)
            );
        }
    }
    s
}

fn classify(isa: &Isa, m: &Model) -> String {
    let handle = handle_ty(isa);
    let mut s = String::new();

    if m.modal {
        // One primary table per distinct tree (combinations with identical leaf sets share it).
        // When the tree's chain guards read no decode variable, the routing function is shared
        // too; otherwise routing folds per combination over the shared table.
        let chain_reads: Vec<bool> = isa
            .mode_trees
            .iter()
            .map(|t| isa.tree_chain_reads_vars(t))
            .collect();

        for (t, tree) in isa.mode_trees.iter().enumerate() {
            s.push_str(&primary_table(isa, tree, &format!("_{t}")));

            if !chain_reads[t] {
                let first = isa.combo_tree.iter().position(|&x| x == t).unwrap_or(0);
                let subst = isa.combo_subst(first as u64);

                let _ = writeln!(s, "static inline int classify_tree_{t}({handle} word) {{");
                s.push_str(&routing_body(
                    isa,
                    tree,
                    &format!("PRIMARY_{t}"),
                    &subst,
                    &[],
                ));
                s.push_str("}\n\n");
            }
        }

        // Per-combination wrappers: guard folding is per combination even when a tree is shared.
        let combos = isa.mode_combos() as usize;
        let mut dispatch_arms = Vec::with_capacity(combos);

        for i in 0..combos {
            let t = isa.combo_tree[i];
            let tree = &isa.mode_trees[t];
            let subst = isa.combo_subst(i as u64);

            let raw_call = if chain_reads[t] {
                let _ = writeln!(s, "static inline int classify_raw_{i}({handle} word) {{");
                s.push_str(&routing_body(
                    isa,
                    tree,
                    &format!("PRIMARY_{t}"),
                    &subst,
                    &[],
                ));
                s.push_str("}\n\n");
                format!("classify_raw_{i}(word)")
            } else {
                format!("classify_tree_{t}(word)")
            };

            if m.has_guard {
                let _ = writeln!(s, "static inline int classify_{i}({handle} word) {{");
                let _ = writeln!(s, "    int __id = {raw_call};\n    switch (__id) {{");
                s.push_str(&guard_arms(isa, &subst, &[]));
                s.push_str("    default: return __id;\n    }\n}\n\n");
                dispatch_arms.push(format!("classify_{i}(word)"));
            } else {
                dispatch_arms.push(raw_call);
            }
        }

        let _ = writeln!(s, "static const int MODE_COMBOS = {};\n", isa.mode_combos());
        let _ = writeln!(
            s,
            "static inline int classify(unsigned combo, {handle} word) {{"
        );
        s.push_str("    switch (combo) {\n");
        for (i, arm) in dispatch_arms.iter().enumerate() {
            let _ = writeln!(s, "    case {i}: return {arm};");
        }
        s.push_str("    default: return 0;\n    }\n}\n\n");

        let params: Vec<String> = isa
            .modes
            .iter()
            .map(|md| format!("uint64_t {}", sanitize(&md.name)))
            .collect();
        let _ = writeln!(
            s,
            "static inline unsigned pack_modes({}) {{",
            params.join(", ")
        );
        s.push_str("    uint64_t idx = 0, radix = 1;\n");
        for md in &isa.modes {
            let _ = writeln!(
                s,
                "    idx += ({} % {c}) * radix; radix *= {c};",
                sanitize(&md.name),
                c = md.cardinality
            );
        }
        s.push_str("    return (unsigned)idx;\n}\n\n");

        let _ = writeln!(
            s,
            "static inline const char* opcode_name(unsigned combo, {handle} word) {{ return OPCODE_NAMES[classify(combo, word)]; }}\n"
        );
        return s;
    }

    s.push_str(&primary_table(isa, &isa.tree, ""));

    // Word-level classify folds every decode variable to its default, matching the oracle's
    // `decode(word)` (this backend has no prefix scan, so there is no runtime context).
    let subst = isa.default_subst();

    if m.has_guard {
        let _ = writeln!(s, "static inline int classify_raw({handle} word) {{");
        s.push_str(&routing_body(isa, &isa.tree, "PRIMARY", &subst, &[]));
        s.push_str("}\n\n");

        let _ = writeln!(s, "static inline int classify({handle} word) {{");
        s.push_str("    int __id = classify_raw(word);\n    switch (__id) {\n");
        s.push_str(&guard_arms(isa, &subst, &[]));
        s.push_str("    default: return __id;\n    }\n}\n\n");
    } else {
        let _ = writeln!(s, "static inline int classify({handle} word) {{");
        s.push_str(&routing_body(isa, &isa.tree, "PRIMARY", &subst, &[]));
        s.push_str("}\n\n");
    }

    if m.ctx_guards {
        let ctx_vars: Vec<(String, String, u16)> = isa
            .decoder
            .context
            .iter()
            .map(|c| (c.name.clone(), format!("ctx.{}", ident(&c.name)), c.width))
            .collect();

        let _ = writeln!(
            s,
            "static inline int classify_raw_with({handle} word, const Context& ctx) {{"
        );
        s.push_str(&routing_body(isa, &isa.tree, "PRIMARY", &[], &ctx_vars));
        s.push_str("}\n\n");

        s.push_str("// Classify `word` under a scanned prefix context (see `scan_prefixes`).\n");
        let _ = writeln!(
            s,
            "static inline int classify_with({handle} word, const Context& ctx) {{"
        );
        s.push_str("    int __id = classify_raw_with(word, ctx);\n    switch (__id) {\n");
        s.push_str(&guard_arms(isa, &[], &ctx_vars));
        s.push_str("    default: return __id;\n    }\n}\n\n");
    }

    let _ = writeln!(
        s,
        "static inline const char* opcode_name({handle} word) {{ return OPCODE_NAMES[classify(word)]; }}\n"
    );
    s
}

// ---------------------------------------------------------------- accessors

fn accessor_body(f: &Field) -> String {
    let mut s = format!(
        " uint64_t v = ((uint64_t)w >> {}) & {:#x}u;",
        f.range.lo,
        mask_u64(f.range.width())
    );

    // Mirror interp::apply_xforms: a sign_extend switches the running value to a
    // signed interpretation, so a following shift_right is arithmetic. A
    // zero_extend drops back to the unsigned interpretation.
    let mut signed_mode = false;

    for x in &f.ty.xforms {
        match x {
            Xform::ShiftLeft(n) => s.push_str(&format!(" v <<= {n};")),
            Xform::ShiftRight(n) => {
                if signed_mode {
                    s.push_str(&format!(" v = (uint64_t)((int64_t)v >> {n});"));
                } else {
                    s.push_str(&format!(" v >>= {n};"));
                }
            }
            Xform::ZeroExtend(n) => {
                s.push_str(&format!(" v &= {:#x}u;", mask_u64(*n)));
                signed_mode = false;
            }
            Xform::SignExtend(n) => {
                s.push_str(&format!(" v = (uint64_t)sext64(v, {n});"));
                signed_mode = true;
            }
            Xform::RotateLeft(k, w) => s.push_str(&format!(" v = rotl64(v, {k}, {w});")),
            Xform::RotateRight(k, w) => {
                let kk = if *w == 0 {
                    0u32
                } else {
                    (*w as u32 - (*k as u32 % *w as u32)) % *w as u32
                };
                s.push_str(&format!(" v = rotl64(v, {kk}, {w});"));
            }
        }
    }

    let tail = match (f.ty.signed, f.ty.value_width <= 32) {
        (true, true) => " return (int32_t)(uint32_t)v;",
        (true, false) => " return (int64_t)v;",
        (false, true) => " return (uint32_t)v;",
        (false, false) => " return (uint64_t)v;",
    };
    s.push_str(tail);

    s
}

fn field_accessors(isa: &Isa) -> String {
    let handle = handle_ty(isa);
    let mut s = String::new();
    for (name, f) in isa.unique_fields() {
        let _ = writeln!(
            s,
            "// `{name}` = stream bits [{}:{}]",
            f.range.hi, f.range.lo
        );
        let _ = writeln!(
            s,
            "static inline {} {}({handle} w) {{{} }}",
            ret_type(&f.ty),
            ident(&name),
            accessor_body(f)
        );
    }
    s.push('\n');
    s
}

fn computed_accessors(isa: &Isa, m: &Model) -> String {
    if !m.has_computed {
        return String::new();
    }
    let handle = handle_ty(isa);
    let acc = computed_accessor_names(isa);
    let mut emitted: HashSet<String> = HashSet::new();
    let mut s = String::new();

    for &idx in &isa.instr_order() {
        let inst = &isa.instrs[idx];
        for c in &inst.computed {
            // Stream `fetch` operands read bytes past the opcode window; their accessors live in
            // the contextual-disassembly section and take `(pc, ctx)` instead of the word.
            if is_fetch(&c.expr) {
                continue;
            }
            // Folded operands share one accessor; emit each unique name once.
            let method = comp_acc(&acc, inst, c);
            if !emitted.insert(method.clone()) {
                continue;
            }

            let scope = Scope::Computed {
                fields: &inst.fields,
                window: isa.window_bits(),
                base: "word",
                vars: &[],
            };
            let body = emit_value(&c.expr, &scope);
            let ret = ret_type(&c.ty);

            let cast = if c.ty.signed {
                format!(
                    "u128 __v = {body}; return ({ret})sext128(__v, {});",
                    c.ty.value_width
                )
            } else {
                format!(
                    "u128 __v = {body}; return ({ret})(__v & cmask128({}));",
                    c.ty.value_width
                )
            };

            let _ = writeln!(s, "// computed operand `{}` of `{}`", c.name, inst.name);
            let _ = writeln!(
                s,
                "static inline {ret} {method}({handle} word) {{ {cast} }}"
            );
        }
    }

    s.push('\n');
    s
}

fn length_and_decode(isa: &Isa) -> String {
    let handle = handle_ty(isa);
    let mut s = String::new();

    if let Some(len) = &isa.length {
        let _ = writeln!(s, "static inline uint16_t inst_len_bits({handle} word) {{");

        for arm in &len.arms {
            match &arm.cond {
                Some(c) => {
                    let scope = Scope::Computed {
                        fields: &[],
                        window: isa.window_bits(),
                        base: "word",
                        vars: &[],
                    };
                    let _ = writeln!(
                        s,
                        "    if (({}) != 0) return {};",
                        emit_value(c, &scope),
                        arm.bits
                    );
                }
                None => {
                    let _ = writeln!(s, "    return {};", arm.bits);
                }
            }
        }

        // If the final arm is conditional, nothing guarantees a return, so add a fallback.
        let tail_uncond = len.arms.last().is_some_and(|a| a.cond.is_none());
        if !tail_uncond {
            let fallback = len.arms.last().map(|a| a.bits).unwrap_or(0);
            let _ = writeln!(s, "    return {fallback};");
        }
        s.push_str("}\n");

        let _ = writeln!(
            s,
            "static inline uint8_t inst_len({handle} word) {{ return (uint8_t)((inst_len_bits(word) + 7) / 8); }}\n"
        );
    } else {
        let _ = writeln!(s, "static const uint8_t LEN = {};", isa.max_len_bytes);
        let _ = writeln!(
            s,
            "static inline uint8_t inst_len({handle}) {{ return LEN; }}\n"
        );
    }
    s
}

// ---------------------------------------------------------------- dispatch (Ops)

/// Maps each member name to its group name, for every instruction folded into a `dispatch` group.
fn grouped_members(isa: &Isa) -> HashMap<String, String> {
    let mut grouped = HashMap::new();
    for g in &isa.groups {
        for member in &g.members {
            grouped.insert(member.clone(), g.name.clone());
        }
    }
    grouped
}

/// The operand-signature `Ops` dispatch layer: an abstract base class whose handlers receive the
/// decoded `Instruction`, plus `dispatch_ops`/`run_ops`. This mirrors the Rust backend's `Ops`
/// trait. Each `dispatch` group folds its members behind one virtual handler (defaulting to the
/// per-member handlers) and every ungrouped instruction is a pure-virtual handler the consumer
/// must implement.
fn ops_dispatch(isa: &Isa, m: &Model) -> String {
    let handle = handle_ty(isa);
    let grouped = grouped_members(isa);

    let mut s = String::new();
    s.push_str("// ---- context-generic dispatch (Ops) ----\n");
    let _ = writeln!(s, "using Instruction = {handle};\n");

    for g in &isa.groups {
        let variants: Vec<String> = g.members.iter().map(|member| pascal(member)).collect();
        let _ = writeln!(
            s,
            "enum class {}Kind {{ {} }};",
            pascal(&g.name),
            variants.join(", ")
        );
    }
    if !isa.groups.is_empty() {
        s.push('\n');
    }

    s.push_str("// Implement once per consumer; pull operands via the accessors above.\n");
    s.push_str("struct Ops {\n");
    s.push_str("    virtual ~Ops() = default;\n\n");

    for g in &isa.groups {
        let kind = format!("{}Kind", pascal(&g.name));
        let _ = writeln!(
            s,
            "    virtual void {}({kind} op, Instruction inst) {{",
            ident(&g.name)
        );
        s.push_str("        switch (op) {\n");
        for member in &g.members {
            let _ = writeln!(
                s,
                "        case {kind}::{}: {}(inst); break;",
                pascal(member),
                ident(member)
            );
        }
        s.push_str("        }\n    }\n");
        for member in &g.members {
            let _ = writeln!(s, "    virtual void {}(Instruction) {{}}", ident(member));
        }
        s.push('\n');
    }

    for &idx in &isa.instr_order() {
        let inst = &isa.instrs[idx];
        if grouped.contains_key(&inst.name) {
            continue;
        }
        let _ = writeln!(
            s,
            "    virtual void {}(Instruction inst) = 0;",
            ident(&inst.name)
        );
    }

    s.push_str("\n    // Called for unmapped encodings; override to trap or log.\n");
    s.push_str("    virtual void on_invalid(Instruction) {}\n");
    s.push_str("};\n\n");

    let (cp, ca) = if m.modal {
        ("unsigned combo, ", "combo, ")
    } else {
        ("", "")
    };

    let mut arms = String::new();
    for &idx in &isa.instr_order() {
        let inst = &isa.instrs[idx];
        if let Some(group) = grouped.get(&inst.name) {
            let _ = writeln!(
                arms,
                "    case OP_{}: h.{}({}Kind::{}, inst); break;",
                cname(&inst.name),
                ident(group),
                pascal(group),
                pascal(&inst.name)
            );
        } else {
            let _ = writeln!(
                arms,
                "    case OP_{}: h.{}(inst); break;",
                cname(&inst.name),
                ident(&inst.name)
            );
        }
    }
    arms.push_str("    default: h.on_invalid(inst); break;\n");

    let _ = writeln!(
        s,
        "static inline void dispatch_ops({cp}Ops& h, Instruction inst) {{"
    );
    let _ = writeln!(s, "    switch (classify({ca}inst)) {{");
    s.push_str(&arms);
    s.push_str("    }\n}\n\n");

    let _ = writeln!(
        s,
        "static inline uint8_t run_ops({cp}Ops& h, {handle} word) {{"
    );
    let _ = writeln!(s, "    dispatch_ops({ca}h, (Instruction)word);");
    s.push_str("    return inst_len(word);\n}\n\n");

    s.push_str(
        "// Static dispatch: `H` provides the same handlers as `Ops` as ordinary member functions\n\
         // (no base class, no vtable), so the compiler can inline them into the switch.\n",
    );
    let _ = writeln!(
        s,
        "template <class H>\nstatic inline void dispatch_ops_static({cp}H& h, Instruction inst) {{"
    );
    let _ = writeln!(s, "    switch (classify({ca}inst)) {{");
    s.push_str(&arms);
    s.push_str("    }\n}\n\n");
    let _ = writeln!(
        s,
        "template <class H>\nstatic inline uint8_t run_ops_static({cp}H& h, {handle} word) {{"
    );
    let _ = writeln!(s, "    dispatch_ops_static({ca}h, (Instruction)word);");
    s.push_str("    return inst_len(word);\n}\n\n");

    s
}

// ---------------------------------------------------------------- disasm

/// Maps each operand name to its accessor call and value type, for one instruction (bound fields then computed).
/// Computed operands use their deduplicated accessor name from `acc_names`.
fn op_acc(
    acc_names: &HashMap<(String, String), String>,
    inst: &Insn,
) -> BTreeMap<String, (String, FieldTy)> {
    let mut m = BTreeMap::new();

    for f in &inst.fields {
        m.insert(
            f.name.clone(),
            (format!("{}(word)", ident(&f.name)), f.ty.clone()),
        );
    }

    for c in &inst.computed {
        m.insert(
            c.name.clone(),
            (
                format!("{}(word)", comp_acc(acc_names, inst, c)),
                c.ty.clone(),
            ),
        );
    }
    m
}

fn acc_methods(acc: &BTreeMap<String, (String, FieldTy)>) -> BTreeMap<String, String> {
    acc.iter()
        .map(|(k, (m, _))| (k.clone(), m.clone()))
        .collect()
}

/// The hex magnitude expression for a value of type `ty`.
fn hex_magnitude(acc: &str, ty: &FieldTy) -> String {
    if ty.signed {
        let mask = mask_u64(ty.value_width.min(64));
        format!("((unsigned long long)({acc}) & {mask:#x}ull)")
    } else {
        format!("(unsigned long long)({acc})")
    }
}

fn field_write(name: &str, fmt: &FmtSpec, acc: &BTreeMap<String, (String, FieldTy)>) -> String {
    let Some((method, ty)) = acc.get(name) else {
        return format!(
            "snprintf(buf, sizeof buf, \"%lld\", (long long){}(word)); __r += buf; ",
            ident(name)
        );
    };
    render_call_cpp(method, fmt, ty)
}

/// Render a value expression `call` (an integer-typed C++ expression) of type `ty` under `fmt`,
/// emitting statements that append the rendered text to `__r` (using the local `buf` scratch). Used
/// both by bound-field rendering and by subdecoder output rendering.
fn render_call_cpp(call: &str, fmt: &FmtSpec, ty: &FieldTy) -> String {
    if fmt.hex {
        let inner = if fmt.zero_pad > 0 {
            format!("%0{}llx", fmt.zero_pad)
        } else {
            "%llx".to_string()
        };
        let pfx = if fmt.alt { "0x" } else { "" };
        return format!(
            "snprintf(buf, sizeof buf, \"{pfx}{inner}\", {}); __r += buf; ",
            hex_magnitude(call, ty)
        );
    }

    if fmt.dec {
        return dec_write(call, ty);
    }

    match &ty.disp {
        Disp::Pattern(p) => pattern_write(p, call, ty),
        Disp::Hint(DispHint::Hex) => format!(
            "snprintf(buf, sizeof buf, \"0x%llx\", {}); __r += buf; ",
            hex_magnitude(call, ty)
        ),
        Disp::Hint(DispHint::SignedHex) => {
            if ty.signed {
                format!(
                    "{{ long long __v = (long long)({call}); if (__v < 0) snprintf(buf, sizeof buf, \"-0x%llx\", (unsigned long long)(-__v)); else snprintf(buf, sizeof buf, \"0x%llx\", (unsigned long long)__v); __r += buf; }} "
                )
            } else {
                // An unsigned operand is never negative, so signed_hex is just hex magnitude.
                format!(
                    "snprintf(buf, sizeof buf, \"0x%llx\", {}); __r += buf; ",
                    hex_magnitude(call, ty)
                )
            }
        }
        Disp::Hint(DispHint::Dec) => dec_write(call, ty),
        Disp::Names(t) => {
            let default_stmt = match &t.default {
                NameDefault::Str(d) => format!("{{ __r += {}; }}", c_string(d)),
                NameDefault::Hint(DispHint::Dec) => format!("{{ {} }}", dec_write(call, ty)),
                NameDefault::Hint(DispHint::Hex) | NameDefault::Hint(DispHint::SignedHex) => {
                    format!(
                        "{{ snprintf(buf, sizeof buf, \"0x%llx\", {}); __r += buf; }}",
                        hex_magnitude(call, ty)
                    )
                }
            };
            if t.entries.is_empty() {
                default_stmt
            } else {
                let mut s = format!("{{ unsigned long long __nv = (unsigned long long)({call}); ");
                for (k, name) in &t.entries {
                    s.push_str(&format!(
                        "if (__nv == {k}ull) {{ __r += {}; }} else ",
                        c_string(name)
                    ));
                }
                s.push_str(&default_stmt);
                s.push_str(" } ");
                s
            }
        }
        Disp::None => {
            if ty.signed {
                dec_write(call, ty)
            } else {
                format!(
                    "snprintf(buf, sizeof buf, \"0x%llx\", {}); __r += buf; ",
                    hex_magnitude(call, ty)
                )
            }
        }
    }
}

/// Emit a decimal write that respects the operand's signedness. A signed operand
/// prints with %lld. An unsigned one prints with %llu so a high-bit-set value stays positive.
fn dec_write(call: &str, ty: &FieldTy) -> String {
    if ty.signed {
        format!("snprintf(buf, sizeof buf, \"%lld\", (long long)({call})); __r += buf; ")
    } else {
        format!("snprintf(buf, sizeof buf, \"%llu\", (unsigned long long)({call})); __r += buf; ")
    }
}

fn pattern_write(p: &str, call: &str, ty: &FieldTy) -> String {
    let parts: Vec<&str> = p.split("{}").collect();

    let (conv, cast) = if ty.signed {
        ("%lld", "(long long)")
    } else {
        ("%llu", "(unsigned long long)")
    };

    let mut s = String::from("{ ");
    for (i, part) in parts.iter().enumerate() {
        if !part.is_empty() {
            s.push_str(&format!("__r += {}; ", c_string(part)));
        }
        if i + 1 < parts.len() {
            s.push_str(&format!("snprintf(buf, sizeof buf, \"{conv}\", {cast}("));
            s.push_str(call);
            s.push_str(")); __r += buf; ");
        }
    }
    s.push_str("} ");
    s
}

fn seg_stmts(segs: &[Seg], acc: &BTreeMap<String, (String, FieldTy)>) -> String {
    let cond_acc = acc_methods(acc);

    let mut s = String::new();
    for seg in segs {
        match seg {
            Seg::Lit(t) => s.push_str(&format!("__r += {}; ", c_string(t))),
            Seg::Cond { cond, then, els } => {
                s.push_str(&format!(
                    "if (({}) != 0) {{ {}}} else {{ {}}} ",
                    emit_cond(cond, "word", &cond_acc),
                    seg_stmts(then, acc),
                    seg_stmts(els, acc)
                ));
            }
            Seg::Field { name, fmt } => s.push_str(&field_write(name, fmt, acc)),
            Seg::SubField { field, output } => {
                if let Some((method, ty)) = acc.get(field) {
                    if let Some(sdn) = &ty.subdecoder {
                        s.push_str(&format!(
                            "__r += {}((unsigned long long)({method})); ",
                            sub_fn_name_cpp(sdn, output)
                        ));
                    }
                }
            }
        }
    }
    s
}

/// The emitted sub-render function name for a `(subdecoder, output)` pair.
fn sub_fn_name_cpp(subdecoder: &str, output: &str) -> String {
    format!("sub_{}_{}", sanitize(subdecoder), sanitize(output))
}

/// Emit one `std::string sub_<name>_<output>(unsigned long long v)` per subdecoder output: an
/// ordered chain of `if ((v & mask) == val)` arms (most-specific-first) rendering each arm's
/// output template.
fn sub_fns_cpp(isa: &Isa) -> String {
    let mut s = String::new();
    for sd in &isa.subdecoders {
        for oname in &sd.outputs {
            let _ = writeln!(
                s,
                "static inline std::string {}(unsigned long long v) {{",
                sub_fn_name_cpp(&sd.name, oname)
            );
            s.push_str("    char buf[64]; std::string __r; (void)buf; (void)v;\n");
            for arm in &sd.arms {
                let segs = arm.output(oname).unwrap_or(&[]);
                let _ = write!(
                    s,
                    "    if ((v & {:#x}ull) == {:#x}ull) {{ ",
                    arm.mask, arm.val
                );
                sub_segs_cpp(segs, &arm.fields, &mut s);
                s.push_str("return __r; }\n");
            }
            s.push_str("    return __r;\n}\n");
        }
    }
    s
}

fn sub_segs_cpp(segs: &[Seg], fields: &[Field], s: &mut String) {
    for seg in segs {
        match seg {
            Seg::Lit(t) => {
                let _ = write!(s, "__r += {}; ", c_string(t));
            }
            Seg::Field { name, fmt } => {
                if let Some(f) = fields.iter().find(|f| &f.name == name) {
                    let mask = mask_u64(f.range.width());
                    let valexpr = format!("((v >> {}) & {mask:#x}ull)", f.range.lo);
                    s.push_str(&render_call_cpp(&valexpr, fmt, &f.ty));
                }
            }
            // Conditionals and nested sub-fields are rejected in subdecoder outputs at resolution.
            Seg::Cond { .. } | Seg::SubField { .. } => {}
        }
    }
}

fn arms_block(acc_names: &HashMap<(String, String), String>, inst: &Insn) -> String {
    let acc = op_acc(acc_names, inst);
    let cond_acc = acc_methods(&acc);

    let mut code = String::new();
    let mut saw_uncond = false;
    for (i, arm) in inst.display.iter().enumerate() {
        let body = format!(
            "{{ std::string __r; {}return __r; }}",
            seg_stmts(&arm.segs, &acc)
        );
        match &arm.cond {
            Some(c) => {
                let kw = if i == 0 { "if" } else { "else if" };
                code.push_str(&format!(
                    "{kw} (({}) != 0) {body} ",
                    emit_cond(c, "word", &cond_acc)
                ));
            }
            None => {
                if i == 0 {
                    code.push_str(&body);
                } else {
                    code.push_str(&format!("else {body} "));
                }
                saw_uncond = true;
                break;
            }
        }
    }
    if !saw_uncond {
        code.push_str(&format!("return {};", c_string(&inst.name)));
    }

    code
}

fn disasm_fn(isa: &Isa, m: &Model) -> String {
    let handle = handle_ty(isa);
    let acc_names = computed_accessor_names(isa);
    let mut s = String::new();

    if m.modal {
        let _ = writeln!(
            s,
            "static inline std::string disasm(unsigned combo, {handle} word) {{"
        );
    } else {
        let _ = writeln!(s, "static inline std::string disasm({handle} word) {{");
    }
    s.push_str("    char buf[64];\n    (void)buf;\n");

    if m.modal {
        s.push_str("    switch (classify(combo, word)) {\n");
    } else {
        s.push_str("    switch (classify(word)) {\n");
    }
    for &idx in &isa.instr_order() {
        let inst = &isa.instrs[idx];
        let _ = writeln!(s, "    case OP_{}: {{", cname(&inst.name));
        let _ = writeln!(s, "        {}", arms_block(&acc_names, inst));
        s.push_str("    }\n");
    }
    s.push_str("    default: return \"(invalid)\";\n    }\n}\n");

    s
}

// ---------------------------------------------------------------- prefix scan

/// The narrowest unsigned C++ type holding a context field of `width` bits.
fn ctx_ty_cpp(width: u16) -> &'static str {
    match width {
        0..=8 => "uint8_t",
        9..=16 => "uint16_t",
        17..=32 => "uint32_t",
        _ => "uint64_t",
    }
}

/// The decode-local `Context` struct, defaulted to the declared field defaults. Emitted before
/// `classify` so `classify_with` can take it by reference.
fn context_struct(isa: &Isa) -> String {
    let mut s = String::from("// Decode-local context fields set by the prefix scan.\n");
    s.push_str("struct Context {\n");
    for c in &isa.decoder.context {
        let _ = writeln!(
            s,
            "    {} {} = {};",
            ctx_ty_cpp(c.width),
            ident(&c.name),
            c.default
        );
    }
    s.push_str("};\n\n");
    s
}

/// `scan_prefixes`, `read_window` and (for non-modal specs) `decode_stream`, mirroring the Rust
/// backend and the oracle's `interp::decode_stream`.
fn prefix_scan_cpp(isa: &Isa, m: &Model) -> String {
    let prefix = isa.prefix.as_ref().unwrap();
    let handle = handle_ty(isa);
    let nbytes = (isa.window_bits() as usize).div_ceil(8);

    let mut s = String::from("// ---- prefix scan ----\n\n");
    s.push_str("// Scan leading prefix units. Returns the consumed count and the context.\n");
    s.push_str(
        "static inline std::pair<size_t, Context> scan_prefixes(const uint8_t* bytes, size_t len) {\n",
    );
    s.push_str("    Context ctx;\n");
    s.push_str("    size_t cursor = 0;\n");
    s.push_str("    while (cursor < len) {\n");
    s.push_str("        uint64_t byte = bytes[cursor];\n        (void)byte;\n");

    for arm in &prefix.arms {
        let cond = match arm.pat {
            PrefixPat::Byte(b) => format!("byte == {b:#x}"),
            PrefixPat::Range(lo, hi) => format!("byte >= {lo:#x} && byte <= {hi:#x}"),
            PrefixPat::Wildcard => "true".to_string(),
        };
        let _ = writeln!(s, "        if ({cond}) {{");

        for (name, e) in &arm.assigns {
            let width = isa
                .decoder
                .context
                .iter()
                .find(|c| &c.name == name)
                .map(|c| c.width)
                .unwrap_or(64);
            let _ = writeln!(
                s,
                "            ctx.{} = ({})(({}) & {:#x}ull);",
                ident(name),
                ctx_ty_cpp(width),
                emit_prefix(e),
                mask_u64(width)
            );
        }

        match arm.term {
            PrefixTerm::Continue => s.push_str("            cursor += 1;\n            continue;\n"),
            PrefixTerm::Finish => s.push_str("            cursor += 1;\n            break;\n"),
            PrefixTerm::Done => s.push_str("            break;\n"),
        }
        s.push_str("        }\n");
    }
    s.push_str("        break;\n    }\n");
    s.push_str("    return std::pair<size_t, Context>(cursor, ctx);\n}\n\n");

    // The opcode window starting at `at`, assembled with the decoder's byte order (missing bytes
    // read as zero).
    let _ = writeln!(
        s,
        "static inline {handle} read_window(const uint8_t* bytes, size_t len, size_t at) {{"
    );
    let _ = writeln!(s, "    {handle} w = 0;");
    match isa.decoder.endian {
        Endian::Little => {
            for i in 0..nbytes {
                let _ = writeln!(
                    s,
                    "    w = ({handle})(w | (({handle})(at + {i} < len ? bytes[at + {i}] : 0) << {}));",
                    8 * i
                );
            }
        }
        Endian::Big => {
            for i in 0..nbytes {
                let _ = writeln!(
                    s,
                    "    w = ({handle})((w << 8) | ({handle})(at + {i} < len ? bytes[at + {i}] : 0));"
                );
            }
        }
    }
    s.push_str("    return w;\n}\n\n");

    if !m.modal {
        s.push_str("struct StreamInsn {\n");
        s.push_str("    Instruction inst;\n");
        s.push_str("    uint8_t len;\n");
        s.push_str("    Context ctx;\n");
        s.push_str("};\n\n");

        s.push_str(
            "// Decode a byte stream: run the prefix scan, then decode the post-prefix window.\n",
        );
        s.push_str("static inline StreamInsn decode_stream(const uint8_t* bytes, size_t len) {\n");
        s.push_str("    std::pair<size_t, Context> scanned = scan_prefixes(bytes, len);\n");
        let _ = writeln!(
            s,
            "    {handle} word = read_window(bytes, len, scanned.first);"
        );
        s.push_str("    StreamInsn out;\n");
        s.push_str("    out.inst = (Instruction)word;\n");
        s.push_str("    out.len = (uint8_t)(scanned.first + inst_len(word));\n");
        s.push_str("    out.ctx = scanned.second;\n");
        s.push_str("    return out;\n}\n\n");
    }
    s
}

// ---------------------------------------------------------------- contextual disasm

/// A `uint64_t` C++ expression for a fetch width in bits, resolving mode reads via `ctx.mode(..)`.
fn fetch_bits_cpp(isa: &Isa, arg: &chipi_syntax::ast::Expr) -> String {
    if let chipi_syntax::ast::Expr::Int(i) = arg {
        return format!("{}ull", i.value);
    }
    let vars: Vec<(String, String, u16)> = isa
        .modes
        .iter()
        .map(|md| {
            (
                md.name.clone(),
                format!("ctx.mode({})", c_string(&md.name)),
                md.value_width(),
            )
        })
        .collect();
    let scope = Scope::Computed {
        fields: &[],
        window: isa.window_bits(),
        base: "0",
        vars: &vars,
    };
    format!("((uint64_t)({}))", emit_value(arg, &scope))
}

/// An or-chain of `ctx.read_u8` byte reads assembling `nb` stream bytes at `pc + off`.
fn byte_read_cpp(off: usize, nb: usize, endian: Endian) -> String {
    let mut terms = Vec::new();

    for i in 0..nb {
        let shift = match endian {
            Endian::Little => i * 8,
            Endian::Big => (nb - 1 - i) * 8,
        };
        terms.push(format!(
            "((uint64_t)ctx.read_u8(pc + {}) << {shift})",
            off + i
        ));
    }

    terms.join(" | ")
}

/// The return statement of a stream accessor: mask `raw` to the value width, sign-extend when
/// signed and truncate to the accessor's return type, matching the Rust backend exactly.
fn stream_value_cpp(ty: &FieldTy) -> String {
    let mask = mask_u64(ty.value_width);
    match (ty.signed, ty.value_width <= 32) {
        (true, true) => format!(
            "(int32_t)(uint32_t)sext64(raw & {mask:#x}ull, {})",
            ty.value_width
        ),
        (true, false) => format!("(int64_t)sext64(raw & {mask:#x}ull, {})", ty.value_width),
        (false, true) => format!("(uint32_t)(raw & {mask:#x}ull)"),
        (false, false) => format!("(uint64_t)(raw & {mask:#x}ull)"),
    }
}

/// The `DisasmCtx` interface, the per-operand stream accessors and `stream_len`.
fn disasm_ctx_support_cpp(isa: &Isa, m: &Model) -> String {
    let handle = handle_ty(isa);
    let wb = (isa.window_bits() as usize).div_ceil(8);
    let acc_names = computed_accessor_names(isa);

    let mut s = String::from("// ---- contextual disassembly ----\n\n");
    s.push_str("// Host context for contextual disassembly (stream bytes, symbols, modes).\n");
    s.push_str("struct DisasmCtx {\n");
    s.push_str("    virtual ~DisasmCtx() = default;\n\n");
    s.push_str("    virtual uint8_t read_u8(uint64_t addr) const = 0;\n\n");
    s.push_str("    // Resolve `addr` to a symbol. On a hit, fill `name`/`off` and return true.\n");
    s.push_str(
        "    virtual bool symbol(uint64_t addr, std::string& name, uint64_t& off) const {\n",
    );
    s.push_str("        (void)addr;\n        (void)name;\n        (void)off;\n");
    s.push_str("        return false;\n    }\n\n");
    s.push_str("    virtual uint64_t mode(const char* name) const {\n");
    s.push_str("        (void)name;\n        return 0;\n    }\n};\n\n");

    // Stream operand accessors, reading fetched bytes past the opcode window.
    let mut emitted: HashSet<String> = HashSet::new();
    for &idx in &isa.instr_order() {
        let inst = &isa.instrs[idx];
        // The running stream offset: a static byte count plus, once an expression-width fetch
        // precedes, dynamic byte-count terms over `ctx.mode(..)`.
        let mut off = wb;
        let mut dyn_terms: Vec<String> = Vec::new();
        for c in &inst.computed {
            let Some(arg) = fetch_expr(&c.expr) else {
                continue;
            };
            let const_bits = fetch_width(&c.expr);
            let method = comp_acc(&acc_names, inst, c);

            // Folded fetch operands share one accessor. Emit each unique name once, but always
            // advance the per-instruction stream offset.
            if emitted.insert(method.clone()) {
                let ret = ret_type(&c.ty);
                let val = stream_value_cpp(&c.ty);

                let _ = writeln!(
                    s,
                    "// stream operand `{}` of `{}`, read at `pc`.",
                    c.name, inst.name
                );
                let _ = writeln!(
                    s,
                    "static inline {ret} {method}(uint64_t pc, const DisasmCtx& ctx) {{"
                );

                if let (Some(bits), true) = (const_bits, dyn_terms.is_empty()) {
                    // Static offset and width.
                    let nb = (bits as usize).div_ceil(8);
                    let raw = byte_read_cpp(off, nb, isa.decoder.endian);
                    let _ = writeln!(s, "    uint64_t raw = {raw};");
                } else {
                    // Mode-dependent offset or width: compute both at runtime.
                    let off_expr = if dyn_terms.is_empty() {
                        format!("{off}ull")
                    } else {
                        format!("{off}ull + {}", dyn_terms.join(" + "))
                    };
                    let bits_expr = fetch_bits_cpp(isa, arg);
                    let shift = match isa.decoder.endian {
                        Endian::Little => "8 * i",
                        Endian::Big => "8 * (nb - 1 - i)",
                    };
                    let _ = writeln!(s, "    uint64_t off = {off_expr};");
                    let _ = writeln!(s, "    uint64_t nb = ({bits_expr} + 7) / 8;");
                    s.push_str("    uint64_t raw = 0;\n");
                    s.push_str("    for (uint64_t i = 0; i < nb; i++) {\n");
                    let _ = writeln!(
                        s,
                        "        raw |= (uint64_t)ctx.read_u8(pc + off + i) << ({shift});"
                    );
                    s.push_str("    }\n");
                }

                let _ = writeln!(s, "    return {val};");
                s.push_str("}\n\n");
            }

            match (const_bits, dyn_terms.is_empty()) {
                (Some(bits), true) => off += (bits as usize).div_ceil(8),
                _ => dyn_terms.push(format!("(({} + 7) / 8)", fetch_bits_cpp(isa, arg))),
            }
        }
    }

    // stream_len, id-keyed so callers already holding an opcode id skip the re-classify. The
    // lengths are a table over opcode ids (and mode combinations when a fetch width varies).
    let (lp, la) = if m.modal {
        ("unsigned combo, ", "combo, ")
    } else {
        ("", "")
    };
    let lens = stream_len_table(isa, m, wb);
    let n = isa.tree.opcode_count();
    let rows: Vec<String> = lens
        .iter()
        .map(|row| {
            row.iter()
                .map(|v| v.to_string())
                .collect::<Vec<_>>()
                .join(",")
        })
        .collect();
    if lens.len() > 1 {
        s.push_str(
            "// Total byte length of each opcode (window + fetched operands), per mode combination.\n",
        );
        let _ = writeln!(
            s,
            "static const uint8_t OPCODE_STREAM_LEN[{}][{n}] = {{",
            lens.len()
        );
        for row in &rows {
            let _ = writeln!(s, "    {{{row}}},");
        }
        s.push_str("};\n\n");
        s.push_str("// Total byte length of opcode `id` (window + fetched operands).\n");
        s.push_str(
            "static inline uint8_t stream_len_of(unsigned combo, int id) { return OPCODE_STREAM_LEN[combo][id]; }\n\n",
        );
    } else {
        s.push_str("// Total byte length of each opcode (window + fetched operands).\n");
        let _ = writeln!(
            s,
            "static const uint8_t OPCODE_STREAM_LEN[{n}] = {{{}}};\n",
            rows[0]
        );
        // A combo-independent table never reads the combo; drop the parameter name then.
        let id_lp = if m.modal { "unsigned, " } else { "" };
        s.push_str("// Total byte length of opcode `id` (window + fetched operands).\n");
        let _ = writeln!(
            s,
            "static inline uint8_t stream_len_of({id_lp}int id) {{ return OPCODE_STREAM_LEN[id]; }}\n"
        );
    }

    s.push_str("// Total byte length of the instruction at `word` (window + fetched operands).\n");
    let _ = writeln!(
        s,
        "static inline uint8_t stream_len({lp}{handle} word) {{ return stream_len_of({la}classify({la}word)); }}\n"
    );
    s
}

/// Total byte length per opcode id (window + fetched operands): one row per mode combination
/// when a fetch width depends on the combination, else a single row.
fn stream_len_table(isa: &Isa, m: &Model, wb: usize) -> Vec<Vec<usize>> {
    let combos = if m.modal { isa.mode_combos() } else { 1 };
    let rows: Vec<Vec<usize>> = (0..combos)
        .map(|c| {
            isa.tree
                .opcodes
                .iter()
                .map(|op| {
                    if op.instr == usize::MAX {
                        wb
                    } else {
                        wb + fetched_bytes_combo(isa, &isa.instrs[op.instr], c)
                    }
                })
                .collect()
        })
        .collect();
    if rows.iter().all(|r| *r == rows[0]) {
        vec![rows[0].clone()]
    } else {
        rows
    }
}

/// A synthetic unsigned 64bit type for template placeholders that name a decode variable rather
/// than an operand (mirrors the Rust backend's untyped `ctx_value` fallback).
fn u64_field_ty() -> FieldTy {
    FieldTy {
        base: BaseTy::U(64),
        xforms: Vec::new(),
        disp: Disp::None,
        type_name: None,
        raw_width: 64,
        value_width: 64,
        signed: false,
        subdecoder: None,
    }
}

/// The two symbol-hit statements shared by the `:sym` and `:rel` renderers.
fn sym_hit_cpp(indent: &str, s: &mut String) {
    let _ = writeln!(s, "{indent}    __r += __n;");
    let _ = writeln!(
        s,
        "{indent}    if (__o != 0) {{ snprintf(buf, sizeof buf, \"+0x%llx\", (unsigned long long)__o); __r += buf; }}"
    );
}

fn ctx_render_segs_cpp(
    segs: &[Seg],
    acc: &BTreeMap<String, (String, FieldTy)>,
    cond_acc: &BTreeMap<String, String>,
    fetched: &HashSet<String>,
    total: &str,
    indent: &str,
    s: &mut String,
) {
    let deeper = format!("{indent}    ");
    for seg in segs {
        match seg {
            Seg::Lit(t) => {
                let _ = writeln!(s, "{indent}__r += {};", c_string(t));
            }
            Seg::Cond { cond, then, els } => {
                let _ = writeln!(
                    s,
                    "{indent}if (({}) != 0) {{",
                    emit_cond(cond, "word", cond_acc)
                );
                ctx_render_segs_cpp(then, acc, cond_acc, fetched, total, &deeper, s);
                let _ = writeln!(s, "{indent}}} else {{");
                ctx_render_segs_cpp(els, acc, cond_acc, fetched, total, &deeper, s);
                let _ = writeln!(s, "{indent}}}");
            }
            Seg::SubField { field, output } => {
                let call = if fetched.contains(field) {
                    Some(format!("__op_{}", sanitize(field)))
                } else {
                    acc.get(field).map(|(m, _)| m.clone())
                };
                match (
                    call,
                    acc.get(field).and_then(|(_, ty)| ty.subdecoder.clone()),
                ) {
                    (Some(call), Some(sdn)) => {
                        let _ = writeln!(
                            s,
                            "{indent}__r += {}((unsigned long long)({call}));",
                            sub_fn_name_cpp(&sdn, output)
                        );
                    }
                    _ => {
                        let _ = writeln!(
                            s,
                            "{indent}__r += {};",
                            c_string(&format!("{{{field}.{output}}}"))
                        );
                    }
                }
            }
            Seg::Field { name, fmt } => {
                let (val, ty) = if fetched.contains(name) {
                    let ty = acc
                        .get(name)
                        .map(|(_, t)| t.clone())
                        .unwrap_or_else(u64_field_ty);
                    (format!("__op_{}", sanitize(name)), ty)
                } else if let Some((method, ty)) = acc.get(name) {
                    (method.clone(), ty.clone())
                } else if let Some(raw) = cond_acc.get(name) {
                    // Not an operand: a decode variable, resolved through `ctx.mode(..)`.
                    (raw.clone(), u64_field_ty())
                } else {
                    let _ = writeln!(s, "{indent}__r += {};", c_string(&format!("{{{name}}}")));
                    continue;
                };

                if fmt.rel {
                    let _ = writeln!(s, "{indent}{{");
                    let _ = writeln!(
                        s,
                        "{indent}    uint64_t __abs = (uint64_t)((__int128)pc + (__int128)({total}) + (__int128)({val})) & 0xffffull;"
                    );
                    let _ = writeln!(s, "{indent}    std::string __n;");
                    let _ = writeln!(s, "{indent}    uint64_t __o = 0;");
                    let _ = writeln!(s, "{indent}    if (ctx.symbol(__abs, __n, __o)) {{");
                    sym_hit_cpp(&deeper, s);
                    let _ = writeln!(s, "{indent}    }} else {{");
                    let _ = writeln!(
                        s,
                        "{indent}        snprintf(buf, sizeof buf, \"%04llx\", (unsigned long long)__abs); __r += buf;"
                    );
                    let _ = writeln!(s, "{indent}    }}");
                    let _ = writeln!(s, "{indent}}}");
                    continue;
                }
                if fmt.sym {
                    let _ = writeln!(s, "{indent}{{");
                    let _ = writeln!(s, "{indent}    std::string __n;");
                    let _ = writeln!(s, "{indent}    uint64_t __o = 0;");
                    let _ = writeln!(
                        s,
                        "{indent}    if (ctx.symbol((uint64_t)({val}), __n, __o)) {{"
                    );
                    sym_hit_cpp(&deeper, s);
                    let _ = writeln!(s, "{indent}    }} else {{");
                    let _ = writeln!(s, "{indent}        {}", render_call_cpp(&val, fmt, &ty));
                    let _ = writeln!(s, "{indent}    }}");
                    let _ = writeln!(s, "{indent}}}");
                    continue;
                }
                let _ = writeln!(s, "{indent}{}", render_call_cpp(&val, fmt, &ty));
            }
        }
    }
}

/// Per-instruction contextual renderers plus the `disasm_ctx(pc, ctx)` entry point.
fn disasm_ctx_fn_cpp(isa: &Isa, m: &Model) -> String {
    let handle = handle_ty(isa);
    let wb = (isa.window_bits() as usize).div_ceil(8);
    let acc_names = computed_accessor_names(isa);

    let mut s = String::new();

    for &idx in &isa.instr_order() {
        let inst = &isa.instrs[idx];
        let _ = writeln!(
            s,
            "static inline std::pair<std::string, uint8_t> disasm_ctx_{}({handle} word, uint64_t pc, const DisasmCtx& ctx) {{",
            sanitize(&inst.name)
        );
        s.push_str("    char buf[64];\n");
        s.push_str("    (void)buf;\n    (void)word;\n    (void)pc;\n    (void)ctx;\n\n");

        for c in &inst.computed {
            if is_fetch(&c.expr) {
                let _ = writeln!(
                    s,
                    "    {} __op_{} = {}(pc, ctx);",
                    ret_type(&c.ty),
                    sanitize(&c.name),
                    comp_acc(&acc_names, inst, c)
                );
            }
        }

        // The instruction's total byte length: static unless a fetch width is mode-dependent.
        let total = if fetch_has_expr(inst) {
            let terms: Vec<String> = inst
                .computed
                .iter()
                .filter_map(|c| fetch_expr(&c.expr))
                .map(|arg| format!("(({} + 7) / 8)", fetch_bits_cpp(isa, arg)))
                .collect();
            let _ = writeln!(
                s,
                "    uint8_t __total = (uint8_t)({wb}ull + {});",
                terms.join(" + ")
            );
            "__total".to_string()
        } else {
            format!("{}", wb + fetched_bytes(inst))
        };

        s.push_str("\n    std::string __r;\n");

        let acc = op_acc(&acc_names, inst);
        let mut cond_acc = acc_methods(&acc);
        // Mode reads inside display conditions and templates resolve through the host context
        // at runtime; fetched operands resolve to the `__op_*` locals bound above.
        for md in &isa.modes {
            cond_acc.insert(md.name.clone(), format!("ctx.mode({})", c_string(&md.name)));
        }
        let fetched: HashSet<String> = inst
            .computed
            .iter()
            .filter(|c| is_fetch(&c.expr))
            .map(|c| c.name.clone())
            .collect();
        for name in &fetched {
            cond_acc.insert(name.clone(), format!("__op_{}", sanitize(name)));
        }

        ctx_render_segs_cpp(
            inst.ctx_pick_arm(),
            &acc,
            &cond_acc,
            &fetched,
            &total,
            "    ",
            &mut s,
        );

        let _ = writeln!(
            s,
            "\n    return std::pair<std::string, uint8_t>(__r, {total});"
        );
        s.push_str("}\n\n");
    }

    // The opcode window read from `pc`.
    let read0 = {
        let mut terms = Vec::new();
        for i in 0..wb {
            let shift = match isa.decoder.endian {
                Endian::Little => i * 8,
                Endian::Big => (wb - 1 - i) * 8,
            };
            terms.push(format!("((uint64_t)ctx.read_u8(pc + {i}) << {shift})"));
        }
        terms.join(" | ")
    };

    s.push_str(
        "// Classify at `pc`, fetch stream operands, render with symbols. Returns (text, len).\n",
    );
    s.push_str(
        "static inline std::pair<std::string, uint8_t> disasm_ctx(uint64_t pc, const DisasmCtx& ctx) {\n",
    );
    let _ = writeln!(s, "    {handle} word = ({handle})({read0});");
    if m.modal {
        let modes: Vec<String> = isa
            .modes
            .iter()
            .map(|md| format!("ctx.mode({})", c_string(&md.name)))
            .collect();
        let _ = writeln!(s, "    unsigned combo = pack_modes({});", modes.join(", "));
        s.push_str("    switch (classify(combo, word)) {\n");
    } else {
        s.push_str("    switch (classify(word)) {\n");
    }
    for &idx in &isa.instr_order() {
        let inst = &isa.instrs[idx];
        let _ = writeln!(
            s,
            "    case OP_{}: return disasm_ctx_{}(word, pc, ctx);",
            cname(&inst.name),
            sanitize(&inst.name)
        );
    }
    let _ = writeln!(
        s,
        "    default: return std::pair<std::string, uint8_t>(\"(invalid)\", {wb});"
    );
    s.push_str("    }\n}\n");
    s
}
