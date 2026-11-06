//! Decode-tree construction and per-node lowering.
//!
//! The tree picks a primary selector. This is the widest selector constrained by every leaf, or a
//! synthesised full-unit key for small windows. It builds a dense table over the selector's value
//! space, then resolves each slot to a leaf, an invalid slot, or a residual matcher over the
//! discriminating bits. Ambiguity (two leaves that match the same word with no priority) and table
//! holes are reported here. One tree is produced per distinct filtered leaf set: mode combinations
//! whose constraints select the same leaves share a tree through `Built::combo_tree`.

use crate::lower::Resolved;
use crate::model::{BitRange, Mode, Selector};
use chipi_syntax::{Diag, Span};
use std::sync::Arc;

/// A named contiguous key over the window.
#[derive(Clone, Debug)]
pub struct SelKey {
    pub name: String,
    pub range: BitRange,
}

/// How a table node is realised in generated code. Cosmetic in dumps, informs backends.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Lowering {
    Dense,
    Residual,
    Inline,
    Sparse,
    Table,
}

impl Lowering {
    pub fn label(self) -> &'static str {
        match self {
            Lowering::Dense => "dense-table",
            Lowering::Residual => "residual-match",
            Lowering::Inline => "inline",
            Lowering::Sparse => "sparse-match",
            Lowering::Table => "secondary-table",
        }
    }
}

/// A primary-table slot.
#[derive(Clone, Debug)]
pub enum Slot {
    Invalid,
    Leaf(usize),
    Residual(usize),
}

impl Slot {
    /// The dense-table entry for this slot. `base` is where residual ids start (one past the last
    /// opcode id), so a residual `ri` routes to `base + ri`.
    pub fn table_value(&self, base: usize) -> usize {
        match self {
            Slot::Invalid => 0,
            Slot::Leaf(id) => *id,
            Slot::Residual(ri) => base + ri,
        }
    }
}

/// One arm of a sparse verify chain: route to `opcode` when `(word & mask) == val`.
///
/// With `check_guard` set, the leaf's `when` guard is part of the match: a failed guard falls
/// through to the next arm instead of selecting the leaf. This is how leaves separable only by
/// guards share a slot. Arms of pre-existing specificity chains keep `check_guard = false`, so
/// their guards still run once after classification (failure means reserved, not fallthrough).
#[derive(Clone, Debug)]
pub struct SparseArm {
    pub mask: u64,
    pub val: u64,
    pub opcode: usize,
    pub check_guard: bool,
}

#[derive(Clone, Debug)]
pub enum Residual {
    /// Every candidate fixes one shared contiguous key with a distinct value.
    Keyed {
        key: SelKey,
        lowering: Lowering,
        /// `(key value, opcode id)`, sorted by key value.
        arms: Vec<(u64, usize)>,
        default: usize,
    },
    /// An ordered, most-specific-first mask/compare chain falling through to invalid.
    Sparse {
        lowering: Lowering,
        arms: Vec<SparseArm>,
    },
    /// A dense secondary table over `key`, built from a long verify chain: every entry holds the
    /// arms of that chain which can still match a word with that key value, reduced to a
    /// [`Node`]. Entries that still hold several arms may split again on another key.
    Table { key: TableKey, entries: Vec<Node> },
}

/// The bits a secondary table is indexed by: one contiguous range, or two when no single range
/// tells the arms apart well enough (`parts[0]` forms the high bits of the index, `parts[1]`
/// the low bits). Every part lies outside the primary key and every enclosing table's key.
#[derive(Clone, Debug)]
pub struct TableKey {
    pub parts: Vec<SelKey>,
}

impl TableKey {
    pub fn width(&self) -> u16 {
        self.parts.iter().map(|p| p.range.width()).sum()
    }

    pub fn mask(&self) -> u64 {
        self.parts.iter().fold(0, |m, p| m | p.range.mask())
    }

    /// The table index of `word`.
    pub fn index(&self, word: u64) -> u64 {
        self.parts.iter().fold(0, |acc, p| {
            let w = p.range.width();
            (acc << w) | ((word >> p.range.lo) & low_mask(w))
        })
    }

    /// The word bits that index `k` stands for (the inverse of [`TableKey::index`] on the key's
    /// bits, zero elsewhere).
    pub fn expand(&self, mut k: u64) -> u64 {
        let mut word = 0;
        for p in self.parts.iter().rev() {
            let w = p.range.width();
            word |= (k & low_mask(w)) << p.range.lo;
            k >>= w;
        }
        word
    }

    /// The parts' names joined with `+`, high part first.
    pub fn name(&self) -> String {
        self.parts
            .iter()
            .map(|p| p.name.as_str())
            .collect::<Vec<_>>()
            .join("+")
    }
}

fn low_mask(w: u16) -> u64 {
    if w >= 64 {
        u64::MAX
    } else {
        (1u64 << w) - 1
    }
}

/// One entry of a secondary table (see [`Residual::Table`]).
#[derive(Clone, Debug)]
pub enum Node {
    /// No chain arm can match a word with this key value.
    Invalid,
    /// Exactly one arm can match, and every bit it fixes is covered by the keys already looked
    /// up on the way here: no further compare is needed.
    Leaf(usize),
    /// The arms that can match, in chain order; `(word & mask) == val` (and the guard, when
    /// `check_guard` is set) picks the first one that holds, else invalid.
    Chain(Vec<SparseArm>),
    /// A further dense table over another key.
    Table { key: TableKey, entries: Vec<Node> },
}

impl Node {
    /// Every chain arm reachable from this node, depth first.
    pub fn arms(&self) -> Vec<&SparseArm> {
        match self {
            Node::Invalid | Node::Leaf(_) => Vec::new(),
            Node::Chain(arms) => arms.iter().collect(),
            Node::Table { entries, .. } => entries.iter().flat_map(|e| e.arms()).collect(),
        }
    }
}

impl Residual {
    /// Every chain arm of this residual, including those inside secondary tables.
    pub fn arms(&self) -> Vec<&SparseArm> {
        match self {
            Residual::Keyed { .. } => Vec::new(),
            Residual::Sparse { arms, .. } => arms.iter().collect(),
            Residual::Table { entries, .. } => entries.iter().flat_map(|e| e.arms()).collect(),
        }
    }
}

// ---------------------------------------------------------------- flattening

/// The widest secondary key (table entries = 2^bits). Keyed residuals up to this width are
/// flattened to tables too; wider ones stay a compare in code.
pub const MAX_SECONDARY_BITS: u16 = 10;

/// One primary slot of a flattened tree: the secondary key bits to gather (two ranges, each
/// possibly empty) and where that slot's entry block starts in [`Flat::entries`]. The index
/// into the block is `((word >> lo1) & mask(w1)) << w2 | ((word >> lo2) & mask(w2))`.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Desc {
    pub lo1: u16,
    pub w1: u16,
    pub lo2: u16,
    pub w2: u16,
    pub off: usize,
}

impl Desc {
    fn stub(off: usize) -> Desc {
        Desc {
            lo1: 0,
            w1: 0,
            lo2: 0,
            w2: 0,
            off,
        }
    }

    fn of(key: &TableKey, off: usize) -> Desc {
        let (lo1, w1) = (key.parts[0].range.lo, key.parts[0].range.width());
        let (lo2, w2) = key
            .parts
            .get(1)
            .map_or((0, 0), |p| (p.range.lo, p.range.width()));
        Desc {
            lo1,
            w1,
            lo2,
            w2,
            off,
        }
    }

    /// The number of entries in this slot's block.
    pub fn block_len(&self) -> usize {
        1usize << (self.w1 + self.w2)
    }
}

/// One flattened table entry. With `id` below the opcode count it is the result once
/// `(word & mask) == val` holds (invalid otherwise; a leaf has `mask == 0`). An `id` of
/// `base + j` instead runs [`Flat::code`]`[j]`.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Entry {
    pub mask: u64,
    pub val: u64,
    pub id: usize,
}

/// A table entry that needs code of its own.
#[derive(Clone, Debug)]
pub enum Code<'a> {
    /// A keyed residual too wide for a table: a match on the key value.
    Keyed {
        key: &'a SelKey,
        arms: &'a [(u64, usize)],
        default: usize,
    },
    /// A verify chain (several arms, or a guard-checked one).
    Chain(&'a [SparseArm]),
    /// A nested table whose block starts at `off` in [`Flat::entries`].
    Table { key: &'a TableKey, off: usize },
}

/// A tree laid out as data for the generated classifier: `descs[primary]` says which entry
/// block to index with which bits, the entry verifies its fixed bits and yields the opcode, and
/// only the entries that cannot be expressed that way route to a `code` node. Nested tables
/// live in the same `entries` array at their own offset.
pub struct Flat<'a> {
    pub descs: Vec<Desc>,
    pub entries: Vec<Entry>,
    pub code: Vec<Code<'a>>,
}

impl<'a> Flat<'a> {
    /// The code sentinels (`base + j`) that occur in `entries[off..off + len]`, ascending.
    pub fn sentinels(&self, off: usize, len: usize, base: usize) -> Vec<usize> {
        let mut v: Vec<usize> = self.entries[off..off + len]
            .iter()
            .map(|e| e.id)
            .filter(|&id| id >= base)
            .collect();
        v.sort_unstable();
        v.dedup();
        v
    }

    /// The code sentinels reachable straight from a primary slot's block, ascending.
    pub fn top_sentinels(&self, base: usize) -> Vec<usize> {
        let mut v: Vec<usize> = self
            .descs
            .iter()
            .flat_map(|d| self.sentinels(d.off, d.block_len(), base))
            .collect();
        v.sort_unstable();
        v.dedup();
        v
    }

    fn stub(&mut self, stubs: &mut Vec<(usize, usize)>, id: usize) -> usize {
        if let Some((_, off)) = stubs.iter().find(|(i, _)| *i == id) {
            return *off;
        }
        let off = self.entries.len();
        self.entries.push(Entry {
            mask: 0,
            val: 0,
            id,
        });
        stubs.push((id, off));
        off
    }

    fn place_table(&mut self, base: usize, nodes: &'a [Node]) -> usize {
        let off = self.entries.len();
        self.entries.extend(
            std::iter::repeat(Entry {
                mask: 0,
                val: 0,
                id: 0,
            })
            .take(nodes.len()),
        );
        for (i, n) in nodes.iter().enumerate() {
            let e = match n {
                Node::Invalid => Entry {
                    mask: 0,
                    val: 0,
                    id: 0,
                },
                Node::Leaf(id) => Entry {
                    mask: 0,
                    val: 0,
                    id: *id,
                },
                Node::Chain(arms) if arms.len() == 1 && !arms[0].check_guard => Entry {
                    mask: arms[0].mask,
                    val: arms[0].val,
                    id: arms[0].opcode,
                },
                Node::Chain(arms) => {
                    let j = self.code.len();
                    self.code.push(Code::Chain(arms));
                    Entry {
                        mask: 0,
                        val: 0,
                        id: base + j,
                    }
                }
                Node::Table { key, entries } => {
                    let j = self.code.len();
                    self.code.push(Code::Table { key, off: 0 });
                    let nested = self.place_table(base, entries);
                    self.code[j] = Code::Table { key, off: nested };
                    Entry {
                        mask: 0,
                        val: 0,
                        id: base + j,
                    }
                }
            };
            self.entries[off + i] = e;
        }
        off
    }
}

impl Tree {
    /// Lay the tree out as data (see [`Flat`]). Deterministic: code nodes are numbered in slot
    /// order, nested tables depth first.
    pub fn flatten(&self) -> Flat<'_> {
        let base = self.opcode_count();
        let mut f = Flat {
            descs: Vec::with_capacity(self.slots.len()),
            entries: Vec::new(),
            code: Vec::new(),
        };
        let mut stubs: Vec<(usize, usize)> = Vec::new();

        for slot in &self.slots {
            let desc = match slot {
                Slot::Invalid => Desc::stub(f.stub(&mut stubs, 0)),
                Slot::Leaf(id) => Desc::stub(f.stub(&mut stubs, *id)),
                Slot::Residual(ri) => match &self.residuals[*ri] {
                    Residual::Keyed {
                        key, arms, default, ..
                    } if key.range.width() <= MAX_SECONDARY_BITS => {
                        let off = f.entries.len();
                        for k in 0..(1u64 << key.range.width()) {
                            let id = arms
                                .iter()
                                .find(|(kv, _)| *kv == k)
                                .map_or(*default, |(_, id)| *id);
                            f.entries.push(Entry {
                                mask: 0,
                                val: 0,
                                id,
                            });
                        }
                        Desc {
                            lo1: key.range.lo,
                            w1: key.range.width(),
                            lo2: 0,
                            w2: 0,
                            off,
                        }
                    }
                    Residual::Keyed {
                        key, arms, default, ..
                    } => {
                        let j = f.code.len();
                        f.code.push(Code::Keyed {
                            key,
                            arms,
                            default: *default,
                        });
                        Desc::stub(f.stub(&mut stubs, base + j))
                    }
                    Residual::Sparse { arms, .. } => {
                        let j = f.code.len();
                        f.code.push(Code::Chain(arms));
                        Desc::stub(f.stub(&mut stubs, base + j))
                    }
                    Residual::Table { key, entries } => {
                        let off = f.place_table(base, entries);
                        Desc::of(key, off)
                    }
                },
            };
            f.descs.push(desc);
        }
        f
    }
}

#[derive(Clone, Debug)]
pub struct Opcode {
    pub name: String,
    /// Index into `Isa.instrs`, or `usize::MAX` for the reserved `Invalid` slot 0.
    pub instr: usize,
}

#[derive(Clone, Debug)]
pub struct Tree {
    pub primary: SelKey,
    pub primary_lowering: Lowering,
    pub slots: Vec<Slot>,
    pub residuals: Vec<Residual>,
    /// The opcode-id table. It is identical for every tree of a build (ids are global), so all
    /// trees share one allocation; cloning a tree copies a pointer, not the table.
    pub opcodes: Arc<Vec<Opcode>>,
    pub n_invalid: usize,
}

impl Tree {
    pub fn opcode_count(&self) -> usize {
        self.opcodes.len()
    }
}

/// The cross-product build output. `trees` holds one tree per distinct filtered leaf set (not
/// per combination); `combo_tree[combo]` maps each mode combination to its tree in `trees`.
pub struct Built {
    pub trees: Vec<Tree>,
    pub combo_tree: Vec<usize>,
    pub errors: Vec<Diag>,
    pub warnings: Vec<Diag>,
}

struct Leaf {
    id: usize,
    /// Declaration order (index into `instrs`): the priority order of guard chains.
    decl: usize,
    fixed_mask: u64,
    fixed_val: u64,
    name: String,
    guarded: bool,
    span: Span,
    mode_constraints: Vec<(usize, u64)>,
}

const MAX_PRIMARY_BITS: u16 = 16;

pub fn build(r: &Resolved) -> Built {
    let mut errors = Vec::new();
    let mut warnings = Vec::new();

    // Shared opcode ids: 0 = Invalid, then instructions sorted by name for a stable order.
    let mut order: Vec<usize> = (0..r.instrs.len()).collect();
    order.sort_by(|&a, &b| r.instrs[a].name.cmp(&r.instrs[b].name));

    let mut opcodes = vec![Opcode {
        name: "Invalid".to_string(),
        instr: usize::MAX,
    }];
    let mut id_of = vec![0usize; r.instrs.len()];
    for &idx in &order {
        id_of[idx] = opcodes.len();
        opcodes.push(Opcode {
            name: r.instrs[idx].name.clone(),
            instr: idx,
        });
    }

    let leaves: Vec<Leaf> = r
        .instrs
        .iter()
        .enumerate()
        .map(|(idx, inst)| {
            let (mask, val) = inst.fixed_mask_val();
            Leaf {
                id: id_of[idx],
                decl: idx,
                fixed_mask: mask,
                fixed_val: val,
                name: inst.name.clone(),
                guarded: inst.guard.is_some(),
                span: inst.span,
                mode_constraints: inst.mode_constraints.clone(),
            }
        })
        .collect();

    let opcodes = Arc::new(opcodes);

    let window = r.decoder.unit_bits as u16;
    let primary = match pick_primary(r, &leaves, window) {
        Ok(p) => p,
        Err(e) => {
            errors.push(e);
            return Built {
                trees: vec![empty_tree(opcodes)],
                combo_tree: vec![0],
                errors,
                warnings,
            };
        }
    };

    let combos = r
        .modes
        .iter()
        .map(|m| m.cardinality)
        .product::<u64>()
        .max(1);

    // The cap is on the raw cross-product, not the count of distinct trees. Per-combination
    // artifacts (the combo->tree map, one classify wrapper and dispatch arm per combination in
    // every backend) scale with the raw count regardless of tree sharing, and a spec whose modes
    // do not discriminate leaves should shrink its mode declarations rather than lean on the
    // deduplication.
    if combos > 256 {
        let breakdown: Vec<String> = r
            .modes
            .iter()
            .map(|m| format!("{}: {}", m.name, m.cardinality))
            .collect();
        errors.push(Diag::error(
            "ModeBudgetExceeded",
            format!(
                "mode cross-product is {combos} combinations ({}), over the 256 cap; shrink the \
                 widest mode or move it out of decode (guards can read modes without splitting \
                 tables)",
                breakdown.join(" x ")
            ),
            r.instrs.first().map(|i| i.span).unwrap_or(Span::at(0)),
        ));
        return Built {
            trees: vec![],
            combo_tree: vec![],
            errors,
            warnings,
        };
    }

    // Build one tree per distinct filtered leaf set. Two combinations whose mode constraints
    // select the same leaves get byte-identical trees, so they share one.
    let mut trees: Vec<Tree> = Vec::new();
    let mut combo_tree = Vec::with_capacity(combos as usize);
    let mut seen: Vec<(Vec<usize>, usize)> = Vec::new();

    for combo in 0..combos {
        let scope_idx: Vec<usize> = leaves
            .iter()
            .enumerate()
            .filter(|(_, l)| {
                l.mode_constraints
                    .iter()
                    .all(|&(mi, v)| mode_value(&r.modes, combo, mi) == v)
            })
            .map(|(i, _)| i)
            .collect();

        if let Some((_, t)) = seen.iter().find(|(k, _)| *k == scope_idx) {
            combo_tree.push(*t);
            continue;
        }

        let scope: Vec<&Leaf> = scope_idx.iter().map(|&i| &leaves[i]).collect();
        let (slots, residuals, n_invalid) =
            build_slots(r, &primary, &scope, &mut errors, &mut warnings);

        trees.push(Tree {
            primary: primary.clone(),
            primary_lowering: Lowering::Dense,
            slots,
            residuals,
            opcodes: opcodes.clone(),
            n_invalid,
        });
        seen.push((scope_idx, trees.len() - 1));
        combo_tree.push(trees.len() - 1);
    }

    Built {
        trees,
        combo_tree,
        errors,
        warnings,
    }
}

fn empty_tree(opcodes: Arc<Vec<Opcode>>) -> Tree {
    Tree {
        primary: SelKey {
            name: "<none>".into(),
            range: BitRange { lo: 0, hi: 0 },
        },
        primary_lowering: Lowering::Dense,
        slots: vec![Slot::Invalid],
        residuals: Vec::new(),
        opcodes,
        n_invalid: 1,
    }
}

/// Value of mode `mi` within combination `combo` (mixed radix over cardinalities). The
/// canonical mixed-radix decode, shared with `check`'s fetch-width sweep.
pub(crate) fn mode_value(modes: &[Mode], combo: u64, mi: usize) -> u64 {
    let mut radix = 1u64;
    for m in &modes[..mi] {
        radix *= m.cardinality;
    }
    (combo / radix) % modes[mi].cardinality
}

fn build_slots(
    r: &Resolved,
    primary: &SelKey,
    leaves: &[&Leaf],
    errors: &mut Vec<Diag>,
    warnings: &mut Vec<Diag>,
) -> (Vec<Slot>, Vec<Residual>, usize) {
    let p_mask = primary.range.mask();
    let p_lo = primary.range.lo;
    let n_slots = 1usize << primary.range.width();

    let mut slots = Vec::with_capacity(n_slots);
    let mut residuals: Vec<Residual> = Vec::new();
    let mut n_invalid = 0usize;

    for v in 0..n_slots as u64 {
        let v_window = v << p_lo;
        let cands: Vec<&Leaf> = leaves
            .iter()
            .copied()
            .filter(|l| {
                let m = l.fixed_mask & p_mask;
                (l.fixed_val & m) == (v_window & m)
            })
            .collect();

        if cands.is_empty() {
            slots.push(Slot::Invalid);
            n_invalid += 1;
            continue;
        }

        let extra = cands
            .iter()
            .fold(0u64, |acc, l| acc | (l.fixed_mask & !p_mask));
        if extra == 0 {
            // The primary key fully determines the slot: pick the unique dominator.
            let dominators: Vec<&Leaf> = cands
                .iter()
                .copied()
                .filter(|win| {
                    cands
                        .iter()
                        .all(|c| (win.fixed_mask & c.fixed_mask) == c.fixed_mask)
                })
                .collect();
            if dominators.len() == 1 {
                slots.push(Slot::Leaf(dominators[0].id));
            } else if guard_separable(&cands) {
                // Masks cannot decide, but guards can: chain the candidates.
                residuals.push(guard_chain(&cands, p_mask));
                slots.push(Slot::Residual(residuals.len() - 1));
            } else {
                // No single dominator: the slot is ambiguous; report and pick most-specific.
                let (a, b) = incomparable(&cands);
                errors.push(
                    Diag::error(
                        "Ambiguous",
                        format!(
                            "`{}` and `{}` match the same encoding with no distinguishing bit \
                             (guards could decide the slot, but at most one unguarded leaf is \
                             allowed per slot)",
                            a.name, b.name
                        ),
                        a.span,
                    )
                    .label(b.span, "also matches here"),
                );
                let pick = cands
                    .iter()
                    .max_by_key(|l| l.fixed_mask.count_ones())
                    .unwrap();
                slots.push(Slot::Leaf(pick.id));
            }
            continue;
        }

        match build_residual(r, &cands, p_mask) {
            Ok(table) => {
                residuals.push(table);
                slots.push(Slot::Residual(residuals.len() - 1));
            }
            Err(mut e) => {
                errors.append(&mut e);
                slots.push(Slot::Invalid);
                n_invalid += 1;
            }
        }
    }

    if n_invalid > 0 {
        warnings.push(Diag::warning(
            "IncompleteTable",
            format!(
                "primary table `{}` has {n_invalid}/{n_slots} unmapped key(s) routed to decode_invalid",
                primary.name
            ),
            r.instrs.first().map(|i| i.span).unwrap_or(Span::at(0)),
        ));
    }

    (slots, residuals, n_invalid)
}

fn build_residual(r: &Resolved, cands: &[&Leaf], p_mask: u64) -> Result<Residual, Vec<Diag>> {
    let union = cands.iter().fold(0u64, |a, l| a | (l.fixed_mask & !p_mask));

    let lo = union.trailing_zeros() as u16;
    let hi = (63 - union.leading_zeros()) as u16;
    let key_range = BitRange { lo, hi };
    let key_mask = key_range.mask();

    // Keyed fast path: every candidate fixes exactly the contiguous key.
    if cands.iter().all(|l| (l.fixed_mask & !p_mask) == key_mask) {
        let key_name = selector_named(r, key_range).unwrap_or_else(|| format!("bits[{hi}:{lo}]"));

        // Group candidates by key value to find collisions.
        let mut groups: Vec<(u64, Vec<&Leaf>)> = Vec::new();
        for l in cands {
            let key = (l.fixed_val & key_mask) >> lo;
            match groups.iter_mut().find(|(k, _)| *k == key) {
                Some((_, g)) => g.push(l),
                None => groups.push((key, vec![l])),
            }
        }

        if groups.iter().all(|(_, g)| g.len() == 1) {
            let mut arms: Vec<(u64, usize)> = groups.iter().map(|(k, g)| (*k, g[0].id)).collect();
            arms.sort_by_key(|(k, _)| *k);

            let lowering = residual_lowering(arms.len(), key_range.width());
            return Ok(Residual::Keyed {
                key: SelKey {
                    name: key_name,
                    range: key_range,
                },
                lowering,
                arms,
                default: 0,
            });
        }

        // Key collisions: if guards can separate every colliding group, fall back to a
        // sparse chain over the whole slot; otherwise report the collisions.
        if groups.iter().all(|(_, g)| guard_separable(g)) {
            return build_sparse(r, cands, p_mask);
        }

        let mut errs = Vec::new();
        for (key, g) in groups.iter().filter(|(_, g)| g.len() > 1) {
            for pair in g.windows(2) {
                errs.push(Diag::error(
                    "Ambiguous",
                    format!(
                        "`{}` collides with `{}` on residual key {key_name} = {key:#x}",
                        pair[1].name, pair[0].name
                    ),
                    pair[1].span,
                ));
            }
        }
        return Err(errs);
    }

    build_sparse(r, cands, p_mask)
}

fn build_sparse(r: &Resolved, cands: &[&Leaf], p_mask: u64) -> Result<Residual, Vec<Diag>> {
    let mut errs = Vec::new();

    // Detect pairs that can match the same word with no strict-superset relationship. Such a
    // pair is fine when a guard can decide it (at most one of the two unguarded); the guarded
    // members become guard-checked chain arms. Two unguarded leaves stay ambiguous.
    let mut chained: Vec<usize> = Vec::new();
    for (i, a) in cands.iter().enumerate() {
        let am = a.fixed_mask & !p_mask;
        for b in &cands[i + 1..] {
            let bm = b.fixed_mask & !p_mask;
            let shared = am & bm;
            // can they match a common word? (no fixed bit disagrees on the shared region)
            if (shared & (a.fixed_val ^ b.fixed_val)) != 0 {
                continue;
            }
            let a_super = (am & bm) == bm;
            let b_super = (am & bm) == am;
            let strict = (a_super || b_super) && am != bm;
            if strict {
                continue;
            }
            if a.guarded || b.guarded {
                chained.push(a.id);
                chained.push(b.id);
            } else {
                errs.push(
                    Diag::error(
                        "Ambiguous",
                        format!(
                            "`{}` and `{}` can match the same encoding with no distinguishing \
                             bit; a `when` guard on one of them would decide the overlap",
                            a.name, b.name
                        ),
                        a.span,
                    )
                    .label(b.span, "also matches here"),
                );
            }
        }
    }

    // Most fixed bits first; among equals, guarded arms precede the unguarded fallback and
    // declaration order sets the priority of competing guards. Name breaks the final tie.
    let mut ordered: Vec<&&Leaf> = cands.iter().collect();
    ordered.sort_by(|a, b| {
        (b.fixed_mask & !p_mask)
            .count_ones()
            .cmp(&(a.fixed_mask & !p_mask).count_ones())
            .then(b.guarded.cmp(&a.guarded))
            .then(a.decl.cmp(&b.decl))
            .then(a.name.cmp(&b.name))
    });
    let arms: Vec<SparseArm> = ordered
        .iter()
        .map(|l| SparseArm {
            mask: l.fixed_mask & !p_mask,
            val: l.fixed_val & !p_mask,
            opcode: l.id,
            check_guard: l.guarded && chained.contains(&l.id),
        })
        .collect();

    if !errs.is_empty() {
        return Err(errs);
    }

    // A chain costs one compare per arm walked; a dense table over the bits that tell the
    // arms apart replaces most of that with one load.
    if let Some((key, entries)) = table_for(r, &arms, p_mask, 1) {
        return Ok(Residual::Table { key, entries });
    }

    Ok(Residual::Sparse {
        lowering: Lowering::Sparse,
        arms,
    })
}

/// Chains up to this long stay linear unless a narrow key resolves them outright: a table that
/// still leaves compares behind would not save enough to pay for it.
const CHAIN_LIMIT: usize = 3;
/// A short chain becomes a table only over a key this wide or narrower (at most 16 entries), and
/// only when every entry comes out as a leaf or a single verify: that trades the chain's
/// unpredictable compares for one load without bloating the tables.
const SHORT_SPLIT_BITS: u16 = 4;
/// Secondary tables nest at most this deep below the primary table.
const MAX_SECONDARY_DEPTH: usize = 3;

/// The table lowering for `arms` when it pays (see `CHAIN_LIMIT` and `SHORT_SPLIT_BITS`), else
/// `None` to keep the chain.
fn table_for(
    r: &Resolved,
    arms: &[SparseArm],
    consumed: u64,
    depth: usize,
) -> Option<(TableKey, Vec<Node>)> {
    if arms.len() < 2 || depth > MAX_SECONDARY_DEPTH {
        return None;
    }
    let (key, entries) = split_table(r, arms, consumed, depth)?;
    let resolved = entries.iter().all(|n| match n {
        Node::Invalid | Node::Leaf(_) => true,
        Node::Chain(c) => c.len() == 1,
        Node::Table { .. } => false,
    });
    if arms.len() > CHAIN_LIMIT || (resolved && key.width() <= SHORT_SPLIT_BITS) {
        Some((key, entries))
    } else {
        None
    }
}

/// A scored table-key candidate: `(longest chain, key width, total arms)`, the key, and the arm
/// indices per entry.
type Candidate = ((usize, u16, usize), TableKey, Vec<Vec<usize>>);

/// Find a key that splits `arms` into short per-entry chains, and build the table over it.
///
/// `consumed` holds every bit already decided by the primary key and enclosing tables; keys
/// are chosen among contiguous ranges outside it, alone or paired with a second range when
/// that separates arms the first leaves together. Among candidates the one with the shortest
/// longest entry chain wins, then the narrowest, then the one with the least total chain
/// length: the first two bound the compares left per decode, the rest keep the choice
/// deterministic. `None` when no key separates any pair of arms.
fn split_table(
    r: &Resolved,
    arms: &[SparseArm],
    consumed: u64,
    depth: usize,
) -> Option<(TableKey, Vec<Node>)> {
    let window = r.decoder.unit_bits as u16;
    let max = MAX_SECONDARY_BITS.min(window);

    // One single-range candidate per width: the position telling the most arm pairs apart.
    let mut candidates: Vec<TableKey> = Vec::new();
    for w in 1..=max {
        if let Some(range) = best_range(arms, consumed, window, w, &[]) {
            candidates.push(TableKey {
                parts: vec![sel_key(r, range)],
            });
        }
    }

    // Two-range candidates: extend each single with the range that best separates the pairs
    // it still leaves in one entry.
    let singles = candidates.clone();
    for one in &singles {
        let r1 = one.parts[0].range;
        let layout = entry_layout(arms, one);
        let mut pairs: Vec<(usize, usize)> = Vec::new();
        for entry in &layout {
            for (x, &i) in entry.iter().enumerate() {
                for &j in &entry[x + 1..] {
                    pairs.push((i, j));
                }
            }
        }
        pairs.sort_unstable();
        pairs.dedup();
        if pairs.is_empty() {
            continue;
        }
        for w2 in 1..=(max - r1.width()) {
            if let Some(r2) = best_range(arms, consumed | r1.mask(), window, w2, &pairs) {
                candidates.push(TableKey {
                    parts: vec![one.parts[0].clone(), sel_key(r, r2)],
                });
            }
        }
    }

    // Exact entry layout per candidate; pick by longest chain, then width, then total.
    let mut chosen: Option<Candidate> = None;
    for key in candidates {
        let layout = entry_layout(arms, &key);
        let longest = layout.iter().map(Vec::len).max().unwrap_or(0);
        if longest >= arms.len() {
            continue; // separates nothing
        }
        let total: usize = layout.iter().map(Vec::len).sum();
        let score = (longest, key.width(), total);
        if chosen.as_ref().map_or(true, |(s, _, _)| score < *s) {
            chosen = Some((score, key, layout));
        }
    }
    let (_, key, layout) = chosen?;

    let now_consumed = consumed | key.mask();
    let entries = layout
        .iter()
        .map(|idx| {
            let mut sub: Vec<SparseArm> = idx.iter().map(|&i| arms[i].clone()).collect();
            // Arms after one that always matches here are unreachable.
            if let Some(cut) = sub
                .iter()
                .position(|a| (a.mask & !now_consumed) == 0 && !a.check_guard)
            {
                sub.truncate(cut + 1);
            }
            match sub.as_slice() {
                [] => Node::Invalid,
                [only] if (only.mask & !now_consumed) == 0 && !only.check_guard => {
                    Node::Leaf(only.opcode)
                }
                _ => match table_for(r, &sub, now_consumed, depth + 1) {
                    Some((key, entries)) => Node::Table { key, entries },
                    None => Node::Chain(sub),
                },
            }
        })
        .collect();

    Some((key, entries))
}

/// Can arms `a` and `b` match the same word, looking only at the bits of `key_mask`?
fn shares(a: &SparseArm, b: &SparseArm, key_mask: u64) -> bool {
    ((a.mask & b.mask & key_mask) & (a.val ^ b.val)) == 0
}

/// The `w`-bit range outside `consumed` whose bits tell the most arm pairs apart (ties: the
/// least total entry-chain length, then the lowest position). With `pairs` given, only those
/// pairs count and a range that separates none of them is no candidate.
fn best_range(
    arms: &[SparseArm],
    consumed: u64,
    window: u16,
    w: u16,
    pairs: &[(usize, usize)],
) -> Option<BitRange> {
    let mut best: Option<(usize, u128, BitRange)> = None;
    for lo in 0..=(window - w) {
        let range = BitRange { lo, hi: lo + w - 1 };
        let key_mask = range.mask();
        if key_mask & consumed != 0 {
            continue;
        }
        let shared = if pairs.is_empty() {
            let mut n = 0;
            for (i, a) in arms.iter().enumerate() {
                for b in &arms[i + 1..] {
                    if shares(a, b, key_mask) {
                        n += 1;
                    }
                }
            }
            n
        } else {
            let n = pairs
                .iter()
                .filter(|(i, j)| shares(&arms[*i], &arms[*j], key_mask))
                .count();
            if n == pairs.len() {
                continue;
            }
            n
        };
        let work: u128 = arms
            .iter()
            .map(|a| 1u128 << (w - (a.mask & key_mask).count_ones() as u16))
            .sum();
        if best
            .as_ref()
            .map_or(true, |(s, k, _)| (shared, work) < (*s, *k))
        {
            best = Some((shared, work, range));
        }
    }
    best.map(|(_, _, range)| range)
}

fn sel_key(r: &Resolved, range: BitRange) -> SelKey {
    let name =
        selector_named(r, range).unwrap_or_else(|| format!("bits[{}:{}]", range.hi, range.lo));
    SelKey { name, range }
}

/// For every value of `key`, the indices (chain order) of the arms that can match a word with
/// that value: arms fixing no bit of the key appear in every entry.
fn entry_layout(arms: &[SparseArm], key: &TableKey) -> Vec<Vec<usize>> {
    let key_mask = key.mask();
    let n = 1usize << key.width();
    let fixed: Vec<(u64, u64)> = arms
        .iter()
        .map(|a| (a.mask & key_mask, a.val & a.mask & key_mask))
        .collect();
    (0..n as u64)
        .map(|k| {
            let bits = key.expand(k);
            fixed
                .iter()
                .enumerate()
                .filter(|(_, (m, want))| (bits & m) == *want)
                .map(|(i, _)| i)
                .collect()
        })
        .collect()
}

/// Can guards decide between these candidates? True when at most one is unguarded (the guarded
/// members chain in declaration order; the unguarded one, if any, is the fallback).
fn guard_separable(cands: &[&Leaf]) -> bool {
    cands.iter().filter(|l| !l.guarded).count() <= 1
}

/// A guard chain over candidates that all match every word of the slot: guarded leaves in
/// declaration order, the unguarded fallback last.
fn guard_chain(cands: &[&Leaf], p_mask: u64) -> Residual {
    let mut ordered: Vec<&&Leaf> = cands.iter().collect();
    ordered.sort_by(|a, b| b.guarded.cmp(&a.guarded).then(a.decl.cmp(&b.decl)));

    let arms = ordered
        .iter()
        .map(|l| SparseArm {
            mask: l.fixed_mask & !p_mask,
            val: l.fixed_val & !p_mask,
            opcode: l.id,
            check_guard: l.guarded,
        })
        .collect();

    Residual::Sparse {
        lowering: Lowering::Sparse,
        arms,
    }
}

/// Two candidates with no strict-superset relationship (the pair to blame for an ambiguous slot).
fn incomparable<'a>(cands: &[&'a Leaf]) -> (&'a Leaf, &'a Leaf) {
    for (i, a) in cands.iter().enumerate() {
        for b in &cands[i + 1..] {
            let (am, bm) = (a.fixed_mask, b.fixed_mask);
            let a_super = (am & bm) == bm && am != bm;
            let b_super = (am & bm) == am && am != bm;
            if !a_super && !b_super {
                return (a, b);
            }
        }
    }
    (cands[0], cands[cands.len() - 1])
}

fn residual_lowering(live: usize, key_width: u16) -> Lowering {
    let n_keys = 1u64 << key_width.min(20);
    if live <= 4 {
        Lowering::Inline
    } else if key_width <= 12 && (live as f64) / (n_keys as f64) >= 0.40 {
        Lowering::Dense
    } else {
        Lowering::Residual
    }
}

fn selector_named(r: &Resolved, range: BitRange) -> Option<String> {
    r.selectors
        .iter()
        .find(|s| s.range == range)
        .map(|s| s.name.clone())
}

/// The primary-selector choice shared by `pick_primary` and `check`'s `LengthWindow` pass:
/// among the selectors constrained by every leaf mask and narrow enough for a dense table
/// (at most [`MAX_PRIMARY_BITS`] wide), the widest wins, with most-significant range (higher
/// `lo`) then name as tiebreaks. `None` when no such selector exists; the callers apply their
/// own whole-word fallback and error reporting.
pub(crate) fn narrow_primary_selector<'a>(
    selectors: &'a [Selector],
    leaf_masks: &[u64],
) -> Option<&'a Selector> {
    let mut narrow: Vec<&Selector> = selectors
        .iter()
        .filter(|s| {
            let m = s.range.mask();
            leaf_masks.iter().all(|&lm| (lm & m) != 0)
        })
        .filter(|s| s.range.width() <= MAX_PRIMARY_BITS)
        .collect();

    narrow.sort_by(|a, b| {
        b.range
            .width()
            .cmp(&a.range.width())
            .then(b.range.lo.cmp(&a.range.lo))
            .then(a.name.cmp(&b.name))
    });
    narrow.first().copied()
}

fn pick_primary(r: &Resolved, leaves: &[Leaf], window: u16) -> Result<SelKey, Diag> {
    let leaf_masks: Vec<u64> = leaves.iter().map(|l| l.fixed_mask).collect();

    if let Some(s) = narrow_primary_selector(&r.selectors, &leaf_masks) {
        return Ok(SelKey {
            name: s.name.clone(),
            range: s.range,
        });
    }

    // declared selectors constrained by *every* leaf (all wider than the cap at this point)
    let qualifying: Vec<&Selector> = r
        .selectors
        .iter()
        .filter(|s| {
            let m = s.range.mask();
            leaf_masks.iter().all(|&lm| (lm & m) != 0)
        })
        .collect();

    if let Some(wide) = qualifying.first() {
        return Err(Diag::error(
            "NoPrimarySelector",
            format!(
                "the only selector(s) constrained by every instruction are wider than \
                 {MAX_PRIMARY_BITS} bits (e.g. `{}` is {} bits); a dense primary table would be too \
                 large. Declare a narrower discriminating selector.",
                wide.name,
                wide.range.width()
            ),
            wide.span,
        ));
    }

    if window <= 12 {
        Ok(SelKey {
            name: "word".to_string(),
            range: BitRange {
                lo: 0,
                hi: window - 1,
            },
        })
    } else {
        Err(Diag::error(
            "NoPrimarySelector",
            "cannot infer a primary selector: no declared selector is constrained by every \
             instruction, and the window is too wide for a full-unit key. Declare a `selector` that \
             every instruction constrains.",
            r.instrs.first().map(|i| i.span).unwrap_or(Span::at(0)),
        ))
    }
}
