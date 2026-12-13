//! Generator-only specialization of the resolved newtype classifier into lookup tables.
//!
//! The search proposes a mask. Only exact restriction and reconstruction decide whether the
//! resulting physical tables are safe to emit.

mod diagram;
mod search;
#[cfg(test)]
mod tests;

use super::*;
use diagram::{Diagram, Edge};

/// Budget of auxiliary table entries: secondary tables across all residuals, or byte-length rows.
const MAX_AUX: usize = 131_072;
/// Most distinct residual codes one primary table may refer to.
const MAX_CODES: usize = 512;
/// Most word bits a primary key may gather.
const MAX_KEY_BITS: u32 = 22;
/// Most entries a `u16` primary table may hold.
const MAX_WIDE_ENTRIES: usize = 262_144;
/// Primary entry flag: the id below it is invalid if any of its reserved bits is set.
const TAG: usize = 256;
/// Primary entry flag of a length plan: the instruction has the longer width.
const LONG: usize = 128;

/// The highest set bit of a nonzero mask.
fn highest(mask: u32) -> u32 {
    1 << (31 - mask.leading_zeros())
}

/// The set bits of a mask, highest first: the order in which the diagram tests them.
fn bits(mut mask: u32) -> Vec<u32> {
    let mut out = Vec::new();
    while mask != 0 {
        let bit = highest(mask);
        out.push(bit);
        mask ^= bit;
    }
    out
}

/// The expression gathering the bits of `mask` in `word` into a dense table index.
///
/// Runs pack from low to high. Each shifts by its raw offset less the number of already packed
/// bits, so no left shift or host feature is needed.
fn index(mut mask: u32) -> String {
    let mut terms = Vec::new();
    let mut packed = 0;
    while mask != 0 {
        let lo = mask.trailing_zeros();
        let width = (mask >> lo).trailing_ones();
        let run = (u32::MAX >> (32 - width)) << lo;
        let shift = lo - packed;
        let out = run >> shift;
        terms.push(format!("((word >> {shift}) & {out:#x})"));
        mask ^= run;
        packed += width;
    }
    format!("({}) as usize", terms.join(" | "))
}

/// A `static` array of `values`, 32 to a line.
fn array(s: &mut String, name: &str, ty: &str, values: &[impl std::fmt::Display]) {
    let _ = writeln!(s, "static {name}: [{ty}; {}] = [", values.len());
    // Written in place: `rows` would allocate a string per entry of a table this large.
    for row in values.chunks(32) {
        for v in row {
            let _ = write!(s, "{v},");
        }
        s.push('\n');
    }
    s.push_str("];\n");
}

/// What a primary entry the key leaves unresolved does with the rest of the word.
enum Residual {
    /// `yes` when the bits of `mask` equal `value`, else `no`.
    Compare {
        mask: u32,
        value: u32,
        yes: Edge,
        no: Edge,
    },
    /// A secondary table keyed by the bits of `mask`.
    Table { mask: u32, entries: Vec<Edge> },
    /// The original tree classifier, for support too wide for a secondary table.
    Original,
}

impl Residual {
    /// A single exceptional path with the same terminal on every miss.
    fn comparison(d: &Diagram, mut edge: Edge, no: Edge) -> Option<Self> {
        let mut mask = 0;
        let mut value = 0;
        while let Some(b) = d.branch(edge) {
            mask |= b.bit;
            if b.high == no {
                edge = b.low;
            } else if b.low == no {
                value |= b.bit;
                edge = b.high;
            } else {
                return None;
            }
        }
        Some(Self::Compare {
            mask,
            value,
            yes: edge,
            no,
        })
    }

    /// The cheapest form of `edge`: a comparison, a secondary table within the `remaining`
    /// budget, or the original classifier.
    fn build(d: &mut Diagram, edge: Edge, remaining: &mut usize) -> Option<Self> {
        let b = d.branch(edge)?;
        for no in [b.high, b.low] {
            if d.branch(no).is_none() {
                if let Some(cmp) = Self::comparison(d, edge, no) {
                    return Some(cmp);
                }
            }
        }

        let mask = d.support(edge)?;
        if mask.count_ones() > 16 {
            return Some(Self::Original);
        }
        let n = 1 << mask.count_ones();
        *remaining = remaining.checked_sub(n)?;
        let mut entries = vec![0; n];
        d.partition(edge, mask, &mut entries)?;
        Some(Self::Table { mask, entries })
    }
}

/// A primary entry, read back according to the plan's encoding.
enum Entry {
    /// A terminal edge: an opcode id, tagged with `LONG` in a length plan.
    Leaf(Edge),
    /// An opcode id that is invalid if any of its reserved bits is set.
    Reserved(usize),
    /// An index into the residuals.
    Code(usize),
}

/// A verified table classifier: a primary table indexed by the word bits of a key, plus the
/// residuals and reserved-bit masks its entries refer to.
pub(super) struct Plan {
    /// The word bits gathered into the primary index.
    mask: u32,
    /// One entry per key value, read through [`Plan::entry`].
    primary: Vec<u16>,
    /// The opcode count, where residual codes start.
    base: usize,
    residuals: Vec<Residual>,
    /// Per opcode id, the bits that make a tagged entry invalid when set.
    reserved: Option<Box<[u32; TAG]>>,
    /// The short and long widths of a length plan.
    widths: Option<[u16; 2]>,
}

impl Plan {
    /// The table classifier for `isa`, or `None` if the spec is out of scope or no table
    /// verifies.
    pub fn build(isa: &Isa) -> Option<Self> {
        if !isa.modes.is_empty()
            || isa.prefix.is_some()
            || !isa.decoder.context.is_empty()
            || !matches!(isa.window_bits(), 16 | 32)
            || isa.handle_bits() != isa.window_bits()
            || !(32..=4096).contains(&isa.instrs.len())
            || isa.tree.residuals.is_empty()
        {
            return None;
        }

        let base = isa.tree.opcode_count();
        let widths = match &isa.length {
            Some(len) => {
                let distinct: BTreeSet<_> = len.arms.iter().map(|a| a.bits).collect();
                if base > LONG || distinct.len() != 2 || len.arms.last()?.cond.is_some() {
                    return None;
                }
                Some([*distinct.first()?, *distinct.last()?])
            }
            None => None,
        };

        let mut d = Diagram::new();
        let source = d.source(isa)?;
        let (root, mask) = match widths {
            Some(pair) => {
                let root = d.joint(isa, source, pair)?;
                (root, d.support(root)?)
            }
            None => (source, search::choose(&mut d, source, isa)?),
        };

        let mut plan = Self::pack(&mut d, root, mask, base, widths)?;
        if isa.window_bits() == 32 && base <= TAG && !plan.residuals.is_empty() {
            plan.try_reserved();
        }
        if plan.primary.len() > MAX_WIDE_ENTRIES && plan.wide() {
            return None;
        }
        plan.verify(&mut d, root).then_some(plan)
    }

    /// Partition `root` by the key `mask` into a primary table, with a residual for each distinct
    /// edge the key leaves unresolved.
    fn pack(
        d: &mut Diagram,
        root: Edge,
        mask: u32,
        base: usize,
        widths: Option<[u16; 2]>,
    ) -> Option<Self> {
        if mask == 0 || mask.count_ones() > MAX_KEY_BITS {
            return None;
        }
        let size = 1 << mask.count_ones();
        // Skip partitioning a table that `build` would reject as too wide.
        if base > 256 && size > MAX_WIDE_ENTRIES {
            return None;
        }
        let mut parts = vec![0; size];
        d.partition(root, mask, &mut parts)?;

        let mut primary = Vec::with_capacity(size);
        let mut residuals = Vec::new();
        let mut codes = HashMap::new();
        let mut remaining = MAX_AUX;
        let mut unresolved = 0;
        for edge in parts {
            if d.branch(edge).is_none() {
                primary.push(u16::try_from(edge).ok()?);
                continue;
            }
            unresolved += 1;
            if widths.is_some() || unresolved > size / 2 {
                return None;
            }
            let code = match codes.get(&edge) {
                Some(&code) => code,
                None => {
                    if residuals.len() >= MAX_CODES {
                        return None;
                    }
                    let code = base + residuals.len();
                    residuals.push(Residual::build(d, edge, &mut remaining)?);
                    codes.insert(edge, code);
                    code
                }
            };
            primary.push(u16::try_from(code).ok()?);
        }

        Some(Self {
            mask,
            primary,
            base,
            residuals,
            reserved: None,
            widths,
        })
    }

    /// Fold residuals that only reject reserved bits into tagged entries with a mask per id.
    ///
    /// Commit only after checking every rule. A tag must have a single interpretation for an id
    /// regardless of which primary slot held it.
    fn try_reserved(&mut self) {
        let mut masks = Box::new([0; TAG]);
        let mut tags = Vec::new();
        for r in &self.residuals {
            let &Residual::Compare {
                mask,
                value: 0,
                yes,
                no: 0,
            } = r
            else {
                return;
            };
            if yes >= self.base || (masks[yes] != 0 && masks[yes] != mask) {
                return;
            }
            masks[yes] = mask;
            tags.push((TAG | yes) as u16);
        }

        for entry in &mut self.primary {
            if let Some(code) = usize::from(*entry).checked_sub(self.base) {
                *entry = tags[code];
            }
        }
        self.reserved = Some(masks);
        self.residuals.clear();
    }

    /// Whether primary entries need `u16`.
    fn wide(&self) -> bool {
        self.reserved.is_some() || self.base + self.residuals.len() > 256
    }

    /// Read back a primary entry, or `None` for a tag out of range.
    fn entry(&self, e: u16) -> Option<Entry> {
        let e = usize::from(e);
        if self.reserved.is_some() {
            let id = e & (TAG - 1);
            return match e / TAG {
                0 => Some(Entry::Leaf(id)),
                1 => Some(Entry::Reserved(id)),
                _ => None,
            };
        }
        Some(if self.widths.is_some() || e < self.base {
            Entry::Leaf(e)
        } else {
            Entry::Code(e - self.base)
        })
    }

    /// The number of primary entries that are not a terminal.
    fn unresolved(&self) -> usize {
        self.primary
            .iter()
            .filter(|&&e| !matches!(self.entry(e), Some(Entry::Leaf(_))))
            .count()
    }

    /// Whether the stored tables encode exactly `root`.
    fn verify(&self, d: &mut Diagram, root: Edge) -> bool {
        self.reconstruct(d, root) == Some(root)
    }

    /// The diagram the stored tables encode, with `original` standing in for the tree classifier.
    ///
    /// Decode the stored values afresh. No edge from partitioning is trusted here, even if several
    /// entries share a residual code.
    fn reconstruct(&self, d: &mut Diagram, original: Edge) -> Option<Edge> {
        let mut codes = Vec::with_capacity(self.residuals.len());
        for r in &self.residuals {
            codes.push(match r {
                &Residual::Compare {
                    mask,
                    value,
                    yes,
                    no,
                } => d.compare(mask, value, yes, no)?,
                Residual::Table { mask, entries } => d.table(&bits(*mask), entries)?,
                Residual::Original => original,
            });
        }
        let mut guarded = Vec::new();
        if let Some(masks) = &self.reserved {
            for (id, &mask) in masks.iter().enumerate() {
                guarded.push(d.compare(mask, 0, id, 0)?);
            }
        }

        let mut entries = Vec::with_capacity(self.primary.len());
        for &e in &self.primary {
            entries.push(match self.entry(e)? {
                Entry::Leaf(edge) => edge,
                Entry::Reserved(id) => guarded[id],
                Entry::Code(code) => *codes.get(code)?,
            });
        }
        d.table(&bits(self.mask), &entries)
    }

    /// The tables and the table-driven `classify` that replaces the tree classifier.
    pub fn emit(&self, isa: &Isa, m: &Model) -> String {
        let handle = isa.handle_ty();
        let mut s = String::new();
        let _ = writeln!(
            s,
            "// Verified key {:#010x}, {} of {} entries direct.",
            self.mask,
            self.primary.len() - self.unresolved(),
            self.primary.len()
        );
        let ty = if self.wide() { "u16" } else { "u8" };
        array(&mut s, "PRIMARY_KEY", ty, &self.primary);
        if let Some(masks) = &self.reserved {
            array(&mut s, "RESERVED", "u32", masks.as_slice());
        }

        if self
            .residuals
            .iter()
            .any(|r| matches!(r, Residual::Original))
        {
            s.push_str(&tree_classifier(isa, m, "fn classify_original"));
        }
        if !self.residuals.is_empty() {
            let secondary = if self.base <= 256 { "u8" } else { "u16" };
            let _ = writeln!(
                s,
                "#[inline(never)]\nfn residual(word: {handle}, code: usize) -> usize {{"
            );
            s.push_str("    match code {\n");
            for (i, r) in self.residuals.iter().enumerate() {
                let _ = writeln!(s, "        {} => {{", self.base + i);
                match r {
                    Residual::Compare {
                        mask,
                        value,
                        yes,
                        no,
                    } => {
                        let _ = writeln!(
                            s,
                            "            if word & {mask:#x} == {value:#x} {{ {yes} }} else {{ {no} }}"
                        );
                    }
                    Residual::Table { mask, entries } => {
                        array(&mut s, "SECONDARY", secondary, entries);
                        let _ = writeln!(s, "            SECONDARY[{}] as usize", index(*mask));
                    }
                    Residual::Original => s.push_str("            classify_original(word)\n"),
                }
                s.push_str("        }\n");
            }
            s.push_str("        _ => 0,\n    }\n}\n");
        }

        s.push_str("#[inline(always)]\n");
        let _ = writeln!(
            s,
            "fn lookup_entry(word: {handle}) -> usize {{ PRIMARY_KEY[{}] as usize }}",
            index(self.mask)
        );
        let _ = writeln!(
            s,
            "#[inline(always)]\npub fn classify(word: {handle}) -> usize {{"
        );
        s.push_str("    let entry = lookup_entry(word);\n");
        if self.reserved.is_some() {
            let _ = writeln!(s, "    let id = entry & {};", TAG - 1);
            let _ = writeln!(
                s,
                "    if entry & {TAG} != 0 && word & RESERVED[id] != 0 {{ 0 }} else {{ id }}"
            );
        } else if self.widths.is_some() {
            let _ = writeln!(s, "    entry & {}", LONG - 1);
        } else if !self.residuals.is_empty() {
            s.push_str("    if entry < OPCODE_COUNT { entry } else { residual(word, entry) }\n");
        } else {
            s.push_str("    entry\n");
        }
        s.push_str("}\n\n");
        s
    }

    /// The `inst_len_bits` body of a length plan, read from the `LONG` flag.
    pub fn inst_len(&self) -> Option<String> {
        let [short, long] = self.widths?;
        Some(format!(
            "    if lookup_entry(word) & {LONG} == 0 {{ {short} }} else {{ {long} }}\n"
        ))
    }

    /// The `dispatch_ops` body: a match on the five bits ending at the top of the primary
    /// selector, calling a handler directly where only one id is reachable.
    ///
    /// Since all five bits are in the key, we can project the verified table directly.
    pub fn dispatch(&self, isa: &Isa, m: &Model) -> Option<String> {
        if m.grouped.is_empty() || isa.window_bits() != 32 {
            return None;
        }
        let shift = isa.tree.primary.range.hi.checked_sub(4)?;
        let select = 31u32 << shift;
        if self.mask & select != select {
            return None;
        }

        // The ids and residual codes each selector value can reach.
        let packed = (self.mask & ((1 << shift) - 1)).count_ones();
        let mut buckets = vec![(BTreeSet::new(), BTreeSet::new()); 32];
        for (k, &e) in self.primary.iter().enumerate() {
            let (ids, codes) = &mut buckets[(k >> packed) & 31];
            match self.entry(e)? {
                Entry::Leaf(edge) if self.widths.is_some() => {
                    ids.insert(edge & (LONG - 1));
                }
                Entry::Leaf(id) => {
                    ids.insert(id);
                }
                Entry::Reserved(id) => ids.extend([id, 0]),
                Entry::Code(code) => {
                    codes.insert(code);
                }
            }
        }

        let call = |id: usize| {
            if id == 0 {
                "h.on_invalid(inst)".to_string()
            } else {
                ops_call(m, &isa.tree.opcodes[id].name)
            }
        };
        let mut body = format!("    match (inst.0 >> {shift}) & 31 {{\n");
        for (i, (mut ids, codes)) in buckets.into_iter().enumerate() {
            let mut fallback = false;
            for code in codes {
                match &self.residuals[code] {
                    Residual::Compare { yes, no, .. } => ids.extend([*yes, *no]),
                    Residual::Table { entries, .. } => ids.extend(entries),
                    Residual::Original => fallback = true,
                }
            }

            let _ = write!(body, "        {i} => ");
            if fallback || ids.len() > 32 {
                body.push_str("dispatch_ops_id(h, classify(inst.0), inst),\n");
            } else if ids.len() == 1 {
                let _ = writeln!(body, "{},", call(*ids.first()?));
            } else {
                body.push_str("match classify(inst.0) {\n");
                for id in ids.into_iter().filter(|id| *id != 0) {
                    let _ = writeln!(body, "            {} => {},", id_const(isa, id), call(id));
                }
                body.push_str("            _ => h.on_invalid(inst),\n        },\n");
            }
        }
        body.push_str("        _ => h.on_invalid(inst),\n    }");
        Some(body)
    }
}

/// A `stream_len` reading a dense table indexed by the byte itself, one row per mode
/// combination, for byte windows whose trees are plain 256-entry tables.
pub(super) fn byte_lengths(isa: &Isa, m: &Model, lens: &[Vec<usize>]) -> Option<String> {
    if m.has_guard
        || isa.window_bits() != 8
        || isa.handle_bits() != 8
        || isa.prefix.is_some()
        || !isa.decoder.context.is_empty()
    {
        return None;
    }
    let combos = if m.modal { isa.combo_tree.len() } else { 1 };
    if combos > MAX_AUX / 256 {
        return None;
    }

    let (params, _) = combo_threads(m);
    let mut s = format!("#[inline]\npub fn stream_len({params}word: u8) -> u8 {{\n");
    let _ = writeln!(s, "    static BYTE_LENGTHS: [[u8; 256]; {combos}] = [");
    for i in 0..combos {
        let tree = if m.modal {
            &isa.mode_trees[isa.combo_tree[i]]
        } else {
            &isa.tree
        };
        if !tree.residuals.is_empty() || tree.slots.len() != 256 {
            return None;
        }
        let row = if lens.len() == 1 { &lens[0] } else { &lens[i] };
        s.push_str("        [");
        for slot in &tree.slots {
            let _ = write!(s, "{},", row[slot.table_value(tree.opcode_count())]);
        }
        s.push_str("],\n");
    }
    s.push_str("    ];\n");

    if m.modal && lens.len() == 1 {
        // Out-of-range classify returns invalid. Only the mode-dependent stream_len_of indexes
        // the combo and panics for such an input.
        let _ = writeln!(
            s,
            "    if combo >= MODE_COMBOS {{ return {}; }}",
            lens[0][0]
        );
    }
    let combo = if m.modal { "combo" } else { "0" };
    let _ = writeln!(s, "    BYTE_LENGTHS[{combo}][word as usize]\n}}");
    Some(s)
}
