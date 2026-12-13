//! Canonical ordered multi-terminal decision diagrams over the bits of a word.
//!
//! An edge is either a terminal value or an index into the unique table. Larger bit masks come
//! first.

use super::*;
use chipi_core::compute::{eval_value, Env};
use chipi_core::tree::{Node, Residual, Slot, SparseArm, TableKey};

/// A terminal value below `FIRST_NODE`, else a node of the unique table.
pub(super) type Edge = usize;

/// The first edge that names a node.
const FIRST_NODE: usize = 1 << 16;
/// Most nodes one diagram may hold.
const MAX_NODES: usize = 131_072;
/// Most entries each operation memo may hold.
const MAX_MEMO: usize = 4 * MAX_NODES;

/// A node: follow `low` when `bit` is clear, `high` when it is set.
#[derive(Clone, Copy, Hash, PartialEq, Eq)]
pub(super) struct Branch {
    pub bit: u32,
    pub low: Edge,
    pub high: Edge,
}

/// Shared nodes with their unique table, operation memos and a work budget.
pub(super) struct Diagram {
    nodes: Vec<Branch>,
    unique: HashMap<Branch, Edge>,
    choices: HashMap<(Edge, Edge, Edge), Edge>,
    restrictions: HashMap<(Edge, u32, bool), Edge>,
    /// Work left before every operation gives up.
    fuel: usize,
}

impl Diagram {
    /// An empty diagram with the full work budget.
    pub fn new() -> Self {
        Self {
            nodes: Vec::new(),
            unique: HashMap::new(),
            choices: HashMap::new(),
            restrictions: HashMap::new(),
            fuel: 64_000_000,
        }
    }

    /// Spend `n` units of work, or `None` once the budget runs out.
    pub fn charge(&mut self, n: usize) -> Option<()> {
        self.fuel = self.fuel.checked_sub(n)?;
        Some(())
    }

    /// The node behind `edge`, or `None` for a terminal.
    pub fn branch(&self, edge: Edge) -> Option<Branch> {
        self.nodes.get(edge.checked_sub(FIRST_NODE)?).copied()
    }

    /// The canonical edge for a test of `bit`, reduced when both children agree.
    fn node(&mut self, bit: u32, low: Edge, high: Edge) -> Option<Edge> {
        if low == high {
            return Some(low);
        }
        let branch = Branch { bit, low, high };
        if let Some(&edge) = self.unique.get(&branch) {
            return Some(edge);
        }
        if self.nodes.len() >= MAX_NODES {
            return None;
        }
        let edge = FIRST_NODE + self.nodes.len();
        self.nodes.push(branch);
        self.unique.insert(branch, edge);
        Some(edge)
    }

    /// The children of `edge` on `bit`, or `edge` twice if it does not test `bit` first.
    fn split(&self, edge: Edge, bit: u32) -> (Edge, Edge) {
        match self.branch(edge) {
            Some(b) if b.bit == bit => (b.low, b.high),
            _ => (edge, edge),
        }
    }

    /// If-then-else: `yes` where the 0/1 diagram `test` is 1, else `no`.
    fn ite(&mut self, test: Edge, yes: Edge, no: Edge) -> Option<Edge> {
        self.charge(1)?;
        if test == 0 || yes == no {
            return Some(no);
        }
        if test == 1 {
            return Some(yes);
        }
        let key = (test, yes, no);
        if let Some(&edge) = self.choices.get(&key) {
            return Some(edge);
        }
        let bit = [test, yes, no]
            .into_iter()
            .filter_map(|e| self.branch(e))
            .map(|b| b.bit)
            .max()?;
        let (t0, t1) = self.split(test, bit);
        let (y0, y1) = self.split(yes, bit);
        let (n0, n1) = self.split(no, bit);
        let low = self.ite(t0, y0, n0)?;
        let high = self.ite(t1, y1, n1)?;
        let edge = self.node(bit, low, high)?;
        if self.choices.len() >= MAX_MEMO {
            return None;
        }
        self.choices.insert(key, edge);
        Some(edge)
    }

    /// `edge` with `bit` fixed to `set`.
    fn restrict(&mut self, edge: Edge, bit: u32, set: bool) -> Option<Edge> {
        self.charge(1)?;
        let Some(b) = self.branch(edge) else {
            return Some(edge);
        };
        if b.bit < bit {
            return Some(edge);
        }
        if b.bit == bit {
            return Some(if set { b.high } else { b.low });
        }
        let key = (edge, bit, set);
        if let Some(&child) = self.restrictions.get(&key) {
            return Some(child);
        }
        let low = self.restrict(b.low, bit, set)?;
        let high = self.restrict(b.high, bit, set)?;
        let child = self.node(b.bit, low, high)?;
        if self.restrictions.len() >= MAX_MEMO {
            return None;
        }
        self.restrictions.insert(key, child);
        Some(child)
    }

    /// The mask of every bit that `root` tests.
    pub fn support(&mut self, root: Edge) -> Option<u32> {
        let mut mask = 0;
        let mut seen = HashSet::new();
        let mut pending = vec![root];
        while let Some(edge) = pending.pop() {
            self.charge(1)?;
            if let Some(b) = self.branch(edge) {
                if seen.insert(edge) {
                    mask |= b.bit;
                    pending.extend([b.low, b.high]);
                }
            }
        }
        Some(mask)
    }

    /// Fill `out` with `root` restricted to each value of `mask`, highest bit most significant.
    ///
    /// Split on the entire key, even when an omitted higher bit is still live.
    pub fn partition(&mut self, root: Edge, mask: u32, out: &mut [Edge]) -> Option<()> {
        if mask == 0 || self.branch(root).is_none() {
            self.charge(out.len())?;
            out.fill(root);
            return Some(());
        }
        let bit = highest(mask);
        let (lo, hi) = out.split_at_mut(out.len() / 2);
        let low = self.restrict(root, bit, false)?;
        let high = self.restrict(root, bit, true)?;
        self.partition(low, mask ^ bit, lo)?;
        self.partition(high, mask ^ bit, hi)
    }

    /// The diagram selecting from `entries` by the word's `bits`, the first most significant.
    ///
    /// Re-compose from the physical index order. ITE reorders children testing higher bits,
    /// including the original tree on a fallback edge.
    pub fn table(&mut self, bits: &[u32], entries: &[Edge]) -> Option<Edge> {
        let Some((&bit, rest)) = bits.split_first() else {
            return (entries.len() == 1).then(|| entries[0]);
        };
        if entries.len() < 2 || entries.len() % 2 != 0 {
            return None;
        }
        let (a, b) = entries.split_at(entries.len() / 2);
        let low = self.table(rest, a)?;
        let high = self.table(rest, b)?;
        let test = self.node(bit, 0, 1)?;
        self.ite(test, high, low)
    }

    /// `yes` when the bits of `mask` equal `val`, else `no`.
    pub fn compare(&mut self, mut mask: u32, val: u32, mut yes: Edge, no: Edge) -> Option<Edge> {
        if val & !mask != 0 {
            return Some(no);
        }
        while mask != 0 {
            self.charge(1)?;
            let bit = mask & mask.wrapping_neg();
            mask ^= bit;
            yes = if val & bit == 0 {
                self.node(bit, yes, no)?
            } else {
                self.node(bit, no, yes)?
            };
        }
        Some(yes)
    }

    /// The 0/1 diagram of a condition over `fields`, built from its truth table over the bits it
    /// reads.
    fn predicate(
        &mut self,
        expr: &Expr,
        fields: &[Field],
        width: u16,
        depth: usize,
    ) -> Option<Edge> {
        if depth > 64 {
            return None;
        }
        self.charge(1)?;
        if let Expr::Binary {
            op: op @ (BinOp::LAnd | BinOp::LOr),
            lhs,
            rhs,
            ..
        } = expr
        {
            let a = self.predicate(lhs, fields, width, depth + 1)?;
            let b = self.predicate(rhs, fields, width, depth + 1)?;
            return match op {
                BinOp::LAnd => self.ite(a, b, 0),
                _ => self.ite(a, 1, b),
            };
        }
        let mut cost = 0;
        let mask = reads(expr, fields, &mut cost, depth)?;
        if mask.count_ones() > 12 {
            return None;
        }
        let bits = bits(mask);
        let n = 1 << bits.len();
        self.charge(n * cost)?;

        let range = |name: &str| fields.iter().find(|f| f.name == name).map(|f| f.range);
        let mut entries = Vec::with_capacity(n);
        let mut word = 0u32;
        for _ in 0..n {
            let env = Env {
                word: word.into(),
                word_width: width,
                field: &|name| range(name).map(|r| ((u64::from(word) & r.mask()) >> r.lo).into()),
                width: &|name| range(name).map(|r| r.width()),
                fns: &[],
            };
            entries.push(usize::from(eval_value(expr, &env) != 0));
            word = word.wrapping_sub(mask) & mask;
        }
        self.table(&bits, &entries)
    }

    /// The diagram of the tree classifier: guarded leaves under the primary slots and residuals.
    pub fn source(&mut self, isa: &Isa) -> Option<Edge> {
        let tree = &isa.tree;
        let width = isa.window_bits();
        let mut guards = vec![1; tree.opcode_count()];
        let mut leaves = vec![0; guards.len()];
        for (id, op) in tree.opcodes.iter().enumerate().skip(1) {
            let inst = &isa.instrs[op.instr];
            if let Some(g) = &inst.guard {
                guards[id] = self.predicate(g, &inst.fields, width, 0)?;
            }
            leaves[id] = self.ite(guards[id], id, 0)?;
        }
        let mut builder = Builder {
            diagram: self,
            guards,
            leaves,
        };
        if tree.slots.len() > MAX_NODES {
            return None;
        }
        let mut entries = Vec::with_capacity(tree.slots.len());
        for slot in &tree.slots {
            entries.push(match slot {
                Slot::Invalid => 0,
                Slot::Leaf(id) => builder.leaves[*id],
                Slot::Residual(i) => match &tree.residuals[*i] {
                    Residual::Keyed {
                        key, arms, default, ..
                    } => builder.keyed(key.range, arms, *default)?,
                    Residual::Sparse { arms, .. } => builder.chain(arms)?,
                    Residual::Table { key, entries } => builder.nested(key, entries)?,
                },
            });
        }
        self.table(
            &bits(u32::try_from(tree.primary.range.mask()).ok()?),
            &entries,
        )
    }

    /// `root` with `LONG` added to every terminal where the length arms select `widths[1]`.
    ///
    /// Tag the selected length independently of validity, including id zero.
    pub fn joint(&mut self, isa: &Isa, root: Edge, widths: [u16; 2]) -> Option<Edge> {
        let mut long = 0;
        for arm in isa.length.as_ref()?.arms.iter().rev() {
            let flag = usize::from(arm.bits == widths[1]);
            long = if let Some(c) = &arm.cond {
                let test = self.predicate(c, &[], isa.window_bits(), 0)?;
                self.ite(test, flag, long)?
            } else {
                flag
            };
        }
        let tagged = self.tag_length(root, &mut HashMap::new())?;
        self.ite(long, tagged, root)
    }

    /// `edge` with `LONG` added to every terminal.
    fn tag_length(&mut self, edge: Edge, memo: &mut HashMap<Edge, Edge>) -> Option<Edge> {
        let Some(b) = self.branch(edge) else {
            return Some(edge | LONG);
        };
        if let Some(&tagged) = memo.get(&edge) {
            return Some(tagged);
        }
        let low = self.tag_length(b.low, memo)?;
        let high = self.tag_length(b.high, memo)?;
        let tagged = self.node(b.bit, low, high)?;
        memo.insert(edge, tagged);
        Some(tagged)
    }
}

/// Builds the source diagram from each opcode's guard and guarded leaf.
struct Builder<'a> {
    diagram: &'a mut Diagram,
    guards: Vec<Edge>,
    leaves: Vec<Edge>,
}

impl Builder<'_> {
    /// A keyed residual: the leaf of the arm matching the key, else the default.
    fn keyed(&mut self, range: BitRange, arms: &[(u64, usize)], default: usize) -> Option<Edge> {
        let mask = u32::try_from(range.mask()).ok()?;
        let mut out = self.leaves[default];
        for &(k, id) in arms.iter().rev() {
            let val = u32::try_from(k << range.lo).ok()?;
            let test = self.diagram.compare(mask, val, 1, 0)?;
            out = self.diagram.ite(test, self.leaves[id], out)?;
        }
        Some(out)
    }

    /// A sparse chain: the leaf of the first arm whose bits match, else invalid.
    fn chain(&mut self, arms: &[SparseArm]) -> Option<Edge> {
        let mut next = 0;
        for a in arms.iter().rev() {
            let mut test = self.diagram.compare(
                u32::try_from(a.mask).ok()?,
                u32::try_from(a.val).ok()?,
                1,
                0,
            )?;
            // Only a guard in the selection condition can fall through. Every selected leaf
            // already includes its post-selection guard.
            if a.check_guard {
                test = self.diagram.ite(test, self.guards[a.opcode], 0)?;
            }
            next = self.diagram.ite(test, self.leaves[a.opcode], next)?;
        }
        Some(next)
    }

    /// A nested secondary table, keyed by its parts in order.
    fn nested(&mut self, key: &TableKey, entries: &[Node]) -> Option<Edge> {
        if entries.len() > MAX_NODES {
            return None;
        }
        self.diagram.charge(entries.len())?;
        let mut order = Vec::new();
        for part in &key.parts {
            order.extend(bits(u32::try_from(part.range.mask()).ok()?));
        }
        let mut children = Vec::with_capacity(entries.len());
        for node in entries {
            children.push(match node {
                Node::Invalid => 0,
                Node::Leaf(id) => self.leaves[*id],
                Node::Chain(arms) => self.chain(arms)?,
                Node::Table { key, entries } => self.nested(key, entries)?,
            });
        }
        self.diagram.table(&order, &children)
    }
}

/// Conservative dependencies of an atomic unsigned expression. Calls and scatters can hide
/// additional work and are left to the ordinary emitter.
pub(super) fn reads(expr: &Expr, fields: &[Field], cost: &mut usize, depth: usize) -> Option<u32> {
    if depth > 64 || *cost >= 256 {
        return None;
    }
    *cost += 1;
    let mut child = |e| reads(e, fields, cost, depth + 1);
    match expr {
        Expr::Int(_) => Some(0),
        Expr::Name(n) => u32::try_from(
            fields
                .iter()
                .find(|f| f.name == n.text && n.text != "word")?
                .range
                .mask(),
        )
        .ok(),
        Expr::Slice { base, hi, lo, .. } if lo <= hi && *hi < 128 => {
            if matches!(base.as_ref(), Expr::Name(n) if n.text == "word") {
                if *hi >= 32 {
                    return None;
                }
                Some((u32::MAX >> (31 - hi)) & (u32::MAX << lo))
            } else {
                child(base)
            }
        }
        Expr::Unary { rhs, .. } => child(rhs),
        Expr::Binary { lhs, rhs, .. } => Some(child(lhs)? | child(rhs)?),
        Expr::Cond {
            cond, then, els, ..
        } => Some(child(cond)? | child(then)? | child(els)?),
        _ => None,
    }
}
