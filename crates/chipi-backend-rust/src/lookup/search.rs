//! Beam search for the primary key of a table classifier.
//!
//! Static cost estimate only. Fixed masks and guard dependencies can overestimate the bits needed
//! after conditioning on a particular key.

use super::*;

/// Masks kept at each key size.
const BEAM: usize = 32;

/// The bits each instruction depends on, merged by shape, with the weight of that shape.
///
/// Give half the weight to the encoding volume (before guard filtering) and half to a uniform
/// distribution over instructions. Merge repeated shapes so the search does not enumerate paths
/// through a shared DAG.
fn weights(isa: &Isa, support: u32) -> Option<Vec<(u32, f64)>> {
    let mut merged = BTreeMap::new();
    let mut total = 0.0;
    for inst in &isa.instrs {
        let fixed = u32::try_from(inst.fixed_mask_val().0).ok()?;
        let mut mask = fixed;
        if let Some(g) = &inst.guard {
            mask |= diagram::reads(g, &inst.fields, &mut 0, 0)?;
        }
        let volume = (1u64 << (32 - fixed.count_ones())) as f64;
        let (mass, n) = merged.entry(mask & support).or_insert((0.0, 0.0));
        *mass += volume;
        *n += 1.0;
        total += volume;
    }
    Some(
        merged
            .into_iter()
            .map(|(mask, (mass, n))| (mask, 0.5 * (mass / total + n / isa.instrs.len() as f64)))
            .collect(),
    )
}

/// The estimated cost of keying on `mask`: lower is better.
fn score(paths: &[(u32, f64)], mask: u32) -> f64 {
    let mut cost = 0.0;
    for &(path, weight) in paths {
        let left = (path & !mask).count_ones();
        if left > 0 {
            cost += weight * (1.0 + 0.035 * f64::from(left));
        }
    }
    // One shift/OR per run, plus a cache cost that doubles with each additional index bit
    // (normalized to a 64K-entry table).
    let runs = (mask & !(mask << 1)).count_ones();
    cost + 0.016 * f64::from(runs) + 0.006 * f64::from(1u32 << mask.count_ones()) / 65536.0
}

/// The key mask for `root`: its whole support when that is small, else the best mask a beam
/// search over runs of bits finds.
pub(super) fn choose(d: &mut Diagram, root: Edge, isa: &Isa) -> Option<u32> {
    let support = d.support(root)?;
    if support == 0 {
        return None;
    }
    if support.count_ones() <= 17 {
        return Some(support);
    }
    let paths = weights(isa, support)?;

    // A run may cover don't-care bits to avoid another shift. Padding beyond either end cannot
    // improve the score.
    let mut runs = Vec::new();
    let useful = bits(support);
    for &lo in &useful {
        for &hi in useful.iter().take_while(|&&hi| hi >= lo) {
            let run = (hi | (hi - 1)) & !(lo - 1);
            if run.count_ones() <= MAX_KEY_BITS {
                runs.push(run);
            }
        }
    }

    let mut candidates = vec![Vec::new(); MAX_KEY_BITS as usize + 1];
    for &a in &runs {
        candidates[a.count_ones() as usize].push(a);
        for &b in &runs {
            if a < b && a & (b | (b >> 1)) == 0 && (a | b).count_ones() <= MAX_KEY_BITS {
                candidates[(a | b).count_ones() as usize].push(a | b);
            }
        }
    }

    let mut beam = vec![0];
    let mut best = (f64::INFINITY, 0);
    for masks in candidates.iter_mut().skip(1) {
        for &base in &beam {
            masks.extend(bits(support & !base).into_iter().map(|bit| base | bit));
        }
        masks.sort_unstable();
        masks.dedup();
        d.charge(masks.len().checked_mul(paths.len())?)?;
        let mut ranked: Vec<_> = masks
            .iter()
            .map(|&mask| (score(&paths, mask), mask))
            .collect();
        // Only the beam is kept, so rank just its members.
        let order = |a: &(f64, u32), b: &(f64, u32)| a.0.total_cmp(&b.0).then(a.1.cmp(&b.1));
        if ranked.len() > BEAM {
            ranked.select_nth_unstable_by(BEAM, order);
            ranked.truncate(BEAM);
        }
        ranked.sort_unstable_by(order);
        if let Some(&top) = ranked.first() {
            if top < best {
                best = top;
            }
        }
        beam = ranked.iter().map(|&(_, mask)| mask).collect();
    }
    (best.1 != 0).then_some(best.1)
}
