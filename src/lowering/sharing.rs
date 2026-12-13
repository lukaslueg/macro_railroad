//! Estimate how much sharing a fold would break at the opposite end of a
//! choice. Later folds can recover some of it if their results coincide.

use super::{End, Fold, Matcher};

type Group<'a> = &'a [(End<'a>, usize)];

pub(super) fn weight(item: &Matcher) -> usize {
    use Matcher::*;
    match item {
        Empty => 0,
        Literal(_) | NonTerminal { .. } | Comment(_) | InternalMacroHint => 1,
        Group(inner) | Optional(inner) => weight(inner),
        Repeat { content, separator } => weight(content) + usize::from(separator.is_some()),
        Choice(items) | Sequence(items) => items.iter().map(weight).sum(),
    }
}

/// Prefer a fold that protects at least as much sharing as it breaks.
/// Break ties by group size, weight of both shared ends, then prefix.
pub(super) fn select<'a>(rules: &[Matcher], ends: Group<'a>) -> Option<(Group<'a>, usize, usize)> {
    let measure = |group| {
        let (prefix, suffix) = Fold::measure(rules, group);
        (group, prefix, suffix)
    };
    let groups = || ends.chunk_by(|a, b| a.0 == b.0).filter(|g| g.len() > 1);
    let largest = groups().max_by_key(|g| g.len())?;
    // A group covering every nonempty arm cannot split any shared path.
    if largest.len() * 2 == ends.len() || groups().nth(1).is_none() {
        return Some(measure(largest));
    }

    let mut candidates: Vec<_> = groups()
        .map(|group| Candidate {
            group,
            lost_sharing: 0,
            sharing_at_risk: 0,
        })
        .collect();
    let split = candidates.partition_point(|c| c.is_prefix());
    let (prefixes, suffixes) = candidates.split_at_mut(split);
    if !prefixes.is_empty() && !suffixes.is_empty() {
        score(rules, prefixes, suffixes);
        score(rules, suffixes, prefixes);
    }

    // Measure the shared ends only for contenders. On an exact tie
    // max_by_key picks the greatest end in the original sorted order.
    let best = candidates.iter().map(Candidate::priority).max()?;
    candidates
        .iter()
        .filter(|c| c.priority() == best)
        .map(|c| measure(c.group))
        .max_by_key(|&(group, prefix, suffix)| {
            let items = Fold::items(&rules[group[0].1]);
            let shared_weight: usize = items[..prefix]
                .iter()
                .chain(&items[items.len() - suffix..])
                .map(weight)
                .sum();
            (shared_weight, matches!(group[0].0, End::Prefix(_)))
        })
}

struct Candidate<'a> {
    group: Group<'a>,
    lost_sharing: usize,
    sharing_at_risk: usize,
}

impl Candidate<'_> {
    fn priority(&self) -> (bool, usize) {
        (self.lost_sharing <= self.sharing_at_risk, self.group.len())
    }

    fn is_prefix(&self) -> bool {
        matches!(self.group[0].0, End::Prefix(_))
    }
}

/// Walk one trie, charging each shared edge to opposing folds that split
/// it and crediting the root for the copies those splits put at risk.
fn score(rules: &[Matcher], roots: &mut [Candidate<'_>], opponents: &mut [Candidate<'_>]) {
    let mut opponent = vec![None; rules.len()];
    for (id, candidate) in opponents.iter().enumerate() {
        for &(_, arm) in candidate.group {
            opponent[arm] = Some(id);
        }
    }

    // Count the arms on the current edge and remember whether the whole
    // opponent was contained in this root at depth zero.
    let mut overlaps = vec![(0, false); opponents.len()];
    let mut arms = Vec::new();
    for root in roots {
        arms.clear();
        arms.extend(root.group.iter().map(|&(_, i)| i));
        if !arms.iter().any(|&i| opponent[i].is_some()) {
            continue;
        }
        shared_edges(rules, &mut arms, root.is_prefix(), |edge, depth, item| {
            let ids = || edge.iter().filter_map(|&i| opponent[i]);
            for id in ids() {
                overlaps[id].0 += 1;
            }

            let cost = weight(item);
            let mut fragments = 0;
            let mut remaining = edge.len();
            for id in ids() {
                // Charge each crossing once, even if several arms intersect.
                let (count, contained) = &mut overlaps[id];
                let overlap = std::mem::take(count);
                if overlap == 0 {
                    continue;
                }
                let other = &mut opponents[id];
                if depth == 0 {
                    *contained = overlap == other.group.len();
                }
                // Nested paths can coexist. Only partial overlaps force a split.
                if overlap == edge.len() || overlap == other.group.len() {
                    continue;
                }
                other.lost_sharing += cost;
                // An opponent entirely inside the root can still fold there.
                if !*contained {
                    fragments += 1;
                    remaining -= overlap;
                }
            }
            // Each fragment after the first needs another copy. All arms
            // untouched by competing folds form a single residual fragment.
            fragments += usize::from(remaining > 0);
            root.sharing_at_risk += (fragments - 1) * cost;
        });
    }
}

/// In lexicographic order, every trie edge covers a contiguous slice.
/// Walk only shared edges, stopping when an arm ends or becomes unique.
fn shared_edges(
    rules: &[Matcher],
    arms: &mut [usize],
    prefix: bool,
    mut visit: impl FnMut(&[usize], usize, &Matcher),
) {
    let items = |i: usize| Fold::items(&rules[i]);
    if arms.len() > 2 {
        if prefix {
            arms.sort_unstable_by_key(|&i| items(i));
        } else {
            arms.sort_unstable_by(|&i, &j| items(i).iter().rev().cmp(items(j).iter().rev()));
        }
    }
    let at = |i: usize, depth| {
        if prefix {
            items(i).get(depth)
        } else {
            items(i).iter().rev().nth(depth)
        }
    };
    let mut pending = vec![(&*arms, 0)];
    while let Some((edge, depth)) = pending.pop() {
        let Some(item) = at(edge[0], depth) else {
            continue;
        };
        visit(edge, depth, item);
        let next = depth + 1;
        for child in edge.chunk_by(|&i, &j| at(i, next) == at(j, next)) {
            if child.len() > 1 {
                pending.push((child, next));
            }
        }
    }
}
