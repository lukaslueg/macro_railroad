//! Expose one alternative at an end of a sequence and immediately fold
//! it with a sibling. For example, (AX | Y) B | AZ becomes A (XB | Z) | YB.
//! Copying B is worthwhile only if sharing A saves more leaves.

use super::{Fold, Matcher, Matcher::*, Normalizer, TransformVisitor, sharing::weight};

#[derive(Default)]
pub(super) struct Redistribute {
    pub(super) changed: bool,
}

impl Redistribute {
    fn shared_end<'a>(
        exposed: impl Iterator<Item = &'a Matcher>,
        peer: impl Iterator<Item = &'a Matcher>,
    ) -> (usize, usize) {
        exposed
            .zip(peer)
            .take_while(|(a, b)| a == b)
            .fold((0, 0), |(len, gain), (item, _)| {
                (len + 1, gain + weight(item))
            })
    }

    /// Look through the edge without expanding the tree. The match can
    /// extend past the alternative into the rest of the sequence.
    fn find_fold(arms: &[Matcher], i: usize, prefix: bool) -> Option<(usize, Fold)> {
        let Sequence(items) = &arms[i] else {
            return None;
        };
        let (edge, rest) = if prefix {
            items.split_first()?
        } else {
            items.split_last()?
        };
        let alternatives = match edge {
            Choice(v) => v.as_slice(),
            // The empty alternative could share at most the cost of copying rest.
            Optional(inner) => std::slice::from_ref(inner.as_ref()),
            _ => return None,
        };
        let cost = rest.iter().map(weight).sum::<usize>();
        for (index, branch) in alternatives.iter().enumerate() {
            let branch = Fold::items(branch);
            for (j, other) in arms.iter().enumerate() {
                if i == j {
                    continue;
                }
                let peer = Fold::items(other);
                let (len, gain) = if prefix {
                    Self::shared_end(branch.iter().chain(rest), peer.iter())
                } else {
                    Self::shared_end(rest.iter().chain(branch).rev(), peer.iter().rev())
                };
                if gain > cost {
                    // The exposed arm will be appended just before applying the fold.
                    let fold = Fold {
                        indices: vec![j, arms.len()],
                        prefix: if prefix { len } else { 0 },
                        suffix: if prefix { 0 } else { len },
                    };
                    return Some((index, fold));
                }
            }
        }
        None
    }

    fn redistribute_once(arms: &mut Vec<Matcher>) -> bool {
        for i in 0..arms.len() {
            for prefix in [true, false] {
                let Some((index, fold)) = Self::find_fold(arms, i, prefix) else {
                    continue;
                };
                let Sequence(items) = &mut arms[i] else {
                    unreachable!()
                };
                let edge = if prefix { 0 } else { items.len() - 1 };
                // Move the selected alternative and clone only the shared context.
                let node = items.remove(edge);
                let mut exposed = Vec::with_capacity(items.len() + 1);
                exposed.extend_from_slice(items);
                let branch = match node {
                    Choice(mut alternatives) => {
                        let branch = alternatives.remove(index);
                        items.insert(edge, Choice(alternatives));
                        branch
                    }
                    Optional(inner) => *inner,
                    _ => unreachable!(),
                };
                exposed.insert(edge, branch);
                let mut arm = Sequence(exposed);
                Normalizer::normalize(&mut arm);
                arms.push(arm);
                let merged = fold.apply(arms);
                arms.push(merged);
                return true;
            }
        }
        false
    }
}

impl TransformVisitor for Redistribute {
    fn visit(&mut self, m: &mut Matcher) {
        self.visit_children(m);
        Normalizer::normalize(m);
        if let Choice(arms) = m
            && Self::redistribute_once(arms)
        {
            self.changed = true;
            Normalizer.visit(m);
        }
    }
}
