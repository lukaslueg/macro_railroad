//! Compare the symbolic paths through two lowered matcher trees. Fragment names,
//! fragment kinds, group boundaries and annotations are observable. We don't
//! parse Rust fragments or model macro expansion and arm priority.

use macro_railroad::{
    lowering::{MacroRules, Matcher},
    parser::{self, Fragment},
};
use std::collections::{BTreeMap, HashSet, VecDeque};

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum Symbol<'a> {
    Literal(&'a str),
    Fragment(&'a str, &'a Fragment),
    GroupOpen,
    GroupClose,
    Comment(&'a str),
    InternalMacroHint,
}

#[derive(Debug, PartialEq, Eq)]
enum Difference<'a> {
    Added(Vec<Symbol<'a>>),
    Lost(Vec<Symbol<'a>>),
}

type State = usize;
const START: State = 0;
const ACCEPT: State = 1;

/// A nondeterministic finite automaton. Each state lists its outgoing edges.
/// An edge with no symbol (epsilon) can be followed without consuming input.
struct Nfa<'a>(Vec<Vec<(Option<Symbol<'a>>, State)>>);

impl<'a> Nfa<'a> {
    fn new(matcher: &'a Matcher) -> Self {
        let mut nfa = Self(vec![Vec::new(), Vec::new()]);
        nfa.add(START, matcher, ACCEPT);
        nfa
    }

    fn state(&mut self) -> State {
        self.0.push(Vec::new());
        self.0.len() - 1
    }

    fn edge(&mut self, from: State, symbol: Option<Symbol<'a>>, to: State) {
        self.0[from].push((symbol, to));
    }

    fn add(&mut self, from: State, matcher: &'a Matcher, to: State) {
        use Matcher::*;
        match matcher {
            Literal(s) => self.edge(from, Some(Symbol::Literal(s)), to),
            NonTerminal { name, fragment } => {
                self.edge(from, Some(Symbol::Fragment(name, fragment)), to)
            }
            Comment(s) => self.edge(from, Some(Symbol::Comment(s)), to),
            InternalMacroHint => self.edge(from, Some(Symbol::InternalMacroHint), to),
            Empty => self.edge(from, None, to),
            // An empty choice renders as Empty and accepts the empty path.
            Choice(arms) if arms.is_empty() => self.edge(from, None, to),
            Choice(arms) => {
                for arm in arms {
                    self.add(from, arm, to);
                }
            }
            Optional(inner) => {
                self.edge(from, None, to);
                self.add(from, inner, to);
            }
            Sequence(items) => {
                let mut current = from;
                for item in items {
                    let next = self.state();
                    self.add(current, item, next);
                    current = next;
                }
                self.edge(current, None, to);
            }
            Group(inner) => {
                let start = self.state();
                let end = self.state();
                self.edge(from, Some(Symbol::GroupOpen), start);
                self.add(start, inner, end);
                self.edge(end, Some(Symbol::GroupClose), to);
            }
            Repeat { content, separator } => {
                // Keep the loop private to this arm. The surrounding choice
                // can share both endpoints with other arms.
                let start = self.state();
                let end = self.state();
                self.edge(from, None, start);
                self.add(start, content, end);
                self.edge(end, None, to);
                self.edge(end, separator.as_deref().map(Symbol::Literal), start);
            }
        }
    }

    /// Follow all epsilon edges, checking acceptance and collecting every
    /// possible destination for each next symbol.
    fn step(&self, mut pending: Vec<State>) -> (bool, BTreeMap<Symbol<'a>, Vec<State>>) {
        let mut seen = vec![false; self.0.len()];
        let mut next = BTreeMap::<_, Vec<State>>::new();
        while let Some(state) = pending.pop() {
            if seen[state] {
                continue;
            }
            seen[state] = true;
            for &(label, to) in &self.0[state] {
                match label {
                    None => pending.push(to),
                    Some(symbol) => next.entry(symbol).or_default().push(to),
                }
            }
        }
        // Each set of states needs a unique representation for the visited set.
        for states in next.values_mut() {
            states.sort_unstable();
            states.dedup();
        }
        (seen[ACCEPT], next)
    }

    /// Breadth-first search finds a shortest distinguishing path. Revisiting
    /// the same pair of state sets cannot reveal any new continuations, so
    /// even unbounded repetitions need no limit on their iteration count.
    fn difference(&self, other: &Self) -> Option<Difference<'a>> {
        let mut queue = VecDeque::from([((vec![START], vec![START]), Vec::new())]);
        let mut visited = HashSet::new();
        while let Some((pair, path)) = queue.pop_front() {
            if !visited.insert(pair.clone()) {
                continue;
            }
            let (accepted_before, mut before) = self.step(pair.0);
            let (accepted_after, mut after) = other.step(pair.1);
            if accepted_before != accepted_after {
                return Some(if accepted_after {
                    Difference::Added(path)
                } else {
                    Difference::Lost(path)
                });
            }

            // Explore the union of both alphabets. A missing transition leaves
            // that side in the empty set, which rejects every continuation.
            for &symbol in after.keys() {
                before.entry(symbol).or_default();
            }
            for (symbol, left) in before {
                let right = after.remove(&symbol).unwrap_or_default();
                let mut extended = path.clone();
                extended.push(symbol);
                queue.push_back(((left, right), extended));
            }
        }
        None
    }
}

pub(super) fn check(src: &str) {
    let raw = MacroRules::from(parser::parse(src).expect(src));
    for hide_internal in [false, true] {
        for ungroup in [false, true] {
            // These options deliberately change the observable tree. Establish
            // the baseline after applying them, before any optimization.
            let mut original = raw.clone();
            if hide_internal {
                original.remove_internal();
            }
            if ungroup {
                original.ungroup();
            }
            let expected = Nfa::new(&original.rules);
            let compare = |phase: &str, tree: &MacroRules| {
                if let Some(difference) = expected.difference(&Nfa::new(&tree.rules)) {
                    panic!(
                        "{}! {phase} (hide_internal={hide_internal}, ungroup={ungroup}) {difference:?}",
                        original.name
                    );
                }
            };

            let mut normalized = original.clone();
            normalized.normalize();
            compare("normalize", &normalized);

            let mut folded = original.clone();
            folded.foldcommontails();
            compare("foldcommontails", &folded);
            let mut again = folded.clone();
            again.normalize();
            assert_eq!(
                folded, again,
                "{}! foldcommontails left unnormalized rules (hide_internal={hide_internal}, ungroup={ungroup})",
                original.name
            );
            again.foldcommontails();
            assert_eq!(
                folded, again,
                "{}! foldcommontails did not reach a fixed point (hide_internal={hide_internal}, ungroup={ungroup})",
                original.name
            );

            // Folding creates nested choices that redistribution can act on.
            folded.redistribute();
            compare("foldcommontails + redistribute", &folded);

            let mut factored = original.clone();
            factored.factor_optional();
            compare("factor_optional", &factored);

            let mut merged = original.clone();
            merged.merge_groups();
            compare("merge_groups", &merged);

            let mut redistributed = original.clone();
            redistributed.redistribute();
            compare("redistribute", &redistributed);

            let mut optimized = original.clone();
            optimized.optimize_tree();
            compare("optimize_tree", &optimized);

            let mut renormalized = optimized.clone();
            renormalized.normalize();
            assert_eq!(
                optimized, renormalized,
                "{}! optimize_tree left unnormalized rules (hide_internal={hide_internal}, ungroup={ungroup})",
                original.name
            );

            let mut again = optimized.clone();
            again.optimize_tree();
            assert_eq!(
                optimized, again,
                "{}! optimize_tree did not reach a fixed point (hide_internal={hide_internal}, ungroup={ungroup})",
                original.name
            );
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use Difference::{Added, Lost};
    use Matcher::*;

    fn lit(s: &str) -> Matcher {
        Literal(s.into())
    }

    fn seq(s: &str) -> Matcher {
        Sequence(s.chars().map(|c| Literal(c.to_string())).collect())
    }

    fn repeat(content: Matcher, separator: Option<&str>) -> Matcher {
        Repeat {
            content: Box::new(content),
            separator: separator.map(String::from),
        }
    }

    fn diff<'a>(before: &'a Matcher, after: &'a Matcher) -> Option<Difference<'a>> {
        Nfa::new(before).difference(&Nfa::new(after))
    }

    #[test]
    fn distinguishes_correlated_arms_from_independent_choices() {
        let arms = Choice(vec![seq("AB"), seq("CD")]);
        let product = Sequence(vec![
            Choice(vec![lit("A"), lit("C")]),
            Choice(vec![lit("B"), lit("D")]),
        ]);
        let ad = vec![Symbol::Literal("A"), Symbol::Literal("D")];
        assert_eq!(diff(&arms, &product), Some(Added(ad.clone())));
        assert_eq!(diff(&product, &arms), Some(Lost(ad)));
    }

    #[test]
    fn finds_the_shortest_difference_across_arms() {
        let before = Choice(vec![seq("ABC"), lit("Z")]);
        let after = seq("AD");
        assert_eq!(
            diff(&before, &after),
            Some(Lost(vec![Symbol::Literal("Z")]))
        );
    }

    #[test]
    fn checks_the_empty_path_and_handles_epsilon_cycles() {
        let a = lit("A");
        let optional = Optional(Box::new(a.clone()));
        assert_eq!(diff(&a, &optional), Some(Added(vec![])));
        assert_eq!(diff(&optional, &a), Some(Lost(vec![])));
        for m in [Choice(vec![]), Sequence(vec![]), repeat(Empty, None)] {
            assert_eq!(diff(&Empty, &m), None);
        }
        // (A?)+ accepts exactly A*.
        assert_eq!(
            diff(
                &repeat(optional, None),
                &Optional(Box::new(repeat(a, None)))
            ),
            None
        );
    }

    #[test]
    fn separators_are_consumed_only_between_iterations() {
        let plain = repeat(lit("A"), None);
        let comma = repeat(lit("A"), Some(","));
        assert_eq!(
            diff(&plain, &comma),
            Some(Lost(vec![Symbol::Literal("A"); 2]))
        );
        let expanded = Sequence(vec![lit("A"), Optional(Box::new(repeat(seq(",A"), None)))]);
        assert_eq!(diff(&comma, &expanded), None);
        assert_eq!(
            diff(
                &repeat(Empty, Some(",")),
                &Optional(Box::new(repeat(lit(","), None)))
            ),
            None
        );
    }

    #[test]
    fn repetition_cannot_loop_through_a_sibling_arm() {
        let alternatives = Choice(vec![repeat(lit("A"), None), lit("B")]);
        let merged = repeat(Choice(vec![lit("A"), lit("B")]), None);
        assert_eq!(
            diff(&alternatives, &merged),
            Some(Added(vec![Symbol::Literal("A"), Symbol::Literal("B")]))
        );
    }

    #[test]
    fn symbols_preserve_fragment_identity_and_literal_boundaries() {
        let fragment = |name: &str, fragment| NonTerminal {
            name: name.to_owned(),
            fragment,
        };
        let expr = fragment("a", Fragment::Expr);
        for other in [
            fragment("b", Fragment::Expr),
            fragment("a", Fragment::Expr2021),
            lit("a"),
        ] {
            assert!(diff(&expr, &other).is_some());
        }
        assert!(diff(&lit("=>"), &seq("=>")).is_some());
    }

    #[test]
    fn group_boundaries_and_annotations_are_observable() {
        assert!(diff(&Group(Box::new(lit("A"))), &lit("A")).is_some());
        assert!(diff(&Comment("a".into()), &Comment("b".into())).is_some());
        assert!(diff(&Comment("a".into()), &lit("a")).is_some());
        assert!(diff(&InternalMacroHint, &Empty).is_some());
    }

    #[test]
    fn detects_a_difference_after_64_repetitions() {
        let bounded = Sequence(vec![Optional(Box::new(lit("A"))); 64]);
        let unbounded = Optional(Box::new(repeat(lit("A"), None)));
        assert_eq!(
            diff(&bounded, &unbounded),
            Some(Added(vec![Symbol::Literal("A"); 65]))
        );
    }
}
