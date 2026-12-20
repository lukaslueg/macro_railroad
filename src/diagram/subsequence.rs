use crate::lowering::Matcher;

/// Take the two ordered steps of a choice that allows either step or both.
pub(super) fn take_steps(arms: &mut [Matcher]) -> Option<[Matcher; 2]> {
    let [left, right] = arms else { return None };
    take_from_arm(left, right).or_else(|| take_from_arm(right, left))
}

// A | [A] B and B | A [B] both allow A, B and AB. Keep each whole step,
// including any group or separator, and preserve the longer arm's order.
fn take_from_arm(single: &mut Matcher, longer: &mut Matcher) -> Option<[Matcher; 2]> {
    use Matcher::{Empty, Optional, Sequence};

    fn remainder(items: &mut Vec<Matcher>) -> Matcher {
        if items.len() == 1 {
            items.pop().unwrap()
        } else {
            Sequence(std::mem::take(items))
        }
    }

    let Sequence(items) = longer else { return None };
    match items.as_slice() {
        [Optional(first), _, ..] if **first == *single => {
            items.remove(0);
            Some([std::mem::replace(single, Empty), remainder(items)])
        }
        [.., _, Optional(last)] if **last == *single => {
            items.pop();
            Some([remainder(items), std::mem::replace(single, Empty)])
        }
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{lowering::MacroRules, parser};
    use std::collections::HashSet;

    include!("../../tests/fixtures/feature_names.rs");

    fn optimized(src: &str) -> Matcher {
        let mut tree = MacroRules::from(parser::parse(src).unwrap());
        tree.optimize_tree();
        tree.rules
    }

    fn literal(text: &str) -> Matcher {
        Matcher::Literal(text.to_owned())
    }

    // Enumerate the finite paths of the surrounding choice, treating whole
    // groups and repeats as symbols so their boundaries and contents count.
    fn paths(matcher: &Matcher) -> HashSet<Vec<&Matcher>> {
        match matcher {
            Matcher::Empty => HashSet::from([vec![]]),
            Matcher::Choice(arms) if arms.is_empty() => HashSet::from([vec![]]),
            Matcher::Choice(arms) => arms.iter().flat_map(paths).collect(),
            Matcher::Optional(inner) => paths(inner).into_iter().chain([vec![]]).collect(),
            Matcher::Sequence(items) => {
                items
                    .iter()
                    .fold(HashSet::from([vec![]]), |prefixes, item| {
                        let suffixes = paths(item);
                        prefixes
                            .iter()
                            .flat_map(|prefix| {
                                suffixes.iter().map(move |suffix| {
                                    prefix.iter().chain(suffix).copied().collect()
                                })
                            })
                            .collect()
                    })
            }
            symbol => HashSet::from([vec![symbol]]),
        }
    }

    fn assert_steps(matcher: Matcher, expected: [Matcher; 2]) {
        let Matcher::Choice(mut arms) = matcher.clone() else {
            panic!("expected a choice: {matcher:?}");
        };
        let steps = take_steps(&mut arms).expect("expected a subsequence");
        assert_eq!(steps, expected);
        let [first, second] = steps;
        let expanded = Matcher::Choice(vec![
            first.clone(),
            second.clone(),
            Matcher::Sequence(vec![first, second]),
        ]);
        let original = paths(&matcher);
        assert_eq!(original.len(), 3);
        assert_eq!(original, paths(&expanded));
    }

    #[test]
    fn feature_names_shares_the_default_list() {
        assert_eq!(feature_names!([log, metrics]), &["log", "metrics"]);
        assert_eq!(feature_names!(trace, profile), &["trace", "profile"]);
        assert_eq!(
            feature_names!([log, metrics] trace, profile),
            &["log", "metrics", "trace", "profile"],
        );

        let list = |name: &str| Matcher::Repeat {
            content: Box::new(Matcher::NonTerminal {
                name: name.to_owned(),
                fragment: parser::Fragment::Ident,
            }),
            separator: Some(",".to_owned()),
        };
        let defaults = Matcher::Group(Box::new(Matcher::Sequence(vec![
            literal("["),
            list("defaults"),
            literal("]"),
        ])));
        assert_steps(
            optimized(include_str!("../../tests/fixtures/feature_names.rs")),
            [defaults, list("extra")],
        );
    }

    #[test]
    fn trailing_optional_preserves_step_order() {
        for src in [
            "macro_rules! m { (b) => {}; (x y $(b)?) => {}; }",
            "macro_rules! m { (x y $(b)?) => {}; (b) => {}; }",
        ] {
            let first = Matcher::Sequence(vec![literal("x"), literal("y")]);
            let raw = MacroRules::from(parser::parse(src).unwrap());
            assert_steps(
                raw.rules,
                [first.clone(), Matcher::Sequence(vec![literal("b")])],
            );
            assert_steps(optimized(src), [first, literal("b")]);
        }
    }

    #[test]
    fn unrelated_choices_stay_explicit() {
        for src in [
            "macro_rules! m { (a) => {}; ($(c)? b) => {}; }",
            "macro_rules! m { (a) => {}; ($(a)? b) => {}; (c) => {}; }",
            "macro_rules! m { () => {}; (a) => {}; ($(a)? b) => {}; }",
            "macro_rules! m { ($x:expr) => {}; ($($x:expr_2021)? , b) => {}; }",
        ] {
            let matcher = MacroRules::from(parser::parse(src).unwrap());
            let Matcher::Choice(arms) = matcher.rules else {
                unreachable!()
            };
            let mut probe = arms.clone();
            assert_eq!(take_steps(&mut probe), None);
            assert_eq!(probe, arms);
        }
    }
}
