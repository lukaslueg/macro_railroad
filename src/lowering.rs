//! Intermediate representation of a `MacroRules` and its transformations.
//!
//! The representation in this module is more coarse than what the parser provides,
//! yet has still more information than a diagram-node.
use crate::parser;
use std::collections::{HashMap, HashSet};

/// A more coarse representation of `parser::MacroRules`.
#[derive(Clone, Debug, PartialEq)]
pub struct MacroRules {
    /// This macro's name.
    pub name: String,
    /// The set of rules in this macro. Starts out as a `Choice` (one for every pattern)
    pub rules: Matcher,
}

impl MacroRules {
    /// Run the language-preserving optimizations and leave the tree normalized.
    ///
    /// Call [`Self::remove_internal`] or [`Self::ungroup`] separately if desired.
    pub fn optimize_tree(&mut self) {
        loop {
            self.foldcommontails();
            // Merging groups can hide shared ends or a matching set of
            // alternatives. Exhaust both opportunities before merging.
            if self.factor_optional() {
                continue;
            }
            // factor_optional leaves the tree normalized even when it returns false.
            if self.merge_normalized_groups() {
                continue;
            }
            // Redistribution may copy groups, but strictly reduces the
            // leaf count. Retry the other passes on the newly exposed arms.
            if !self.redistribute() {
                break;
            }
        }
    }

    /// Recursively fold common prefixes and suffixes and leave the tree normalized.
    pub fn foldcommontails(&mut self) {
        self.normalize();
        self.accept_mut(&mut FoldCommonTails);
    }

    /// Factor optional prefixes and suffixes around choices and normalize the tree.
    ///
    /// For example, `X | Y | A (X | Y)` becomes `[A] (X | Y)`. Returns whether
    /// any optional part was factored, ignoring changes from normalization alone.
    pub fn factor_optional(&mut self) -> bool {
        let mut pass = FactorOptional::default();
        self.accept_mut(&mut pass);
        pass.changed
    }

    /// Normalize the tree and merge sibling groups with matching delimiters
    /// into a single group around a choice. Returns whether any groups were merged.
    ///
    /// The delimiters stay inside each alternative so that a subsequent
    /// [`Self::foldcommontails`] can share them along with any common content.
    pub fn merge_groups(&mut self) -> bool {
        self.normalize();
        self.merge_normalized_groups()
    }

    fn merge_normalized_groups(&mut self) -> bool {
        let mut pass = MergeGroups::default();
        self.accept_mut(&mut pass);
        pass.changed
    }

    /// Share a prefix or suffix hidden by a choice or optional at the end
    /// of an arm. For example, `[A] B | A B C` becomes `B | A B [C]`.
    ///
    /// Normalize the tree and return whether any redistribution took place.
    pub fn redistribute(&mut self) -> bool {
        let mut pass = Redistribute::default();
        self.accept_mut(&mut pass);
        pass.changed
    }

    /// Replace all rules starting with dunder-literals (e.g. "__impl") with a single comment.
    pub fn remove_internal(&mut self) {
        self.accept_mut(&mut InternalMacroRemover);
    }

    /// Collect the unique set of non-terminal symbols.
    pub fn collect_nonterminals(&mut self) -> HashMap<parser::Fragment, HashSet<String>> {
        let mut ntc = NonTerminalCollector::default();
        self.accept(&mut ntc);
        ntc.bag
    }

    /// Unpack all `Matcher::Group` in the tree
    pub fn ungroup(&mut self) {
        self.accept_mut(&mut Ungrouper);
    }

    /// Simplify the tree and give each choice a canonical order.
    ///
    /// Nested choices are flattened and their alternatives are sorted and
    /// deduplicated. Items in a sequence retain their original order.
    pub fn normalize(&mut self) {
        self.accept_mut(&mut Normalizer);
    }

    /// Walk all rules using the specified visitor.
    fn accept_mut(&mut self, visitor: &mut impl TransformVisitor) {
        self.rules.accept_mut(visitor);
    }

    /// Walk all rules using the specified visitor.
    fn accept(&self, visitor: &mut impl InspectVisitor) {
        self.rules.accept(visitor);
    }

    /// Tests if any `Matcher` matches the given predicate.
    #[must_use]
    pub fn any<F: FnMut(&Matcher) -> bool>(&self, predicate: F) -> bool {
        self.rules.any(predicate)
    }

    /// Tests if the given `Matcher` is found in the graph.
    #[must_use]
    pub fn contains(&self, needle: &Matcher) -> bool {
        self.rules.contains(needle)
    }
}

impl From<parser::MacroRules> for MacroRules {
    fn from(m: parser::MacroRules) -> MacroRules {
        MacroRules {
            name: m.name.to_string(),
            rules: Matcher::Choice(m.rules.into_iter().map(Into::into).collect()),
        }
    }
}

/// A more coarse superset of `parser::Matcher`.
///
/// Some variants of `parser::Matcher` share the same representation here.
/// Variants like `Empty` or `Comment` are not produced by `parser::Matcher`
/// but due to transformations applied in this module.
// TODO Consider reordering choices for display after optimization, e.g.
// placing the macro-internal hint last.
#[derive(Clone, PartialEq, Eq, Hash, Debug, PartialOrd, Ord)]
pub enum Matcher {
    Choice(Vec<Matcher>),
    Comment(String),
    Empty,
    InternalMacroHint,
    Group(Box<Matcher>),
    Literal(String),
    Optional(Box<Matcher>),
    Sequence(Vec<Matcher>),
    Repeat {
        content: Box<Matcher>,
        separator: Option<String>,
    },
    NonTerminal {
        name: String,
        fragment: parser::Fragment,
    },
}

impl Matcher {
    pub fn accept_mut(&mut self, visitor: &mut impl TransformVisitor) {
        visitor.visit(self);
    }

    pub fn accept(&self, visitor: &mut impl InspectVisitor) {
        visitor.visit(self);
    }

    /// Tests whether any node in this tree matches the predicate.
    ///
    /// The predicate is called only until the first match.
    pub fn any<F: FnMut(&Self) -> bool>(&self, predicate: F) -> bool {
        let mut s = SearchVisitor::new(predicate);
        s.visit(self);
        s.found
    }

    #[must_use]
    pub fn contains(&self, needle: &Matcher) -> bool {
        self.any(|m| m == needle)
    }

    fn delimiter_to_str(delimiter: proc_macro2::Delimiter) -> Option<(&'static str, &'static str)> {
        match delimiter {
            proc_macro2::Delimiter::None => None,
            proc_macro2::Delimiter::Brace => Some(("{", "}")),
            proc_macro2::Delimiter::Parenthesis => Some(("(", ")")),
            proc_macro2::Delimiter::Bracket => Some(("[", "]")),
        }
    }
}

impl From<parser::Rule> for Matcher {
    fn from(r: parser::Rule) -> Matcher {
        Matcher::Sequence(r.matcher.into_iter().map(Into::into).collect())
    }
}

impl From<parser::Matcher> for Matcher {
    fn from(m: parser::Matcher) -> Matcher {
        match m {
            parser::Matcher::Punct(p) => Matcher::Literal(p),
            parser::Matcher::Ident(i) => Matcher::Literal(i.to_string()),
            parser::Matcher::Lifetime(l) => Matcher::Literal(l.to_string()),
            parser::Matcher::Literal(l) => Matcher::Literal(l.to_string()),
            parser::Matcher::Group { delimiter, content } => {
                // Folding treats each box as a unit. MergeGroups can share
                // a box between alternatives with the same delimiters.
                let mut v = content.into_iter().map(Into::into).collect::<Vec<_>>();
                if let Some((b, e)) = Matcher::delimiter_to_str(delimiter) {
                    v.insert(0, Matcher::Literal(b.to_owned()));
                    v.push(Matcher::Literal(e.to_owned()));
                }
                Matcher::Group(Box::new(Matcher::Sequence(v)))
            }
            parser::Matcher::Repeat {
                content,
                separator,
                repetition,
            } => {
                let separator = separator.map(|s| match s {
                    parser::Separator::Punct(p) => p,
                    parser::Separator::Literal(l) => l.to_string(),
                    parser::Separator::Ident(i) => i.to_string(),
                });
                let content = Box::new(Matcher::Sequence(
                    content.into_iter().map(Into::into).collect(),
                ));
                match repetition {
                    parser::Repetition::AtMostOnce => {
                        // The ? repetition does not take a separator, should
                        // be a parse-error!
                        debug_assert!(separator.is_none());
                        Matcher::Optional(content)
                    }
                    parser::Repetition::AtLeastOnce => Matcher::Repeat { content, separator },
                    parser::Repetition::Repeated => {
                        Matcher::Optional(Box::new(Matcher::Repeat { content, separator }))
                    }
                }
            }
            parser::Matcher::Fragment { name, fragment } => Matcher::NonTerminal {
                name: name.to_string(),
                fragment,
            },
        }
    }
}

/// A  Visitor to walk `Matcher`.
pub trait InspectVisitor {
    fn visit(&mut self, m: &Matcher);

    fn visit_children(&mut self, m: &Matcher) {
        match m {
            Matcher::Empty
            | Matcher::InternalMacroHint
            | Matcher::Comment(_)
            | Matcher::Literal(_)
            | Matcher::NonTerminal { .. } => {}
            Matcher::Sequence(content) | Matcher::Choice(content) => {
                content.iter().for_each(|e| self.visit(e));
            }
            Matcher::Repeat { content, .. }
            | Matcher::Group(content)
            | Matcher::Optional(content) => self.visit(content),
        }
    }
}

/// Tests if any `Matcher` matches a given predicate.
pub struct SearchVisitor<F> {
    predicate: F,
    found: bool,
}

impl<F> SearchVisitor<F> {
    fn new(predicate: F) -> Self {
        SearchVisitor {
            predicate,
            found: false,
        }
    }
}

impl<F: FnMut(&Matcher) -> bool> InspectVisitor for SearchVisitor<F> {
    fn visit(&mut self, m: &Matcher) {
        if self.found {
            return;
        }
        if (self.predicate)(m) {
            self.found = true;
        } else {
            self.visit_children(m);
        }
    }
}

/// A Visitor to walk `Matcher` and mutate it.
pub trait TransformVisitor {
    fn visit(&mut self, m: &mut Matcher);

    fn visit_children(&mut self, m: &mut Matcher) {
        match m {
            Matcher::Empty
            | Matcher::InternalMacroHint
            | Matcher::Comment(_)
            | Matcher::Literal(_)
            | Matcher::NonTerminal { .. } => {}
            Matcher::Sequence(content) | Matcher::Choice(content) => {
                content.iter_mut().for_each(|e| self.visit(e));
            }
            Matcher::Repeat { content, .. }
            | Matcher::Group(content)
            | Matcher::Optional(content) => self.visit(content),
        }
    }
}

/// Unpacks all Groups in a Matcher
pub struct Ungrouper;

impl TransformVisitor for Ungrouper {
    fn visit(&mut self, m: &mut Matcher) {
        self.visit_children(m);
        *m = match ::std::mem::replace(m, Matcher::Empty) {
            // A Group is replaced by the element it contains
            Matcher::Group(b) => *b,
            // If we unpacked a Group in a Sequence, we probably end up with
            // nested Sequences. Clean this up now, so folding only sees
            // flat Sequences.
            Matcher::Sequence(v) => {
                if v.iter().any(|e| matches!(e, Matcher::Sequence(_))) {
                    let mut new_v = Vec::with_capacity(v.len());
                    for e in v {
                        match e {
                            Matcher::Sequence(ee) => new_v.extend(ee),
                            other => new_v.push(other),
                        }
                    }
                    Matcher::Sequence(new_v)
                } else {
                    Matcher::Sequence(v)
                }
            }
            other => other,
        }
    }
}

/// Simplifies a Matcher-tree
pub struct Normalizer;

impl Normalizer {
    fn normalize_optional(m: &mut Matcher) -> Option<Matcher> {
        match m {
            Matcher::Optional(_) | Matcher::Empty => Some(std::mem::replace(m, Matcher::Empty)),
            Matcher::Choice(arms) => {
                let [left, right] = arms.as_mut_slice() else {
                    return None;
                };
                Self::independent_optionals(left, right)
                    .or_else(|| Self::independent_optionals(right, left))
            }
            _ => None,
        }
    }

    // Both [A [B] | B] and [[A] B | A] accept exactly the combinations
    // of [A] [B]. Keep the rest of the sequence optional as a whole.
    fn independent_optionals(arm: &mut Matcher, other: &Matcher) -> Option<Matcher> {
        use Matcher::*;
        let Sequence(items) = arm else { return None };
        let edge = match items.as_slice() {
            [Optional(inner), ..] if **inner == *other => 0,
            [.., Optional(inner)] if **inner == *other => items.len() - 1,
            _ => return None,
        };
        let shared = items.remove(edge);
        let mut rest = Optional(Box::new(Sequence(std::mem::take(items))));
        Normalizer.visit(&mut rest);
        Some(Sequence(if edge == 0 {
            vec![shared, rest]
        } else {
            vec![rest, shared]
        }))
    }

    fn normalize_sequence(m: &mut Vec<Matcher>) -> Option<Matcher> {
        if m.is_empty() {
            // An empty sequence is the empty element
            Some(Matcher::Empty)
        } else if m.len() == 1 {
            // A Sequence of exactly one element is that element
            m.pop()
        } else if m.iter().any(|e| matches!(e, Matcher::Sequence(_))) {
            // A Sequence within a Sequence can be unpacked
            let mut new_v = Vec::with_capacity(m.len());
            for e in std::mem::take(m) {
                match e {
                    Matcher::Sequence(ee) => new_v.extend(ee),
                    other => new_v.push(other),
                }
            }
            Some(Matcher::Sequence(new_v))
        } else {
            None
        }
    }

    fn normalize_choice(m: &mut Vec<Matcher>) -> Option<Matcher> {
        if m.is_empty() {
            // An empty Choice is just the empty element
            return Some(Matcher::Empty);
        }

        if m.len() == 1 {
            // A Choice of exactly one element is that element
            return m.pop();
        }

        if let Some(idx) = m.iter().position(|e| matches!(e, Matcher::Empty)) {
            // A Choice with an Empty in it is an Optional(Choice)
            m.remove(idx);
            let mut new_m = Matcher::Optional(Box::new(Matcher::Choice(std::mem::take(m))));
            Normalizer.visit(&mut new_m);
            return Some(new_m);
        }

        // A Choice with an Optional in it is an Optional(Choice) with that
        // item being not optional
        let mut unwrapped_optional = false;
        for e in m.iter_mut() {
            if let Matcher::Optional(inner) = e {
                *e = std::mem::replace(&mut **inner, Matcher::Empty);
                unwrapped_optional = true;
            }
        }
        if unwrapped_optional {
            let mut new_m = Matcher::Optional(Box::new(Matcher::Choice(std::mem::take(m))));
            Normalizer.visit(&mut new_m);
            return Some(new_m);
        }

        // Canonical order lets later folds compare choices structurally.
        m.sort_unstable();
        m.dedup();
        if m.len() == 1 {
            return m.pop();
        }

        // Duplicates of a Repeat's content and other elements can be deduplicated in a Choice
        if let Some(idx) = m.iter().find_map(|e| {
            if let Matcher::Repeat { content, .. } = e {
                m.iter().position(|e2| *e2 == **content)
            } else {
                None
            }
        }) {
            m.remove(idx);
            return Some(Matcher::Choice(std::mem::take(m)));
        }

        // Check for redundant Repeat content first, since it can itself be
        // a Choice. The next rewrite sorts and deduplicates the combined arms.
        if m.iter().any(|e| matches!(e, Matcher::Choice(_))) {
            let mut flat = Vec::with_capacity(m.len());
            for arm in std::mem::take(m) {
                match arm {
                    Matcher::Choice(arms) => flat.extend(arms),
                    other => flat.push(other),
                }
            }
            return Some(Matcher::Choice(flat));
        }

        None
    }

    /// Return a replacement for one rewrite. Leave the node alone on `None`.
    fn rewrite_once(m: &mut Matcher) -> Option<Matcher> {
        match m {
            Matcher::Optional(b) => Self::normalize_optional(b),
            Matcher::Choice(b) => Self::normalize_choice(b),
            Matcher::Sequence(b) => Self::normalize_sequence(b),
            Matcher::Repeat { content, separator } => (matches!(**content, Matcher::Empty)
                && separator.is_none())
            .then_some(Matcher::Empty),
            _ => None,
        }
    }

    fn normalize(m: &mut Matcher) {
        while let Some(next) = Self::rewrite_once(m) {
            *m = next;
        }
    }
}

impl TransformVisitor for Normalizer {
    fn visit(&mut self, m: &mut Matcher) {
        self.visit_children(m);
        Self::normalize(m);
    }
}

/// Walks a `Matcher`-tree and collects all `NonTerminals` as their Name/Fragment-combinations
#[derive(Clone, Debug, Default)]
pub struct NonTerminalCollector {
    pub bag: HashMap<parser::Fragment, HashSet<String>>,
}

impl InspectVisitor for NonTerminalCollector {
    fn visit(&mut self, m: &Matcher) {
        match m {
            Matcher::NonTerminal { name, fragment } => {
                self.bag
                    .entry(fragment.clone())
                    .or_default()
                    .insert(name.clone());
            }
            other => self.visit_children(other),
        }
    }
}

/// Replaces macro-variants which start with certain literals with a `macro-internal`-comment.
pub struct InternalMacroRemover;

impl InternalMacroRemover {
    fn first_literal(m: &Matcher) -> Option<&str> {
        match m {
            Matcher::Choice(_)
            | Matcher::InternalMacroHint
            | Matcher::Comment(_)
            | Matcher::Empty
            | Matcher::NonTerminal { .. }
            | Matcher::Optional(_) => None,
            Matcher::Group(content) | Matcher::Repeat { content, .. } => {
                Self::first_literal(content)
            }
            Matcher::Literal(s) => Some(s),
            Matcher::Sequence(content) => content.first().and_then(Self::first_literal),
        }
    }

    fn is_internal(literal: &str) -> bool {
        // Maybe more ?! Maybe none at all? This is effectivly a #[doc(hidden)] by convention,
        // which may be bad...
        ["__", "@"][..]
            .iter()
            .any(|dunder| literal.starts_with(dunder))
    }
}

impl TransformVisitor for InternalMacroRemover {
    fn visit(&mut self, m: &mut Matcher) {
        if let Matcher::Choice(rules) = m
            && rules
                .iter()
                .filter_map(Self::first_literal)
                .any(Self::is_internal)
        {
            rules.retain(|e| Self::first_literal(e).is_none_or(|l| !Self::is_internal(l)));
            rules.push(Matcher::InternalMacroHint);
        }
        self.visit_children(m);
    }
}

mod redistribute;
mod sharing;

use redistribute::Redistribute;

#[derive(PartialEq, Eq, PartialOrd, Ord)]
enum End<'a> {
    Prefix(&'a Matcher),
    Suffix(&'a Matcher),
}

/// A group of alternatives in a choice and the lengths of their shared ends.
struct Fold {
    /// At least two alternatives, in ascending index order.
    indices: Vec<usize>,
    prefix: usize,
    suffix: usize,
}

impl Fold {
    fn items(rule: &Matcher) -> &[Matcher] {
        match rule {
            Matcher::Sequence(items) => items,
            item => std::slice::from_ref(item),
        }
    }

    /// Only groups sharing a first or last item are candidates. Deeper
    /// common paths inform the choice without introducing additional folds.
    fn best(rules: &[Matcher]) -> Option<Self> {
        // Normalization handles duplicates among single items.
        if !rules
            .iter()
            .any(|rule| matches!(rule, Matcher::Sequence(_)))
        {
            return None;
        }

        let mut ends = Vec::with_capacity(2 * rules.len());
        for (i, rule) in rules.iter().enumerate() {
            let items = Self::items(rule);
            if let (Some(first), Some(last)) = (items.first(), items.last()) {
                ends.push((End::Prefix(first), i));
                ends.push((End::Suffix(last), i));
            }
        }

        // Sorting by index last keeps each group in the order needed by apply.
        ends.sort_unstable();
        let (group, prefix, suffix) = sharing::select(rules, &ends)?;
        Some(Self {
            indices: group.iter().map(|&(_, i)| i).collect(),
            prefix,
            suffix,
        })
    }

    fn measure(rules: &[Matcher], group: &[(End<'_>, usize)]) -> (usize, usize) {
        let mut sequences = group.iter().map(|&(_, i)| Self::items(&rules[i]));
        let first = sequences.next().unwrap();
        let prefix = sequences
            .clone()
            .map(|s| first.iter().zip(s).take_while(|(a, b)| a == b).count())
            .min()
            .unwrap();

        // Compare only what remains, even if the prefix consumed a whole rule.
        let suffix = sequences
            .map(|s| {
                first[prefix..]
                    .iter()
                    .rev()
                    .zip(s[prefix..].iter().rev())
                    .take_while(|(a, b)| a == b)
                    .count()
            })
            .min()
            .unwrap();
        (prefix, suffix)
    }

    /// Remove the selected alternatives and return their merged arm.
    /// The caller decides when to fold or normalize the new choice.
    fn apply(self, rules: &mut Vec<Matcher>) -> Matcher {
        let Self {
            indices,
            prefix,
            suffix,
        } = self;
        let mut core = Vec::with_capacity(indices.len());
        // Indices were collected in order. Removing from the back keeps the
        // remaining indices valid even as swap_remove moves other rules.
        let mut selected = indices.into_iter().rev().map(|i| rules.swap_remove(i));

        // Keep one copy of the shared ends and move the middles into the choice.
        let mut merged = match selected.next().unwrap() {
            Matcher::Sequence(items) => items,
            item => vec![item],
        };
        let middle = merged.drain(prefix..merged.len() - suffix);
        core.push(Matcher::Sequence(middle.collect()));
        for rule in selected {
            let middle = match rule {
                Matcher::Sequence(mut items) => {
                    items.truncate(items.len() - suffix);
                    items.drain(..prefix);
                    items
                }
                // A shared end consumes a single item completely.
                _ => Vec::new(),
            };
            core.push(Matcher::Sequence(middle));
        }
        // Restore the input order after removing the arms in reverse.
        core.reverse();
        merged.insert(prefix, Matcher::Choice(core));
        Matcher::Sequence(merged)
    }
}

/// Fold common prefixes and suffixes in a `Matcher::Choice`.
struct FoldCommonTails;

impl TransformVisitor for FoldCommonTails {
    fn visit(&mut self, m: &mut Matcher) {
        self.visit_children(m);
        loop {
            // Fold first. Normalizing a new choice can unwrap a shared Optional.
            if let Matcher::Choice(arms) = m
                && let Some(fold) = Fold::best(arms)
            {
                let mut merged = fold.apply(arms);
                self.visit(&mut merged);
                arms.push(merged);
            } else if let Some(next) = Normalizer::rewrite_once(m) {
                // A rewrite can expose a fold inside a new child, e.g. [a] | ab
                // becomes [a | ab]. Finish that child before retrying the parent.
                *m = next;
                self.visit_children(m);
            } else {
                return;
            }
        }
    }
}

/// Recover a shared choice after normalization flattened one occurrence of it.
/// For example, `X | Y | A (X | Y)` becomes `[A] (X | Y)`, and likewise for
/// a shared choice at the start of a sequence.
#[derive(Default)]
struct FactorOptional {
    changed: bool,
}

impl FactorOptional {
    /// Consume one complete set of sibling alternatives. A partial match
    /// would introduce new paths through the diagram.
    fn factor_once(arms: &mut Vec<Matcher>) -> bool {
        for (i, arm) in arms.iter().enumerate() {
            let Matcher::Sequence(items) = arm else {
                continue;
            };
            // Normalized sequences have at least two items.
            let last = items.len() - 1;
            for (edge, rest) in [(0, 1..items.len()), (last, 0..last)] {
                let Matcher::Choice(shared) = &items[edge] else {
                    continue;
                };
                if shared.len() >= arms.len() {
                    continue;
                }
                // Both choices are sorted and deduplicated, so the matched
                // indices are strictly increasing.
                let Some(indices) = shared
                    .iter()
                    .map(|item| arms.binary_search(item).ok())
                    .collect::<Option<Vec<_>>>()
                else {
                    continue;
                };

                let Matcher::Sequence(items) = &mut arms[i] else {
                    unreachable!()
                };
                let start = rest.start;
                let mut optional =
                    Matcher::Optional(Box::new(Matcher::Sequence(items.drain(rest).collect())));
                Normalizer.visit(&mut optional);
                items.insert(start, optional);
                for index in indices.into_iter().rev() {
                    arms.swap_remove(index);
                }
                return true;
            }
        }
        false
    }
}

impl TransformVisitor for FactorOptional {
    fn visit(&mut self, m: &mut Matcher) {
        self.visit_children(m);
        Normalizer::normalize(m);
        while let Matcher::Choice(arms) = m
            && Self::factor_once(arms)
        {
            self.changed = true;
            Normalizer::normalize(m);
        }
    }
}

/// Move a choice inside a shared group boundary. Each merge removes at
/// least one Group, and neither folding nor optional factoring creates any.
#[derive(Default)]
struct MergeGroups {
    changed: bool,
}

impl MergeGroups {
    fn delimiters(arm: &Matcher) -> Option<(&str, &str)> {
        use Matcher::*;
        if let Group(inner) = arm
            && let Sequence(items) = &**inner
            && let [Literal(open), .., Literal(close)] = items.as_slice()
        {
            Some((open, close))
        } else {
            None
        }
    }
}

impl TransformVisitor for MergeGroups {
    fn visit(&mut self, m: &mut Matcher) {
        use proc_macro2::Delimiter::{Brace, Bracket, Parenthesis};

        self.visit_children(m);
        let Matcher::Choice(arms) = m else { return };
        let original_len = arms.len();

        for pair in [Parenthesis, Bracket, Brace]
            .into_iter()
            .filter_map(Matcher::delimiter_to_str)
        {
            let matches = |arm: &Matcher| Self::delimiters(arm) == Some(pair);
            if arms.iter().filter(|arm| matches(arm)).nth(1).is_none() {
                continue;
            }

            let alternatives = arms
                .extract_if(.., |arm| matches(arm))
                .map(|arm| {
                    let Matcher::Group(inner) = arm else {
                        unreachable!()
                    };
                    *inner
                })
                .collect();
            arms.push(Matcher::Group(Box::new(Matcher::Choice(alternatives))));
        }
        if arms.len() != original_len {
            self.changed = true;
            Normalizer::normalize(m);
        }
    }
}

#[cfg(test)]
mod tests {

    use super::*;

    fn sequence(s: &str) -> Matcher {
        Matcher::Sequence(s.chars().map(|c| Matcher::Literal(c.to_string())).collect())
    }

    fn choice(arms: &[&str]) -> Matcher {
        let mut m = Matcher::Choice(arms.iter().map(|s| sequence(s)).collect());
        Normalizer.visit(&mut m);
        m
    }

    fn group(s: &str) -> Matcher {
        Matcher::Group(Box::new(sequence(s)))
    }

    #[test]
    fn redistribute_matches_across_an_optional_boundary() {
        use Matcher::*;
        // [a] b | abc -> b | ab [c]. Matching only a would break even.
        let src = "macro_rules! example { ($(a)? b) => {}; (a b c) => {}; }";
        let mut mr = MacroRules::from(parser::parse(src).unwrap());
        assert!(mr.redistribute());
        assert_eq!(
            mr.rules,
            Choice(vec![
                Literal("b".into()),
                Sequence(vec![
                    Literal("a".into()),
                    Literal("b".into()),
                    Optional(Box::new(Literal("c".into()))),
                ]),
            ])
        );
        assert!(!mr.redistribute());
    }

    #[test]
    fn redistribute_leaves_the_opposite_end_for_folding() {
        use Matcher::*;
        // [ab] x | ab yx -> x | ab (x | yx). Only the prefix was selected.
        let src = "macro_rules! example { ($(a b)? x) => {}; (a b y x) => {}; }";
        let mut mr = MacroRules::from(parser::parse(src).unwrap());
        assert!(mr.redistribute());
        assert_eq!(
            mr.rules,
            Choice(vec![
                Literal("x".into()),
                Sequence(vec![
                    Literal("a".into()),
                    Literal("b".into()),
                    choice(&["x", "yx"])
                ]),
            ])
        );
        assert!(!mr.redistribute());

        mr.foldcommontails();
        assert_eq!(
            mr.rules,
            Sequence(vec![
                Optional(Box::new(Sequence(vec![
                    Literal("a".into()),
                    Literal("b".into()),
                    Optional(Box::new(Literal("y".into()))),
                ]))),
                Literal("x".into()),
            ])
        );
    }

    #[test]
    fn redistribute_suffix_keeps_unmatched_alternatives_together() {
        use Matcher::*;
        // x (yab | z | w) | vab -> x (w | z) | (xy | v) ab
        let mut mr = MacroRules {
            name: "Test".into(),
            rules: Choice(vec![
                Sequence(vec![Literal("x".into()), choice(&["yab", "z", "w"])]),
                sequence("vab"),
            ]),
        };
        assert!(mr.redistribute());
        assert_eq!(
            mr.rules,
            Choice(vec![
                Sequence(vec![
                    choice(&["xy", "v"]),
                    Literal("a".into()),
                    Literal("b".into())
                ]),
                Sequence(vec![Literal("x".into()), choice(&["w", "z"])]),
            ])
        );
    }

    #[test]
    fn redistribute_requires_strict_leaf_savings() {
        use Matcher::*;
        // The group is one item, but copying it costs three leaves.
        for shared in ["ab", "abc"] {
            let mut mr = MacroRules {
                name: "Test".into(),
                rules: Choice(vec![
                    Sequence(vec![choice(&[shared, "z"]), group("(x)")]),
                    sequence(shared),
                ]),
            };
            mr.normalize();
            let original = mr.clone();
            assert!(!mr.redistribute());
            assert_eq!(mr, original);
        }
    }

    #[test]
    fn optimize_tree_factors_optional_before_redistributing() {
        use Matcher::*;
        // Moving ab into ab [y] would break the complete set ab | c.
        let src = "macro_rules! example {
            (a b) => {}; (c) => {}; (p q r s a b) => {}; (p q r s c) => {};
            ($(a b)? y) => {};
        }";
        let mut mr = MacroRules::from(parser::parse(src).unwrap());
        mr.optimize_tree();
        assert_eq!(
            mr.rules,
            Choice(vec![
                Sequence(vec![
                    Optional(Box::new(sequence("ab"))),
                    Literal("y".into())
                ]),
                Sequence(vec![
                    Optional(Box::new(sequence("pqrs"))),
                    choice(&["ab", "c"])
                ]),
            ])
        );
    }

    #[test]
    fn optimize_tree_merges_groups_before_redistributing() {
        use Matcher::*;
        // Sharing (a) would duplicate xy and prevent merging the two groups.
        let src = "macro_rules! example {
            ($((a))? x y) => {}; ((a)) => {}; ((d)) => {};
        }";
        let mut mr = MacroRules::from(parser::parse(src).unwrap());
        mr.optimize_tree();
        assert_eq!(
            mr.rules,
            Choice(vec![
                Group(Box::new(Sequence(vec![
                    Literal("(".into()),
                    choice(&["a", "d"]),
                    Literal(")".into()),
                ]))),
                Sequence(vec![
                    Optional(Box::new(group("(a)"))),
                    Literal("x".into()),
                    Literal("y".into()),
                ]),
            ])
        );
    }

    #[test]
    fn optimize_tree_factors_optional_after_redistributing() {
        use Matcher::*;
        // Sharing qr exposes c, completing the set ab | c.
        let src = "macro_rules! example {
            (a b) => {}; (p q r s a b) => {}; (p q r s c) => {};
            ($(q r)? c) => {}; (q r y) => {};
        }";
        let mut mr = MacroRules::from(parser::parse(src).unwrap());
        mr.optimize_tree();
        assert_eq!(
            mr.rules,
            Choice(vec![
                Sequence(vec![
                    Literal("q".into()),
                    Literal("r".into()),
                    choice(&["c", "y"])
                ]),
                Sequence(vec![
                    Optional(Box::new(sequence("pqrs"))),
                    choice(&["ab", "c"])
                ]),
            ])
        );
    }

    #[test]
    fn optimize_tree_merges_groups_after_redistributing() {
        use Matcher::*;
        // Sharing (abc) exposes a standalone (d) that can merge with (e).
        let src = "macro_rules! example {
            ((e)) => {}; ($((a b c))? (d)) => {}; ((a b c) z) => {};
        }";
        let mut mr = MacroRules::from(parser::parse(src).unwrap());
        mr.optimize_tree();
        assert_eq!(
            mr.rules,
            Choice(vec![
                Group(Box::new(Sequence(vec![
                    Literal("(".into()),
                    choice(&["d", "e"]),
                    Literal(")".into()),
                ]))),
                Sequence(vec![
                    group("(abc)"),
                    Choice(vec![group("(d)"), Literal("z".into())])
                ]),
            ])
        );
    }

    #[test]
    fn merge_groups_keeps_delimiters_and_unrelated_arms() {
        use Matcher::*;
        let src = "macro_rules! example {
            ((a)) => {}; ([a]) => {}; (other) => {};
            ((b)) => {}; ({a}) => {}; ([]) => {};
        }";
        let mut mr = MacroRules::from(parser::parse(src).unwrap());
        assert!(mr.merge_groups());
        assert_eq!(
            mr.rules,
            Choice(vec![
                Group(Box::new(choice(&["(a)", "(b)"]))),
                Group(Box::new(choice(&["[]", "[a]"]))),
                group("{a}"),
                Literal("other".into()),
            ])
        );
        assert!(!mr.merge_groups());
    }

    #[test]
    fn optimize_tree_folds_before_merging_groups() {
        use Matcher::*;
        // Merging (abc) with (d) first would duplicate (abc).
        let src = "macro_rules! example {
            ((a b c)) => {}; ((d)) => {}; ((a b c) x) => {};
        }";
        let mut mr = MacroRules::from(parser::parse(src).unwrap());
        mr.optimize_tree();
        assert_eq!(
            mr.rules,
            Choice(vec![
                group("(d)"),
                Sequence(vec![
                    group("(abc)"),
                    Optional(Box::new(Literal("x".into())))
                ]),
            ])
        );
    }

    #[test]
    fn optimize_tree_factors_optional_before_merging_groups() {
        use Matcher::*;
        // Folding exposes (a) | y at the end of the shared prefix. Merging
        // (a) with (e) would hide the matching outer arm from FactorOptional.
        let src = "macro_rules! example {
            ((a)) => {}; ((e)) => {}; (y) => {};
            (p q r s (a)) => {}; (p q r s y) => {};
        }";
        let mut mr = MacroRules::from(parser::parse(src).unwrap());
        mr.optimize_tree();
        assert_eq!(
            mr.rules,
            Choice(vec![
                group("(e)"),
                Sequence(vec![
                    Optional(Box::new(sequence("pqrs"))),
                    Choice(vec![group("(a)"), Literal("y".into())]),
                ]),
            ])
        );
    }

    #[test]
    fn optimize_tree_refolds_inside_merged_groups() {
        use Matcher::*;
        let src = "macro_rules! example {
            ([(a)]) => {}; ([(b)]) => {}; (other) => {};
        }";
        let mut mr = MacroRules::from(parser::parse(src).unwrap());
        mr.optimize_tree();
        let inner = Group(Box::new(Sequence(vec![
            Literal("(".into()),
            choice(&["a", "b"]),
            Literal(")".into()),
        ])));
        assert_eq!(
            mr.rules,
            Choice(vec![
                Group(Box::new(Sequence(vec![
                    Literal("[".into()),
                    inner,
                    Literal("]".into())
                ]))),
                Literal("other".into()),
            ])
        );
    }

    #[test]
    fn factor_optional_prefix_after_folding() {
        // The largest group shares AB. Its choice of suffixes also occurs
        // among the outer arms, interleaved with an unrelated alternative.
        let mut mr = MacroRules {
            name: "Test".into(),
            rules: choice(&["W", "X", "Y", "Z", "ABW", "ABY", "ABZ"]),
        };
        mr.foldcommontails();
        assert!(!mr.any(|m| matches!(m, Matcher::Optional(_))));
        assert!(mr.factor_optional());
        assert_eq!(
            mr.rules,
            Matcher::Choice(vec![
                Matcher::Literal("X".into()),
                Matcher::Sequence(vec![
                    Matcher::Optional(Box::new(sequence("AB"))),
                    choice(&["W", "Y", "Z"]),
                ]),
            ])
        );
    }

    #[test]
    fn factor_optional_suffix_of_an_existing_choice() {
        let common = choice(&["A", "B"]);
        let mut mr = MacroRules {
            name: "Test".into(),
            rules: Matcher::Choice(vec![
                common.clone(),
                Matcher::Sequence(vec![common.clone(), sequence("XY")]),
            ]),
        };
        assert!(mr.factor_optional());
        assert_eq!(
            mr.rules,
            Matcher::Sequence(vec![common, Matcher::Optional(Box::new(sequence("XY")))])
        );
    }

    #[test]
    fn factor_optional_requires_all_alternatives() {
        // Making A optional would add Z.
        let mut mr = MacroRules {
            name: "Test".into(),
            rules: choice(&["X", "Y", "AX", "AY", "AZ"]),
        };
        mr.foldcommontails();
        assert!(!mr.factor_optional());
        assert_eq!(
            mr.rules,
            Matcher::Choice(vec![
                Matcher::Literal("X".into()),
                Matcher::Literal("Y".into()),
                Matcher::Sequence(vec![Matcher::Literal("A".into()), choice(&["X", "Y", "Z"])]),
            ])
        );
    }

    #[test]
    fn optimize_tree_refolds_the_parent_after_factoring() {
        // (X | Y | AB (X | Y)) D | [AB] C  ->  [AB] ((X | Y) D | C)
        let mut mr = MacroRules {
            name: "Test".into(),
            rules: Matcher::Choice(vec![
                Matcher::Sequence(vec![
                    choice(&["X", "Y", "ABX", "ABY"]),
                    Matcher::Literal("D".into()),
                ]),
                Matcher::Sequence(vec![
                    Matcher::Optional(Box::new(sequence("AB"))),
                    Matcher::Literal("C".into()),
                ]),
            ]),
        };
        // The individual passes leave the newly shared prefix for the caller.
        let mut separate = mr.clone();
        separate.foldcommontails();
        assert!(separate.factor_optional());
        assert!(matches!(separate.rules, Matcher::Choice(_)));

        mr.optimize_tree();
        assert_eq!(
            mr.rules,
            Matcher::Sequence(vec![
                Matcher::Optional(Box::new(sequence("AB"))),
                Matcher::Choice(vec![
                    Matcher::Literal("C".into()),
                    Matcher::Sequence(vec![choice(&["X", "Y"]), Matcher::Literal("D".into())]),
                ]),
            ])
        );
    }

    #[test]
    fn optimize_tree_factors_inside_a_newly_folded_choice() {
        // Factoring A exposes the common [A]. Folding it puts X, Y and Z
        // together, which in turn makes B optional.
        use Matcher::{Choice, Literal, Optional, Sequence};
        let xyz = choice(&["X", "Y", "Z"]);
        let a = Optional(Box::new(Literal("A".into())));
        let mut mr = MacroRules {
            name: "Test".into(),
            rules: Choice(vec![
                choice(&["X", "Y", "AX", "AY"]),
                Sequence(vec![
                    a.clone(),
                    Choice(vec![
                        Literal("Z".into()),
                        Sequence(vec![Literal("B".into()), xyz.clone()]),
                    ]),
                ]),
            ]),
        };
        mr.optimize_tree();
        assert_eq!(
            mr.rules,
            Sequence(vec![a, Optional(Box::new(Literal("B".into()))), xyz])
        );
    }

    #[test]
    fn fold_candidate_ranking() {
        let selected = |arms: [&str; 4]| Fold::best(&arms.map(sequence)).unwrap().indices;

        // A larger suffix group beats a smaller prefix group.
        assert_eq!(selected(["AX", "AY", "BX", "CX"]), [0, 2, 3]);
        // Among equally large prefix groups, prefer the longer shared ends.
        assert_eq!(selected(["ZA", "ABX", "ZB", "ABY"]), [1, 3]);
        // Prefer a prefix when the size and shared weight also tie.
        assert_eq!(selected(["AX", "AY", "BX", "CZ"]), [0, 1]);
        // An exact tie picks the greatest key, retaining ascending indices.
        assert_eq!(selected(["BY", "AX", "BW", "AV"]), [0, 2]);
    }

    #[test]
    fn fold_leaves_single_items_unwrapped() {
        let rules = Matcher::Choice(vec![
            Matcher::InternalMacroHint,
            Matcher::Literal("A".to_owned()),
            Matcher::Literal("B".to_owned()),
        ]);
        let mut mr = MacroRules {
            name: "Test".to_owned(),
            rules: rules.clone(),
        };
        mr.foldcommontails();
        assert_eq!(mr.rules, rules);
    }

    #[test]
    fn fold_single_item_as_suffix() {
        let mut mr = MacroRules {
            name: "Test".to_owned(),
            rules: Matcher::Choice(vec![sequence("AB"), Matcher::Literal("B".to_owned())]),
        };
        mr.foldcommontails();
        mr.normalize();
        assert_eq!(
            mr.rules,
            Matcher::Sequence(vec![
                Matcher::Optional(Box::new(Matcher::Literal("A".to_owned()))),
                Matcher::Literal("B".to_owned()),
            ])
        );
    }

    #[test]
    fn fold_exposes_a_shared_suffix_after_normalizing_the_core() {
        use Matcher::*;
        // Normalizing [a] | ab exposes a | ab. Folding that choice reveals
        // the same optional suffix as in the q arm.
        let src = "macro_rules! example {
            (p $(a)?) => {}; (p a b) => {}; (q $(a $(b)?)?) => {};
        }";
        let mut mr = MacroRules::from(parser::parse(src).unwrap());
        let expected = Sequence(vec![
            choice(&["p", "q"]),
            Optional(Box::new(Sequence(vec![
                Literal("a".into()),
                Optional(Box::new(Literal("b".into()))),
            ]))),
        ]);
        mr.foldcommontails();
        assert_eq!(mr.rules, expected);
        mr.foldcommontails();
        assert_eq!(mr.rules, expected);
    }

    #[test]
    fn fold_shares_an_optional_before_normalizing_the_core() {
        use Matcher::*;
        // Unwrapping [a] in [a] | [a] b | c would hide the common prefix.
        let src = "macro_rules! example {
            (p $(a)?) => {}; (p $(a)? b) => {}; (p c) => {};
        }";
        let mut mr = MacroRules::from(parser::parse(src).unwrap());
        mr.foldcommontails();
        assert_eq!(
            mr.rules,
            Sequence(vec![
                Literal("p".into()),
                Choice(vec![
                    Literal("c".into()),
                    Sequence(vec![
                        Optional(Box::new(Literal("a".into()))),
                        Optional(Box::new(Literal("b".into()))),
                    ]),
                ]),
            ])
        );
    }

    #[test]
    fn fold_prefers_the_heavier_shared_suffix() {
        let mut mr = MacroRules {
            name: "Test".to_owned(),
            rules: Matcher::Choice(vec![sequence("ABX"), sequence("CBX"), sequence("AD")]),
        };
        mr.foldcommontails();
        assert_eq!(
            mr.rules,
            Matcher::Choice(vec![
                Matcher::Sequence(vec![
                    choice(&["A", "C"]),
                    Matcher::Literal("B".to_owned()),
                    Matcher::Literal("X".to_owned()),
                ]),
                sequence("AD"),
            ])
        );
    }

    #[test]
    fn fold_accounts_for_sharing_below_the_first_item() {
        use Matcher::*;
        let a = Literal("A".into());
        let h = Group(Box::new(sequence("DEFG")));
        let mut rules = [
            Sequence(vec![a.clone(), h.clone()]),
            sequence("AY"),
            sequence("AZ"),
            Sequence(vec![Literal("Q".into()), h]),
        ];
        // AH | AY | AZ | QH. Sharing H costs one extra copy of A.
        assert_eq!(Fold::best(&rules).unwrap().indices, [0, 3]);

        // AGH | AGY | AZ | QH. Sharing H would now duplicate both A and G.
        let g = Group(Box::new(sequence("LMNOP")));
        for rule in &mut rules[..2] {
            let Sequence(items) = rule else {
                unreachable!()
            };
            items.insert(1, g.clone());
        }
        assert_eq!(Fold::best(&rules).unwrap().indices, [0, 1, 2]);
    }

    #[test]
    fn fold_counts_fragments_instead_of_intersecting_arms() {
        // X and Y split A into two fragments, so only one copy of A is
        // at risk. Folding A would cost a copy of both X and Y.
        let rules = ["AX", "AMX", "AY", "BX", "CY", "AZ"].map(sequence);
        assert_eq!(Fold::best(&rules[..5]).unwrap().indices, [0, 1, 3]);

        // AZ leaves a third fragment. The costs now balance, so size wins.
        assert_eq!(Fold::best(&rules).unwrap().indices, [0, 1, 2, 5]);
    }

    #[test]
    fn fold_prefix_can_consume_an_entire_rule() {
        let mut mr = MacroRules {
            name: "Test".to_owned(),
            rules: Matcher::Choice(vec![sequence("AXA"), sequence("AYA"), sequence("A")]),
        };
        mr.foldcommontails();
        mr.normalize();
        // The trailing A belongs inside the optional part of A [(X | Y) A].
        assert_eq!(
            mr.rules,
            Matcher::Sequence(vec![
                Matcher::Literal("A".to_owned()),
                Matcher::Optional(Box::new(Matcher::Sequence(vec![
                    Matcher::Choice(vec![
                        Matcher::Literal("X".to_owned()),
                        Matcher::Literal("Y".to_owned()),
                    ]),
                    Matcher::Literal("A".to_owned()),
                ]))),
            ])
        );
    }

    #[test]
    fn fold_simple() {
        let mut mr = MacroRules {
            name: "Test".to_owned(),
            rules: Matcher::Choice(vec![
                Matcher::Sequence(vec![
                    Matcher::Literal("A".to_owned()),
                    Matcher::Literal("X".to_owned()),
                    Matcher::Literal("C".to_owned()),
                ]),
                Matcher::Sequence(vec![
                    Matcher::Literal("A".to_owned()),
                    Matcher::Literal("Y".to_owned()),
                    Matcher::Literal("C".to_owned()),
                ]),
            ]),
        };
        mr.foldcommontails();
        mr.normalize();
        assert_eq!(
            mr.rules,
            Matcher::Sequence(vec![
                Matcher::Literal("A".to_owned()),
                Matcher::Choice(vec![
                    Matcher::Literal("X".to_owned()),
                    Matcher::Literal("Y".to_owned()),
                ]),
                Matcher::Literal("C".to_owned()),
            ])
        );
    }

    #[test]
    fn fold_flattens_choices_with_a_shared_optional_suffix() {
        let src = r#"macro_rules! example {
            (A) => {}; (A X) => {};
            (B) => {}; (B X) => {};
            (C $(X)?) => {}; (D $(X)?) => {};
        }"#;
        let mut mr = MacroRules::from(parser::parse(src).unwrap());
        mr.foldcommontails();
        mr.normalize();
        assert_eq!(
            mr.rules,
            Matcher::Sequence(vec![
                Matcher::Choice(vec![
                    Matcher::Literal("A".to_owned()),
                    Matcher::Literal("B".to_owned()),
                    Matcher::Literal("C".to_owned()),
                    Matcher::Literal("D".to_owned()),
                ]),
                Matcher::Optional(Box::new(Matcher::Literal("X".to_owned()))),
            ])
        );
    }

    #[test]
    fn normalize_nested_choices_with_duplicates_and_an_empty_arm() {
        let mut rules = Matcher::Choice(vec![
            Matcher::Choice(vec![sequence("BC"), sequence("AB")]),
            Matcher::Choice(vec![sequence("AB"), sequence("CD"), Matcher::Empty]),
        ]);
        Normalizer.visit(&mut rules);
        assert_eq!(
            rules,
            Matcher::Optional(Box::new(Matcher::Choice(vec![
                sequence("AB"),
                sequence("BC"),
                sequence("CD"),
            ])))
        );
    }

    #[test]
    fn normalize_choices_before_deduplicating_parents() {
        let group = |a, b| Matcher::Group(Box::new(Matcher::Choice(vec![a, b])));
        let mut mr = MacroRules {
            name: "Test".to_owned(),
            rules: Matcher::Choice(vec![
                group(sequence("BA"), sequence("AB")),
                group(sequence("AB"), sequence("BA")),
            ]),
        };
        mr.normalize();
        assert_eq!(mr.rules, group(sequence("AB"), sequence("BA")));
    }

    #[test]
    fn normalize_simple() {
        let mut mr = MacroRules {
            name: "Test".to_owned(),
            rules: Matcher::Choice(vec![Matcher::Sequence(vec![
                Matcher::Choice(vec![
                    Matcher::Sequence(vec![
                        Matcher::Literal("A".to_owned()),
                        Matcher::Literal("B".to_owned()),
                    ]),
                    Matcher::Empty,
                ]),
                Matcher::Literal("C".to_owned()),
            ])]),
        };
        mr.normalize();
        assert_eq!(
            mr,
            MacroRules {
                name: "Test".to_owned(),
                rules: Matcher::Sequence(vec![
                    Matcher::Optional(Box::new(Matcher::Sequence(vec![
                        Matcher::Literal("A".to_owned()),
                        Matcher::Literal("B".to_owned()),
                    ]))),
                    Matcher::Literal("C".to_owned()),
                ]),
            }
        );
    }

    #[test]
    fn normalize_optional() {
        let mut mr = MacroRules {
            name: "Test".to_owned(),
            rules: Matcher::Optional(Box::new(Matcher::Empty)),
        };
        mr.normalize();
        assert_eq!(
            mr,
            MacroRules {
                name: "Test".to_owned(),
                rules: Matcher::Empty,
            }
        );
    }

    #[test]
    fn normalize_independent_optionals() {
        use Matcher::*;
        let expected = Sequence(vec![
            Optional(Box::new(sequence("AB"))),
            Optional(Box::new(sequence("XY"))),
        ]);
        for src in [
            "macro_rules! example { (A B $(X Y)?) => {}; (X Y) => {}; () => {}; }",
            "macro_rules! example { (A B) => {}; ($(A B)? X Y) => {}; () => {}; }",
        ] {
            let mut mr = MacroRules::from(parser::parse(src).unwrap());
            mr.normalize();
            assert_eq!(mr.rules, expected);
        }
    }

    #[test]
    fn normalize_independent_optionals_with_an_already_optional_remainder() {
        use Matcher::*;
        let src = "macro_rules! example { ($(A)? $(B)?) => {}; ($(A)?) => {}; }";
        let mut mr = MacroRules::from(parser::parse(src).unwrap());
        mr.normalize();
        assert_eq!(
            mr.rules,
            Sequence(vec![
                Optional(Box::new(Literal("A".into()))),
                Optional(Box::new(Literal("B".into()))),
            ])
        );
    }

    #[test]
    fn normalize_preserves_dependent_alternatives() {
        use Matcher::*;
        let a = || Literal("A".into());
        let b = || Literal("B".into());
        let c = || Literal("C".into());
        let optional = |m| Optional(Box::new(m));
        let arm = || Sequence(vec![a(), optional(b())]);
        for original in [
            Choice(vec![b(), arm()]),
            optional(Choice(vec![c(), arm()])),
            optional(Choice(vec![b(), c(), arm()])),
            optional(Choice(vec![b(), Sequence(vec![a(), optional(b()), c()])])),
        ] {
            let mut normalized = original.clone();
            Normalizer.visit(&mut normalized);
            assert_eq!(normalized, original);
        }
    }

    #[test]
    fn normalize_nested_options() {
        // Issue 22
        let mut mr = MacroRules {
            name: "Test".to_owned(),
            rules: Matcher::Sequence(vec![
                Matcher::Optional(Box::new(Matcher::Optional(Box::new(Matcher::Literal(
                    "A".to_owned(),
                ))))),
                Matcher::Literal("B".to_owned()),
            ]),
        };
        mr.normalize();
        assert_eq!(
            mr,
            MacroRules {
                name: "Test".to_owned(),
                rules: Matcher::Sequence(vec![
                    Matcher::Optional(Box::new(Matcher::Literal("A".to_owned()))),
                    Matcher::Literal("B".to_owned()),
                ]),
            }
        );

        let mut mr = MacroRules {
            name: "Test".to_owned(),
            rules: Matcher::Sequence(vec![
                Matcher::Optional(Box::new(Matcher::Optional(Box::new(Matcher::Literal(
                    "A".to_owned(),
                ))))),
                Matcher::Optional(Box::new(Matcher::Optional(Box::new(Matcher::Optional(
                    Box::new(Matcher::Literal("B".to_owned())),
                ))))),
            ]),
        };
        mr.normalize();
        assert_eq!(
            mr,
            MacroRules {
                name: "Test".to_owned(),
                rules: Matcher::Sequence(vec![
                    Matcher::Optional(Box::new(Matcher::Literal("A".to_owned()))),
                    Matcher::Optional(Box::new(Matcher::Literal("B".to_owned()))),
                ]),
            }
        );
    }

    #[test]
    fn fold_unnormalized_source() {
        // This didnt get folded because normalization didnt use to happen before folding.
        let mut mr = MacroRules {
            name: "Test".to_owned(),
            rules: Matcher::Choice(vec![
                Matcher::Sequence(vec![]),
                Matcher::Sequence(vec![Matcher::Literal(",".to_owned())]),
                Matcher::Sequence(vec![Matcher::Optional(Box::new(Matcher::Sequence(vec![
                    Matcher::Literal(",".to_owned()),
                ])))]),
            ]),
        };
        mr.foldcommontails();
        assert_eq!(
            mr,
            MacroRules {
                name: "Test".to_owned(),
                rules: Matcher::Optional(Box::new(Matcher::Literal(",".to_owned()))),
            }
        );
    }

    #[test]
    fn fold_normalizable_source() {
        let mut mr = MacroRules {
            name: "Test".to_owned(),
            rules: Matcher::Choice(vec![
                Matcher::Literal("x".to_owned()),
                Matcher::Sequence(vec![
                    Matcher::Literal("x".to_owned()),
                    Matcher::Literal("y".to_owned()),
                ]),
            ]),
        };
        mr.foldcommontails();
        mr.normalize();
        assert_eq!(
            mr,
            MacroRules {
                name: "Test".to_owned(),
                rules: Matcher::Sequence(vec![
                    Matcher::Literal("x".to_owned()),
                    Matcher::Optional(Box::new(Matcher::Literal("y".to_owned()))),
                ]),
            }
        );
    }

    #[test]
    fn normalize_repeat_with_choice_content() {
        let content = Matcher::Choice(vec![sequence("AB"), sequence("CD")]);
        let repeat = Matcher::Repeat {
            content: Box::new(content.clone()),
            separator: None,
        };
        let mut rules = Matcher::Choice(vec![content, repeat.clone()]);
        Normalizer.visit(&mut rules);
        assert_eq!(rules, repeat);
    }

    #[test]
    fn normalize_repeat() {
        let mut mr = MacroRules {
            name: "Test".to_owned(),
            rules: Matcher::Choice(vec![
                Matcher::Repeat {
                    content: Box::new(Matcher::Literal("A".to_owned())),
                    separator: None,
                },
                Matcher::Literal("A".to_owned()),
            ]),
        };
        mr.normalize();
        assert_eq!(
            mr,
            MacroRules {
                name: "Test".to_owned(),
                rules: Matcher::Repeat {
                    content: Box::new(Matcher::Literal("A".to_owned())),
                    separator: None,
                },
            }
        );
    }

    #[test]
    fn normalize_empty_repeat() {
        let mut mr = MacroRules {
            name: "Test".to_owned(),
            rules: Matcher::Repeat {
                content: Box::new(Matcher::Empty),
                separator: None,
            },
        };
        mr.normalize();
        assert_eq!(
            mr,
            MacroRules {
                name: "Test".to_owned(),
                rules: Matcher::Empty,
            }
        );
    }

    #[test]
    fn ungroup_simple() {
        let mut mr = MacroRules {
            name: "Test".to_owned(),
            rules: Matcher::Choice(vec![
                Matcher::Literal("A".to_owned()),
                Matcher::Sequence(vec![
                    Matcher::Literal("A".to_owned()),
                    Matcher::Group(Box::new(Matcher::Sequence(vec![
                        Matcher::Literal("B".to_owned()),
                        Matcher::Sequence(vec![Matcher::Literal("C".to_owned())]),
                    ]))),
                    Matcher::Literal("D".to_owned()),
                ]),
            ]),
        };
        mr.ungroup();
        assert_eq!(
            mr,
            MacroRules {
                name: "Test".to_owned(),
                rules: Matcher::Choice(vec![
                    Matcher::Literal("A".to_owned()),
                    Matcher::Sequence(vec![
                        Matcher::Literal("A".to_owned()),
                        Matcher::Literal("B".to_owned()),
                        Matcher::Literal("C".to_owned()),
                        Matcher::Literal("D".to_owned()),
                    ]),
                ]),
            }
        );
    }

    #[test]
    fn remove_internals() {
        let rules = vec![
            Matcher::Literal("Not internal!".to_owned()),
            Matcher::Literal("__impl internal".to_owned()),
            Matcher::Sequence(vec![Matcher::Literal("@internal".to_owned())]),
            Matcher::Sequence(vec![
                Matcher::Comment("also not internal".to_owned()),
                Matcher::Literal("__or is it".to_owned()),
            ]),
            Matcher::Repeat {
                content: Box::new(Matcher::Literal("__self".to_owned())),
                separator: None,
            },
        ];
        let mut mr = MacroRules {
            name: "Test".to_owned(),
            rules: Matcher::Choice(rules),
        };

        mr.remove_internal();

        assert_eq!(
            mr,
            MacroRules {
                name: "Test".to_owned(),
                rules: Matcher::Choice(vec![
                    Matcher::Literal("Not internal!".to_owned()),
                    Matcher::Sequence(vec![
                        Matcher::Comment("also not internal".to_owned()),
                        Matcher::Literal("__or is it".to_owned()),
                    ]),
                    Matcher::InternalMacroHint,
                ]),
            }
        );
    }

    #[test]
    fn collect_nonterminals() {
        let rules = vec![
            Matcher::Sequence(vec![Matcher::NonTerminal {
                name: "Foo".to_owned(),
                fragment: parser::Fragment::Ty,
            }]),
            Matcher::Optional(Box::new(Matcher::Choice(vec![Matcher::NonTerminal {
                name: "Bar".to_owned(),
                fragment: parser::Fragment::Ty,
            }]))),
            Matcher::Repeat {
                content: Box::new(Matcher::NonTerminal {
                    name: "Foobar".to_owned(),
                    fragment: parser::Fragment::Ident,
                }),
                separator: None,
            },
        ];
        let mut mr = MacroRules {
            name: "Test".to_owned(),
            rules: Matcher::Choice(rules),
        };

        let nonterminals = mr.collect_nonterminals();
        println!("{nonterminals:#?}");

        assert_eq!(
            nonterminals[&parser::Fragment::Ty],
            ["Foo".to_owned(), "Bar".to_owned()]
                .iter()
                .cloned()
                .collect()
        );
        assert_eq!(
            nonterminals[&parser::Fragment::Ident],
            ["Foobar".to_owned()].iter().cloned().collect()
        );
    }
}
