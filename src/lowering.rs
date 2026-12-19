//! Intermediate representation of a `MacroRules` and its transformations.
//!
//! The representation in this module is more coarse than what the parser provides,
//! yet has still more information than a diagram-node.
use crate::parser;
use std::cmp::Ordering;
use std::collections::{BTreeMap, HashMap, HashSet};
use std::hash::{Hash, Hasher};

/// A more coarse representation of `parser::MacroRules`.
#[derive(Clone, Debug, PartialEq)]
pub struct MacroRules {
    /// This macro's name.
    pub name: String,
    /// The set of rules in this macro. Starts out as a `Choice` (one for every pattern)
    pub rules: Matcher,
}

impl MacroRules {
    /// Recursively fold common prefixes and suffixes in all rules.
    pub fn foldcommontails(&mut self) {
        self.normalize();
        self.accept_mut(&mut FoldCommonTails);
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

    /// Transmogrify the tree by removing superfluous elements.
    ///
    /// For example, `P X | Y | P Y | X` becomes `P? (X | Y)`. The same
    /// simplification applies to an optional suffix.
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
#[derive(Clone, Debug)]
pub enum Matcher {
    /// Alternatives compare and hash as a multiset. Order is retained for
    /// rendering and duplicate alternatives count until normalization.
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

// Build comparison keys bottom-up so sorting a choice never re-sorts its
// descendants. Borrow the leaf data and leave the stored alternatives alone.
#[derive(PartialEq, Eq, PartialOrd, Ord, Hash)]
enum MatcherKey<'a> {
    Choice(usize, Vec<Self>),
    Comment(&'a str),
    Empty,
    InternalMacroHint,
    Group(Box<Self>),
    Literal(&'a str),
    Optional(Box<Self>),
    Sequence(Vec<Self>),
    Repeat(Box<Self>, Option<&'a str>),
    NonTerminal(&'a str, &'a parser::Fragment),
}

impl Matcher {
    // Keep the variant order used by MatcherKey.
    fn rank(&self) -> u8 {
        match self {
            Self::Choice(_) => 0,
            Self::Comment(_) => 1,
            Self::Empty => 2,
            Self::InternalMacroHint => 3,
            Self::Group(_) => 4,
            Self::Literal(_) => 5,
            Self::Optional(_) => 6,
            Self::Sequence(_) => 7,
            Self::Repeat { .. } => 8,
            Self::NonTerminal { .. } => 9,
        }
    }

    fn key(&self) -> MatcherKey<'_> {
        match self {
            Self::Choice(items) => {
                let mut keys: Vec<_> = items.iter().map(Self::key).collect();
                keys.sort_unstable();
                MatcherKey::Choice(items.len(), keys)
            }
            Self::Comment(text) => MatcherKey::Comment(text),
            Self::Empty => MatcherKey::Empty,
            Self::InternalMacroHint => MatcherKey::InternalMacroHint,
            Self::Group(inner) => MatcherKey::Group(Box::new(inner.key())),
            Self::Literal(text) => MatcherKey::Literal(text),
            Self::Optional(inner) => MatcherKey::Optional(Box::new(inner.key())),
            Self::Sequence(items) => MatcherKey::Sequence(items.iter().map(Self::key).collect()),
            Self::Repeat { content, separator } => {
                MatcherKey::Repeat(Box::new(content.key()), separator.as_deref())
            }
            Self::NonTerminal { name, fragment } => MatcherKey::NonTerminal(name, fragment),
        }
    }
}

impl PartialEq for Matcher {
    fn eq(&self, other: &Self) -> bool {
        self.cmp(other).is_eq()
    }
}

impl Eq for Matcher {}

impl PartialOrd for Matcher {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for Matcher {
    fn cmp(&self, other: &Self) -> Ordering {
        use Matcher::*;
        match (self, other) {
            // Compare cardinality first and skip sorting for matching storage order.
            (Choice(a), Choice(b)) if a.len() != b.len() => a.len().cmp(&b.len()),
            (Choice(a), Choice(b)) if a == b => Ordering::Equal,
            (Choice(_), Choice(_)) => self.key().cmp(&other.key()),
            (Group(a), Group(b)) | (Optional(a), Optional(b)) => a.cmp(b),
            (Literal(a), Literal(b)) | (Comment(a), Comment(b)) => a.cmp(b),
            (Sequence(a), Sequence(b)) => a.cmp(b),
            (
                Repeat {
                    content: a,
                    separator: x,
                },
                Repeat {
                    content: b,
                    separator: y,
                },
            ) => a.cmp(b).then_with(|| x.cmp(y)),
            (
                NonTerminal {
                    name: a,
                    fragment: x,
                },
                NonTerminal {
                    name: b,
                    fragment: y,
                },
            ) => a.cmp(b).then_with(|| x.cmp(y)),
            _ => self.rank().cmp(&other.rank()),
        }
    }
}

impl Hash for Matcher {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.key().hash(state);
    }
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
                // We actually keep Groups as the parser sees them, representing them
                // visually as boxed (literally "boxed", like a rectangle of pixels) sequence.
                // This has two effects, both of which probably desireable:
                //  * Groups are represented as a visually bound sequence of (nested) elements.
                //  * The optimizer does not peek into a group but sees it as a whole.
                //    This means we never tear apart a group while merging common tails.
                //    While one might consider this correct-ish, it may prevent a *lot*
                //    of folding if the macro is very large.
                //  One can use the Ungrouper-Walker to unpack Groups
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
        // A nested Optional can be unnested
        if matches!(m, Matcher::Optional(_)) {
            Some(std::mem::replace(m, Matcher::Empty))
        } else if matches!(m, Matcher::Empty) {
            Some(Matcher::Empty)
        } else {
            None
        }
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

    /// Factor an optional block when the alternatives with and without it
    /// pair up exactly. Treat a singleton as a sequence of length one.
    fn optional_block(items: &mut Vec<Matcher>) -> Option<Matcher> {
        fn row(m: &Matcher) -> &[Matcher] {
            match m {
                Matcher::Sequence(v) => v,
                _ => std::slice::from_ref(m),
            }
        }

        if items.len() < 4 || !items.len().is_multiple_of(2) {
            return None;
        }
        let longest = items.iter().map(row).max_by_key(|r| r.len())?;
        let shortest = items.iter().map(|m| row(m).len()).min()?;
        if longest.len() == shortest {
            return None;
        }

        // A longest row must contain the block. Try its first and last
        // elements as markers, skipping ambiguous partitions.
        'side: for prefix in [true, false] {
            let (mut marked, mut plain): (Vec<_>, Vec<_>) = items.iter().map(row).partition(|r| {
                if prefix {
                    r.first() == longest.first()
                } else {
                    r.last() == longest.last()
                }
            });
            if marked.len() != plain.len() {
                continue;
            }

            // Removing the block must bring the shortest marked row down
            // to the length of the shortest plain one.
            let len = marked.iter().map(|r| r.len()).min()? - shortest;
            if len == 0 {
                continue;
            }
            let block = if prefix {
                &longest[..len]
            } else {
                &longest[longest.len() - len..]
            };
            for r in &mut marked {
                let rest = if prefix {
                    r.strip_prefix(block)
                } else {
                    r.strip_suffix(block)
                };
                let Some(rest) = rest else { continue 'side };
                *r = rest;
            }
            marked.sort_unstable();
            plain.sort_unstable();
            if marked != plain {
                continue;
            }

            // Keep the original order of the plain alternatives.
            let block = block.to_vec();
            items.retain(|m| {
                if prefix {
                    !row(m).starts_with(&block)
                } else {
                    !row(m).ends_with(&block)
                }
            });
            let optional = Matcher::Optional(Box::new(Matcher::Sequence(block)));
            let rest = Matcher::Choice(std::mem::take(items));
            let mut result = Matcher::Sequence(if prefix {
                vec![optional, rest]
            } else {
                vec![rest, optional]
            });
            Normalizer.visit(&mut result);
            return Some(result);
        }
        None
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

        // Duplicates in a Choice can be removed
        let mut refs = m.iter().enumerate().collect::<Vec<_>>();
        refs.sort_unstable_by_key(|(_idx, e)| *e);
        if let Some(idx) = refs.windows(2).rev().find_map(|pair| {
            let (idx, earlier) = pair[0];
            (earlier == pair[1].1).then_some(idx)
        }) {
            m.remove(idx);
            return Some(Matcher::Choice(std::mem::take(m)));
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

        Self::optional_block(m)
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

    // Simplify a new choice and its immediate children when all deeper
    // subtrees are already normalized.
    fn shallow_choice(mut alternatives: Vec<Matcher>) -> Matcher {
        for alternative in &mut alternatives {
            Self::normalize(alternative);
        }
        let mut choice = Matcher::Choice(alternatives);
        Self::normalize(&mut choice);
        choice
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

/// Fold common prefixes and suffixes in a `Matcher::Choice`.
///
/// If multiple rules have a common prefix and/or suffix, these tails are
/// to be passed inevitably during invocation. We can therefor pull those out
/// of the `Matcher::Choice` and form a `Matcher::Sequence` using the common
/// prefix, the common suffix and the remaining `Choice`.
struct FoldCommonTails;

impl FoldCommonTails {
    // There is quite some complexity involved here because it's not obvious
    // which optimization is the most valuable one. This might be it.
    // What we do here is
    // 1. Determine those rules which share a common prefix (at least one common item)
    // 2. Determine those rules which share a common suffix
    // 3. Considering only the largest groups with at least one common item
    //    (would fold the most rules) determine the longest common prefix/suffix
    // 4. Select the (prefix, suffix)-tuple with largest number of items.
    // 5. The remaining parts might have common tails again, so recurse.
    // 5. Glue the common prefix, the folded core and the common suffix.
    // 6. Remove those rules from the original `Choice`, which are now represented by the above.
    // 7. Select the next best candidate and repeat until there are no more common tails.
    /// Determine the longest common prefix/suffix and the rules which share these.
    #[allow(clippy::type_complexity)]
    fn mostcommongroups<'a>(
        tails: BTreeMap<&Matcher, Vec<&'a Vec<Matcher>>>,
    ) -> Option<(Vec<&'a Vec<Matcher>>, &'a [Matcher], &'a [Matcher])> {
        let max_size = tails.values().map(Vec::len).max().unwrap_or_default();
        if max_size <= 1 {
            return None;
        }

        tails
            .into_values()
            .filter_map(|v| if v.len() == max_size { Some(v) } else { None })
            .map(|group| {
                // Figure out the longest prefix common to all
                let mut lcprefix = &group[0][0..group[0]
                    .iter()
                    .zip(group[1])
                    .take_while(|(a, b)| a == b)
                    .count()];
                for s in group.iter().skip(2) {
                    if lcprefix.is_empty() {
                        break;
                    }
                    lcprefix = &lcprefix[0..lcprefix
                        .iter()
                        .zip(s.iter())
                        .take_while(|(a, b)| a == b)
                        .count()];
                }
                // Figure out the longest suffix common to all
                // Take care never to overlap the prefix, which we favor implicitly
                let mut lcsuffix = &group[0][group[0].len()
                    - group[0]
                        .iter()
                        .skip(lcprefix.len())
                        .rev()
                        .zip(group[1].iter().skip(lcprefix.len()).rev())
                        .take_while(|(a, b)| a == b)
                        .count()..];
                // Also ensure lcsuffix doesn't overlap with lcprefix
                let max_possible_suffix_len = group[0].len() - lcprefix.len();
                if lcsuffix.len() > max_possible_suffix_len {
                    lcsuffix = &lcsuffix[0..max_possible_suffix_len];
                }
                for s in group.iter().skip(2) {
                    if lcsuffix.is_empty() {
                        break;
                    }
                    // Ensure we don't count a suffix that overlaps the prefix
                    let max_suffix_len = s.len() - lcprefix.len();
                    let new_count = lcsuffix
                        .iter()
                        .rev()
                        .zip(s.iter().rev())
                        .take_while(|(a, b)| a == b)
                        .take(max_suffix_len)
                        .count();
                    let new_start = lcsuffix.len() - new_count;
                    lcsuffix = &lcsuffix[new_start..];
                }
                (group, lcprefix, lcsuffix)
            })
            .max_by_key(|(_group, lcp, lcs)| lcp.len() + lcs.len())
    }

    /// Perform one step in folding a `Matcher::Choice`.
    fn mostcommontails_core(inp: &[Matcher]) -> Option<(Vec<usize>, Matcher)> {
        // Ordered keys break ties deterministically in mostcommongroups.
        let mut prefixes = BTreeMap::new();
        let mut suffixes = BTreeMap::new();
        for i in inp {
            if let Matcher::Sequence(i) = i {
                if let Some(n) = i.first() {
                    prefixes.entry(n).or_insert_with(Vec::new).push(i);
                }
                if let Some(n) = i.last() {
                    suffixes.entry(n).or_insert_with(Vec::new).push(i);
                }
            }
        }

        // If there is a common prefix but no common suffix at all, chose the prefix; vice versa
        // applies. If both are there, chose the one with the longest common tails, favoring the prefix
        let group = match (
            Self::mostcommongroups(prefixes),
            Self::mostcommongroups(suffixes),
        ) {
            (None, None) => {
                // Neither the most common prefix or suffix yield any more groups. We are done
                return None;
            }
            (Some(p), None) => p,
            (None, Some(s)) => s,
            (Some(p), Some(s)) => {
                if p.0.len() >= s.0.len() {
                    p
                } else {
                    s
                }
            }
        };

        // The merged sequence is made from the common prefix, the uncommon core and the common suffix
        let mut new_seq = Vec::new();

        // The common prefix
        new_seq.extend_from_slice(group.1);

        // The core
        let core = group
            .0
            .iter()
            .map(|s| {
                // The suffix must not overlap with the prefix. Some rules may have
                // content entirely within the common prefix/suffix area.
                let prefix_len = group.1.len();
                let suffix_len = group.2.len().min(s.len() - prefix_len);
                let c = &s[prefix_len..s.len() - suffix_len];
                Matcher::Sequence(c.to_vec())
            })
            .collect::<Vec<_>>();
        // Removing the common ends can expose a simplification that a
        // greedy fold would obscure. Normalize the new wrappers first.
        let middle = match Normalizer::shallow_choice(core) {
            Matcher::Choice(mut choices) => {
                Self::mostcommontails(&mut choices);
                Normalizer::shallow_choice(choices)
            }
            mut replacement => {
                // The replacement can itself contain choices that need folding.
                Self.visit(&mut replacement);
                Normalizer.visit(&mut replacement);
                replacement
            }
        };
        new_seq.push(middle);

        // The common suffix
        new_seq.extend_from_slice(group.2);

        // Find the exact sequences we borrowed, including any equal copies.
        let mut indices = group
            .0
            .into_iter()
            .filter_map(|s| {
                inp.iter().position(|n| match n {
                    Matcher::Sequence(t) => std::ptr::eq(s, t),
                    _ => false,
                })
            })
            .collect::<Vec<usize>>();

        // guarantees that .swap_remove() can remove by index without re-arrangement
        indices.sort_by(|a, b| a.cmp(b).reverse());

        let mut folded = Matcher::Sequence(new_seq);
        // A collapsed choice can expose a sequence to flatten.
        Normalizer::normalize(&mut folded);
        Some((indices, folded))
    }

    fn mostcommontails(inp: &mut Vec<Matcher>) {
        // We expect slices in `core`, so we temporarily put everything into
        // Sequences. This gets cleaned up during normalization.
        for e in inp.iter_mut() {
            *e = match std::mem::replace(e, Matcher::Empty) {
                Matcher::Sequence(v) => Matcher::Sequence(v),
                other => Matcher::Sequence(vec![other]),
            }
        }
        // With every iteration, the best available candidate gets folded.
        // Repeat until there is nothing we can do at all.
        while let Some((indices, new_seq)) = Self::mostcommontails_core(inp) {
            indices
                .into_iter()
                .for_each(|idx| drop(inp.swap_remove(idx)));
            inp.push(new_seq);
        }
    }
}

impl TransformVisitor for FoldCommonTails {
    fn visit(&mut self, m: &mut Matcher) {
        if let Matcher::Choice(rules) = m {
            Self::mostcommontails(rules);
        }
        self.visit_children(m);
    }
}

#[cfg(test)]
mod tests {

    use super::*;

    fn literal(s: &str) -> Matcher {
        Matcher::Literal(s.to_owned())
    }

    fn sequence(words: &str) -> Matcher {
        Matcher::Sequence(words.split_whitespace().map(literal).collect())
    }

    #[test]
    fn normalize_optional_blocks_at_either_end() {
        use Matcher::{Choice, Optional, Sequence};
        for (prefix, x, yz) in [(true, "p q x", "p q y z"), (false, "x p q", "y z p q")] {
            let mut rules = Choice(vec![
                sequence(x),
                sequence("y z"),
                literal("x"),
                sequence(yz),
            ]);
            Normalizer.visit(&mut rules);

            let block = Optional(Box::new(sequence("p q")));
            let rest = Choice(vec![sequence("y z"), literal("x")]);
            let expected = if prefix {
                vec![block, rest]
            } else {
                vec![rest, block]
            };
            assert_eq!(rules, Sequence(expected));

            // Choice equality ignores order. Check storage order separately.
            let Sequence(parts) = &rules else {
                unreachable!()
            };
            let Choice(items) = &parts[usize::from(prefix)] else {
                unreachable!()
            };
            assert_eq!(items, &[sequence("y z"), literal("x")]);
        }
    }

    #[test]
    fn optional_block_requires_complete_pairs() {
        for alternatives in [
            vec![sequence("p x"), sequence("p y"), literal("x")],
            vec![sequence("p x"), sequence("p y"), literal("x"), literal("z")],
            vec![
                sequence("x p q"),
                sequence("y r q"),
                literal("x"),
                literal("y"),
            ],
        ] {
            let original = Matcher::Choice(alternatives);
            let mut rules = original.clone();
            Normalizer.visit(&mut rules);
            assert_eq!(rules, original);
        }
    }

    #[test]
    fn normalize_exposed_choice_before_recursive_folding() {
        // Removing t exposes the optional a. Folding the a-prefixed
        // alternatives first would hide their pairing with c x | c y | z.
        let src = r#"macro_rules! example {
            (t a c x) => {};
            (t a c y) => {};
            (t a z) => {};
            (t z) => {};
            (t c y) => {};
            (t c x) => {};
        }"#;
        let mut tree = MacroRules::from(parser::parse(src).unwrap());
        tree.foldcommontails();
        tree.normalize();
        assert_eq!(
            tree.rules,
            Matcher::Sequence(vec![
                literal("t"),
                Matcher::Optional(Box::new(literal("a"))),
                Matcher::Choice(vec![
                    literal("z"),
                    Matcher::Sequence(vec![
                        literal("c"),
                        Matcher::Choice(vec![literal("x"), literal("y")]),
                    ]),
                ]),
            ])
        );
    }

    #[test]
    fn choice_is_a_multiset() {
        use Matcher::{Choice, Sequence};
        let a = literal("a");
        let b = literal("b");
        let aab = Choice(vec![a.clone(), a.clone(), b.clone()]);
        let baa = Choice(vec![b.clone(), a.clone(), a.clone()]);
        let abb = Choice(vec![a.clone(), b.clone(), b.clone()]);

        assert_eq!(aab, baa);
        assert_eq!(aab.cmp(&baa), Ordering::Equal);
        assert_eq!(aab.partial_cmp(&baa), Some(Ordering::Equal));
        assert_ne!(aab, abb);
        assert_ne!(aab.cmp(&abb), Ordering::Equal);
        assert_ne!(aab, Choice(vec![a.clone(), b.clone()]));
        assert_ne!(Sequence(vec![a.clone(), b.clone()]), Sequence(vec![b, a]));
    }

    #[test]
    fn nested_choices_are_interchangeable_as_keys() {
        use Matcher::{Choice, Group, Optional, Repeat, Sequence};
        use std::collections::BTreeSet;

        let nested = |a, b| Repeat {
            content: Box::new(Group(Box::new(Sequence(vec![
                literal("prefix"),
                Optional(Box::new(Choice(vec![a, b]))),
            ])))),
            separator: Some(",".to_owned()),
        };
        let left = Choice(vec![nested(literal("x"), literal("y")), literal("a")]);
        let right = Choice(vec![literal("a"), nested(literal("y"), literal("x"))]);
        assert_eq!(left, right);
        assert!(HashSet::from([&left]).contains(&right));
        assert!(BTreeSet::from([&left]).contains(&right));
        assert!(left.contains(&Choice(vec![literal("y"), literal("x")])));

        let mut duplicates = Choice(vec![left.clone(), right]);
        Normalizer.visit(&mut duplicates);
        assert_eq!(duplicates, left);
    }

    #[test]
    fn fold_permuted_optional_tails() {
        // Normalizing x? | y and x | y? produces the same optional choice,
        // even when the alternatives appear in opposite orders.
        let src = r#"macro_rules! example {
            (a $(x)?) => {};
            (a y) => {};
            (b x) => {};
            (b $(y)?) => {};
        }"#;
        let original = MacroRules::from(parser::parse(src).unwrap());
        let mut permuted = original.clone();
        let Matcher::Choice(rules) = &mut permuted.rules else {
            unreachable!()
        };
        rules.swap(2, 3);

        for mut tree in [original, permuted] {
            tree.foldcommontails();
            tree.normalize();
            assert_eq!(
                tree.rules,
                Matcher::Sequence(vec![
                    Matcher::Choice(vec![literal("a"), literal("b")]),
                    Matcher::Optional(Box::new(Matcher::Choice(vec![literal("x"), literal("y")]))),
                ])
            );
        }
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
