//! Transform a `lowering::MacroRules`-tree into a `railroad::Diagram`

use crate::lowering;
use crate::parser;
use std::collections;

mod subsequence;

/// Shared CSS for macro fragment colors and legends across all Railroad themes.
///
/// Use it alongside [`railroad::DEFAULT_CSS`]. Select a theme on the diagram
/// with [`railroad::Diagram::set_theme`] or [`railroad::Diagram::add_stylesheet`].
pub const DEFAULT_CSS: &str = include_str!("stylesheet.css");

// TODO The transform causes problems with transform-box...

/// A simple box with no connectors (unlike `LabeledBox`).
///
/// Used for legend below the main diagram.
#[derive(Debug)]
struct Container<T> {
    inner: T,
    padding: i64,
    attributes: railroad::Attributes,
}

impl<T: railroad::Node> Container<T> {
    fn new(inner: T, padding: i64) -> Self {
        Container {
            inner,
            padding,
            attributes: railroad::Attributes::default(),
        }
    }
}

impl<T> railroad::HasAttributes for Container<T> {
    fn attr(
        &mut self,
        name: railroad::AttributeName,
    ) -> collections::hash_map::Entry<'_, railroad::AttributeName, railroad::AttributeValue> {
        self.attributes.entry(name)
    }
}

impl<T: railroad::Node> railroad::Node for Container<T> {
    fn entry_height(&self) -> i64 {
        self.inner.entry_height() + self.padding
    }
    fn height(&self) -> i64 {
        self.inner.height() + self.padding * 2
    }
    fn width(&self) -> i64 {
        self.inner.width() + self.padding * 2
    }
    fn compute_geometry(&self) -> railroad::NodeGeometry {
        let inner_geo = self.inner.compute_geometry();
        railroad::NodeGeometry {
            entry_height: inner_geo.entry_height + self.padding,
            height: inner_geo.height + self.padding * 2,
            width: inner_geo.width + self.padding * 2,
            children: vec![inner_geo],
        }
    }
    fn draw(&self, x: i64, y: i64, hdir: railroad::svg::HDir) -> railroad::svg::Element {
        railroad::svg::Element::new(railroad::element_name!("g"))
            .add(
                railroad::svg::Element::new(railroad::element_name!("rect"))
                    .set(railroad::attr_name!("x"), x.into())
                    .set(railroad::attr_name!("y"), y.into())
                    .set(railroad::attr_name!("height"), self.height().into())
                    .set(railroad::attr_name!("width"), self.width().into()),
            )
            .add(self.inner.draw(x + self.padding, y + self.padding, hdir))
            .extend_attributes(&self.attributes)
            .debug("Container", x, y, self)
    }
    fn draw_with_geometry(
        &self,
        x: i64,
        y: i64,
        hdir: railroad::svg::HDir,
        geo: &railroad::NodeGeometry,
    ) -> railroad::svg::Element {
        railroad::svg::Element::new(railroad::element_name!("g"))
            .add(
                railroad::svg::Element::new(railroad::element_name!("rect"))
                    .set(railroad::attr_name!("x"), x.into())
                    .set(railroad::attr_name!("y"), y.into())
                    .set(railroad::attr_name!("height"), geo.height.into())
                    .set(railroad::attr_name!("width"), geo.width.into()),
            )
            .add(self.inner.draw_with_geometry(
                x + self.padding,
                y + self.padding,
                hdir,
                &geo.children[0],
            ))
            .extend_attributes(&self.attributes)
            .debug("Container", x, y, self)
    }
}

/// Keep fragment styling on a separate group because `NonTerminal` owns its class.
#[derive(Debug)]
struct FragmentNonTerminal {
    inner: railroad::NonTerminal,
    class: railroad::AttributeValue,
}

impl railroad::Node for FragmentNonTerminal {
    fn entry_height(&self) -> i64 {
        self.inner.entry_height()
    }

    fn height(&self) -> i64 {
        self.inner.height()
    }

    fn width(&self) -> i64 {
        self.inner.width()
    }

    fn compute_geometry(&self) -> railroad::NodeGeometry {
        self.inner.compute_geometry()
    }

    fn draw(&self, x: i64, y: i64, hdir: railroad::svg::HDir) -> railroad::svg::Element {
        railroad::svg::Element::new(railroad::element_name!("g"))
            .set(railroad::attr_name!("class"), self.class.clone())
            .add(self.inner.draw(x, y, hdir))
    }

    fn draw_with_geometry(
        &self,
        x: i64,
        y: i64,
        hdir: railroad::svg::HDir,
        geo: &railroad::NodeGeometry,
    ) -> railroad::svg::Element {
        railroad::svg::Element::new(railroad::element_name!("g"))
            .set(railroad::attr_name!("class"), self.class.clone())
            .add(self.inner.draw_with_geometry(x, y, hdir, geo))
    }

    fn render_with_geometry(
        &self,
        out: &mut railroad::svg::Renderer<'_>,
        x: i64,
        y: i64,
        hdir: railroad::svg::HDir,
        geo: &railroad::NodeGeometry,
    ) -> std::fmt::Result {
        let mut group = out.start_element("g")?;
        group.attr(railroad::attr_name!("class"), self.class.clone());
        group.finish()?;
        self.inner.render_with_geometry(out, x, y, hdir, geo)?;
        out.end_element("g")
    }
}

/// Given a `MacroRules`, generate the legend containing all non-terminal symbols
///
/// Returns `None` if there are no non-terminal symbols at all.
fn create_legend(tree: &mut lowering::MacroRules) -> Option<impl railroad::Node + use<>> {
    // Collect nonterminals and apply *some* sorting to have repeatable ordering
    let mut bag = tree.collect_nonterminals().into_iter().collect::<Vec<_>>();
    if bag.is_empty() {
        return None;
    }
    bag.sort_unstable_by(|(frag1, _), (frag2, _)| frag1.cmp(frag2));

    let mut lines = railroad::VerticalGrid::new(vec![]);
    lines.push(Box::new(railroad::Comment::new(
        "Non-terminal patterns used by this macro:".to_owned(),
    )) as Box<dyn railroad::Node>);

    for (fragment, names) in bag {
        let mut items = railroad::HorizontalGrid::new(vec![]);
        let explanation = match (&fragment, names.len() > 1) {
            (parser::Fragment::Block, false) => "is a block.",
            (parser::Fragment::Block, true) => "are blocks.",
            (parser::Fragment::Expr, false) => "is an expression.",
            (parser::Fragment::Expr, true) => "are expressions.",
            (parser::Fragment::Expr2021, false) => "is an expr_2021 expression.",
            (parser::Fragment::Expr2021, true) => "are expr_2021 expressions.",
            (parser::Fragment::Ident, false) => "is an identifier.",
            (parser::Fragment::Ident, true) => "are identifiers.",
            (parser::Fragment::Item, false) => "is an item.",
            (parser::Fragment::Item, true) => "are items.",
            (parser::Fragment::Lifetime, false) => "is a lifetime.",
            (parser::Fragment::Lifetime, true) => "are lifetimes.",
            (parser::Fragment::Meta, false) => "is a meta-item.",
            (parser::Fragment::Meta, true) => "are meta-items.",
            (parser::Fragment::Pat, false) => "is a pattern (including or-patterns).",
            (parser::Fragment::Pat, true) => "are patterns (including or-patterns).",
            (parser::Fragment::PatParam, false) => "is a pattern (without a top-level `|`).",
            (parser::Fragment::PatParam, true) => "are patterns (without a top-level `|`).",
            (parser::Fragment::Path, false) => "is a path.",
            (parser::Fragment::Path, true) => "are paths.",
            (parser::Fragment::Stmt, false) => "is a statement.",
            (parser::Fragment::Stmt, true) => "are statements.",
            (parser::Fragment::Tt, false) => "is a token tree.",
            (parser::Fragment::Tt, true) => "are token trees.",
            (parser::Fragment::Ty, false) => "is a type.",
            (parser::Fragment::Ty, true) => "are types.",
            (parser::Fragment::Vis, false) => "is a visibility annotation.",
            (parser::Fragment::Vis, true) => "are visibility annotations.",
            (parser::Fragment::Literal, false) => "is a literal constant.",
            (parser::Fragment::Literal, true) => "are literal constants.",
        };
        let mut names = names.into_iter().collect::<Vec<_>>();
        names.sort_unstable();
        for name in names {
            let m = lowering::Matcher::NonTerminal {
                name,
                fragment: fragment.clone(),
            };
            items.push(into_primitive(m));
        }
        items.push(
            Box::new(railroad::Comment::new(explanation.to_owned())) as Box<dyn railroad::Node>
        );
        lines.push(Box::new(items) as Box<dyn railroad::Node>);
    }
    use railroad::HasAttributes;
    let mut legend = Container::new(lines, 6);
    legend
        .attr(railroad::attr_name!("class"))
        .or_insert(railroad::attr_value!("legend"));
    Some(legend)
}

/// Build a diagram from a macro, with an optional legend.
///
/// Select a Railroad theme and supply both stylesheets before displaying it.
#[must_use]
#[allow(clippy::module_name_repetitions)]
pub fn into_diagram(
    mut mr: lowering::MacroRules,
    legend: bool,
) -> railroad::Diagram<Box<dyn railroad::Node>> {
    let legend = if legend { create_legend(&mut mr) } else { None };

    let seq = railroad::Sequence::new(vec![
        Box::new(railroad::SimpleStart) as Box<dyn railroad::Node>,
        into_primitive(mr.rules),
        Box::new(railroad::SimpleEnd),
    ]);

    match legend {
        None => railroad::Diagram::new(Box::new(seq)),
        Some(l) => {
            let combined = railroad::VerticalGrid::new(vec![
                Box::new(seq) as Box<dyn railroad::Node>,
                Box::new(l),
            ]);
            railroad::Diagram::new(Box::new(combined))
        }
    }
}

/// Select a Railroad theme and embed the macro fragment and legend CSS.
///
/// Provide [`railroad::DEFAULT_CSS`] in the page or call
/// [`railroad::Diagram::embed_bundled_css`] for a self-contained SVG.
pub fn add_default_css<T: railroad::Node>(dia: &mut railroad::Diagram<T>, theme: &railroad::Theme) {
    dia.set_theme(*theme);
    dia.add_css(DEFAULT_CSS);
}

fn fragment_to_class(f: &parser::Fragment) -> railroad::AttributeValue {
    match f {
        parser::Fragment::Ty => railroad::attr_value!("fragment_ty"),
        parser::Fragment::Ident => railroad::attr_value!("fragment_ident"),
        parser::Fragment::Path => railroad::attr_value!("fragment_path"),
        parser::Fragment::Expr => railroad::attr_value!("fragment_expr"),
        parser::Fragment::Expr2021 => railroad::attr_value!("fragment_expr_2021"),
        parser::Fragment::Pat => railroad::attr_value!("fragment_pat"),
        parser::Fragment::PatParam => railroad::attr_value!("fragment_pat_param"),
        parser::Fragment::Stmt => railroad::attr_value!("fragment_stmt"),
        parser::Fragment::Block => railroad::attr_value!("fragment_block"),
        parser::Fragment::Item => railroad::attr_value!("fragment_item"),
        parser::Fragment::Meta => railroad::attr_value!("fragment_meta"),
        parser::Fragment::Tt => railroad::attr_value!("fragment_tt"),
        parser::Fragment::Vis => railroad::attr_value!("fragment_vis"),
        parser::Fragment::Literal => railroad::attr_value!("fragment_literal"),
        parser::Fragment::Lifetime => railroad::attr_value!("fragment_lifetime"),
    }
}

/// In `[[A] B [C [D]]]`, B is the core. Follow nested optionals at
/// either end, keeping each intervening run together as a single step.
fn into_optional(mut core: lowering::Matcher) -> Box<dyn railroad::Node> {
    use lowering::Matcher::{self, Optional, Sequence};

    fn step(mut m: Matcher) -> Box<dyn railroad::Node> {
        if let Sequence(items) = &mut m
            && items.len() == 1
        {
            m = items.pop().unwrap();
        }
        into_primitive(m)
    }

    enum Edge {
        Leading,
        Trailing,
    }

    fn steps(core: &mut Matcher, edge: Edge) -> Vec<Box<dyn railroad::Node>> {
        let take = |m: &mut Matcher| {
            let Sequence(items) = m else { return None };
            let index = match (&edge, items.as_slice()) {
                (Edge::Leading, [Optional(_), _, ..]) => 0,
                (Edge::Trailing, [.., _, Optional(_)]) => items.len() - 1,
                _ => return None,
            };
            let Optional(inner) = items.remove(index) else {
                unreachable!()
            };
            Some(*inner)
        };

        // Take just one sibling from the core. In [[A] [B] C], B can
        // still be skipped independently of A.
        let mut next = take(core);
        let mut result = Vec::new();
        while let Some(mut body) = next {
            next = take(&mut body);
            result.push(step(body));
        }
        if matches!(edge, Edge::Leading) {
            result.reverse();
        }
        result
    }

    // Two independent optionals leave no middle step for the bypass.
    if let Sequence(items) = &core
        && !matches!(items.as_slice(), [Optional(_), Optional(_)])
    {
        let leading = steps(&mut core, Edge::Leading);
        let trailing = steps(&mut core, Edge::Trailing);
        if !leading.is_empty() || !trailing.is_empty() {
            return Box::new(railroad::Bypass::new_around(leading, step(core), trailing));
        }
    }
    Box::new(railroad::Optional::new(into_primitive(core)))
}

/// Convert a Matcher into a diagram-element.
fn into_primitive(m: lowering::Matcher) -> Box<dyn railroad::Node> {
    match m {
        lowering::Matcher::Group(m) => {
            Box::new(railroad::LabeledBox::without_label(into_primitive(*m)))
        }
        lowering::Matcher::Empty => Box::new(railroad::Empty),
        lowering::Matcher::InternalMacroHint => Box::new(railroad::Comment::new(
            "Macro-internal rules omitted".to_owned(),
        )),
        lowering::Matcher::Comment(s) => Box::new(railroad::Comment::new(s)),
        lowering::Matcher::Optional(o) => into_optional(*o),
        lowering::Matcher::Choice(s) if s.is_empty() => Box::new(railroad::Empty),
        lowering::Matcher::Choice(mut s) => {
            if let Some(steps) = subsequence::take_steps(&mut s) {
                return Box::new(railroad::Subsequence::new(
                    steps.into_iter().map(into_primitive).collect(),
                ));
            }
            /// Maximum number of rows per column
            const MAX_ROWS_PER_COLUMN: usize = 5;
            /// Maximum number of columns. Above that, we give up and use as many rows as necessary
            const MAX_COLUMNS: usize = 3;
            let hard_max_columns =
                std::cmp::min(MAX_COLUMNS, s.len().div_ceil(MAX_ROWS_PER_COLUMN));
            let soft_max_rows = s.len().div_ceil(hard_max_columns);
            let mut choices_iter = s.into_iter().map(into_primitive);
            let groups = std::iter::from_fn(move || {
                let group: Vec<_> = choices_iter.by_ref().take(soft_max_rows).collect();
                (!group.is_empty()).then_some(group)
            });
            Box::new(railroad::MultiChoice::new(groups.collect()))
        }
        lowering::Matcher::Sequence(s) => Box::new(railroad::Sequence::new(
            s.into_iter().map(into_primitive).collect(),
        )),
        lowering::Matcher::Literal(s) => Box::new(railroad::Terminal::new(s)),
        lowering::Matcher::Repeat { content, separator } => {
            let separator: Box<dyn railroad::Node> = match separator {
                Some(s) => Box::new(railroad::Terminal::new(s)),
                None => Box::new(railroad::Empty),
            };
            let main = into_primitive(*content);
            Box::new(railroad::Repeat::new(main, separator))
        }
        lowering::Matcher::NonTerminal { name, fragment } => Box::new(FragmentNonTerminal {
            inner: railroad::NonTerminal::new(name),
            class: fragment_to_class(&fragment),
        }),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use railroad::{Bypass, Diagram, Node};

    fn pattern(src: &str) -> Box<dyn Node> {
        let src = format!("macro_rules! example {{ ({src}) => {{}} }}");
        let mut tree = lowering::MacroRules::from(parser::parse(&src).unwrap());
        tree.normalize();
        into_primitive(tree.rules)
    }

    fn assert_layout(src: &str, expected: impl Node) {
        assert_eq!(
            Diagram::new(pattern(src)).to_string(),
            Diagram::new(expected).to_string()
        );
    }

    #[test]
    fn subsequence_takes_precedence_over_a_bypass_in_an_arm() {
        let src = "macro_rules! example { ($(x)? y ;) => {}; ($($(x)? y)? b c d ;) => {}; }";
        let mut tree = lowering::MacroRules::from(parser::parse(src).unwrap());
        tree.optimize_tree();
        let shared = railroad::Subsequence::new(vec![pattern("$(x)? y"), pattern("b c d")]);
        let expected =
            railroad::Sequence::new(vec![Box::new(shared) as Box<dyn Node>, pattern(";")]);
        assert_eq!(
            Diagram::new(into_primitive(tree.rules)).to_string(),
            Diagram::new(expected).to_string()
        );
    }

    #[test]
    fn bypass_preserves_step_order_and_punctuation() {
        let expected = Bypass::new_around(
            vec![pattern("a"), pattern("b")],
            pattern("c"),
            vec![pattern(", d"), pattern(", e")],
        );
        assert_layout("$( $($(a)? b)? c $(, d $(, e)?)? )?", expected);
    }

    #[test]
    fn bypass_keeps_independent_optionals_in_the_core() {
        // A trailing comma requires the first item, even if the loop is skipped.
        assert_layout(
            "$(first $(, rest)* $(,)?)?",
            Bypass::new_prefix(pattern("first $(, rest)*"), vec![pattern(",")]),
        );

        // Either or both of a and b may precede c.
        assert_layout(
            "$($(a)? $(b)? c)?",
            Bypass::new_suffix(vec![pattern("a")], pattern("$(b)? c")),
        );
    }

    #[test]
    fn independent_optionals_without_a_core_stay_separate() {
        assert_layout(
            "$($(a)? $(b)?)?",
            railroad::Optional::new(pattern("$(a)? $(b)?")),
        );
    }
}
