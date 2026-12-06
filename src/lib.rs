// MIT License
//
// Copyright (c) Lukas Lueg (lukas.lueg@gmail.com)
//
// Permission is hereby granted, free of charge, to any person obtaining a copy
// of this software and associated documentation files (the "Software"), to deal
// in the Software without restriction, including without limitation the rights
// to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
// copies of the Software, and to permit persons to whom the Software is
// furnished to do so, subject to the following conditions:
//
// The above copyright notice and this permission notice shall be included in all
// copies or substantial portions of the Software.
//
// THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
// IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
// FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
// AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
// LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
// OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
// SOFTWARE.
//
//! A library to generate syntax diagrams for Rust macros.
//!
//! ```
//! let src = r#"macro_rules! vec {
//!                  ( $ elem : expr ; $ n : expr ) => { ... };
//!                  ( $ ( $ x : expr ) , * ) => { ... };
//!                  ( $ ( $ x : expr , ) * ) => { ... };
//!              }
//! "#;
//! let dia = macro_railroad::to_diagram(&src).expect("Failed to parse");
//! assert!(dia.starts_with("<svg"));
//! ```
//!
//! Diagrams are generated directly from code:
//!
//! 1. Parsing the `macro_rules!()`-block.
//! 0. Converting the parser-tree into an intermediate representation and applying
//!    transformations as desired.
//! 0. Converting the intermediate representation into a `railroad::Diagram`.
//!    Adding CSS to control the graphical representation.
//! 0. Outputting the final `SVG`.
//!
//! ```
//! let src = r#"macro_rules! vec {
//!                  ( $ elem : expr ; $ n : expr ) => { ... };
//!                  ( $ ( $ x : expr ) , * ) => { ... };
//!                  ( $ ( $ x : expr , ) * ) => { ... };
//!              }
//! "#;
//!
//! let parsed = macro_railroad::parser::parse(&src).expect("Failed to parse");
//!
//! let mut ir: macro_railroad::lowering::MacroRules = parsed.into();
//! // Remove `__impl`--rules, which we consider macro-internal here.
//! ir.remove_internal();
//! // Fold common parts in the macro-syntax, making the diagram easier to understand.
//! ir.foldcommontails();
//! // Remove superfluous elements left from parsing and transforming.
//! ir.normalize();
//!
//! // Create a diagram, add a legend
//! let mut dia = macro_railroad::diagram::into_diagram(ir, true);
//! dia.add_stylesheet(&macro_railroad::railroad::Theme::Light);
//! dia.add_css(macro_railroad::diagram::DEFAULT_CSS);
//!
//! assert!(dia.to_string().starts_with("<svg"));
//! ```
#[macro_use]
pub extern crate syn;

pub mod diagram;
pub mod lowering;
pub mod parser;

pub use railroad;

use syn::parse::Result;

/// Create an unthemed SVG syntax diagram from the given `macro_rules!` source.
///
/// To select a theme before rendering, build a diagram with [`diagram::into_diagram`].
/// For a self-contained SVG, use [`railroad::Diagram::add_stylesheet`] and add
/// [`diagram::DEFAULT_CSS`] with [`railroad::Diagram::add_css`]. For an inline
/// diagram, load both stylesheets in the page and call [`railroad::Diagram::set_theme`].
///
/// # Errors
/// If the input fails to parse as a `macro_rules!`.
pub fn to_diagram(src: &str) -> Result<String> {
    // Parser-tree, basically as rustc sees it
    let macro_rules = parser::parse(src)?;

    // Create simplified tree
    let mut tree = lowering::MacroRules::from(macro_rules);

    // Optimize tree
    tree.remove_internal();
    tree.foldcommontails();
    tree.normalize();

    // create a diagram with a legend
    let dia = diagram::into_diagram(tree, true);

    Ok(dia.to_string())
}

#[cfg(test)]
mod tests {
    use super::*;
    use lowering::{MacroRules, Matcher};

    #[test]
    fn empty_choices_render_as_empty_nodes() {
        let render = |rules| {
            let tree = MacroRules {
                name: "example".to_owned(),
                rules,
            };
            diagram::into_diagram(tree, true).to_string()
        };

        assert_eq!(render(Matcher::Choice(vec![])), render(Matcher::Empty));
        assert_eq!(
            render(Matcher::Sequence(vec![
                Matcher::Literal("prefix".to_owned()),
                Matcher::Choice(vec![]),
            ])),
            render(Matcher::Sequence(vec![
                Matcher::Literal("prefix".to_owned()),
                Matcher::Empty,
            ])),
        );
    }

    #[cfg(feature = "resvg")]
    #[test]
    fn fragment_colors_follow_the_selected_theme() {
        use railroad::Theme;
        use railroad::render::{FitTo, to_png};
        use railroad::resvg::tiny_skia::{ColorU8, Pixmap};

        let parsed =
            parser::parse("macro_rules! example { ($item:expr, $old:expr_2021) => {} }").unwrap();
        let mut diagram = diagram::into_diagram(parsed.into(), false);
        diagram.embed_bundled_css();
        diagram.add_css(diagram::DEFAULT_CSS);

        for theme in [
            Theme::Light,
            Theme::LightRendersafe,
            Theme::Rust,
            Theme::Dark,
            Theme::DarkRendersafe,
            Theme::Coal,
            Theme::Navy,
            Theme::Ayu,
        ] {
            diagram.set_theme(theme);
            let png = to_png(&diagram.to_string(), &FitTo::MaxWidth(256)).unwrap();
            let pixmap = Pixmap::decode_png(&png).unwrap();
            let intensity = if theme.is_light() { 255 } else { 128 };
            let fill = ColorU8::from_rgba(intensity, intensity, 0, 255).premultiply();
            assert!(
                pixmap.pixels().contains(&fill),
                "wrong expr fill for {theme:?}"
            );
            let expr_2021_fill = if theme.is_light() {
                ColorU8::from_rgba(238, 232, 170, 255)
            } else {
                ColorU8::from_rgba(128, 96, 64, 255)
            };
            assert!(
                pixmap.pixels().contains(&expr_2021_fill.premultiply()),
                "wrong expr_2021 fill for {theme:?}"
            );
        }
    }

    #[test]
    fn pat_param_end_to_end() {
        let src = r#"macro_rules! m { ($x:pat_param) => {} }"#;
        let svg = to_diagram(src).unwrap();
        assert!(svg.contains("fragment_pat_param"));
    }

    #[test]
    fn expr_2021_and_expr_render_as_distinct_fragments() {
        let src = r#"macro_rules! m { ($x:expr_2021) => {}; ($x:expr) => {} }"#;
        let svg = to_diagram(src).unwrap();

        assert_eq!(svg.matches("class=\"fragment_expr_2021\"").count(), 2);
        assert_eq!(svg.matches("class=\"fragment_expr\"").count(), 2);
        assert!(svg.contains("is an expr_2021 expression."));
        assert!(svg.contains("is an expression."));
    }

    #[test]
    fn fold_nested_options() {
        // Issue 22, folding a ?-repetition might lead to a nested Option
        // which should be unnested

        let src = r#"macro_rules! isolate_params {
    ($self:ident.$fn:ident(&self $(, $ident:ident: $ty:ty)*)) => ($self.$fn($($ident),*));
    ($self:ident.$fn:ident(&$($lt:tt)? self $(, $ident:ident: $ty:ty)*)) => ($self.$fn($($ident),*));
}"#;
        let mut tree = MacroRules::from(parser::parse(src).unwrap());
        tree.ungroup();
        tree.foldcommontails();
        tree.normalize();
        let needle = Matcher::Optional(Box::new(Matcher::NonTerminal {
            name: "lt".to_owned(),
            fragment: parser::Fragment::Tt,
        }));
        assert!(tree.contains(&needle));
        assert!(!tree.contains(&Matcher::Optional(Box::new(needle))));
    }

    #[test]
    fn issue23() {
        // caused a assertion tripped in the folding pass due to
        // InternalMacroHint being unexpected
        let src = r#"macro_rules! Token {
    (+) => { ... };
    (+=) => { ... };
    (&) => { ... };
    (&&) => { ... };
    (@) => { ... };
}"#;
        let mut tree = MacroRules::from(parser::parse(src).unwrap());
        tree.remove_internal();
        tree.foldcommontails();
    }

    #[test]
    fn multi_character_repetition_separators_survive_lowering() {
        let fixtures = [
            ("::", r#"macro_rules! a { ($($m:ident)::+) => {}; }"#),
            ("=>", r#"macro_rules! a { ($($m:ident)=>+) => {}; }"#),
            ("+=", r#"macro_rules! a { ($($m:ident)+=+) => {}; }"#),
            ("*=", r#"macro_rules! a { ($($m:ident)*=+) => {}; }"#),
            (">>", r#"macro_rules! a { ($($m:ident)>>+) => {}; }"#),
            (">=", r#"macro_rules! a { ($($m:ident)>=+) => {}; }"#),
            ("..=", r#"macro_rules! a { ($($m:ident)..=+) => {}; }"#),
            ("...", r#"macro_rules! a { ($($m:ident)...+) => {}; }"#),
            ("&&", r#"macro_rules! a { ($($m:ident)&&+) => {}; }"#),
        ];

        for (separator, src) in fixtures {
            let tree = MacroRules::from(parser::parse(src).unwrap());
            assert!(tree.any(|matcher| {
                matches!(
                    matcher,
                    Matcher::Repeat {
                        content,
                        separator: Some(parsed_separator),
                    } if parsed_separator == separator
                        && matches!(
                            content.as_ref(),
                            Matcher::Sequence(content)
                                if matches!(
                                    content.as_slice(),
                                    [Matcher::NonTerminal {
                                        name,
                                        fragment: parser::Fragment::Ident,
                                    }] if name == "m"
                                )
                        )
                )
            }));
        }
    }

    #[test]
    fn equivalent_macro_punctuation_rules_fold_together() {
        let src = r#"macro_rules! x {
    (=> >) => {};
    (=>>) => {};
}"#;
        let mut tree = MacroRules::from(parser::parse(src).unwrap());
        tree.foldcommontails();
        tree.normalize();
        assert_eq!(
            tree.rules,
            Matcher::Sequence(vec![
                Matcher::Literal("=>".to_owned()),
                Matcher::Literal(">".to_owned()),
            ])
        );
    }

    #[test]
    fn original_issue4_spacing_case_stays_distinct() {
        // Issue 4
        let src = r#"macro_rules! x {
    (= >) => {};
    (=>) => {};
}"#;
        let mut tree = MacroRules::from(parser::parse(src).unwrap());
        tree.foldcommontails();
        tree.normalize();
        assert!(matches!(
            tree.rules,
            Matcher::Choice(ref choices)
                if choices.len() == 2
                    && choices.contains(&Matcher::Literal("=>".to_owned()))
                    && choices.contains(&Matcher::Sequence(vec![
                        Matcher::Literal("=".to_owned()),
                        Matcher::Literal(">".to_owned()),
                    ]))
        ));
    }

    #[test]
    fn distinct_macro_punctuation_rules_stay_distinct() {
        let src = r#"macro_rules! x {
    (= >>) => {};
    (=>>) => {};
}"#;
        let mut tree = MacroRules::from(parser::parse(src).unwrap());
        tree.foldcommontails();
        tree.normalize();
        assert_eq!(
            tree.rules,
            Matcher::Choice(vec![
                Matcher::Sequence(vec![
                    Matcher::Literal("=".to_owned()),
                    Matcher::Literal(">>".to_owned()),
                ]),
                Matcher::Sequence(vec![
                    Matcher::Literal("=>".to_owned()),
                    Matcher::Literal(">".to_owned()),
                ]),
            ])
        );
    }

    #[test]
    fn test_fuzzcrash1() {
        // Issue: When folding common tails, some rules have content entirely within
        // the common prefix/suffix area. The code assumed that prefix_len + suffix_len
        // would always fit within the rule's total length, but this isn't guaranteed.
        let src = r#"macro_rules!ii((*i[im=]*1)=>(**)    ;(*[im=]*1)=>(***)  ;(*1)=>(*));"#;
        let mut tree = MacroRules::from(parser::parse(src).unwrap());
        tree.foldcommontails();
        tree.normalize();
    }

    #[test]
    fn test_fuzztimeout1() {
        let src = r#"macro_rules! m ( (((((((((()))))))))) => {...});"#;
        to_diagram(src).unwrap();
    }

    #[test]
    fn malformed_quote_sequences_fail_without_panicking_end_to_end() {
        let src = r#"macro_rules!c((#'cr")=>();(cr"'b+)=>(););"#;
        to_diagram(src).expect_err("malformed input should return an error");
    }
}
