use std::sync::LazyLock;

use ludtwig_parser::T;
use ludtwig_parser::syntax::typed::{AstNode, TwigInclude, support};
use ludtwig_parser::syntax::untyped::SyntaxNode;
use regex::Regex;

use crate::check::rule::{CheckResult, Rule, RuleExt, RuleRunContext, Severity};

pub struct RuleTwigPreferShopwareInclude;

impl Rule for RuleTwigPreferShopwareInclude {
    fn name(&self) -> &'static str {
        "twig-prefer-shopware-include"
    }

    fn check_node(&self, node: SyntaxNode, ctx: &RuleRunContext) -> Option<Vec<CheckResult>> {
        let twig_include = TwigInclude::cast(node)?;
        let keyword = support::token(twig_include.syntax(), T!["include"])?;
        let offsets = ctx
            .include_offsets
            .get_or_init(|| include_offsets(ctx.source_text));
        let offset = usize::from(keyword.text_range().start());
        if offsets.binary_search(&offset).is_err() {
            return None;
        }

        let result = self
            .create_result(
                Severity::Warning,
                "prefer 'sw_include' over 'include' in Shopware",
            )
            .primary_note(
                keyword.text_range(),
                "change this 'include' to 'sw_include'",
            )
            .suggestion(
                keyword.text_range(),
                "sw_include",
                "Try this keyword instead",
            );

        Some(vec![result])
    }
}

// HTML comments can split Twig strings and comments into unrelated AST
// nodes. Only suggest a fix when both the parser and this source-order
// scan identify the same include keyword outside literal text.
fn include_offsets(source: &str) -> Vec<usize> {
    static TAG: LazyLock<Regex> = LazyLock::new(|| {
        Regex::new(r"(?-u)^\{%[-~]?\s*(?:(include)|verbatim\s*[-~]?%\})").unwrap()
    });
    static END_VERBATIM: LazyLock<Regex> =
        LazyLock::new(|| Regex::new(r"(?-u)\{%[-~]?\s*endverbatim\s*[-~]?%\}").unwrap());

    // Only quotes in Twig expressions shield delimiters. Interpolation
    // temporarily leaves a double-quoted string and can contain more strings.
    enum Context {
        Expression,
        Quoted(u8),
        Brace,
    }
    use Context::{Brace, Expression, Quoted};

    let mut offsets = Vec::new();
    let mut stack = Vec::new();
    let mut i = 0;
    while i < source.len() {
        let rest = &source.as_bytes()[i..];
        match (stack.last(), rest) {
            (Some(Quoted(_)), [b'\\', _, ..]) => i += 2,
            (Some(Quoted(b'"')), [b'#', b'{', ..]) => {
                stack.push(Brace);
                i += 2;
            }
            (Some(Quoted(quote)), [c, ..]) => {
                if c == quote {
                    stack.pop();
                }
                i += 1;
            }
            (Some(_), [b'#', ..]) => {
                // An inline Twig comment can contain unmatched quotes.
                i = source[i..]
                    .find(['\r', '\n'])
                    .map_or(source.len(), |end| i + end);
            }
            (_, [b'{', b'#', ..]) => {
                let Some(end) = source[i + 2..].find("#}") else {
                    break;
                };
                i += end + 4;
            }
            (_, [b'{', b'%', ..]) => {
                if let Some(tag) = TAG.captures(&source[i..]) {
                    if let Some(keyword) = tag.get(1) {
                        if stack.is_empty() {
                            offsets.push(i + keyword.start());
                        }
                    } else {
                        // Ignore everything in a verbatim block, even a quote
                        // or comment opener that appears to span its end.
                        stack.clear();
                        i = END_VERBATIM
                            .find_at(source, i + tag[0].len())
                            .map_or(source.len(), |m| m.end());
                        continue;
                    }
                }
                stack.clear();
                stack.push(Expression);
                i += 2;
            }
            (None, [b'{', b'{', ..]) => {
                stack.push(Expression);
                i += 2;
            }
            (Some(_), [quote @ (b'\'' | b'"'), ..]) => {
                stack.push(Quoted(*quote));
                i += 1;
            }
            (Some(_), [b'{', ..]) => {
                stack.push(Brace);
                i += 1;
            }
            (Some(Brace), [b'}', ..]) => {
                stack.pop();
                i += 1;
            }
            (Some(Expression), [b'%' | b'}', b'}', ..]) => {
                stack.pop();
                i += 2;
            }
            _ => i += 1,
        }
    }
    offsets
}

#[cfg(test)]
mod tests {
    use crate::check::rules::test::{test_rule, test_rule_fix};
    use expect_test::expect;

    const RULE: &str = "twig-prefer-shopware-include";

    #[test]
    fn reports_include_tag() {
        test_rule(
            RULE,
            "{% include 'alert.html.twig' %}",
            expect![[r"
                warning[twig-prefer-shopware-include]: prefer 'sw_include' over 'include' in Shopware
                  ┌─ ./debug-rule.html.twig:1:4
                  │
                1 │ {% include 'alert.html.twig' %}
                  │    ^^^^^^^
                  │    │
                  │    change this 'include' to 'sw_include'
                  │    Try this keyword instead: sw_include

            "]],
        );
    }

    #[test]
    fn fixes_only_the_keyword() {
        test_rule_fix(
            RULE,
            "{%- include  template ignore missing with {name: 'include'} only -%}",
            expect!["{%- sw_include  template ignore missing with {name: 'include'} only -%}"],
        );
    }

    #[test]
    fn accepts_sw_include_and_include_function() {
        test_rule(
            RULE,
            "{% sw_include 'alert.html.twig' %}{{ include('alert.html.twig') }}",
            expect![""],
        );
    }

    #[test]
    fn ignores_literal_includes_in_verbatim_blocks() {
        test_rule(
            RULE,
            concat!(
                "{% verbatim %}{% include 'literal' %}",
                "<div><i>{%- include 'nested' with {name: user} -%}</i></div>",
                "{% endverbatim %}",
            ),
            expect![""],
        );
    }

    #[test]
    fn html_comments_can_wrap_verbatim_delimiters() {
        test_rule_fix(
            RULE,
            "<!-- {%~ verbatim ~%} -->{% include 'x' %}<!-- {%- endverbatim -%} -->{% include 'r' %}",
            expect![
                "<!-- {%~ verbatim ~%} -->{% include 'x' %}<!-- {%- endverbatim -%} -->{% sw_include 'r' %}"
            ],
        );
    }

    #[test]
    fn fixes_real_include_between_two_literal_regions() {
        test_rule_fix(
            RULE,
            "{% verbatim %}<!-- {% endverbatim %} -->{% include 'r' %}<!-- {% verbatim %} -->{% include 'x' %}{% endverbatim %}",
            expect![
                "{% verbatim %}<!-- {% endverbatim %} -->{% sw_include 'r' %}<!-- {% verbatim %} -->{% include 'x' %}{% endverbatim %}"
            ],
        );
    }

    #[test]
    fn ignores_markers_in_twig_comments_and_strings() {
        test_rule_fix(
            RULE,
            "<!-- {# {% verbatim %} #} {{ '{% verbatim %}' }} -->{% include 'r' %}",
            expect!["<!-- {# {% verbatim %} #} {{ '{% verbatim %}' }} -->{% sw_include 'r' %}"],
        );
    }

    #[test]
    fn interpolation_does_not_hide_the_next_verbatim_block() {
        test_rule_fix(
            RULE,
            r##"{{ "#{ "It's" }" }}{% verbatim %}{% include 'x' %}{% endverbatim %}{% include 'r' %}"##,
            expect![[
                r##"{{ "#{ "It's" }" }}{% verbatim %}{% include 'x' %}{% endverbatim %}{% sw_include 'r' %}"##
            ]],
        );
    }

    #[test]
    fn recognizes_attached_whitespace_control() {
        test_rule_fix(
            RULE,
            "<!-- {% verbatim-%} -->{% include 'x' %}<!-- {% endverbatim-%} -->{% include 'r' %}",
            expect![
                "<!-- {% verbatim-%} -->{% include 'x' %}<!-- {% endverbatim-%} -->{% sw_include 'r' %}"
            ],
        );
    }

    #[test]
    fn literal_comment_opener_cannot_hide_the_next_block() {
        test_rule(
            RULE,
            "{% verbatim %}{#{% endverbatim %}{% verbatim %}#}{% include 'x' %}{% endverbatim %}",
            expect![""],
        );
    }

    #[test]
    fn literal_string_opener_cannot_hide_the_next_block() {
        test_rule(
            RULE,
            "{% verbatim %}{{ '{% endverbatim %}{% verbatim %}' }}{% include 'x' %}{% endverbatim %}",
            expect![""],
        );
    }

    #[test]
    fn repeated_html_comment_openers_do_not_hide_twig_strings() {
        test_rule_fix(
            RULE,
            "<!-- <!-- {{ '{% verbatim %}' }} -->{% include 'r' %}",
            expect!["<!-- <!-- {{ '{% verbatim %}' }} -->{% sw_include 'r' %}"],
        );
    }

    #[test]
    fn html_quotes_do_not_shield_real_delimiters() {
        test_rule_fix(
            RULE,
            r#"<i title="{% verbatim %}">{% include 'x' %}</i>{% endverbatim %}{% include 'r' %}"#,
            expect![[
                r#"<i title="{% verbatim %}">{% include 'x' %}</i>{% endverbatim %}{% sw_include 'r' %}"#
            ]],
        );
    }

    #[test]
    fn escaped_quotes_and_nested_expressions_shield_openers() {
        test_rule_fix(
            RULE,
            r##"<!-- {{ "He said \"#{ fn({key: '{% verbatim %}'}) }\"" }} -->{% include 'r' %}"##,
            expect![[
                r##"<!-- {{ "He said \"#{ fn({key: '{% verbatim %}'}) }\"" }} -->{% sw_include 'r' %}"##
            ]],
        );
    }

    #[test]
    fn set_string_spanning_html_comments_is_literal() {
        test_rule_fix(
            RULE,
            r#"<!-- {% set example = " -->{% include 'literal' %}<!-- " %} -->{{ example|raw }}{% include 'r' %}"#,
            expect![[
                r#"<!-- {% set example = " -->{% include 'literal' %}<!-- " %} -->{{ example|raw }}{% sw_include 'r' %}"#
            ]],
        );
    }

    #[test]
    fn output_string_spanning_html_comments_is_literal() {
        test_rule(
            RULE,
            r#"<!-- {{ " -->{% include 'literal' %}<!-- " }} -->"#,
            expect![""],
        );
    }

    #[test]
    fn twig_comment_spanning_html_comments_is_literal() {
        test_rule(
            RULE,
            "<!-- {# -->{% include 'literal' %}<!-- #} -->",
            expect![""],
        );
    }

    #[test]
    fn apostrophe_in_inline_comment_does_not_hide_verbatim() {
        test_rule_fix(
            RULE,
            "<!-- {{ user # don't show real name\n }} -->{% verbatim %}{% include 'x' %}{% endverbatim %}{% include 'r' %}",
            expect![
                "<!-- {{ user # don't show real name\n }} -->{% verbatim %}{% include 'x' %}{% endverbatim %}{% sw_include 'r' %}"
            ],
        );
    }

    #[test]
    fn respects_ignore_directive() {
        test_rule_fix(
            RULE,
            "{# ludtwig-ignore twig-prefer-shopware-include #}{% include 'a' %}{% include 'b' %}",
            expect![
                "{# ludtwig-ignore twig-prefer-shopware-include #}{% include 'a' %}{% sw_include 'b' %}"
            ],
        );
    }
}
