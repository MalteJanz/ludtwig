use crate::{CliSharedData, Config};
use ludtwig_parser::syntax::typed::{AstNode, LudtwigDirectiveIgnore};
use ludtwig_parser::syntax::untyped::{Preorder, SyntaxNode, SyntaxToken, TextRange};
use std::fmt::{Debug, Formatter};
use std::sync::Arc;

pub trait Rule: Sync {
    /// A unique, kebab-case name for the rule.
    fn name(&self) -> &'static str;

    /// Check an individual untyped node in the syntax tree.
    /// The conversion to a typed AST node can be made at any time with a simple call to cast.
    /// Defaults to doing nothing.
    ///
    /// The return type is `Option<()>` to allow usage of the `?` (early return if not found) on the properties of the AST nodes
    /// which are all optional.
    #[allow(unused_variables)]
    #[inline]
    #[must_use]
    fn check_node(&self, node: SyntaxNode, ctx: &RuleRunContext) -> Option<Vec<CheckResult>> {
        None
    }

    /// Check an individual untyped token (which doesn't have children) in the syntax tree.
    /// The conversion to a typed AST node can be made at any time with a simple call to cast.
    /// Defaults to doing nothing.
    ///
    /// The return type is `Option<()>` to allow usage of the `?` (early return if not found) on the properties of the AST nodes
    /// which are all optional.
    #[allow(unused_variables)]
    #[inline]
    #[must_use]
    fn check_token(&self, token: SyntaxToken, ctx: &RuleRunContext) -> Option<Vec<CheckResult>> {
        None
    }

    /// Called once with the root untyped node in the syntax tree.
    /// Be Careful, rules that use this must follow this by themselves:
    /// - when iterating you should most likely skip `SyntaxKind::Error` Nodes!
    /// - you need to check for `prev_siblings` of `LudtwigDirectiveIgnore` and respect the ignored rules!
    ///
    /// The conversion to a typed AST node can be made at any time with a simple call to cast.
    /// Defaults to doing nothing.
    ///
    /// The return type is `Option<()>` to allow usage of the `?` (early return if not found) on the properties of the AST nodes
    /// which are all optional.
    #[allow(unused_variables)]
    #[inline]
    #[must_use]
    fn check_root(&self, node: SyntaxNode, ctx: &RuleRunContext) -> Option<Vec<CheckResult>> {
        None
    }
}

pub trait RuleExt: Rule {
    /// Create a result for the corresponding rule.
    fn create_result<S: Into<String>>(&self, severity: Severity, message: S) -> CheckResult;

    /// Whether a node or one of its ancestors follows an ignore directive for this rule.
    fn is_ignored_for_node(&self, node: &SyntaxNode) -> bool;

    /// Helper for `check_root` implementations: check if a `LudtwigDirectiveIgnore` applies
    /// when entering a node. Returns `true` if the subtree was skipped entirely (blanket ignore).
    fn check_for_rule_ignore_enter(
        &self,
        is_ignored: &mut bool,
        tree_iter: &mut Preorder,
        n: &SyntaxNode,
    ) -> bool;

    /// Helper for `check_root` implementations: reset the ignore flag when leaving a node
    /// whose previous sibling was a `LudtwigDirectiveIgnore` targeting this rule.
    fn check_for_rule_ignore_leave(&self, is_ignored: &mut bool, n: &SyntaxNode);
}

impl<R: Rule> RuleExt for R {
    fn create_result<S: Into<String>>(&self, severity: Severity, message: S) -> CheckResult {
        CheckResult {
            rule_name: self.name(),
            severity,
            message: message.into(),
            primary: None,
            secondary: vec![],
            suggestions: vec![],
        }
    }

    fn is_ignored_for_node(&self, node: &SyntaxNode) -> bool {
        node.ancestors().any(|ancestor| {
            ancestor
                .prev_sibling()
                .and_then(LudtwigDirectiveIgnore::cast)
                .is_some_and(|directive| {
                    let rules = directive.get_rules();
                    rules.is_empty() || rules.iter().any(|name| name == self.name())
                })
        })
    }

    fn check_for_rule_ignore_enter(
        &self,
        is_ignored: &mut bool,
        tree_iter: &mut Preorder,
        n: &SyntaxNode,
    ) -> bool {
        if let Some(node) = n.prev_sibling() {
            if let Some(directive) = LudtwigDirectiveIgnore::cast(node) {
                let ignored_rules = directive.get_rules();
                if ignored_rules.is_empty() {
                    // all rules are disabled
                    tree_iter.skip_subtree();
                    return true;
                }

                if ignored_rules.iter().any(|r| r == self.name()) {
                    // this rule is now ignored
                    *is_ignored = true;
                }
            }
        }
        false
    }

    fn check_for_rule_ignore_leave(&self, is_ignored: &mut bool, n: &SyntaxNode) {
        if let Some(node) = n.prev_sibling() {
            if let Some(directive) = LudtwigDirectiveIgnore::cast(node) {
                let ignored_rules = directive.get_rules();

                if ignored_rules.iter().any(|r| r == self.name()) {
                    // this rule is no longer ignored
                    *is_ignored = false;
                }
            }
        }
    }
}

impl Debug for dyn Rule {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        write!(f, "Rule<{}>", self.name())
    }
}

#[derive(Debug)]
pub struct TreeTraversalContext {
    pub inside_trivia_sensitive_node: bool,
}

#[derive(Debug)]
pub struct RuleRunContext<'a> {
    pub(super) source_text: &'a str,
    pub(super) cli_data: Arc<CliSharedData>,
    pub(super) traversal_ctx: TreeTraversalContext,
    pub(super) include_offsets: std::cell::OnceCell<Vec<usize>>,
    pub(super) uncertain_trivia_ranges: Vec<TextRange>,
}

impl RuleRunContext<'_> {
    pub fn config(&self) -> &Config {
        &self.cli_data.config
    }

    pub fn traversal_ctx(&self) -> &TreeTraversalContext {
        &self.traversal_ctx
    }

    pub fn is_in_uncertain_trivia(&self, range: TextRange) -> bool {
        self.uncertain_trivia_ranges
            .iter()
            .any(|uncertain| uncertain.start() < range.end() && range.start() < uncertain.end())
    }
}

#[derive(Debug)]
pub struct CheckResult {
    // file_id
    pub(super) rule_name: &'static str,
    pub(super) severity: Severity,
    pub(super) message: String,
    pub(super) primary: Option<CheckNote>,
    pub(super) secondary: Vec<CheckNote>,
    pub(super) suggestions: Vec<CheckSuggestion>,
}

impl CheckResult {
    // TODO: enforce only one primary_note call via type builder pattern
    /// The primary (red) label and location of the error, there should be only one of these per check result.
    /// Further context can be provided with multiple secondary notes.
    pub fn primary_note<S: Into<String>>(mut self, syntax_range: TextRange, message: S) -> Self {
        self.primary = Some(CheckNote {
            syntax_range,
            message: message.into(),
        });
        self
    }

    /// The secondary (blue) label which can provide more context and explain the error to a user.
    pub fn secondary_note<S: Into<String>>(mut self, syntax_range: TextRange, message: S) -> Self {
        self.secondary.push(CheckNote {
            syntax_range,
            message: message.into(),
        });
        self
    }

    /// Add a code suggestion which the user can follow or is replaced automatically
    pub fn suggestion<R: Into<String>, S: Into<String>>(
        mut self,
        syntax_range: TextRange,
        replace_with: R,
        message: S,
    ) -> Self {
        self.suggestions.push(CheckSuggestion {
            syntax_range,
            replace_with: replace_with.into(),
            message: message.into(),
        });
        self
    }
}

#[derive(Debug)]
pub struct CheckNote {
    pub syntax_range: TextRange,
    pub message: String,
}

#[derive(Debug)]
pub struct CheckSuggestion {
    pub syntax_range: TextRange,
    pub replace_with: String,
    pub message: String,
}

#[derive(Debug, Clone, Copy)]
pub enum Severity {
    /// Errors which must be fixed for the template to work correctly
    Error,
    /// Potential errors which should be fixed before using the template in production
    Warning,
    /// Stylistic errors which should be fixed for readability
    Help,
    /// Just information
    Info,
}
