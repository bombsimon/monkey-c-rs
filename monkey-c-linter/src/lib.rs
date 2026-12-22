//! Monkey C linter, reporting [`Diagnostic`]s for a parsed file.
//!
//! Fixes are plain text replacements, like clippy's and ruff's, so they leave the formatting
//! around them alone and don't depend on the formatter.
//!
//! # Adding a rule
//!
//! 1. Add a module under [`rules`] with a `RULE` name and a `check_*` function named after the
//!    node it looks at, such as `check_expr(&Expr, &LintContext)`. It returns an
//!    `Option<Diagnostic>` when it reports on that node itself, which gives at most one finding, and
//!    a `Vec<Diagnostic>` when it reports on parts of it, like the arms of a `switch`.
//! 2. Call the check from the matching `dispatch_*` function in [`visit`], keeping each one in
//!    alphabetical order.
//! 3. List the rule in [`rules::ALL`], and give it a page under `docs/src/linter/rules` linked
//!    from `SUMMARY.md`. Run `just update-docs` to refresh the rules table. Mark a fix that
//!    changes what the code does with [`Fix::into_unsafe`], and the rule as
//!    [`rules::FixAvailability::Unsafe`]. Put a rule that's too noisy or opinionated for every
//!    project in [`rules::Group::Pedantic`], and one that isn't finished in
//!    [`rules::Group::Beta`], so they only run when asked for.
//!
//! Findings silenced by a `rafiki: ignore` comment are dropped by [`lint`], so a rule never has to
//! look at comments for that.
mod blocks;
mod class_members;
mod comments;
mod expressions;
mod fixing;
mod flow;
mod function_locals;
mod if_chain;
mod lines;
pub mod rules;
mod snippet;
mod structural;
pub mod suppression;
mod traverse;
pub mod visit;

use monkey_c_parser::ast::Span;
use monkey_c_parser::parser::ParseOutput;

use std::cmp::Reverse;

use crate::rules::RuleOptions;
use crate::suppression::Suppressions;
use crate::visit::LintContext;

pub use crate::fixing::{FixOutcome, FixStop, MAX_FIX_PASSES, fix_until_stable};

/// A finding of one rule.
#[derive(Debug, Clone, PartialEq)]
pub struct Diagnostic {
    /// The rule's `RULE` name.
    pub rule: &'static str,
    pub message: String,
    /// What the finding is about. Only its start decides which `rafiki: ignore` comment covers it.
    pub span: Span,
    pub fix: Option<Fix>,
    /// Code that does nothing and could be deleted, so an editor can fade it. It may be wider
    /// than `span`, such as a whole function when `span` is its name.
    pub unnecessary: Option<Span>,
}

impl Diagnostic {
    /// A finding of `rule` without a fix.
    pub fn new(rule: &'static str, message: impl Into<String>, span: Span) -> Self {
        Self {
            rule,
            message: message.into(),
            span,
            fix: None,
            unnecessary: None,
        }
    }

    /// The same finding with `fix`, which may be `None` when a fix only applies sometimes.
    pub fn with_fix(self, fix: impl Into<Option<Fix>>) -> Self {
        Self {
            fix: fix.into(),
            ..self
        }
    }

    /// The same finding, marking `span` as code that could be deleted.
    pub fn with_unnecessary(self, span: Span) -> Self {
        Self {
            unnecessary: Some(span),
            ..self
        }
    }
}

/// Replace `span` with `replacement`, which deletes it when empty.
#[derive(Debug, Clone, PartialEq)]
pub struct Edit {
    pub span: Span,
    pub replacement: String,
}

/// [`Edit`]s applied together or not at all. Several edits let a fix touch disjoint ranges, like a
/// header and a closing brace, without copying everything between them.
#[derive(Debug, Clone, PartialEq)]
pub struct Fix {
    pub edits: Vec<Edit>,
    pub safety: FixSafety,
}

/// Whether applying a fix keeps the code doing the same thing. Unsafe fixes are what was almost
/// certainly meant, but only run when asked for since they change behaviour.
///
/// See [ruff's fix safety](https://docs.astral.sh/ruff/linter/#fix-safety).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FixSafety {
    Safe,
    Unsafe,
}

impl Fix {
    /// A safe fix of several edits.
    pub fn new(edits: Vec<Edit>) -> Self {
        Self {
            edits,
            safety: FixSafety::Safe,
        }
    }

    /// A safe fix of a single edit, which is what most rules need.
    pub fn single(span: Span, replacement: impl Into<String>) -> Self {
        Self::new(vec![Edit {
            span,
            replacement: replacement.into(),
        }])
    }

    /// The same fix, marked as changing what the code does.
    pub fn into_unsafe(self) -> Self {
        Self {
            safety: FixSafety::Unsafe,
            ..self
        }
    }

    pub fn is_safe(&self) -> bool {
        self.safety == FixSafety::Safe
    }
}

/// Run all rules with their default options over `output` and return their diagnostics, in
/// source order.
pub fn lint(output: &ParseOutput, source: &str) -> Vec<Diagnostic> {
    lint_selected(output, source, &RuleOptions::default(), |_| true)
}

/// Like [`lint`], but with `options` and only reporting the rules `selected` accepts. Findings
/// silenced by a `rafiki: ignore` comment are dropped either way, so their fixes are never applied.
pub fn lint_selected(
    output: &ParseOutput,
    source: &str,
    options: &RuleOptions,
    selected: impl Fn(&str) -> bool,
) -> Vec<Diagnostic> {
    let ctx = LintContext {
        source,
        options,
        scope: visit::Scope::Module,
    };
    let mut diags = Vec::new();
    visit::walk(&output.ast, &ctx, &mut diags);

    // Findings about the comments are added after suppression, so no comment can silence them.
    let suppressions = Suppressions::new(output, source);
    let directive_findings = suppressions.findings(&diags, source, &selected);

    diags.retain(|d| !suppressions.covers(d));
    diags.extend(directive_findings);
    diags.retain(|d| selected(d.rule));

    // At the same start the outer finding goes first, so its fix applies before the ones inside it,
    // which are linted again in the next pass. The rule name breaks any tie left, so neither
    // depends on the order rules are called in.
    diags.sort_by_key(|d| (d.span.start, Reverse(d.span.end), d.rule));
    diags
}

/// Apply `fixes` to `source`, skipping a fix that overlaps one applied before it. Edits within a
/// fix must be disjoint.
pub fn apply_fixes<'a>(source: &str, fixes: impl IntoIterator<Item = &'a Fix>) -> String {
    let mut fixes: Vec<&Fix> = fixes.into_iter().collect();
    fixes.sort_by_key(|f| f.edits.iter().map(|e| e.span.start).min().unwrap_or(0));

    let mut out = String::with_capacity(source.len());
    let mut cursor = 0;

    for fix in fixes {
        let mut edits: Vec<&Edit> = fix.edits.iter().collect();
        edits.sort_by_key(|e| e.span.start);

        match edits.first() {
            Some(first) if first.span.start >= cursor => {}
            _ => continue,
        }

        for edit in edits {
            out.push_str(&source[cursor..edit.span.start]);
            out.push_str(&edit.replacement);
            cursor = edit.span.end;
        }
    }

    out.push_str(&source[cursor..]);
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn into_unsafe_marks_a_fix_unsafe() {
        let safe = Fix::single(Span { start: 0, end: 1 }, "a");
        let r#unsafe = safe.clone().into_unsafe();

        assert!(safe.is_safe());
        assert!(!r#unsafe.is_safe());
    }
}

#[cfg(test)]
mod test_support {
    use monkey_c_parser::ast::{Ast, FunctionDecl, Stmt};
    use monkey_c_parser::parser::Parser;

    use crate::rules::{RuleOptions, missing_type_annotation, unused_ignore};
    use crate::suppression::ignore_fix;
    use crate::{Diagnostic, apply_fixes, lint_selected};

    /// The findings in `src` of the rules `selected` accepts.
    pub(crate) fn lint_where(src: &str, selected: impl Fn(&str) -> bool) -> Vec<Diagnostic> {
        let output = Parser::new(src).parse().expect("parse");

        lint_selected(&output, src, &RuleOptions::default(), selected)
    }

    /// Every rule but `missing-type-annotation`, since most examples are untyped.
    pub(crate) fn all_but_missing_types(rule: &str) -> bool {
        rule != missing_type_annotation::RULE
    }

    /// The findings of [`all_but_missing_types`] in `src`.
    pub(crate) fn lint_all_but_missing_types(src: &str) -> Vec<Diagnostic> {
        lint_where(src, all_but_missing_types)
    }

    /// The findings of `rules` in `src`.
    pub(crate) fn lint_rules(src: &str, rules: &[&str]) -> Vec<Diagnostic> {
        lint_rules_with(src, rules, &RuleOptions::default())
    }

    /// The findings of `rules` in `src`, linted with `options`.
    pub(crate) fn lint_rules_with(
        src: &str,
        rules: &[&str],
        options: &RuleOptions,
    ) -> Vec<Diagnostic> {
        let output = Parser::new(src).parse().expect("parse");

        lint_selected(&output, src, options, |rule| rules.contains(&rule))
    }

    /// `src` after silencing its first `rule` finding with [`ignore_fix`].
    pub(crate) fn ignored(src: &str, rule: &str) -> Option<String> {
        let output = Parser::new(src).parse().expect("parse");
        let finding = lint_all_but_missing_types(src)
            .into_iter()
            .find(|d| d.rule == rule)?;

        Some(apply_fixes(src, [&ignore_fix(&output, src, &finding)?]))
    }

    /// `src` after silencing its first `rule` finding, checked to leave neither that finding nor
    /// an `unused-ignore` one behind.
    pub(crate) fn silenced(src: &str, rule: &str) -> String {
        let silenced = ignored(src, rule).expect("can be ignored");

        assert!(
            lint_rules(&silenced, &[rule, unused_ignore::RULE]).is_empty(),
            "{silenced}"
        );

        silenced
    }

    /// `check` applied to the first function in `src`.
    pub(crate) fn with_first_function<T>(src: &str, check: impl FnOnce(&FunctionDecl) -> T) -> T {
        let output = Parser::new(src).parse().expect("parse");
        let Ast::Document(nodes, _) = &output.ast else {
            panic!("a document");
        };
        let Some(Ast::Function(function)) = nodes.first() else {
            panic!("a function");
        };

        check(function)
    }

    /// `check` applied to the first statement of `body`, parsed as the body of a function.
    pub(crate) fn with_first_stmt<T>(body: &str, check: impl FnOnce(&Stmt) -> T) -> T {
        let src = format!("function f() {{ {body} }}");

        with_first_function(&src, |function| {
            let Some(stmt) = function.body.as_ref().and_then(|body| body.stmts.first()) else {
                panic!("a statement");
            };

            check(stmt)
        })
    }

    /// `src` with the fixes for the findings of `rules` applied.
    pub(crate) fn fix_rules(src: &str, rules: &[&str]) -> String {
        let findings = lint_rules(src, rules);

        apply_fixes(
            src,
            findings.iter().filter_map(|finding| finding.fix.as_ref()),
        )
    }
}
