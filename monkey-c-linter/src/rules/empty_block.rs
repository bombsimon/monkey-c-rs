//! `empty-block` - flag an `if`, `else if` or `else` block with nothing in it.
//!
//! ```monkeyc
//! if (isActive) {
//!     drawTimer(dc);
//! } else {
//! }
//! // → if (isActive) { drawTimer(dc); }
//! ```
//!
//! An empty branch is usually unfinished, or left behind after removing a line. A comment in the
//! block counts as saying it's empty on purpose. Only an empty `else` is fixed, since dropping an
//! `if` or `else if` would also drop its condition, which may have side effects.
use monkey_c_parser::ast::{ElseBranch, IfStmt, Span};

use crate::visit::LintContext;
use crate::{Diagnostic, Fix, blocks};

pub const RULE: &str = "empty-block";

/// Checks `if_stmt` and its own `else`, so every `if` of a chain must be passed in on its own.
pub fn check_if(if_stmt: &IfStmt, ctx: &LintContext) -> Vec<Diagnostic> {
    let mut diags = Vec::new();

    if blocks::is_empty(&if_stmt.then_branch, ctx.source) {
        diags.push(Diagnostic {
            rule: RULE,
            message: "this `if` block is empty".to_string(),
            span: Span {
                start: if_stmt.span.start,
                end: if_stmt.then_branch.span.end,
            },
            fix: None,
        });
    }

    if let Some(ElseBranch::Block(block)) = &if_stmt.else_branch
        && let Some(else_start) = if_stmt.else_kw_start
        && blocks::is_empty(block, ctx.source)
    {
        let removed = Span {
            start: if_stmt.then_branch.span.end,
            end: block.span.end,
        };

        // A comment between the `if` block and the `else` would go with it.
        let between = &ctx.source[removed.start..else_start];
        let fix =
            (!between.contains("//") && !between.contains("/*")).then(|| Fix::single(removed, ""));

        diags.push(Diagnostic {
            rule: RULE,
            message: "this `else` block is empty and can be removed".to_string(),
            span: Span {
                start: else_start,
                end: block.span.end,
            },
            fix,
        });
    }

    diags
}

#[cfg(test)]
mod tests {
    use monkey_c_parser::parser::Parser;

    use super::RULE;
    use crate::rules::unused_ignore;
    use crate::suppression::ignore_fix;
    use crate::test_support::{fix_rules, lint_rules};
    use crate::{apply_fixes, lint};

    /// The source text of each finding in `src`.
    fn flagged(src: &str) -> Vec<&str> {
        lint_rules(src, &[RULE])
            .iter()
            .map(|finding| &src[finding.span.start..finding.span.end])
            .collect()
    }

    #[test]
    fn removes_an_empty_else() {
        let src = "function f(dc) {
    if (isActive) {
        drawTimer(dc);
    } else {
    }
}
";

        assert_eq!(flagged(src), ["else {\n    }"]);
        assert_eq!(
            fix_rules(src, &[RULE]),
            "function f(dc) {
    if (isActive) {
        drawTimer(dc);
    }
}
"
        );
    }

    #[test]
    fn removes_an_empty_else_after_an_else_if() {
        let src = "function f() { if (a) { g(); } else if (b) { h(); } else {} }";

        assert_eq!(flagged(src), ["else {}"]);
        assert_eq!(
            fix_rules(src, &[RULE]),
            "function f() { if (a) { g(); } else if (b) { h(); } }"
        );
    }

    #[test]
    fn flags_an_empty_if_or_else_if_without_a_fix() {
        let src = "function f() { if (a) { } else if (b()) {} else { g(); } }";
        let findings = lint_rules(src, &[RULE]);

        assert_eq!(flagged(src), ["if (a) { }", "if (b()) {}"]);
        assert!(findings.iter().all(|finding| finding.fix.is_none()));
    }

    #[test]
    fn flags_an_empty_if_and_its_empty_else() {
        let src = "function f() { if (a) {} else {} }";

        assert_eq!(flagged(src), ["if (a) {}", "else {}"]);
        assert_eq!(fix_rules(src, &[RULE]), "function f() { if (a) {} }");
    }

    #[test]
    fn keeps_a_comment_before_the_else() {
        let src = "function f() {
    if (a) {
        g();
    } // done
    else {
    }
}
";

        let findings = lint_rules(src, &[RULE]);

        assert_eq!(findings.len(), 1);
        assert!(findings[0].fix.is_none());
    }

    #[test]
    fn leaves_blocks_with_code_or_comments_and_other_blocks() {
        for src in [
            "function f() { if (a) { g(); } else { h(); } }",
            "function f() { if (a) {
                // Nothing to do while paused
            } else { h(); } }",
            "function f() { if (a) { g(); } else { /* not yet */ } }",
            // Empty functions, loops and `catch` blocks are other rules' business.
            "function onHide() {}",
            "function f() { while (poll()) {} for (;;) {} do {} while (a); }",
            "function f() { try { g(); } catch (e) {} }",
        ] {
            assert!(flagged(src).is_empty(), "{src}");
        }
    }

    #[test]
    fn the_ignore_fix_silences_it_without_looking_unused() {
        for src in [
            "function f() {\n    if (a) {\n        g();\n    } else {\n    }\n}\n",
            "function f() {\n    if (a) {\n    } else {\n        g();\n    }\n}\n",
        ] {
            let output = Parser::new(src).parse().expect("parse");
            let finding = lint(&output, src)
                .into_iter()
                .find(|finding| finding.rule == RULE)
                .expect("an empty block");
            let fix = ignore_fix(&output, src, &finding).expect("can be ignored");
            let ignored = apply_fixes(src, [&fix]);

            assert!(
                ignored.contains("{ // rafiki: ignore[empty-block]"),
                "{ignored}"
            );
            assert!(
                lint_rules(&ignored, &[RULE, unused_ignore::RULE]).is_empty(),
                "{ignored}"
            );
        }
    }

    #[test]
    fn a_directive_is_not_an_explanation() {
        let src = "function f() { if (a) { g(); } else { /* rafiki: ignore[bool-comparison] */ } }";

        assert_eq!(
            flagged(src),
            ["else { /* rafiki: ignore[bool-comparison] */ }"]
        );
    }
}
