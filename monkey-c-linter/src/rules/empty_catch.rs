//! `empty-catch` - flag a `catch` block with nothing in it.
//!
//! ```monkeyc
//! try {
//!     value = Application.Properties.getValue("goal");
//! } catch (e) {
//! }
//! ```
//!
//! An empty `catch` swallows the error without a trace, and a watch has no debugger to find it
//! later. A comment in the block counts as the reason it's ignored, so it's left alone.
use monkey_c_parser::ast::TryStmt;

use crate::visit::LintContext;
use crate::{Diagnostic, blocks};

pub const RULE: &str = "empty-catch";

pub fn check_try(try_stmt: &TryStmt, ctx: &LintContext) -> Vec<Diagnostic> {
    try_stmt
        .catches
        .iter()
        .filter(|catch| blocks::is_empty(&catch.body, ctx.source))
        .map(|catch| Diagnostic {
            rule: RULE,
            message: "this `catch` ignores the error, handle it or explain why in a comment"
                .to_string(),
            span: catch.span,
            fix: None,
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use super::RULE;
    use crate::test_support::lint_rules;

    /// The source text of each finding in `src`.
    fn flagged(src: &str) -> Vec<&str> {
        lint_rules(src, &[RULE])
            .iter()
            .map(|finding| &src[finding.span.start..finding.span.end])
            .collect()
    }

    #[test]
    fn flags_an_empty_catch() {
        let src = "function f() {
    try {
        load();
    } catch (e) {
    }
}
";

        assert_eq!(flagged(src), ["catch (e) {\n    }"]);
    }

    #[test]
    fn flags_each_empty_catch_of_a_try() {
        let src = "function f() {
    try { load(); } catch (e instanceof A) { } catch (e) { log(e); } catch (e) {}
}
";

        assert_eq!(flagged(src), ["catch (e instanceof A) { }", "catch (e) {}"]);
    }

    #[test]
    fn flags_a_nested_empty_catch() {
        let src = "function f() { if (a) { try { load(); } catch (e) {} } }";

        assert_eq!(flagged(src), ["catch (e) {}"]);
    }

    #[test]
    fn leaves_a_catch_that_handles_or_explains() {
        for src in [
            "function f() { try { load(); } catch (e) { log(e); } }",
            "function f() { try { load(); } catch (e) {
                // Not set on first launch, the default is used instead
            } }",
            "function f() { try { load(); } catch (e) { /* ignored */ } }",
            // Only `catch` is this rule's business.
            "function f() { try { } finally { } }",
        ] {
            assert!(flagged(src).is_empty(), "{src}");
        }
    }
}
