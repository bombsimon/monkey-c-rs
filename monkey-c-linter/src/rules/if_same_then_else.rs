//! `if-same-then-else` - flag an `if`/`else` or ternary whose branches do the same thing.
//!
//! ```monkeyc
//! var color = isAlert ? Graphics.COLOR_WHITE : Graphics.COLOR_WHITE; // meant RED?
//!
//! if (dc.getHeight() == 148) {
//!     drawBluetooth(dc, 140, 4);
//! } else {
//!     drawBluetooth(dc, 140, 4); // same as above
//! }
//! ```
//!
//! When both branches are the same the condition doesn't matter, which is usually a copy-paste
//! error where one branch was meant to differ. Branches are compared structurally, so comments and
//! formatting don't hide a match. `switch` arms are left alone since they're often grouped on
//! purpose.
use monkey_c_parser::ast::{BlockStmt, ElseBranch, Expr, IfStmt};

use crate::Diagnostic;
use crate::structural::{expr_eq, stmts_eq};
use crate::visit::LintContext;

pub const RULE: &str = "if-same-then-else";

/// Checks the whole chain at once, so it's only called with the head of an `if` chain.
pub fn check_if(head: &IfStmt, _ctx: &LintContext) -> Vec<Diagnostic> {
    let mut branches: Vec<&BlockStmt> = Vec::new();
    let mut current = head;

    loop {
        branches.push(&current.then_branch);

        match &current.else_branch {
            Some(ElseBranch::If(inner)) => current = inner,
            Some(ElseBranch::Block(block)) => {
                branches.push(block);
                break;
            }
            None => break,
        }
    }

    branches
        .windows(2)
        // Empty branches are usually placeholders, and two of them trivially match.
        .filter(|pair| !pair[1].stmts.is_empty() && stmts_eq(&pair[0].stmts, &pair[1].stmts))
        .map(|pair| Diagnostic {
            rule: RULE,
            message:
                "this branch has the same body as the one before it - likely a copy-paste error"
                    .to_string(),
            span: pair[1].span,
            fix: None,
        })
        .collect()
}

pub fn check_expr(expr: &Expr, _ctx: &LintContext) -> Vec<Diagnostic> {
    let Expr::Ternary(ternary) = expr else {
        return Vec::new();
    };

    if !expr_eq(&ternary.then_expr, &ternary.else_expr) {
        return Vec::new();
    }

    vec![Diagnostic {
        rule: RULE,
        message: "both branches of this ternary are the same - likely a copy-paste error"
            .to_string(),
        span: *expr.span(),
        fix: None,
    }]
}

#[cfg(test)]
mod tests {
    use super::RULE;
    use crate::test_support::lint_rules;

    fn findings(body: &str) -> usize {
        lint_rules(&format!("function f() {{ {body} }}"), &[RULE]).len()
    }

    #[test]
    fn flags_an_if_and_else_with_the_same_body() {
        for body in [
            "if (a) { x(); } else { x(); }",
            "if (a) { x(1,2); } else { x( 1, 2 ); }",
            "if (a) { x(); // one\n } else { /* two */ x(); }",
            "if (a) { var y = 1; y++; } else { var y = 1; y++; }",
            "if (a) { return; } else { return; }",
            "if (a) { if (b) { x(); } else { y(); } } else { if (b) { x(); } else { y(); } }",
            "if (a) { for (var i = 0; i < n; i++) { x(i); } } else { for (var i = 0; i < n; i++) { x(i); } }",
            "if (a) { switch (v) { case 1: x(); break; default: y(); } } else { switch (v) { case 1: x(); break; default: y(); } }",
            "if (a) { try { x(); } catch (e instanceof Lang.Exception) { y(); } } else { try { x(); } catch (e instanceof Lang.Exception) { y(); } }",
        ] {
            assert_eq!(findings(body), 1, "{body}");
        }
    }

    #[test]
    fn flags_adjacent_branches_in_a_chain() {
        for body in [
            "if (a) { x(); } else if (b) { x(); }",
            "if (a) { x(); } else if (b) { y(); } else { y(); }",
            "if (a) { y(); } else if (b) { x(); } else if (c) { x(); } else { z(); }",
        ] {
            assert_eq!(findings(body), 1, "{body}");
        }

        assert_eq!(
            findings("if (a) { x(); } else if (b) { x(); } else { x(); }"),
            2
        );
    }

    #[test]
    fn flags_a_ternary_with_the_same_branches() {
        for body in [
            "var c = a ? 1 : 1;",
            "var c = a ? Graphics.COLOR_WHITE : Graphics.COLOR_WHITE;",
            "var c = a ? foo() : foo();",
            "x(a ? b : (c ? d : d));",
        ] {
            assert_eq!(findings(body), 1, "{body}");
        }
    }

    #[test]
    fn allows_branches_that_differ() {
        for body in [
            "if (a) { x(); } else { y(); }",
            "if (a) { x(1); } else { x(2); }",
            "if (a) { x(); }",
            "if (a) { x(); x(); } else { x(); }",
            // Not next to each other, so the branch in between still decides what runs.
            "if (a) { x(); } else if (b) { y(); } else { x(); }",
            // Separate `if`s aren't a chain.
            "if (a) { x(); } if (b) { x(); }",
            "if (a) { var y = 1; } else { var z = 1; }",
            "if (a) { for (var i = 0; i < n; i++) { x(i); } } else { for (var i = 0; i < m; i++) { x(i); } }",
            "var c = a ? 1 : 2;",
            "var c = a ? b : b.c;",
        ] {
            assert_eq!(findings(body), 0, "{body}");
        }
    }

    #[test]
    fn allows_empty_branches() {
        for body in [
            "if (a) { } else { }",
            "if (a) { // TODO\n } else { // TODO\n }",
            "if (a) { x(); } else if (b) { } else { }",
        ] {
            assert_eq!(findings(body), 0, "{body}");
        }
    }

    #[test]
    fn allows_switch_arms_with_the_same_body() {
        assert_eq!(
            findings("switch (v) { case 1: x(); break; case 2: x(); break; }"),
            0
        );
    }
}
