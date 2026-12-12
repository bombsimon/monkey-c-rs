//! `ifs-same-cond` - flag an `if`/`else if` chain where two arms test the same condition.
//!
//! ```monkeyc
//! if (a == b) {
//!     …
//! } else if (a == b) { // second arm can never run
//!     …
//! }
//! ```
//!
//! A repeated condition is almost always a copy-paste error: the later arm is unreachable because
//! the earlier one already matched.
//!
//! Conditions are compared structurally, so formatting differences don't hide a duplicate — `a ==
//! b` matches `a==b`. Conditions that aren't pure, like a call or `i++`, are ignored since two
//! structurally identical copies need not evaluate to the same value.
use monkey_c_parser::ast::{ElseBranch, Expr, IfStmt};

use crate::Diagnostic;
use crate::structural::{expr_eq, is_pure};
use crate::visit::LintContext;

pub const RULE: &str = "ifs-same-cond";

pub fn check_if_chain(head: &IfStmt, _ctx: &LintContext) -> Vec<Diagnostic> {
    let mut seen: Vec<&Expr> = Vec::new();
    let mut diags = Vec::new();

    let mut current = head;
    loop {
        let condition = &current.condition.inner;

        // A condition with side effects can give a different value each time, so a structural
        // match doesn't imply the same value.
        if is_pure(condition) {
            if seen.iter().any(|earlier| expr_eq(earlier, condition)) {
                diags.push(Diagnostic {
                    rule: RULE,
                    message:
                        "this `if` has the same condition as an earlier arm in the chain - likely a copy-paste error"
                            .to_string(),
                    span: *condition.span(),
                    fix: None,
                });
            } else {
                seen.push(condition);
            }
        }

        match &current.else_branch {
            Some(ElseBranch::If(inner)) => current = inner,
            _ => break,
        }
    }

    diags
}

#[cfg(test)]
mod tests {
    use super::RULE;
    use crate::test_support::lint_rules;

    fn findings(chain: &str) -> usize {
        lint_rules(&format!("function f() {{ {chain} }}"), &[RULE]).len()
    }

    #[test]
    fn flags_a_repeated_condition_in_a_chain() {
        for chain in [
            "if (a == b) { x(); } else if (a == b) { y(); }",
            "if (a == b) { x(); } else if (a==b) { y(); }",
            "if (a) { x(); } else if (b) { y(); } else if (a) { z(); }",
            "if (x as Boolean) { a(); } else if (x as Boolean) { b(); }",
            "if (a) { if (b) { x(); } else if (b) { y(); } }",
        ] {
            assert_eq!(findings(chain), 1, "{chain}");
        }

        assert_eq!(
            findings("if (a) { x(); } else if (a) { y(); } else if (a) { z(); }"),
            2
        );
    }

    #[test]
    fn allows_distinct_or_impure_conditions() {
        for chain in [
            "if (a == b) { x(); } else if (a == c) { y(); }",
            "if (x as Boolean) { a(); } else if (x as Number) { b(); }",
            "if (a == b) { x(); }",
            // Side effects may give a different result the second time.
            "if (foo()) { x(); } else if (foo()) { y(); }",
            "if (a && foo()) { x(); } else if (a && foo()) { y(); }",
            "if (new Foo()) { x(); } else if (new Foo()) { y(); }",
            "if (i++ > 0) { x(); } else if (i++ > 0) { y(); }",
            "if (--i > 0) { x(); } else if (--i > 0) { y(); }",
            "if ((i = next) > 0) { x(); } else if ((i = next) > 0) { y(); }",
            // Separate `if`s aren't a chain, since the first can fall through to the second.
            "if (a) { x(); } if (a) { y(); }",
        ] {
            assert_eq!(findings(chain), 0, "{chain}");
        }
    }
}
