//! `negated-comparison` — flag `!` applied to a parenthesized `==` or `!=`, which reads more
//! directly as the opposite comparison.
//!
//! Examples:
//! - `!(a == b)` → `a != b`
//! - `!(a != b)` → `a == b`
//!
//! Orderings like `!(a < b)` are left alone, since `a >= b` isn't the same when either side is
//! `NaN`. The parentheses are kept when the surrounding expression binds as tight as `==`, so
//! `x == !(a == b)` becomes `x == (a != b)` rather than regrouping.
use monkey_c_parser::ast::{BinaryExpr, BinaryOperator, Expr, Span, UnaryOperator};

use crate::snippet::quotable;
use crate::visit::LintContext;
use crate::{Diagnostic, Edit, Fix};

pub const RULE: &str = "negated-comparison";

/// `parent` is the expression `expr` is a direct operand of, used to tell if the parentheses
/// can go.
pub fn check_expr(expr: &Expr, parent: Option<&Expr>, ctx: &LintContext) -> Option<Diagnostic> {
    let Expr::Unary(unary) = expr else {
        return None;
    };

    if unary.operator != UnaryOperator::Not {
        return None;
    }

    let Expr::Paren(paren) = unary.operand.as_ref() else {
        return None;
    };

    let Expr::Binary(binary) = paren.inner.as_ref() else {
        return None;
    };

    let flipped = match binary.operator {
        BinaryOperator::Eq => BinaryOperator::NotEq,
        BinaryOperator::NotEq => BinaryOperator::Eq,
        _ => return None,
    };

    let left = source_text(&binary.left, ctx);
    let right = source_text(&binary.right, ctx);
    let suggestion = format!("{left} {} {right}", flipped.as_str());
    let full = &ctx.source[unary.span.start..unary.span.end];
    let message = match (quotable(full), quotable(&suggestion)) {
        (Some(full), Some(suggestion)) => format!("`{full}` can be written as `{suggestion}`"),
        _ => format!(
            "this negated `{}` can be written as `{}`",
            binary.operator.as_str(),
            flipped.as_str()
        ),
    };

    Some(Diagnostic {
        rule: RULE,
        message,
        span: unary.span,
        fix: fix(unary.span, paren.span, binary, flipped, parent, ctx),
    })
}

/// Edits only the `!`, the parentheses and the operator, so comments inside the comparison
/// survive. Left out when a comment sits between the `!` and the `(`, since it would be lost.
fn fix(
    unary_span: Span,
    paren_span: Span,
    binary: &BinaryExpr,
    flipped: BinaryOperator,
    parent: Option<&Expr>,
    ctx: &LintContext,
) -> Option<Fix> {
    let gap = &ctx.source[unary_span.start + 1..paren_span.start];
    if gap.contains("//") || gap.contains("/*") {
        return None;
    }

    let operator = Edit {
        span: Span {
            start: binary.op_pos,
            end: binary.op_pos + binary.operator.as_str().len(),
        },
        replacement: flipped.as_str().to_string(),
    };

    if needs_parens(parent) {
        let bang = Edit {
            span: Span {
                start: unary_span.start,
                end: paren_span.start,
            },
            replacement: String::new(),
        };

        return Some(Fix::new(vec![bang, operator]));
    }

    let open = Edit {
        span: Span {
            start: unary_span.start,
            end: paren_span.start + 1,
        },
        replacement: String::new(),
    };
    let close = Edit {
        span: Span {
            start: paren_span.end - 1,
            end: paren_span.end,
        },
        replacement: String::new(),
    };

    Some(Fix::new(vec![open, operator, close]))
}

/// Without parentheses the comparison would regroup under an operator that binds as tight as
/// `==`, like `x == a != b`, or under another unary, like `!a != b`.
fn needs_parens(parent: Option<&Expr>) -> bool {
    match parent {
        Some(Expr::Binary(binary)) => {
            binary.operator.precedence() >= BinaryOperator::Eq.precedence()
        }
        Some(Expr::Unary(_) | Expr::TypeCast(_)) => true,
        _ => false,
    }
}

fn source_text<'a>(expr: &Expr, ctx: &LintContext<'a>) -> &'a str {
    let span = expr.span();

    ctx.source[span.start..span.end].trim()
}

#[cfg(test)]
mod tests {
    use super::RULE;
    use crate::test_support::{fix_rules, lint_rules};

    #[test]
    fn flips_negated_equality() {
        for (expr, expected) in [
            ("!(a == b)", "a != b"),
            ("!(a != b)", "a == b"),
            ("! (a == b)", "a != b"),
            ("!(getState() == STATE_IDLE)", "getState() != STATE_IDLE"),
            ("!(a + 1 == b)", "a + 1 != b"),
            ("!(a == b) && c", "a != b && c"),
            ("c || !(a == b)", "c || a != b"),
            ("!(a == b) ? x : y", "a != b ? x : y"),
        ] {
            let src = format!("function f() {{ return {expr}; }}");
            let fixed = format!("function f() {{ return {expected}; }}");

            assert_eq!(fix_rules(&src, &[RULE]), fixed, "{expr}");
        }

        assert_eq!(
            fix_rules(
                "function f() { if (!(state == STATE_IDLE)) { stop(); } }",
                &[RULE]
            ),
            "function f() { if (state != STATE_IDLE) { stop(); } }"
        );
    }

    #[test]
    fn keeps_parens_when_the_comparison_would_regroup() {
        for (expr, expected) in [
            ("x == !(a == b)", "x == (a != b)"),
            ("!(a == b) != x", "(a != b) != x"),
            ("x + !(a == b)", "x + (a != b)"),
            ("!!(a == b)", "!(a != b)"),
        ] {
            let src = format!("function f() {{ return {expr}; }}");
            let fixed = format!("function f() {{ return {expected}; }}");

            assert_eq!(fix_rules(&src, &[RULE]), fixed, "{expr}");
        }
    }

    #[test]
    fn keeps_comments_inside_the_comparison() {
        assert_eq!(
            fix_rules("function f() { return !(a /* why */ == b); }", &[RULE]),
            "function f() { return a /* why */ != b; }"
        );
    }

    #[test]
    fn reports_without_fix_when_a_comment_follows_the_bang() {
        let findings = lint_rules("function f() { return ! /* why */ (a == b); }", &[RULE]);

        assert_eq!(findings.len(), 1);
        assert!(findings[0].fix.is_none());
    }

    #[test]
    fn ignores_other_negations() {
        for expr in [
            "!(a < b)",
            "!(a >= b)",
            "!(a && b)",
            "!a",
            "!((a == b))",
            "-(a == b)",
            "a != b",
        ] {
            let src = format!("function f() {{ return {expr}; }}");

            assert!(lint_rules(&src, &[RULE]).is_empty(), "{expr}");
        }
    }
}
