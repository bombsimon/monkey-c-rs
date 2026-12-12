//! `needless-bool` - flag returning `true` or `false` from a condition, which can return the
//! condition itself.
//!
//! ```monkeyc
//! if (count > 0) {
//!     return true;
//! } else {
//!     return false;
//! }
//! // → return count > 0;
//!
//! var isEmpty = items.size() == 0 ? true : false;
//! // → var isEmpty = items.size() == 0;
//! ```
//!
//! The fix is safe when the condition is always a `Boolean`: a comparison, `instanceof`, `has`, or
//! `&&`, `||` and `!` over those. Any other `if` condition is flagged with an unsafe fix, since
//! Monkey C treats a non-null object as true and `return foo;` hands back the object rather than a
//! `Boolean`. Those are left alone when `true` and `false` are swapped, since the linter can't tell
//! what `!` does to a value without types, and in a ternary, which is how a value is turned into a
//! `Boolean` on purpose.
use monkey_c_parser::ast::{
    BinaryOperator, BlockStmt, ElseBranch, Expr, IfStmt, LiteralValue, Span, Stmt, UnaryOperator,
};

use crate::rules::bool_comparison::needs_parens_under_not;
use crate::snippet::quotable;
use crate::visit::LintContext;
use crate::{Diagnostic, Fix};

pub const RULE: &str = "needless-bool";

/// Checks every `if` in `stmts`, so the form without an `else` can see the `return` after it.
pub fn check_stmts(stmts: &[Stmt], ctx: &LintContext) -> Vec<Diagnostic> {
    let mut diagnostics = Vec::new();

    for (index, stmt) in stmts.iter().enumerate() {
        let Stmt::If(if_stmt) = stmt else {
            continue;
        };

        let Some(then_value) = returned_bool(&if_stmt.then_branch) else {
            continue;
        };

        let (else_value, end) = match &if_stmt.else_branch {
            Some(ElseBranch::Block(block)) => (returned_bool(block), block.span.end),
            Some(ElseBranch::If(_)) => continue,
            None => match stmts.get(index + 1) {
                Some(Stmt::Return(next)) => (bool_value(next.value.as_ref()), next.span.end),
                _ => continue,
            },
        };

        if else_value != Some(!then_value) {
            continue;
        }

        let span = Span {
            start: if_stmt.span.start,
            end,
        };

        diagnostics.extend(check_if(if_stmt, span, !then_value, ctx));
    }

    diagnostics
}

pub fn check_expr(expr: &Expr, ctx: &LintContext) -> Option<Diagnostic> {
    let Expr::Ternary(ternary) = expr else {
        return None;
    };

    let then_value = bool_literal(&ternary.then_expr)?;
    if bool_literal(&ternary.else_expr) != Some(!then_value) || !is_boolean(&ternary.condition) {
        return None;
    }

    let condition = &ternary.condition;
    let replacement = condition_text(condition, !then_value, ctx);
    let full = &ctx.source[ternary.span.start..ternary.span.end];
    let message = match (quotable(full), quotable(&replacement)) {
        (Some(full), Some(replacement)) => format!("`{full}` can be written as `{replacement}`"),
        _ => "this ternary returns `true` or `false` from its condition and can be just the \
              condition"
            .to_string(),
    };

    Some(Diagnostic {
        rule: RULE,
        message,
        span: ternary.span,
        fix: fix(ternary.span, condition.span(), replacement, ctx),
    })
}

/// `span` covers the `if` and whatever returns the other value, the `else` or the next `return`.
fn check_if(if_stmt: &IfStmt, span: Span, negate: bool, ctx: &LintContext) -> Option<Diagnostic> {
    let condition = &if_stmt.condition.inner;
    let boolean = is_boolean(condition);

    if negate && !boolean {
        return None;
    }

    let replacement = format!("return {};", condition_text(condition, negate, ctx));
    let fix = fix(span, condition.span(), replacement.clone(), ctx);

    Some(Diagnostic {
        rule: RULE,
        message: match quotable(&replacement) {
            Some(replacement) => format!(
                "this `if` returns a `Boolean` from its condition and can be `{replacement}`"
            ),
            None => "this `if` returns a `Boolean` from its condition and can return it directly"
                .to_string(),
        },
        span,
        fix: if boolean {
            fix
        } else {
            fix.map(Fix::into_unsafe)
        },
    })
}

/// Left out when a comment sits outside the condition, since the rewrite only keeps the condition.
fn fix(span: Span, condition: &Span, replacement: String, ctx: &LintContext) -> Option<Fix> {
    let before = &ctx.source[span.start..condition.start];
    let after = &ctx.source[condition.end..span.end];

    if has_comment(before) || has_comment(after) {
        return None;
    }

    Some(Fix::single(span, replacement))
}

/// Only called on code around the condition that holds no expressions besides `true` and `false`,
/// so no string can fool it.
fn has_comment(text: &str) -> bool {
    text.contains("//") || text.contains("/*")
}

fn condition_text(condition: &Expr, negate: bool, ctx: &LintContext) -> String {
    let span = condition.span();
    let text = ctx.source[span.start..span.end].trim();

    if !negate {
        text.to_string()
    } else if needs_parens_under_not(condition) {
        format!("!({text})")
    } else {
        format!("!{text}")
    }
}

/// The value of `block` when all it does is return `true` or `false`.
fn returned_bool(block: &BlockStmt) -> Option<bool> {
    let [Stmt::Return(return_stmt)] = block.stmts.as_slice() else {
        return None;
    };

    bool_value(return_stmt.value.as_ref())
}

fn bool_value(expr: Option<&Expr>) -> Option<bool> {
    bool_literal(expr?)
}

fn bool_literal(expr: &Expr) -> Option<bool> {
    match expr {
        Expr::Lit(lit) => match lit.value {
            LiteralValue::Boolean(value) => Some(value),
            _ => None,
        },
        _ => None,
    }
}

/// Whether `expr` is always a `Boolean`. `&&` and `||` return one of their operands, so they only
/// count when both are.
fn is_boolean(expr: &Expr) -> bool {
    match expr {
        Expr::Paren(paren) => is_boolean(&paren.inner),
        Expr::Unary(unary) => unary.operator == UnaryOperator::Not && is_boolean(&unary.operand),
        Expr::Binary(binary) => match binary.operator {
            BinaryOperator::Eq
            | BinaryOperator::NotEq
            | BinaryOperator::Lt
            | BinaryOperator::LtEq
            | BinaryOperator::Gt
            | BinaryOperator::GtEq
            | BinaryOperator::InstanceOf
            | BinaryOperator::Has => true,
            BinaryOperator::And
            | BinaryOperator::AndKeyword
            | BinaryOperator::Or
            | BinaryOperator::OrKeyword => is_boolean(&binary.left) && is_boolean(&binary.right),
            _ => false,
        },
        Expr::Lit(_) => bool_literal(expr).is_some(),
        _ => false,
    }
}

#[cfg(test)]
mod tests {
    use super::RULE;
    use crate::test_support::{fix_rules, lint_rules};

    fn fixed_body(body: &str) -> String {
        let src = format!("function f() {{ {body} }}");
        let fixed = fix_rules(&src, &[RULE]);

        fixed
            .strip_prefix("function f() { ")
            .and_then(|rest| rest.strip_suffix(" }"))
            .expect("wrapper kept")
            .to_string()
    }

    #[test]
    fn returns_a_boolean_condition() {
        for (body, expected) in [
            (
                "if (count > 0) { return true; } else { return false; }",
                "return count > 0;",
            ),
            (
                "if (count > 0) { return false; } else { return true; }",
                "return !(count > 0);",
            ),
            (
                "if (count > 0) { return true; } return false;",
                "return count > 0;",
            ),
            (
                "if (obj instanceof Lang.String) { return true; } return false;",
                "return obj instanceof Lang.String;",
            ),
            (
                "if (obj has :foo) { return false; } return true;",
                "return !(obj has :foo);",
            ),
            (
                "if (a > 0 && (b < 1 || !(c == d))) { return true; } return false;",
                "return a > 0 && (b < 1 || !(c == d));",
            ),
            (
                "if ((a == b)) { return false; } return true;",
                "return !(a == b);",
            ),
            (
                "g(); if (a == b) { return true; } return false;",
                "g(); return a == b;",
            ),
        ] {
            assert_eq!(fixed_body(body), expected, "{body}");
        }
    }

    #[test]
    fn quotes_short_code_in_the_message() {
        let findings = lint_rules("function f() { return a > b ? true : false; }", &[RULE]);

        assert_eq!(
            findings[0].message,
            "`a > b ? true : false` can be written as `a > b`"
        );
    }

    #[test]
    fn leaves_code_over_several_lines_out_of_the_message() {
        let src = "function f() {
    var ok = (elapsed >= 300 || elapsed < 0
        || count > 1000) ? true : false;
    return ok;
}
";
        let findings = lint_rules(src, &[RULE]);

        assert_eq!(
            findings[0].message,
            "this ternary returns `true` or `false` from its condition and can be just the \
             condition"
        );
        assert!(findings[0].fix.is_some());
    }

    #[test]
    fn rewrites_a_ternary() {
        for (body, expected) in [
            (
                "var isEmpty = items.size() == 0 ? true : false;",
                "var isEmpty = items.size() == 0;",
            ),
            ("x = a < b ? false : true;", "x = !(a < b);"),
            (
                "return c ? d : a == b ? true : false;",
                "return c ? d : a == b;",
            ),
        ] {
            assert_eq!(fixed_body(body), expected, "{body}");
        }
    }

    #[test]
    fn marks_the_fix_unsafe_for_other_conditions() {
        for (body, expected) in [
            ("if (foo) { return true; } return false;", "return foo;"),
            (
                "if (a && b) { return true; } else { return false; }",
                "return a && b;",
            ),
        ] {
            let src = format!("function f() {{ {body} }}");
            let findings = lint_rules(&src, &[RULE]);
            let fix = findings[0].fix.as_ref().expect("fix");

            assert_eq!(findings.len(), 1, "{body}");
            assert!(!fix.is_safe(), "{body}");
            assert_eq!(fix.edits[0].replacement, expected, "{body}");
        }

        let findings = lint_rules(
            "function f() { if (a == b) { return true; } return false; }",
            &[RULE],
        );

        assert!(findings[0].fix.as_ref().expect("fix").is_safe());
    }

    #[test]
    fn leaves_the_fix_out_when_a_comment_would_be_lost() {
        for body in [
            "if (a == b) { // why\n return true; } return false;",
            "if (a == b) { return true; } /* why */ return false;",
            "var x = a == b /* why */ ? true : false;",
        ] {
            let src = format!("function f() {{ {body} }}");
            let findings = lint_rules(&src, &[RULE]);

            assert_eq!(findings.len(), 1, "{body}");
            assert!(findings[0].fix.is_none(), "{body}");
        }

        assert_eq!(
            fixed_body("if (a /* why */ == b) { return true; } return false;"),
            "return a /* why */ == b;"
        );
    }

    #[test]
    fn leaves_other_shapes_alone() {
        for body in [
            // Without types, what `!` does to a value that isn't a `Boolean` is unknown.
            "if (foo) { return false; } return true;",
            "var x = foo ? true : false;",
            "var x = a && b ? true : false;",
            "var x = a == b ? true : true;",
            "var x = a == b ? 1 : 0;",
            "if (a == b) { return true; } else { return true; }",
            "if (a == b) { return true; }",
            "if (a == b) { return true; } g(); return false;",
            "if (a == b) { g(); return true; } return false;",
            "if (a == b) { return true; } else if (c) { return false; }",
            "if (a == b) { return true; } else if (c) { return false; } else { return true; }",
            "if (a == b) { return; } return false;",
            "if (a == b) { return true; } return x;",
        ] {
            let src = format!("function f() {{ {body} }}");

            assert!(lint_rules(&src, &[RULE]).is_empty(), "{body}");
        }
    }
}
