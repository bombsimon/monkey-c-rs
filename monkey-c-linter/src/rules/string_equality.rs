//! `string-equality` — flag `==` / `!=` against a string literal, which compares by reference, so
//! `==` is never true for two Strings, even with the same text, and `!=` is always true.
//!
//! Examples:
//! - `a == "x"` → `"x".equals(a)`
//! - `"x" == a` → `"x".equals(a)`
//! - `a != "x"` → `!"x".equals(a)`
//!
//! The literal becomes the receiver since `"x".equals(null)` is false, while `a.equals("x")` crashes
//! when `a` is `null`. The fix is unsafe as it changes the result from always false, or always true
//! for `!=`, to comparing the text, even though that's the only thing the code could have meant.
use monkey_c_parser::ast::{BinaryOperator, Expr, LiteralValue};

use crate::snippet::quotable;
use crate::visit::LintContext;
use crate::{Diagnostic, Fix};

pub const RULE: &str = "string-equality";

pub fn check_expr(expr: &Expr, ctx: &LintContext) -> Option<Diagnostic> {
    let Expr::Binary(binary) = expr else {
        return None;
    };

    let (negate, outcome) = match binary.operator {
        BinaryOperator::Eq => (false, "never true"),
        BinaryOperator::NotEq => (true, "always true"),
        _ => return None,
    };

    // `null` is compared by reference on purpose, so `"x" == null` is left alone.
    if is_null(&binary.left) || is_null(&binary.right) {
        return None;
    }

    let (literal, operand) = if is_string_literal(&binary.left) {
        (binary.left.as_ref(), binary.right.as_ref())
    } else if is_string_literal(&binary.right) {
        (binary.right.as_ref(), binary.left.as_ref())
    } else {
        return None;
    };

    let literal_text = source_text(literal, ctx);
    let operand_text = source_text(operand, ctx);
    let negation = if negate { "!" } else { "" };
    let replacement = format!("{negation}{literal_text}.equals({operand_text})");
    let full = &ctx.source[binary.span.start..binary.span.end];
    let message = match (quotable(full), quotable(&replacement)) {
        (Some(full), Some(replacement)) => {
            format!("`{full}` compares a String by reference and is {outcome}, use `{replacement}`")
        }
        _ => format!(
            "this `{}` compares a String by reference and is {outcome}, use `equals()`",
            binary.operator.as_str()
        ),
    };

    Some(Diagnostic {
        rule: RULE,
        message,
        span: binary.span,
        fix: Some(Fix::single(binary.span, replacement).into_unsafe()),
    })
}

fn source_text<'a>(expr: &Expr, ctx: &LintContext<'a>) -> &'a str {
    let span = expr.span();

    ctx.source[span.start..span.end].trim()
}

fn is_string_literal(expr: &Expr) -> bool {
    matches!(expr, Expr::Lit(lit) if matches!(lit.value, LiteralValue::String(_)))
}

fn is_null(expr: &Expr) -> bool {
    matches!(expr, Expr::Lit(lit) if matches!(lit.value, LiteralValue::Null))
}

#[cfg(test)]
mod tests {
    use super::RULE;
    use crate::FixSafety;
    use crate::test_support::{fix_rules, lint_rules};

    #[test]
    fn rewrites_comparisons_with_a_string_literal() {
        for (expr, expected) in [
            (r#"mode == "stop""#, r#""stop".equals(mode)"#),
            (r#""stop" == mode"#, r#""stop".equals(mode)"#),
            (r#"mode != "stop""#, r#"!"stop".equals(mode)"#),
            (r#""stop" != mode"#, r#"!"stop".equals(mode)"#),
            (
                r#"value.toLower() != "true""#,
                r#"!"true".equals(value.toLower())"#,
            ),
            (r#"a + b == "ab""#, r#""ab".equals(a + b)"#),
            (r#""abc" == "abc""#, r#""abc".equals("abc")"#),
        ] {
            let src = format!("function f() {{ return {expr}; }}");
            let fixed = format!("function f() {{ return {expected}; }}");

            assert_eq!(fix_rules(&src, &[RULE]), fixed, "{expr}");
        }

        assert_eq!(
            fix_rules(
                r#"function f() { if (mode == "stop") { stop(); } }"#,
                &[RULE]
            ),
            r#"function f() { if ("stop".equals(mode)) { stop(); } }"#
        );
    }

    #[test]
    fn says_what_each_operator_always_gives() {
        for (expr, expected) in [
            (
                r#"a == "x""#,
                r#"`a == "x"` compares a String by reference and is never true, use `"x".equals(a)`"#,
            ),
            (
                r#"a != "x""#,
                r#"`a != "x"` compares a String by reference and is always true, use `!"x".equals(a)`"#,
            ),
        ] {
            let src = format!("function f() {{ return {expr}; }}");
            let findings = lint_rules(&src, &[RULE]);

            assert_eq!(findings[0].message, expected, "{expr}");
        }
    }

    #[test]
    fn marks_the_fix_unsafe() {
        let findings = lint_rules(r#"function f() { return a == "x"; }"#, &[RULE]);
        let fix = findings[0].fix.as_ref().expect("fix");

        assert_eq!(fix.safety, FixSafety::Unsafe);
    }

    #[test]
    fn ignores_other_comparisons() {
        for expr in [
            "a == b",
            r#"a == 'x'"#,
            r#""x" == null"#,
            r#"null != "x""#,
            r#"a < "x""#,
            "a == 1",
        ] {
            let src = format!("function f() {{ return {expr}; }}");

            assert!(lint_rules(&src, &[RULE]).is_empty(), "{expr}");
        }
    }

    #[test]
    fn ignores_switch_cases() {
        let src = r#"function f() { switch (mode) { case "stop": stop(); } }"#;

        assert!(lint_rules(src, &[RULE]).is_empty());
    }
}
