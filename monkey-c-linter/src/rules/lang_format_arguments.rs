//! `lang-format-arguments` - flag a `Lang.format` call whose `$N$` placeholders don't match its
//! arguments.
//!
//! ```monkeyc
//! Lang.format("$1$ of $2$", [steps]); // no argument for $2$, crashes
//! Lang.format("$1$", [steps, goal]); // goal is never used
//! ```
//!
//! A placeholder past the end of the array crashes with an `Array Out Of Bounds Error`, and the
//! compiler doesn't warn. An argument without a placeholder is silently dropped. Only a string
//! literal format with an array literal of arguments is checked, since anything else needs
//! evaluating.
//!
//! A bare `format(...)` is left alone. Neither `import` nor `using` brings `format` into scope on
//! its own, so a bare call is always some other function, possibly declared in another file.
use std::collections::BTreeSet;

use monkey_c_parser::ast::{CallExpr, Expr, LiteralValue, Span};

use crate::Diagnostic;
use crate::structural::strip_parens;
use crate::visit::LintContext;

pub const RULE: &str = "lang-format-arguments";

pub fn check_expr(expr: &Expr, _ctx: &LintContext) -> Vec<Diagnostic> {
    match expr {
        Expr::Call(call) if is_lang_format(&call.callee) => check_call(call),
        _ => Vec::new(),
    }
}

fn check_call(call: &CallExpr) -> Vec<Diagnostic> {
    let [format, arguments] = &call.args[..] else {
        return Vec::new();
    };

    let Expr::Lit(literal) = strip_parens(&format.value) else {
        return Vec::new();
    };

    let LiteralValue::String(text) = &literal.value else {
        return Vec::new();
    };

    let Expr::Array(array) = strip_parens(&arguments.value) else {
        return Vec::new();
    };

    let placeholders = placeholders(text);
    let count = array.entries.len();
    let mut diags = Vec::new();

    let missing: Vec<String> = placeholders
        .iter()
        .filter(|number| **number > count)
        .map(|number| format!("`${number}$`"))
        .collect();

    if !missing.is_empty() {
        let size = match count {
            0 => "is empty".to_string(),
            count => format!("only has {count}"),
        };

        diags.push(diagnostic(
            format!(
                "{} has no argument and crashes, the array {size}",
                missing.join(", ")
            ),
            literal.span,
        ));
    }

    for (index, entry) in array.entries.iter().enumerate() {
        let number = index + 1;

        if !placeholders.contains(&number) {
            diags.push(diagnostic(
                format!("argument {number} is never used, the format has no `${number}$`"),
                *entry.value.span(),
            ));
        }
    }

    diags
}

fn diagnostic(message: String, span: Span) -> Diagnostic {
    Diagnostic {
        rule: RULE,
        message,
        span,
        fix: None,
    }
}

/// The numbers of the `$N$` placeholders in `text`, counting from 1.
fn placeholders(text: &str) -> BTreeSet<usize> {
    let mut numbers = BTreeSet::new();
    let mut rest = text;

    while let Some(start) = rest.find('$') {
        let after = &rest[start + 1..];
        let digits = after.len() - after.trim_start_matches(|c: char| c.is_ascii_digit()).len();

        if digits > 0
            && after[digits..].starts_with('$')
            && let Ok(number) = after[..digits].parse()
        {
            numbers.insert(number);
            rest = &after[digits + 1..];
        } else {
            rest = after;
        }
    }

    numbers
}

/// `Lang.format` or `Toybox.Lang.format`.
fn is_lang_format(callee: &Expr) -> bool {
    let Expr::Member(member) = strip_parens(callee) else {
        return false;
    };

    if member.property != "format" {
        return false;
    }

    match strip_parens(&member.object) {
        Expr::Ident(ident) => ident.name == "Lang",
        Expr::Member(module) => {
            module.property == "Lang"
                && matches!(strip_parens(&module.object), Expr::Ident(ident) if ident.name == "Toybox")
        }
        _ => false,
    }
}

#[cfg(test)]
mod tests {
    use super::RULE;
    use crate::test_support::lint_rules;

    /// The message of each finding when `call` is in a function body.
    fn messages(call: &str) -> Vec<String> {
        lint_rules(&format!("function f() {{ {call}; }}"), &[RULE])
            .into_iter()
            .map(|finding| finding.message)
            .collect()
    }

    #[test]
    fn flags_a_placeholder_without_an_argument() {
        assert_eq!(
            messages(r#"Lang.format("$1$ of $2$", [steps])"#),
            ["`$2$` has no argument and crashes, the array only has 1"]
        );
        assert_eq!(
            messages(r#"Lang.format("$3$ $4$", [a, b, c])"#),
            [
                "`$4$` has no argument and crashes, the array only has 3",
                "argument 1 is never used, the format has no `$1$`",
                "argument 2 is never used, the format has no `$2$`",
            ]
        );
    }

    #[test]
    fn flags_an_argument_without_a_placeholder() {
        let src = r#"function f() { Lang.format("$1$", [steps, goal]); }"#;
        let findings = lint_rules(src, &[RULE]);

        assert_eq!(findings.len(), 1);
        assert_eq!(
            findings[0].message,
            "argument 2 is never used, the format has no `$2$`"
        );
        assert_eq!(&src[findings[0].span.start..findings[0].span.end], "goal");
    }

    #[test]
    fn flags_an_empty_array() {
        assert_eq!(
            messages(r#"Lang.format("$1$", [])"#),
            ["`$1$` has no argument and crashes, the array is empty"]
        );
    }

    #[test]
    fn checks_every_way_to_name_format() {
        for call in [
            r#"Lang.format("$2$", [a])"#,
            r#"Toybox.Lang.format("$2$", [a])"#,
            r#"var s = Lang.format("$2$", [a])"#,
            r#"g(Lang.format("$2$", [a]))"#,
        ] {
            assert_eq!(messages(call).len(), 2, "{call}");
        }
    }

    #[test]
    fn checks_member_initializers() {
        let src = r#"class A { var label = Lang.format("$2$", [a]); }"#;

        assert_eq!(lint_rules(src, &[RULE]).len(), 2);
    }

    #[test]
    fn leaves_matching_and_unknown_calls_alone() {
        for call in [
            r#"Lang.format("$1$ of $2$", [steps, goal])"#,
            r#"Lang.format("$2$ then $1$ and $1$", [a, b])"#,
            r#"Lang.format("no placeholders, $ and $x$", [])"#,
            r#"Lang.format("100$", [])"#,
            // Not literals, so they need evaluating.
            r#"Lang.format(pattern, [a])"#,
            r#"Lang.format("$2$", values)"#,
            // Some other `format`.
            r#"value.format("%d")"#,
            r#"Other.format("$2$", [a])"#,
        ] {
            assert!(messages(call).is_empty(), "{call}");
        }
    }

    #[test]
    fn leaves_a_bare_format_alone() {
        for src in [
            r#"function f() { format("$2$", [a]); }"#,
            r#"function format(pattern, values) { return pattern; }
function f() { format("%d", [a]); }"#,
        ] {
            assert!(lint_rules(src, &[RULE]).is_empty(), "{src}");
        }
    }
}
