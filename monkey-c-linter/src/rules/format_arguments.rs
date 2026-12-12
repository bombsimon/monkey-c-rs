//! `format-arguments` - flag a `format` call whose `$N$` placeholders don't match its arguments.
//!
//! ```monkeyc
//! Lang.format("$1$ of $2$", [steps]); // no argument for $2$, crashes
//! Lang.format("$1$", [steps, goal]); // goal is never used
//! ```
//!
//! A placeholder past the end of the array crashes with an `Array Out Of Bounds Error`, and the
//! compiler doesn't warn. An argument without a placeholder is silently dropped. Only a string
//! literal format with an array literal of arguments is checked, since anything else needs
//! evaluating. A bare `format` is skipped in a file that declares its own `format` function.
use std::collections::BTreeSet;

use monkey_c_parser::ast::{Ast, Binding, CallExpr, Expr, LiteralValue, Span};

use crate::Diagnostic;
use crate::structural::strip_parens;
use crate::traverse::{self, Node};
use crate::visit::LintContext;

pub const RULE: &str = "format-arguments";

/// Checks every call in the file at once, since whether a bare `format` is `Lang.format` depends
/// on the rest of the file.
pub fn check_document(nodes: &[Ast], _ctx: &LintContext) -> Vec<Diagnostic> {
    let bare_is_lang_format = !declares_format(nodes);
    let mut diags = Vec::new();

    visit_expressions(nodes, &mut |node| {
        if let Node::Expr(Expr::Call(call)) = node
            && is_lang_format(&call.callee, bare_is_lang_format)
        {
            diags.extend(check_call(call));
        }
    });

    diags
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

/// `Lang.format`, `Toybox.Lang.format`, or a bare `format` when nothing else in the file could be
/// meant by it.
fn is_lang_format(callee: &Expr, bare_is_lang_format: bool) -> bool {
    match strip_parens(callee) {
        Expr::Ident(ident) => bare_is_lang_format && ident.name == "format",
        Expr::Member(member) if member.property == "format" => match strip_parens(&member.object) {
            Expr::Ident(ident) => ident.name == "Lang",
            Expr::Member(module) => {
                module.property == "Lang"
                    && matches!(
                        strip_parens(&module.object),
                        Expr::Ident(ident) if ident.name == "Toybox"
                    )
            }
            _ => false,
        },
        _ => false,
    }
}

fn declares_format(nodes: &[Ast]) -> bool {
    nodes.iter().any(|node| match node {
        Ast::Function(function) => function.name.node == "format",
        Ast::Module(module) => declares_format(&module.body),
        Ast::Class(class) => declares_format(&class.body),
        _ => false,
    })
}

/// Calls `visit` for every node in function bodies and variable initializers.
fn visit_expressions<'a>(nodes: &'a [Ast], visit: &mut impl FnMut(Node<'a>)) {
    for node in nodes {
        match node {
            Ast::Function(function) => {
                if let Some(body) = &function.body {
                    traverse::stmts(&body.stmts, visit);
                }
            }
            Ast::Variable(decl) => initializers(&decl.bindings, visit),
            Ast::Const(decl) => initializers(&decl.bindings, visit),
            Ast::Module(module) => visit_expressions(&module.body, visit),
            Ast::Class(class) => visit_expressions(&class.body, visit),
            _ => {}
        }
    }
}

fn initializers<'a>(bindings: &'a [Binding], visit: &mut impl FnMut(Node<'a>)) {
    for initializer in bindings
        .iter()
        .filter_map(|binding| binding.initializer.as_ref())
    {
        traverse::expr(initializer, visit);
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
            r#"format("$2$", [a])"#,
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
    fn leaves_a_bare_format_when_the_file_declares_one() {
        let src = r#"
function format(pattern, values) { return pattern; }
function f() { format("$2$", [a]); Lang.format("$2$", [a]); }
"#;

        assert_eq!(lint_rules(src, &[RULE]).len(), 2);
    }
}
