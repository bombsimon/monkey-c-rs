//! `naming-convention` — flag identifiers that don't follow Garmin's
//! Monkey C [coding conventions][conventions]:
//!
//! - **Modules / Classes**: `PascalCase` — first letter uppercase.
//! - **Functions / parameters**: `camelCase` — first letter lowercase.
//! - **Public class members**: `camelCase`.
//! - **Private / protected / hidden class members**: `_camelCase` —
//!   underscore prefix followed by `camelCase`.
//! - **Module-scope variables** (top-level or inside `module { … }`):
//!   `camelCase`.
//! - **Local variables** (`var` inside a function body or a `for`-loop
//!   init): `camelCase`.
//! - **Enum variants**: `SCREAMING_SNAKE_CASE`. Every variant in one
//!   enum must share a `<PREFIX>_` so call sites read as
//!   `Color.COLOR_RED` rather than `Color.RED`.
//!
//! Off by default, since most projects pick their own names and would get a finding on almost
//! every declaration.
//!
//! [conventions]: https://developer.garmin.com/connect-iq/monkey-c/coding-conventions/
use convert_case::{Case, Casing};
use monkey_c_parser::ast::{
    Binding, ClassDecl, EnumDecl, FunctionDecl, ModuleDecl, Span, VarDecl, Visibility,
};

use crate::Diagnostic;
use crate::visit::LintContext;

pub const RULE: &str = "naming-convention";

pub fn check_class(class: &ClassDecl, _ctx: &LintContext) -> Option<Diagnostic> {
    pascal(
        &class.name.node,
        header_span(class.span, class.brace_start),
        "class",
    )
}

pub fn check_module(module: &ModuleDecl, _ctx: &LintContext) -> Option<Diagnostic> {
    pascal(
        &module.name.node,
        header_span(module.span, module.brace_start),
        "module",
    )
}

pub fn check_function(function: &FunctionDecl, _ctx: &LintContext) -> Vec<Diagnostic> {
    let name = camel(
        &function.name.node,
        header_span(function.span, function.parameters.open),
        "function",
    );
    let parameters =
        function.parameters.inner.iter().filter_map(|parameter| {
            camel(&parameter.name.node, parameter.span, "function parameter")
        });

    name.into_iter().chain(parameters).collect()
}

/// Checks the names of a `var`, which is a local, a class member or a module variable depending on
/// where it's declared.
pub fn check_var_decl(decl: &VarDecl, ctx: &LintContext) -> Vec<Diagnostic> {
    let private = is_non_public(decl.modifiers.visibility());
    let check = |binding: &Binding| match (ctx.function, ctx.class) {
        (Some(_), _) => camel(&binding.name.node, binding.span, "local variable"),
        (None, Some(_)) if private => {
            underscore_camel(&binding.name.node, binding.span, "private class member")
        }
        (None, Some(_)) => camel(&binding.name.node, binding.span, "public class member"),
        (None, None) => camel(&binding.name.node, binding.span, "module variable"),
    };

    decl.bindings.iter().filter_map(check).collect()
}

pub fn check_enum(e: &EnumDecl, _ctx: &LintContext) -> Vec<Diagnostic> {
    let mut diags = Vec::new();

    let mut all_screaming = true;
    for v in &e.variants {
        if !is_screaming_snake(&v.name) {
            let suggested = v.name.to_case(Case::UpperSnake);
            diags.push(Diagnostic {
                rule: RULE,
                message: format!(
                    "enum variant `{}` should be SCREAMING_SNAKE_CASE, e.g. `{suggested}`",
                    v.name
                ),
                span: v.span,
                fix: None,
            });
            all_screaming = false;
        }
    }

    // Common-prefix check only makes sense when there are at least two
    // variants and they each already pass the SCREAMING_SNAKE check — a
    // malformed variant would dominate any prefix comparison.
    if e.variants.len() < 2 || !all_screaming {
        return diags;
    }

    let Some(prefix_end) = e.variants[0].name.find('_') else {
        diags.push(Diagnostic {
            rule: RULE,
            message: "enum variants should share a common `<PREFIX>_` prefix".into(),
            span: e.span,
            fix: None,
        });

        return diags;
    };

    let prefix = &e.variants[0].name[..=prefix_end];
    if !e.variants.iter().all(|v| v.name.starts_with(prefix)) {
        diags.push(Diagnostic {
            rule: RULE,
            message: format!("enum variants should all share the same `{prefix}` prefix"),
            span: e.span,
            fix: None,
        });
    }

    diags
}

fn pascal(name: &str, span: Span, label: &str) -> Option<Diagnostic> {
    if is_pascal(name) {
        return None;
    }

    let suggested = name.to_case(Case::Pascal);

    Some(Diagnostic {
        rule: RULE,
        message: format!("{label} `{name}` should be PascalCase, e.g. `{suggested}`"),
        span,
        fix: None,
    })
}

fn camel(name: &str, span: Span, label: &str) -> Option<Diagnostic> {
    if is_camel(name) {
        return None;
    }

    let suggested = name.trim_start_matches('_').to_case(Case::Camel);

    Some(Diagnostic {
        rule: RULE,
        message: format!("{label} `{name}` should be camelCase, e.g. `{suggested}`"),
        span,
        fix: None,
    })
}

fn underscore_camel(name: &str, span: Span, label: &str) -> Option<Diagnostic> {
    if is_underscore_camel(name) {
        return None;
    }

    let suggested = format!("_{}", name.trim_start_matches('_').to_case(Case::Camel));

    Some(Diagnostic {
        rule: RULE,
        message: format!("{label} `{name}` should be `_camelCase`, e.g. `{suggested}`"),
        span,
        fix: None,
    })
}

fn is_pascal(name: &str) -> bool {
    let mut chars = name.chars();
    chars.next().is_some_and(|c| c.is_ascii_uppercase()) && chars.all(|c| c.is_ascii_alphanumeric())
}

fn is_camel(name: &str) -> bool {
    let mut chars = name.chars();
    chars.next().is_some_and(|c| c.is_ascii_lowercase()) && chars.all(|c| c.is_ascii_alphanumeric())
}

fn is_underscore_camel(name: &str) -> bool {
    name.starts_with('_') && is_camel(&name[1..])
}

fn is_screaming_snake(name: &str) -> bool {
    let mut chars = name.chars();
    let Some(first) = chars.next() else {
        return false;
    };

    first.is_ascii_uppercase()
        && chars.all(|c| c.is_ascii_uppercase() || c.is_ascii_digit() || c == '_')
}

fn is_non_public(vis: Option<&Visibility>) -> bool {
    matches!(
        vis,
        Some(Visibility::Private | Visibility::Protected | Visibility::Hidden)
    )
}

/// Span covering the declaration header (from the keyword to just before
/// the opening brace), used to anchor a diagnostic on the name itself
/// rather than the whole body.
fn header_span(span: Span, brace_start: usize) -> Span {
    Span {
        start: span.start,
        end: brace_start,
    }
}

#[cfg(test)]
mod tests {
    use super::RULE;
    use crate::Diagnostic;
    use crate::test_support::lint_rules;

    fn rule_diags(src: &str) -> Vec<Diagnostic> {
        lint_rules(src, &[RULE])
    }

    #[test]
    fn allows_conventional_names() {
        for src in [
            "class MyClass {}",
            "module MyModule { var myVar = 1; }",
            "function myFunction(myArg as Number) {}",
            "var myVar = 1;",
            "class Foo { var myField; public var otherField; }",
            "class Foo { private var _a; protected var _b; hidden var _c; }",
            "function f() { var myTotal = 0; for (var i = 0; i < 1; i += 1) {} }",
            "enum Color { COLOR_RED, COLOR_GREEN }",
            "enum { LONELY }",
            // Constants are left alone, since SDK code writes them in SCREAMING_SNAKE_CASE.
            "const myConst = 1; class Foo { private const SOME_CONST = 1; }",
        ] {
            assert!(rule_diags(src).is_empty(), "{src}");
        }
    }

    #[test]
    fn flags_unconventional_names() {
        for (src, expected) in [
            ("class myClass {}", "PascalCase"),
            ("module myModule {}", "PascalCase"),
            ("function MyFunction() {}", "camelCase"),
            ("function my_function() {}", "camelCase"),
            ("function f(MyArg as Number) {}", "camelCase"),
            ("var MyVar = 1;", "camelCase"),
            // The `_` prefix is for private class members.
            ("var _myVar = 1;", "camelCase"),
            ("class Foo { var MyField; }", "camelCase"),
            ("class Foo { public var _myField; }", "camelCase"),
            ("class Foo { private var myField; }", "_camelCase"),
            ("class Foo { private var _MyField; }", "_camelCase"),
            ("class Foo { private var mValue; }", "_camelCase"),
            ("function f() { var _myTotal = 0; }", "local variable"),
            (
                "function f() { if (true) { var MyTotal = 0; } }",
                "local variable",
            ),
            (
                "function f() { for (var Index = 0; Index < 1; Index += 1) {} }",
                "local variable",
            ),
            ("enum { firstThing, SECOND_THING }", "SCREAMING_SNAKE_CASE"),
            ("enum { FIRST, SECOND }", "prefix"),
            ("enum { COLOR_RED, FIELD_BAR }", "COLOR_"),
        ] {
            let diags = rule_diags(src);
            assert_eq!(diags.len(), 1, "{src}");
            assert!(
                diags[0].message.contains(expected),
                "{src}: {}",
                diags[0].message
            );
        }
    }

    #[test]
    fn flags_every_binding_of_a_declaration() {
        assert_eq!(
            rule_diags("function f() { var MyA = 1, MyB = 2; }").len(),
            2
        );
    }
}
