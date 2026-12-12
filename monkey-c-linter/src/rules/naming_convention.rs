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
use monkey_c_parser::ast::{EnumDecl, ModuleDecl, Span, VarDecl, Visibility};

use crate::Diagnostic;
use crate::class_members::ClassMembers;
use crate::function_locals::FunctionLocals;
use crate::visit::{LintContext, Scope};

pub const RULE: &str = "naming-convention";

/// A finding for a name and its span when the name breaks a convention, labelled by what it names.
type Requirement = fn(&str, Span, &str) -> Option<Diagnostic>;

pub fn check_class(class: &ClassMembers, _ctx: &LintContext) -> Option<Diagnostic> {
    let class = class.decl;
    require_pascal(&class.name.node, class.header_span(), "class")
}

pub fn check_module(module: &ModuleDecl, _ctx: &LintContext) -> Option<Diagnostic> {
    require_pascal(&module.name.node, module.header_span(), "module")
}

pub fn check_function(function: &FunctionLocals, _ctx: &LintContext) -> Vec<Diagnostic> {
    let function = function.decl;
    let name = require_camel(&function.name.node, function.header_span(), "function");
    let parameters = function.parameters.inner.iter().filter_map(|parameter| {
        require_camel(&parameter.name.node, parameter.span, "function parameter")
    });

    name.into_iter().chain(parameters).collect()
}

/// Checks the names of a `var`, which is a local, a class member or a module variable depending on
/// where it's declared.
pub fn check_var_decl(decl: &VarDecl, ctx: &LintContext) -> Vec<Diagnostic> {
    let private = is_non_public(decl.modifiers.visibility());
    let (require, label): (Requirement, &str) = match ctx.scope {
        Scope::Function { .. } => (require_camel, "local variable"),
        Scope::Class(_) if private => (require_underscore_camel, "private class member"),
        Scope::Class(_) => (require_camel, "public class member"),
        Scope::Module => (require_camel, "module variable"),
    };

    decl.bindings
        .iter()
        .filter_map(|binding| require(&binding.name.node, binding.span, label))
        .collect()
}

pub fn check_enum(enum_decl: &EnumDecl, _ctx: &LintContext) -> Vec<Diagnostic> {
    let variants: Vec<Diagnostic> = enum_decl
        .variants
        .iter()
        .filter_map(|variant| require_screaming_snake(&variant.name, variant.span))
        .collect();

    // A misnamed variant would make the prefix comparison meaningless.
    if !variants.is_empty() {
        return variants;
    }

    common_prefix(enum_decl).into_iter().collect()
}

/// Flags an enum whose variants don't all start with the first variant's `PREFIX_`.
fn common_prefix(enum_decl: &EnumDecl) -> Option<Diagnostic> {
    let [first, _, ..] = enum_decl.variants.items.as_slice() else {
        return None;
    };

    let Some(prefix_end) = first.name.find('_') else {
        return Some(Diagnostic::new(
            RULE,
            "enum variants should share a common prefix ending in `_`",
            enum_decl.span,
        ));
    };

    let prefix = &first.name[..=prefix_end];
    if enum_decl
        .variants
        .iter()
        .all(|variant| variant.name.starts_with(prefix))
    {
        return None;
    }

    Some(Diagnostic::new(
        RULE,
        format!("enum variants should share a common prefix, like `{prefix}`"),
        enum_decl.span,
    ))
}

fn require_screaming_snake(name: &str, span: Span) -> Option<Diagnostic> {
    if is_screaming_snake(name) {
        return None;
    }

    let suggested = name.to_case(Case::UpperSnake);

    Some(Diagnostic::new(
        RULE,
        format!("enum variant `{name}` should be SCREAMING_SNAKE_CASE, like `{suggested}`"),
        span,
    ))
}

fn require_pascal(name: &str, span: Span, label: &str) -> Option<Diagnostic> {
    if is_pascal(name) {
        return None;
    }

    let suggested = name.to_case(Case::Pascal);

    Some(Diagnostic::new(
        RULE,
        format!("{label} `{name}` should be PascalCase, like `{suggested}`"),
        span,
    ))
}

fn require_camel(name: &str, span: Span, label: &str) -> Option<Diagnostic> {
    if is_camel(name) {
        return None;
    }

    let suggested = name.trim_start_matches('_').to_case(Case::Camel);

    Some(Diagnostic::new(
        RULE,
        format!("{label} `{name}` should be camelCase, like `{suggested}`"),
        span,
    ))
}

fn require_underscore_camel(name: &str, span: Span, label: &str) -> Option<Diagnostic> {
    if is_underscore_camel(name) {
        return None;
    }

    let suggested = format!("_{}", name.trim_start_matches('_').to_case(Case::Camel));

    Some(Diagnostic::new(
        RULE,
        format!("{label} `{name}` should be `_camelCase`, like `{suggested}`"),
        span,
    ))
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
