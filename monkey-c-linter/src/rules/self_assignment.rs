//! `self-assignment` - flag an `=` assignment whose target and value are the same name or member
//! path.
//!
//! ```monkeyc
//! function initialize(stopsEndpoint) {
//!     stopsEndpoint = stopsEndpoint; // meant `me.stopsEndpoint = stopsEndpoint`
//! }
//! ```
//!
//! Inside the function the name refers to the parameter, so the member is never set. When that's
//! the case the message suggests `me.x = x`. Index accesses are left alone since the index could
//! have side effects, and there's no fix since the intended code depends on what the author meant.
use monkey_c_parser::ast::{AssignOperator, Expr};

use crate::Diagnostic;
use crate::structural::strip_parens;
use crate::visit::{LintContext, Scope};

pub const RULE: &str = "self-assignment";

pub fn check_expr(expr: &Expr, ctx: &LintContext) -> Option<Diagnostic> {
    let Expr::Assign(assign) = expr else {
        return None;
    };

    if assign.operator != AssignOperator::Assign {
        return None;
    }

    if !same_path(&assign.target, &assign.value) {
        return None;
    }

    let target_text = ctx.expr_text(&assign.target);

    let message = if let Some(name) = shadowed_member(&assign.target, ctx) {
        format!(
            "`{name}` is assigned to itself, which does nothing. To set the member `{name}`, \
             write `me.{name} = {name}`"
        )
    } else {
        format!("`{target_text}` is assigned to itself, which does nothing")
    };

    Some(Diagnostic::new(RULE, message, assign.span))
}

/// The name in `target` when it's a parameter of the function hiding a member of its class, the
/// mix-up this rule mostly catches.
fn shadowed_member<'a>(target: &'a Expr, ctx: &LintContext) -> Option<&'a str> {
    let Expr::Ident(ident) = strip_parens(target) else {
        return None;
    };

    let Scope::Function {
        function,
        class: Some(class),
    } = ctx.scope
    else {
        return None;
    };

    let name = ident.name.as_str();
    let is_parameter = function
        .decl
        .parameters
        .iter()
        .any(|parameter| parameter.name.node == name);

    if !is_parameter || !class.declares_variable(name) {
        return None;
    }

    Some(name)
}

/// Whether `a` and `b` name the same variable or member through plain names only. `me` and `self`
/// both refer to the current instance, so they count as the same.
fn same_path(a: &Expr, b: &Expr) -> bool {
    match (strip_parens(a), strip_parens(b)) {
        (Expr::Ident(x), Expr::Ident(y)) => x.name == y.name,
        (Expr::Member(x), Expr::Member(y)) => {
            x.property == y.property && same_path(&x.object, &y.object)
        }
        (Expr::Me(_) | Expr::Self_(_), Expr::Me(_) | Expr::Self_(_))
        | (Expr::Bling(_), Expr::Bling(_)) => true,
        _ => false,
    }
}

#[cfg(test)]
mod tests {
    use super::RULE;
    use crate::test_support::lint_rules;

    fn findings(stmt: &str) -> Vec<String> {
        let src = format!("function f() {{ {stmt} }}");

        lint_rules(&src, &[RULE])
            .into_iter()
            .map(|finding| finding.message)
            .collect()
    }

    #[test]
    fn flags_assigning_a_path_to_itself() {
        for stmt in [
            "x = x;",
            "x = (x);",
            "x = ((x));",
            "me.x = me.x;",
            "self.x = self.x;",
            "me.x = self.x;",
            "self.x = me.x;",
            "a.b = a.b;",
            "a.b.c = a.b.c;",
            "a.b = (a).b;",
            "$.x = $.x;",
            "foo(x = x);",
        ] {
            assert_eq!(findings(stmt).len(), 1, "{stmt}");
        }
    }

    fn class_findings(class_body: &str) -> Vec<String> {
        let src = format!("class APIRequest {{ {class_body} }}");

        lint_rules(&src, &[RULE])
            .into_iter()
            .map(|finding| finding.message)
            .collect()
    }

    #[test]
    fn suggests_setting_the_member_a_parameter_hides() {
        for class_body in [
            "var stopsEndpoint; function initialize(stopsEndpoint) { stopsEndpoint = stopsEndpoint; }",
            "function initialize(stopsEndpoint) { (stopsEndpoint) = stopsEndpoint; } var stopsEndpoint;",
        ] {
            assert_eq!(
                class_findings(class_body),
                [
                    "`stopsEndpoint` is assigned to itself, which does nothing. To set the member \
                     `stopsEndpoint`, write `me.stopsEndpoint = stopsEndpoint`"
                ],
                "{class_body}"
            );
        }
    }

    #[test]
    fn only_suggests_the_member_when_both_exist() {
        for class_body in [
            // No member with that name.
            "function initialize(x) { x = x; }",
            // A local, not a parameter.
            "var x; function initialize() { var y = x; x = x; }",
            "const x = 1; function initialize(x) { x = x; }",
        ] {
            assert_eq!(
                class_findings(class_body),
                ["`x` is assigned to itself, which does nothing"],
                "{class_body}"
            );
        }

        assert_eq!(
            findings("x = x;"),
            ["`x` is assigned to itself, which does nothing"]
        );
        assert_eq!(
            class_findings("var x; function initialize(x) { me.x = me.x; }"),
            ["`me.x` is assigned to itself, which does nothing"]
        );
    }

    #[test]
    fn names_the_member_path() {
        assert_eq!(
            findings("me.x = me.x;"),
            ["`me.x` is assigned to itself, which does nothing"]
        );
    }

    #[test]
    fn ignores_other_assignments() {
        for stmt in [
            "me.x = x;",
            "self.x = x;",
            "x = me.x;",
            "x = y;",
            "a.b = a.c;",
            "a.b = c.b;",
            "x += x;",
            "x -= x;",
            "x = x + 0;",
            // The index could have side effects, like `a[i++] = a[i++]`.
            "a[i] = a[i];",
            "a[0] = a[0];",
            "foo().x = foo().x;",
        ] {
            assert!(findings(stmt).is_empty(), "{stmt}");
        }
    }

    #[test]
    fn ignores_initializers() {
        assert!(findings("var x = x;").is_empty());
    }
}
