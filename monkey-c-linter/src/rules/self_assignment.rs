//! `self-assignment` - flag an `=` assignment whose target and value are the same name or member
//! path.
//!
//! ```monkeyc
//! function initialize(stopsEndpoint) {
//!     stopsEndpoint = stopsEndpoint; // meant `me.stopsEndpoint = stopsEndpoint`
//! }
//! ```
//!
//! Inside the function the name refers to the parameter, so the member is never set. Index
//! accesses are left alone since the index could have side effects, and there's no fix since the
//! intended code depends on what the author meant.
use monkey_c_parser::ast::{AssignOperator, Expr};

use crate::Diagnostic;
use crate::visit::LintContext;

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

    let target_span = assign.target.span();
    let target_text = ctx.source[target_span.start..target_span.end].trim();

    Some(Diagnostic {
        rule: RULE,
        message: format!("`{target_text}` is assigned to itself, which does nothing"),
        span: assign.span,
        fix: None,
    })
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

fn strip_parens(expr: &Expr) -> &Expr {
    if let Expr::Paren(paren) = expr {
        return strip_parens(&paren.inner);
    }

    expr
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

    #[test]
    fn flags_the_parameter_shadowing_a_member() {
        let src = "class APIRequest {
            var stopsEndpoint;

            function initialize(stopsEndpoint) {
                stopsEndpoint = stopsEndpoint;
            }
        }";

        let messages: Vec<String> = lint_rules(src, &[RULE])
            .into_iter()
            .map(|finding| finding.message)
            .collect();

        assert_eq!(
            messages,
            ["`stopsEndpoint` is assigned to itself, which does nothing"]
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
