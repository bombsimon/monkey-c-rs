//! `too-many-arguments` - flag a function declared with more than [`MAX_PARAMETERS`] parameters.
//!
//! ```monkeyc
//! function drawGauge(dc, x, y, radius, width, value, max, color) as Void {}
//! ```
//!
//! Arguments are only matched by position, so a long list is easy to call in the wrong order.
//! Only the declaration is reported, not every call to it.
use monkey_c_parser::ast::Ast;

use crate::Diagnostic;
use crate::visit::LintContext;

pub const RULE: &str = "too-many-arguments";

/// The same limit as clippy's `too_many_arguments`.
pub const MAX_PARAMETERS: usize = 7;

pub fn check_ast(ast: &Ast, _ctx: &LintContext) -> Option<Diagnostic> {
    let Ast::Function(function) = ast else {
        return None;
    };

    let count = function.parameters.inner.len();
    if count <= MAX_PARAMETERS {
        return None;
    }

    Some(Diagnostic {
        rule: RULE,
        message: format!(
            "`{}` has {count} parameters, more than {MAX_PARAMETERS}",
            function.name.node
        ),
        span: function.name.span,
        fix: None,
    })
}

#[cfg(test)]
mod tests {
    use super::RULE;
    use crate::test_support::lint_rules;

    #[test]
    fn flags_more_than_seven_parameters() {
        let src = "function drawGauge(dc, x, y, radius, width, value, max, color) as Void {}";
        let findings = lint_rules(src, &[RULE]);

        assert_eq!(findings.len(), 1);
        assert_eq!(
            findings[0].message,
            "`drawGauge` has 8 parameters, more than 7"
        );
        assert_eq!(
            &src[findings[0].span.start..findings[0].span.end],
            "drawGauge"
        );
    }

    #[test]
    fn flags_methods_and_functions_without_a_body() {
        for src in [
            "class A { function f(a, b, c, d, e, f, g, h) {} }",
            "module M { function f(a, b, c, d, e, f, g, h); }",
        ] {
            assert_eq!(lint_rules(src, &[RULE]).len(), 1, "{src}");
        }
    }

    #[test]
    fn leaves_seven_or_fewer_parameters_and_calls() {
        for src in [
            "function f(a, b, c, d, e, f, g) {}",
            "function f() {}",
            "function f() { g(1, 2, 3, 4, 5, 6, 7, 8, 9); }",
        ] {
            assert!(lint_rules(src, &[RULE]).is_empty(), "{src}");
        }
    }
}
