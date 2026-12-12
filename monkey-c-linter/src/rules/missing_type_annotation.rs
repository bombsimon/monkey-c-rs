//! `missing-type-annotation` - flag a parameter, return type or member variable without a type.
//!
//! ```monkeyc
//! class StepView extends WatchUi.View {
//!     var steps; // no type
//!
//!     function progress(current) { // no type on `current`, no return type
//!         return current * 100 / goal;
//!     }
//! }
//! ```
//!
//! Untyped code gets no help from the type checker, and makes moving to strict type checking
//! harder. `initialize` is left without a return type, since the compiler rejects one there.
//! Locals can't be typed, so only `var`s outside a function count. Off by default, since plenty of
//! projects aren't typed at all.
use monkey_c_parser::ast::{Ast, FunctionDecl, Span, VarDecl};

use crate::Diagnostic;
use crate::visit::LintContext;

pub const RULE: &str = "missing-type-annotation";

/// Every `Ast::Variable` the walk reaches is outside a function, since a function's own `var`s are
/// statements.
pub fn check_ast(ast: &Ast, _ctx: &LintContext) -> Vec<Diagnostic> {
    match ast {
        Ast::Function(function) => check_function(function),
        Ast::Variable(decl) => check_variable(decl),
        _ => Vec::new(),
    }
}

fn check_function(function: &FunctionDecl) -> Vec<Diagnostic> {
    let mut diags: Vec<Diagnostic> = function
        .parameters
        .inner
        .iter()
        .filter(|parameter| parameter.type_.is_none())
        .map(|parameter| {
            diagnostic(
                format!("parameter `{}` has no type", parameter.name.node),
                parameter.name.span,
            )
        })
        .collect();

    let name = &function.name;
    if function.returns.is_none() && name.node != "initialize" {
        diags.push(diagnostic(
            format!("`{}` has no return type", name.node),
            name.span,
        ));
    }

    diags
}

fn check_variable(decl: &VarDecl) -> Vec<Diagnostic> {
    decl.bindings
        .iter()
        .filter(|binding| binding.type_.is_none())
        .map(|binding| {
            diagnostic(
                format!("`{}` has no type", binding.name.node),
                binding.name.span,
            )
        })
        .collect()
}

fn diagnostic(message: String, span: Span) -> Diagnostic {
    Diagnostic {
        rule: RULE,
        message,
        span,
        fix: None,
    }
}

#[cfg(test)]
mod tests {
    use super::RULE;
    use crate::test_support::lint_rules;

    /// The message of each finding in `src`.
    fn messages(src: &str) -> Vec<String> {
        lint_rules(src, &[RULE])
            .into_iter()
            .map(|finding| finding.message)
            .collect()
    }

    #[test]
    fn flags_untyped_members_parameters_and_returns() {
        let src = "class StepView extends WatchUi.View {
    var steps;
    var goal as Number = 10000;

    function initialize() {
        View.initialize();
    }

    function progress(current) {
        return current * 100 / goal;
    }
}
";

        assert_eq!(
            messages(src),
            [
                "`steps` has no type",
                "`progress` has no return type",
                "parameter `current` has no type",
            ]
        );
    }

    #[test]
    fn flags_each_untyped_name_and_parameter() {
        let src = "var a, b as Number, c = 1;\nfunction f(x, y as Number, z) as Void {}";

        assert_eq!(
            messages(src),
            [
                "`a` has no type",
                "`c` has no type",
                "parameter `x` has no type",
                "parameter `z` has no type",
            ]
        );
    }

    #[test]
    fn checks_module_variables_and_functions_without_a_body() {
        let src = "module M { var count; }\nclass A { function onTap(event); }";

        assert_eq!(
            messages(src),
            [
                "`count` has no type",
                "`onTap` has no return type",
                "parameter `event` has no type",
            ]
        );
    }

    #[test]
    fn leaves_typed_code_locals_and_constants_alone() {
        for src in [
            "class A { var x as Number?; function f(a as Number) as Void { var local = 1; } }",
            "class A { function initialize(a as Number) { } }",
            "const LIMIT = 10;",
            "class A { const MAX = 3; }",
        ] {
            assert!(messages(src).is_empty(), "{src}");
        }
    }

    #[test]
    fn is_off_by_default() {
        let rule = crate::rules::find(RULE).expect("listed");

        assert!(!rule.enabled_by_default);
    }
}
