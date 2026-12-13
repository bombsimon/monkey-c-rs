//! `missing-type-annotation` - flag a parameter, return type or member variable without a type.
//!
//! ```monkeyc
//! class Gauge {
//!     var steps; // no type
//!
//!     function progress(current) { // no type on `current`, no return type
//!         return current * 100 / goal;
//!     }
//! }
//! ```
//!
//! Untyped code gets no help from the type checker, and strict type checking (`-l 3`) rejects it.
//! Only what strict mode reports is flagged. It takes an override's types from the parent, so
//! functions in a class that `extends` another are left alone: the parent may be in another file
//! or the SDK, so whether a function overrides one of its methods can't be known. `initialize` is
//! left without a return type, since the compiler rejects one there. Locals can't be typed, so
//! only `var`s outside a function count. Off by default, since plenty of projects aren't typed.
use monkey_c_parser::ast::{Span, VarDecl};

use crate::Diagnostic;
use crate::function_locals::FunctionLocals;
use crate::visit::{LintContext, Scope};

pub const RULE: &str = "missing-type-annotation";

pub fn check_function(function: &FunctionLocals, ctx: &LintContext) -> Vec<Diagnostic> {
    if let Scope::Function {
        class: Some(class), ..
    } = ctx.scope
        && class.decl.extends.is_some()
    {
        return Vec::new();
    }

    let function = function.decl;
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

pub fn check_var_decl(decl: &VarDecl, ctx: &LintContext) -> Vec<Diagnostic> {
    if let Scope::Function { .. } = ctx.scope {
        return Vec::new();
    }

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
    Diagnostic::new(RULE, message, span)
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
        let src = "class Gauge {
    var steps;
    var goal as Number = 10000;

    function initialize() {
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
    fn checks_module_members_and_functions_without_a_body() {
        let src =
            "module M { var count; function f(value) {} }\nclass A { function onTap(event); }";

        assert_eq!(
            messages(src),
            [
                "`count` has no type",
                "`f` has no return type",
                "parameter `value` has no type",
                "`onTap` has no return type",
                "parameter `event` has no type",
            ]
        );
    }

    /// `monkeyc -l 3` takes the types of an override like `onUpdate(dc)` from its parent, and
    /// still reports an untyped member of a subclass.
    #[test]
    fn leaves_functions_of_subclasses_but_flags_their_members() {
        let src = "class StepView extends WatchUi.View {
    var steps;

    function onUpdate(dc) {
    }

    function progress(current) {
        return current;
    }
}
";

        assert_eq!(messages(src), ["`steps` has no type"]);
    }

    #[test]
    fn leaves_typed_code_locals_and_constants_alone() {
        for src in [
            "class A { var x as Number?; function f(a as Number) as Void { var local = 1; } }",
            "class A { function initialize(a as Number) { } }",
            "function f() as Void { for (var i = 0; i < 3; i++) {} }",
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
