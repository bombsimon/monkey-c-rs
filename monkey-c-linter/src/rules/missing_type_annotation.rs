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
//! functions in a class that `extends` another are left alone, except constructors, which never
//! take their parent's types. The parent may be in another file
//! or the SDK, so whether a function overrides one of its methods can't be known. Every class
//! extends `Lang.Object`, so its methods like `toString` are left alone too. Strict mode also
//! skips anything under `(:typecheck(false))`. `initialize` is left without a return type, since
//! the compiler rejects one there. Locals can't be typed, so only `var`s outside a function count.
//! Off by default, since plenty of projects aren't typed.
use monkey_c_parser::ast::{AnnotationEntry, Ast, ClassDecl, FunctionDecl, Span, VarDecl};

use crate::Diagnostic;
use crate::expressions::bool_literal;
use crate::visit::LintContext;

pub const RULE: &str = "missing-type-annotation";

/// The methods of `Lang.Object` besides `initialize`, the same from SDK 8.1.0 to 9.3.1, which
/// every class inherits.
const OBJECT_METHODS: [&str; 5] = ["equals", "hashCode", "method", "toString", "weak"];

pub fn check_document(nodes: &[Ast], _ctx: &LintContext) -> Vec<Diagnostic> {
    let mut diags = Vec::new();
    check_declarations(nodes, None, &mut diags);

    diags
}

/// Annotations are siblings of the declaration they decorate, so a body is checked as a list to
/// see the ones before each declaration.
fn check_declarations(nodes: &[Ast], class: Option<&ClassDecl>, diags: &mut Vec<Diagnostic>) {
    for (index, node) in nodes.iter().enumerate() {
        if disables_type_checking(&nodes[..index]) {
            continue;
        }

        match node {
            Ast::Module(module) => check_declarations(&module.body, None, diags),
            Ast::Class(class) => check_declarations(&class.body, Some(class), diags),
            Ast::Function(function) if !may_override(function, class) => {
                diags.extend(check_function(function));
            }
            Ast::Variable(decl) => diags.extend(check_variable(decl)),
            _ => {}
        }
    }
}

/// `monkeyc -l 3` takes the types of an override from the parent, so it accepts one without them.
/// A constructor never takes its parent's types, so `initialize` is always checked.
fn may_override(function: &FunctionDecl, class: Option<&ClassDecl>) -> bool {
    let Some(class) = class else {
        return false;
    };

    let name = function.name.node.as_str();
    if name == "initialize" {
        return false;
    }

    class.extends.is_some() || OBJECT_METHODS.contains(&name)
}

/// Whether the annotation groups right before a declaration hold `:typecheck(false)`.
fn disables_type_checking(preceding: &[Ast]) -> bool {
    preceding
        .iter()
        .rev()
        .map_while(|node| match node {
            Ast::Annotation(entries, _) => Some(entries),
            _ => None,
        })
        .flatten()
        .any(is_typecheck_false)
}

fn is_typecheck_false(entry: &AnnotationEntry) -> bool {
    entry.name == "typecheck" && entry.argument.as_ref().and_then(bool_literal) == Some(false)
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

    /// `monkeyc -l 3` takes the types of an override like `onUpdate(dc)` from its parent, but
    /// still reports an untyped member or constructor parameter of a subclass.
    #[test]
    fn leaves_functions_of_subclasses_but_flags_members_and_constructors() {
        let src = "class StepView extends WatchUi.View {
    var steps;

    function initialize(goal) {
        View.initialize();
    }

    function onUpdate(dc) {
    }

    function progress(current) {
        return current;
    }
}
";

        assert_eq!(
            messages(src),
            ["`steps` has no type", "parameter `goal` has no type"]
        );
    }

    /// `monkeyc -l 3` skips a function, class or member under `(:typecheck(false))`, but not under
    /// other arguments like `disableGlanceCheck`.
    #[test]
    fn leaves_declarations_with_type_checking_turned_off() {
        let src = "(:typecheck(false))
function f(value) {}

(:typecheck(false))
class A {
    var count;
    function g(value) {}
}

class B {
    (:background) (:typecheck(false))
    var count;

    (:typecheck(disableGlanceCheck))
    function g() {}
}
";

        assert_eq!(messages(src), ["`g` has no return type"]);
    }

    /// Every class extends `Lang.Object`, but a module's functions override nothing.
    #[test]
    fn leaves_methods_of_object_alone_in_classes_only() {
        let src = "class A {
    function equals(other) { return false; }
    function hashCode() { return 1; }
    function toString() { return \"A\"; }
}

module M {
    function toString() { return \"M\"; }
}
";

        assert_eq!(messages(src), ["`toString` has no return type"]);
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
