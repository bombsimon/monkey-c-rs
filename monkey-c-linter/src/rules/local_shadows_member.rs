//! `local-shadows-member` - flag a local with the same name as a member of its class that is never
//! set.
//!
//! ```monkeyc
//! class WeatherApp extends Application.AppBase {
//!     var mView;
//!
//!     function getInitialView() {
//!         var mView = new WeatherView(); // meant `mView = …`
//!
//!         return [mView];
//!     }
//! }
//! ```
//!
//! The `var` creates a local, so the member stays `null` and whatever reads it later silently does
//! nothing. A member that's set anywhere in the class, or has an initializer, is left alone since
//! reusing its name is then a choice rather than a slip.
use monkey_c_parser::ast::{Ast, Binding};

use crate::Diagnostic;
use crate::class_members::ClassMembers;
use crate::traverse::{self, Node};
use crate::visit::LintContext;

pub const RULE: &str = "local-shadows-member";

pub fn check_ast(ast: &Ast, _ctx: &LintContext) -> Vec<Diagnostic> {
    let Ast::Class(class) = ast else {
        return Vec::new();
    };

    let members = ClassMembers::collect(class);
    let unset: Vec<&str> = members
        .variables()
        .filter(|member| member.initializer.is_none())
        .map(|member| member.name.node.as_str())
        .filter(|name| !members.is_assigned(name))
        .collect();

    if unset.is_empty() {
        return Vec::new();
    }

    let mut diags = Vec::new();

    for node in &class.body {
        let Ast::Function(function) = node else {
            continue;
        };

        let Some(body) = &function.body else {
            continue;
        };

        traverse::stmts(&body.stmts, &mut |node| {
            let Node::Var(decl) = node else {
                return;
            };

            for binding in &decl.bindings {
                if unset.contains(&binding.name.node.as_str()) {
                    diags.push(diagnostic(binding));
                }
            }
        });
    }

    diags
}

fn diagnostic(binding: &Binding) -> Diagnostic {
    let name = &binding.name.node;

    Diagnostic {
        rule: RULE,
        message: format!(
            "`var {name}` declares a local that hides the member `{name}`, which is never set"
        ),
        span: binding.name.span,
        fix: None,
    }
}

#[cfg(test)]
mod tests {
    use super::RULE;
    use crate::test_support::lint_rules;

    fn findings(class_body: &str) -> Vec<String> {
        let src = format!("class Foo {{ {class_body} }}");

        lint_rules(&src, &[RULE])
            .into_iter()
            .map(|finding| finding.message)
            .collect()
    }

    #[test]
    fn flags_a_local_hiding_an_unset_member() {
        for class_body in [
            "var mView; function f() { var mView = new View(); }",
            "var mView; function f() { var mView; }",
            "var mView as View?; function f() { var mView = new View(); }",
            "private var mView; function f() { var mView = 1; }",
            "var mView; function f() { if (a) { var mView = 1; } }",
            "var mView; function f() { for (var mView = 0; mView < 3; mView++) {} }",
            "var a, mView; function f() { var mView = 1; } function g() { a = 1; }",
            // Assigning the local after declaring it doesn't set the member.
            "var mView; function f() { var mView; mView = new View(); }",
            // The parameter hides the member, so this sets the parameter.
            "var mView; function f(mView) { mView = 1; } function g() { var mView = 1; }",
        ] {
            assert_eq!(findings(class_body).len(), 1, "{class_body}");
        }
    }

    #[test]
    fn flags_every_hiding_local() {
        assert_eq!(
            findings("var mView; function f() { var mView = 1; } function g() { var mView = 2; }")
                .len(),
            2
        );
    }

    #[test]
    fn names_the_member() {
        assert_eq!(
            findings("var mView; function f() { var mView = 1; }"),
            ["`var mView` declares a local that hides the member `mView`, which is never set"]
        );
    }

    #[test]
    fn allows_members_that_are_set() {
        for class_body in [
            "var mView = null; function f() { var mView = 1; }",
            "const mView = 1; function f() { var mView = 2; }",
            "var mView; function f() { mView = 1; } function g() { var mView = 2; }",
            "var mView; function f() { me.mView = 1; } function g() { var mView = 2; }",
            "var mView; function f() { self.mView = 1; } function g() { var mView = 2; }",
            "var mView; function f() { (mView) = 1; } function g() { var mView = 2; }",
            "var mView; function f() { mView += 1; } function g() { var mView = 2; }",
            "var mView; function f() { mView++; } function g() { var mView = 2; }",
            "var mView; function f(mView) { me.mView = mView; } function g() { var mView = 2; }",
            "var mView; function f() { if (a) { mView = 1; } } function g() { var mView = 2; }",
            // Before its `var`, the name is still the member.
            "var mView; function f() { if (a) { mView = 1; } var mView = 2; }",
        ] {
            assert!(findings(class_body).is_empty(), "{class_body}");
        }
    }

    #[test]
    fn flags_a_local_assigned_after_its_var() {
        assert_eq!(
            findings("var mView; function f() { var mView = 1; mView = 2; }").len(),
            1
        );
    }

    #[test]
    fn allows_unrelated_locals_and_parameters() {
        for class_body in [
            "var mView; function f() { var view = 1; }",
            "var mView; function f(mView) {}",
            "function f() { var mView = 1; }",
            // A local hiding another local isn't about members.
            "function f() { var x = 1; if (foo) { var x = 2; } }",
            "var mView; function f() { var x = 1; if (foo) { var x = 2; } }",
        ] {
            assert!(findings(class_body).is_empty(), "{class_body}");
        }
    }

    #[test]
    fn ignores_functions_outside_a_class() {
        let src = "var mView; function f() { var mView = 1; }";

        assert!(lint_rules(src, &[RULE]).is_empty());
    }
}
