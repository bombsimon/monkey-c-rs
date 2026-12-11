//! `unused-private-function` - flag a `private` function that nothing in its class uses.
//!
//! ```monkeyc
//! class SalahCalculator {
//!     private function getTimeZoneOld() { // never used
//!         return 0;
//!     }
//! }
//! ```
//!
//! Only the class itself can call a `private` function, so if nothing there refers to it, it's
//! dead code taking up space on a watch with little memory. That holds for a `private` override of
//! a parent's method too, like `onUpdate`, since neither the runtime nor the parent ever reaches it.
use monkey_c_parser::ast::{Ast, FunctionDecl, Visibility};

use crate::Diagnostic;
use crate::class_members::ClassMembers;
use crate::visit::LintContext;

pub const RULE: &str = "unused-private-function";

pub fn check_ast(ast: &Ast, _ctx: &LintContext) -> Vec<Diagnostic> {
    let Ast::Class(class) = ast else {
        return Vec::new();
    };

    let members = ClassMembers::collect(class);

    members
        .functions()
        .filter(|function| function.modifiers.visibility() == Some(&Visibility::Private))
        // `new` calls `initialize` without naming it.
        .filter(|function| function.name.node != "initialize")
        .filter(|function| !members.is_referenced(&function.name.node))
        .map(|function| diagnostic(&class.name.node, function))
        .collect()
}

fn diagnostic(class: &str, function: &FunctionDecl) -> Diagnostic {
    let name = &function.name.node;

    Diagnostic {
        rule: RULE,
        message: format!("private function `{name}` is never used in `{class}`"),
        span: function.name.span,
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
    fn flags_an_unused_private_function() {
        for class_body in [
            "private function f() {}",
            "private static function f() {}",
            "static private function f() {}",
            "private function f() as Number { return 0; }",
            // Calling itself doesn't make it used.
            "private function f(n) { return f(n - 1); }",
            // Neither the runtime nor the parent class reaches a private override.
            "private function onUpdate(dc) {}",
            // A local of another name doesn't count.
            "private function f() {} function g() { var h = 1; return h; }",
        ] {
            assert_eq!(findings(class_body).len(), 1, "{class_body}");
        }
    }

    #[test]
    fn names_the_function_and_class() {
        assert_eq!(
            findings("private function getTimeZoneOld() { return 0; }"),
            ["private function `getTimeZoneOld` is never used in `Foo`"]
        );
    }

    #[test]
    fn flags_every_unused_private_function() {
        assert_eq!(
            findings("private function f() {} private function g() {} function h() {}").len(),
            2
        );
    }

    #[test]
    fn allows_a_used_private_function() {
        for class_body in [
            "private function f() {} function g() { f(); }",
            "private function f() {} function g() { me.f(); }",
            "private function f() {} function g() { self.f(); }",
            "private function f() {} function g() { return f() + 1; }",
            "private function f() {} function g() { if (a) { while (b) { f(); } } }",
            "private static function f() {} function g() { Foo.f(); }",
            "private function f() {} function g() { return method(:f); }",
            "private function f() {} function g() { return new Lang.Method(me, :f); }",
            "private function f() {} function g() { Timer.start(method(:f), 100, true); }",
            "private function f() {} function g() { other.f(); }",
            "private function f() {} private function g() { f(); } function h() { g(); }",
            // Calling each other counts as used, even if nothing else calls either.
            "private function f() { g(); } private function g() { f(); }",
            "private const CALLBACKS = [:f]; private function f() {}",
            "private var mCallback = :f; private function f() {}",
        ] {
            assert!(findings(class_body).is_empty(), "{class_body}");
        }
    }

    #[test]
    fn allows_functions_that_are_not_private() {
        for class_body in [
            "function f() {}",
            "public function f() {}",
            "protected function f() {}",
            "hidden function f() {}",
            "static function f() {}",
        ] {
            assert!(findings(class_body).is_empty(), "{class_body}");
        }
    }

    #[test]
    fn allows_a_private_initialize() {
        assert!(findings("private function initialize() {}").is_empty());
    }

    #[test]
    fn ignores_functions_outside_a_class() {
        for src in [
            "private function f() {}",
            "module M { private function f() {} }",
        ] {
            assert!(lint_rules(src, &[RULE]).is_empty(), "{src}");
        }
    }
}
