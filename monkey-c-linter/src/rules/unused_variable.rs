//! `unused-variable` - flag a local `var` that's never read.
//!
//! ```monkeyc
//! function onUpdate(dc as Dc) as Void {
//!     var label = "Steps"; // never read
//!     dc.clear();
//! }
//! ```
//!
//! Assigning to a local, with `=`, a compound assignment or a `++` / `--` statement, doesn't count
//! as reading it, and neither does arithmetic on itself like `x = x + 1`, the same as `x += 1`. Names are matched across the whole function, so a local is only reported when no
//! other local of the same name is read either. Names starting with `_` are left alone, like in
//! Rust and ruff, to mark a value that's unused on purpose.
//!
//! There's no fix, like in rustc and ruff, since deleting code is too invasive for a finding that
//! often means something was forgotten rather than left over.
use monkey_c_parser::ast::{Binding, FunctionDecl};

use crate::Diagnostic;
use crate::function_locals::FunctionLocals;
use crate::visit::LintContext;

pub const RULE: &str = "unused-variable";

pub fn check_function(_function: &FunctionDecl, ctx: &LintContext) -> Vec<Diagnostic> {
    let Some(locals) = ctx.locals else {
        return Vec::new();
    };

    locals
        .declarations()
        .flat_map(|decl| decl.bindings.iter())
        .filter(|binding| {
            let name = binding.name.node.as_str();

            !name.starts_with('_') && !locals.is_read(name)
        })
        .map(|binding| diagnostic(binding, locals))
        .collect()
}

fn diagnostic(binding: &Binding, locals: &FunctionLocals) -> Diagnostic {
    let name = binding.name.node.as_str();

    let message = if locals.is_assigned(name) {
        format!("`{name}` is assigned to but never read")
    } else {
        format!("`{name}` is never read")
    };

    Diagnostic {
        rule: RULE,
        message,
        span: binding.name.span,
        fix: None,
    }
}

#[cfg(test)]
mod tests {
    use super::RULE;
    use crate::test_support::lint_rules;

    /// The source text of each finding in `src`.
    fn flagged(src: &str) -> Vec<&str> {
        lint_rules(src, &[RULE])
            .iter()
            .map(|finding| &src[finding.span.start..finding.span.end])
            .collect()
    }

    #[test]
    fn flags_an_unused_local_without_a_fix() {
        let src = "function onUpdate(dc) {
    var width = dc.getWidth();
    var label = \"Steps\";
    var unset;

    dc.drawText(width / 2, 10, FONT, \"Hi\", JUSTIFY);
}
";
        let findings = lint_rules(src, &[RULE]);

        assert_eq!(flagged(src), ["label", "unset"]);
        assert_eq!(findings[0].message, "`label` is never read");
        assert!(findings.iter().all(|finding| finding.fix.is_none()));
    }

    #[test]
    fn says_when_a_local_is_only_assigned() {
        let src = "function f() {
    var count = 0;
    count = 1;
    count += 2;
    count = count * 2 + 1;
    count++;
    --count;
}
";
        let findings = lint_rules(src, &[RULE]);

        assert_eq!(findings.len(), 1);
        assert_eq!(findings[0].message, "`count` is assigned to but never read");
    }

    #[test]
    fn flags_each_unused_name_of_a_declaration() {
        let src = "function f() {\n    var a = 1, b = 2, c = 3;\n    g(b);\n}\n";

        assert_eq!(flagged(src), ["a", "c"]);
    }

    #[test]
    fn counts_reads_anywhere_in_the_function() {
        for src in [
            "function f() { var a = 1; return a; }",
            "function f() { var a = 1; g(a); }",
            "function f() { var a = 1; a = g(a); return null; }",
            "function f() { var a = 1; g(a++); }",
            "function f() { var a = [1]; a[0] = 2; }",
            "function f() { var a = new Foo(); a.x = 2; }",
            "function f() { for (var i = 0; i < 3; i++) { } }",
            "function f() { var a = 1; if (b) { g(a); } }",
            "function f() { var a = 1; var b = { :k => a }; g(b); }",
        ] {
            assert!(flagged(src).is_empty(), "{src}");
        }
    }

    #[test]
    fn leaves_parameters_members_catch_bindings_and_underscores() {
        for src in [
            "function onUpdate(dc) { }",
            "class A { var unused = 1; function f() { } }",
            "var unused = 1;",
            "function f() { try { g(); } catch (e) { h(); } }",
            "function f() { var _ignored = g(); }",
        ] {
            assert!(flagged(src).is_empty(), "{src}");
        }
    }

    #[test]
    fn checks_methods_in_classes_and_modules() {
        let src = "module M { class A { function f() { var unused = 1; } } }";

        assert_eq!(flagged(src), ["unused"]);
    }

    #[test]
    fn a_member_access_or_symbol_is_not_a_read() {
        for src in [
            "function f() { var a = 1; me.a = 2; }",
            "function f() { var a = 1; g(:a); }",
            "function f() { var a = 1; g(b.a); }",
        ] {
            assert_eq!(flagged(src), ["a"], "{src}");
        }
    }
}
