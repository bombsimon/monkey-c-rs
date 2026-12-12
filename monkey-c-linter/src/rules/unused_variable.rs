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
//! as reading it. Names are matched across the whole function, so a local is only reported when no
//! other local of the same name is read either. Names starting with `_` are left alone, like in
//! Rust and ruff, to mark a value that's unused on purpose.
//!
//! The fix deletes the declaration when it's the only thing on its lines, it declares one name,
//! nothing assigns to it later and its value is a literal or a name, so no call is lost.
use std::collections::HashSet;

use monkey_c_parser::ast::{Ast, Binding, Expr, FunctionDecl, UnaryOperator, VarDecl};

use crate::lines::own_lines;
use crate::structural::strip_parens;
use crate::traverse::{self, Node};
use crate::visit::LintContext;
use crate::{Diagnostic, Fix};

pub const RULE: &str = "unused-variable";

pub fn check_ast(ast: &Ast, ctx: &LintContext) -> Vec<Diagnostic> {
    let Ast::Function(function) = ast else {
        return Vec::new();
    };

    let usage = Usage::collect(function);

    usage
        .declarations
        .iter()
        .flat_map(|decl| decl.bindings.iter().map(move |binding| (*decl, binding)))
        .filter(|(_, binding)| {
            let name = binding.name.node.as_str();

            !name.starts_with('_') && !usage.read.contains(name)
        })
        .map(|(decl, binding)| diagnostic(decl, binding, &usage, ctx))
        .collect()
}

fn diagnostic(decl: &VarDecl, binding: &Binding, usage: &Usage, ctx: &LintContext) -> Diagnostic {
    let name = binding.name.node.as_str();
    let assigned = usage.assigned.contains(name);

    let message = if assigned {
        format!("`{name}` is assigned to but never read")
    } else {
        format!("`{name}` is never read")
    };

    let removable = !assigned
        && decl.bindings.len() == 1
        && binding.initializer.as_deref().is_none_or(is_trivial);

    let fix = removable
        .then(|| own_lines(decl.span, ctx.source))
        .flatten()
        .map(|lines| Fix::single(lines, ""));

    Diagnostic {
        rule: RULE,
        message,
        span: binding.name.span,
        fix,
    }
}

/// The locals a function declares and which names it reads or assigns.
struct Usage<'a> {
    declarations: Vec<&'a VarDecl>,
    read: HashSet<&'a str>,
    assigned: HashSet<&'a str>,
}

impl<'a> Usage<'a> {
    fn collect(function: &'a FunctionDecl) -> Self {
        let mut usage = Self {
            declarations: Vec::new(),
            read: HashSet::new(),
            assigned: HashSet::new(),
        };

        let Some(body) = &function.body else {
            return usage;
        };

        // Where a name is only written, by its start. A node is always visited before the names
        // inside it, so these are known by the time the name itself is reached.
        let mut writes = HashSet::new();

        traverse::stmts(&body.stmts, &mut |node| match node {
            Node::Var(decl) => usage.declarations.push(decl),
            Node::ExprStmt(stmt) => {
                if let Expr::Unary(unary) = &stmt.expr
                    && is_step(&unary.operator)
                    && let Expr::Ident(ident) = strip_parens(&unary.operand)
                {
                    writes.insert(ident.span.start);
                }
            }
            Node::Expr(Expr::Assign(assign)) => {
                if let Expr::Ident(ident) = strip_parens(&assign.target) {
                    writes.insert(ident.span.start);
                }
            }
            Node::Expr(Expr::Ident(ident)) => {
                if writes.contains(&ident.span.start) {
                    usage.assigned.insert(ident.name.as_str());
                } else {
                    usage.read.insert(ident.name.as_str());
                }
            }
            Node::Expr(_) => {}
        });

        usage
    }
}

fn is_step(operator: &UnaryOperator) -> bool {
    matches!(
        operator,
        UnaryOperator::PreInc
            | UnaryOperator::PreDec
            | UnaryOperator::PostInc
            | UnaryOperator::PostDec
    )
}

/// A value that can be dropped without losing anything it does. Even indexing or dividing can
/// throw, so only plain values count.
fn is_trivial(expr: &Expr) -> bool {
    matches!(
        strip_parens(expr),
        Expr::Lit(_) | Expr::Ident(_) | Expr::Me(_) | Expr::Self_(_)
    )
}

#[cfg(test)]
mod tests {
    use super::RULE;
    use crate::test_support::{fix_rules, lint_rules};

    /// The source text of each finding in `src`.
    fn flagged(src: &str) -> Vec<&str> {
        lint_rules(src, &[RULE])
            .iter()
            .map(|finding| &src[finding.span.start..finding.span.end])
            .collect()
    }

    #[test]
    fn removes_an_unused_literal() {
        let src = "function onUpdate(dc) {
    var width = dc.getWidth();
    var label = \"Steps\";

    dc.drawText(width / 2, 10, FONT, \"Hi\", JUSTIFY);
}
";

        assert_eq!(flagged(src), ["label"]);
        assert_eq!(
            fix_rules(src, &[RULE]),
            "function onUpdate(dc) {
    var width = dc.getWidth();

    dc.drawText(width / 2, 10, FONT, \"Hi\", JUSTIFY);
}
"
        );
    }

    #[test]
    fn keeps_a_declaration_whose_value_does_something() {
        for src in [
            "function f(dc) {\n    var width = dc.getWidth();\n}\n",
            "function f(a) {\n    var first = a[0];\n}\n",
            "function f(a) {\n    var half = a / 0;\n}\n",
        ] {
            let findings = lint_rules(src, &[RULE]);

            assert_eq!(findings.len(), 1, "{src}");
            assert!(findings[0].fix.is_none(), "{src}");
        }
    }

    #[test]
    fn says_when_a_local_is_only_assigned() {
        let src = "function f() {
    var count = 0;
    count = 1;
    count += 2;
    count++;
    --count;
}
";
        let findings = lint_rules(src, &[RULE]);

        assert_eq!(findings.len(), 1);
        assert_eq!(findings[0].message, "`count` is assigned to but never read");
        assert!(findings[0].fix.is_none());
    }

    #[test]
    fn flags_each_unused_name_of_a_declaration() {
        let src = "function f() {\n    var a = 1, b = 2, c = 3;\n    g(b);\n}\n";
        let findings = lint_rules(src, &[RULE]);

        assert_eq!(flagged(src), ["a", "c"]);
        assert!(findings.iter().all(|finding| finding.fix.is_none()));
    }

    #[test]
    fn flags_a_declaration_without_a_value() {
        let src = "function f() {\n    var unused;\n    g();\n}\n";

        assert_eq!(fix_rules(src, &[RULE]), "function f() {\n    g();\n}\n");
    }

    #[test]
    fn keeps_the_fix_off_a_shared_line() {
        let src = "function f() {\n    var unused = 1; g();\n}\n";
        let findings = lint_rules(src, &[RULE]);

        assert_eq!(findings.len(), 1);
        assert!(findings[0].fix.is_none());
    }

    #[test]
    fn counts_reads_anywhere_in_the_function() {
        for src in [
            "function f() { var a = 1; return a; }",
            "function f() { var a = 1; g(a); }",
            "function f() { var a = 1; a = a + 1; return null; }",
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
