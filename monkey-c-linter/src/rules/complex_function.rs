//! `complex-function` - flag a function whose cyclomatic complexity is over its limit, 10 by default.
//!
//! Complexity starts at 1, and each `if`, `else if`, `case`, loop, `catch`, `?:`, `&&` and `||`
//! adds one, like eslint's `complexity`. `default` and `else` don't add any, since they're the
//! path taken when nothing else is. Off by default, like in ruff and eslint, since it's a hint to
//! split a function up rather than a bug.
//!
//! See <https://en.wikipedia.org/wiki/Cyclomatic_complexity>.
use monkey_c_parser::ast::{Ast, BinaryOperator, CaseLabel, ElseBranch, Expr, IfStmt, Stmt};

use crate::Diagnostic;
use crate::traverse::{self, Node};
use crate::visit::LintContext;

pub const RULE: &str = "complex-function";

/// The rule's settings, from `[lint.complex-function]`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Options {
    pub max_complexity: usize,
}

impl Default for Options {
    /// McCabe's original limit, which is also ruff's default `max-complexity`.
    fn default() -> Self {
        Self { max_complexity: 10 }
    }
}

pub fn check_ast(ast: &Ast, ctx: &LintContext) -> Option<Diagnostic> {
    let max_complexity = ctx.options.complex_function.max_complexity;

    let Ast::Function(function) = ast else {
        return None;
    };

    let body = function.body.as_ref()?;
    let complexity = 1 + statement_branches(&body.stmts) + expression_branches(&body.stmts);

    if complexity <= max_complexity {
        return None;
    }

    Some(Diagnostic {
        rule: RULE,
        message: format!(
            "`{}` has a cyclomatic complexity of {complexity}, more than {max_complexity}",
            function.name.node
        ),
        span: function.name.span,
        fix: None,
    })
}

/// The `if`s, loops, `case`s and `catch`es in `stmts`, nested ones included.
fn statement_branches(stmts: &[Stmt]) -> usize {
    stmts.iter().map(statement_branch_count).sum()
}

fn statement_branch_count(stmt: &Stmt) -> usize {
    match stmt {
        Stmt::Block(block) => statement_branches(&block.stmts),
        Stmt::If(if_stmt) => if_chain_branches(if_stmt),
        Stmt::While(while_stmt) => 1 + statement_branches(&while_stmt.body.stmts),
        Stmt::DoWhile(do_while) => 1 + statement_branches(&do_while.body.stmts),
        Stmt::For(for_stmt) => 1 + statement_branches(&for_stmt.body.stmts),
        Stmt::Switch(switch) => switch
            .cases
            .iter()
            .map(|case| {
                let label = usize::from(!matches!(case.label, CaseLabel::Default));

                label + statement_branches(&case.stmts)
            })
            .sum(),
        Stmt::Try(try_stmt) => {
            let catches: usize = try_stmt
                .catches
                .iter()
                .map(|catch| 1 + statement_branches(&catch.body.stmts))
                .sum();
            let finally = try_stmt
                .finally
                .as_ref()
                .map_or(0, |finally| statement_branches(&finally.stmts));

            statement_branches(&try_stmt.body.stmts) + catches + finally
        }
        Stmt::Return(_)
        | Stmt::Throw(_)
        | Stmt::Var(_)
        | Stmt::Expr(_)
        | Stmt::Break(_)
        | Stmt::Continue(_) => 0,
    }
}

fn if_chain_branches(if_stmt: &IfStmt) -> usize {
    let else_branches = match &if_stmt.else_branch {
        Some(ElseBranch::Block(block)) => statement_branches(&block.stmts),
        Some(ElseBranch::If(inner)) => if_chain_branches(inner),
        None => 0,
    };

    1 + statement_branches(&if_stmt.then_branch.stmts) + else_branches
}

/// The `?:`, `&&` and `||` in every expression of `stmts`.
fn expression_branches(stmts: &[Stmt]) -> usize {
    let mut count = 0;

    traverse::stmts(stmts, &mut |node| {
        let Node::Expr(expr) = node else {
            return;
        };

        let branches = match expr {
            Expr::Ternary(_) => true,
            Expr::Binary(binary) => matches!(
                binary.operator,
                BinaryOperator::And
                    | BinaryOperator::AndKeyword
                    | BinaryOperator::Or
                    | BinaryOperator::OrKeyword
            ),
            _ => false,
        };

        count += usize::from(branches);
    });

    count
}

#[cfg(test)]
mod tests {
    use super::{Options, RULE};
    use crate::rules::RuleOptions;
    use crate::test_support::{lint_rules, lint_rules_with};

    /// The complexity of `body` as the body of a function, when it's over the limit.
    fn complexity(body: &str) -> Option<String> {
        let src = format!("function f() {{ {body} }}");

        lint_rules(&src, &[RULE])
            .into_iter()
            .next()
            .map(|finding| finding.message)
    }

    /// Nine `if`s, which with the starting 1 is right at the limit.
    const AT_LIMIT: &str = "if (a) {} if (a) {} if (a) {} if (a) {} if (a) {} \
                            if (a) {} if (a) {} if (a) {} if (a) {}";

    #[test]
    fn uses_the_configured_limit() {
        let options = RuleOptions {
            complex_function: Options { max_complexity: 2 },
            ..RuleOptions::default()
        };

        let findings = lint_rules_with("function f() { if (a && b) {} }", &[RULE], &options);
        assert_eq!(findings.len(), 1);
        assert_eq!(
            findings[0].message,
            "`f` has a cyclomatic complexity of 3, more than 2"
        );

        assert!(lint_rules_with("function f() { if (a) {} }", &[RULE], &options).is_empty());
    }

    #[test]
    fn flags_the_example_from_the_docs() {
        let src = "function onUpdate(dc as Dc) as Void {
    if (a) {}
    if (b && c) {}
    for (var i = 0; i < n; i++) {
        if (d || e) {}
    }
    switch (f) {
        case 1:
        case 2:
        case 3:
            break;
    }
    var g = h ? 1 : 2;
}
";
        let findings = lint_rules(src, &[RULE]);

        assert_eq!(findings.len(), 1);
        assert_eq!(
            findings[0].message,
            "`onUpdate` has a cyclomatic complexity of 11, more than 10"
        );
    }

    #[test]
    fn leaves_a_function_at_the_limit() {
        assert_eq!(complexity(AT_LIMIT), None);
    }

    #[test]
    fn counts_each_kind_of_branch() {
        for extra in [
            "if (a) {}",
            "if (a) {} else if (b) {}",
            "while (a) {}",
            "do {} while (a);",
            "for (;;) {}",
            "switch (a) { case 1: break; }",
            "switch (a) { case instanceof Foo: break; }",
            "try {} catch (e) {}",
            "return a ? 1 : 2;",
            "return a && b;",
            "return a and b;",
            "return a || b;",
            "return a or b;",
            "if (a) { if (b) {} }",
            "while (a) { if (b) {} }",
            "switch (a) { default: if (b) {} }",
            "try { if (a) {} } catch (e) {}",
            "try { } finally { if (a) {} }",
            "g(a ? 1 : 2);",
        ] {
            let body = format!("{AT_LIMIT} {extra}");

            assert!(complexity(&body).is_some(), "{extra}");
        }
    }

    #[test]
    fn else_default_and_other_operators_add_nothing() {
        let eight_ifs = AT_LIMIT.replacen("if (a) {} ", "", 1);

        for extra in [
            "if (a) {} else {}",
            "switch (b) { case 1: break; default: break; }",
            "return a & b | c ? 1 : 2;",
            "{ if (a) {} }",
        ] {
            assert_eq!(complexity(&format!("{eight_ifs} {extra}")), None, "{extra}");
        }
    }

    #[test]
    fn is_off_by_default() {
        let rule = crate::rules::find(RULE).expect("listed");

        assert!(!rule.enabled_by_default);
    }
}
