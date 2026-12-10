//! `unreachable-code` - flag statements that come after one that never finishes, in the same block.
//!
//! ```monkeyc
//! function onUpdate(dc as Dc) as Void {
//!     drawBackground(dc);
//!     return;
//!
//!     drawSteps(dc); // never runs
//! }
//! ```
//!
//! A statement never finishes when it's a `return`, `throw`, `break` or `continue`, an `if` whose
//! every branch never finishes, or a loop like `while (true)` that nothing breaks out of. Only a
//! literal `true` (or a missing `for` condition) makes a loop endless, since anything else needs
//! evaluating. A `switch` never finishes when it has a `default`, its last arm never finishes
//! (earlier arms fall through to it) and no `break` leaves it.
use monkey_c_parser::ast::{
    CaseLabel, ElseBranch, Expr, IfStmt, LiteralValue, Span, Stmt, SwitchStmt, TryStmt,
};

use crate::Diagnostic;
use crate::visit::LintContext;

pub const RULE: &str = "unreachable-code";

/// Checks one list of statements, such as a block or a `case` arm. Reports everything after the
/// first statement that never finishes as one finding.
pub fn check_stmts(stmts: &[Stmt], _ctx: &LintContext) -> Option<Diagnostic> {
    let (index, reason) = stmts
        .iter()
        .enumerate()
        .find_map(|(index, stmt)| never_finishes(stmt).map(|reason| (index, reason)))?;

    let first = stmts.get(index + 1)?;
    let last = stmts.last()?;

    Some(Diagnostic {
        rule: RULE,
        message: format!("this code can never run, since it comes after {reason}"),
        span: Span {
            start: first.span().start,
            end: last.span().end,
        },
        fix: None,
    })
}

/// What makes `stmt` never finish, as prose for the message, or `None` when it can finish.
fn never_finishes(stmt: &Stmt) -> Option<&'static str> {
    match stmt {
        Stmt::Return(_) => Some("a `return`"),
        Stmt::Throw(_) => Some("a `throw`"),
        Stmt::Break(_) => Some("a `break`"),
        Stmt::Continue(_) => Some("a `continue`"),
        Stmt::Block(block) => {
            stmts_never_finish(&block.stmts).then_some("a block that never finishes")
        }
        Stmt::If(s) => if_never_finishes(s).then_some("an `if` where every branch exits"),
        Stmt::While(s) => (is_true(&s.condition.inner) && !breaks_out(&s.body.stmts))
            .then_some("a loop that never ends"),
        Stmt::DoWhile(s) => (is_true(&s.condition.inner) && !breaks_out(&s.body.stmts))
            .then_some("a loop that never ends"),
        Stmt::For(s) => {
            let endless = s.header.inner.condition.as_ref().is_none_or(is_true);

            (endless && !breaks_out(&s.body.stmts)).then_some("a loop that never ends")
        }
        Stmt::Switch(s) => switch_never_finishes(s).then_some("a `switch` where every arm exits"),
        Stmt::Try(s) => try_never_finishes(s).then_some("a `try` that always exits"),
        Stmt::Var(_) | Stmt::Expr(_) => None,
    }
}

fn stmts_never_finish(stmts: &[Stmt]) -> bool {
    stmts.iter().any(|stmt| never_finishes(stmt).is_some())
}

/// Without a final `else`, the chain finishes whenever no condition holds.
fn if_never_finishes(s: &IfStmt) -> bool {
    if !stmts_never_finish(&s.then_branch.stmts) {
        return false;
    }

    match &s.else_branch {
        Some(ElseBranch::Block(block)) => stmts_never_finish(&block.stmts),
        Some(ElseBranch::If(inner)) => if_never_finishes(inner),
        None => false,
    }
}

/// Every arm falls through to the last one unless it leaves on its own, so only the last arm, a
/// `break` out of the `switch` and a missing `default` can let it finish.
fn switch_never_finishes(s: &SwitchStmt) -> bool {
    let has_default = s
        .cases
        .iter()
        .any(|case| matches!(case.label, CaseLabel::Default));

    let Some(last) = s.cases.last() else {
        return false;
    };

    has_default
        && stmts_never_finish(&last.stmts)
        && !s.cases.iter().any(|case| breaks_out(&case.stmts))
}

/// A `finally` that never finishes overrides everything else. Otherwise the body and every
/// `catch` must never finish, since a `catch` runs after the body throws.
fn try_never_finishes(s: &TryStmt) -> bool {
    if s.finally
        .as_ref()
        .is_some_and(|finally| stmts_never_finish(&finally.stmts))
    {
        return true;
    }

    stmts_never_finish(&s.body.stmts)
        && s.catches
            .iter()
            .all(|catch| stmts_never_finish(&catch.body.stmts))
}

/// Whether a `break` in `stmts` leaves the loop or `switch` they belong to. A `break` inside a
/// nested loop or `switch` only leaves that one.
fn breaks_out(stmts: &[Stmt]) -> bool {
    stmts.iter().any(|stmt| match stmt {
        Stmt::Break(_) => true,
        Stmt::Block(block) => breaks_out(&block.stmts),
        Stmt::If(s) => if_breaks_out(s),
        Stmt::Try(s) => {
            breaks_out(&s.body.stmts)
                || s.catches.iter().any(|catch| breaks_out(&catch.body.stmts))
                || s.finally
                    .as_ref()
                    .is_some_and(|finally| breaks_out(&finally.stmts))
        }
        Stmt::While(_)
        | Stmt::DoWhile(_)
        | Stmt::For(_)
        | Stmt::Switch(_)
        | Stmt::Continue(_)
        | Stmt::Return(_)
        | Stmt::Throw(_)
        | Stmt::Var(_)
        | Stmt::Expr(_) => false,
    })
}

fn if_breaks_out(s: &IfStmt) -> bool {
    if breaks_out(&s.then_branch.stmts) {
        return true;
    }

    match &s.else_branch {
        Some(ElseBranch::Block(block)) => breaks_out(&block.stmts),
        Some(ElseBranch::If(inner)) => if_breaks_out(inner),
        None => false,
    }
}

/// Only a literal `true`, so conditions like `1 > 0` that need evaluating are left alone.
fn is_true(expr: &Expr) -> bool {
    match expr {
        Expr::Lit(lit) => lit.value == LiteralValue::Boolean(true),
        Expr::Paren(paren) => is_true(&paren.inner),
        _ => false,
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
    fn flags_everything_after_an_exit() {
        let src = "function f(dc) {
    draw(dc);
    return;

    drawSteps(dc);
    drawTime(dc);
}
";

        assert_eq!(flagged(src), ["drawSteps(dc);\n    drawTime(dc);"]);
    }

    #[test]
    fn names_what_never_finishes() {
        for (src, reason) in [
            ("function f() { return; g(); }", "a `return`"),
            ("function f() { throw new E(); g(); }", "a `throw`"),
            ("function f() { while (a) { break; g(); } }", "a `break`"),
            (
                "function f() { while (a) { continue; g(); } }",
                "a `continue`",
            ),
            (
                "function f() { if (a) { return; } else { return; } g(); }",
                "an `if` where every branch exits",
            ),
            (
                "function f() { while (true) { } g(); }",
                "a loop that never ends",
            ),
            (
                "function f() { switch (a) { default: return; } g(); }",
                "a `switch` where every arm exits",
            ),
            (
                "function f() { try { } finally { return; } g(); }",
                "a `try` that always exits",
            ),
            (
                "function f() { { return; } g(); }",
                "a block that never finishes",
            ),
        ] {
            let findings = lint_rules(src, &[RULE]);

            assert_eq!(findings.len(), 1, "{src}");
            assert_eq!(
                findings[0].message,
                format!("this code can never run, since it comes after {reason}"),
            );
        }
    }

    #[test]
    fn flags_an_if_chain_where_every_branch_exits() {
        let src = "function label(value) {
    if (value == null) {
        return \"--\";
    } else if (value == 0) {
        throw new E();
    } else {
        return value.toString();
    }

    return \"\";
}
";

        assert_eq!(flagged(src), ["return \"\";"]);
    }

    #[test]
    fn flags_endless_loops() {
        for src in [
            "function f() { while (true) { g(); } h(); }",
            "function f() { while ((true)) { g(); } h(); }",
            "function f() { do { g(); } while (true); h(); }",
            "function f() { for (;;) { g(); } h(); }",
            "function f() { for (var i = 0; true; i++) { g(); } h(); }",
            // A `break` in a nested loop or `switch` only leaves that one.
            "function f() { while (true) { while (a) { break; } } h(); }",
            "function f() { while (true) { switch (a) { case 1: break; } } h(); }",
            "function f() { while (true) { if (a) { continue; } } h(); }",
        ] {
            assert_eq!(flagged(src), ["h();"], "{src}");
        }
    }

    #[test]
    fn flags_a_switch_where_every_arm_exits() {
        for src in [
            "function f() { switch (a) { case 1: return 1; default: return 2; } h(); }",
            // The first arm falls through to the `default`.
            "function f() { switch (a) { case 1: g(); default: return 2; } h(); }",
            "function f() { while (b) { switch (a) { default: continue; } h(); } }",
        ] {
            assert_eq!(flagged(src), ["h();"], "{src}");
        }
    }

    #[test]
    fn flags_inside_nested_blocks() {
        for src in [
            "function f() { if (a) { return; h(); } }",
            "function f() { switch (a) { case 1: break; h(); } }",
            "function f() { try { throw new E(); h(); } catch (e) { } }",
            "function f() { for (var i = 0; i < 3; i++) { continue; h(); } }",
        ] {
            assert_eq!(flagged(src), ["h();"], "{src}");
        }
    }

    #[test]
    fn leaves_code_that_can_run() {
        for src in [
            "function f() { g(); return; }",
            "function f() { if (a) { return; } g(); }",
            "function f() { if (a) { return; } else if (b) { return; } g(); }",
            "function f() { if (a) { g(); } else { return; } h(); }",
            // Conditions that need evaluating are left alone.
            "function f() { if (false) { g(); } h(); }",
            "function f() { while (1 > 0) { g(); } h(); }",
            "function f() { while (x) { g(); } h(); }",
            "function f() { do { return; } while (x); h(); }",
            // A `break` leaves the endless loop.
            "function f() { while (true) { if (a) { break; } } h(); }",
            "function f() { for (;;) { try { break; } catch (e) { } } h(); }",
            "function f() { do { break; } while (true); h(); }",
            // A `switch` can finish without a `default`, through a `break` or off its last arm.
            "function f() { switch (a) { case 1: return 1; } h(); }",
            "function f() { switch (a) { case 1: break; default: return 2; } h(); }",
            "function f() { switch (a) { default: return 2; case 1: g(); } h(); }",
            "function f() { switch (a) { case 1: return 1; default: } h(); }",
            // A `catch` runs after the body throws.
            "function f() { try { return; } catch (e) { g(); } h(); }",
            "function f() { try { g(); } finally { h(); } i(); }",
        ] {
            assert!(flagged(src).is_empty(), "{src}");
        }
    }

    #[test]
    fn flags_after_a_try_where_every_path_exits() {
        let src = "function f() { try { return 1; } catch (e) { throw e; } h(); }";

        assert_eq!(flagged(src), ["h();"]);
    }
}
