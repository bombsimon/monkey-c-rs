//! Whether control can get past a statement, for rules about code that never runs or that runs
//! on into the next `case`.
use monkey_c_parser::ast::{
    CaseLabel, ElseBranch, Expr, IfStmt, LiteralValue, Stmt, SwitchStmt, TryStmt,
};

/// What makes `stmt` never finish, as prose for the message, or `None` when it can finish.
pub fn never_finishes(stmt: &Stmt) -> Option<&'static str> {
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

pub fn stmts_never_finish(stmts: &[Stmt]) -> bool {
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
