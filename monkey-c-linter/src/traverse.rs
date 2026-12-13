//! A plain walk over a function body for rules that need to look at the whole body at once, like
//! collecting everything a class assigns before deciding what to report.
use monkey_c_parser::ast::{
    Assignment, CaseLabel, ElseBranch, Expr, ForInit, IfStmt, Stmt, VarDecl,
};

/// A node reached while walking a body.
pub enum Node<'a> {
    Var(&'a VarDecl),
    /// Reached before the expressions inside it.
    Assignment(&'a Assignment),
    Expr(&'a Expr),
}

/// Calls `visit` for every `var` declaration, assignment and expression in `stmts`, nested ones
/// included.
pub fn stmts<'a>(stmts: &'a [Stmt], visit: &mut impl FnMut(Node<'a>)) {
    for stmt in stmts {
        statement(stmt, visit);
    }
}

fn statement<'a>(stmt: &'a Stmt, visit: &mut impl FnMut(Node<'a>)) {
    match stmt {
        Stmt::Block(block) => stmts(&block.stmts, visit),
        Stmt::If(if_stmt) => if_chain(if_stmt, visit),
        Stmt::While(while_stmt) => {
            expression(&while_stmt.condition.inner, visit);
            stmts(&while_stmt.body.stmts, visit);
        }
        Stmt::DoWhile(do_while) => {
            stmts(&do_while.body.stmts, visit);
            expression(&do_while.condition.inner, visit);
        }
        Stmt::For(for_stmt) => {
            let header = &for_stmt.header.inner;

            match &header.init {
                Some(ForInit::Var(decl)) => var_decl(decl, visit),
                Some(ForInit::Assignments(assignments)) => {
                    for assignment in assignments {
                        assign(assignment, visit);
                    }
                }
                None => {}
            }

            if let Some(condition) = &header.condition {
                expression(condition, visit);
            }

            for update in header.update.iter().flatten() {
                assign(update, visit);
            }

            stmts(&for_stmt.body.stmts, visit);
        }
        Stmt::Switch(switch) => {
            expression(&switch.discriminant.inner, visit);

            for case in &switch.cases {
                if let CaseLabel::Value(label) = &case.label {
                    expression(label, visit);
                }

                stmts(&case.stmts, visit);
            }
        }
        Stmt::Try(try_stmt) => {
            stmts(&try_stmt.body.stmts, visit);

            for catch in &try_stmt.catches {
                stmts(&catch.body.stmts, visit);
            }

            if let Some(finally) = &try_stmt.finally {
                stmts(&finally.stmts, visit);
            }
        }
        Stmt::Throw(throw) => expression(&throw.value, visit),
        Stmt::Return(return_stmt) => {
            if let Some(value) = &return_stmt.value {
                expression(value, visit);
            }
        }
        Stmt::Var(decl) => var_decl(decl, visit),
        Stmt::Assignment(assignment_stmt) => assign(&assignment_stmt.assignment, visit),
        Stmt::Expr(expr_stmt) => expression(&expr_stmt.expr, visit),
        Stmt::Break(_) | Stmt::Continue(_) => {}
    }
}

fn if_chain<'a>(if_stmt: &'a IfStmt, visit: &mut impl FnMut(Node<'a>)) {
    expression(&if_stmt.condition.inner, visit);
    stmts(&if_stmt.then_branch.stmts, visit);

    match &if_stmt.else_branch {
        Some(ElseBranch::Block(block)) => stmts(&block.stmts, visit),
        Some(ElseBranch::If(inner)) => if_chain(inner, visit),
        None => {}
    }
}

/// Calls `visit` for `expr` and every expression nested in it.
pub fn expr<'a>(expr: &'a Expr, visit: &mut impl FnMut(Node<'a>)) {
    expression(expr, visit);
}

fn var_decl<'a>(decl: &'a VarDecl, visit: &mut impl FnMut(Node<'a>)) {
    visit(Node::Var(decl));

    for binding in &decl.bindings {
        if let Some(initializer) = &binding.initializer {
            expression(initializer, visit);
        }
    }
}

fn assign<'a>(assignment: &'a Assignment, visit: &mut impl FnMut(Node<'a>)) {
    visit(Node::Assignment(assignment));

    match assignment {
        Assignment::Assign(assign) => {
            expression(&assign.target, visit);
            expression(&assign.value, visit);
        }
        Assignment::Increment(increment) => expression(&increment.target, visit),
    }
}

fn expression<'a>(expr: &'a Expr, visit: &mut impl FnMut(Node<'a>)) {
    visit(Node::Expr(expr));

    match expr {
        Expr::Binary(binary) => {
            expression(&binary.left, visit);
            expression(&binary.right, visit);
        }
        Expr::Unary(unary) => expression(&unary.operand, visit),
        Expr::Ternary(ternary) => {
            expression(&ternary.condition, visit);
            expression(&ternary.then_expr, visit);
            expression(&ternary.else_expr, visit);
        }
        Expr::Call(call) => {
            expression(&call.callee, visit);

            for arg in &call.args {
                expression(&arg.value, visit);
            }
        }
        Expr::Member(member) => expression(&member.object, visit),
        Expr::Index(index) => {
            expression(&index.object, visit);
            expression(&index.index, visit);
        }
        Expr::New(new) => {
            for arg in &new.args {
                expression(&arg.value, visit);
            }
        }
        Expr::NewArray(new_array) => expression(&new_array.size, visit),
        Expr::TypeCast(cast) => expression(&cast.expr, visit),
        Expr::Array(array) => {
            for entry in &array.entries {
                expression(&entry.value, visit);
            }
        }
        Expr::Dict(dict) => {
            for entry in &dict.entries {
                expression(&entry.key, visit);
                expression(&entry.value, visit);
            }
        }
        Expr::Paren(paren) => expression(&paren.inner, visit),
        Expr::Lit(_) | Expr::Ident(_) | Expr::Me(_) | Expr::Self_(_) | Expr::Bling(_) => {}
    }
}
