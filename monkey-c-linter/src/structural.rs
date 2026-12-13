//! Comparing code by what it says rather than where it is, for rules that look for repeated code
//! like a duplicated condition, `case` label or branch.
use monkey_c_parser::ast::{
    Assignment, Binding, CallArg, CaseLabel, ElseBranch, Expr, ForInit, IfStmt, Stmt, Type,
    TypeKind, VarDecl,
};

/// Structural equality of two expressions, ignoring source spans (and other position-only fields).
/// The derived `PartialEq` can't be used because it compares spans, which differ for two copies at
/// different offsets.
pub fn expr_eq(a: &Expr, b: &Expr) -> bool {
    match (a, b) {
        (Expr::Binary(x), Expr::Binary(y)) => {
            x.operator == y.operator && expr_eq(&x.left, &y.left) && expr_eq(&x.right, &y.right)
        }
        (Expr::Unary(x), Expr::Unary(y)) => {
            x.operator == y.operator && expr_eq(&x.operand, &y.operand)
        }
        (Expr::Ternary(x), Expr::Ternary(y)) => {
            expr_eq(&x.condition, &y.condition)
                && expr_eq(&x.then_expr, &y.then_expr)
                && expr_eq(&x.else_expr, &y.else_expr)
        }
        (Expr::Call(x), Expr::Call(y)) => {
            expr_eq(&x.callee, &y.callee) && args_eq(&x.args, &y.args)
        }
        (Expr::Member(x), Expr::Member(y)) => {
            x.property == y.property && expr_eq(&x.object, &y.object)
        }
        (Expr::Index(x), Expr::Index(y)) => {
            expr_eq(&x.object, &y.object) && expr_eq(&x.index, &y.index)
        }
        (Expr::New(x), Expr::New(y)) => x.class == y.class && args_eq(&x.args, &y.args),
        (Expr::NewArray(x), Expr::NewArray(y)) => {
            x.is_byte_array == y.is_byte_array
                && expr_eq(&x.size, &y.size)
                && option_eq(x.element_type.as_ref(), y.element_type.as_ref(), type_eq)
        }
        (Expr::TypeCast(x), Expr::TypeCast(y)) => {
            type_eq(&x.target_type, &y.target_type) && expr_eq(&x.expr, &y.expr)
        }
        (Expr::Array(x), Expr::Array(y)) => {
            x.is_byte_array == y.is_byte_array
                && x.entries.len() == y.entries.len()
                && x.entries
                    .iter()
                    .zip(&y.entries)
                    .all(|(p, q)| expr_eq(&p.value, &q.value))
        }
        (Expr::Dict(x), Expr::Dict(y)) => {
            x.entries.len() == y.entries.len()
                && x.entries
                    .iter()
                    .zip(&y.entries)
                    .all(|(p, q)| expr_eq(&p.key, &q.key) && expr_eq(&p.value, &q.value))
        }
        (Expr::Lit(x), Expr::Lit(y)) => x.value == y.value,
        (Expr::Ident(x), Expr::Ident(y)) => x.name == y.name,
        (Expr::Paren(x), Expr::Paren(y)) => expr_eq(&x.inner, &y.inner),
        (Expr::Me(_), Expr::Me(_))
        | (Expr::Self_(_), Expr::Self_(_))
        | (Expr::Bling(_), Expr::Bling(_)) => true,
        (
            Expr::Binary(_)
            | Expr::Unary(_)
            | Expr::Ternary(_)
            | Expr::Call(_)
            | Expr::Member(_)
            | Expr::Index(_)
            | Expr::New(_)
            | Expr::NewArray(_)
            | Expr::TypeCast(_)
            | Expr::Array(_)
            | Expr::Dict(_)
            | Expr::Lit(_)
            | Expr::Ident(_)
            | Expr::Paren(_)
            | Expr::Me(_)
            | Expr::Self_(_)
            | Expr::Bling(_),
            _,
        ) => false,
    }
}

/// Structural equality of two lists of statements, ignoring spans and comments, so two blocks
/// written the same way at different places compare equal.
pub fn stmts_eq(a: &[Stmt], b: &[Stmt]) -> bool {
    a.len() == b.len() && a.iter().zip(b).all(|(x, y)| stmt_eq(x, y))
}

fn stmt_eq(a: &Stmt, b: &Stmt) -> bool {
    match (a, b) {
        (Stmt::Break(_), Stmt::Break(_)) | (Stmt::Continue(_), Stmt::Continue(_)) => true,
        (Stmt::Block(x), Stmt::Block(y)) => stmts_eq(&x.stmts, &y.stmts),
        (Stmt::If(x), Stmt::If(y)) => if_eq(x, y),
        (Stmt::While(x), Stmt::While(y)) => {
            expr_eq(&x.condition.inner, &y.condition.inner)
                && stmts_eq(&x.body.stmts, &y.body.stmts)
        }
        (Stmt::DoWhile(x), Stmt::DoWhile(y)) => {
            expr_eq(&x.condition.inner, &y.condition.inner)
                && stmts_eq(&x.body.stmts, &y.body.stmts)
        }
        (Stmt::For(x), Stmt::For(y)) => {
            let (p, q) = (&x.header.inner, &y.header.inner);

            let init_eq = match (&p.init, &q.init) {
                (None, None) => true,
                (Some(ForInit::Var(v)), Some(ForInit::Var(w))) => var_decl_eq(v, w),
                (Some(ForInit::Assignments(v)), Some(ForInit::Assignments(w))) => {
                    assignments_eq(v, w)
                }
                (Some(ForInit::Var(_) | ForInit::Assignments(_)) | None, _) => false,
            };

            init_eq
                && option_eq(p.condition.as_ref(), q.condition.as_ref(), expr_eq)
                && option_eq(p.update.as_ref(), q.update.as_ref(), |v, w| {
                    assignments_eq(v, w)
                })
                && stmts_eq(&x.body.stmts, &y.body.stmts)
        }
        (Stmt::Return(x), Stmt::Return(y)) => {
            option_eq(x.value.as_ref(), y.value.as_ref(), expr_eq)
        }
        (Stmt::Switch(x), Stmt::Switch(y)) => {
            expr_eq(&x.discriminant.inner, &y.discriminant.inner)
                && x.cases.len() == y.cases.len()
                && x.cases
                    .iter()
                    .zip(&y.cases)
                    .all(|(p, q)| case_label_eq(&p.label, &q.label) && stmts_eq(&p.stmts, &q.stmts))
        }
        (Stmt::Try(x), Stmt::Try(y)) => {
            stmts_eq(&x.body.stmts, &y.body.stmts)
                && x.catches.len() == y.catches.len()
                && x.catches.iter().zip(&y.catches).all(|(p, q)| {
                    p.binding == q.binding
                        && option_eq(p.type_filter.as_ref(), q.type_filter.as_ref(), type_eq)
                        && stmts_eq(&p.body.stmts, &q.body.stmts)
                })
                && option_eq(x.finally.as_ref(), y.finally.as_ref(), |p, q| {
                    stmts_eq(&p.stmts, &q.stmts)
                })
        }
        (Stmt::Throw(x), Stmt::Throw(y)) => expr_eq(&x.value, &y.value),
        (Stmt::Var(x), Stmt::Var(y)) => var_decl_eq(x, y),
        (Stmt::Assignment(x), Stmt::Assignment(y)) => assignment_eq(&x.assignment, &y.assignment),
        (Stmt::Expr(x), Stmt::Expr(y)) => expr_eq(&x.expr, &y.expr),
        (
            Stmt::Break(_)
            | Stmt::Continue(_)
            | Stmt::Block(_)
            | Stmt::If(_)
            | Stmt::While(_)
            | Stmt::DoWhile(_)
            | Stmt::For(_)
            | Stmt::Return(_)
            | Stmt::Switch(_)
            | Stmt::Try(_)
            | Stmt::Throw(_)
            | Stmt::Var(_)
            | Stmt::Assignment(_)
            | Stmt::Expr(_),
            _,
        ) => false,
    }
}

fn if_eq(a: &IfStmt, b: &IfStmt) -> bool {
    let else_eq = match (&a.else_branch, &b.else_branch) {
        (None, None) => true,
        (Some(ElseBranch::Block(x)), Some(ElseBranch::Block(y))) => stmts_eq(&x.stmts, &y.stmts),
        (Some(ElseBranch::If(x)), Some(ElseBranch::If(y))) => if_eq(x, y),
        (Some(ElseBranch::Block(_) | ElseBranch::If(_)) | None, _) => false,
    };

    else_eq
        && expr_eq(&a.condition.inner, &b.condition.inner)
        && stmts_eq(&a.then_branch.stmts, &b.then_branch.stmts)
}

fn case_label_eq(a: &CaseLabel, b: &CaseLabel) -> bool {
    match (a, b) {
        (CaseLabel::Value(x), CaseLabel::Value(y)) => expr_eq(x, y),
        (CaseLabel::InstanceOf(x), CaseLabel::InstanceOf(y)) => type_eq(x, y),
        (CaseLabel::Default, CaseLabel::Default) => true,
        (CaseLabel::Value(_) | CaseLabel::InstanceOf(_) | CaseLabel::Default, _) => false,
    }
}

fn var_decl_eq(a: &VarDecl, b: &VarDecl) -> bool {
    a.modifiers.visibility() == b.modifiers.visibility()
        && a.modifiers.is_static() == b.modifiers.is_static()
        && a.bindings.len() == b.bindings.len()
        && a.bindings
            .iter()
            .zip(&b.bindings)
            .all(|(x, y)| binding_eq(x, y))
}

fn binding_eq(a: &Binding, b: &Binding) -> bool {
    a.name.node == b.name.node
        && option_eq(a.type_.as_ref(), b.type_.as_ref(), type_eq)
        && option_eq(a.initializer.as_deref(), b.initializer.as_deref(), expr_eq)
}

fn assignments_eq(a: &[Assignment], b: &[Assignment]) -> bool {
    a.len() == b.len() && a.iter().zip(b).all(|(x, y)| assignment_eq(x, y))
}

fn assignment_eq(a: &Assignment, b: &Assignment) -> bool {
    match (a, b) {
        (Assignment::Assign(x), Assignment::Assign(y)) => {
            x.operator == y.operator && expr_eq(&x.target, &y.target) && expr_eq(&x.value, &y.value)
        }
        (Assignment::Increment(x), Assignment::Increment(y)) => {
            x.operator == y.operator && x.prefix == y.prefix && expr_eq(&x.target, &y.target)
        }
        (Assignment::Assign(_) | Assignment::Increment(_), _) => false,
    }
}

fn option_eq<T: ?Sized>(a: Option<&T>, b: Option<&T>, eq: impl Fn(&T, &T) -> bool) -> bool {
    match (a, b) {
        (None, None) => true,
        (Some(x), Some(y)) => eq(x, y),
        (Some(_), None) | (None, Some(_)) => false,
    }
}

fn args_eq(a: &[CallArg], b: &[CallArg]) -> bool {
    a.len() == b.len() && a.iter().zip(b).all(|(x, y)| expr_eq(&x.value, &y.value))
}

/// Structural equality of two type annotations, ignoring spans. Used for the `Type` carried by
/// `as`-casts, typed `new` allocations and `instanceof` labels.
pub fn type_eq(a: &Type, b: &Type) -> bool {
    a.optional == b.optional
        && type_kind_eq(&a.kind, &b.kind)
        && a.alternatives.len() == b.alternatives.len()
        && a.alternatives
            .iter()
            .zip(&b.alternatives)
            .all(|(p, q)| type_eq(&p.type_, &q.type_))
}

fn type_kind_eq(a: &TypeKind, b: &TypeKind) -> bool {
    match (a, b) {
        (
            TypeKind::Named {
                ident: ia,
                generic_params: ga,
            },
            TypeKind::Named {
                ident: ib,
                generic_params: gb,
            },
        ) => ia == ib && ga.len() == gb.len() && ga.iter().zip(gb).all(|(p, q)| type_eq(p, q)),
        (TypeKind::Tuple { elements: ea }, TypeKind::Tuple { elements: eb }) => {
            ea.len() == eb.len() && ea.iter().zip(eb).all(|(p, q)| type_eq(p, q))
        }
        (TypeKind::Group(ga), TypeKind::Group(gb)) => type_eq(&ga.inner, &gb.inner),
        // `Dict` / `Interface` / `Method` carry richer payloads (members, parameters) that are
        // vanishingly rare as cast targets inside a condition. Treat them as not-equal so the lint
        // never warns on a pair it can't cheaply prove identical.
        (TypeKind::Dict { .. } | TypeKind::Interface { .. } | TypeKind::Method { .. }, _) => false,
        (TypeKind::Named { .. } | TypeKind::Tuple { .. } | TypeKind::Group(_), _) => false,
    }
}

/// The items of `items` that equal an earlier one by `eq`, in order, like a repeated `case` label.
pub fn repeats<'a, T>(
    items: impl IntoIterator<Item = &'a T>,
    eq: impl Fn(&T, &T) -> bool,
) -> Vec<&'a T> {
    let mut seen: Vec<&T> = Vec::new();
    let mut repeated = Vec::new();

    for item in items {
        if seen.iter().any(|earlier| eq(earlier, item)) {
            repeated.push(item);
        } else {
            seen.push(item);
        }
    }

    repeated
}

/// `expr` without any parentheses around it.
pub fn strip_parens(expr: &Expr) -> &Expr {
    if let Expr::Paren(paren) = expr {
        return strip_parens(&paren.inner);
    }

    expr
}

/// Whether evaluating `expr` twice gives the same value without changing anything, so no call or
/// `new`. Array and dictionary literals build a new object each time, so they're not pure either.
pub fn is_pure(expr: &Expr) -> bool {
    match expr {
        Expr::Ident(_) | Expr::Lit(_) | Expr::Me(_) | Expr::Self_(_) | Expr::Bling(_) => true,
        Expr::Member(m) => is_pure(&m.object),
        Expr::Index(i) => is_pure(&i.object) && is_pure(&i.index),
        Expr::Paren(p) => is_pure(&p.inner),
        Expr::Binary(b) => is_pure(&b.left) && is_pure(&b.right),
        Expr::Unary(u) => is_pure(&u.operand),
        Expr::Ternary(t) => is_pure(&t.condition) && is_pure(&t.then_expr) && is_pure(&t.else_expr),
        Expr::TypeCast(t) => is_pure(&t.expr),
        Expr::Call(_) | Expr::New(_) | Expr::NewArray(_) | Expr::Array(_) | Expr::Dict(_) => false,
    }
}

#[cfg(test)]
mod tests {
    use super::repeats;

    #[test]
    fn repeats_lists_each_later_copy_once() {
        let items = [1, 2, 1, 3, 2, 1];

        assert_eq!(repeats(&items, |a, b| a == b), [&1, &2, &1]);
    }
}
