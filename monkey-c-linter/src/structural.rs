//! Comparing expressions by what they say rather than where they are, for rules that look for
//! repeated code like a duplicated condition or `case` label.
use monkey_c_parser::ast::{CallArg, Expr, Type, TypeKind, UnaryOperator};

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
        (Expr::Assign(x), Expr::Assign(y)) => {
            x.operator == y.operator && expr_eq(&x.target, &y.target) && expr_eq(&x.value, &y.value)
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
                && match (&x.element_type, &y.element_type) {
                    (None, None) => true,
                    (Some(p), Some(q)) => type_eq(p, q),
                    _ => false,
                }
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
        _ => false,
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
        _ => false,
    }
}

/// Whether `expr` contains a function call or `new` anywhere in its subtree —
/// either of which can carry side effects.
pub fn contains_call(expr: &Expr) -> bool {
    match expr {
        Expr::Call(_) | Expr::New(_) => true,
        Expr::Unary(u) => contains_call(&u.operand),
        Expr::Binary(b) => contains_call(&b.left) || contains_call(&b.right),
        Expr::Ternary(t) => {
            contains_call(&t.condition)
                || contains_call(&t.then_expr)
                || contains_call(&t.else_expr)
        }
        Expr::Assign(a) => contains_call(&a.target) || contains_call(&a.value),
        Expr::Member(m) => contains_call(&m.object),
        Expr::Index(i) => contains_call(&i.object) || contains_call(&i.index),
        Expr::NewArray(n) => contains_call(&n.size),
        Expr::TypeCast(t) => contains_call(&t.expr),
        Expr::Array(a) => a.entries.iter().any(|e| contains_call(&e.value)),
        Expr::Dict(d) => d
            .entries
            .iter()
            .any(|e| contains_call(&e.key) || contains_call(&e.value)),
        Expr::Paren(p) => contains_call(&p.inner),
        Expr::Lit(_) | Expr::Ident(_) | Expr::Me(_) | Expr::Self_(_) | Expr::Bling(_) => false,
    }
}

/// Whether evaluating `expr` twice gives the same value without changing anything, so no call,
/// `new`, assignment or `++` / `--`. Array and dictionary literals build a new object each time, so
/// they're not pure either.
pub fn is_pure(expr: &Expr) -> bool {
    match expr {
        Expr::Ident(_) | Expr::Lit(_) | Expr::Me(_) | Expr::Self_(_) | Expr::Bling(_) => true,
        Expr::Member(m) => is_pure(&m.object),
        Expr::Index(i) => is_pure(&i.object) && is_pure(&i.index),
        Expr::Paren(p) => is_pure(&p.inner),
        Expr::Binary(b) => is_pure(&b.left) && is_pure(&b.right),
        Expr::Unary(u) => {
            !matches!(
                u.operator,
                UnaryOperator::PreInc
                    | UnaryOperator::PreDec
                    | UnaryOperator::PostInc
                    | UnaryOperator::PostDec,
            ) && is_pure(&u.operand)
        }
        Expr::Ternary(t) => is_pure(&t.condition) && is_pure(&t.then_expr) && is_pure(&t.else_expr),
        Expr::TypeCast(t) => is_pure(&t.expr),
        Expr::Call(_)
        | Expr::New(_)
        | Expr::NewArray(_)
        | Expr::Assign(_)
        | Expr::Array(_)
        | Expr::Dict(_) => false,
    }
}
