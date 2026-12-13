//! Small questions about expressions that several rules ask when rewriting them.
use monkey_c_parser::ast::{BinaryOperator, Expr, LiteralValue};

/// The value of `expr` when it's a `true` or `false` literal.
pub fn bool_literal(expr: &Expr) -> Option<bool> {
    match expr {
        Expr::Lit(lit) => match lit.value {
            LiteralValue::Boolean(value) => Some(value),
            _ => None,
        },
        _ => None,
    }
}

/// How tightly a prefix operator like `!` or `-` holds its operand.
pub const PREFIX_PRECEDENCE: u8 = 7;

/// How tightly `operator` holds its operands, on the same scale as [`precedence`].
pub fn binary_precedence(operator: &BinaryOperator) -> u8 {
    1 + operator.precedence()
}

/// How tightly the operator at the top of `expr` holds its operands, higher binding tighter. `None`
/// for an expression without one, like a call or a literal, which never needs parentheses.
pub fn precedence(expr: &Expr) -> Option<u8> {
    match expr {
        Expr::Ternary(_) => Some(1),
        Expr::Binary(binary) => Some(binary_precedence(&binary.operator)),
        Expr::Unary(_) => Some(PREFIX_PRECEDENCE),
        Expr::TypeCast(_) => Some(PREFIX_PRECEDENCE + 1),
        _ => None,
    }
}

/// Whether `expr` needs parentheses to keep its grouping as the operand of an operator that binds
/// with `operator_precedence`.
pub fn binds_looser_than(expr: &Expr, operator_precedence: u8) -> bool {
    precedence(expr).is_some_and(|precedence| precedence < operator_precedence)
}

/// `text`, the source of `expr`, with a `!` in front. A cast binds tighter than `!`, but `!x as
/// Boolean` reads like a cast of `!x`, so it gets parentheses too.
pub fn negated(expr: &Expr, text: &str) -> String {
    let needs_parens =
        binds_looser_than(expr, PREFIX_PRECEDENCE) || matches!(expr, Expr::TypeCast(_));

    if needs_parens {
        format!("!({text})")
    } else {
        format!("!{text}")
    }
}

#[cfg(test)]
mod tests {
    use monkey_c_parser::ast::{BinaryOperator, Expr, ReturnStmt, Stmt};

    use super::{PREFIX_PRECEDENCE, binary_precedence, binds_looser_than, bool_literal, negated};
    use crate::test_support::with_first_stmt;

    /// `check` applied to `source`, parsed as the value a function returns.
    fn with_expr<T>(source: &str, check: impl Fn(&Expr) -> T) -> T {
        with_first_stmt(&format!("return {source};"), |stmt| {
            let Stmt::Return(ReturnStmt {
                value: Some(value), ..
            }) = stmt
            else {
                panic!("a return statement");
            };

            check(value)
        })
    }

    #[test]
    fn bool_literal_reads_only_true_and_false() {
        assert_eq!(with_expr("true", bool_literal), Some(true));
        assert_eq!(with_expr("false", bool_literal), Some(false));
        assert_eq!(with_expr("1", bool_literal), None);
    }

    #[test]
    fn negated_adds_parentheses_where_needed() {
        for (source, expected) in [
            ("a", "!a"),
            ("a.b()", "!a.b()"),
            ("(a == b)", "!(a == b)"),
            ("a == b", "!(a == b)"),
            ("a ? b : c", "!(a ? b : c)"),
            ("a as Boolean", "!(a as Boolean)"),
        ] {
            assert_eq!(with_expr(source, |expr| negated(expr, source)), expected);
        }
    }

    #[test]
    fn binds_looser_than_follows_operator_precedence() {
        let and = binary_precedence(&BinaryOperator::And);

        for source in ["a || b", "a ? b : c"] {
            assert!(
                with_expr(source, |expr| binds_looser_than(expr, and)),
                "{source}"
            );
        }

        for source in [
            "a && b",
            "a == b",
            "!a",
            "a as Boolean",
            "f(a || b)",
            "(a || b)",
        ] {
            assert!(
                !with_expr(source, |expr| binds_looser_than(expr, and)),
                "{source}"
            );
        }
    }

    #[test]
    fn prefix_operators_bind_tighter_than_every_binary_operator() {
        use BinaryOperator::*;

        for operator in [
            Add, Sub, Mul, Div, Mod, Eq, NotEq, Lt, LtEq, Gt, GtEq, InstanceOf, Has, And,
            AndKeyword, Or, OrKeyword, BitAnd, BitOr, BitXor, LeftShift, RightShift,
        ] {
            assert!(
                binary_precedence(&operator) < PREFIX_PRECEDENCE,
                "{operator:?}"
            );
        }
    }
}
