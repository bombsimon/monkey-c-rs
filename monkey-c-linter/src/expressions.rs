//! Small questions about expressions that several rules ask when rewriting them.
use monkey_c_parser::ast::{Expr, LiteralValue};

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

/// `text`, the source of `expr`, with a `!` in front. Unary `!` binds tighter than every binary
/// operator and than `?:`, so an `expr` that is one of those gets parentheses to keep its grouping.
pub fn negated(expr: &Expr, text: &str) -> String {
    let needs_parens = matches!(
        expr,
        Expr::Binary(_) | Expr::Ternary(_) | Expr::Assign(_) | Expr::TypeCast(_)
    );

    if needs_parens {
        format!("!({text})")
    } else {
        format!("!{text}")
    }
}

#[cfg(test)]
mod tests {
    use monkey_c_parser::ast::{Ast, Expr, Stmt};
    use monkey_c_parser::parser::Parser;

    use super::{bool_literal, negated};

    /// `check` applied to `source`, parsed as the only statement of a function.
    fn with_expr<T>(source: &str, check: impl Fn(&Expr) -> T) -> T {
        let src = format!("function f() {{ {source}; }}");
        let output = Parser::new(&src).parse().expect("parse");

        let Ast::Document(nodes, _) = &output.ast else {
            panic!("a document");
        };
        let Some(Ast::Function(function)) = nodes.first() else {
            panic!("a function");
        };
        let Some(Stmt::Expr(statement)) =
            function.body.as_ref().and_then(|body| body.stmts.first())
        else {
            panic!("an expression statement");
        };

        check(&statement.expr)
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
        ] {
            assert_eq!(with_expr(source, |expr| negated(expr, source)), expected);
        }
    }
}
