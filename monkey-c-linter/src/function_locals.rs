//! What a function declares, reads and assigns, for rules about its locals. Names are matched
//! across the whole body rather than by scope, so two locals with the same name in different
//! blocks share their reads and writes.
use std::collections::HashSet;

use monkey_c_parser::ast::{Expr, FunctionDecl, VarDecl};

use crate::structural::strip_parens;
use crate::traverse::{self, Node};

pub struct FunctionLocals<'a> {
    declarations: Vec<&'a VarDecl>,
    names: HashSet<&'a str>,
    read: HashSet<&'a str>,
    assigned: HashSet<&'a str>,
}

impl<'a> FunctionLocals<'a> {
    pub fn collect(function: &'a FunctionDecl) -> Self {
        let mut locals = Self {
            declarations: Vec::new(),
            names: function
                .parameters
                .inner
                .iter()
                .map(|parameter| parameter.name.node.as_str())
                .collect(),
            read: HashSet::new(),
            assigned: HashSet::new(),
        };

        let Some(body) = &function.body else {
            return locals;
        };

        // Where a name is only written, by its start. A node is always visited before the names
        // inside it, so these are known by the time the name itself is reached.
        let mut writes = HashSet::new();

        traverse::stmts(&body.stmts, &mut |node| match node {
            Node::Var(decl) => {
                locals.declarations.push(decl);
                locals.names.extend(
                    decl.bindings
                        .iter()
                        .map(|binding| binding.name.node.as_str()),
                );
            }
            // `x++` inside an expression, like `g(x++)`, reads `x` as well.
            Node::ExprStmt(stmt) => {
                if let Expr::Unary(unary) = &stmt.expr
                    && unary.operator.is_increment_or_decrement()
                    && let Expr::Ident(ident) = strip_parens(&unary.operand)
                {
                    writes.insert(ident.span.start);
                }
            }
            Node::Expr(Expr::Assign(assign)) => {
                if let Expr::Ident(ident) = strip_parens(&assign.target) {
                    writes.insert(ident.span.start);
                    collect_self_reads(&ident.name, &assign.value, &mut writes);
                }
            }
            Node::Expr(Expr::Ident(ident)) => {
                if writes.contains(&ident.span.start) {
                    locals.assigned.insert(ident.name.as_str());
                } else {
                    locals.read.insert(ident.name.as_str());
                }
            }
            Node::Expr(_) => {}
        });

        locals
    }

    /// The `var` declarations in the body, nested ones included, in source order.
    pub fn declarations(&self) -> impl Iterator<Item = &'a VarDecl> {
        self.declarations.iter().copied()
    }

    /// Whether `name` is a parameter or a `var` declared anywhere in the body.
    pub fn declares(&self, name: &str) -> bool {
        self.names.contains(name)
    }

    /// Whether a bare `name` is used for its value anywhere in the body, other than to compute a new
    /// value for itself, like in `x = x + 1`.
    pub fn is_read(&self, name: &str) -> bool {
        self.read.contains(name)
    }

    /// Whether a bare `name` is assigned with `=`, a compound assignment or a `name++;` statement.
    pub fn is_assigned(&self, name: &str) -> bool {
        self.assigned.contains(name)
    }
}

/// Marks `name` in `value` as a write when `value` is only arithmetic on it, like `x = x * 2 + 1`,
/// since the old value never leaves the variable, the same as `x += 1`. Inside a call, member
/// access or anything else the value goes somewhere, so it's still a read.
fn collect_self_reads(name: &str, value: &Expr, writes: &mut HashSet<usize>) {
    match value {
        Expr::Ident(ident) if ident.name == name => {
            writes.insert(ident.span.start);
        }
        Expr::Paren(paren) => collect_self_reads(name, &paren.inner, writes),
        Expr::Binary(binary) => {
            collect_self_reads(name, &binary.left, writes);
            collect_self_reads(name, &binary.right, writes);
        }
        Expr::Unary(unary) if !unary.operator.is_increment_or_decrement() => {
            collect_self_reads(name, &unary.operand, writes);
        }
        _ => {}
    }
}

#[cfg(test)]
mod tests {
    use monkey_c_parser::ast::Ast;
    use monkey_c_parser::parser::Parser;

    use super::FunctionLocals;

    /// Runs `check` on the locals of the only function in `src`.
    fn with_locals(src: &str, check: impl Fn(&FunctionLocals)) {
        let output = Parser::new(src).parse().expect("parse");
        let Ast::Document(nodes, _) = &output.ast else {
            panic!("a document");
        };
        let Some(Ast::Function(function)) = nodes.first() else {
            panic!("a function");
        };

        check(&FunctionLocals::collect(function));
    }

    #[test]
    fn declares_parameters_and_nested_vars() {
        with_locals(
            "function f(a) { var b = 1; if (c) { var d; } for (var e = 0; ; ) {} }",
            |locals| {
                for name in ["a", "b", "d", "e"] {
                    assert!(locals.declares(name), "{name}");
                }

                assert!(!locals.declares("c"));
                assert_eq!(locals.declarations().count(), 3);
            },
        );
    }

    #[test]
    fn tells_reads_from_writes() {
        with_locals(
            "function f() { a = 1; b += 1; c++; --d; g(e++); h = h + 1; return i; }",
            |locals| {
                for name in ["a", "b", "c", "d", "h"] {
                    assert!(locals.is_assigned(name), "{name}");
                    assert!(!locals.is_read(name), "{name}");
                }

                for name in ["e", "i", "g"] {
                    assert!(locals.is_read(name), "{name}");
                }
            },
        );
    }

    #[test]
    fn arithmetic_on_itself_is_a_write() {
        with_locals(
            "function f() { a = a + 1; b = (b * 2) - -b; c = !c; d = g(d); e = e.next; h = k[h]; }",
            |locals| {
                for name in ["a", "b", "c"] {
                    assert!(locals.is_assigned(name), "{name}");
                    assert!(!locals.is_read(name), "{name}");
                }

                for name in ["d", "e", "h"] {
                    assert!(locals.is_read(name), "{name}");
                }
            },
        );
    }

    #[test]
    fn a_member_or_symbol_is_neither() {
        with_locals("function f() { me.a = 1; g(:b); x.c = 2; }", |locals| {
            for name in ["a", "b", "c"] {
                assert!(!locals.is_read(name), "{name}");
                assert!(!locals.is_assigned(name), "{name}");
            }
        });
    }
}
