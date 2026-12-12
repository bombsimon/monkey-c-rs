//! An `if` with its `else if`s and `else` as one unit, for rules that compare its branches.
use monkey_c_parser::ast::{BlockStmt, ElseBranch, IfStmt};

pub struct IfChain<'a> {
    /// The first `if` and each `else if`, in order.
    pub ifs: Vec<&'a IfStmt>,
    pub else_block: Option<&'a BlockStmt>,
}

impl<'a> IfChain<'a> {
    pub fn new(head: &'a IfStmt) -> Self {
        let mut ifs = vec![head];
        let mut current = head;

        let else_block = loop {
            match &current.else_branch {
                Some(ElseBranch::If(inner)) => {
                    ifs.push(inner);
                    current = inner;
                }
                Some(ElseBranch::Block(block)) => break Some(block),
                None => break None,
            }
        };

        Self { ifs, else_block }
    }

    /// The body of every branch in order, the `else` last.
    pub fn branches(&self) -> impl Iterator<Item = &'a BlockStmt> + '_ {
        self.ifs
            .iter()
            .map(|if_stmt| &if_stmt.then_branch)
            .chain(self.else_block)
    }
}

#[cfg(test)]
mod tests {
    use monkey_c_parser::ast::{Ast, Stmt};
    use monkey_c_parser::parser::Parser;

    use super::IfChain;

    /// The number of `if`s and branches of the chain that is the only statement of a function.
    fn shape(chain: &str) -> (usize, usize) {
        let src = format!("function f() {{ {chain} }}");
        let output = Parser::new(&src).parse().expect("parse");

        let Ast::Document(nodes, _) = &output.ast else {
            panic!("a document");
        };
        let Some(Ast::Function(function)) = nodes.first() else {
            panic!("a function");
        };
        let Some(Stmt::If(head)) = function.body.as_ref().and_then(|body| body.stmts.first())
        else {
            panic!("an if");
        };

        let chain = IfChain::new(head);

        (chain.ifs.len(), chain.branches().count())
    }

    #[test]
    fn collects_every_if_and_the_final_else() {
        assert_eq!(shape("if (a) { }"), (1, 1));
        assert_eq!(shape("if (a) { } else { }"), (1, 2));
        assert_eq!(shape("if (a) { } else if (b) { } else if (c) { }"), (3, 3));
        assert_eq!(shape("if (a) { } else if (b) { } else { }"), (2, 3));
    }
}
