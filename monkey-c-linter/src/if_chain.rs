//! An `if` with its `else if`s and `else` as one unit, for rules that compare its branches.
use monkey_c_parser::ast::{BlockStmt, ElseBranch, IfStmt};

/// The first `if` and each `else if` in order, then the final `else` when there is one.
pub struct IfChain<'a> {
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

    /// The `if` the final `else` belongs to. Never missing, since a chain starts with its head.
    pub fn last_if(&self) -> &'a IfStmt {
        self.ifs.last().expect("a chain has at least one `if`")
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
    use monkey_c_parser::ast::Stmt;

    use super::IfChain;
    use crate::test_support::with_first_stmt;

    /// The number of `if`s and branches of the chain that is the only statement of a function.
    fn shape(chain: &str) -> (usize, usize) {
        with_first_stmt(chain, |stmt| {
            let Stmt::If(head) = stmt else {
                panic!("an if");
            };
            let chain = IfChain::new(head);

            (chain.ifs.len(), chain.branches().count())
        })
    }

    #[test]
    fn collects_every_if_and_the_final_else() {
        assert_eq!(shape("if (a) { }"), (1, 1));
        assert_eq!(shape("if (a) { } else { }"), (1, 2));
        assert_eq!(shape("if (a) { } else if (b) { } else if (c) { }"), (3, 3));
        assert_eq!(shape("if (a) { } else if (b) { } else { }"), (2, 3));
    }
}
