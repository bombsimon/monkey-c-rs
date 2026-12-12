//! Questions about a block as written, for rules that care whether it holds anything at all.
use monkey_c_parser::ast::BlockStmt;

/// Whether `block` has no statements and no comments, so nothing explains why it's empty.
pub fn is_empty(block: &BlockStmt, source: &str) -> bool {
    let text = &source[block.span.start..block.span.end];

    block.stmts.is_empty() && !text.contains("//") && !text.contains("/*")
}
