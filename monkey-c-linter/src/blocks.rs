//! Questions about a block as written, for rules that care whether it holds anything at all.
use monkey_c_parser::ast::BlockStmt;

use crate::comments;

/// Whether `block` has no statements and no comment explaining why. A `rafiki:` directive doesn't
/// count, or the comment silencing a finding would also make the block look explained.
pub fn is_empty(block: &BlockStmt, source: &str) -> bool {
    let text = &source[block.span.start..block.span.end];

    block.stmts.is_empty() && comments::explanations(text).is_empty()
}
