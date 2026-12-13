//! Source lines around a node, for fixes that delete a node along with the line it sits on.
use std::ops::Range;

use monkey_c_parser::ast::Span;

/// The line holding `pos`, without its newline.
pub fn line_range(source: &str, pos: usize) -> Range<usize> {
    let start = source[..pos].rfind('\n').map_or(0, |i| i + 1);
    let end = source[pos..].find('\n').map_or(source.len(), |i| pos + i);

    start..end
}

/// The lines `span` covers, newline included, when nothing else shares them. Deleting the result
/// removes the node without leaving an empty line behind.
pub fn own_lines(span: Span, source: &str) -> Option<Span> {
    let line_start = line_range(source, span.start).start;
    let line_end = line_range(source, span.end).end;

    let before = &source[line_start..span.start];
    let after = &source[span.end..line_end];

    if !before.trim().is_empty() || !after.trim().is_empty() {
        return None;
    }

    Some(Span {
        start: line_start,
        end: (line_end + 1).min(source.len()),
    })
}
