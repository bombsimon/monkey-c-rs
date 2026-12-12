//! Comments in source text that holds nothing else, like an empty block or the gap between two
//! statements, for rules where a comment explains why code is the way it is.
use crate::suppression::PREFIX;

/// Whether `text` has a comment, which a fix would lose if it rewrote `text`. `text` must be a gap
/// between tokens, like the space between `}` and `else`, so no string can fool it.
pub fn contains_comment(text: &str) -> bool {
    text.contains("//") || text.contains("/*")
}

/// The text of each comment in `text` that isn't a `rafiki:` directive, since a directive silences
/// a finding rather than explaining the code. `text` must hold only whitespace, comments and
/// punctuation, so nothing that looks like a comment can be inside a string.
pub fn explanations(text: &str) -> Vec<&str> {
    let mut found = Vec::new();
    let mut rest = text;

    while let Some(start) = rest.find("//").into_iter().chain(rest.find("/*")).min() {
        let after = &rest[start + 2..];

        let (body, next) = if rest[start..].starts_with("//") {
            let end = after.find('\n').unwrap_or(after.len());

            (&after[..end], &after[end..])
        } else {
            let end = after.find("*/").unwrap_or(after.len());

            (&after[..end], after.get(end + 2..).unwrap_or(""))
        };

        if !body.trim_start().starts_with(PREFIX) {
            found.push(body);
        }

        rest = next;
    }

    found
}

#[cfg(test)]
mod tests {
    use super::{contains_comment, explanations};

    #[test]
    fn contains_comment_finds_either_kind() {
        assert!(contains_comment(" // note\n"));
        assert!(contains_comment(" /* note */ "));
        assert!(!contains_comment(" \n else "));
    }

    #[test]
    fn finds_line_and_block_comments() {
        assert_eq!(
            explanations("{ // first\n /* second */ }"),
            [" first", " second "]
        );
    }

    #[test]
    fn leaves_out_directives() {
        assert!(explanations("{ // rafiki: ignore[empty-catch]\n }").is_empty());
        assert!(explanations("{ /* rafiki: ignore[empty-catch] */ }").is_empty());
        assert_eq!(
            explanations("{ // rafiki: ignore[empty-catch]\n // Not set yet\n }"),
            [" Not set yet"]
        );
    }

    #[test]
    fn reads_a_block_comment_holding_slashes_as_one() {
        assert_eq!(explanations("/* a // b */ // c"), [" a // b ", " c"]);
    }

    #[test]
    fn finds_nothing_without_comments() {
        assert!(explanations("{\n    }").is_empty());
    }
}
