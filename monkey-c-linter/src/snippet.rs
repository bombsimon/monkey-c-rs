//! Source code quoted in a diagnostic message. The message is the heading of a diagnostic, so
//! code that spans lines breaks it apart and long code buries what the rule is saying. Like ruff's
//! `SourceCodeSnippet`, only short code on one line is quoted and rules fall back to a message
//! without it.

/// The widest code, in characters, that's still quoted.
const MAX_WIDTH: usize = 50;

/// `text`, trimmed, when it's short enough and on one line to quote in a message.
pub fn quotable(text: &str) -> Option<&str> {
    let text = text.trim();

    (!text.contains('\n') && text.chars().count() <= MAX_WIDTH).then_some(text)
}

#[cfg(test)]
mod tests {
    use super::quotable;

    #[test]
    fn quotes_short_code_on_one_line() {
        assert_eq!(quotable("  a > b  "), Some("a > b"));
        assert_eq!(quotable(&"a".repeat(50)), Some("a".repeat(50).as_str()));
    }

    #[test]
    fn leaves_out_code_over_several_lines_or_too_long() {
        assert_eq!(quotable("a ||\n    b"), None);
        assert_eq!(quotable(&"a".repeat(51)), None);
    }
}
