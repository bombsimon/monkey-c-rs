//! Respelling number literals by the [`Numbers`] settings. Literals keep their source text, so
//! each part is picked out of that text and rewritten on its own.

use monkey_c_parser::ast::{DoubleLit, FloatLit};

use crate::options::{Case, ExponentPadding, LeadingZero, Numbers, TrailingZeros};

impl Case {
    fn apply(self, text: &str) -> String {
        match self {
            Case::Lower => text.to_ascii_lowercase(),
            Case::Upper => text.to_ascii_uppercase(),
            Case::Preserve => text.to_string(),
        }
    }
}

impl Numbers {
    /// A `0x…` literal, with or without a long suffix. The `x` is only valid lowercase.
    pub(crate) fn hex(&self, text: &str) -> String {
        let (prefix, rest) = text.split_at(2);
        let (digits, suffix) = split_long_suffix(rest);

        format!(
            "{prefix}{}{}",
            self.hex_digit_case.apply(digits),
            self.long_suffix_case.apply(suffix),
        )
    }

    /// A decimal long literal, which is always a whole number.
    pub(crate) fn long(&self, text: &str) -> String {
        let (digits, suffix) = split_long_suffix(text);

        format!("{digits}{}", self.long_suffix_case.apply(suffix))
    }

    /// The `f` and `d` suffixes are only valid lowercase, so they're written as they are.
    pub(crate) fn float(&self, lit: &FloatLit) -> String {
        let suffix = if lit.has_suffix { "f" } else { "" };

        self.decimal(&lit.digits, lit.exponent.as_deref(), suffix)
    }

    pub(crate) fn double(&self, lit: &DoubleLit) -> String {
        self.decimal(&lit.digits, lit.exponent.as_deref(), "d")
    }

    /// Every decimal literal goes through here, so a setting for the digits or the exponent
    /// applies to all of them alike.
    fn decimal(&self, digits: &str, exponent: Option<&str>, suffix: &str) -> String {
        format!(
            "{}{}{suffix}",
            self.fraction(digits),
            self.exponent(exponent)
        )
    }

    /// The digits before any exponent. One digit always stays after the `.`, since `1.` doesn't
    /// lex as a float and `1` would be a `Number`.
    fn fraction(&self, digits: &str) -> String {
        let mut digits = digits.to_string();

        if self.leading_zero == LeadingZero::Add && digits.starts_with('.') {
            digits.insert(0, '0');
        }

        if self.trailing_zeros == TrailingZeros::Trim
            && let Some(dot) = digits.find('.')
        {
            let len = digits.trim_end_matches('0').len().max(dot + 2);
            digits.truncate(len);
        }

        digits
    }

    fn exponent(&self, exponent: Option<&str>) -> String {
        let Some(exponent) = exponent else {
            return String::new();
        };

        let (marker, rest) = exponent.split_at(1);
        let marker = self.exponent_case.apply(marker);
        if self.exponent_padding == ExponentPadding::Preserve {
            return format!("{marker}{rest}");
        }

        let (sign, digits) = match rest.strip_prefix('-') {
            Some(digits) => ("-", digits),
            None => ("", rest.strip_prefix('+').unwrap_or(rest)),
        };
        let digits = digits.trim_start_matches('0');
        if digits.is_empty() {
            return format!("{marker}0");
        }

        format!("{marker}{sign}{digits}")
    }
}

fn split_long_suffix(text: &str) -> (&str, &str) {
    if text.ends_with(['l', 'L']) {
        text.split_at(text.len() - 1)
    } else {
        (text, "")
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn float(digits: &str, exponent: Option<&str>, has_suffix: bool) -> FloatLit {
        FloatLit {
            digits: digits.to_string(),
            has_dot: digits.contains('.'),
            leading_dot: digits.starts_with('.'),
            has_suffix,
            exponent: exponent.map(str::to_string),
        }
    }

    #[test]
    fn hex_parts_are_cased_apart() {
        let numbers = Numbers::default();

        assert_eq!(numbers.hex("0xffAa"), "0xFFAA");
        assert_eq!(numbers.hex("0xffl"), "0xFFL");
        assert_eq!(Numbers::preserve().hex("0xffAal"), "0xffAal");
    }

    #[test]
    fn long_keeps_its_digits() {
        assert_eq!(Numbers::default().long("10l"), "10L");
        assert_eq!(Numbers::preserve().long("10l"), "10l");
    }

    #[test]
    fn a_fraction_keeps_one_digit_after_the_dot() {
        let numbers = Numbers {
            trailing_zeros: TrailingZeros::Trim,
            ..Numbers::default()
        };

        assert_eq!(numbers.float(&float("1.50", None, false)), "1.5");
        assert_eq!(numbers.float(&float("1.0", None, false)), "1.0");
        assert_eq!(numbers.float(&float("10.000", None, false)), "10.0");
        assert_eq!(numbers.float(&float("100", None, true)), "100f");
        assert_eq!(numbers.float(&float(".50", Some("e3"), false)), "0.5e3");
    }

    #[test]
    fn a_fraction_gets_its_leading_zero() {
        assert_eq!(Numbers::default().float(&float(".5", None, false)), "0.5");
        assert_eq!(Numbers::preserve().float(&float(".5", None, false)), ".5");
    }

    #[test]
    fn exponent_padding_is_trimmed() {
        let numbers = Numbers::default();

        assert_eq!(numbers.float(&float("2.5", Some("E+07"), false)), "2.5e7");
        assert_eq!(numbers.float(&float("2.5", Some("e-07"), false)), "2.5e-7");
        assert_eq!(numbers.float(&float("1", Some("e00"), true)), "1e0f");
        assert_eq!(numbers.float(&float("1", Some("e-00"), false)), "1e0");
        assert_eq!(
            Numbers::preserve().float(&float("1", Some("E+07"), false)),
            "1E+07"
        );
    }
}
