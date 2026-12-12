//! `duplicate-dict-key` - flag a key written the same as an earlier one in the same dictionary
//! literal.
//!
//! ```monkeyc
//! var options = {
//!     :labelFont => Graphics.FONT_SMALL,
//!     :labelFont => Graphics.FONT_XTINY, // overwrites the line above
//! };
//! ```
//!
//! The last value silently wins, so the earlier one is dead code. Keys are compared structurally,
//! so `KEY` and `Ui.KEY` are different since constants aren't resolved. Keys that aren't pure, like
//! a call or `i++`, are skipped since two copies can give different values.
use monkey_c_parser::ast::{DictExpr, Expr};

use crate::Diagnostic;
use crate::snippet::quotable;
use crate::structural::{expr_eq, is_pure};
use crate::visit::LintContext;

pub const RULE: &str = "duplicate-dict-key";

pub fn check_expr(expr: &Expr, ctx: &LintContext) -> Vec<Diagnostic> {
    let Expr::Dict(dict) = expr else {
        return Vec::new();
    };

    check_dict(dict, ctx)
}

fn check_dict(dict: &DictExpr, ctx: &LintContext) -> Vec<Diagnostic> {
    let mut seen: Vec<&Expr> = Vec::new();
    let mut diags = Vec::new();

    for entry in dict.entries.iter() {
        let key = &entry.key;

        if !is_pure(key) {
            continue;
        }

        if seen.iter().any(|earlier| expr_eq(earlier, key)) {
            diags.push(diagnostic(key, ctx));
        } else {
            seen.push(key);
        }
    }

    diags
}

fn diagnostic(key: &Expr, ctx: &LintContext) -> Diagnostic {
    let span = *key.span();
    let key = quotable(&ctx.source[span.start..span.end])
        .map_or_else(|| "this key".to_string(), |key| format!("`{key}`"));

    Diagnostic {
        rule: RULE,
        message: format!(
            "{key} repeats an earlier key in this dictionary and overwrites its value"
        ),
        span,
        fix: None,
    }
}

#[cfg(test)]
mod tests {
    use super::RULE;
    use crate::test_support::lint_rules;

    fn findings(entries: &str) -> Vec<String> {
        let src = format!("function f() {{ var d = {{ {entries} }}; }}");

        lint_rules(&src, &[RULE])
            .into_iter()
            .map(|finding| finding.message)
            .collect()
    }

    #[test]
    fn flags_a_repeated_key() {
        for entries in [
            ":font => 1, :font => 2",
            ":font => 1, :color => 2, :font => 3",
            ":font => 1, :font => 1",
            r#""a" => 1, "a" => 2"#,
            "1 => :a, 1 => :b",
            "true => 1, true => 2",
            "null => 1, null => 2",
            "-1 => :a, -1 => :b",
            "key => 1, key => 2",
            "Ui.KEY => 1, Ui.KEY => 2",
            "Ui.KEY => 1, Ui . KEY => 2",
            "a[0] => 1, a[0] => 2",
            "a + 1 => 1, a+1 => 2",
            "(key) => 1, (key) => 2",
        ] {
            assert_eq!(findings(entries).len(), 1, "{entries}");
        }

        assert_eq!(findings(":a => 1, :a => 2, :a => 3").len(), 2);
    }

    #[test]
    fn names_the_repeated_key() {
        assert_eq!(
            findings(":labelFont => 1, :labelFont => 2"),
            ["`:labelFont` repeats an earlier key in this dictionary and overwrites its value"]
        );
    }

    #[test]
    fn allows_distinct_or_impure_keys() {
        for entries in [
            ":a => 1, :b => 2",
            r#":a => 1, "a" => 2"#,
            "1 => :a, 1l => :b",
            "1 => :a, 0x1 => :b",
            "1 => :a, -1 => :b",
            "KEY => 1, Ui.KEY => 2",
            "key => 1, other => 2",
            "foo() => 1, foo() => 2",
            "new Foo() => 1, new Foo() => 2",
            "i++ => 1, i++ => 2",
            "(i = 1) => 1, (i = 1) => 2",
            "[1] => 1, [1] => 2",
        ] {
            assert!(findings(entries).is_empty(), "{entries}");
        }
    }

    #[test]
    fn checks_each_dictionary_on_its_own() {
        assert!(findings(":a => { :a => 1 }, :b => { :a => 2 }").is_empty());
        assert_eq!(findings(":a => { :b => 1, :b => 2 }").len(), 1);
    }
}
