//! `duplicate-case` - flag a `case` label written the same as an earlier one in the same `switch`.
//!
//! ```monkeyc
//! switch (key) {
//!     case KEY_UP:
//!         previous();
//!         break;
//!     case KEY_UP: // never matches
//!         select();
//!         break;
//! }
//! ```
//!
//! Only the first matching `case` runs, so the repeat is unreachable and usually a copy-paste
//! mistake. Labels are compared structurally, so `case 1:` and `case ONE:` are different since
//! constants aren't resolved. Labels that aren't pure, like a call or `i++`, are skipped, as they
//! may not give the same value twice.
use monkey_c_parser::ast::{CaseLabel, SwitchCase, SwitchStmt};

use crate::Diagnostic;
use crate::snippet::quotable;
use crate::structural::{expr_eq, is_pure, type_eq};
use crate::visit::LintContext;

pub const RULE: &str = "duplicate-case";

pub fn check_switch(switch: &SwitchStmt, ctx: &LintContext) -> Vec<Diagnostic> {
    let mut seen: Vec<&CaseLabel> = Vec::new();
    let mut diags = Vec::new();

    for case in &switch.cases {
        let label = &case.label;

        if !is_comparable(label) {
            continue;
        }

        if seen.iter().any(|earlier| label_eq(earlier, label)) {
            diags.push(diagnostic(case, ctx));
        } else {
            seen.push(label);
        }
    }

    diags
}

fn diagnostic(case: &SwitchCase, ctx: &LintContext) -> Diagnostic {
    let label = quotable(&ctx.source[case.label_span.start..case.label_span.end])
        .map_or_else(|| "this label".to_string(), |label| format!("`{label}`"));

    Diagnostic {
        rule: RULE,
        message: format!("{label} repeats an earlier label in this `switch` and never matches"),
        span: case.label_span,
        fix: None,
    }
}

fn is_comparable(label: &CaseLabel) -> bool {
    match label {
        CaseLabel::Value(expr) => is_pure(expr),
        CaseLabel::InstanceOf(_) => true,
        // More than one `default` is a compile error, not something this rule should report.
        CaseLabel::Default => false,
    }
}

fn label_eq(a: &CaseLabel, b: &CaseLabel) -> bool {
    match (a, b) {
        (CaseLabel::Value(x), CaseLabel::Value(y)) => expr_eq(x, y),
        (CaseLabel::InstanceOf(x), CaseLabel::InstanceOf(y)) => type_eq(x, y),
        _ => false,
    }
}

#[cfg(test)]
mod tests {
    use super::RULE;
    use crate::test_support::lint_rules;

    fn findings(cases: &str) -> Vec<String> {
        let src = format!("function f() {{ switch (x) {{ {cases} }} }}");

        lint_rules(&src, &[RULE])
            .into_iter()
            .map(|finding| finding.message)
            .collect()
    }

    #[test]
    fn flags_a_repeated_label() {
        for cases in [
            "case KEY_UP: a(); break; case KEY_DOWN: b(); break; case KEY_UP: c(); break;",
            "case 5: a(); case 5: b();",
            "case 5: case 5: a();",
            r#"case "stop": a(); case "stop": b();"#,
            "case Ui.KEY_UP: a(); case Ui . KEY_UP: b();",
            "case instanceof Number: a(); case instanceof Number: b();",
            "case a + 1: x(); case a+1: y();",
        ] {
            assert_eq!(findings(cases).len(), 1, "{cases}");
        }

        assert_eq!(findings("case 1: a(); case 1: b(); case 1: c();").len(), 2);
    }

    #[test]
    fn names_the_repeated_label() {
        assert_eq!(
            findings("case KEY_UP: a(); case KEY_UP: b();"),
            ["`case KEY_UP:` repeats an earlier label in this `switch` and never matches"]
        );
    }

    #[test]
    fn allows_distinct_or_impure_labels() {
        for cases in [
            "case 1: a(); case ONE: b();",
            "case 1: a(); case 1l: b();",
            "case 1: a(); case 0x1: b();",
            "case instanceof Number: a(); case instanceof Float: b();",
            "case KEY_UP: a(); case Ui.KEY_UP: b();",
            "case foo(): a(); case foo(): b();",
            "case i++: a(); case i++: b();",
            "case i += 1: a(); case i += 1: b();",
            "case 1: a(); default: b();",
        ] {
            assert!(findings(cases).is_empty(), "{cases}");
        }
    }

    #[test]
    fn checks_each_switch_on_its_own() {
        let src = "function f() { \
            switch (x) { case 1: switch (y) { case 1: a(); } case 2: b(); } \
            switch (z) { case 1: c(); } \
        }";

        assert!(lint_rules(src, &[RULE]).is_empty());
    }
}
