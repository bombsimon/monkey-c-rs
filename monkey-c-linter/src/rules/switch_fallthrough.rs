//! `switch-fallthrough` - flag a `case` that runs on into the next one without `break`.
//!
//! ```monkeyc
//! switch (key) {
//!     case KEY_ENTER:
//!         stopCalibration(); // also runs startTimer()
//!     case KEY_START:
//!         startTimer();
//!         break;
//! }
//! ```
//!
//! Monkey C falls through to the next arm unless one ends with `break`, `return`, `throw` or
//! `continue`. Empty arms like `case 1: case 2:` share a body, so they're left alone, and so is an
//! arm ending with a comment like `// fallthrough` that says it's on purpose.
use monkey_c_parser::ast::SwitchStmt;

use crate::flow::stmts_never_finish;
use crate::visit::LintContext;
use crate::{Diagnostic, comments};

pub const RULE: &str = "switch-fallthrough";

pub fn check_switch(switch: &SwitchStmt, ctx: &LintContext) -> Vec<Diagnostic> {
    switch
        .cases
        .windows(2)
        .filter_map(|pair| {
            let (case, next) = (&pair[0], &pair[1]);
            let last = case.stmts.last()?;

            if stmts_never_finish(&case.stmts) {
                return None;
            }

            // Only whitespace and comments sit between an arm's last statement and the next label.
            // A `rafiki: ignore[switch-fallthrough]` mentions it too, but silences rather than marks.
            let gap = &ctx.source[last.span().end..next.span.start];
            if comments::explanations(gap)
                .into_iter()
                .any(mentions_fallthrough)
            {
                return None;
            }

            Some(Diagnostic {
                rule: RULE,
                message: "this `case` runs on into the next one, end it with `break` or add a \
                          `// fallthrough` comment if it's on purpose"
                    .to_string(),
                span: case.label_span,
                fix: None,
            })
        })
        .collect()
}

/// Accepts what `eslint` does, like `fallthrough` or `falls through`, and the hyphenated spellings.
///
/// See <https://eslint.org/docs/latest/rules/no-fallthrough>.
fn mentions_fallthrough(comment: &str) -> bool {
    let comment = comment.to_lowercase();

    [
        "fallthrough",
        "fall through",
        "falls through",
        "fall-through",
        "falls-through",
        "fallsthrough",
    ]
    .iter()
    .any(|phrase| comment.contains(phrase))
}

#[cfg(test)]
mod tests {
    use monkey_c_parser::parser::Parser;

    use super::RULE;
    use crate::rules::unused_ignore;
    use crate::suppression::ignore_fix;
    use crate::test_support::lint_rules;
    use crate::{apply_fixes, lint};

    /// The source text of each finding in `src`.
    fn flagged(src: &str) -> Vec<&str> {
        lint_rules(src, &[RULE])
            .iter()
            .map(|finding| &src[finding.span.start..finding.span.end])
            .collect()
    }

    #[test]
    fn flags_an_arm_that_runs_into_the_next() {
        let src = "function f(key) {
    switch (key) {
        case KEY_ENTER:
            stopCalibration();
        case KEY_START:
            startTimer();
            break;
    }
}
";

        assert_eq!(flagged(src), ["case KEY_ENTER:"]);
    }

    #[test]
    fn flags_an_arm_that_only_sometimes_leaves() {
        for src in [
            "function f() { switch (a) { case 1: if (b) { break; } g(); case 2: h(); } }",
            "function f() { switch (a) { case 1: if (b) { return; } case 2: h(); } }",
            // A `break` in a nested loop only leaves the loop.
            "function f() { switch (a) { case 1: while (b) { break; } default: h(); } }",
        ] {
            assert_eq!(flagged(src), ["case 1:"], "{src}");
        }
    }

    #[test]
    fn leaves_arms_that_always_leave() {
        for src in [
            "function f() { switch (a) { case 1: g(); break; case 2: h(); } }",
            "function f() { switch (a) { case 1: return g(); default: h(); } }",
            "function f() { switch (a) { case 1: throw new E(); default: h(); } }",
            "function f() { while (b) { switch (a) { case 1: continue; default: h(); } } }",
            "function f() { switch (a) { case 1: if (b) { break; } else { return; } default: h(); } }",
            "function f() { switch (a) { case 1: { g(); break; } default: h(); } }",
        ] {
            assert!(flagged(src).is_empty(), "{src}");
        }
    }

    #[test]
    fn leaves_shared_bodies_and_the_last_arm() {
        for src in [
            "function f() { switch (a) { case 1: case 2: g(); break; } }",
            "function f() { switch (a) { case 1: g(); break; default: h(); } }",
            "function f() { switch (a) { case 1: g(); } }",
        ] {
            assert!(flagged(src).is_empty(), "{src}");
        }
    }

    #[test]
    fn leaves_arms_marked_as_on_purpose() {
        for comment in [
            "// fallthrough",
            "// Falls through",
            "/* fall through */",
            "// FALL-THROUGH to add the rest",
        ] {
            let src = format!(
                "function f(key) {{
    switch (key) {{
        case KEY_ALL:
            addItem(:battery);
            {comment}
        case KEY_SOME:
            addItem(:steps);
            break;
    }}
}}
"
            );

            assert!(flagged(&src).is_empty(), "{src}");
        }
    }

    #[test]
    fn flags_an_arm_with_an_unrelated_comment() {
        let src = "function f() { switch (a) { case 1: g(); // draws
        case 2: h(); } }";

        assert_eq!(flagged(src), ["case 1:"]);
    }

    #[test]
    fn its_own_ignore_comment_is_not_a_fallthrough_comment() {
        let src = "function f() { switch (a) {
        case 1: g(); // rafiki: ignore[switch-fallthrough]
        case 2: h(); } }";

        assert!(lint_rules(src, &[RULE, unused_ignore::RULE]).is_empty());
    }

    #[test]
    fn the_ignore_fix_silences_it_without_looking_unused() {
        let src = "function f(key) {
    switch (key) {
        case 1:
            g();
        case 2:
            h();
    }
}
";
        let output = Parser::new(src).parse().expect("parse");
        let finding = lint(&output, src)
            .into_iter()
            .find(|finding| finding.rule == RULE)
            .expect("a fallthrough");
        let fix = ignore_fix(&output, src, &finding).expect("can be ignored");
        let ignored = apply_fixes(src, [&fix]);

        assert!(ignored.contains("case 1: // rafiki: ignore[switch-fallthrough]"));
        assert!(lint_rules(&ignored, &[RULE, unused_ignore::RULE]).is_empty());
    }

    #[test]
    fn a_directive_for_another_rule_is_not_a_fallthrough_comment() {
        let src = "function f() { switch (a) {
        case 1: g(); // rafiki: ignore[bool-comparison] fallthrough
        case 2: h(); } }";

        assert_eq!(flagged(src), ["case 1:"]);
    }

    #[test]
    fn one_ignore_comment_above_the_switch_covers_every_arm() {
        let src = "function f(level) {
    // rafiki: ignore[switch-fallthrough] each level adds the items of the ones below
    switch (level) {
        case LEVEL_ALL:
            addItem(:battery);
        case LEVEL_SOME:
            addItem(:steps);
        case LEVEL_FEW:
            addItem(:time);
    }
    switch (level) {
        case LEVEL_ALL:
            addItem(:battery);
        default:
            addItem(:steps);
    }
}
";
        let findings = lint_rules(src, &[RULE, unused_ignore::RULE]);

        assert_eq!(findings.len(), 1);
        assert_eq!(findings[0].rule, RULE);
        assert!(
            src[findings[0].span.start..]
                .starts_with("case LEVEL_ALL:\n            addItem(:battery);\n        default")
        );
    }
}
