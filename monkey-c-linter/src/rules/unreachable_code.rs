//! `unreachable-code` - flag statements that come after one that never finishes, in the same block.
//!
//! ```monkeyc
//! function onUpdate(dc as Dc) as Void {
//!     drawBackground(dc);
//!     return;
//!
//!     drawSteps(dc); // never runs
//! }
//! ```
//!
//! A statement never finishes when it's a `return`, `throw`, `break` or `continue`, an `if` whose
//! every branch never finishes, or a loop like `while (true)` that nothing breaks out of. Only a
//! literal `true` (or a missing `for` condition) makes a loop endless, since anything else needs
//! evaluating. A `switch` never finishes when it has a `default`, its last arm never finishes
//! (earlier arms fall through to it) and no `break` leaves it.
//!
//! A lone `break` after an exit is left alone. It's a habit from C, where every `case` ends in one,
//! and does no harm.
use monkey_c_parser::ast::{Span, Stmt};

use crate::Diagnostic;
use crate::flow::never_finishes;
use crate::visit::LintContext;

pub const RULE: &str = "unreachable-code";

/// Checks one list of statements, such as a block or a `case` arm. Reports everything after the
/// first statement that never finishes as one finding.
pub fn check_stmts(stmts: &[Stmt], _ctx: &LintContext) -> Option<Diagnostic> {
    let (index, reason) = stmts
        .iter()
        .enumerate()
        .find_map(|(index, stmt)| never_finishes(stmt).map(|reason| (index, reason)))?;

    let rest = &stmts[index + 1..];

    if let [Stmt::Break(_)] = rest {
        return None;
    }

    let first = rest.first()?;
    let last = rest.last()?;

    let span = Span {
        start: first.span().start,
        end: last.span().end,
    };

    Some(
        Diagnostic::new(
            RULE,
            format!("this code can never run, since it comes after {reason}"),
            span,
        )
        .with_unnecessary(span),
    )
}

#[cfg(test)]
mod tests {
    use super::RULE;
    use crate::test_support::lint_rules;

    /// The source text of each finding in `src`.
    fn flagged(src: &str) -> Vec<&str> {
        lint_rules(src, &[RULE])
            .iter()
            .map(|finding| &src[finding.span.start..finding.span.end])
            .collect()
    }

    #[test]
    fn flags_everything_after_an_exit() {
        let src = "function f(dc) {
    draw(dc);
    return;

    drawSteps(dc);
    drawTime(dc);
}
";

        assert_eq!(flagged(src), ["drawSteps(dc);\n    drawTime(dc);"]);
    }

    #[test]
    fn names_what_never_finishes() {
        for (src, reason) in [
            ("function f() { return; g(); }", "a `return`"),
            ("function f() { throw new E(); g(); }", "a `throw`"),
            ("function f() { while (a) { break; g(); } }", "a `break`"),
            (
                "function f() { while (a) { continue; g(); } }",
                "a `continue`",
            ),
            (
                "function f() { if (a) { return; } else { return; } g(); }",
                "an `if` where every branch exits",
            ),
            (
                "function f() { while (true) { } g(); }",
                "a loop that never ends",
            ),
            (
                "function f() { switch (a) { default: return; } g(); }",
                "a `switch` where every arm exits",
            ),
            (
                "function f() { try { } finally { return; } g(); }",
                "a `try` that always exits",
            ),
            (
                "function f() { { return; } g(); }",
                "a block that never finishes",
            ),
        ] {
            let findings = lint_rules(src, &[RULE]);

            assert_eq!(findings.len(), 1, "{src}");
            assert_eq!(
                findings[0].message,
                format!("this code can never run, since it comes after {reason}"),
            );
        }
    }

    #[test]
    fn flags_an_if_chain_where_every_branch_exits() {
        let src = "function label(value) {
    if (value == null) {
        return \"--\";
    } else if (value == 0) {
        throw new E();
    } else {
        return value.toString();
    }

    return \"\";
}
";

        assert_eq!(flagged(src), ["return \"\";"]);
    }

    #[test]
    fn flags_endless_loops() {
        for src in [
            "function f() { while (true) { g(); } h(); }",
            "function f() { while ((true)) { g(); } h(); }",
            "function f() { do { g(); } while (true); h(); }",
            "function f() { for (;;) { g(); } h(); }",
            "function f() { for (var i = 0; true; i++) { g(); } h(); }",
            // A `break` in a nested loop or `switch` only leaves that one.
            "function f() { while (true) { while (a) { break; } } h(); }",
            "function f() { while (true) { switch (a) { case 1: break; } } h(); }",
            "function f() { while (true) { if (a) { continue; } } h(); }",
        ] {
            assert_eq!(flagged(src), ["h();"], "{src}");
        }
    }

    #[test]
    fn flags_a_switch_where_every_arm_exits() {
        for src in [
            "function f() { switch (a) { case 1: return 1; default: return 2; } h(); }",
            // The first arm falls through to the `default`.
            "function f() { switch (a) { case 1: g(); default: return 2; } h(); }",
            "function f() { while (b) { switch (a) { default: continue; } h(); } }",
        ] {
            assert_eq!(flagged(src), ["h();"], "{src}");
        }
    }

    #[test]
    fn flags_inside_nested_blocks() {
        for src in [
            "function f() { if (a) { return; h(); } }",
            "function f() { switch (a) { case 1: break; h(); } }",
            "function f() { try { throw new E(); h(); } catch (e) { } }",
            "function f() { for (var i = 0; i < 3; i++) { continue; h(); } }",
        ] {
            assert_eq!(flagged(src), ["h();"], "{src}");
        }
    }

    #[test]
    fn leaves_code_that_can_run() {
        for src in [
            "function f() { g(); return; }",
            "function f() { if (a) { return; } g(); }",
            "function f() { if (a) { return; } else if (b) { return; } g(); }",
            "function f() { if (a) { g(); } else { return; } h(); }",
            // Conditions that need evaluating are left alone.
            "function f() { if (false) { g(); } h(); }",
            "function f() { while (1 > 0) { g(); } h(); }",
            "function f() { while (x) { g(); } h(); }",
            "function f() { do { return; } while (x); h(); }",
            // A `break` leaves the endless loop.
            "function f() { while (true) { if (a) { break; } } h(); }",
            "function f() { for (;;) { try { break; } catch (e) { } } h(); }",
            "function f() { do { break; } while (true); h(); }",
            // A `switch` can finish without a `default`, through a `break` or off its last arm.
            "function f() { switch (a) { case 1: return 1; } h(); }",
            "function f() { switch (a) { case 1: break; default: return 2; } h(); }",
            "function f() { switch (a) { default: return 2; case 1: g(); } h(); }",
            "function f() { switch (a) { case 1: return 1; default: } h(); }",
            // A `catch` runs after the body throws.
            "function f() { try { return; } catch (e) { g(); } h(); }",
            "function f() { try { g(); } finally { h(); } i(); }",
        ] {
            assert!(flagged(src).is_empty(), "{src}");
        }
    }

    #[test]
    fn leaves_a_lone_break_after_an_exit() {
        for src in [
            "function f() { switch (a) { case 1: return 1; break; default: return 2; } }",
            "function f() { switch (a) { case 1: throw new E(); break; } }",
            "function f() { while (a) { return; break; } }",
        ] {
            assert!(flagged(src).is_empty(), "{src}");
        }
    }

    #[test]
    fn flags_a_break_with_other_code_after_an_exit() {
        for (src, expected) in [
            (
                "function f() { switch (a) { case 1: return 1; g(); break; } }",
                "g(); break;",
            ),
            (
                "function f() { switch (a) { case 1: return 1; break; g(); } }",
                "break; g();",
            ),
        ] {
            assert_eq!(flagged(src), [expected], "{src}");
        }
    }

    #[test]
    fn flags_after_a_try_where_every_path_exits() {
        let src = "function f() { try { return 1; } catch (e) { throw e; } h(); }";

        assert_eq!(flagged(src), ["h();"]);
    }
}
