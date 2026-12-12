//! Applying fixes until nothing more can be fixed. One pass can't apply every fix: a fix that
//! overlaps one applied before it is skipped, and a fix can expose a finding that wasn't there
//! before, like a `needless-bool` once two `if`s are merged. So the code is linted again and
//! fixed again, like ruff and ESLint do, until a pass changes nothing.
use monkey_c_parser::parser::{ParseOutput, Parser};

use crate::rules::RuleOptions;
use crate::{Diagnostic, Fix, apply_fixes, lint_selected};

/// The most passes before giving up, like ESLint. Five were enough for every file in the corpus,
/// so reaching it means two fixes keep undoing each other.
pub const MAX_FIX_PASSES: usize = 10;

/// The fixed source and the findings left in it.
#[derive(Debug)]
pub struct FixOutcome {
    pub source: String,
    pub remaining: Vec<Diagnostic>,
    pub stopped: Option<FixStop>,
}

/// Why fixing stopped before nothing was left to fix. Either one is a bug in a rule's fix.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FixStop {
    /// Fixes still changed the code after [`MAX_FIX_PASSES`] passes.
    PassLimit,
    /// A pass produced code that doesn't parse, so it was thrown away.
    BrokeParse,
}

/// Fix `source`, whose `findings` are already known, until no fix that `applies` changes it.
/// Each pass lints with `options` and the rules `selected` accepts.
pub fn fix_until_stable(
    source: &str,
    findings: Vec<Diagnostic>,
    options: &RuleOptions,
    selected: impl Fn(&str) -> bool,
    applies: impl Fn(&Fix) -> bool,
) -> FixOutcome {
    settle(source, findings, applies, |output, source| {
        lint_selected(output, source, options, &selected)
    })
}

fn settle(
    source: &str,
    findings: Vec<Diagnostic>,
    applies: impl Fn(&Fix) -> bool,
    lint: impl Fn(&ParseOutput, &str) -> Vec<Diagnostic>,
) -> FixOutcome {
    let mut source = source.to_string();
    let mut findings = findings;

    for _ in 0..MAX_FIX_PASSES {
        let fixes = findings
            .iter()
            .filter_map(|finding| finding.fix.as_ref())
            .filter(|fix| applies(fix));
        let fixed = apply_fixes(&source, fixes);

        if fixed == source {
            return FixOutcome {
                source,
                remaining: findings,
                stopped: None,
            };
        }

        let Ok(output) = Parser::new(&fixed).parse() else {
            return FixOutcome {
                source,
                remaining: findings,
                stopped: Some(FixStop::BrokeParse),
            };
        };

        findings = lint(&output, &fixed);
        source = fixed;
    }

    let fixable = findings
        .iter()
        .filter_map(|finding| finding.fix.as_ref())
        .any(&applies);

    FixOutcome {
        source,
        remaining: findings,
        stopped: fixable.then_some(FixStop::PassLimit),
    }
}

#[cfg(test)]
mod tests {
    use monkey_c_parser::ast::Span;
    use monkey_c_parser::parser::Parser;

    use super::{FixStop, MAX_FIX_PASSES, fix_until_stable, settle};
    use crate::rules::RuleOptions;
    use crate::{Diagnostic, Fix, lint};

    fn fix_all(source: &str) -> super::FixOutcome {
        let output = Parser::new(source).parse().expect("parse");

        fix_until_stable(
            source,
            lint(&output, source),
            &RuleOptions::default(),
            |_| true,
            |_| true,
        )
    }

    /// A finding whose fix replaces the whole of `source` with `replacement`.
    fn rewrite(source: &str, replacement: String) -> Diagnostic {
        Diagnostic {
            rule: "test",
            message: String::new(),
            span: Span {
                start: 0,
                end: source.len(),
            },
            fix: Some(Fix::single(
                Span {
                    start: 0,
                    end: source.len(),
                },
                replacement,
            )),
        }
    }

    #[test]
    fn applies_a_fix_inside_one_it_overlapped() {
        let source = "\
function f(a, b, x) {
    if (a) {
        if (b) {
            x = x + 2;
        }
    }
    return x;
}
";
        let outcome = fix_all(source);

        assert_eq!(
            outcome.source,
            "\
function f(a, b, x) {
    if (a && b) {
            x += 2;
        }
    return x;
}
"
        );
        assert!(outcome.remaining.is_empty());
        assert_eq!(outcome.stopped, None);
    }

    #[test]
    fn applies_a_fix_for_a_finding_another_fix_exposed() {
        let outcome = fix_all(
            "function f(a, b) {\n    if (a > 0) {\n        if (b > 0) {\n            return true;\n        }\n    }\n    return false;\n}\n",
        );

        assert_eq!(
            outcome.source,
            "function f(a, b) {\n    return a > 0 && b > 0;\n}\n"
        );
        assert_eq!(outcome.stopped, None);
    }

    #[test]
    fn applies_the_outer_of_two_fixes_starting_together_first() {
        // Fixing the inner `a == true` first would leave `a ? true : false`, which `needless-bool`
        // can't fix since `a` may not be a `Boolean`.
        let outcome = fix_all("function f(a) { return a == true ? true : false; }");

        assert_eq!(outcome.source, "function f(a) { return a; }");
        assert_eq!(outcome.stopped, None);
    }

    #[test]
    fn leaves_fixes_that_dont_apply() {
        let source = "function f(a) { return a == true; }";
        let output = Parser::new(source).parse().expect("parse");
        let outcome = fix_until_stable(
            source,
            lint(&output, source),
            &RuleOptions::default(),
            |_| true,
            Fix::is_safe,
        );

        assert_eq!(outcome.source, source);
        assert_eq!(outcome.remaining.len(), 1);
        assert_eq!(outcome.stopped, None);
    }

    #[test]
    fn stops_at_the_pass_limit_when_fixes_never_settle() {
        let source = "var a = 1;";
        let outcome = settle(
            source,
            vec![rewrite(source, format!("{source} "))],
            |_| true,
            |_, source| vec![rewrite(source, format!("{source} "))],
        );

        assert_eq!(
            outcome.source,
            format!("{source}{}", " ".repeat(MAX_FIX_PASSES))
        );
        assert_eq!(outcome.stopped, Some(FixStop::PassLimit));
    }

    #[test]
    fn throws_away_a_pass_that_breaks_the_parse() {
        let source = "var a = 1;";
        let outcome = settle(
            source,
            vec![rewrite(source, "class {{{".to_string())],
            |_| true,
            |_, _| Vec::new(),
        );

        assert_eq!(outcome.source, source);
        assert_eq!(outcome.stopped, Some(FixStop::BrokeParse));
    }
}
