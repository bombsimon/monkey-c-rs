//! Bridges the parser/linter/formatter to LSP results for a single document.

use gen_lsp_types::{Code, Diagnostic, DiagnosticSeverity};
use monkey_c_linter::lint_selected;
use monkey_c_linter::rules::RuleOptions;
use monkey_c_parser::ast::Span;
use monkey_c_parser::parser::{ParseOutput, Parser};

use crate::position::PositionMapper;
use monkey_c_config::FormatSettings;

const SOURCE: &str = "monkey-c";

/// Parse and lint `text` with `options` and the rules `selected` accepts, returning LSP
/// diagnostics. A parse
/// error yields a single error diagnostic; otherwise every lint finding becomes a warning tagged
/// with its rule name.
pub fn diagnostics(
    text: &str,
    options: &RuleOptions,
    selected: impl Fn(&str) -> bool,
) -> Vec<Diagnostic> {
    let mapper = PositionMapper::new(text);

    match Parser::new(text).parse() {
        Err(error) => vec![Diagnostic {
            range: mapper.range(Span {
                start: error.span.start,
                end: error.span.end,
            }),
            severity: Some(DiagnosticSeverity::Error),
            source: Some(SOURCE.to_string()),
            message: error.message.into(),
            ..Default::default()
        }],
        Ok(output) => lint_selected(&output, text, options, selected)
            .iter()
            .map(|finding| lint_diagnostic(&mapper, finding))
            .collect(),
    }
}

/// The parsed `text` with its raw linter findings, or `None` when it doesn't parse. Unlike
/// [`diagnostics`], the findings retain the byte [`Span`] and [`Fix`] needed to build code actions,
/// and the parse lets an action see the comments around a finding.
///
/// [`Fix`]: monkey_c_linter::Fix
pub fn lints(
    text: &str,
    options: &RuleOptions,
    selected: impl Fn(&str) -> bool,
) -> Option<(ParseOutput, Vec<monkey_c_linter::Diagnostic>)> {
    let output = Parser::new(text).parse().ok()?;
    let findings = lint_selected(&output, text, options, selected);

    Some((output, findings))
}

/// Convert one linter finding into its LSP diagnostic — the same shape [`diagnostics`] publishes,
/// so a code action can attach the diagnostic it resolves and the editor can clear it on apply.
pub fn lint_diagnostic(
    mapper: &PositionMapper,
    finding: &monkey_c_linter::Diagnostic,
) -> Diagnostic {
    Diagnostic {
        range: mapper.range(finding.span),
        severity: Some(DiagnosticSeverity::Warning),
        code: Some(Code::String(finding.rule.to_string())),
        source: Some(SOURCE.to_string()),
        message: finding.message.clone().into(),
        ..Default::default()
    }
}

/// Format `text` with `settings`, or `None` when it doesn't parse (a broken
/// document can't be re-rendered from its AST).
pub fn format(text: &str, settings: &FormatSettings) -> Option<String> {
    let output = Parser::new(text).parse().ok()?;

    let formatted = settings.formatter().format(text, &output);

    Some(formatted)
}

#[cfg(test)]
mod tests {
    use super::*;
    use monkey_c_config::LintSettings;

    #[test]
    fn disabled_lints_are_not_published_or_offered_as_actions() {
        let text = "function f() {\n    a = a + 1;\n}\n";
        let settings = LintSettings {
            disable: vec!["compound-assignment".to_string()],
            ..LintSettings::default()
        };

        let options = &settings.options;

        assert!(diagnostics(text, options, |rule| settings.selects(rule)).is_empty());

        let (_, findings) = lints(text, options, |rule| settings.selects(rule)).expect("parses");
        assert!(findings.is_empty());
    }

    #[test]
    fn rule_options_are_applied() {
        let text = "function f(a, b, c) {}\n";
        let mut options = RuleOptions::default();
        options.too_many_arguments.max_parameters = 2;

        let published = diagnostics(text, &options, |_| true);

        assert_eq!(published.len(), 1);
        assert_eq!(
            published[0].message,
            "`f` has 3 parameters, more than 2".to_string().into()
        );
    }
}
