//! `rafiki lint` — report, and optionally fix, lint findings.

use ariadne::{Color, Fmt, Label, Report, ReportKind, Source};
use monkey_c_config::{FilesSettings, LintSettings, PathRules};
use monkey_c_linter::rules::{self, RuleOptions};
use monkey_c_linter::{Diagnostic, Fix, FixStop, MAX_FIX_PASSES, fix_until_stable, lint_selected};

use std::fs;
use std::io;
use std::path::Path;

use crate::cli::{GlobalArgs, LintArgs};
use crate::diagnostics::Renderer;
use crate::runner::{self, Target};
use crate::settings;

pub fn run(global: &GlobalArgs, args: &LintArgs) -> io::Result<bool> {
    if args.list_rules {
        print!("{}", rules::listing());

        return Ok(true);
    }

    let renderer = global.renderer();
    let loaded = settings::load(global, args.paths.first().map(AsRef::as_ref))?;
    let config = &loaded.config;

    let lint_settings = LintSettings::default()
        .with_overrides(&config.lint)
        .with_overrides(&args.to_config());
    let files = FilesSettings::default()
        .with_overrides(&config.files)
        .with_overrides(&args.files.to_config());

    validate_rule_names(
        lint_settings
            .named_rules()
            .chain(config.lint.per_file_rules()),
    )?;

    let path_rules = PathRules::new(&loaded, &args.files.exclude)?;
    let walk_rules = path_rules.clone();
    let excluded = move |path: &Path, is_dir| !walk_rules.lints(path, is_dir);

    runner::each_target(&args.paths, files.respect_gitignore, excluded, |target| {
        // Stdin has no path for `per-file-ignores` to match.
        let ignored = match target {
            Target::Stdin => Vec::new(),
            Target::File(path) => path_rules.ignored_rules(path),
        };

        let selected = |rule: &str| lint_settings.selects(rule) && !ignored.contains(&rule);

        lint_target(target, args.fix, &lint_settings, &selected, &renderer)
    })
}

/// Reject names no rule or group answers to. A misspelling in `enable` would
/// otherwise silence every rule and look like a clean run.
fn validate_rule_names<'a>(names: impl Iterator<Item = &'a str>) -> io::Result<()> {
    let unknown: Vec<&str> = names
        .filter(|name| !rules::exists_or_is_group(name))
        .collect();

    if unknown.is_empty() {
        return Ok(());
    }

    let mut message = format!(
        "unknown lint rule{} or group{}: {}",
        plural(unknown.len()),
        plural(unknown.len()),
        unknown.join(", ")
    );
    message.push_str("\n\nAvailable rules by group:\n\n");
    message.push_str(&rules::listing());

    Err(io::Error::new(io::ErrorKind::InvalidInput, message))
}

/// Lint one target, returning whether it was clean. With `--fix`, fixes are
/// applied in place first; the still-outstanding findings (unfixable ones, plus
/// any a fix's own edits exposed) are then re-linted from the fixed source, so
/// they're reported and reflected in the exit status just like an unfixed run.
fn lint_target(
    target: Target<'_>,
    fix: bool,
    lint_settings: &LintSettings,
    selected: &dyn Fn(&str) -> bool,
    renderer: &Renderer,
) -> io::Result<bool> {
    let label = target.label();
    let source = renderer.read_target(target)?;

    let options = &lint_settings.options;
    let initial_findings = findings(&source, options, selected, &label, renderer)?;

    // Fixing is meaningless for stdin: there is no file to rewrite, so the
    // findings are reported instead.
    let (source, findings) = if let (true, Target::File(path)) = (fix, target) {
        let outcome = fix_until_stable(&source, initial_findings, options, selected, |fix| {
            lint_settings.unsafe_fixes || fix.is_safe()
        });

        if outcome.source != source {
            fs::write(path, &outcome.source)?;
        }

        if let Some(stop) = outcome.stopped {
            eprintln!("{label}: {}", stop_message(stop));
        }

        (outcome.source, outcome.remaining)
    } else {
        (source, initial_findings)
    };

    // Built once, as indexing the lines of the source for every finding made a large file with
    // many findings quadratic.
    let indexed_source = Source::from(source.as_str());
    for finding in &findings {
        render_finding(&label, &indexed_source, finding, renderer);
    }

    Ok(findings.is_empty())
}

fn findings(
    source: &str,
    options: &RuleOptions,
    selected: &dyn Fn(&str) -> bool,
    label: &str,
    renderer: &Renderer,
) -> io::Result<Vec<Diagnostic>> {
    let output = renderer.parse(label, source)?;

    Ok(lint_selected(&output, source, options, selected))
}

/// Render a single finding to stderr — coloured caret with file:line:col, source
/// snippet, and the fix replacement (if any) shown as a note.
fn render_finding(file: &str, source: &Source<&str>, finding: &Diagnostic, renderer: &Renderer) {
    let range = finding.span.start..finding.span.end;
    let mut builder = Report::build(ReportKind::Warning, (file, range.clone()))
        .with_config(renderer.config())
        .with_code(finding.rule)
        .with_message(&finding.message)
        .with_label(
            Label::new((file, range))
                .with_message(&finding.message)
                .with_color(Color::Yellow),
        );

    if let Some(fix) = &finding.fix {
        builder = builder.with_note(fix_note(fix, renderer.color()));
    }

    builder
        .finish()
        .eprint((file, source))
        .expect("ariadne write to stderr");
}

/// Either way a rule's fix is wrong, so the user is asked to report it.
fn stop_message(stop: FixStop) -> String {
    let problem = match stop {
        FixStop::PassLimit => format!("fixes still changed the code after {MAX_FIX_PASSES} passes"),
        FixStop::BrokeParse => {
            "a fix produced code that doesn't parse, so the fixes from that pass were left out"
                .to_string()
        }
    };

    format!(
        "{problem}. This is a bug in rafiki, please report it at {}/issues",
        env!("CARGO_PKG_REPOSITORY")
    )
}

/// The `fix:` note for a finding. A fix's first non-empty replacement is the
/// headline; any remaining edits (e.g. a brace removal) are summarised as a
/// count so the note stays compact even when the untouched body is large. An
/// unsafe fix says how to apply it, since `--fix` alone leaves it.
fn fix_note(fix: &Fix, color: bool) -> String {
    let label = if fix.is_safe() { "fix" } else { "unsafe fix" };
    let headline = fix.edits.iter().find(|edit| !edit.replacement.is_empty());

    let note = match headline {
        Some(edit) => {
            let replacement = highlight(&edit.replacement, color);
            let others = fix.edits.len() - 1;

            if others == 0 {
                format!("{label}: replace with `{replacement}`")
            } else {
                format!(
                    "{label}: replace with `{replacement}` (+{others} more edit{})",
                    plural(others)
                )
            }
        }
        None => format!(
            "{label}: remove {} range{}",
            fix.edits.len(),
            plural(fix.edits.len())
        ),
    };

    if fix.is_safe() {
        return note;
    }

    format!("{note}\napply it with `--fix --unsafe-fixes`")
}

/// Tint a fix replacement. Each line is wrapped separately because ariadne's
/// per-line note decoration resets the active colour at the line break, so a
/// single open/close around the whole string only colours the first line.
fn highlight(replacement: &str, color: bool) -> String {
    if !color {
        return replacement.to_string();
    }

    replacement
        .lines()
        .map(|line| line.fg(Color::BrightGreen).to_string())
        .collect::<Vec<_>>()
        .join("\n")
}

fn plural(n: usize) -> &'static str {
    if n == 1 { "" } else { "s" }
}

#[cfg(test)]
mod tests {
    use monkey_c_parser::ast::Span;

    use super::*;
    use crate::diagnostics;

    fn settings(enable: &[&str], disable: &[&str]) -> LintSettings {
        LintSettings {
            enable: enable.iter().map(|s| s.to_string()).collect(),
            disable: disable.iter().map(|s| s.to_string()).collect(),
            ..LintSettings::default()
        }
    }

    #[test]
    fn every_real_rule_name_validates() {
        let all: Vec<&str> = rules::ALL.iter().map(|rule| rule.name).collect();
        validate_rule_names(settings(&all, &[]).named_rules())
            .expect("the real rule list is accepted");
    }

    #[test]
    fn an_unknown_rule_name_is_rejected() {
        let error = validate_rule_names(settings(&["bool-comparisons"], &[]).named_rules())
            .expect_err("a misspelled rule is rejected");

        assert_eq!(error.kind(), io::ErrorKind::InvalidInput);
        assert!(error.to_string().contains("bool-comparisons"), "{error}");
        // The message lists what the user could have meant.
        assert!(error.to_string().contains("  bool-comparison\n"), "{error}");
    }

    #[test]
    fn all_is_accepted_in_enable_but_not_in_disable() {
        validate_rule_names(settings(&["all"], &[]).named_rules()).expect("all enables every rule");
        validate_rule_names(settings(&[], &["all"]).named_rules())
            .expect_err("all is not a rule to disable");
    }

    #[test]
    fn groups_validate_in_every_list() {
        validate_rule_names(settings(&["pedantic"], &["style"]).named_rules())
            .expect("groups are accepted");
    }

    #[test]
    fn an_unknown_disabled_rule_is_also_rejected() {
        validate_rule_names(settings(&[], &["nope"]).named_rules())
            .expect_err("disable is validated too");
    }

    #[test]
    fn no_selection_validates() {
        validate_rule_names(LintSettings::default().named_rules())
            .expect("an empty selection is fine");
    }

    #[test]
    fn an_unsafe_fix_note_says_how_to_apply_it() {
        let safe = Fix::single(Span { start: 0, end: 1 }, "a");
        let r#unsafe = safe.clone().into_unsafe();

        assert_eq!(fix_note(&safe, false), "fix: replace with `a`");
        assert_eq!(
            fix_note(&r#unsafe, false),
            "unsafe fix: replace with `a`\napply it with `--fix --unsafe-fixes`"
        );
    }

    #[test]
    fn a_fix_note_is_monochrome_when_colour_is_off() {
        assert_eq!(highlight("a\nb", false), "a\nb");
        assert!(highlight("a", true).contains("\u{1b}["));
    }

    #[test]
    fn a_parse_error_stops_linting_the_target() {
        let renderer = Renderer::new(false);
        let error = findings(
            "class {{{",
            &RuleOptions::default(),
            &|_| true,
            "test",
            &renderer,
        )
        .expect_err("broken source fails");

        assert!(diagnostics::is_already_reported(&error));
    }

    #[test]
    fn fix_reports_unclean_when_an_unfixable_finding_remains() {
        let renderer = Renderer::new(false);
        // `one-class-per-file` has no automatic fix, so `--fix` leaves the file
        // exactly as it found it and must still report the run as unclean.
        let dir = tempfile::tempdir().expect("temp dir");
        let path = dir.path().join("Two.mc");
        fs::write(&path, "class A {\n}\nclass B {\n}\n").expect("write fixture");

        let clean = lint_target(
            Target::File(&path),
            true,
            &LintSettings::default(),
            &|_| true,
            &renderer,
        )
        .expect("lints");

        assert!(!clean, "an unfixable finding must fail the run");
    }

    #[test]
    fn disabled_rules_are_filtered_out() {
        let renderer = Renderer::new(false);
        // `Foo_bar` violates the naming convention for a class.
        let source = "class Foo_bar {\n}\n";

        let all = findings(
            source,
            &RuleOptions::default(),
            &|_| true,
            "test",
            &renderer,
        )
        .expect("lints");
        assert!(
            all.iter().any(|f| f.rule == "naming-convention"),
            "the fixture triggers naming-convention"
        );

        let settings = settings(&[], &["naming-convention"]);
        let filtered = findings(
            source,
            &settings.options,
            &|rule| settings.selects(rule),
            "test",
            &renderer,
        )
        .expect("lints");
        assert!(filtered.iter().all(|f| f.rule != "naming-convention"));
    }
}
