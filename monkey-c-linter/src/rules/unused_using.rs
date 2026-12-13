//! `unused-using` - flag a `using` whose module, or its alias, is never mentioned in the file.
//!
//! ```monkeyc
//! using Toybox.Graphics as Gfx;
//! using Toybox.Math; // never used
//!
//! function draw(dc) {
//!     dc.setColor(Gfx.COLOR_WHITE, Gfx.COLOR_BLACK);
//! }
//! ```
//!
//! Any identifier with the name counts, in code or in a type, whatever it resolves to, so a `using`
//! is never reported while something might still need it. `import` is left alone, since it also
//! brings the module's classes into scope and knowing whether those are used needs the SDK.
//!
//! The fix is safe since a `using` only binds its name in its own file, both when compiling and at
//! runtime, so one whose name never appears can't be needed. An alias binds only the alias.
use std::collections::HashSet;

use monkey_c_parser::ast::{Ast, Span, UsingDecl};
use monkey_c_parser::lexer::Lexer;
use monkey_c_parser::token;

use crate::lines::own_lines;
use crate::visit::LintContext;
use crate::{Diagnostic, Fix};

pub const RULE: &str = "unused-using";

/// Checks every `using` in the file at once, since any part of it may use one.
pub fn check_document(nodes: &[Ast], ctx: &LintContext) -> Vec<Diagnostic> {
    let mut usings = Vec::new();
    let mut declarations = Vec::new();
    collect(nodes, &mut usings, &mut declarations);

    if usings.is_empty() {
        return Vec::new();
    }

    let mentioned = identifiers_outside(ctx.source, &declarations);

    usings
        .into_iter()
        .filter(|using| !mentioned.contains(bound_name(using)))
        .map(|using| diagnostic(using, ctx))
        .collect()
}

fn diagnostic(using: &UsingDecl, ctx: &LintContext) -> Diagnostic {
    let module = &using.name.node;
    let message = match &using.alias {
        Some(alias) => format!("`{}`, the alias of `{module}`, is never used", alias.node),
        None => format!("`{module}` is never used"),
    };

    let fix = own_lines(using.span, ctx.source).map(|lines| Fix::single(lines, ""));

    Diagnostic::new(RULE, message, using.span)
        .with_fix(fix)
        .with_unnecessary(using.span)
}

/// The name a `using` makes available: its alias, or the last part of the module's name.
fn bound_name(using: &UsingDecl) -> &str {
    match &using.alias {
        Some(alias) => &alias.node,
        None => using
            .name
            .node
            .rsplit('.')
            .next()
            .unwrap_or(&using.name.node),
    }
}

/// Every `using`, nested ones included, and the spans of every `using` and `import`, whose own
/// names don't count as a use.
fn collect<'a>(nodes: &'a [Ast], usings: &mut Vec<&'a UsingDecl>, declarations: &mut Vec<Span>) {
    for node in nodes {
        match node {
            Ast::Using(using) => {
                usings.push(using);
                declarations.push(using.span);
            }
            Ast::Import(import) => declarations.push(import.span),
            Ast::Module(module) => collect(&module.body, usings, declarations),
            Ast::Class(class) => collect(&class.body, usings, declarations),
            _ => {}
        }
    }
}

/// The identifiers in `source` outside of `skipped`. Lexing skips comments and strings, which the
/// AST alone can't tell apart from type names.
fn identifiers_outside<'a>(source: &'a str, skipped: &[Span]) -> HashSet<&'a str> {
    let mut lexer = Lexer::new(source);
    let mut names = HashSet::new();

    loop {
        let (start, kind, end) = lexer.next_token();

        match kind {
            token::Type::Eof => break,
            token::Type::Identifier(_)
                if !skipped
                    .iter()
                    .any(|span| span.start <= start && start < span.end) =>
            {
                names.insert(&source[start..end]);
            }
            _ => {}
        }
    }

    names
}

#[cfg(test)]
mod tests {
    use super::RULE;
    use crate::test_support::{fix_rules, lint_rules};

    /// The source text of each finding in `src`.
    fn flagged(src: &str) -> Vec<&str> {
        lint_rules(src, &[RULE])
            .iter()
            .map(|finding| &src[finding.span.start..finding.span.end])
            .collect()
    }

    #[test]
    fn removes_unused_usings() {
        let src = "using Toybox.Graphics as Gfx;
using Toybox.Math;
using Toybox.System;

function draw(dc) {
    dc.setColor(Gfx.COLOR_WHITE, Gfx.COLOR_BLACK);
}
";

        assert_eq!(flagged(src), ["using Toybox.Math;", "using Toybox.System;"]);
        assert_eq!(
            fix_rules(src, &[RULE]),
            "using Toybox.Graphics as Gfx;

function draw(dc) {
    dc.setColor(Gfx.COLOR_WHITE, Gfx.COLOR_BLACK);
}
"
        );
    }

    #[test]
    fn names_the_alias_when_there_is_one() {
        let findings = lint_rules("using Toybox.Graphics as Gfx;", &[RULE]);

        assert_eq!(
            findings[0].message,
            "`Gfx`, the alias of `Toybox.Graphics`, is never used"
        );
        assert!(findings[0].fix.as_ref().unwrap().is_safe());
        assert_eq!(findings[0].unnecessary, Some(findings[0].span));
    }

    #[test]
    fn an_unused_alias_is_flagged_even_when_the_module_is_named() {
        let src =
            "using Toybox.Graphics as Gfx;\nfunction f(dc) { dc.setColor(Graphics.COLOR_RED); }";

        assert_eq!(flagged(src), ["using Toybox.Graphics as Gfx;"]);
    }

    #[test]
    fn counts_any_mention_in_code_or_types() {
        for src in [
            "using Toybox.Math;\nfunction f() { return Math.sqrt(2); }",
            "using Toybox.Graphics as Gfx;\nfunction f(dc as Gfx.Dc) as Void {}",
            "using Toybox.Graphics;\nclass A { var dc as Graphics.Dc?; }",
            "using Toybox.Lang;\nfunction f() as Lang.Number { return 1; }",
            "using Toybox.WatchUi as Ui;\nclass V extends Ui.View {}",
            "using Toybox.Math;\nfunction f() { var g = new Math.Foo(); return g; }",
            "using Toybox.Math;\nfunction f(x) { return x instanceof Math.Foo; }",
            "module M { using Toybox.Math; function f() { return Math.PI; } }",
        ] {
            assert!(flagged(src).is_empty(), "{src}");
        }
    }

    #[test]
    fn comments_strings_and_imports_are_not_a_use() {
        for src in [
            "using Toybox.Math;\n// Math is handy\nfunction f() {}",
            "using Toybox.Math;\nfunction f() { return \"Math\"; }",
            "import Toybox.Math;\nusing Toybox.Math;",
        ] {
            assert_eq!(flagged(src), ["using Toybox.Math;"], "{src}");
        }
    }

    #[test]
    fn leaves_imports_alone() {
        assert!(flagged("import Toybox.Math;").is_empty());
    }

    #[test]
    fn keeps_the_fix_off_a_shared_line() {
        let src = "using Toybox.Math; using Toybox.System;\nfunction f() { System.println(1); }";
        let findings = lint_rules(src, &[RULE]);

        assert_eq!(findings.len(), 1);
        assert!(findings[0].fix.is_none());
    }
}
