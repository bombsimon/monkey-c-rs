//! `redundant-else` — flag the final `else` of an `if` chain when every branch before it always
//! ends with `return`, `throw`, `break` or `continue`, since the `else` only adds nesting.
//!
//! ```monkeyc
//! if (data == null) {
//!     return "--";
//! } else {
//!     return data.format("%d");
//! }
//! // → if (data == null) { return "--"; } return data.format("%d");
//! ```
//!
//! An `else if` is never split from its chain, since the chain reads as one set of exclusive cases.
//! Only the final `else` moves out, and only when no branch can fall through to after the chain.
//!
//! The fix only deletes the `else` and the block's braces, so the body is never copied and keeps
//! its indentation until formatted. It's skipped when the `else` block declares a `var`, since
//! moving it out of the block widens its scope, and when a comment sits next to the `else`.
use monkey_c_parser::ast::{BlockStmt, ElseBranch, IfStmt, Span, Stmt};

use crate::visit::LintContext;
use crate::{Diagnostic, Edit, Fix};

pub const RULE: &str = "redundant-else";

/// Checks the chain starting at `head`, which must be the head of an `if` chain: from an
/// `else if`, the final `else` also depends on the branches before it.
pub fn check_if_chain(head: &IfStmt, ctx: &LintContext) -> Option<Diagnostic> {
    let mut exits = Vec::new();
    let mut current = head;

    let block = loop {
        let exit = exit_keyword(&current.then_branch)?;
        if !exits.contains(&exit) {
            exits.push(exit);
        }

        match current.else_branch.as_ref()? {
            ElseBranch::If(inner) => current = inner,
            ElseBranch::Block(block) => break block,
        }
    };

    let else_start = current.else_kw_start?;
    let span = Span {
        start: else_start,
        end: else_start + "else".len(),
    };

    let fix = if has_comment(&ctx.source[current.then_branch.span.end..block.span.start]) {
        None
    } else {
        unwrap_else_block(current, block, ctx)
    };

    Some(Diagnostic {
        rule: RULE,
        message: format!(
            "every branch before this `else` ends with {}, so its body can follow the `if` instead",
            join_keywords(&exits)
        ),
        span,
        fix,
    })
}

/// The keyword that `block` always leaves through, when its last statement is one.
fn exit_keyword(block: &BlockStmt) -> Option<&'static str> {
    match block.stmts.last()? {
        Stmt::Return(_) => Some("return"),
        Stmt::Throw(_) => Some("throw"),
        Stmt::Break(_) => Some("break"),
        Stmt::Continue(_) => Some("continue"),
        _ => None,
    }
}

/// The keywords as prose, like `return`, `throw` or `break`.
fn join_keywords(keywords: &[&str]) -> String {
    let quoted: Vec<String> = keywords
        .iter()
        .map(|keyword| format!("`{keyword}`"))
        .collect();

    match quoted.split_last() {
        Some((last, [])) => last.clone(),
        Some((last, rest)) => format!("{} or {last}", rest.join(", ")),
        None => String::new(),
    }
}

/// `} else { body }` → `}` followed by the body, which keeps its indentation for the formatter to
/// fix. `owner` is the `if` the `else` belongs to, the last one of the chain.
fn unwrap_else_block(owner: &IfStmt, block: &BlockStmt, ctx: &LintContext) -> Option<Fix> {
    if block.stmts.iter().any(|stmt| matches!(stmt, Stmt::Var(_))) {
        return None;
    }

    let body = &ctx.source[block.span.start + 1..block.span.end - 1];
    let content_end = block.span.start + 1 + body.trim_end().len();

    let open = Edit {
        span: Span {
            start: owner.then_branch.span.end,
            end: block.span.start + 1,
        },
        replacement: String::new(),
    };
    let close = Edit {
        span: Span {
            start: content_end,
            end: block.span.end,
        },
        replacement: String::new(),
    };

    Some(Fix::new(vec![open, close]))
}

/// Whether `text` has a comment. Only called on the gap between `}` and the `else` branch, which
/// holds nothing but whitespace, comments and the `else` keyword, so no string can fool it.
fn has_comment(text: &str) -> bool {
    text.contains("//") || text.contains("/*")
}

#[cfg(test)]
mod tests {
    use super::RULE;
    use crate::test_support::{fix_rules, lint_rules};

    #[test]
    fn moves_the_else_body_after_the_if() {
        let src = "function f(data) {
    if (data == null) {
        return \"--\";
    } else {
        var unused = 1;
        return data.format(\"%d\");
    }
}
";
        // A `var` in the `else` is only flagged, since moving it out widens its scope.
        assert_eq!(fix_rules(src, &[RULE]), src);

        let src = "function f(data) {
    if (data == null) {
        return \"--\";
    } else {
        log(data);
        // Keep this comment.
        return data.format(\"%d\");
    }
}
";
        let expected = "function f(data) {
    if (data == null) {
        return \"--\";
    }
        log(data);
        // Keep this comment.
        return data.format(\"%d\");
}
";

        assert_eq!(fix_rules(src, &[RULE]), expected);
    }

    #[test]
    fn keeps_the_chain_and_moves_only_the_final_else() {
        let src = "function f() {
    if (a) {
        return 1;
    } else if (b) {
        return 2;
    } else {
        g();
    }
}
";
        let expected = "function f() {
    if (a) {
        return 1;
    } else if (b) {
        return 2;
    }
        g();
}
";

        assert_eq!(fix_rules(src, &[RULE]), expected);
    }

    #[test]
    fn names_how_the_branches_exit() {
        let src =
            "function f() { if (a) { return; } else if (b) { throw new E(); } else { g(); } }";
        let findings = lint_rules(src, &[RULE]);

        assert!(
            findings[0]
                .message
                .contains("ends with `return` or `throw`,"),
            "{}",
            findings[0].message
        );
    }

    #[test]
    fn fixes_inline_branches() {
        for (src, expected) in [
            (
                "function f() { if (a) { return; } else { g(); } }",
                "function f() { if (a) { return; } g(); }",
            ),
            (
                "function f() { if (a) { return; } else if (b) { return; } else { g(); } }",
                "function f() { if (a) { return; } else if (b) { return; } g(); }",
            ),
            (
                "function f() { if (a) { return; } else { } }",
                "function f() { if (a) { return; } }",
            ),
        ] {
            assert_eq!(fix_rules(src, &[RULE]), expected, "{src}");
        }
    }

    #[test]
    fn flags_every_way_of_leaving() {
        for exit in ["return;", "throw new E();", "break;", "continue;"] {
            let src =
                format!("function f() {{ while (x) {{ if (a) {{ {exit} }} else {{ g(); }} }} }}");
            let findings = lint_rules(&src, &[RULE]);

            assert_eq!(findings.len(), 1, "{exit}");
            assert_eq!(&src[findings[0].span.start..findings[0].span.end], "else");
        }
    }

    #[test]
    fn leaves_branches_that_only_sometimes_exit() {
        for src in [
            "function f() { if (a) { if (b) { return; } } else { g(); } }",
            "function f() { if (a) { return; g(); } else { h(); } }",
            "function f() { if (a) { g(); } else { return; } }",
            "function f() { if (a) { return; } }",
            // A branch that falls through to after the chain keeps the `else` needed.
            "function f() { if (a) { g(); } else if (b) { return; } else { h(); } }",
            "function f() { if (a) { return; } else if (b) { g(); } else { h(); } }",
            // An `else if` is never split from its chain.
            "function f() { if (a) { return; } else if (b) { g(); } }",
            "function f() { if (a) { return; } else if (b) { return; } }",
        ] {
            assert!(lint_rules(src, &[RULE]).is_empty(), "{src}");
        }
    }

    #[test]
    fn leaves_the_fix_out_when_a_comment_sits_by_the_else() {
        let src = "function f() { if (a) { return; } /* why */ else { g(); } }";
        let findings = lint_rules(src, &[RULE]);

        assert_eq!(findings.len(), 1);
        assert!(findings[0].fix.is_none());
    }
}
