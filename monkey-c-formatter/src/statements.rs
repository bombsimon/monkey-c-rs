//! Statements, blocks and the `keyword (condition)` headers of `if`, `while` and `switch`.

use monkey_c_parser::ast::{
    BlockStmt, CaseLabel, CommentStmt, ElseBranch, Expr, ForInit, IfStmt, Parens, Span, Stmt,
    SwitchStmt, TryStmt,
};

use crate::Printer;
use crate::doc::Doc;

impl Printer<'_> {
    /// Render `<keyword> (cond)` up to the body starting at `brace_start`, whose comments are left
    /// for the body.
    fn paren_condition_header(
        &self,
        keyword: &str,
        condition: &Parens<Expr>,
        brace_start: usize,
    ) -> Doc {
        // Comments between the keyword and `(` stay there.
        let opening = Doc::concat(vec![
            Doc::text(format!("{keyword} ")),
            self.drain_leading_doc(condition.open),
            Doc::text("("),
        ]);
        let cond = self.without_parens(&condition.inner);
        let paren_close = condition.close;
        let cond_start = cond.span().start;
        let cond_end = cond.span().end;

        // A comment that ends the `(` line would otherwise pull the condition up after it.
        if self.node_starts_new_line(condition.open + 1, cond_start) {
            let after_open = self.drain_trailing_doc(condition.open + 1, cond_start);
            let leading = self.drain_leading_doc(cond_start);
            let cond_doc = Doc::group(vec![self.condition_to_doc(cond)]);
            let cond_trailing = self.drain_trailing_doc(cond_end, paren_close);
            let before_close = self.drain_dangling_comments_doc(paren_close);
            let mut inner = vec![Doc::HardLine, leading, cond_doc, cond_trailing];
            if !matches!(before_close, Doc::Empty) {
                inner.push(Doc::HardLine);
                inner.push(before_close);
            }

            return Doc::concat(vec![
                opening,
                after_open,
                Doc::Indent(inner),
                Doc::HardLine,
                Doc::text(") "),
            ]);
        }

        let wrappable = matches!(cond, Expr::Binary(_));
        let cond_doc = self.condition_to_doc(cond);

        if wrappable {
            let has_line_inside = self.has_trailing_line_comment(cond_end, paren_close);
            let cond_trailing = self.drain_trailing_doc(cond_end, paren_close);
            let dangling = self.drain_dangling_comments_doc(paren_close);
            let has_inside = has_line_inside || !matches!(dangling, Doc::Empty);

            let has_line_outside = self.has_trailing_line_comment(paren_close, brace_start);
            let after_paren = self.drain_trailing_doc(paren_close, brace_start);

            let mut group_parts = vec![opening, Doc::Indent(vec![cond_doc]), cond_trailing];

            if !matches!(dangling, Doc::Empty) {
                group_parts.push(Doc::HardLine);
                group_parts.push(dangling);
            }

            if has_inside {
                group_parts.push(Doc::HardLine);
            }

            group_parts.push(Doc::text(")"));
            group_parts.push(after_paren);
            group_parts.push(if has_line_outside {
                Doc::HardLine
            } else {
                Doc::flat_or_break(Doc::text(" "), Doc::HardLine)
            });

            Doc::Group(group_parts)
        } else {
            // Comments after `)` are handled by the body or statement-level trailing drain.
            Doc::concat(vec![
                opening,
                cond_doc,
                self.condition_close(cond_end, paren_close),
                Doc::text(" "),
            ])
        }
    }

    /// The comments between a condition ending at `cond_end` and its `)`, then the `)`. A comment
    /// that ends the line puts the `)` on the next one.
    fn condition_close(&self, cond_end: usize, paren_close: usize) -> Doc {
        let breaks = self.has_trailing_line_comment(cond_end, paren_close);
        let mut parts = vec![self.drain_trailing_doc(cond_end, paren_close)];
        let before_close = self.drain_dangling_comments_doc(paren_close);
        if !matches!(before_close, Doc::Empty) {
            parts.push(Doc::Indent(vec![Doc::HardLine, before_close]));
            parts.push(Doc::HardLine);
        } else if breaks {
            parts.push(Doc::HardLine);
        }

        parts.push(Doc::text(")"));

        Doc::concat(parts)
    }

    fn if_stmt_to_doc(&self, s: &IfStmt) -> Doc {
        let header = self.paren_condition_header("if", &s.condition, s.then_branch.span.start);
        let mut parts = vec![header, self.block_to_doc(&s.then_branch)];

        let (Some(else_branch), Some(else_kw_start)) = (&s.else_branch, s.else_kw_start) else {
            parts.push(self.drain_trailing_doc(s.then_branch.span.end, usize::MAX));

            return Doc::Concat(parts);
        };

        parts.push(self.keyword_after_block(s.then_branch.span.end, else_kw_start, "else"));

        match else_branch {
            ElseBranch::Block(b) => parts.push(self.block_after_keyword_to_doc(b)),
            ElseBranch::If(inner) => {
                parts.push(Doc::text(" "));
                parts.push(self.if_stmt_to_doc(inner));
            }
        }

        Doc::Concat(parts)
    }

    fn switch_stmt_to_doc(&self, s: &SwitchStmt) -> Doc {
        let switch_body_span = Span {
            start: s.brace_start,
            end: s.span.end,
        };

        // Built in source order so each part keeps the comments written in front of it.
        let header = self.paren_condition_header("switch", &s.discriminant, s.brace_start);
        let before_brace = self.drain_leading_doc(s.brace_start);
        let after_open = self.drain_after_open_brace(s.brace_start, s.span.end);
        let mut body = Vec::new();

        let first_case_start = s.cases.first().map(|c| c.span.start).unwrap_or(s.span.end);
        let before_first = self.drain_leading_doc(first_case_start);
        if !matches!(before_first, Doc::Empty) {
            body.push(before_first);
        }

        let mut previous_case_end: Option<usize> = None;

        for (i, case) in s.cases.iter().enumerate() {
            if let Some(prev_end) = previous_case_end {
                body.push(self.gap_between_positions(prev_end, case.span.start));
            }

            body.push(self.drain_leading_doc(case.span.start));

            let mut header = vec![Doc::text("case ")];
            match &case.label {
                CaseLabel::Value(e) => {
                    header.push(self.expr_with_leading(e));
                    // A comment before the `:`, as in `case 1 /*NAME*/ :`.
                    header.push(self.drain_trailing_doc(e.span().end, case.label_span.end));
                }
                CaseLabel::InstanceOf(ty) => {
                    header.push(Doc::text("instanceof "));
                    header.push(self.type_to_doc(ty));
                }
                CaseLabel::Default => {
                    header = vec![Doc::text("default")];
                }
            }

            header.push(Doc::text(":"));
            let stmts_end = case
                .stmts
                .last()
                .map_or(case.label_span.end, |s| s.span().end);
            // Comments after the last statement stay in this case's body, except for the ones
            // directly above the next label which describe that label instead.
            let body_end = s.cases.get(i + 1).map_or(s.span.end, |next| {
                self.case_body_end(stmts_end, next.span.start)
            });
            let body_span = Span {
                start: case.label_span.end,
                end: body_end,
            };
            // A statement on the label's line, such as a block's `{`, keeps the comments after it.
            let label_line = self.line_index.line(case.label_span.end as u32 - 1);
            let header_comments_end = case
                .stmts
                .first()
                .map(|stmt| stmt.span().start)
                .filter(|start| self.line_index.line(*start as u32) == label_line)
                .unwrap_or(case.span.end);
            header.push(self.drain_after_open_brace(case.label_span.end, header_comments_end));
            body.push(Doc::Concat(header));

            let case_inner = self.stmts_to_doc(&case.stmts, body_span);
            if !matches!(case_inner, Doc::Empty) {
                body.push(Doc::Indent(vec![Doc::HardLine, case_inner]));
            }

            let comments_end = self.comment_cursor.borrow().last_end();
            previous_case_end = Some(stmts_end.max(comments_end));
        }

        let prev_end = s.cases.last().map_or(s.brace_start, |c| c.span.end);
        body.push(self.drain_remaining_comments(Some(prev_end), switch_body_span.end));

        Doc::concat(vec![
            header,
            Doc::bracketed(
                Doc::concat(vec![before_brace, Doc::text("{")]),
                after_open,
                Doc::concat(body),
                Doc::text("}"),
            ),
        ])
    }

    fn try_stmt_to_doc(&self, s: &TryStmt) -> Doc {
        let mut parts = vec![Doc::text("try "), self.block_to_doc(&s.body)];
        let mut previous_end = s.body.span.end;

        for catch in &s.catches {
            parts.push(self.keyword_after_block(previous_end, catch.span.start, "catch"));
            previous_end = catch.body.span.end;

            let mut header = vec![Doc::text(" ("), Doc::text(&catch.binding)];
            if let Some(ty) = &catch.type_filter {
                header.push(Doc::text(" instanceof "));
                header.push(self.type_to_doc(ty));
            }

            header.push(Doc::text(")"));
            parts.push(Doc::Concat(header));
            parts.push(self.block_after_keyword_to_doc(&catch.body));
        }

        if let (Some(finally), Some(finally_kw_start)) = (&s.finally, s.finally_kw_start) {
            parts.push(self.keyword_after_block(previous_end, finally_kw_start, "finally"));
            parts.push(self.block_after_keyword_to_doc(finally));
        }

        Doc::Concat(parts)
    }

    /// Render `keyword`, such as `else` or `catch`, after a block ending at `block_end`. Comments
    /// on their own lines between the `}` and the keyword stay there rather than moving between
    /// the keyword and its `{`, and the keyword moves to its own line after them.
    fn keyword_after_block(&self, block_end: usize, keyword_start: usize, keyword: &str) -> Doc {
        // Comments on the keyword's line belong to what follows it.
        let has_trailing = self.has_trailing_line_comment(block_end, keyword_start);
        let trailing = self.drain_trailing_doc(block_end, keyword_start);
        let before_keyword = self.drain_leading_doc(keyword_start);

        if matches!(before_keyword, Doc::Empty) && !has_trailing {
            return Doc::concat(vec![trailing, Doc::text(format!(" {keyword}"))]);
        }

        Doc::concat(vec![
            trailing,
            Doc::HardLine,
            before_keyword,
            Doc::text(keyword),
        ])
    }

    /// Render a block `{ … }` with the comments before its `{` and after it on the same line.
    pub(crate) fn block_to_doc(&self, block: &BlockStmt) -> Doc {
        let before_brace = self.drain_leading_doc(block.span.start);

        // In a one-line block like `{ /* note */ var x; }` the comment belongs to the statement.
        let brace_line = self.line_index.line(block.span.start as u32);
        let first_stmt_line = block
            .stmts
            .first()
            .map(|s| self.line_index.line(s.span().start as u32));
        let after_open = if first_stmt_line != Some(brace_line) {
            self.drain_after_open_brace(block.span.start, block.span.end)
        } else {
            Doc::Empty
        };

        Doc::bracketed(
            Doc::concat(vec![before_brace, Doc::text("{")]),
            after_open,
            self.stmts_to_doc(&block.stmts, block.span),
            Doc::text("}"),
        )
    }

    /// Render ` { … }` after `else`, `catch` or `finally`. A comment on its own line in front of
    /// the `{` keeps that line, so the block starts on a new line instead of after a space.
    fn block_after_keyword_to_doc(&self, block: &BlockStmt) -> Doc {
        let comment_on_own_line = self
            .comment_cursor
            .borrow()
            .peek_before(block.span.start)
            .is_some_and(|c| self.line_index.starts_line(c.span.start as u32));
        let separator = if comment_on_own_line {
            Doc::HardLine
        } else {
            Doc::text(" ")
        };

        Doc::concat(vec![separator, self.block_to_doc(block)])
    }

    /// Where a case body ends when the next label starts at `next_case_start`: before the run of
    /// own-line comments directly above that label, with no blank line in between.
    fn case_body_end(&self, stmts_end: usize, next_case_start: usize) -> usize {
        let stmts_end_line = self.line_index.line(stmts_end.saturating_sub(1) as u32);
        let comments: Vec<&CommentStmt> = self
            .comment_cursor
            .borrow()
            .peek_in(stmts_end, next_case_start)
            .collect();

        let mut body_end = next_case_start;
        for comment in comments.iter().rev() {
            let starts_on_stmts_line =
                self.line_index.line(comment.span.start as u32) == stmts_end_line;
            let blanks = self
                .line_index
                .blank_lines_between(comment.span.end as u32, body_end as u32);
            if starts_on_stmts_line || blanks > 0 {
                break;
            }

            body_end = comment.span.start;
        }

        body_end
    }

    fn stmts_to_doc(&self, stmts: &[Stmt], container: Span) -> Doc {
        let has_content = !stmts.is_empty()
            || self
                .comment_cursor
                .borrow()
                .has_comment_in(container.start + 1, container.end);
        if !has_content {
            return Doc::Empty;
        }

        let mut docs = Vec::new();
        let mut prev_end: Option<usize> = None;
        let spans: Vec<Span> = stmts.iter().map(|stmt| *stmt.span()).collect();
        let mut verbatim_end = 0;

        for (idx, stmt) in stmts.iter().enumerate() {
            let span = *stmt.span();

            if span.start < verbatim_end {
                continue;
            }

            let eff_start = self.effective_start(span);

            if let Some(pe) = prev_end {
                docs.push(self.gap_between_positions(pe, eff_start));
            }

            if let Some(region) = self.fmt_off_region(&spans[idx..], container.end) {
                docs.push(self.drain_leading_doc(region.start));
                docs.push(self.verbatim_doc(region));
                prev_end = Some(region.end);
                verbatim_end = region.end;
                continue;
            }

            docs.push(self.stmt_to_doc_bounded(stmt, container.end));
            prev_end = Some(self.effective_end(span));
        }

        docs.push(self.drain_remaining_comments(prev_end, container.end));

        Doc::concat(docs)
    }

    /// Render a statement with its comments, taking none from `max_pos` on.
    fn stmt_to_doc_bounded(&self, stmt: &Stmt, max_pos: usize) -> Doc {
        let span = *stmt.span();
        let leading = self.drain_leading_doc(span.start);
        let inner = self.stmt_inner_to_doc(stmt);
        let trailing = self.drain_trailing_doc(span.end, max_pos);

        match (&leading, &trailing) {
            (Doc::Empty, Doc::Empty) => inner,
            _ => Doc::concat(vec![leading, inner, trailing]),
        }
    }

    fn stmt_inner_to_doc(&self, stmt: &Stmt) -> Doc {
        match stmt {
            Stmt::Block(block) => self.block_to_doc(block),
            Stmt::If(s) => self.if_stmt_to_doc(s),
            Stmt::While(s) => Doc::concat(vec![
                self.paren_condition_header("while", &s.condition, s.body.span.start),
                self.block_to_doc(&s.body),
            ]),
            Stmt::DoWhile(s) => {
                let condition = &s.condition;
                let mut parts = vec![
                    Doc::text("do "),
                    self.block_to_doc(&s.body),
                    Doc::text(" "),
                    self.drain_leading_doc(s.while_kw_start),
                    Doc::text("while "),
                    self.drain_leading_doc(condition.open),
                    Doc::text("("),
                    self.expr_with_leading_bounded(&condition.inner, condition.close),
                    self.condition_close(condition.inner.span().end, condition.close),
                ];
                self.push_before_semi(&mut parts, s.semi_pos);

                Doc::Concat(parts)
            }
            Stmt::For(s) => {
                let opening = Doc::concat(vec![
                    Doc::text("for "),
                    self.drain_leading_doc(s.header.open),
                    Doc::text("("),
                ]);
                let init_doc = match &s.header.inner.init {
                    None => Doc::Empty,
                    Some(ForInit::Var(v)) => Doc::concat(vec![
                        self.drain_leading_doc(v.span.start),
                        self.var_decl_to_doc(v),
                    ]),
                    Some(ForInit::Assignments(assignments)) => {
                        self.assignment_list_to_doc(assignments)
                    }
                };

                // Built in source order, so each `;` takes the comments written before it.
                let mut parts = vec![opening, init_doc];
                if s.header.inner.init.is_some() {
                    self.push_before_semi(&mut parts, s.header.inner.first_semi);
                } else {
                    // Nothing precedes the first `;`, so its comments hug the `(`.
                    parts.push(self.drain_hugging_doc(s.header.inner.first_semi));
                    parts.push(Doc::text(";"));
                }

                if let Some(condition) = &s.header.inner.condition {
                    parts.push(Doc::text(" "));
                    parts.push(self.expr_with_leading_bounded(condition, s.header.close));
                }

                self.push_before_semi(&mut parts, s.header.inner.second_semi);

                if let Some(update) = &s.header.inner.update {
                    parts.push(Doc::text(" "));
                    parts.push(self.assignment_list_to_doc(update));
                }

                parts.push(self.drain_before_close_doc(s.header.close));
                parts.push(Doc::text(") "));
                parts.push(self.block_to_doc(&s.body));

                Doc::Concat(parts)
            }
            Stmt::Return(s) => match &s.value {
                None => Doc::text("return;"),
                Some(value) => self.keyword_value_to_doc("return", s.span.start, value, s.semi_pos),
            },
            Stmt::Break(_) => Doc::text("break;"),
            Stmt::Continue(_) => Doc::text("continue;"),
            Stmt::Throw(s) => {
                self.keyword_value_to_doc("throw", s.span.start, &s.value, s.semi_pos)
            }
            Stmt::Switch(s) => self.switch_stmt_to_doc(s),
            Stmt::Try(s) => self.try_stmt_to_doc(s),
            Stmt::Var(var_stmt) => self.var_stmt_to_doc(var_stmt),
            Stmt::Assignment(s) => {
                let mut parts = vec![self.assignment_to_doc(&s.assignment)];
                self.push_before_semi(&mut parts, s.semi_pos);

                Doc::Concat(parts)
            }
            Stmt::Expr(s) => {
                let mut parts = vec![self.expr_inner_to_doc(&s.expr)];
                self.push_before_semi(&mut parts, s.semi_pos);

                Doc::Concat(parts)
            }
        }
    }

    /// `return value;` or `throw value;`, for the keyword starting at `start`.
    fn keyword_value_to_doc(
        &self,
        keyword: &str,
        start: usize,
        value: &Expr,
        semi_pos: usize,
    ) -> Doc {
        let value = self.without_parens(value);
        let mut parts = vec![
            Doc::text(keyword),
            self.after_token(start + keyword.len(), value.span().start, || {
                self.expr_with_leading(value)
            }),
        ];
        self.push_before_semi(&mut parts, semi_pos);

        Doc::Concat(parts)
    }
}
