//! Expressions, including binary chains that break before their operators.

use monkey_c_parser::ast::{
    Assignment, BinaryOperator, Expr, LiteralValue, ParenExpr, UnaryOperator,
};

use crate::Printer;
use crate::doc::Doc;
use crate::options::{self, Numbers, ResourceRef};

/// Which side of a binary operator an operand is on.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum OperandSide {
    Left,
    Right,
}

/// One operand of a binary chain, and whether it gets parentheses the source didn't have.
struct ChainOperand<'a> {
    expr: &'a Expr,
    parenthesized: bool,
}

/// The groups of operators readers tell apart, to see which mixes need parentheses to read right.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum OperatorFamily {
    Additive,
    Multiplicative,
    Shift,
    Bitwise,
    Comparison,
    TypeCheck,
    Logical,
}

impl Printer<'_> {
    fn binary_chain_parts(
        &self,
        operands: &[ChainOperand],
        ops: &[(&BinaryOperator, usize)],
        outer_max_pos: usize,
    ) -> Vec<Doc> {
        let mut parts: Vec<Doc> = Vec::new();

        for (i, operand) in operands.iter().enumerate() {
            let span = *operand.expr.span();
            let leading = self.drain_leading_doc(span.start);

            // Comments between an operand and its operator are placed around the operator.
            let inner_max = ops
                .get(i)
                .map(|(_, op_pos)| *op_pos)
                .unwrap_or(outer_max_pos);

            // Asked before rendering the operand, since a nested chain takes the comment after it.
            let breaks = ops
                .get(i)
                .is_some_and(|(_, op_pos)| self.token_starts_new_line(span.end, *op_pos));

            let inner = match operand.expr {
                Expr::Binary(e) if operand.parenthesized => Doc::concat(vec![
                    Doc::text("("),
                    self.binary_chain_to_doc(
                        operand.expr,
                        &e.operator,
                        true,
                        span.end.min(inner_max),
                    ),
                    Doc::text(")"),
                ]),
                Expr::Binary(e) => {
                    self.binary_chain_to_doc(operand.expr, &e.operator, false, inner_max)
                }
                _ => self.expr_inner_to_doc_ctx(operand.expr, inner_max),
            };

            parts.push(leading);
            parts.push(inner);

            if i + 1 < operands.len() {
                let (op, op_pos) = ops[i];
                let op_text = op.as_str();
                let op_end = op_pos + op_text.len();
                let op_line = self.line_index.line(op_pos as u32);
                let next_start = operands[i + 1].expr.span().start;

                // A comment after the operator that ends the line keeps the operator at the end of
                // the line in front of it, as in `left || // c`, rather than moving past it.
                let comment_after_op = self.node_starts_new_line(op_end, next_start);
                parts.push(self.drain_before_token(span.end, op_pos));

                if comment_after_op {
                    let op_on_operand_line = op_line == self.line_index.line(span.end as u32 - 1);
                    parts.push(if breaks {
                        Doc::HardLine
                    } else if op_on_operand_line {
                        Doc::text(" ")
                    } else {
                        Doc::Line
                    });
                    parts.push(Doc::text(op_text));
                    parts.push(self.drain_trailing_doc(op_end, next_start));
                    parts.push(Doc::HardLine);
                } else {
                    parts.push(if breaks { Doc::HardLine } else { Doc::Line });
                    parts.push(Doc::text(format!("{op_text} ")));
                }
            } else {
                parts.push(self.drain_trailing_doc(span.end, outer_max_pos));
            }
        }

        parts
    }

    fn binary_chain_to_doc(
        &self,
        expr: &Expr,
        op: &BinaryOperator,
        outermost: bool,
        outer_max_pos: usize,
    ) -> Doc {
        let mut operands: Vec<ChainOperand> = Vec::new();
        let mut ops: Vec<(&BinaryOperator, usize)> = Vec::new();
        self.collect_binary_chain(expr, op, &mut operands, &mut ops);

        let inner = self.binary_chain_parts(&operands, &ops, outer_max_pos);

        if outermost {
            Doc::Group(vec![Doc::Indent(inner)])
        } else {
            Doc::Group(inner)
        }
    }

    /// Operators that bind as tight share one chain, so `a + b - c + d` wraps at every `+` and
    /// `-`, while `b * c` in `a + b * c` stays a tight group of its own and keeps the grouping
    /// visible after wrapping.
    fn collect_binary_chain<'a>(
        &self,
        expr: &'a Expr,
        chain_op: &BinaryOperator,
        operands: &mut Vec<ChainOperand<'a>>,
        ops: &mut Vec<(&'a BinaryOperator, usize)>,
    ) {
        if let Expr::Binary(be) = expr
            && be.operator.precedence() == chain_op.precedence()
        {
            let left = self.operand_without_parens(&be.left, be.operator, OperandSide::Left);
            self.collect_chain_operand(left, be.operator, chain_op, operands, ops);
            ops.push((&be.operator, be.op_pos));

            if ends_with_cast(&be.left) {
                self.after_cast.borrow_mut().insert(be.right.span().start);
            }

            let right = self.operand_without_parens(&be.right, be.operator, OperandSide::Right);
            self.collect_chain_operand(right, be.operator, chain_op, operands, ops);

            return;
        }

        operands.push(ChainOperand {
            expr,
            parenthesized: false,
        });
    }

    /// An operand that reads ambiguously under `parent` becomes its own parenthesized operand
    /// instead of joining the chain.
    fn collect_chain_operand<'a>(
        &self,
        operand: &'a Expr,
        parent: BinaryOperator,
        chain_op: &BinaryOperator,
        operands: &mut Vec<ChainOperand<'a>>,
        ops: &mut Vec<(&'a BinaryOperator, usize)>,
    ) {
        if self.parens == options::Parens::Normalize
            && let Expr::Binary(inner) = operand
            && needs_clarifying_parens(inner.operator, parent)
        {
            // These parentheses already open the operand after a cast, so the ones inside are free
            // to go.
            self.after_cast.borrow_mut().remove(&operand.span().start);
            operands.push(ChainOperand {
                expr: operand,
                parenthesized: true,
            });

            return;
        }

        self.collect_binary_chain(operand, chain_op, operands, ops);
    }

    /// `expr` without the parentheses around it, in a place where any expression reads the same.
    pub(crate) fn without_parens<'a>(&self, expr: &'a Expr) -> &'a Expr {
        self.strip_parens(expr, |_| true)
    }

    /// A ternary's condition without parentheses, unless it's a ternary itself, which would read
    /// as a chain, or ends in a cast, whose type would take the `?` as nullable.
    fn condition_without_parens<'a>(&self, expr: &'a Expr) -> &'a Expr {
        self.strip_parens(expr, |inner| {
            !matches!(inner, Expr::Ternary(_)) && !ends_with_cast(inner)
        })
    }

    /// A ternary branch without parentheses. A nested ternary keeps them in the `then` branch,
    /// where it's hard to tell which `:` belongs to which `?`, and a cast keeps them in the
    /// `else` branch, where whatever follows the ternary could extend its type.
    fn branch_without_parens<'a>(&self, expr: &'a Expr, branch: Branch) -> &'a Expr {
        self.strip_parens(expr, |inner| {
            let keeps = match branch {
                Branch::Then => matches!(inner, Expr::Ternary(_)),
                Branch::Else => ends_with_cast(inner),
            };

            !keeps
        })
    }

    /// The operand of a prefix operator like `!` or `-` without parentheses around a name,
    /// literal, call or other operand that precedence can't split. Another prefix operator keeps
    /// them, since `-(-x)` would otherwise become the decrement `--x`.
    fn simple_without_parens<'a>(&self, expr: &'a Expr) -> &'a Expr {
        self.strip_parens(expr, |inner| is_simple(inner) && !is_prefix_unary(inner))
    }

    /// What a member access, index or call is applied to, without parentheses around a name, call,
    /// member access or index. A literal keeps them, since `(360).toFloat()` reads more clearly
    /// than `360.toFloat()`, and so does `new`, where `new Foo().bar()` would hide which part
    /// `new` applies to.
    pub(crate) fn receiver_without_parens<'a>(&self, expr: &'a Expr) -> &'a Expr {
        self.strip_parens(expr, |inner| {
            matches!(
                inner,
                Expr::Paren(_)
                    | Expr::Call(_)
                    | Expr::Member(_)
                    | Expr::Index(_)
                    | Expr::Ident(_)
                    | Expr::Me(_)
                    | Expr::Self_(_)
                    | Expr::Bling(_)
            )
        })
    }

    /// `operand` of a `parent` operator without parentheses that can't change how it groups:
    /// around an operator that binds tighter, or one that binds as tight on the left, since every
    /// operator is left-associative. On the right, the same associative operator regroups freely
    /// too, so `a || (b || c)` is `a || b || c`.
    fn operand_without_parens<'a>(
        &self,
        operand: &'a Expr,
        parent: BinaryOperator,
        side: OperandSide,
    ) -> &'a Expr {
        self.strip_parens(operand, |inner| match inner {
            inner if is_simple(inner) => true,
            Expr::Binary(binary) => {
                let inner_precedence = binary.operator.precedence();
                let parent_precedence = parent.precedence();
                let groups = inner_precedence > parent_precedence
                    || (inner_precedence == parent_precedence && side == OperandSide::Left)
                    || (side == OperandSide::Right
                        && associative(binary.operator).is_some()
                        && associative(binary.operator) == associative(parent));

                groups && !ends_with_cast(inner)
            }
            _ => false,
        })
    }

    /// Peel off parentheses around `expr` for as long as they may be dropped and `redundant` holds
    /// for what's inside them.
    fn strip_parens<'a>(&self, expr: &'a Expr, redundant: impl Fn(&Expr) -> bool) -> &'a Expr {
        let mut current = expr;
        while let Expr::Paren(p) = current
            && self.drops_parens(p)
            && redundant(&p.inner)
        {
            current = &p.inner;
        }

        current
    }

    fn drops_parens(&self, paren: &ParenExpr) -> bool {
        self.parens == options::Parens::Normalize
            && !self.has_written_comments_in(paren.span)
            && !self.after_cast.borrow().contains(&paren.span.start)
    }

    pub(crate) fn condition_to_doc(&self, expr: &Expr) -> Doc {
        if let Expr::Binary(e) = expr {
            let mut operands: Vec<ChainOperand> = Vec::new();
            let mut ops: Vec<(&BinaryOperator, usize)> = Vec::new();
            self.collect_binary_chain(expr, &e.operator, &mut operands, &mut ops);

            // Comments after the `)` of `if (…)` belong to the header, not the last operand.
            return Doc::Concat(self.binary_chain_parts(&operands, &ops, expr.span().end));
        }

        self.expr_with_leading(expr)
    }

    /// The comma-separated assignments of a `for` loop's init or update clause.
    pub(crate) fn assignment_list_to_doc(&self, assignments: &[Assignment]) -> Doc {
        let mut parts = Vec::new();
        for (i, assignment) in assignments.iter().enumerate() {
            if i > 0 {
                parts.push(Doc::text(", "));
            }

            parts.push(self.drain_leading_doc(assignment.span().start));
            parts.push(self.assignment_to_doc(assignment));
        }

        Doc::concat(parts)
    }

    pub(crate) fn assignment_to_doc(&self, assignment: &Assignment) -> Doc {
        match assignment {
            Assignment::Assign(assign) => Doc::concat(vec![
                self.expr_with_leading(&assign.target),
                self.token_then_expr(
                    assign.target.span().end,
                    assign.operator.as_str(),
                    assign.op_pos,
                    self.without_parens(&assign.value),
                ),
            ]),
            Assignment::Increment(increment) if increment.prefix => Doc::concat(vec![
                Doc::text(increment.operator.as_str()),
                self.expr_with_leading(&increment.target),
            ]),
            Assignment::Increment(increment) => Doc::concat(vec![
                self.expr_with_leading(&increment.target),
                Doc::text(increment.operator.as_str()),
            ]),
        }
    }

    pub(crate) fn expr_with_leading(&self, expr: &Expr) -> Doc {
        let span = *expr.span();
        let leading = self.drain_leading_doc(span.start);
        let inner = self.expr_inner_to_doc(expr);

        Doc::concat(vec![leading, inner])
    }

    /// Like [`Self::expr_with_leading`] but no comment from `outer_max_pos` on is drained, so the
    /// delimiter there keeps the comments after it.
    pub(crate) fn expr_with_leading_bounded(&self, expr: &Expr, outer_max_pos: usize) -> Doc {
        let leading = self.drain_leading_doc(expr.span().start);
        let inner = self.expr_inner_to_doc_ctx(expr, outer_max_pos);

        Doc::concat(vec![leading, inner])
    }

    fn expr_inner_to_doc_ctx(&self, expr: &Expr, outer_max_pos: usize) -> Doc {
        match expr {
            // A `//` after the last operand of an array entry stays after the `,`.
            Expr::Binary(e) => self.binary_chain_to_doc(
                expr,
                &e.operator,
                true,
                expr.span().end.min(outer_max_pos),
            ),
            Expr::Paren(e) => self.paren_to_doc(e, e.span.end.min(outer_max_pos)),
            _ => self.expr_inner_to_doc(expr),
        }
    }

    /// `(inner)` with the comments before `)`, which moves to a line of its own when one of them
    /// ends the line. Asked before rendering `inner`, since a nested chain takes those comments.
    fn paren_to_doc(&self, paren: &ParenExpr, max_pos: usize) -> Doc {
        let inner_end = paren.inner.span().end;
        let close_starts_line = self.token_starts_new_line(inner_end, max_pos);
        let inner = self.expr_with_leading_bounded(&paren.inner, max_pos);
        let trailing = self.drain_before_token(inner_end, max_pos);
        let before_close = if close_starts_line {
            Doc::HardLine
        } else {
            Doc::Empty
        };

        Doc::concat(vec![
            Doc::text("("),
            inner,
            trailing,
            before_close,
            Doc::text(")"),
        ])
    }

    pub(crate) fn expr_inner_to_doc(&self, expr: &Expr) -> Doc {
        match expr {
            // Comments after a following `;` or `,` aren't the chain's to take.
            Expr::Binary(e) => self.binary_chain_to_doc(expr, &e.operator, true, expr.span().end),
            Expr::Unary(e) => match e.operator {
                UnaryOperator::ResourceRef if self.resource_ref == ResourceRef::Bare => {
                    self.expr_with_leading(&e.operand)
                }
                _ => Doc::concat(vec![
                    Doc::text(e.operator.as_str()),
                    self.expr_with_leading(self.simple_without_parens(&e.operand)),
                ]),
            },
            Expr::Ternary(e) => {
                let condition = self.expr_with_leading(self.condition_without_parens(&e.condition));
                let condition_end = e.condition.span().end;
                let question_break = self.line_before_token(condition_end, e.question_pos);
                let before_question = self.drain_before_token(condition_end, e.question_pos);
                let then_expr =
                    self.after_token(e.question_pos + 1, e.then_expr.span().start, || {
                        self.expr_with_leading(
                            self.branch_without_parens(&e.then_expr, Branch::Then),
                        )
                    });
                let then_end = e.then_expr.span().end;
                let colon_break = self.line_before_token(then_end, e.colon_pos);
                let before_colon = self.drain_before_token(then_end, e.colon_pos);
                let else_expr = self.after_token(e.colon_pos + 1, e.else_expr.span().start, || {
                    self.expr_with_leading(self.branch_without_parens(&e.else_expr, Branch::Else))
                });

                Doc::Group(vec![
                    condition,
                    before_question,
                    Doc::Indent(vec![
                        question_break,
                        Doc::text("?"),
                        then_expr,
                        before_colon,
                        colon_break,
                        Doc::text(":"),
                        else_expr,
                    ]),
                ])
            }
            Expr::Call(e) => {
                if let Some(chain) = self.member_chain_to_doc(expr) {
                    return chain;
                }

                let callee = self.expr_with_leading(self.receiver_without_parens(&e.callee));

                Doc::concat(vec![
                    callee,
                    self.call_arguments_to_doc(&e.args, e.args_open, e.span.end),
                ])
            }
            Expr::Member(e) => {
                if let Some(chain) = self.member_chain_to_doc(expr) {
                    return chain;
                }

                Doc::concat(vec![
                    self.expr_with_leading(self.receiver_without_parens(&e.object)),
                    Doc::text(format!(".{}", e.property)),
                ])
            }
            Expr::Index(e) => {
                let mut parts = vec![
                    self.expr_with_leading(self.receiver_without_parens(&e.object)),
                    Doc::text("["),
                    self.expr_with_leading(self.without_parens(&e.index)),
                ];
                parts.push(self.drain_before_close_doc(e.span.end - 1));
                parts.push(Doc::text("]"));
                Doc::Concat(parts)
            }
            Expr::New(e) => {
                // Drained here or the first argument would claim them and move them inside `(`.
                let class = Doc::concat(vec![
                    Doc::text("new "),
                    Doc::Indent(vec![
                        self.drain_leading_doc(e.class_span.start),
                        Doc::text(&e.class),
                    ]),
                ]);

                Doc::concat(vec![
                    class,
                    self.call_arguments_to_doc(&e.args, e.args_open, e.span.end),
                ])
            }
            Expr::NewArray(e) => {
                let mut parts = vec![Doc::text("new")];
                if let Some(ty) = &e.element_type {
                    parts.push(Doc::text(" "));
                    parts.push(self.type_to_doc(ty));
                } else {
                    parts.push(Doc::text(" "));
                }
                parts.push(Doc::text("["));
                parts.push(self.expr_with_leading(self.without_parens(&e.size)));
                let close_pos = e.span.end - if e.is_byte_array { 2 } else { 1 };
                parts.push(self.drain_before_close_doc(close_pos));
                parts.push(Doc::text(if e.is_byte_array { "]b" } else { "]" }));

                Doc::Concat(parts)
            }
            Expr::TypeCast(e) => Doc::concat(vec![
                self.expr_with_leading(&e.expr),
                Doc::text(" as "),
                self.cast_type_to_doc(&e.target_type, &self.source[e.target_type.span.end..]),
            ]),
            Expr::Array(e) => self.format_array(e),
            Expr::Dict(e) => self.format_dict(e),
            Expr::Lit(e) => Doc::text(literal_text(&e.value, &self.numbers)),
            Expr::Ident(e) => Doc::text(&e.name),
            Expr::Paren(e) => self.paren_to_doc(e, e.span.end),
            Expr::Me(_) => Doc::text("me"),
            Expr::Self_(_) => Doc::text("self"),
            Expr::Bling(_) => Doc::text("$"),
        }
    }
}

/// A literal as the formatter writes it.
pub(crate) fn literal_text(value: &LiteralValue, numbers: &Numbers) -> String {
    match value {
        LiteralValue::Number(v) => v.clone(),
        LiteralValue::Long(v) => numbers.long(v),
        LiteralValue::Hex(v) | LiteralValue::HexLong(v) => numbers.hex(v),
        LiteralValue::Float(lit) => numbers.float(lit),
        LiteralValue::Double(lit) => numbers.double(lit),
        LiteralValue::String(v) => format!("\"{v}\""),
        LiteralValue::Char(v) => format!("'{v}'"),
        LiteralValue::Boolean(v) => v.to_string(),
        LiteralValue::Symbol(v) => format!(":{v}"),
        LiteralValue::Null => "null".to_string(),
        LiteralValue::NaN => "NaN".to_string(),
    }
}

#[derive(Clone, Copy)]
enum Branch {
    Then,
    Else,
}

/// Whether `expr` holds together as one operand whatever operator is around it.
fn is_simple(expr: &Expr) -> bool {
    match expr {
        Expr::Unary(_)
        | Expr::Paren(_)
        | Expr::Call(_)
        | Expr::Member(_)
        | Expr::Index(_)
        | Expr::New(_)
        | Expr::NewArray(_)
        | Expr::Array(_)
        | Expr::Dict(_)
        | Expr::Lit(_)
        | Expr::Ident(_)
        | Expr::Me(_)
        | Expr::Self_(_)
        | Expr::Bling(_) => true,
        Expr::Binary(_) | Expr::Ternary(_) | Expr::TypeCast(_) => false,
    }
}

/// The operator `op` is the same as for regrouping, for those where `a op (b op c)` always equals
/// `a op b op c`. `+` and `*` aren't among them, since `"x" + (1 + 2)` is `"x3"` and floats round
/// differently when regrouped.
fn associative(op: BinaryOperator) -> Option<BinaryOperator> {
    match op {
        BinaryOperator::And | BinaryOperator::AndKeyword => Some(BinaryOperator::And),
        BinaryOperator::Or | BinaryOperator::OrKeyword => Some(BinaryOperator::Or),
        BinaryOperator::BitAnd | BinaryOperator::BitOr | BinaryOperator::BitXor => Some(op),
        _ => None,
    }
}

/// Whether `inner` right under `parent` needs parentheses to read right, even where precedence
/// doesn't. That's `*`, `/` and `%` mixed and `&&` inside `||`, as in Prettier, and every mix
/// where Monkey C groups differently from C, like `a + b << c` meaning `a + (b << c)`.
fn needs_clarifying_parens(inner: BinaryOperator, parent: BinaryOperator) -> bool {
    match (operator_family(inner), operator_family(parent)) {
        (OperatorFamily::Logical, OperatorFamily::Logical) => {
            associative(inner) != associative(parent)
        }
        (OperatorFamily::Logical, _)
        | (_, OperatorFamily::Logical)
        | (OperatorFamily::Additive, OperatorFamily::Additive) => false,
        (inner_family, parent_family) if inner_family == parent_family => inner != parent,
        (
            OperatorFamily::Additive | OperatorFamily::Multiplicative | OperatorFamily::Comparison,
            OperatorFamily::Additive | OperatorFamily::Multiplicative | OperatorFamily::Comparison,
        )
        | (OperatorFamily::Shift, OperatorFamily::Comparison)
        | (OperatorFamily::Comparison, OperatorFamily::Shift) => false,
        _ => true,
    }
}

fn operator_family(op: BinaryOperator) -> OperatorFamily {
    match op {
        BinaryOperator::Add | BinaryOperator::Sub => OperatorFamily::Additive,
        BinaryOperator::Mul | BinaryOperator::Div | BinaryOperator::Mod => {
            OperatorFamily::Multiplicative
        }
        BinaryOperator::LeftShift | BinaryOperator::RightShift => OperatorFamily::Shift,
        BinaryOperator::BitAnd | BinaryOperator::BitOr | BinaryOperator::BitXor => {
            OperatorFamily::Bitwise
        }
        BinaryOperator::Eq
        | BinaryOperator::NotEq
        | BinaryOperator::Lt
        | BinaryOperator::LtEq
        | BinaryOperator::Gt
        | BinaryOperator::GtEq => OperatorFamily::Comparison,
        BinaryOperator::InstanceOf | BinaryOperator::Has => OperatorFamily::TypeCheck,
        BinaryOperator::And
        | BinaryOperator::AndKeyword
        | BinaryOperator::Or
        | BinaryOperator::OrKeyword => OperatorFamily::Logical,
    }
}

fn is_prefix_unary(expr: &Expr) -> bool {
    matches!(expr, Expr::Unary(_))
}

/// Whether the rightmost part of `expr` is a cast, whose type would take a `|` or `or` after it
/// as one more union member.
fn ends_with_cast(expr: &Expr) -> bool {
    match expr {
        Expr::TypeCast(_) => true,
        Expr::Binary(e) => ends_with_cast(&e.right),
        Expr::Unary(e) => ends_with_cast(&e.operand),
        Expr::Ternary(e) => ends_with_cast(&e.else_expr),
        _ => false,
    }
}
