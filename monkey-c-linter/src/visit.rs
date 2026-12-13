//! A single walk over the AST that calls every rule at the nodes it checks. Adding a rule means
//! calling its `check_*` function from the matching `dispatch_*` here.
use monkey_c_parser::ast::{
    Assignment, Ast, Binding, CaseLabel, ElseBranch, EnumDecl, Expr, ForInit, IfStmt, ModuleDecl,
    Span, Stmt, SwitchStmt, TryStmt, VarDecl,
};

use crate::class_members::ClassMembers;
use crate::function_locals::FunctionLocals;
use crate::{Diagnostic, rules};

/// What rules can read besides the node they check, such as the source text to build fixes from
/// and where the node is.
pub struct LintContext<'a> {
    pub source: &'a str,
    pub(crate) options: &'a rules::RuleOptions,
    pub(crate) scope: Scope<'a>,
}

/// Where a node is declared. Code outside any class or function counts as a module's.
#[derive(Clone, Copy)]
pub(crate) enum Scope<'a> {
    Module,
    Class(&'a ClassMembers<'a>),
    Function {
        function: &'a FunctionLocals<'a>,
        class: Option<&'a ClassMembers<'a>>,
    },
}

impl<'a> LintContext<'a> {
    /// The source text of `span`.
    pub fn text(&self, span: Span) -> &'a str {
        self.between(span.start, span.end)
    }

    /// The source text from `start` up to `end`, for the gaps between nodes.
    pub fn between(&self, start: usize, end: usize) -> &'a str {
        &self.source[start..end]
    }

    /// The source text of `expr`, without the whitespace around it.
    pub fn expr_text(&self, expr: &Expr) -> &'a str {
        self.text(*expr.span()).trim()
    }

    /// The context for the inside of `class`.
    fn in_class(&self, class: &'a ClassMembers<'a>) -> Self {
        Self {
            scope: Scope::Class(class),
            ..*self
        }
    }

    /// The context for the inside of `function`, which keeps the class it's in.
    fn in_function(&self, function: &'a FunctionLocals<'a>) -> Self {
        let class = match self.scope {
            Scope::Class(class) => Some(class),
            Scope::Module | Scope::Function { .. } => None,
        };

        Self {
            scope: Scope::Function { function, class },
            ..*self
        }
    }
}

/// Called once with the file's top-level declarations, for rules about the whole file.
fn dispatch_document(nodes: &[Ast], ctx: &LintContext, diags: &mut Vec<Diagnostic>) {
    diags.extend(rules::one_class_per_file::check_document(nodes, ctx));
    diags.extend(rules::unused_using::check_document(nodes, ctx));
}

fn dispatch_module(module: &ModuleDecl, ctx: &LintContext, diags: &mut Vec<Diagnostic>) {
    diags.extend(rules::naming_convention::check_module(module, ctx));
}

fn dispatch_class(class: &ClassMembers, ctx: &LintContext, diags: &mut Vec<Diagnostic>) {
    diags.extend(rules::naming_convention::check_class(class, ctx));
    diags.extend(rules::super_initializer_call::check_class(class, ctx));
    diags.extend(rules::unused_private_function::check_class(class, ctx));
}

fn dispatch_function(function: &FunctionLocals, ctx: &LintContext, diags: &mut Vec<Diagnostic>) {
    diags.extend(rules::complex_function::check_function(function, ctx));
    diags.extend(rules::missing_type_annotation::check_function(
        function, ctx,
    ));
    diags.extend(rules::naming_convention::check_function(function, ctx));
    diags.extend(rules::too_many_arguments::check_function(function, ctx));
    diags.extend(rules::unused_variable::check_function(function, ctx));
}

fn dispatch_enum(decl: &EnumDecl, ctx: &LintContext, diags: &mut Vec<Diagnostic>) {
    diags.extend(rules::naming_convention::check_enum(decl, ctx));
}

/// Called for every `var`, whether a member, a module variable, a local or a `for` loop's.
fn dispatch_var_decl(decl: &VarDecl, ctx: &LintContext, diags: &mut Vec<Diagnostic>) {
    diags.extend(rules::local_shadows_member::check_var_decl(decl, ctx));
    diags.extend(rules::missing_type_annotation::check_var_decl(decl, ctx));
    diags.extend(rules::naming_convention::check_var_decl(decl, ctx));
}

/// Called once for every list of statements, like a block or a `case` arm.
fn dispatch_stmts(stmts: &[Stmt], ctx: &LintContext, diags: &mut Vec<Diagnostic>) {
    diags.extend(rules::needless_bool::check_stmts(stmts, ctx));
    diags.extend(rules::unreachable_code::check_stmts(stmts, ctx));
}

/// Called once for every `if` chain, with its first `if`.
fn dispatch_if_chain(head: &IfStmt, ctx: &LintContext, diags: &mut Vec<Diagnostic>) {
    diags.extend(rules::if_same_then_else::check_if_chain(head, ctx));
    diags.extend(rules::ifs_same_cond::check_if_chain(head, ctx));
    diags.extend(rules::redundant_else::check_if_chain(head, ctx));
}

/// Called for every `if`, the head of a chain and each `else if` alike.
fn dispatch_if(if_stmt: &IfStmt, ctx: &LintContext, diags: &mut Vec<Diagnostic>) {
    diags.extend(rules::collapsible_if::check_if(if_stmt, ctx));
    diags.extend(rules::empty_if_else::check_if(if_stmt, ctx));
}

fn dispatch_switch(switch: &SwitchStmt, ctx: &LintContext, diags: &mut Vec<Diagnostic>) {
    diags.extend(rules::duplicate_case::check_switch(switch, ctx));
    diags.extend(rules::switch_fallthrough::check_switch(switch, ctx));
}

fn dispatch_try(try_stmt: &TryStmt, ctx: &LintContext, diags: &mut Vec<Diagnostic>) {
    diags.extend(rules::empty_catch::check_try(try_stmt, ctx));
}

/// Called for every assignment, whether a statement or a `for` clause.
fn dispatch_assignment(assignment: &Assignment, ctx: &LintContext, diags: &mut Vec<Diagnostic>) {
    if let Assignment::Assign(assign) = assignment {
        diags.extend(rules::compound_assignment::check_assign(assign, ctx));
        diags.extend(rules::self_assignment::check_assign(assign, ctx));
    }
}

/// `parent` is the expression `expr` is a direct operand of, if any.
fn dispatch_expr(
    expr: &Expr,
    parent: Option<&Expr>,
    ctx: &LintContext,
    diags: &mut Vec<Diagnostic>,
) {
    diags.extend(rules::bool_comparison::check_expr(expr, ctx));
    diags.extend(rules::duplicate_dict_key::check_expr(expr, ctx));
    diags.extend(rules::if_same_then_else::check_expr(expr, ctx));
    diags.extend(rules::lang_format_arguments::check_expr(expr, ctx));
    diags.extend(rules::needless_bool::check_expr(expr, ctx));
    diags.extend(rules::negated_comparison::check_expr(expr, parent, ctx));
    diags.extend(rules::string_equality::check_expr(expr, ctx));
}

/// Walk `ast`, calling every rule at each node it checks.
pub fn walk(ast: &Ast, ctx: &LintContext, diags: &mut Vec<Diagnostic>) {
    match ast {
        Ast::Document(nodes, _) => {
            dispatch_document(nodes, ctx, diags);

            for node in nodes {
                walk(node, ctx, diags);
            }
        }
        Ast::Module(decl) => {
            dispatch_module(decl, ctx, diags);

            for node in &decl.body {
                walk(node, ctx, diags);
            }
        }
        Ast::Class(decl) => {
            let class = ClassMembers::collect(decl);
            let class_ctx = ctx.in_class(&class);

            dispatch_class(&class, &class_ctx, diags);

            for node in &decl.body {
                walk(node, &class_ctx, diags);
            }
        }
        Ast::Function(decl) => {
            let function = FunctionLocals::collect(decl);
            let function_ctx = ctx.in_function(&function);

            dispatch_function(&function, &function_ctx, diags);

            if let Some(body) = &decl.body {
                walk_stmts(&body.stmts, &function_ctx, diags);
            }
        }
        Ast::Variable(decl) => walk_var_decl(decl, ctx, diags),
        Ast::Const(decl) => walk_bindings(&decl.bindings, ctx, diags),
        Ast::Enum(decl) => dispatch_enum(decl, ctx, diags),
        Ast::Typedef(_) | Ast::Import(_) | Ast::Using(_) | Ast::Annotation(_, _) | Ast::Eof => {}
    }
}

fn walk_stmts(stmts: &[Stmt], ctx: &LintContext, diags: &mut Vec<Diagnostic>) {
    dispatch_stmts(stmts, ctx, diags);

    for stmt in stmts {
        walk_stmt(stmt, ctx, diags);
    }
}

fn walk_var_decl(decl: &VarDecl, ctx: &LintContext, diags: &mut Vec<Diagnostic>) {
    dispatch_var_decl(decl, ctx, diags);
    walk_bindings(&decl.bindings, ctx, diags);
}

fn walk_bindings(bindings: &[Binding], ctx: &LintContext, diags: &mut Vec<Diagnostic>) {
    for binding in bindings {
        if let Some(init) = &binding.initializer {
            walk_expr(init, ctx, diags);
        }
    }
}

fn walk_stmt(stmt: &Stmt, ctx: &LintContext, diags: &mut Vec<Diagnostic>) {
    match stmt {
        Stmt::Block(b) => walk_stmts(&b.stmts, ctx, diags),
        Stmt::If(s) => {
            dispatch_if_chain(s, ctx, diags);
            walk_if(s, ctx, diags);
        }
        Stmt::While(s) => {
            walk_expr(&s.condition.inner, ctx, diags);
            walk_stmts(&s.body.stmts, ctx, diags);
        }
        Stmt::DoWhile(s) => {
            walk_expr(&s.condition.inner, ctx, diags);
            walk_stmts(&s.body.stmts, ctx, diags);
        }
        Stmt::For(s) => {
            match &s.header.inner.init {
                Some(ForInit::Assignments(assignments)) => {
                    for assignment in assignments {
                        walk_assignment(assignment, ctx, diags);
                    }
                }
                Some(ForInit::Var(v)) => walk_var_decl(v, ctx, diags),
                None => {}
            }

            if let Some(c) = &s.header.inner.condition {
                walk_expr(c, ctx, diags);
            }

            for update in s.header.inner.update.iter().flatten() {
                walk_assignment(update, ctx, diags);
            }

            walk_stmts(&s.body.stmts, ctx, diags);
        }
        Stmt::Switch(s) => {
            dispatch_switch(s, ctx, diags);
            walk_expr(&s.discriminant.inner, ctx, diags);
            for case in &s.cases {
                if let CaseLabel::Value(e) = &case.label {
                    walk_expr(e, ctx, diags);
                }

                walk_stmts(&case.stmts, ctx, diags);
            }
        }
        Stmt::Try(s) => {
            dispatch_try(s, ctx, diags);
            walk_stmts(&s.body.stmts, ctx, diags);

            for catch in &s.catches {
                walk_stmts(&catch.body.stmts, ctx, diags);
            }

            if let Some(finally) = &s.finally {
                walk_stmts(&finally.stmts, ctx, diags);
            }
        }
        Stmt::Throw(s) => walk_expr(&s.value, ctx, diags),
        Stmt::Return(s) => {
            if let Some(v) = &s.value {
                walk_expr(v, ctx, diags);
            }
        }
        Stmt::Var(v) => walk_var_decl(v, ctx, diags),
        Stmt::Assignment(s) => walk_assignment(&s.assignment, ctx, diags),
        Stmt::Expr(s) => walk_expr(&s.expr, ctx, diags),
        Stmt::Break(_) | Stmt::Continue(_) => {}
    }
}

/// Every `if` passes through here, the head of a chain and each `else if` alike.
fn walk_if(s: &IfStmt, ctx: &LintContext, diags: &mut Vec<Diagnostic>) {
    dispatch_if(s, ctx, diags);

    walk_expr(&s.condition.inner, ctx, diags);
    walk_stmts(&s.then_branch.stmts, ctx, diags);

    match &s.else_branch {
        Some(ElseBranch::Block(b)) => walk_stmts(&b.stmts, ctx, diags),
        Some(ElseBranch::If(inner)) => walk_if(inner, ctx, diags),
        None => {}
    }
}

fn walk_assignment(assignment: &Assignment, ctx: &LintContext, diags: &mut Vec<Diagnostic>) {
    dispatch_assignment(assignment, ctx, diags);

    match assignment {
        Assignment::Assign(assign) => {
            walk_expr(&assign.target, ctx, diags);
            walk_expr(&assign.value, ctx, diags);
        }
        Assignment::Increment(increment) => walk_expr(&increment.target, ctx, diags),
    }
}

fn walk_expr(expr: &Expr, ctx: &LintContext, diags: &mut Vec<Diagnostic>) {
    walk_operand(expr, None, ctx, diags);
}

fn walk_operand(
    expr: &Expr,
    parent: Option<&Expr>,
    ctx: &LintContext,
    diags: &mut Vec<Diagnostic>,
) {
    dispatch_expr(expr, parent, ctx, diags);

    match expr {
        Expr::Binary(b) => {
            walk_operand(&b.left, Some(expr), ctx, diags);
            walk_operand(&b.right, Some(expr), ctx, diags);
        }
        Expr::Unary(u) => walk_operand(&u.operand, Some(expr), ctx, diags),
        Expr::Ternary(t) => {
            walk_operand(&t.condition, Some(expr), ctx, diags);
            walk_operand(&t.then_expr, Some(expr), ctx, diags);
            walk_operand(&t.else_expr, Some(expr), ctx, diags);
        }
        Expr::Call(c) => {
            walk_operand(&c.callee, Some(expr), ctx, diags);
            for arg in &c.args {
                walk_operand(&arg.value, Some(expr), ctx, diags);
            }
        }
        Expr::Member(m) => walk_operand(&m.object, Some(expr), ctx, diags),
        Expr::Index(i) => {
            walk_operand(&i.object, Some(expr), ctx, diags);
            walk_operand(&i.index, Some(expr), ctx, diags);
        }
        Expr::New(n) => {
            for arg in &n.args {
                walk_operand(&arg.value, Some(expr), ctx, diags);
            }
        }
        Expr::NewArray(n) => walk_operand(&n.size, Some(expr), ctx, diags),
        Expr::TypeCast(t) => walk_operand(&t.expr, Some(expr), ctx, diags),
        Expr::Array(a) => {
            for entry in &a.entries {
                walk_operand(&entry.value, Some(expr), ctx, diags);
            }
        }
        Expr::Dict(d) => {
            for entry in &d.entries {
                walk_operand(&entry.key, Some(expr), ctx, diags);
                walk_operand(&entry.value, Some(expr), ctx, diags);
            }
        }
        Expr::Paren(p) => walk_operand(&p.inner, Some(expr), ctx, diags),
        Expr::Lit(_) | Expr::Ident(_) | Expr::Me(_) | Expr::Self_(_) | Expr::Bling(_) => {}
    }
}
