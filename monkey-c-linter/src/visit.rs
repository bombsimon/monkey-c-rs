//! A single walk over the AST that calls every rule at the nodes it checks. Adding a rule means
//! calling its `check_*` function from the matching `dispatch_*` here.
use monkey_c_parser::ast::{
    Ast, Binding, CaseLabel, ElseBranch, Expr, ForInit, FunctionDecl, IfStmt, Stmt,
};

use crate::class_members::ClassMembers;
use crate::function_locals::FunctionLocals;
use crate::{Diagnostic, rules};

/// What rules can read besides the node they check, such as the source text to build fixes from
/// and the class and function the node is in.
pub struct LintContext<'a> {
    pub source: &'a str,
    pub(crate) options: &'a rules::RuleOptions,
    pub(crate) class: Option<&'a ClassMembers<'a>>,
    pub(crate) function: Option<&'a FunctionDecl>,
    pub(crate) locals: Option<&'a FunctionLocals<'a>>,
}

/// `parent` is the expression `expr` is a direct operand of, if any.
fn dispatch_expr(
    expr: &Expr,
    parent: Option<&Expr>,
    ctx: &LintContext,
    diags: &mut Vec<Diagnostic>,
) {
    diags.extend(rules::compound_assignment::check_expr(expr, ctx));
    diags.extend(rules::bool_comparison::check_expr(expr, ctx));
    diags.extend(rules::duplicate_dict_key::check_expr(expr, ctx));
    diags.extend(rules::lang_format_arguments::check_expr(expr, ctx));
    diags.extend(rules::if_same_then_else::check_expr(expr, ctx));
    diags.extend(rules::needless_bool::check_expr(expr, ctx));
    diags.extend(rules::negated_comparison::check_expr(expr, parent, ctx));
    diags.extend(rules::self_assignment::check_expr(expr, ctx));
    diags.extend(rules::string_equality::check_expr(expr, ctx));
}

/// Called once with the file's top-level declarations, for rules about the whole file.
fn dispatch_document(nodes: &[Ast], ctx: &LintContext, diags: &mut Vec<Diagnostic>) {
    diags.extend(rules::one_class_per_file::check_document(nodes, ctx));
}

fn dispatch_ast(ast: &Ast, ctx: &LintContext, diags: &mut Vec<Diagnostic>) {
    diags.extend(rules::super_initializer_call::check_ast(ast, ctx));
    diags.extend(rules::naming_convention::check_ast(ast, ctx));
    diags.extend(rules::complex_function::check_ast(ast, ctx));
    diags.extend(rules::too_many_arguments::check_ast(ast, ctx));
    diags.extend(rules::local_shadows_member::check_ast(ast, ctx));
    diags.extend(rules::unused_private_function::check_ast(ast, ctx));
}

/// Called once for every function, with its locals in `ctx`.
fn dispatch_function(ctx: &LintContext, diags: &mut Vec<Diagnostic>) {
    diags.extend(rules::unused_variable::check_function(ctx));
}

/// Called once for every list of statements, like a block or a `case` arm.
fn dispatch_stmts(stmts: &[Stmt], ctx: &LintContext, diags: &mut Vec<Diagnostic>) {
    diags.extend(rules::needless_bool::check_stmts(stmts, ctx));
    diags.extend(rules::unreachable_code::check_stmts(stmts, ctx));
}

fn dispatch_stmt(stmt: &Stmt, ctx: &LintContext, diags: &mut Vec<Diagnostic>) {
    diags.extend(rules::naming_convention::check_stmt(stmt, ctx));
}

/// Walk `ast`, calling every rule at each node it checks.
pub fn walk(ast: &Ast, ctx: &LintContext, diags: &mut Vec<Diagnostic>) {
    dispatch_ast(ast, ctx, diags);

    match ast {
        Ast::Document(nodes, _) => {
            dispatch_document(nodes, ctx, diags);
            for node in nodes {
                walk(node, ctx, diags);
            }
        }
        Ast::Module(decl) => {
            for node in &decl.body {
                walk(node, ctx, diags);
            }
        }
        Ast::Class(decl) => {
            let members = ClassMembers::collect(decl);
            let class_ctx = LintContext {
                source: ctx.source,
                options: ctx.options,
                class: Some(&members),
                function: None,
                locals: None,
            };

            for node in &decl.body {
                walk(node, &class_ctx, diags);
            }
        }
        Ast::Function(decl) => {
            let locals = FunctionLocals::collect(decl);
            let function_ctx = LintContext {
                source: ctx.source,
                options: ctx.options,
                class: ctx.class,
                function: Some(decl),
                locals: Some(&locals),
            };

            dispatch_function(&function_ctx, diags);

            if let Some(body) = &decl.body {
                walk_stmts(&body.stmts, &function_ctx, diags);
            }
        }
        Ast::Variable(decl) => walk_bindings(&decl.bindings, ctx, diags),
        Ast::Const(decl) => walk_bindings(&decl.bindings, ctx, diags),
        Ast::Typedef(_)
        | Ast::Enum(_)
        | Ast::Import(_)
        | Ast::Using(_)
        | Ast::Annotation(_, _)
        | Ast::Eof => {}
    }
}

fn walk_stmts(stmts: &[Stmt], ctx: &LintContext, diags: &mut Vec<Diagnostic>) {
    dispatch_stmts(stmts, ctx, diags);

    for stmt in stmts {
        walk_stmt(stmt, ctx, diags);
    }
}

fn walk_bindings(bindings: &[Binding], ctx: &LintContext, diags: &mut Vec<Diagnostic>) {
    for binding in bindings {
        if let Some(init) = &binding.initializer {
            walk_expr(init, ctx, diags);
        }
    }
}

fn walk_stmt(stmt: &Stmt, ctx: &LintContext, diags: &mut Vec<Diagnostic>) {
    dispatch_stmt(stmt, ctx, diags);

    match stmt {
        Stmt::Block(b) => walk_stmts(&b.stmts, ctx, diags),
        Stmt::If(s) => {
            // Only at the head of a chain, since it checks the whole chain at once.
            diags.extend(rules::if_same_then_else::check_if(s, ctx));
            diags.extend(rules::ifs_same_cond::check_if(s, ctx));
            diags.extend(rules::redundant_else::check_if(s, ctx));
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
                Some(ForInit::Expr(exprs)) => {
                    for e in exprs {
                        walk_expr(e, ctx, diags);
                    }
                }
                Some(ForInit::Var(v)) => {
                    rules::naming_convention::check_var_decl(v, diags);
                    walk_bindings(&v.bindings, ctx, diags);
                }
                None => {}
            }

            if let Some(c) = &s.header.inner.condition {
                walk_expr(c, ctx, diags);
            }

            for update in s.header.inner.update.iter().flatten() {
                walk_expr(update, ctx, diags);
            }

            walk_stmts(&s.body.stmts, ctx, diags);
        }
        Stmt::Switch(s) => {
            diags.extend(rules::duplicate_case::check_switch(s, ctx));
            diags.extend(rules::switch_fallthrough::check_switch(s, ctx));
            walk_expr(&s.discriminant.inner, ctx, diags);
            for case in &s.cases {
                if let CaseLabel::Value(e) = &case.label {
                    walk_expr(e, ctx, diags);
                }

                walk_stmts(&case.stmts, ctx, diags);
            }
        }
        Stmt::Try(s) => {
            diags.extend(rules::empty_catch::check_try(s, ctx));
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
        Stmt::Var(v) => walk_bindings(&v.bindings, ctx, diags),
        Stmt::Expr(s) => walk_expr(&s.expr, ctx, diags),
        Stmt::Break(_) | Stmt::Continue(_) => {}
    }
}

/// Every `if` passes through here, the head of a chain and each `else if` alike.
fn walk_if(s: &IfStmt, ctx: &LintContext, diags: &mut Vec<Diagnostic>) {
    diags.extend(rules::collapsible_if::check_if(s, ctx));
    diags.extend(rules::empty_if_else::check_if(s, ctx));

    walk_expr(&s.condition.inner, ctx, diags);
    walk_stmts(&s.then_branch.stmts, ctx, diags);

    match &s.else_branch {
        Some(ElseBranch::Block(b)) => walk_stmts(&b.stmts, ctx, diags),
        Some(ElseBranch::If(inner)) => walk_if(inner, ctx, diags),
        None => {}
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
        Expr::Assign(a) => {
            walk_operand(&a.target, Some(expr), ctx, diags);
            walk_operand(&a.value, Some(expr), ctx, diags);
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
