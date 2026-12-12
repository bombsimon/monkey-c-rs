//! What a class declares, assigns and refers to, for rules that need to know whether a name is one
//! of its own members. Only the class itself is visible, so inherited members are never known.
use std::collections::HashSet;

use monkey_c_parser::ast::{Ast, Binding, ClassDecl, Expr, FunctionDecl, LiteralValue};

use crate::function_locals::FunctionLocals;
use crate::structural::strip_parens;
use crate::traverse::{self, Node};

pub struct ClassMembers<'a> {
    pub decl: &'a ClassDecl,
    variables: Vec<&'a Binding>,
    functions: Vec<&'a FunctionDecl>,
    assigned: HashSet<&'a str>,
    referenced: HashSet<&'a str>,
}

impl<'a> ClassMembers<'a> {
    pub fn collect(class: &'a ClassDecl) -> Self {
        let mut variables = Vec::new();
        let mut functions = Vec::new();
        let mut assigned = HashSet::new();
        let mut referenced = HashSet::new();

        for node in &class.body {
            match node {
                Ast::Variable(decl) => {
                    variables.extend(decl.bindings.iter());
                    collect_initializer_references(&decl.bindings, &mut referenced);
                }
                Ast::Const(decl) => {
                    collect_initializer_references(&decl.bindings, &mut referenced);
                }
                Ast::Function(function) => {
                    functions.push(function);
                    collect_assigned(function, &mut assigned);
                    collect_references(function, &mut referenced);
                }
                _ => {}
            }
        }

        Self {
            decl: class,
            variables,
            functions,
            assigned,
            referenced,
        }
    }

    /// The methods, in the order they're declared.
    pub fn functions(&self) -> impl Iterator<Item = &'a FunctionDecl> {
        self.functions.iter().copied()
    }

    /// Whether the class declares a `var` member called `name`.
    pub fn declares_variable(&self, name: &str) -> bool {
        self.variables.iter().any(|member| member.name.node == name)
    }

    /// Whether `name` is a `var` member without an initializer that no method assigns.
    pub fn is_never_set(&self, name: &str) -> bool {
        let uninitialized = self
            .variables
            .iter()
            .any(|member| member.name.node == name && member.initializer.is_none());

        uninitialized && !self.is_assigned(name)
    }

    /// Whether any method assigns the member `name`, with `=`, a compound assignment or `++` / `--`.
    pub fn is_assigned(&self, name: &str) -> bool {
        self.assigned.contains(name)
    }

    /// Whether `name` appears in the class as a name, a `x.name` or a `:name` symbol, other than in
    /// a method of that name, so a method that only calls itself still counts as unused.
    pub fn is_referenced(&self, name: &str) -> bool {
        self.referenced.contains(name)
    }
}

/// A bare name assigned in a function with a local of that name is taken as the local, even when
/// the local is declared in another block, so the member never looks assigned when it isn't.
fn collect_assigned<'a>(function: &'a FunctionDecl, assigned: &mut HashSet<&'a str>) {
    let Some(body) = &function.body else {
        return;
    };

    let locals = FunctionLocals::collect(function);

    traverse::stmts(&body.stmts, &mut |node| {
        let Node::Expr(expr) = node else {
            return;
        };

        let target = match expr {
            Expr::Assign(assign) => &assign.target,
            Expr::Unary(unary) if unary.operator.is_increment_or_decrement() => &unary.operand,
            _ => return,
        };

        match strip_parens(target) {
            Expr::Ident(ident) if !locals.declares_before(&ident.name, ident.span.start) => {
                assigned.insert(ident.name.as_str());
            }
            Expr::Member(member)
                if matches!(strip_parens(&member.object), Expr::Me(_) | Expr::Self_(_)) =>
            {
                assigned.insert(member.property.as_str());
            }
            _ => {}
        }
    });
}

/// Any name, property or symbol counts, whatever it resolves to, so a member is never taken as
/// unused when it might not be.
fn referenced_name(expr: &Expr) -> Option<&str> {
    match expr {
        Expr::Ident(ident) => Some(&ident.name),
        Expr::Member(member) => Some(&member.property),
        Expr::Lit(literal) => match &literal.value {
            LiteralValue::Symbol(symbol) => Some(symbol),
            _ => None,
        },
        _ => None,
    }
}

fn collect_references<'a>(function: &'a FunctionDecl, referenced: &mut HashSet<&'a str>) {
    let Some(body) = &function.body else {
        return;
    };

    let own_name = function.name.node.as_str();

    traverse::stmts(&body.stmts, &mut |node| {
        let Node::Expr(expr) = node else {
            return;
        };

        if let Some(name) = referenced_name(expr)
            && name != own_name
        {
            referenced.insert(name);
        }
    });
}

/// Member initializers can hold symbols that are later turned into calls, like `[:onA, :onB]`.
fn collect_initializer_references<'a>(
    bindings: impl IntoIterator<Item = &'a Binding>,
    referenced: &mut HashSet<&'a str>,
) {
    for initializer in bindings
        .into_iter()
        .filter_map(|binding| binding.initializer.as_ref())
    {
        traverse::expr(initializer, &mut |node| {
            if let Node::Expr(expr) = node
                && let Some(name) = referenced_name(expr)
            {
                referenced.insert(name);
            }
        });
    }
}
