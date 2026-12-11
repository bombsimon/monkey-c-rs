//! What a class declares and assigns, for rules that need to know whether a name is one of its own
//! members. Only the class itself is visible, so inherited members are never known.
use std::collections::HashSet;

use monkey_c_parser::ast::{Ast, Binding, ClassDecl, Expr, FunctionDecl, UnaryOperator};

use crate::structural::strip_parens;
use crate::traverse::{self, Node};

pub struct ClassMembers<'a> {
    variables: Vec<&'a Binding>,
    assigned: HashSet<&'a str>,
}

impl<'a> ClassMembers<'a> {
    pub fn collect(class: &'a ClassDecl) -> Self {
        let mut variables = Vec::new();
        let mut assigned = HashSet::new();

        for node in &class.body {
            match node {
                Ast::Variable(decl) => variables.extend(decl.bindings.iter()),
                Ast::Function(function) => collect_assigned(function, &mut assigned),
                _ => {}
            }
        }

        Self {
            variables,
            assigned,
        }
    }

    /// The `var` members, without `const`s, which can't be assigned.
    pub fn variables(&self) -> impl Iterator<Item = &'a Binding> {
        self.variables.iter().copied()
    }

    /// Whether the class declares a `var` member called `name`.
    pub fn declares_variable(&self, name: &str) -> bool {
        self.variables.iter().any(|member| member.name.node == name)
    }

    /// Whether any method assigns the member `name`, with `=`, a compound assignment or `++` / `--`.
    pub fn is_assigned(&self, name: &str) -> bool {
        self.assigned.contains(name)
    }
}

/// The parameters and `var`s declared anywhere in `function`.
fn local_names(function: &FunctionDecl) -> HashSet<&str> {
    let mut names: HashSet<&str> = function
        .parameters
        .iter()
        .map(|parameter| parameter.name.node.as_str())
        .collect();

    if let Some(body) = &function.body {
        traverse::stmts(&body.stmts, &mut |node| {
            if let Node::Var(decl) = node {
                names.extend(
                    decl.bindings
                        .iter()
                        .map(|binding| binding.name.node.as_str()),
                );
            }
        });
    }

    names
}

/// A bare name assigned in a function with a local of that name is taken as the local, even when
/// the local is declared in another block, so the member never looks assigned when it isn't.
fn collect_assigned<'a>(function: &'a FunctionDecl, assigned: &mut HashSet<&'a str>) {
    let Some(body) = &function.body else {
        return;
    };

    let locals = local_names(function);

    traverse::stmts(&body.stmts, &mut |node| {
        let Node::Expr(expr) = node else {
            return;
        };

        let target = match expr {
            Expr::Assign(assign) => &assign.target,
            Expr::Unary(unary)
                if matches!(
                    unary.operator,
                    UnaryOperator::PreInc
                        | UnaryOperator::PreDec
                        | UnaryOperator::PostInc
                        | UnaryOperator::PostDec
                ) =>
            {
                &unary.operand
            }
            _ => return,
        };

        match strip_parens(target) {
            Expr::Ident(ident) if !locals.contains(ident.name.as_str()) => {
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
