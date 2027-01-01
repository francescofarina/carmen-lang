//! Resolve aliases in declaration order. The initializer sees the previous binding.
//! Only an unbroken chain of identifiers can authorize a shared source edit.

use super::{literal, Patch};
use crate::ast::{BinaryOp, Expression, Program, SpannedExpression, SpannedStatement, Statement};
use crate::core::Score;
use crate::errors::Span;
use std::collections::{BTreeMap, BTreeSet};

pub(super) const INDIRECT: &str =
    "This instrument has a computed or indirect use. Edit its definition in Source to keep every player's gestures.";

#[derive(Hash)]
pub(super) struct Member {
    pub track: usize,
    source: usize,
    pub parameters: BTreeSet<String>,
}

#[derive(Clone, Copy)]
struct Origin<'a> {
    name: &'a str,
    value: Span,
}

#[derive(Clone, Copy)]
enum Binding<'a> {
    Patch(Origin<'a>),
    Player(Origin<'a>),
    Other,
}

pub(super) struct Shared {
    pub name: String,
    pub value: Span,
    pub members: Vec<Member>,
    pub locked: Option<&'static str>,
}

#[derive(Default)]
struct Bindings<'a> {
    scopes: Vec<BTreeMap<&'a str, Binding<'a>>>,
    globals: Vec<(&'a str, Origin<'a>)>,
    parts: BTreeMap<usize, Origin<'a>>,
    inline: BTreeSet<usize>,
    indirect: BTreeSet<usize>,
    deferred: BTreeSet<&'a str>,
    functions: usize,
}

impl<'a> Bindings<'a> {
    fn lookup(&self, name: &str) -> Binding<'a> {
        self.scopes
            .iter()
            .rev()
            .find_map(|s| s.get(name))
            .copied()
            .unwrap_or(Binding::Other)
    }

    fn bind(&mut self, name: &'a str, binding: Binding<'a>) {
        if self.scopes.len() == 1 {
            if let Binding::Patch(root) = binding {
                self.globals.push((name, root));
            }
        }
        self.scopes
            .last_mut()
            .expect("active scope")
            .insert(name, binding);
    }

    fn player(&self, expr: &SpannedExpression) -> Option<Origin<'a>> {
        match &expr.node {
            Expression::Identifier(id) => match self.lookup(id) {
                Binding::Player(root) => Some(root),
                _ => None,
            },
            Expression::Part { .. } => self.parts.get(&expr.span.start.offset).copied(),
            _ => None,
        }
    }

    fn block(&mut self, statements: &'a [SpannedStatement], part: Option<usize>) {
        self.scopes.push(BTreeMap::new());
        for (i, statement) in statements.iter().enumerate() {
            match &statement.node {
                Statement::VariableDeclaration { name, value } => {
                    let binding = match &value.node {
                        Expression::Identifier(id) if self.functions == 0 => {
                            // A block may return the value of its final declaration.
                            if i + 1 == statements.len() && self.scopes.len() > 1 && part.is_none()
                            {
                                self.visit(value);
                            }
                            self.lookup(id)
                        }
                        Expression::Call { .. } | Expression::Tuple { .. }
                            if self.scopes.len() == 1 && literal(value) =>
                        {
                            Binding::Patch(Origin {
                                name,
                                value: value.span,
                            })
                        }
                        _ => {
                            self.visit(value);
                            self.player(value).map_or(Binding::Other, Binding::Player)
                        }
                    };
                    self.bind(name, binding);
                }
                Statement::Metadata { key, value } => {
                    if let (Some(owner), "synth", 0) = (part, key.as_str(), self.functions) {
                        if let Expression::Identifier(name) = &value.node {
                            if let Binding::Patch(root) = self.lookup(name) {
                                self.parts.insert(owner, root);
                            }
                            continue;
                        }
                        if literal(value) {
                            self.inline.insert(owner);
                            continue;
                        }
                    }
                    self.visit(value);
                }
                Statement::Expression(expr) | Statement::Return { value: Some(expr) } => {
                    self.visit(expr);
                }
                Statement::FunctionDeclaration { name, params, body } => {
                    self.bind(name, Binding::Other);
                    self.function(params, body);
                }
                Statement::ControlDeclaration { name, .. } => self.bind(name, Binding::Other),
                Statement::Return { value: None } => {}
            }
        }
        self.scopes.pop();
    }

    fn function(&mut self, params: &'a [String], body: &'a [SpannedStatement]) {
        self.functions += 1;
        self.scopes.push(
            params
                .iter()
                .map(|s| (s.as_str(), Binding::Other))
                .collect(),
        );
        self.block(body, None);
        self.scopes.pop();
        self.functions -= 1;
    }

    fn visit(&mut self, expr: &'a SpannedExpression) {
        match &expr.node {
            Expression::Identifier(name) => {
                if let Binding::Patch(root) = self.lookup(name) {
                    self.indirect.insert(root.value.start.offset);
                }
                // Functions can read a global declared or reassigned after their definition.
                if self.functions > 0
                    && !self
                        .scopes
                        .iter()
                        .skip(1)
                        .any(|s| s.contains_key(name.as_str()))
                {
                    self.deferred.insert(name);
                }
            }
            Expression::Part { name, body } => {
                if let Some(name) = name {
                    self.visit(name);
                }
                match &body.node {
                    Expression::Block { statements } => {
                        self.block(statements, Some(expr.span.start.offset))
                    }
                    _ => self.visit(body),
                }
            }
            Expression::Block { statements } => self.block(statements, None),
            Expression::Lambda { params, body } => self.function(params, body),
            Expression::For {
                variable,
                iterable,
                body,
            } => {
                self.visit(iterable);
                self.scopes
                    .push(BTreeMap::from([(variable.as_str(), Binding::Other)]));
                self.visit(body);
                self.scopes.pop();
            }
            Expression::If {
                condition,
                then_branch,
                else_branch,
            } => {
                self.visit(condition);
                self.visit(then_branch);
                if let Some(other) = else_branch {
                    self.visit(other);
                }
            }
            Expression::Call {
                callee,
                args,
                kwargs,
            } => {
                self.visit(callee);
                for arg in args.iter().chain(kwargs.iter().map(|(_, value)| value)) {
                    self.visit(arg);
                }
            }
            Expression::List { elements }
            | Expression::Tuple { elements }
            | Expression::Set { elements } => {
                for element in elements {
                    self.visit(element);
                }
            }
            Expression::Unary { operand, .. } => self.visit(operand),
            Expression::Score { name, body } | Expression::Movement { name, body } => {
                if let Some(name) = name {
                    self.visit(name);
                }
                self.visit(body);
            }
            Expression::Timeline { body } => self.visit(body),
            Expression::Binary {
                left,
                operator: BinaryOp::Add,
                right,
            } => {
                self.visit(left);
                self.visit(right);
                // Part::merge keeps the left source even when the sound came from the right.
                if let Some(root) = self.player(right) {
                    self.indirect.insert(root.value.start.offset);
                }
            }
            Expression::Binary { left, right, .. }
            | Expression::Pipe { left, right }
            | Expression::Index {
                object: left,
                index: right,
            }
            | Expression::Staff {
                number: left,
                body: right,
            }
            | Expression::While {
                condition: left,
                body: right,
            } => {
                self.visit(left);
                self.visit(right);
            }
            Expression::MusicalEvent {
                duration,
                pitches,
                dynamic,
                attributes,
            } => {
                self.visit(duration);
                self.visit(pitches);
                if let Some(mark) = dynamic {
                    self.visit(mark);
                }
                for attribute in attributes {
                    self.visit(attribute);
                }
            }
            Expression::Literal(_) | Expression::PitchClassSet { .. } => {}
        }
    }
}

pub(super) fn shared(program: &Program, score: &Score, selected: Span) -> Option<Shared> {
    let mut bindings = Bindings::default();
    bindings.block(&program.statements, None);
    debug_assert!(bindings.scopes.is_empty() && bindings.functions == 0);
    let root = bindings.parts.get(&selected.start.offset)?;
    let indirect = bindings.indirect.contains(&root.value.start.offset)
        || bindings
            .globals
            .iter()
            .any(|(name, origin)| origin.value == root.value && bindings.deferred.contains(name));
    let mut members = Vec::new();
    let mut unseen: BTreeSet<_> = bindings
        .parts
        .iter()
        .filter_map(|(&at, owner)| (owner.value == root.value).then_some(at))
        .collect();
    let mut unresolved = false;
    for (track, part) in score.timelines().flat_map(|(t, _)| &t.parts).enumerate() {
        if Patch::for_part(part).is_none() {
            continue;
        }
        let Some(source) = part.source.as_ref().map(|span| span.start.offset) else {
            unresolved = true;
            continue;
        };
        let Some(owner) = bindings.parts.get(&source) else {
            unresolved |= !bindings.inline.contains(&source);
            continue;
        };
        if owner.value == root.value {
            unseen.remove(&source);
            members.push(Member {
                track,
                source,
                parameters: part
                    .automation()
                    .map(|(_, lane)| lane.parameter.clone())
                    .collect(),
            });
        }
    }
    debug_assert!(members.windows(2).all(|pair| pair[0].track < pair[1].track));
    Some(Shared {
        name: root.name.to_owned(),
        value: root.value,
        members,
        locked: (unresolved && (indirect || !unseen.is_empty())).then_some(INDIRECT),
    })
}
