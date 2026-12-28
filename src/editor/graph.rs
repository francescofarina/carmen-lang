//! The source ranges and inputs of a project graph. All ranges use UTF-16 for native editors.

use crate::ast::{Expression, SpannedExpression, SpannedStatement, Statement};
use crate::errors::{AddSpan, ErrorSource, Position, Result, Span};
use crate::interpreter::builtins::function_help;
use crate::lexer::TokenType;
use serde_json::{json, Value};
use std::collections::{BTreeMap, BTreeSet};
use std::fmt::Write;

fn problem(message: &str) -> crate::errors::CarmenError {
    ErrorSource::Argument(message.into()).with_span(Span::single(Position::start()))
}

pub(crate) fn entry_statements(source: &str) -> Result<Vec<SpannedStatement>> {
    if !source.contains("include") {
        return Ok(crate::parse(source)?.statements);
    }
    // Project includes are their own syntax and retain their character offsets in the entry.
    let tokens = crate::tokenize(source)?;
    let mut masked: Vec<char> = source.chars().collect();
    for group in tokens.windows(3) {
        if matches!(&group[0].token_type, TokenType::Identifier(name) if name == "include")
            && matches!(&group[1].token_type, TokenType::String(_))
            && matches!(group[2].token_type, TokenType::Semicolon)
        {
            for ch in &mut masked[group[0].span.start.offset..group[2].span.end.offset] {
                if *ch != '\n' && *ch != '\r' {
                    *ch = ' ';
                }
            }
        }
    }
    Ok(crate::parse(&masked.into_iter().collect::<String>())?.statements)
}

fn name_of(statement: &Statement) -> Option<&str> {
    match statement {
        Statement::VariableDeclaration { name, .. }
        | Statement::ControlDeclaration { name, .. }
        | Statement::FunctionDeclaration { name, .. } => Some(name),
        _ => None,
    }
}

fn expression_of(statement: &Statement) -> Option<&SpannedExpression> {
    match statement {
        Statement::VariableDeclaration { value, .. }
        | Statement::Metadata { value, .. }
        | Statement::Expression(value) => Some(value),
        _ => None,
    }
}

/// Read the graph of editable top-level statements in one Carmen source file.
/// A single explicit integer seed is exposed as `seed: {range, value}`.
pub fn source_graph(source: &str) -> Result<Value> {
    let statements = entry_statements(source)?;
    let mut lengths = vec![(0, 0)];
    for ch in source.chars() {
        let (bytes, units) = lengths[lengths.len() - 1];
        lengths.push((bytes + ch.len_utf8(), units + ch.len_utf16()));
    }
    let extract = |span: Span| &source[lengths[span.start.offset].0..lengths[span.end.offset].0];
    let range = |span: Span| [lengths[span.start.offset].1, lengths[span.end.offset].1];
    let mut visible = BTreeMap::new();
    let mut nodes = Vec::with_capacity(statements.len());
    for (id, statement) in statements.iter().enumerate() {
        let name = name_of(&statement.node);
        let expression = expression_of(&statement.node);
        let edit = match &statement.node {
            Statement::ControlDeclaration { value, .. } => value.span,
            Statement::VariableDeclaration { value, .. } | Statement::Expression(value) => {
                value.span
            }
            _ => statement.span,
        };
        let mut inputs = Vec::new();
        let mut references = References::default();
        statement_references(&statement.node, &mut Vec::new(), &mut references);
        for reference in &references.identifiers {
            let Expression::Identifier(name) = &reference.node else {
                continue;
            };
            if let Some(&origin) = visible.get(name.as_str()) {
                inputs.push(json!({"node": origin, "name": name, "range": range(reference.span)}));
            }
        }
        let mut ports = Vec::new();
        if let Some(expression) = expression {
            let arguments = match &expression.node {
                Expression::Call { args, kwargs, .. } => args
                    .iter()
                    .enumerate()
                    .map(|(index, expr)| (format!("Input {}", index + 1), expr))
                    .chain(kwargs.iter().map(|(name, expr)| (name.clone(), expr)))
                    .collect(),
                Expression::Pipe { left, right } => {
                    let mut items = vec![("Phrase".into(), left.as_ref())];
                    if let Expression::Call { args, kwargs, .. } = &right.node {
                        items.extend(
                            args.iter()
                                .enumerate()
                                .map(|(index, expr)| (format!("Argument {}", index + 1), expr)),
                        );
                        items.extend(kwargs.iter().map(|(name, expr)| (name.clone(), expr)));
                    }
                    items
                }
                _ => vec![("Value".to_owned(), expression)],
            };
            for (name, argument) in arguments {
                ports.push(json!({"name": name, "range": range(argument.span), "text": extract(argument.span)}));
            }
        }
        for reference in references.identifiers {
            let port_range = range(reference.span);
            if ports.iter().any(|port| port["range"] == json!(port_range)) {
                continue;
            }
            let text = extract(reference.span);
            if visible.contains_key(text) {
                ports.push(json!({"name": format!("Reference to {text}"), "range": port_range, "text": text}));
            }
        }
        let kind = match &statement.node {
            Statement::ControlDeclaration { .. } => "Control",
            Statement::FunctionDeclaration { .. } => "Function",
            Statement::Expression(SpannedExpression {
                node: Expression::Score { .. },
                ..
            }) => "Score",
            Statement::Expression(_) => "Output",
            Statement::VariableDeclaration { .. } => match expression.map(|expr| &expr.node) {
                Some(Expression::Call { .. } | Expression::Pipe { .. }) => "Transform",
                Some(Expression::Score { .. }) => "Score",
                _ => "Material",
            },
            _ => "Statement",
        };
        let mut node = json!({
            "id": id, "name": name, "kind": kind, "text": extract(edit),
            "range": range(edit), "statement": range(statement.span),
            "inputs": inputs, "ports": ports,
        });
        references
            .seeds
            .retain(|(callee, _)| !visible.contains_key(callee));
        if let [(_, Some(span))] = references.seeds.as_slice() {
            if let Ok(value) = extract(*span).parse::<i32>() {
                node["seed"] = json!({"range": range(*span), "value": value});
            }
        }
        nodes.push(node);
        if let Some(name) = name {
            visible.insert(name, id);
        }
    }
    Ok(Value::Array(nodes))
}

/// Render the entry's dependency graph as Graphviz DOT.
pub fn source_graph_dot(source: &str) -> Result<String> {
    let graph = source_graph(source)?;
    let nodes = graph.as_array().expect("source graph returns nodes");
    let mut output =
        String::from("digraph Carmen {\n  rankdir=LR;\n  node [shape=box, style=rounded];\n");
    for node in nodes {
        let kind = node["kind"].as_str().expect("node kind");
        let title = node["name"].as_str().unwrap_or(kind);
        let label = if title == kind {
            kind.to_owned()
        } else {
            format!("{title}\n{kind}")
        };
        writeln!(output, "  n{} [label={}];", node["id"], json!(label))
            .expect("writing to a String");
    }
    for node in nodes {
        let inputs = node["inputs"].as_array().expect("node inputs");
        let origins: BTreeSet<_> = inputs
            .iter()
            .map(|input| input["node"].as_u64().expect("node ID"))
            .collect();
        for origin in origins {
            writeln!(output, "  n{origin} -> n{};", node["id"]).expect("writing to a String");
        }
    }
    output.push_str("}\n");
    Ok(output)
}

/// Replace the expression of one unambiguous top-level `let` binding.
pub fn edit_graph_binding(source: &str, name: &str, expression: &str) -> Result<String> {
    let statements = entry_statements(source)?;
    let mut declarations = statements
        .iter()
        .filter(|statement| name_of(&statement.node) == Some(name));
    let Some(Statement::VariableDeclaration { value, .. }) =
        declarations.next().map(|statement| &statement.node)
    else {
        return Err(problem("Choose a top-level let binding from the graph"));
    };
    if declarations.next().is_some() {
        return Err(problem(
            "Choose a binding name declared only once in the entry",
        ));
    }
    let expression = super::experiment_source("", expression)?;
    let replacement = crate::parse(&expression)?;
    let [SpannedStatement {
        node: Statement::Expression(replacement),
        ..
    }] = replacement.statements.as_slice()
    else {
        return Err(problem("Enter one Carmen expression for the binding"));
    };
    let start = byte_offset(source, value.span.start.offset);
    let end = byte_offset(source, value.span.end.offset);
    let replacement = &expression[byte_offset(&expression, replacement.span.start.offset)
        ..byte_offset(&expression, replacement.span.end.offset)];
    let edited = format!("{}{replacement}{}", &source[..start], &source[end..]);
    entry_statements(&edited)?;
    Ok(edited)
}

fn byte_offset(source: &str, offset: usize) -> usize {
    source
        .char_indices()
        .nth(offset)
        .map_or(source.len(), |(byte, _)| byte)
}

#[derive(Default)]
struct References<'a> {
    identifiers: Vec<&'a SpannedExpression>,
    // Count even omitted or unsupported seeds so a second call never wins by accident.
    seeds: Vec<(&'a str, Option<Span>)>,
}

impl<'a> References<'a> {
    fn record_seed(
        &mut self,
        name: &'a str,
        args: &[SpannedExpression],
        kwargs: &[(String, SpannedExpression)],
        piped: bool,
    ) {
        let Some(help) = function_help(name) else {
            return;
        };
        let parameters = help.parameters.split(',').map(str::trim);
        let Some(index) = parameters
            .clone()
            .position(|p| p == "seed" || p.starts_with("seed="))
        else {
            return;
        };
        let valid_options = kwargs.iter().all(|(key, _)| {
            parameters
                .clone()
                .any(|p| p.split_once('=').is_some_and(|(name, _)| name == key))
        });
        let required = parameters.take_while(|p| !p.contains('=')).count();
        let positional = args.len() + usize::from(piped);
        let mut named = kwargs.iter().filter(|(key, _)| key == "seed");
        // Seed is the last positional argument. Parameters following it are keyword-only.
        let span = match (valid_options, named.next(), named.next()) {
            (true, None, _) if positional == index + 1 => args.last().map(|arg| arg.span),
            // Only gen_noise also accepts a positional kind before a named seed.
            (true, Some((_, arg)), None)
                if positional == required || (name == "gen_noise" && positional == index) =>
            {
                Some(arg.span)
            }
            _ => None,
        };
        self.seeds.push((name, span));
    }
}

fn statement_references<'a>(
    statement: &'a Statement,
    scope: &mut Vec<&'a str>,
    output: &mut References<'a>,
) {
    if let Some(expression) = expression_of(statement) {
        expression_references(expression, scope, output, false);
    }
    match statement {
        Statement::FunctionDeclaration { name, params, body } => {
            let base = scope.len();
            scope.push(name);
            scope.extend(params.iter().map(String::as_str));
            block_references(body, scope, output);
            scope.truncate(base);
        }
        Statement::Return { value: Some(value) } => {
            expression_references(value, scope, output, false)
        }
        _ => {}
    }
}

fn block_references<'a>(
    body: &'a [SpannedStatement],
    scope: &mut Vec<&'a str>,
    output: &mut References<'a>,
) {
    let base = scope.len();
    for statement in body {
        statement_references(&statement.node, scope, output);
        if let Some(name) = name_of(&statement.node) {
            scope.push(name);
        }
    }
    scope.truncate(base);
}

fn expression_references<'a>(
    expression: &'a SpannedExpression,
    scope: &mut Vec<&'a str>,
    output: &mut References<'a>,
    piped: bool,
) {
    let mut visit = |expr| expression_references(expr, scope, output, false);
    match &expression.node {
        Expression::Identifier(name) => {
            if !scope.contains(&name.as_str()) {
                output.identifiers.push(expression);
            }
        }
        Expression::Pipe { left, right } => {
            visit(left);
            expression_references(right, scope, output, true);
        }
        Expression::Binary { left, right, .. }
        | Expression::Index {
            object: left,
            index: right,
        } => {
            visit(left);
            visit(right);
        }
        Expression::Lambda { params, body } => {
            let depth = scope.len();
            scope.extend(params.iter().map(String::as_str));
            block_references(body, scope, output);
            scope.truncate(depth);
        }
        Expression::Call {
            callee,
            args,
            kwargs,
        } => {
            visit(callee);
            for expr in args {
                visit(expr);
            }
            for (_, expr) in kwargs {
                visit(expr);
            }
            if let Expression::Identifier(name) = &callee.node {
                if !scope.contains(&name.as_str()) {
                    output.record_seed(name, args, kwargs, piped);
                }
            }
        }
        Expression::If {
            condition,
            then_branch,
            else_branch,
        } => {
            visit(condition);
            visit(then_branch);
            if let Some(expr) = else_branch {
                visit(expr);
            }
        }
        Expression::For {
            variable,
            iterable,
            body,
        } => {
            visit(iterable);
            scope.push(variable);
            expression_references(body, scope, output, false);
            scope.pop();
        }
        Expression::While { condition, body } => {
            visit(condition);
            visit(body);
        }
        Expression::Unary { operand, .. } => visit(operand),
        Expression::List { elements }
        | Expression::Tuple { elements }
        | Expression::Set { elements } => {
            for expression in elements {
                visit(expression);
            }
        }
        Expression::MusicalEvent {
            duration,
            pitches,
            dynamic,
            attributes,
        } => {
            visit(duration);
            visit(pitches);
            if let Some(dynamic) = dynamic {
                visit(dynamic);
            }
            for attribute in attributes {
                visit(attribute);
            }
        }
        Expression::Part { name, body }
        | Expression::Score { name, body }
        | Expression::Movement { name, body } => {
            if let Some(name) = name {
                visit(name);
            }
            visit(body);
        }
        Expression::Staff { number, body } => {
            visit(number);
            visit(body);
        }
        Expression::Timeline { body } => visit(body),
        Expression::Block { statements } => block_references(statements, scope, output),
        Expression::Literal(_) | Expression::PitchClassSet { .. } => {}
    }
}

/// Produce a normal Carmen source edit around the entry's final score expression.
pub fn passage_trial_source(
    source: &str,
    voice: &str,
    movement: usize,
    first: usize,
    last: usize,
    expression: &str,
) -> Result<String> {
    let statements = entry_statements(source)?;
    let is_instrument_override = |statement: &SpannedStatement| match &statement.node {
        Statement::Metadata { key, value, .. } => {
            key == "soundfont"
                || (key == "midi_program" && matches!(value.node, Expression::Tuple { .. }))
        }
        _ => false,
    };
    let Some(SpannedStatement {
        node: Statement::Expression(output),
        ..
    }) = statements
        .iter()
        .rev()
        .find(|statement| !is_instrument_override(statement))
    else {
        return Err(problem(
            "End the project entry with a score expression before trying a passage",
        ));
    };
    let expression = super::experiment_source("", expression)?;
    if !matches!(
        crate::parse(&expression)?.statements.as_slice(),
        [SpannedStatement {
            node: Statement::Expression(_),
            ..
        }]
    ) {
        return Err(problem("Enter one expression that returns a timed phrase"));
    }
    if !(1..=10_000).contains(&first) || !(first..=10_000).contains(&last) || movement == 0 {
        return Err(problem("Enter a valid movement and ordered bar numbers"));
    }
    let trial_name = (1..)
        .map(|index| format!("carmen_passage_trial_{index}"))
        .find(|name| !source.contains(name) && !expression.contains(name))
        .expect("finite source");
    let start = byte_offset(source, output.span.start.offset);
    let end = byte_offset(source, output.span.end.offset);
    let voice = crate::common::utils::quote(voice);
    Ok(format!("{}def {trial_name}(phrase) {{{expression}}};\ntransform_passage({}, {voice}, {first}, {last}, {trial_name}, movement_number={movement}){}",
        &source[..start], &source[start..end], &source[end..]))
}
