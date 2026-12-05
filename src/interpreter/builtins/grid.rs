use super::{
    ranked_paths::{self, Node, Path},
    sequence::integer,
    BuiltinRegistry, Implementation,
};
use crate::errors::{AddSpan, CarmenError, ErrorSource, Result, Span};
use crate::interpreter::{EvalExit, Interpreter, Value};

// shortcut: Restrict each step to a small finite domain until composers need wider searches.
const MAX_STATES: usize = 256;

pub(super) fn register(registry: &mut BuiltinRegistry) {
    registry.insert(
        "solve_grid",
        "grid, rules, prefer=[], alternative=1",
        "Solve a grid with composer-defined rules and rank the alternatives by preference cost.",
        Implementation::Contextual(solve),
    );
    registry.insert(
        "check_grid",
        "grid, rules",
        "Report one-based steps and rule names where a written grid fails composer-defined rules.",
        Implementation::Contextual(check),
    );
}

fn invalid(message: impl Into<String>, span: Span) -> CarmenError {
    ErrorSource::Argument(message.into()).with_span(span)
}

fn input(args: &[Value], span: Span) -> Result<(&[Value], &[Value])> {
    let [Value::List(rows), Value::List(rules)] = args else {
        return Err(invalid(
            "Supply a grid and a list of Carmen rule functions",
            span,
        ));
    };
    let Some(Value::List(first)) = rows.first() else {
        return Err(invalid("The grid needs a list for every step", span));
    };
    if rows.len() > 256 || !(1..=16).contains(&first.len()) {
        return Err(invalid(
            "A grid supports 1 to 256 steps and 1 to 16 cells per step",
            span,
        ));
    }
    if rows
        .iter()
        .any(|row| !matches!(row, Value::List(cells) if cells.len() == first.len()))
    {
        return Err(invalid(
            "Every grid step needs the same number of cells",
            span,
        ));
    }
    validate_functions(rules, span)?;
    Ok((rows, rules))
}

fn validate_functions(functions: &[Value], span: Span) -> Result<()> {
    if functions.len() > 16
        || functions
            .iter()
            .any(|value| !matches!(value, Value::Function { params, .. } if params.len() == 3))
    {
        return Err(invalid(
            "Supply up to 16 Carmen functions taking (step, previous, current)",
            span,
        ));
    }
    Ok(())
}

fn name(function: &Value) -> &str {
    let Value::Function { name, .. } = function else {
        unreachable!("validated Carmen function")
    };
    name
}

fn cell(value: &Value) -> bool {
    matches!(
        value,
        Value::Pitch(_)
            | Value::PitchClass(_)
            | Value::Duration(_)
            | Value::Rest
            | Value::Boolean(_)
    ) || matches!(value, Value::Number(number) if number.is_finite())
}

fn arguments(step: usize, previous: &Value, current: &Value) -> [Value; 3] {
    [
        Value::Number(step as f64),
        previous.clone(),
        current.clone(),
    ]
}

fn call(engine: &mut Interpreter, rule: &Value, args: &[Value; 3], span: Span) -> Result<Value> {
    engine.charge(1, span)?;
    engine
        .call_function(rule, args, &[], &span)
        .map_err(|error| match error {
            EvalExit::Error(error) => error,
            EvalExit::Return(_) => {
                invalid("Unexpected return while evaluating a grid function", span)
            }
        })
}

fn allows(engine: &mut Interpreter, rule: &Value, args: &[Value; 3], span: Span) -> Result<bool> {
    match call(engine, rule, args, span)? {
        Value::Boolean(allowed) => Ok(allowed),
        _ => Err(invalid(
            format!(
                "Rule '{}' must return true or false at step {}",
                name(rule),
                args[0]
            ),
            span,
        )),
    }
}

fn check(
    engine: &mut Interpreter,
    args: &[Value],
    kwargs: &[(String, Value)],
    span: Span,
) -> Result<Value> {
    let (rows, rules) = input(args, span)?;
    if !kwargs.is_empty() {
        return Err(invalid("check_grid needs a written grid and rules", span));
    }
    let empty = Value::List(Vec::new());
    let mut previous = &empty;
    let mut failures = Vec::new();
    for (index, row) in rows.iter().enumerate() {
        let step = index + 1;
        if !matches!(row, Value::List(cells) if cells.iter().all(cell)) {
            return Err(invalid(format!("Step {step}: check_grid needs fixed pitches, rests, durations, numbers, or booleans"), span));
        }
        let args = arguments(step, previous, row);
        for rule in rules {
            if !allows(engine, rule, &args, span)? {
                failures.push(Value::List(vec![
                    args[0].clone(),
                    Value::String(name(rule).into()),
                ]));
            }
        }
        previous = row;
    }
    Ok(Value::List(failures))
}

fn states(row: &Value, step: usize, span: Span) -> Result<Vec<Value>> {
    let Value::List(cells) = row else {
        unreachable!("grid rows validated")
    };
    let mut states = vec![Vec::new()];
    for value in cells {
        let choices = match value {
            Value::List(choices) => choices.as_slice(),
            fixed => std::slice::from_ref(fixed),
        };
        if choices.is_empty() || choices.len() > MAX_STATES || !choices.iter().all(cell) {
            return Err(invalid(format!("Step {step}: use a fixed cell or a nonempty list of up to {MAX_STATES} pitches, rests, durations, numbers, or booleans"), span));
        }
        let mut unique = Vec::new();
        for choice in choices {
            if !unique.contains(&choice) {
                unique.push(choice);
            }
        }
        if states.len() * unique.len() > MAX_STATES {
            return Err(invalid(format!("Step {step}: more than {MAX_STATES} candidates. Narrow the choices or lock another cell"), span));
        }
        states = states
            .into_iter()
            .flat_map(|prefix| {
                unique.iter().map(move |&choice| {
                    let mut candidate = prefix.clone();
                    candidate.push(choice.clone());
                    candidate
                })
            })
            .collect();
    }
    Ok(states.into_iter().map(Value::List).collect())
}

fn solve(
    engine: &mut Interpreter,
    args: &[Value],
    kwargs: &[(String, Value)],
    span: Span,
) -> Result<Value> {
    let (grid, rules) = input(args, span)?;
    let mut preferences: Option<&[Value]> = None;
    let mut alternative = None;
    for (key, value) in kwargs {
        match (key.as_str(), value) {
            ("prefer", Value::List(functions)) if preferences.is_none() => {
                validate_functions(functions, span)?;
                preferences = Some(functions);
            }
            ("alternative", Value::Number(value)) if alternative.is_none() => {
                let index = integer(*value, "Alternative", span)?;
                if !(1..=8).contains(&index) {
                    return Err(invalid("Alternative must be from 1 to 8", span));
                }
                alternative = Some(index as usize);
            }
            _ => {
                return Err(invalid(
                    "Use prefer=[cost functions] and alternative=1..8 once each",
                    span,
                ))
            }
        }
    }
    let preferences = preferences.unwrap_or_default();
    let alternative = alternative.unwrap_or(1);
    let mut rows = vec![vec![Node {
        value: Value::List(Vec::new()),
        paths: vec![Path::default()],
    }]];
    for (index, row) in grid.iter().enumerate() {
        let step = index + 1;
        let previous = rows.last().expect("sentinel or previous step");
        let mut candidates = Vec::new();
        let mut rejected = vec![false; rules.len()];
        for value in states(row, step, span)? {
            let mut paths = Vec::new();
            'connections: for (parent, node) in previous.iter().enumerate() {
                engine.charge(1, span)?;
                let args = arguments(step, &node.value, &value);
                for (index, rule) in rules.iter().enumerate() {
                    if !allows(engine, rule, &args, span)? {
                        rejected[index] = true;
                        continue 'connections;
                    }
                }
                let mut cost = 0;
                for preference in preferences {
                    let value = call(engine, preference, &args, span)?;
                    let Value::Number(points) = value else {
                        return Err(invalid(
                            format!(
                                "Preference '{}' must return a nonnegative integer at step {step}",
                                name(preference)
                            ),
                            span,
                        ));
                    };
                    let points = integer(points, "Preference cost", span)?;
                    let points = u64::try_from(points).map_err(|_| {
                        invalid(
                            format!(
                                "Preference '{}' returned negative cost at step {step}",
                                name(preference)
                            ),
                            span,
                        )
                    })?;
                    cost += points;
                }
                ranked_paths::extend(&mut paths, &node.paths, parent, cost, alternative);
            }
            if !paths.is_empty() {
                candidates.push(Node { value, paths });
            }
        }
        if candidates.is_empty() {
            let failed = rules
                .iter()
                .zip(rejected)
                .filter(|(_, failed)| *failed)
                .map(|(rule, _)| name(rule))
                .collect::<Vec<_>>()
                .join(", ");
            return Err(invalid(
                format!(
                    "Step {step}: no reachable candidate passes the rules. Rejected by {failed}"
                ),
                span,
            ));
        }
        rows.push(candidates);
    }
    ranked_paths::finish(rows, alternative)
        .map(|mut result| {
            result.remove(0);
            Value::List(result)
        })
        .map_err(|count| {
            invalid(
                format!("Only {count} distinct grids satisfy the rules"),
                span,
            )
        })
}
