use super::{
    ranked_paths::{self, Node, Path},
    sequence::integer,
    BuiltinRegistry, Implementation,
};
use crate::errors::{AddSpan, CarmenError, ErrorSource, Result, Span};
use crate::interpreter::{EvalExit, Interpreter, Value};
use std::collections::HashMap;

// shortcut: Restrict each step to a small finite domain until composers need wider searches.
const MAX_STATES: usize = 256;
// shortcut: Bound the exact search when many independent choices stay open across long spans.
const MAX_HISTORIES: usize = 2_048;

pub(super) fn register(registry: &mut BuiltinRegistry) {
    registry.insert(
    "solve_rhythm",
    "grid, rules, beats_per_bar, steps_per_beat, first_bar=1, prefer=[], alternative=1, across=[], prefer_across=[]",
    "Rank rhythms of attacks, holds and rests. Report impossible rules at their written bar and beat.",
    Implementation::Contextual(solve_rhythm),
);
    registry.insert(
        "solve_grid",
        "grid, rules, prefer=[], alternative=1, across=[], prefer_across=[]",
        "Solve a grid with composer-defined rules and rank the alternatives by preference cost.",
        Implementation::Contextual(solve),
    );
    registry.insert(
        "check_grid",
        "grid, rules, across=[]",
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

pub(super) fn call(
    engine: &mut Interpreter,
    rule: &Value,
    args: &[Value],
    span: Span,
) -> Result<Value> {
    engine.charge(1 + args.iter().map(Value::clone_work).sum::<usize>(), span)?;
    engine
        .call_function(rule, args, &[], &span)
        .map_err(|error| match error {
            EvalExit::Error(error) => error,
            EvalExit::Return(_) => {
                invalid("Unexpected return while evaluating a grid function", span)
            }
        })
}

fn allows(
    engine: &mut Interpreter,
    rule: &Value,
    args: &[Value],
    step: usize,
    span: Span,
) -> Result<bool> {
    match call(engine, rule, args, span)? {
        Value::Boolean(allowed) => Ok(allowed),
        _ => Err(invalid(
            format!(
                "Rule '{}' must return true or false at step {step}",
                name(rule)
            ),
            span,
        )),
    }
}

fn cost(
    engine: &mut Interpreter,
    preference: &Value,
    args: &[Value],
    step: usize,
    span: Span,
) -> Result<u64> {
    if let Value::Number(points) = call(engine, preference, args, span)? {
        if points.fract() == 0.0 && (0.0..=f64::from(i32::MAX)).contains(&points) {
            return Ok(points as u64);
        }
    }
    Err(invalid(
        format!(
            "Preference '{}' must return a nonnegative integer up to {} at step {step}",
            name(preference),
            i32::MAX
        ),
        span,
    ))
}

struct Scope<'a> {
    steps: Vec<usize>,
    function: &'a Value,
}

impl Scope<'_> {
    fn labels(&self) -> impl Iterator<Item = usize> + '_ {
        self.steps.iter().map(|step| step + 1)
    }

    fn arguments(&self, row: impl Fn(usize) -> Value) -> [Value; 1] {
        [Value::List(
            self.steps.iter().map(|&step| row(step)).collect(),
        )]
    }
}

fn scopes(value: &Value, count: usize, span: Span) -> Result<Vec<Vec<Scope<'_>>>> {
    let shape = || {
        invalid(
            "Each scoped entry needs [steps, a Carmen function taking one argument (rows)]",
            span,
        )
    };
    let Value::List(entries) = value else {
        return Err(shape());
    };
    if entries.len() > 256 {
        return Err(invalid("Use up to 256 scoped entries per option", span));
    }
    let mut by_end: Vec<_> = (0..count).map(|_| Vec::new()).collect();
    for entry in entries {
        let Value::List(pair) = entry else {
            return Err(shape());
        };
        let [Value::List(steps), function @ Value::Function { params, .. }] = pair.as_slice()
        else {
            return Err(shape());
        };
        if params.len() != 1 {
            return Err(shape());
        }
        let mut indices = Vec::new();
        for step in steps {
            let Value::Number(step) = step else {
                return Err(shape());
            };
            let step = integer(*step, "Scoped step", span)?;
            if step < 1
                || step as usize > count
                || indices.last().is_some_and(|last| step as usize <= last + 1)
            {
                return Err(invalid(
                    format!("Scoped steps must increase and be within 1 to {count}"),
                    span,
                ));
            }
            indices.push(step as usize - 1);
        }
        let Some(&last) = indices.last() else {
            return Err(invalid("A scoped entry needs at least one step", span));
        };
        by_end[last].push(Scope {
            steps: indices,
            function,
        });
    }
    Ok(by_end)
}

fn preserve_until(
    local: &[Vec<Scope<'_>>],
    preferred: &[Vec<Scope<'_>>],
    count: usize,
) -> Vec<usize> {
    let mut last_use: Vec<_> = (0..count).collect();
    for (end, scopes) in local.iter().enumerate().chain(preferred.iter().enumerate()) {
        for scope in scopes {
            for &step in &scope.steps {
                last_use[step] = last_use[step].max(end);
            }
        }
    }
    last_use
}

fn check(
    engine: &mut Interpreter,
    args: &[Value],
    kwargs: &[(String, Value)],
    span: Span,
) -> Result<Value> {
    let (rows, rules) = input(args, span)?;
    let across = match kwargs {
        [] => Vec::new(),
        [(name, value)] if name == "across" => scopes(value, rows.len(), span)?,
        _ => return Err(invalid("Use across=[[[steps], rule], ...] once", span)),
    };
    for (index, row) in rows.iter().enumerate() {
        if !matches!(row, Value::List(cells) if cells.iter().all(cell)) {
            return Err(invalid(format!("Step {}: check_grid needs fixed pitches, rests, durations, numbers, or booleans", index + 1), span));
        }
    }
    let empty = Value::List(Vec::new());
    let mut previous = &empty;
    let mut failures = Vec::new();
    for (index, row) in rows.iter().enumerate() {
        let step = index + 1;
        let args = arguments(step, previous, row);
        for rule in rules {
            if !allows(engine, rule, &args, step, span)? {
                failures.push(Value::List(vec![
                    args[0].clone(),
                    Value::String(name(rule).into()),
                ]));
            }
        }
        for scope in across.get(index).into_iter().flatten() {
            let args = scope.arguments(|row| rows[row].clone());
            if !allows(engine, scope.function, &args, step, span)? {
                failures.push(Value::List(vec![
                    Value::Number(step as f64),
                    Value::String(name(scope.function).into()),
                    Value::List(
                        scope
                            .labels()
                            .map(|label| Value::Number(label as f64))
                            .collect(),
                    ),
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

#[derive(Default)]
struct GridState {
    candidate: usize,
    remembered: Vec<(usize, usize)>,
}

fn solve(
    engine: &mut Interpreter,
    args: &[Value],
    kwargs: &[(String, Value)],
    span: Span,
) -> Result<Value> {
    solve_steps(engine, args, kwargs, None, span)
}

fn solve_rhythm(
    engine: &mut Interpreter,
    args: &[Value],
    kwargs: &[(String, Value)],
    span: Span,
) -> Result<Value> {
    let [grid @ Value::List(rows), rules @ Value::List(_), Value::Number(beats), Value::Number(subdivisions)] =
        args
    else {
        return Err(invalid(
            "Use solve_rhythm(grid, rules, beats_per_bar, steps_per_beat)",
            span,
        ));
    };
    let beats = integer(*beats, "Beats per bar", span)?;
    let subdivisions = integer(*subdivisions, "Steps per beat", span)?;
    if !(1..=32).contains(&beats)
        || !(1..=64).contains(&subdivisions)
        || !(1..=256).contains(&rows.len())
    {
        return Err(invalid(
            "Use 1 to 32 beats, 1 to 64 subdivisions and at most 256 steps",
            span,
        ));
    }
    let mut first = None;
    let mut options = Vec::new();
    let state = |cell: &Value| matches!(cell, Value::Number(0.0 | 1.0 | 2.0));
    for row in rows {
        if !matches!(row, Value::List(cells) if cells.iter().all(|cell| match cell {
            Value::List(choices) => !choices.is_empty() && choices.iter().all(state),
            fixed => state(fixed),
        })) {
            return Err(invalid(
                "Rhythm cells contain 0 (rest), 1 (attack), 2 (hold), or a list of those options",
                span,
            ));
        }
    }
    for (name, value) in kwargs {
        if name == "first_bar" {
            if first.is_some() {
                return Err(invalid("Supply first_bar once", span));
            }
            let Value::Number(value) = value else {
                return Err(invalid("Use a positive first bar", span));
            };
            let number = integer(*value, "First bar", span)?;
            if !(1..=10000).contains(&number) {
                return Err(invalid("Use a first bar from 1 to 10,000", span));
            }
            first = Some(number);
        } else {
            options.push((name.clone(), value.clone()));
        }
    }
    let per_bar = beats * subdivisions;
    let steps: Vec<_> = (0..rows.len() as i32)
        .map(|index| {
            let bar = first.unwrap_or(1) + index / per_bar;
            let step = index % per_bar;
            let beat = crate::common::fraction::Fraction::new(
                (subdivisions + step) as u32,
                subdivisions as u32,
            );
            let label = if beat.denominator == 1 {
                beat.numerator.to_string()
            } else {
                beat.to_string()
            };
            PassageStep {
                location: format!("Bar {bar}, beat {label}"),
                held: Vec::new(),
                rhythmic: true,
            }
        })
        .collect();
    solve_steps(
        engine,
        &[grid.clone(), rules.clone()],
        &options,
        Some(&steps),
        span,
    )
}

pub(super) struct PassageStep {
    pub(super) location: String,
    pub(super) held: Vec<usize>,
    pub(super) rhythmic: bool,
}

pub(super) fn solve_steps(
    engine: &mut Interpreter,
    args: &[Value],
    kwargs: &[(String, Value)],
    passage: Option<&[PassageStep]>,
    span: Span,
) -> Result<Value> {
    let (grid, rules) = input(args, span)?;
    let mut preferences: Option<&[Value]> = None;
    let mut alternative = None;
    let mut across = None;
    let mut prefer_across = None;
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
            ("across", value) if across.is_none() => {
                across = Some(scopes(value, grid.len(), span)?)
            }
            ("prefer_across", value) if prefer_across.is_none() => {
                prefer_across = Some(scopes(value, grid.len(), span)?)
            }
            _ => {
                return Err(invalid(
                    "Use prefer, alternative, across, and prefer_across at most once each",
                    span,
                ))
            }
        }
    }
    let preferences = preferences.unwrap_or_default();
    let alternative = alternative.unwrap_or(1);
    let across = across.unwrap_or_default();
    let prefer_across = prefer_across.unwrap_or_default();
    let last_use = preserve_until(&across, &prefer_across, grid.len());
    let empty = Value::List(Vec::new());
    let mut decks = Vec::with_capacity(grid.len());
    let mut rows = vec![vec![Node {
        value: GridState::default(),
        paths: vec![Path::default()],
    }]];
    for (index, row) in grid.iter().enumerate() {
        let step = index + 1;
        let position = passage.map(|steps| &steps[index]);
        decks.push(states(row, step, span)?);
        let previous = rows.last().expect("sentinel or previous step");
        let mut candidates: Vec<Node<GridState>> = Vec::new();
        let mut rejected = vec![false; rules.len()];
        let mut blocked_holds = false;
        let here = across.get(index).map_or(&[][..], Vec::as_slice);
        let penalties = prefer_across.get(index).map_or(&[][..], Vec::as_slice);
        let mut blocked = vec![false; here.len()];
        for (candidate, value) in decks[index].iter().enumerate() {
            let mut histories = HashMap::new();
            'connections: for (parent, node) in previous.iter().enumerate() {
                engine.charge(1, span)?;
                let before = index
                    .checked_sub(1)
                    .map_or(&empty, |previous| &decks[previous][node.value.candidate]);
                if let Some(position) = position {
                    let (Value::List(before), Value::List(current)) = (before, value) else {
                        unreachable!("grid candidates are rows");
                    };
                    if position.rhythmic
                        && current.iter().enumerate().any(|(lane, state)| {
                            *state == Value::Number(2.0)
                                && !matches!(before.get(lane), Some(Value::Number(1.0 | 2.0)))
                        })
                    {
                        blocked_holds = true;
                        continue;
                    }
                    if position
                        .held
                        .iter()
                        .any(|&lane| before[lane] != current[lane])
                    {
                        continue;
                    }
                }
                let args = arguments(step, before, value);
                for (rule, rejected) in rules.iter().zip(&mut rejected) {
                    if !allows(engine, rule, &args, step, span)? {
                        *rejected = true;
                        continue 'connections;
                    }
                }
                let read_row = |row: usize| {
                    if row == index {
                        return value.clone();
                    }
                    if let [fixed] = decks[row].as_slice() {
                        return fixed.clone();
                    }
                    let key = node
                        .value
                        .remembered
                        .binary_search_by_key(&row, |&(row, _)| row)
                        .expect("a future scoped rule keeps this row available");
                    decks[row][node.value.remembered[key].1].clone()
                };
                for (scope, failed) in here.iter().zip(&mut blocked) {
                    if !allows(
                        engine,
                        scope.function,
                        &scope.arguments(read_row),
                        step,
                        span,
                    )? {
                        *failed = true;
                        continue 'connections;
                    }
                }
                let mut penalty = 0;
                for preference in preferences {
                    penalty += cost(engine, preference, &args, step, span)?;
                }
                for scope in penalties {
                    penalty += cost(
                        engine,
                        scope.function,
                        &scope.arguments(read_row),
                        step,
                        span,
                    )?;
                }
                // Paths with the same current row and still-needed choices have identical futures.
                let mut remembered: Vec<_> = node
                    .value
                    .remembered
                    .iter()
                    .copied()
                    .filter(|&(row, _)| last_use[row] > index)
                    .collect();
                if last_use[index] > index && decks[index].len() > 1 {
                    remembered.push((index, candidate));
                }
                let child = if let Some(&child) = histories.get(&remembered) {
                    child
                } else {
                    if candidates.len() == MAX_HISTORIES {
                        return Err(invalid(format!("Step {step}: more than {MAX_HISTORIES} reachable histories. Narrow the choices or shorten the overlapping scopes"), span));
                    }
                    engine.charge(remembered.len(), span)?;
                    let child = candidates.len();
                    histories.insert(remembered.clone(), child);
                    candidates.push(Node {
                        value: GridState {
                            candidate,
                            remembered,
                        },
                        paths: Vec::new(),
                    });
                    child
                };
                ranked_paths::extend(
                    &mut candidates[child].paths,
                    &node.paths,
                    parent,
                    penalty,
                    alternative,
                );
            }
        }
        if candidates.is_empty() {
            let failed =
                rules
                    .iter()
                    .zip(rejected)
                    .filter(|(_, failed)| *failed)
                    .map(|(rule, _)| name(rule).to_owned())
                    .chain(here.iter().zip(blocked).filter(|(_, failed)| *failed).map(
                        |(scope, _)| {
                            format!(
                                "{} at steps {:?}",
                                name(scope.function),
                                scope.labels().collect::<Vec<_>>()
                            )
                        },
                    ))
                    .chain(blocked_holds.then(|| "hold after silence".to_owned()))
                    .collect::<Vec<_>>()
                    .join(", ");

            return Err(invalid(
                format!(
                    "{}: no reachable candidate passes the rules. Rejected by {failed}",
                    position.map_or_else(|| format!("Step {step}"), |at| at.location.clone())
                ),
                span,
            ));
        }
        rows.push(candidates);
    }
    ranked_paths::finish(rows, alternative)
        .map(|result| {
            Value::List(
                result
                    .into_iter()
                    .skip(1)
                    .zip(decks)
                    .map(|(state, deck)| {
                        deck.into_iter()
                            .nth(state.candidate)
                            .expect("solved row has a candidate")
                    })
                    .collect(),
            )
        })
        .map_err(|count| {
            invalid(
                format!("Only {count} distinct grids satisfy the rules"),
                span,
            )
        })
}
