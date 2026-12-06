use super::{sample_below, seed_state, sequence::integer, BuiltinFunction, BuiltinRegistry};
use crate::errors::{AddSpan, ErrorSource, Result, Span};
use crate::interpreter::{Value, WORK_LIMIT};
use std::collections::BTreeMap;

pub(super) fn register(registry: &mut BuiltinRegistry) {
    registry.register(
        Box::new(Generator::Weighted),
        "items, weights, length, seed",
        "Draw a reproducible series from a list with integer weights.",
    );
    registry.register(
        Box::new(Generator::Sieve),
        "classes, steps, intersect=false",
        "Mark steps in the union or intersection of modular rhythm classes.",
    );
    registry.register(
        Box::new(Generator::Rewrite),
        "symbols, rules, passes",
        "Generate a symbolic pattern by replacing every symbol simultaneously on each pass.",
    );
}

enum Generator {
    Weighted,
    Sieve,
    Rewrite,
}

impl BuiltinFunction for Generator {
    fn name(&self) -> &'static str {
        match self {
            Self::Weighted => "weighted_choices",
            Self::Sieve => "sieve",
            Self::Rewrite => "rewrite_symbols",
        }
    }

    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        let invalid = |message: &str| ErrorSource::Argument(message.into()).with_span(*span);
        match (self, args, kwargs) {
            (
                Self::Weighted,
                [Value::List(items), Value::List(weights), Value::Number(length), Value::Number(seed)],
                [],
            ) => {
                let length = integer(*length, "Length", *span)?;
                if items.is_empty() || items.len() != weights.len() || !(0..=4096).contains(&length)
                {
                    return Err(invalid(
                        "Use one weight per item and draw at most 4096 items",
                    ));
                }
                let mut total = 0_u64;
                let mut ends = Vec::with_capacity(weights.len());
                for value in weights {
                    let Value::Number(weight) = value else {
                        return Err(invalid("Weights must be nonnegative integers"));
                    };
                    let weight = integer(*weight, "Weight", *span)?;
                    if weight < 0 {
                        return Err(invalid("Weights must be nonnegative integers"));
                    }
                    total += weight as u64;
                    ends.push(total);
                }
                if total == 0 {
                    return Err(invalid("Give at least one item a positive weight"));
                }
                let mut state = seed_state(*seed, *span)?;
                let mut output = Vec::with_capacity(length as usize);
                let mut work = 0;
                for _ in 0..length {
                    let draw = sample_below(&mut state, total);
                    let value = &items[ends.partition_point(|&end| end <= draw)];
                    work += value.clone_work();
                    if work >= WORK_LIMIT {
                        return Err(invalid("Weighted choices exceed the evaluation work limit"));
                    }
                    output.push(value.clone());
                }
                Ok(Value::List(output))
            }
            (Self::Sieve, [Value::List(classes), Value::Number(steps)], _) => {
                let steps = integer(*steps, "Sieve length", *span)?;
                if !(0..=4096).contains(&steps) || !(1..=64).contains(&classes.len()) {
                    return Err(invalid("Choose 1 to 64 classes and up to 4096 steps"));
                }
                let intersect = match kwargs {
                    [] => false,
                    [(name, Value::Boolean(value))] if name == "intersect" => *value,
                    _ => return Err(invalid("Use one boolean intersect option")),
                };
                let classes = classes
                    .iter()
                    .map(|class| {
                        let Value::List(pair) = class else {
                            return Err(invalid("Use [period, phase] for each sieve class"));
                        };
                        let [Value::Number(period), Value::Number(phase)] = pair.as_slice() else {
                            return Err(invalid("Use integer periods and phases"));
                        };
                        let period = integer(*period, "Sieve period", *span)?;
                        if period < 1 {
                            return Err(invalid("Sieve periods must be positive"));
                        }
                        Ok((
                            period,
                            integer(*phase, "Sieve phase", *span)?.rem_euclid(period),
                        ))
                    })
                    .collect::<Result<Vec<_>>>()?;
                Ok(Value::List(
                    (0..steps)
                        .map(|step| {
                            let mut hits = classes
                                .iter()
                                .map(|&(period, phase)| step % period == phase);
                            Value::Boolean(if intersect {
                                hits.all(|hit| hit)
                            } else {
                                hits.any(|hit| hit)
                            })
                        })
                        .collect(),
                ))
            }
            (
                Self::Rewrite,
                [Value::List(symbols), Value::List(rules), Value::Number(passes)],
                [],
            ) => {
                let passes = integer(*passes, "Rewrite passes", *span)?;
                if !(0..=20).contains(&passes) || rules.len() > 256 {
                    return Err(invalid("Use up to 20 passes and 256 distinct rules"));
                }
                let valid_symbols =
                    |items: &[Value]| items.iter().all(|item| matches!(item, Value::String(_)));
                let mut replacements = BTreeMap::new();
                for rule in rules {
                    let Value::List(pair) = rule else {
                        return Err(invalid("Use [symbol, replacement] for each rule"));
                    };
                    let [Value::String(symbol), Value::List(words)] = pair.as_slice() else {
                        return Err(invalid(
                            "Use a text symbol and a list of replacement symbols",
                        ));
                    };
                    if !valid_symbols(words)
                        || replacements
                            .insert(symbol.as_str(), words.as_slice())
                            .is_some()
                    {
                        return Err(invalid("Supply one replacement of text symbols per rule"));
                    }
                }
                if !valid_symbols(symbols) {
                    return Err(invalid("Rewrite inputs must be text symbols"));
                }
                let mut work: usize = symbols.iter().map(Value::clone_work).sum();
                let mut current = symbols.clone();
                for _ in 0..passes {
                    let mut next = Vec::new();
                    for value in &current {
                        let Value::String(symbol) = value else {
                            unreachable!("validated symbols");
                        };
                        let words = replacements
                            .get(symbol.as_str())
                            .copied()
                            .unwrap_or(std::slice::from_ref(value));
                        work += 1 + words.iter().map(Value::clone_work).sum::<usize>();
                        if work >= WORK_LIMIT || next.len() + words.len() > 4096 {
                            return Err(invalid("The expanded symbols exceed the rewrite limit"));
                        }
                        next.extend_from_slice(words);
                    }
                    current = next;
                }
                Ok(Value::List(current))
            }
            _ => Err(invalid(
                "Use the arguments shown in the composition function signature",
            )),
        }
    }
}
