use super::sequence::integer;
use super::{grid, seed_state, BuiltinFunction, BuiltinRegistry, Implementation};
use crate::errors::{AddSpan, ErrorSource, Result, Span};
use crate::interpreter::{Interpreter, Value, WORK_LIMIT};
use std::cmp::Ordering;

pub(super) fn register(registry: &mut BuiltinRegistry) {
    for (name, parameters, summary, call) in [
        (
            "map",
            "list, fn",
            "Apply a function to every element of a list.",
            map as fn(&mut Interpreter, &[Value], &[(String, Value)], Span) -> Result<Value>,
        ),
        (
            "filter",
            "list, fn",
            "Keep elements of a list where the predicate returns true.",
            filter,
        ),
        (
            "reduce",
            "list, initial, fn",
            "Fold a list from left to right using an accumulator function.",
            reduce,
        ),
        (
            "flat_map",
            "list, fn",
            "Map each element to a list and concatenate one level.",
            flat_map,
        ),
        (
            "zip_with",
            "list_a, list_b, fn",
            "Combine pairs from two lists using a two-argument function.",
            zip_with,
        ),
        (
            "any",
            "list, fn",
            "Return true if the predicate holds for at least one element.",
            any_fn,
        ),
        (
            "all",
            "list, fn",
            "Return true if the predicate holds for every element.",
            all_fn,
        ),
        (
            "sort_by",
            "list, key_fn",
            "Sort a list by the comparable keys returned by key_fn.",
            sort_by,
        ),
    ] {
        registry.insert(name, parameters, summary, Implementation::Contextual(call));
    }

    use FuncBuiltin::*;
    for (function, parameters, summary) in [
        (Reverse, "list_or_string", "Reverse the elements of a list or characters of a string."),
        (
            Rotate,
            "list_or_phrase, steps",
            "Rotate a list or timed phrase cyclically by steps (positive shifts left, negative right).",
        ),
        (
            Slice,
            "list_or_string, start, end",
            "Extract a sub-slice using zero-based indices (negative indices count from the end).",
        ),
        (
            Flatten,
            "list, depth=1",
            "Flatten nested lists up to the specified depth.",
        ),
        (
            Interleave,
            "lists",
            "Interleave elements round-robin across a list of lists.",
        ),
        (
            Partition,
            "list, size_or_sizes",
            "Split a list into chunks of fixed size or cycling sizes.",
        ),
        (
            Zip,
            "list_a, list_b",
            "Pair corresponding elements from two lists into [a, b] pairs.",
        ),
        (Unique, "list", "Remove duplicate values while preserving first-seen order."),
        (
            Sort,
            "list, descending=false",
            "Sort numbers, strings, pitches, or durations in ascending or descending order.",
        ),
        (
            Permute,
            "list, seed",
            "Deterministically reorder any list using a seed.",
        ),
        (
            Permutations,
            "list",
            "Generate all permutations of a list (up to 7 elements).",
        ),
        (
            Combinations,
            "list, k",
            "Generate all k-element combinations of a list.",
        ),
        (
            Repeat,
            "value, count",
            "Repeat a value count times into a list.",
        ),
        (Take, "list, count", "Take the first count elements of a list."),
        (Drop, "list, count", "Drop the first count elements of a list."),
        (
            Enumerate,
            "list",
            "Pair each element with its zero-based index: [index, item].",
        ),
        (Abs, "x", "Absolute value of a number."),
        (
            Min,
            "a, b_or_rest...",
            "Minimum of a list or two or more numbers, pitches, or durations.",
        ),
        (
            Max,
            "a, b_or_rest...",
            "Maximum of a list or two or more numbers, pitches, or durations.",
        ),
        (Clamp, "x, low, high", "Clamp a number into [low, high]."),
        (Floor, "x", "Largest integer less than or equal to x."),
        (Ceil, "x", "Smallest integer greater than or equal to x."),
        (Round, "x", "Round a number to the nearest integer."),
        (Sin, "x", "Sine of x in radians."),
        (Cos, "x", "Cosine of x in radians."),
        (Tan, "x", "Tangent of x in radians."),
        (Sqrt, "x", "Square root of a non-negative number."),
        (Pow, "base, exponent", "Raise base to exponent."),
        (Log, "x, base=e", "Logarithm of a positive number."),
        (Exp, "x", "Exponential e^x."),
        (
            ModWrap,
            "x, modulus",
            "Euclidean modulo wrapping x cleanly into [0, modulus).",
        ),
        (Split, "text, separator", "Split a string by separator."),
        (Join, "list, separator=\"\"", "Join strings or values with a separator."),
        (
            Contains,
            "collection, item",
            "Check whether a list, set, or string contains an item or substring.",
        ),
        (Replace, "text, from, to", "Replace occurrences of a substring."),
        (ToString, "value", "Convert any Carmen value to its string representation."),
        (Uppercase, "text", "Convert a string to uppercase."),
        (Lowercase, "text", "Convert a string to lowercase."),
    ] {
        registry.register(Box::new(function), parameters, summary);
    }
}

fn is_callable(value: &Value) -> bool {
    matches!(value, Value::Function { .. } | Value::BuiltinFunction(_))
}

fn map(
    engine: &mut Interpreter,
    args: &[Value],
    kwargs: &[(String, Value)],
    span: Span,
) -> Result<Value> {
    if !kwargs.is_empty() {
        return Err(ErrorSource::Argument("map takes (list, fn)".into()).with_span(span));
    }
    let [iterable, func] = args else {
        return Err(
            ErrorSource::Argument("map needs a list and a function".into()).with_span(span),
        );
    };
    if !is_callable(func) {
        return Err(
            ErrorSource::Type("map second argument must be a function".into()).with_span(span),
        );
    }
    let items = match iterable {
        Value::List(items) | Value::Tuple(items) => items.as_slice(),
        _ => {
            return Err(
                ErrorSource::Type("map first argument must be a list".into()).with_span(span),
            )
        }
    };
    let mut out = Vec::with_capacity(items.len());
    for item in items {
        out.push(grid::call(engine, func, std::slice::from_ref(item), span)?);
    }
    Ok(Value::List(out))
}

fn filter(
    engine: &mut Interpreter,
    args: &[Value],
    kwargs: &[(String, Value)],
    span: Span,
) -> Result<Value> {
    if !kwargs.is_empty() {
        return Err(ErrorSource::Argument("filter takes (list, fn)".into()).with_span(span));
    }
    let [Value::List(items), func] = args else {
        return Err(
            ErrorSource::Argument("filter needs a list and a predicate".into()).with_span(span),
        );
    };
    if !is_callable(func) {
        return Err(
            ErrorSource::Type("filter second argument must be a function".into()).with_span(span),
        );
    }
    let mut out = Vec::new();
    for item in items {
        if grid::call(engine, func, std::slice::from_ref(item), span)?.is_truthy() {
            out.push(item.clone());
        }
    }
    Ok(Value::List(out))
}

fn reduce(
    engine: &mut Interpreter,
    args: &[Value],
    kwargs: &[(String, Value)],
    span: Span,
) -> Result<Value> {
    if !kwargs.is_empty() {
        return Err(
            ErrorSource::Argument("reduce takes (list, initial, fn)".into()).with_span(span),
        );
    }
    let [Value::List(items), initial, func] = args else {
        return Err(ErrorSource::Argument(
            "reduce needs a list, initial value, and function".into(),
        )
        .with_span(span));
    };
    if !is_callable(func) {
        return Err(
            ErrorSource::Type("reduce third argument must be a function".into()).with_span(span),
        );
    }
    let mut acc = initial.clone();
    for item in items {
        acc = grid::call(engine, func, &[acc, item.clone()], span)?;
    }
    Ok(acc)
}

fn flat_map(
    engine: &mut Interpreter,
    args: &[Value],
    kwargs: &[(String, Value)],
    span: Span,
) -> Result<Value> {
    if !kwargs.is_empty() {
        return Err(ErrorSource::Argument("flat_map takes (list, fn)".into()).with_span(span));
    }
    let [Value::List(items), func] = args else {
        return Err(
            ErrorSource::Argument("flat_map needs a list and a function".into()).with_span(span),
        );
    };
    if !is_callable(func) {
        return Err(
            ErrorSource::Type("flat_map second argument must be a function".into()).with_span(span),
        );
    }
    let mut out = Vec::new();
    for item in items {
        match grid::call(engine, func, std::slice::from_ref(item), span)? {
            Value::List(sub) => out.extend(sub),
            other => out.push(other),
        }
        if out.len() >= WORK_LIMIT {
            return Err(
                ErrorSource::Runtime("flat_map result exceeds work limit".into()).with_span(span),
            );
        }
    }
    Ok(Value::List(out))
}

fn zip_with(
    engine: &mut Interpreter,
    args: &[Value],
    kwargs: &[(String, Value)],
    span: Span,
) -> Result<Value> {
    if !kwargs.is_empty() {
        return Err(
            ErrorSource::Argument("zip_with takes (list_a, list_b, fn)".into()).with_span(span),
        );
    }
    let [Value::List(a), Value::List(b), func] = args else {
        return Err(ErrorSource::Argument(
            "zip_with needs two lists and a two-argument function".into(),
        )
        .with_span(span));
    };
    if !is_callable(func) {
        return Err(
            ErrorSource::Type("zip_with third argument must be a function".into()).with_span(span),
        );
    }
    let mut out = Vec::with_capacity(a.len().min(b.len()));
    for (x, y) in a.iter().zip(b.iter()) {
        out.push(grid::call(engine, func, &[x.clone(), y.clone()], span)?);
    }
    Ok(Value::List(out))
}

fn any_fn(
    engine: &mut Interpreter,
    args: &[Value],
    kwargs: &[(String, Value)],
    span: Span,
) -> Result<Value> {
    if !kwargs.is_empty() {
        return Err(ErrorSource::Argument("any takes (list, fn)".into()).with_span(span));
    }
    let [Value::List(items), func] = args else {
        return Err(
            ErrorSource::Argument("any needs a list and a predicate".into()).with_span(span),
        );
    };
    if !is_callable(func) {
        return Err(
            ErrorSource::Type("any second argument must be a function".into()).with_span(span),
        );
    }
    for item in items {
        if grid::call(engine, func, std::slice::from_ref(item), span)?.is_truthy() {
            return Ok(Value::Boolean(true));
        }
    }
    Ok(Value::Boolean(false))
}

fn all_fn(
    engine: &mut Interpreter,
    args: &[Value],
    kwargs: &[(String, Value)],
    span: Span,
) -> Result<Value> {
    if !kwargs.is_empty() {
        return Err(ErrorSource::Argument("all takes (list, fn)".into()).with_span(span));
    }
    let [Value::List(items), func] = args else {
        return Err(
            ErrorSource::Argument("all needs a list and a predicate".into()).with_span(span),
        );
    };
    if !is_callable(func) {
        return Err(
            ErrorSource::Type("all second argument must be a function".into()).with_span(span),
        );
    }
    for item in items {
        if !grid::call(engine, func, std::slice::from_ref(item), span)?.is_truthy() {
            return Ok(Value::Boolean(false));
        }
    }
    Ok(Value::Boolean(true))
}

fn sort_by(
    engine: &mut Interpreter,
    args: &[Value],
    kwargs: &[(String, Value)],
    span: Span,
) -> Result<Value> {
    let descending = match kwargs {
        [] => false,
        [(k, Value::Boolean(b))] if k == "descending" => *b,
        _ => {
            return Err(
                ErrorSource::Argument("sort_by only accepts descending=bool".into())
                    .with_span(span),
            )
        }
    };
    let [Value::List(items), func] = args else {
        return Err(
            ErrorSource::Argument("sort_by needs a list and a key function".into()).with_span(span),
        );
    };
    if !is_callable(func) {
        return Err(
            ErrorSource::Type("sort_by second argument must be a function".into()).with_span(span),
        );
    }
    let mut keyed = Vec::with_capacity(items.len());
    for item in items {
        let key = grid::call(engine, func, std::slice::from_ref(item), span)?;
        keyed.push((key, item.clone()));
    }
    for i in 1..keyed.len() {
        compare_values(&keyed[0].0, &keyed[i].0, span)?;
    }
    keyed.sort_by(|(a, _), (b, _)| {
        let ord = compare_values(a, b, span).unwrap_or(Ordering::Equal);
        if descending {
            ord.reverse()
        } else {
            ord
        }
    });
    Ok(Value::List(keyed.into_iter().map(|(_, v)| v).collect()))
}

fn compare_values(a: &Value, b: &Value, span: Span) -> Result<Ordering> {
    match (a, b) {
        (Value::Number(x), Value::Number(y)) => x.partial_cmp(y).ok_or_else(|| {
            ErrorSource::Argument("Cannot compare NaN values".into()).with_span(span)
        }),
        (Value::String(x), Value::String(y)) => Ok(x.cmp(y)),
        (Value::Pitch(x), Value::Pitch(y)) => Ok(x.sounding_cents().cmp(&y.sounding_cents())),
        (Value::PitchClass(x), Value::PitchClass(y)) => Ok(x.0.cmp(&y.0)),
        (Value::Duration(x), Value::Duration(y)) => Ok(x.fraction.cmp(&y.fraction)),
        (Value::Boolean(x), Value::Boolean(y)) => Ok(x.cmp(y)),
        _ => Err(ErrorSource::Type(format!(
            "Cannot compare {} and {} for sorting",
            a.type_name(),
            b.type_name()
        ))
        .with_span(span)),
    }
}

enum FuncBuiltin {
    Reverse,
    Rotate,
    Slice,
    Flatten,
    Interleave,
    Partition,
    Zip,
    Unique,
    Sort,
    Permute,
    Permutations,
    Combinations,
    Repeat,
    Take,
    Drop,
    Enumerate,
    Abs,
    Min,
    Max,
    Clamp,
    Floor,
    Ceil,
    Round,
    Sin,
    Cos,
    Tan,
    Sqrt,
    Pow,
    Log,
    Exp,
    ModWrap,
    Split,
    Join,
    Contains,
    Replace,
    ToString,
    Uppercase,
    Lowercase,
}

impl BuiltinFunction for FuncBuiltin {
    fn name(&self) -> &'static str {
        match self {
            Self::Reverse => "reverse",
            Self::Rotate => "rotate",
            Self::Slice => "slice",
            Self::Flatten => "flatten",
            Self::Interleave => "interleave",
            Self::Partition => "partition",
            Self::Zip => "zip",
            Self::Unique => "unique",
            Self::Sort => "sort",
            Self::Permute => "permute",
            Self::Permutations => "permutations",
            Self::Combinations => "combinations",
            Self::Repeat => "repeat",
            Self::Take => "take",
            Self::Drop => "drop",
            Self::Enumerate => "enumerate",
            Self::Abs => "abs",
            Self::Min => "min",
            Self::Max => "max",
            Self::Clamp => "clamp",
            Self::Floor => "floor",
            Self::Ceil => "ceil",
            Self::Round => "round",
            Self::Sin => "sin",
            Self::Cos => "cos",
            Self::Tan => "tan",
            Self::Sqrt => "sqrt",
            Self::Pow => "pow",
            Self::Log => "log",
            Self::Exp => "exp",
            Self::ModWrap => "mod_wrap",
            Self::Split => "split",
            Self::Join => "join",
            Self::Contains => "contains",
            Self::Replace => "replace",
            Self::ToString => "to_string",
            Self::Uppercase => "uppercase",
            Self::Lowercase => "lowercase",
        }
    }

    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        let invalid = |msg: &str| ErrorSource::Argument(msg.into()).with_span(*span);
        match (self, args, kwargs) {
            (Self::Reverse, [Value::List(items)], []) => {
                let mut out = items.clone();
                out.reverse();
                Ok(Value::List(out))
            }
            (Self::Reverse, [Value::String(text)], []) => {
                Ok(Value::String(text.chars().rev().collect()))
            }
            (Self::Rotate, [Value::List(items), Value::Number(steps)], []) => {
                let steps = integer(*steps, "Rotation steps", *span)?;
                if items.is_empty() {
                    return Ok(Value::List(Vec::new()));
                }
                let n = items.len() as i64;
                let k = ((i64::from(steps) % n) + n) % n;
                let mut out = items.clone();
                out.rotate_left(k as usize);
                recalculate_phrase_offsets_if_events(&mut out, *span)?;
                Ok(Value::List(out))
            }
            (Self::Slice, [Value::List(items), Value::Number(s), Value::Number(e)], []) => {
                let (start, end) = resolve_slice(items.len(), *s, *e, *span)?;
                Ok(Value::List(items[start..end].to_vec()))
            }
            (Self::Slice, [Value::String(text), Value::Number(s), Value::Number(e)], []) => {
                let chars: Vec<char> = text.chars().collect();
                let (start, end) = resolve_slice(chars.len(), *s, *e, *span)?;
                Ok(Value::String(chars[start..end].iter().collect()))
            }
            (Self::Flatten, [Value::List(items)], kwargs) => {
                let depth = match kwargs {
                    [] => 1,
                    [(k, Value::Number(d))] if k == "depth" => {
                        let d = integer(*d, "Flatten depth", *span)?;
                        if d < 0 {
                            usize::MAX
                        } else {
                            d as usize
                        }
                    }
                    _ => return Err(invalid("flatten accepts optional depth=integer")),
                };
                let mut out = Vec::new();
                flatten_into(items, depth, &mut out, *span)?;
                Ok(Value::List(out))
            }
            (Self::Flatten, [Value::List(items), Value::Number(d)], []) => {
                let d = integer(*d, "Flatten depth", *span)?;
                let depth = if d < 0 { usize::MAX } else { d as usize };
                let mut out = Vec::new();
                flatten_into(items, depth, &mut out, *span)?;
                Ok(Value::List(out))
            }
            (Self::Interleave, [Value::List(lists)], []) => {
                let mut slices = Vec::with_capacity(lists.len());
                for item in lists {
                    let Value::List(inner) = item else {
                        return Err(invalid("interleave expects a list of lists"));
                    };
                    slices.push(inner.as_slice());
                }
                let max_len = slices.iter().map(|s| s.len()).max().unwrap_or(0);
                let mut out = Vec::new();
                for i in 0..max_len {
                    for s in &slices {
                        if let Some(val) = s.get(i) {
                            out.push(val.clone());
                            if out.len() >= WORK_LIMIT {
                                return Err(invalid("interleave exceeds work limit"));
                            }
                        }
                    }
                }
                Ok(Value::List(out))
            }
            (Self::Partition, [Value::List(items), Value::Number(size)], []) => {
                let size = integer(*size, "Partition size", *span)?;
                if size <= 0 {
                    return Err(invalid("Partition size must be positive"));
                }
                Ok(Value::List(
                    items
                        .chunks(size as usize)
                        .map(|chunk| Value::List(chunk.to_vec()))
                        .collect(),
                ))
            }
            (Self::Partition, [Value::List(items), Value::List(sizes)], []) => {
                if sizes.is_empty() {
                    return Err(invalid("Partition sizes list cannot be empty"));
                }
                let mut parsed_sizes = Vec::with_capacity(sizes.len());
                for s in sizes {
                    let Value::Number(n) = s else {
                        return Err(invalid("Partition sizes must be positive integers"));
                    };
                    let n = integer(*n, "Partition size", *span)?;
                    if n <= 0 {
                        return Err(invalid("Partition sizes must be positive integers"));
                    }
                    parsed_sizes.push(n as usize);
                }
                let mut out = Vec::new();
                let mut idx = 0;
                let mut size_idx = 0;
                while idx < items.len() {
                    let chunk_size = parsed_sizes[size_idx % parsed_sizes.len()];
                    let end = (idx + chunk_size).min(items.len());
                    out.push(Value::List(items[idx..end].to_vec()));
                    idx = end;
                    size_idx += 1;
                }
                Ok(Value::List(out))
            }
            (Self::Zip, [Value::List(a), Value::List(b)], []) => Ok(Value::List(
                a.iter()
                    .zip(b.iter())
                    .map(|(x, y)| Value::List(vec![x.clone(), y.clone()]))
                    .collect(),
            )),
            (Self::Unique, [Value::List(items)], []) => {
                let mut out = Vec::with_capacity(items.len());
                for item in items {
                    if !out.contains(item) {
                        out.push(item.clone());
                    }
                }
                Ok(Value::List(out))
            }
            (Self::Sort, [Value::List(items)], kwargs) => {
                let descending = match kwargs {
                    [] => false,
                    [(k, Value::Boolean(b))] if k == "descending" => *b,
                    _ => return Err(invalid("sort only accepts descending=bool")),
                };
                for i in 1..items.len() {
                    compare_values(&items[0], &items[i], *span)?;
                }
                let mut out = items.clone();
                out.sort_by(|a, b| {
                    let ord = compare_values(a, b, *span).unwrap_or(Ordering::Equal);
                    if descending {
                        ord.reverse()
                    } else {
                        ord
                    }
                });
                Ok(Value::List(out))
            }
            (Self::Permute, [Value::List(items), Value::Number(seed)], []) => {
                let mut state = seed_state(*seed, *span)?;
                let mut out = items.clone();
                for i in (1..out.len()).rev() {
                    let j = super::sample_below(&mut state, (i + 1) as u64) as usize;
                    out.swap(i, j);
                }
                Ok(Value::List(out))
            }
            (Self::Permutations, [Value::List(items)], []) => {
                if items.len() > 7 {
                    return Err(invalid(
                        "permutations supports at most 7 elements (5040 permutations)",
                    ));
                }
                // Each permutation costs exactly one clone of the input list, plus the outer list once.
                let count = (1..=items.len()).product();
                if args[0].clone_work().saturating_mul(count) >= WORK_LIMIT {
                    return Err(
                        ErrorSource::Runtime("Evaluation exceeded its work limit".into())
                            .with_span(*span),
                    );
                }
                let mut current = items.clone();
                let mut out = Vec::with_capacity(count);
                heap_permutations(current.len(), &mut current, &mut out);
                Ok(Value::List(out))
            }
            (Self::Combinations, [Value::List(items), Value::Number(k)], []) => {
                let k = integer(*k, "Combination size", *span)?;
                if k < 0 || (k as usize) > items.len() {
                    return Err(invalid(
                        "Combination size k must be between 0 and length(list)",
                    ));
                }
                let mut out = Vec::new();
                let mut curr = Vec::new();
                generate_combinations(items, 0, k as usize, &mut curr, &mut out, *span)?;
                Ok(Value::List(out.into_iter().map(Value::List).collect()))
            }
            (Self::Repeat, [value, Value::Number(count)], []) => {
                let count = integer(*count, "Repeat count", *span)?;
                if count < 0 || count as usize > WORK_LIMIT / 4 {
                    return Err(invalid("Repeat count out of range"));
                }
                Ok(Value::List(vec![value.clone(); count as usize]))
            }
            (Self::Take, [Value::List(items), Value::Number(count)], []) => {
                let count = integer(*count, "Count", *span)?;
                if count < 0 {
                    return Err(invalid("take count must be non-negative"));
                }
                Ok(Value::List(
                    items.iter().take(count as usize).cloned().collect(),
                ))
            }
            (Self::Drop, [Value::List(items), Value::Number(count)], []) => {
                let count = integer(*count, "Count", *span)?;
                if count < 0 {
                    return Err(invalid("drop count must be non-negative"));
                }
                Ok(Value::List(
                    items.iter().skip(count as usize).cloned().collect(),
                ))
            }
            (Self::Enumerate, [Value::List(items)], []) => Ok(Value::List(
                items
                    .iter()
                    .enumerate()
                    .map(|(i, item)| Value::List(vec![Value::Number(i as f64), item.clone()]))
                    .collect(),
            )),
            // Math
            (Self::Abs, [Value::Number(x)], []) => Ok(Value::Number(x.abs())),
            (Self::Min, [Value::List(items)], []) if !items.is_empty() => {
                extreme_of(items, true, *span)
            }
            (Self::Min, args, []) if args.len() >= 2 => extreme_of(args, true, *span),
            (Self::Max, [Value::List(items)], []) if !items.is_empty() => {
                extreme_of(items, false, *span)
            }
            (Self::Max, args, []) if args.len() >= 2 => extreme_of(args, false, *span),
            (Self::Clamp, [Value::Number(x), Value::Number(lo), Value::Number(hi)], []) => {
                if lo > hi {
                    return Err(invalid("clamp low must be <= high"));
                }
                Ok(Value::Number(x.clamp(*lo, *hi)))
            }
            (Self::Floor, [Value::Number(x)], []) => Ok(Value::Number(x.floor())),
            (Self::Ceil, [Value::Number(x)], []) => Ok(Value::Number(x.ceil())),
            (Self::Round, [Value::Number(x)], []) => Ok(Value::Number(x.round())),
            (Self::Sin, [Value::Number(x)], []) => Ok(Value::Number(x.sin())),
            (Self::Cos, [Value::Number(x)], []) => Ok(Value::Number(x.cos())),
            (Self::Tan, [Value::Number(x)], []) => Ok(Value::Number(x.tan())),
            (Self::Sqrt, [Value::Number(x)], []) => {
                if *x < 0.0 {
                    return Err(invalid("sqrt needs a non-negative number"));
                }
                Ok(Value::Number(x.sqrt()))
            }
            (Self::Pow, [Value::Number(base), Value::Number(exp)], []) => {
                let res = base.powf(*exp);
                if !res.is_finite() {
                    return Err(invalid("pow produced a non-finite result"));
                }
                Ok(Value::Number(res))
            }
            (Self::Log, [Value::Number(x)], []) => {
                if *x <= 0.0 {
                    return Err(invalid("log needs a positive number"));
                }
                Ok(Value::Number(x.ln()))
            }
            (Self::Log, [Value::Number(x), Value::Number(base)], []) => {
                if *x <= 0.0 || *base <= 0.0 || (*base - 1.0).abs() < f64::EPSILON {
                    return Err(invalid("log needs positive x and base != 1"));
                }
                Ok(Value::Number(x.log(*base)))
            }
            (Self::Log, [Value::Number(x)], [(k, Value::Number(base))]) if k == "base" => {
                if *x <= 0.0 || *base <= 0.0 || (*base - 1.0).abs() < f64::EPSILON {
                    return Err(invalid("log needs positive x and base != 1"));
                }
                Ok(Value::Number(x.log(*base)))
            }
            (Self::Exp, [Value::Number(x)], []) => {
                let res = x.exp();
                if !res.is_finite() {
                    return Err(invalid("exp overflowed"));
                }
                Ok(Value::Number(res))
            }
            (Self::ModWrap, [Value::Number(x), Value::Number(m)], []) => {
                if *m <= 0.0 || !m.is_finite() || !x.is_finite() {
                    return Err(invalid(
                        "mod_wrap needs a finite number and positive modulus",
                    ));
                }
                Ok(Value::Number(x.rem_euclid(*m)))
            }
            // Strings
            (Self::Split, [Value::String(text), Value::String(sep)], []) => Ok(Value::List(
                text.split(sep.as_str())
                    .map(|part| Value::String(part.to_string()))
                    .collect(),
            )),
            (Self::Join, [Value::List(items)], []) => {
                let sep = "";
                Ok(Value::String(join_values(items, sep)))
            }
            (Self::Join, [Value::List(items), Value::String(sep)], []) => {
                Ok(Value::String(join_values(items, sep)))
            }
            (Self::Join, [Value::List(items)], [(k, Value::String(sep))]) if k == "separator" => {
                Ok(Value::String(join_values(items, sep)))
            }
            (Self::Contains, [Value::List(items), item], []) => {
                Ok(Value::Boolean(items.contains(item)))
            }
            (Self::Contains, [Value::Set(items), item], []) => {
                Ok(Value::Boolean(items.contains(item)))
            }
            (Self::Contains, [Value::PitchClassSet(pcs), item], []) => {
                let found = match item {
                    Value::PitchClass(pc) => pcs.classes.contains(pc),
                    Value::Number(n) if n.fract() == 0.0 && (0.0..=11.0).contains(n) => pcs
                        .classes
                        .contains(&crate::core::PitchClass::new(*n as u8)),
                    _ => false,
                };
                Ok(Value::Boolean(found))
            }
            (Self::Contains, [Value::String(hay), Value::String(needle)], []) => {
                Ok(Value::Boolean(hay.contains(needle.as_str())))
            }
            (Self::Replace, [Value::String(text), Value::String(from), Value::String(to)], []) => {
                Ok(Value::String(text.replace(from.as_str(), to.as_str())))
            }
            (Self::ToString, [value], []) => Ok(Value::String(match value {
                Value::String(s) => s.clone(),
                other => format!("{other}"),
            })),
            (Self::Uppercase, [Value::String(text)], []) => Ok(Value::String(text.to_uppercase())),
            (Self::Lowercase, [Value::String(text)], []) => Ok(Value::String(text.to_lowercase())),
            _ => Err(invalid("Invalid arguments for builtin function")),
        }
    }
}

fn resolve_slice(len: usize, start: f64, end: f64, span: Span) -> Result<(usize, usize)> {
    let len_i = len as i64;
    let s = integer(start, "Slice start", span)? as i64;
    let e = integer(end, "Slice end", span)? as i64;
    let rs = (if s < 0 { len_i + s } else { s }).clamp(0, len_i) as usize;
    let re = (if e < 0 { len_i + e } else { e }).clamp(0, len_i) as usize;
    if rs >= re {
        Ok((0, 0))
    } else {
        Ok((rs, re))
    }
}

fn flatten_into(items: &[Value], depth: usize, out: &mut Vec<Value>, span: Span) -> Result<()> {
    for item in items {
        if depth > 0 {
            if let Value::List(inner) = item {
                flatten_into(inner, depth - 1, out, span)?;
                continue;
            }
        }
        out.push(item.clone());
        if out.len() >= WORK_LIMIT {
            return Err(ErrorSource::Runtime("flatten exceeds work limit".into()).with_span(span));
        }
    }
    Ok(())
}

fn heap_permutations(k: usize, current: &mut [Value], out: &mut Vec<Value>) {
    if k <= 1 {
        out.push(Value::List(current.to_vec()));
        return;
    }
    heap_permutations(k - 1, current, out);
    for i in 0..(k - 1) {
        if (k & 1) == 0 {
            current.swap(i, k - 1);
        } else {
            current.swap(0, k - 1);
        }
        heap_permutations(k - 1, current, out);
    }
}

fn generate_combinations(
    items: &[Value],
    start: usize,
    k: usize,
    curr: &mut Vec<Value>,
    out: &mut Vec<Vec<Value>>,
    span: Span,
) -> Result<()> {
    if curr.len() == k {
        out.push(curr.clone());
        if out.len() > 4096 {
            return Err(ErrorSource::Argument(
                "combinations output exceeds 4096 combinations".into(),
            )
            .with_span(span));
        }
        return Ok(());
    }
    for i in start..items.len() {
        curr.push(items[i].clone());
        generate_combinations(items, i + 1, k, curr, out, span)?;
        curr.pop();
    }
    Ok(())
}

fn extreme_of(items: &[Value], is_min: bool, span: Span) -> Result<Value> {
    let mut best = &items[0];
    for item in &items[1..] {
        let ord = compare_values(item, best, span)?;
        if (is_min && ord == Ordering::Less) || (!is_min && ord == Ordering::Greater) {
            best = item;
        }
    }
    Ok(best.clone())
}

fn join_values(items: &[Value], sep: &str) -> String {
    let parts: Vec<String> = items
        .iter()
        .map(|v| match v {
            Value::String(s) => s.clone(),
            other => format!("{other}"),
        })
        .collect();
    parts.join(sep)
}

pub(super) fn recalculate_phrase_offsets_if_events(items: &mut [Value], span: Span) -> Result<()> {
    if !items.iter().all(|v| matches!(v, Value::MusicalEvent(_))) {
        return Ok(());
    }
    let mut offset = crate::common::fraction::Fraction::new(0, 1);
    for item in items {
        let Value::MusicalEvent(event) = item else {
            unreachable!();
        };
        event.offset = offset;
        offset = (offset + event.total_duration()).checked(span)?;
    }
    Ok(())
}
