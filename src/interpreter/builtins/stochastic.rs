use super::sequence::integer;
use super::study::playable_pitch;
use super::{next_unit_f64, seed_state, shuffle_word, BuiltinFunction, BuiltinRegistry};
use crate::core::traits::Transpose;
use crate::core::{Dynamic, Pitch};
use crate::errors::{AddSpan, ErrorSource, Result, Span};
use crate::interpreter::Value;
use std::f64::consts::PI;

pub(super) fn register(registry: &mut BuiltinRegistry) {
    use StochasticBuiltin::*;
    for (function, parameters, summary) in [
        (
            Gaussian,
            "count, mean=0, std_dev=1, seed=1",
            "Generate a reproducible list of normally distributed numbers (Box-Muller).",
        ),
        (
            Exponential,
            "count, lambda=1, seed=1",
            "Generate exponentially distributed numbers with rate lambda > 0.",
        ),
        (
            Poisson,
            "count, lambda, seed=1",
            "Generate Poisson-distributed integer event counts with mean lambda.",
        ),
        (
            Cauchy,
            "count, scale=1, seed=1",
            "Generate Cauchy-distributed values clamped to [-1000, 1000].",
        ),
        (
            BetaDist,
            "count, alpha, beta, seed=1",
            "Generate Beta(alpha, beta)-distributed values in [0, 1].",
        ),
        (
            MarkovLearn,
            "sequence, order=1",
            "Learn a Markov transition table from any sequence.",
        ),
        (
            MarkovGenerate,
            "sequence, length, seed=1, order=1",
            "Learn and sample a reproducible sequence from an input sequence via Markov chains.",
        ),
        (
            MarkovFromTransitions,
            "states, matrix, length, seed=1, start=0",
            "Generate a sequence from an explicit state list and transition weight matrix.",
        ),
        (
            Brownian,
            "length, step, seed=1, low=-1, high=1",
            "Generate a reflecting bounded 1D Brownian walk.",
        ),
        (
            BrownianBridge,
            "length, start, end, step, seed=1",
            "Generate a Brownian random walk pinned at start and end endpoints.",
        ),
        (
            CellularAutomaton,
            "rule, initial_row, generations",
            "Run a 1D Wolfram elementary cellular automaton (rule 0-255).",
        ),
        (
            GameOfLife,
            "grid, generations, history=false",
            "Simulate Conway's 2D Game of Life on a toroidal grid.",
        ),
        (
            GenSine,
            "count, cycles=1, phase=0, amplitude=1",
            "Sample a sine wave vector across count points.",
        ),
        (
            GenEnvelope,
            "breakpoints, count, curve=\"linear\"",
            "Sample a piecewise linear, cosine, or exponential breakpoint envelope.",
        ),
        (
            GenTendency,
            "count, low_curve, high_curve, seed=1",
            "Sample values inside a time-varying tendency mask between low_curve and high_curve.",
        ),
        (
            GenNoise,
            "count, kind=\"white\", seed=1",
            "Generate white, pink (1/f), or brown noise vectors normalized to [-1, 1].",
        ),
        (
            LogisticMap,
            "r, x0, count",
            "Iterate the chaotic logistic map x_{n+1} = r * x_n * (1 - x_n).",
        ),
        (
            Fibonacci,
            "count",
            "Generate the first count Fibonacci numbers.",
        ),
        (
            PrimeNumbers,
            "count",
            "Generate the first count prime numbers.",
        ),
        (
            VectorScale,
            "values, low, high",
            "Linearly rescale a numeric vector into [low, high].",
        ),
        (
            VectorSmooth,
            "values, window=3",
            "Smooth a numeric vector with a centered moving-average window.",
        ),
        (
            VectorInvert,
            "values",
            "Invert a numeric vector around its midpoint.",
        ),
        (
            VectorToPitch,
            "values, low, high, scale=[]",
            "Map a numeric vector onto pitches in [low, high], optionally snapping to scale.",
        ),
        (
            VectorToRhythm,
            "values, palette",
            "Map a numeric vector onto a palette of durations or rests.",
        ),
        (
            VectorToDynamic,
            "values, low=\"pp\", high=\"ff\"",
            "Map a numeric vector onto symbolic dynamic markings between low and high.",
        ),
    ] {
        registry.register(Box::new(function), parameters, summary);
    }
}

enum StochasticBuiltin {
    Gaussian,
    Exponential,
    Poisson,
    Cauchy,
    BetaDist,
    MarkovLearn,
    MarkovGenerate,
    MarkovFromTransitions,
    Brownian,
    BrownianBridge,
    CellularAutomaton,
    GameOfLife,
    GenSine,
    GenEnvelope,
    GenTendency,
    GenNoise,
    LogisticMap,
    Fibonacci,
    PrimeNumbers,
    VectorScale,
    VectorSmooth,
    VectorInvert,
    VectorToPitch,
    VectorToRhythm,
    VectorToDynamic,
}

impl BuiltinFunction for StochasticBuiltin {
    fn name(&self) -> &'static str {
        match self {
            Self::Gaussian => "gaussian",
            Self::Exponential => "exponential",
            Self::Poisson => "poisson",
            Self::Cauchy => "cauchy",
            Self::BetaDist => "beta_dist",
            Self::MarkovLearn => "markov_learn",
            Self::MarkovGenerate => "markov_generate",
            Self::MarkovFromTransitions => "markov_from_transitions",
            Self::Brownian => "brownian",
            Self::BrownianBridge => "brownian_bridge",
            Self::CellularAutomaton => "cellular_automaton",
            Self::GameOfLife => "game_of_life",
            Self::GenSine => "gen_sine",
            Self::GenEnvelope => "gen_envelope",
            Self::GenTendency => "gen_tendency",
            Self::GenNoise => "gen_noise",
            Self::LogisticMap => "logistic_map",
            Self::Fibonacci => "fibonacci",
            Self::PrimeNumbers => "prime_numbers",
            Self::VectorScale => "vector_scale",
            Self::VectorSmooth => "vector_smooth",
            Self::VectorInvert => "vector_invert",
            Self::VectorToPitch => "vector_to_pitch",
            Self::VectorToRhythm => "vector_to_rhythm",
            Self::VectorToDynamic => "vector_to_dynamic",
        }
    }

    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        let invalid = |msg: &str| ErrorSource::Argument(msg.into()).with_span(*span);
        match self {
            Self::Gaussian => gaussian(args, kwargs, *span),
            Self::Exponential => exponential(args, kwargs, *span),
            Self::Poisson => poisson(args, kwargs, *span),
            Self::Cauchy => cauchy(args, kwargs, *span),
            Self::BetaDist => beta_dist(args, kwargs, *span),
            Self::MarkovLearn => markov_learn(args, kwargs, *span),
            Self::MarkovGenerate => markov_generate(args, kwargs, *span),
            Self::MarkovFromTransitions => markov_from_transitions(args, kwargs, *span),
            Self::Brownian => brownian(args, kwargs, *span),
            Self::BrownianBridge => brownian_bridge(args, kwargs, *span),
            Self::CellularAutomaton => cellular_automaton(args, kwargs, *span),
            Self::GameOfLife => game_of_life(args, kwargs, *span),
            Self::GenSine => gen_sine(args, kwargs, *span),
            Self::GenEnvelope => gen_envelope(args, kwargs, *span),
            Self::GenTendency => gen_tendency(args, kwargs, *span),
            Self::GenNoise => gen_noise(args, kwargs, *span),
            Self::LogisticMap => logistic_map(args, kwargs, *span),
            Self::Fibonacci => fibonacci(args, kwargs, *span),
            Self::PrimeNumbers => prime_numbers(args, kwargs, *span),
            Self::VectorScale => vector_scale(args, kwargs, *span),
            Self::VectorSmooth => vector_smooth(args, kwargs, *span),
            Self::VectorInvert => vector_invert(args, kwargs, *span),
            Self::VectorToPitch => vector_to_pitch(args, kwargs, *span),
            Self::VectorToRhythm => vector_to_rhythm(args, kwargs, *span),
            Self::VectorToDynamic => vector_to_dynamic(args, kwargs, *span),
        }
        .map_err(|e| {
            if matches!(e.source, ErrorSource::Argument(_)) {
                e
            } else {
                invalid(&e.source.to_string())
            }
        })
    }
}

fn check_count(n: f64, max: i32, label: &str, span: Span) -> Result<usize> {
    let count = integer(n, label, span)?;
    if !(0..=max).contains(&count) {
        return Err(
            ErrorSource::Argument(format!("{label} must be between 0 and {max}")).with_span(span),
        );
    }
    Ok(count as usize)
}

fn next_normal(state: &mut u64) -> f64 {
    let u1 = next_unit_f64(state).max(1e-12);
    let u2 = next_unit_f64(state);
    (-2.0 * u1.ln()).sqrt() * (2.0 * PI * u2).cos()
}

fn gaussian(args: &[Value], kwargs: &[(String, Value)], span: Span) -> Result<Value> {
    let invalid = |msg: &str| ErrorSource::Argument(msg.into()).with_span(span);
    let (count, mut mean, mut std_dev, mut seed) = match args {
        [Value::Number(c)] => (*c, 0.0, 1.0, 1.0),
        [Value::Number(c), Value::Number(m), Value::Number(sd), Value::Number(s)] => {
            (*c, *m, *sd, *s)
        }
        _ => return Err(invalid("Use gaussian(count, mean=0, std_dev=1, seed=1)")),
    };
    for (k, v) in kwargs {
        match (k.as_str(), v) {
            ("mean", Value::Number(x)) => mean = *x,
            ("std_dev", Value::Number(x)) => std_dev = *x,
            ("seed", Value::Number(x)) => seed = *x,
            _ => return Err(invalid("gaussian accepts mean, std_dev, seed")),
        }
    }
    if !mean.is_finite() || !std_dev.is_finite() || std_dev < 0.0 {
        return Err(invalid(
            "gaussian needs finite mean and non-negative std_dev",
        ));
    }
    let count = check_count(count, 4096, "Count", span)?;
    let mut state = seed_state(seed, span)?;
    Ok(Value::List(
        (0..count)
            .map(|_| Value::Number(mean + std_dev * next_normal(&mut state)))
            .collect(),
    ))
}

fn exponential(args: &[Value], kwargs: &[(String, Value)], span: Span) -> Result<Value> {
    let invalid = |msg: &str| ErrorSource::Argument(msg.into()).with_span(span);
    let (count, mut lambda, mut seed) = match args {
        [Value::Number(c)] => (*c, 1.0, 1.0),
        [Value::Number(c), Value::Number(l), Value::Number(s)] => (*c, *l, *s),
        _ => return Err(invalid("Use exponential(count, lambda=1, seed=1)")),
    };
    for (k, v) in kwargs {
        match (k.as_str(), v) {
            ("lambda", Value::Number(x)) => lambda = *x,
            ("seed", Value::Number(x)) => seed = *x,
            _ => return Err(invalid("exponential accepts lambda, seed")),
        }
    }
    if !lambda.is_finite() || lambda <= 0.0 {
        return Err(invalid("exponential lambda must be positive"));
    }
    let count = check_count(count, 4096, "Count", span)?;
    let mut state = seed_state(seed, span)?;
    Ok(Value::List(
        (0..count)
            .map(|_| {
                let u = next_unit_f64(&mut state).max(1e-12);
                Value::Number(-u.ln() / lambda)
            })
            .collect(),
    ))
}

fn poisson(args: &[Value], kwargs: &[(String, Value)], span: Span) -> Result<Value> {
    let invalid = |msg: &str| ErrorSource::Argument(msg.into()).with_span(span);
    let (count, lambda, mut seed) = match args {
        [Value::Number(c), Value::Number(l)] => (*c, *l, 1.0),
        [Value::Number(c), Value::Number(l), Value::Number(s)] => (*c, *l, *s),
        _ => return Err(invalid("Use poisson(count, lambda, seed=1)")),
    };
    for (k, v) in kwargs {
        match (k.as_str(), v) {
            ("seed", Value::Number(x)) => seed = *x,
            _ => return Err(invalid("poisson accepts seed=int")),
        }
    }
    if !lambda.is_finite() || !(0.0..=500.0).contains(&lambda) {
        return Err(invalid("poisson lambda must be between 0 and 500"));
    }
    let count = check_count(count, 4096, "Count", span)?;
    let mut state = seed_state(seed, span)?;
    let mut out = Vec::with_capacity(count);
    for _ in 0..count {
        if lambda < 30.0 {
            let l = (-lambda).exp();
            let mut k = 0u32;
            let mut p = 1.0;
            loop {
                k += 1;
                p *= next_unit_f64(&mut state);
                if p <= l {
                    break;
                }
            }
            out.push(Value::Number(f64::from(k - 1)));
        } else {
            // Normal approximation for larger lambda
            let val = (lambda + lambda.sqrt() * next_normal(&mut state))
                .round()
                .max(0.0);
            out.push(Value::Number(val));
        }
    }
    Ok(Value::List(out))
}

fn cauchy(args: &[Value], kwargs: &[(String, Value)], span: Span) -> Result<Value> {
    let invalid = |msg: &str| ErrorSource::Argument(msg.into()).with_span(span);
    let (count, mut scale, mut seed) = match args {
        [Value::Number(c)] => (*c, 1.0, 1.0),
        [Value::Number(c), Value::Number(sc), Value::Number(s)] => (*c, *sc, *s),
        _ => return Err(invalid("Use cauchy(count, scale=1, seed=1)")),
    };
    for (k, v) in kwargs {
        match (k.as_str(), v) {
            ("scale", Value::Number(x)) => scale = *x,
            ("seed", Value::Number(x)) => seed = *x,
            _ => return Err(invalid("cauchy accepts scale, seed")),
        }
    }
    if !scale.is_finite() || scale <= 0.0 {
        return Err(invalid("cauchy scale must be positive"));
    }
    let count = check_count(count, 4096, "Count", span)?;
    let mut state = seed_state(seed, span)?;
    Ok(Value::List(
        (0..count)
            .map(|_| {
                let u = next_unit_f64(&mut state).clamp(1e-6, 1.0 - 1e-6);
                let val = (scale * (PI * (u - 0.5)).tan()).clamp(-1000.0, 1000.0);
                Value::Number(val)
            })
            .collect(),
    ))
}

fn sample_gamma(shape: f64, state: &mut u64) -> f64 {
    if shape < 1.0 {
        let u = next_unit_f64(state).max(1e-12);
        return sample_gamma(shape + 1.0, state) * u.powf(1.0 / shape);
    }
    let d = shape - 1.0 / 3.0;
    let c = 1.0 / (9.0 * d).sqrt();
    loop {
        let x = next_normal(state);
        let v = 1.0 + c * x;
        if v <= 0.0 {
            continue;
        }
        let v3 = v * v * v;
        let u = next_unit_f64(state).max(1e-12);
        if u < 1.0 - 0.0331 * x * x * x * x {
            return d * v3;
        }
        if u.ln() < 0.5 * x * x + d * (1.0 - v3 + v3.ln()) {
            return d * v3;
        }
    }
}

fn beta_dist(args: &[Value], kwargs: &[(String, Value)], span: Span) -> Result<Value> {
    let invalid = |msg: &str| ErrorSource::Argument(msg.into()).with_span(span);
    let (count, alpha, beta, mut seed) = match args {
        [Value::Number(c), Value::Number(a), Value::Number(b)] => (*c, *a, *b, 1.0),
        [Value::Number(c), Value::Number(a), Value::Number(b), Value::Number(s)] => {
            (*c, *a, *b, *s)
        }
        _ => return Err(invalid("Use beta_dist(count, alpha, beta, seed=1)")),
    };
    for (k, v) in kwargs {
        match (k.as_str(), v) {
            ("seed", Value::Number(x)) => seed = *x,
            _ => return Err(invalid("beta_dist accepts seed=int")),
        }
    }
    if !alpha.is_finite() || !beta.is_finite() || alpha <= 0.0 || beta <= 0.0 {
        return Err(invalid("beta_dist alpha and beta must be positive"));
    }
    let count = check_count(count, 4096, "Count", span)?;
    let mut state = seed_state(seed, span)?;
    Ok(Value::List(
        (0..count)
            .map(|_| {
                let x = sample_gamma(alpha, &mut state);
                let y = sample_gamma(beta, &mut state);
                Value::Number(if x + y == 0.0 { 0.5 } else { x / (x + y) })
            })
            .collect(),
    ))
}

type MarkovTable = Vec<(Vec<Value>, Vec<(Value, usize)>)>;

fn build_markov_table(seq: &[Value], order: usize) -> MarkovTable {
    let mut table: MarkovTable = Vec::new();
    if seq.len() <= order {
        return table;
    }
    for i in 0..(seq.len() - order) {
        let key = seq[i..i + order].to_vec();
        let next = seq[i + order].clone();
        if let Some((_, transitions)) = table.iter_mut().find(|(k, _)| *k == key) {
            if let Some((_, count)) = transitions.iter_mut().find(|(v, _)| *v == next) {
                *count += 1;
            } else {
                transitions.push((next, 1));
            }
        } else {
            table.push((key, vec![(next, 1)]));
        }
    }
    table
}

fn markov_learn(args: &[Value], kwargs: &[(String, Value)], span: Span) -> Result<Value> {
    let invalid = |msg: &str| ErrorSource::Argument(msg.into()).with_span(span);
    let [Value::List(seq)] = args else {
        return Err(invalid("Use markov_learn(sequence, order=1)"));
    };
    let order = match kwargs {
        [] => 1usize,
        [(k, Value::Number(o))] if k == "order" => {
            let o = integer(*o, "Markov order", span)?;
            if !(1..=4).contains(&o) {
                return Err(invalid("Markov order must be between 1 and 4"));
            }
            o as usize
        }
        _ => return Err(invalid("markov_learn accepts order=1..4")),
    };
    let table = build_markov_table(seq, order);
    Ok(Value::List(
        table
            .into_iter()
            .map(|(state, counts)| {
                let total: usize = counts.iter().map(|(_, c)| *c).sum();
                let probs = counts
                    .into_iter()
                    .map(|(val, c)| Value::List(vec![val, Value::Number(c as f64 / total as f64)]))
                    .collect();
                Value::List(vec![Value::List(state), Value::List(probs)])
            })
            .collect(),
    ))
}

fn markov_generate(args: &[Value], kwargs: &[(String, Value)], span: Span) -> Result<Value> {
    let invalid = |msg: &str| ErrorSource::Argument(msg.into()).with_span(span);
    let (seq, length, mut seed) = match args {
        [Value::List(seq), Value::Number(len)] => (seq.as_slice(), *len, 1.0),
        [Value::List(seq), Value::Number(len), Value::Number(s)] => (seq.as_slice(), *len, *s),
        _ => {
            return Err(invalid(
                "Use markov_generate(sequence, length, seed=1, order=1)",
            ))
        }
    };
    let mut order = 1usize;
    for (k, v) in kwargs {
        match (k.as_str(), v) {
            ("seed", Value::Number(x)) => seed = *x,
            ("order", Value::Number(o)) => {
                let o = integer(*o, "Markov order", span)?;
                if !(1..=4).contains(&o) {
                    return Err(invalid("Markov order must be between 1 and 4"));
                }
                order = o as usize;
            }
            _ => return Err(invalid("markov_generate accepts seed=int and order=1..4")),
        }
    }
    let length = check_count(length, 4096, "Length", span)?;
    if seq.len() <= order {
        return Err(invalid("Input sequence must be longer than Markov order"));
    }
    if length == 0 {
        return Ok(Value::List(Vec::new()));
    }
    let table = build_markov_table(seq, order);
    let mut state = seed_state(seed, span)?;
    let start_idx = (shuffle_word(&mut state) as usize) % (seq.len() - order);
    let mut out: Vec<Value> = seq[start_idx..start_idx + order].to_vec();
    out.truncate(length);

    while out.len() < length {
        let key = &out[out.len() - order..];
        let next = if let Some((_, counts)) = table.iter().find(|(k, _)| k.as_slice() == key) {
            let total: usize = counts.iter().map(|(_, c)| *c).sum();
            let pick = (shuffle_word(&mut state) as usize) % total;
            let mut acc = 0;
            let mut chosen = counts[0].0.clone();
            for (val, c) in counts {
                acc += *c;
                if pick < acc {
                    chosen = val.clone();
                    break;
                }
            }
            chosen
        } else {
            // Restart from a random valid seed window on dead-end
            let fallback = (shuffle_word(&mut state) as usize) % seq.len();
            seq[fallback].clone()
        };
        out.push(next);
    }
    Ok(Value::List(out))
}

fn markov_from_transitions(
    args: &[Value],
    kwargs: &[(String, Value)],
    span: Span,
) -> Result<Value> {
    let invalid = |msg: &str| ErrorSource::Argument(msg.into()).with_span(span);
    let (states, matrix, length, mut seed) = match args {
        [Value::List(st), Value::List(mat), Value::Number(len)] => {
            (st.as_slice(), mat.as_slice(), *len, 1.0)
        }
        [Value::List(st), Value::List(mat), Value::Number(len), Value::Number(s)] => {
            (st.as_slice(), mat.as_slice(), *len, *s)
        }
        _ => {
            return Err(invalid(
                "Use markov_from_transitions(states, matrix, length, seed=1, start=0)",
            ))
        }
    };
    let mut start = 0usize;
    for (k, v) in kwargs {
        match (k.as_str(), v) {
            ("seed", Value::Number(x)) => seed = *x,
            ("start", Value::Number(x)) => {
                let s = integer(*x, "Start index", span)?;
                if s < 0 || (s as usize) >= states.len() {
                    return Err(invalid("start index is out of bounds"));
                }
                start = s as usize;
            }
            _ => {
                return Err(invalid(
                    "markov_from_transitions accepts seed=int, start=index",
                ))
            }
        }
    }
    let length = check_count(length, 4096, "Length", span)?;
    if states.is_empty() || matrix.len() != states.len() {
        return Err(invalid("Transition matrix must have one row per state"));
    }
    let mut rows = Vec::with_capacity(matrix.len());
    for row_val in matrix {
        let Value::List(row) = row_val else {
            return Err(invalid(
                "Each transition matrix row must be a list of weights",
            ));
        };
        if row.len() != states.len() {
            return Err(invalid(
                "Each transition matrix row must match length of states",
            ));
        }
        let mut weights = Vec::with_capacity(row.len());
        let mut sum = 0.0;
        for w in row {
            let Value::Number(x) = w else {
                return Err(invalid("Transition weights must be non-negative numbers"));
            };
            if !x.is_finite() || *x < 0.0 {
                return Err(invalid("Transition weights must be non-negative numbers"));
            }
            sum += *x;
            weights.push(*x);
        }
        if sum <= 0.0 {
            return Err(invalid(
                "Each row in transition matrix must have positive total weight",
            ));
        }
        rows.push((weights, sum));
    }

    let mut rng = seed_state(seed, span)?;
    let mut out = Vec::with_capacity(length);
    let mut current = start;
    for _ in 0..length {
        out.push(states[current].clone());
        let (weights, total) = &rows[current];
        let target = next_unit_f64(&mut rng) * total;
        let mut acc = 0.0;
        let mut next_idx = weights.len() - 1;
        for (i, w) in weights.iter().enumerate() {
            acc += *w;
            if target <= acc {
                next_idx = i;
                break;
            }
        }
        current = next_idx;
    }
    Ok(Value::List(out))
}

fn brownian(args: &[Value], kwargs: &[(String, Value)], span: Span) -> Result<Value> {
    let invalid = |msg: &str| ErrorSource::Argument(msg.into()).with_span(span);
    let (length, step, mut seed) = match args {
        [Value::Number(l), Value::Number(st)] => (*l, *st, 1.0),
        [Value::Number(l), Value::Number(st), Value::Number(s)] => (*l, *st, *s),
        _ => {
            return Err(invalid(
                "Use brownian(length, step, seed=1, low=-1, high=1)",
            ))
        }
    };
    let mut low = -1.0;
    let mut high = 1.0;
    for (k, v) in kwargs {
        match (k.as_str(), v) {
            ("seed", Value::Number(x)) => seed = *x,
            ("low", Value::Number(x)) => low = *x,
            ("high", Value::Number(x)) => high = *x,
            _ => return Err(invalid("brownian accepts seed, low, high")),
        }
    }
    if !step.is_finite() || step <= 0.0 || !low.is_finite() || !high.is_finite() || low >= high {
        return Err(invalid("brownian needs positive step and low < high"));
    }
    let length = check_count(length, 4096, "Length", span)?;
    let mut state = seed_state(seed, span)?;
    let mut pos = 0.5 * (low + high);
    let mut out = Vec::with_capacity(length);
    for _ in 0..length {
        out.push(Value::Number(pos));
        let delta = next_normal(&mut state) * step;
        pos += delta;
        // Reflect at boundaries
        while pos < low || pos > high {
            if pos < low {
                pos = low + (low - pos);
            }
            if pos > high {
                pos = high - (pos - high);
            }
        }
    }
    Ok(Value::List(out))
}

fn brownian_bridge(args: &[Value], kwargs: &[(String, Value)], span: Span) -> Result<Value> {
    let invalid = |msg: &str| ErrorSource::Argument(msg.into()).with_span(span);
    let (length, start, end, step, mut seed) = match args {
        [Value::Number(l), Value::Number(a), Value::Number(b), Value::Number(st)] => {
            (*l, *a, *b, *st, 1.0)
        }
        [Value::Number(l), Value::Number(a), Value::Number(b), Value::Number(st), Value::Number(s)] => {
            (*l, *a, *b, *st, *s)
        }
        _ => {
            return Err(invalid(
                "Use brownian_bridge(length, start, end, step, seed=1)",
            ))
        }
    };
    for (k, v) in kwargs {
        match (k.as_str(), v) {
            ("seed", Value::Number(x)) => seed = *x,
            _ => return Err(invalid("brownian_bridge accepts seed=int")),
        }
    }
    if !start.is_finite() || !end.is_finite() || !step.is_finite() || step < 0.0 {
        return Err(invalid(
            "brownian_bridge needs finite start, end, and non-negative step",
        ));
    }
    let length = check_count(length, 4096, "Length", span)?;
    if length == 0 {
        return Ok(Value::List(Vec::new()));
    }
    if length == 1 {
        return Ok(Value::List(vec![Value::Number(start)]));
    }
    let mut rng = seed_state(seed, span)?;
    let mut walk = Vec::with_capacity(length);
    let mut acc = 0.0;
    walk.push(0.0);
    for _ in 1..length {
        acc += next_normal(&mut rng) * step;
        walk.push(acc);
    }
    let final_err = walk[length - 1];
    let denom = (length - 1) as f64;
    let out = walk
        .into_iter()
        .enumerate()
        .map(|(i, w)| {
            let t = i as f64 / denom;
            let val = start + t * (end - start) + (w - t * final_err);
            Value::Number(val)
        })
        .collect();
    Ok(Value::List(out))
}

fn cellular_automaton(args: &[Value], kwargs: &[(String, Value)], span: Span) -> Result<Value> {
    let invalid = |msg: &str| ErrorSource::Argument(msg.into()).with_span(span);
    if !kwargs.is_empty() {
        return Err(invalid("cellular_automaton takes positional arguments"));
    }
    let [Value::Number(rule), Value::List(initial), Value::Number(generations)] = args else {
        return Err(invalid(
            "Use cellular_automaton(rule, initial_row, generations)",
        ));
    };
    let rule = integer(*rule, "CA rule", span)?;
    if !(0..=255).contains(&rule) {
        return Err(invalid("Elementary CA rule must be 0..=255"));
    }
    let generations = check_count(*generations, 512, "Generations", span)?;
    if initial.is_empty() || initial.len() * generations.max(1) > 16_384 {
        return Err(invalid("CA grid size exceeds 16384 cells"));
    }
    let mut row: Vec<u8> = initial
        .iter()
        .map(|v| match v {
            Value::Number(n) if *n == 0.0 => Ok(0),
            Value::Number(n) if *n == 1.0 => Ok(1),
            Value::Boolean(b) => Ok(u8::from(*b)),
            _ => Err(invalid("Initial row cells must be 0, 1, or booleans")),
        })
        .collect::<Result<_>>()?;

    let width = row.len();
    let mut history = Vec::with_capacity(generations);
    for _ in 0..generations {
        history.push(Value::List(
            row.iter().map(|&b| Value::Number(f64::from(b))).collect(),
        ));
        let mut next = vec![0u8; width];
        for i in 0..width {
            let left = row[(i + width - 1) % width];
            let center = row[i];
            let right = row[(i + 1) % width];
            let code = (left << 2) | (center << 1) | right;
            next[i] = ((rule as u8) >> code) & 1;
        }
        row = next;
    }
    Ok(Value::List(history))
}

fn game_of_life(args: &[Value], kwargs: &[(String, Value)], span: Span) -> Result<Value> {
    let invalid = |msg: &str| ErrorSource::Argument(msg.into()).with_span(span);
    let [Value::List(grid_val), Value::Number(generations)] = args else {
        return Err(invalid(
            "Use game_of_life(grid, generations, history=false)",
        ));
    };
    let keep_history = match kwargs {
        [] => false,
        [(k, Value::Boolean(b))] if k == "history" => *b,
        _ => return Err(invalid("game_of_life only accepts history=bool")),
    };
    let generations = check_count(*generations, 256, "Generations", span)?;
    if grid_val.is_empty() {
        return Err(invalid("Game of Life grid cannot be empty"));
    }
    let mut grid: Vec<Vec<u8>> = grid_val
        .iter()
        .map(|row_v| {
            let Value::List(cells) = row_v else {
                return Err(invalid("Grid must be a 2D list of 0/1 values"));
            };
            cells
                .iter()
                .map(|c| match c {
                    Value::Number(n) if *n == 0.0 => Ok(0),
                    Value::Number(n) if *n == 1.0 => Ok(1),
                    Value::Boolean(b) => Ok(u8::from(*b)),
                    _ => Err(invalid("Grid cells must be 0, 1, or booleans")),
                })
                .collect::<Result<Vec<u8>>>()
        })
        .collect::<Result<_>>()?;
    let rows = grid.len();
    let cols = grid[0].len();
    if cols == 0
        || grid.iter().any(|r| r.len() != cols)
        || rows * cols * generations.max(1) > 16_384
    {
        return Err(invalid("Invalid or oversized Game of Life grid"));
    }

    let to_value = |g: &[Vec<u8>]| -> Value {
        Value::List(
            g.iter()
                .map(|r| Value::List(r.iter().map(|&c| Value::Number(f64::from(c))).collect()))
                .collect(),
        )
    };

    let mut history = Vec::new();
    if keep_history {
        history.push(to_value(&grid));
    }
    for _ in 0..generations {
        let mut next = vec![vec![0u8; cols]; rows];
        for r in 0..rows {
            for c in 0..cols {
                let mut neighbors = 0u8;
                for dr in [rows - 1, 0, 1] {
                    for dc in [cols - 1, 0, 1] {
                        if dr == 0 && dc == 0 {
                            continue;
                        }
                        neighbors += grid[(r + dr) % rows][(c + dc) % cols];
                    }
                }
                next[r][c] = match (grid[r][c], neighbors) {
                    (1, 2) | (1, 3) | (0, 3) => 1,
                    _ => 0,
                };
            }
        }
        grid = next;
        if keep_history {
            history.push(to_value(&grid));
        }
    }
    Ok(if keep_history {
        Value::List(history)
    } else {
        to_value(&grid)
    })
}

fn gen_sine(args: &[Value], kwargs: &[(String, Value)], span: Span) -> Result<Value> {
    let invalid = |msg: &str| ErrorSource::Argument(msg.into()).with_span(span);
    let (count, mut cycles, mut phase, mut amp) = match args {
        [Value::Number(c)] => (*c, 1.0, 0.0, 1.0),
        [Value::Number(c), Value::Number(cy)] => (*c, *cy, 0.0, 1.0),
        [Value::Number(c), Value::Number(cy), Value::Number(ph), Value::Number(a)] => {
            (*c, *cy, *ph, *a)
        }
        _ => {
            return Err(invalid(
                "Use gen_sine(count, cycles=1, phase=0, amplitude=1)",
            ))
        }
    };
    for (k, v) in kwargs {
        match (k.as_str(), v) {
            ("cycles", Value::Number(x)) => cycles = *x,
            ("phase", Value::Number(x)) => phase = *x,
            ("amplitude", Value::Number(x)) => amp = *x,
            _ => return Err(invalid("gen_sine accepts cycles, phase, amplitude")),
        }
    }
    let count = check_count(count, 4096, "Count", span)?;
    if count == 0 {
        return Ok(Value::List(Vec::new()));
    }
    let denom = count as f64;
    Ok(Value::List(
        (0..count)
            .map(|i| Value::Number(amp * (2.0 * PI * cycles * (i as f64 / denom) + phase).sin()))
            .collect(),
    ))
}

fn sample_breakpoints(bps: &[(f64, f64)], t: f64, curve: &str) -> f64 {
    if t <= bps[0].0 {
        return bps[0].1;
    }
    if t >= bps[bps.len() - 1].0 {
        return bps[bps.len() - 1].1;
    }
    let idx = bps.partition_point(|(x, _)| *x <= t).saturating_sub(1);
    let (x0, y0) = bps[idx];
    let (x1, y1) = bps[(idx + 1).min(bps.len() - 1)];
    if (x1 - x0).abs() < 1e-12 {
        return y1;
    }
    let u = ((t - x0) / (x1 - x0)).clamp(0.0, 1.0);
    let shaped = match curve {
        "cosine" => 0.5 * (1.0 - (PI * u).cos()),
        "exp" => u * u,
        _ => u,
    };
    y0 + shaped * (y1 - y0)
}

fn parse_breakpoints(val: &Value, span: Span) -> Result<Vec<(f64, f64)>> {
    let invalid = |msg: &str| ErrorSource::Argument(msg.into()).with_span(span);
    let Value::List(items) = val else {
        return Err(invalid("Breakpoints must be a list of [t, value] pairs"));
    };
    if items.is_empty() {
        return Err(invalid("Breakpoints list cannot be empty"));
    }
    let mut bps = Vec::with_capacity(items.len());
    for item in items {
        let Value::List(pair) = item else {
            return Err(invalid("Each breakpoint must be [t, value]"));
        };
        let [Value::Number(t), Value::Number(y)] = pair.as_slice() else {
            return Err(invalid("Breakpoint [t, value] must contain finite numbers"));
        };
        if !t.is_finite() || !y.is_finite() {
            return Err(invalid("Breakpoint coordinates must be finite"));
        }
        bps.push((*t, *y));
    }
    bps.sort_by(|a, b| a.0.partial_cmp(&b.0).unwrap_or(std::cmp::Ordering::Equal));
    Ok(bps)
}

fn gen_envelope(args: &[Value], kwargs: &[(String, Value)], span: Span) -> Result<Value> {
    let invalid = |msg: &str| ErrorSource::Argument(msg.into()).with_span(span);
    let [bps_val, Value::Number(count)] = args else {
        return Err(invalid(
            "Use gen_envelope(breakpoints, count, curve=\"linear\")",
        ));
    };
    let curve = match kwargs {
        [] => "linear",
        [(k, Value::String(c))] if k == "curve" => match c.as_str() {
            "linear" | "cosine" | "exp" => c.as_str(),
            _ => return Err(invalid("Envelope curve must be linear, cosine, or exp")),
        },
        _ => {
            return Err(invalid(
                "gen_envelope only accepts curve=\"linear\"|\"cosine\"|\"exp\"",
            ))
        }
    };
    let bps = parse_breakpoints(bps_val, span)?;
    let count = check_count(*count, 4096, "Count", span)?;
    if count == 0 {
        return Ok(Value::List(Vec::new()));
    }
    if count == 1 {
        return Ok(Value::List(vec![Value::Number(bps[0].1)]));
    }
    let t0 = bps[0].0;
    let t1 = bps[bps.len() - 1].0;
    let denom = (count - 1) as f64;
    Ok(Value::List(
        (0..count)
            .map(|i| {
                let t = t0 + (t1 - t0) * (i as f64 / denom);
                Value::Number(sample_breakpoints(&bps, t, curve))
            })
            .collect(),
    ))
}

fn gen_tendency(args: &[Value], kwargs: &[(String, Value)], span: Span) -> Result<Value> {
    let invalid = |msg: &str| ErrorSource::Argument(msg.into()).with_span(span);
    let (count, low_val, high_val, mut seed) = match args {
        [Value::Number(c), l, h] => (*c, l, h, 1.0),
        [Value::Number(c), l, h, Value::Number(s)] => (*c, l, h, *s),
        _ => {
            return Err(invalid(
                "Use gen_tendency(count, low_curve, high_curve, seed=1)",
            ))
        }
    };
    for (k, v) in kwargs {
        match (k.as_str(), v) {
            ("seed", Value::Number(x)) => seed = *x,
            _ => return Err(invalid("gen_tendency accepts seed=int")),
        }
    }
    let count = check_count(count, 4096, "Count", span)?;
    if count == 0 {
        return Ok(Value::List(Vec::new()));
    }
    let curve_samples = |val: &Value| -> Result<Vec<f64>> {
        let Value::List(items) = val else {
            return Err(invalid(
                "Tendency curve must be a list of numbers or [t, v] breakpoints",
            ));
        };
        if items.is_empty() {
            return Err(invalid("Tendency curve cannot be empty"));
        }
        if matches!(items[0], Value::List(_)) {
            let bps = parse_breakpoints(val, span)?;
            let t0 = bps[0].0;
            let t1 = bps[bps.len() - 1].0;
            let denom = (count - 1).max(1) as f64;
            Ok((0..count)
                .map(|i| sample_breakpoints(&bps, t0 + (t1 - t0) * (i as f64 / denom), "linear"))
                .collect())
        } else {
            let nums = extract_f64_vec(items, span)?;
            let denom = (count - 1).max(1) as f64;
            Ok((0..count)
                .map(|i| {
                    let pos = (i as f64 / denom) * (nums.len() - 1) as f64;
                    let idx = (pos.floor() as usize).min(nums.len() - 1);
                    let next = (idx + 1).min(nums.len() - 1);
                    let frac = pos - idx as f64;
                    nums[idx] + frac * (nums[next] - nums[idx])
                })
                .collect())
        }
    };
    let lows = curve_samples(low_val)?;
    let highs = curve_samples(high_val)?;
    let mut state = seed_state(seed, span)?;
    Ok(Value::List(
        lows.into_iter()
            .zip(highs)
            .map(|(lo, hi)| {
                let (a, b) = if lo <= hi { (lo, hi) } else { (hi, lo) };
                Value::Number(a + next_unit_f64(&mut state) * (b - a))
            })
            .collect(),
    ))
}

fn gen_noise(args: &[Value], kwargs: &[(String, Value)], span: Span) -> Result<Value> {
    let invalid = |msg: &str| ErrorSource::Argument(msg.into()).with_span(span);
    let (count, mut kind, mut seed) = match args {
        [Value::Number(c)] => (*c, "white".to_string(), 1.0),
        [Value::Number(c), Value::String(k)] => (*c, k.clone(), 1.0),
        [Value::Number(c), Value::String(k), Value::Number(s)] => (*c, k.clone(), *s),
        _ => return Err(invalid("Use gen_noise(count, kind=\"white\", seed=1)")),
    };
    for (k, v) in kwargs {
        match (k.as_str(), v) {
            ("kind", Value::String(s)) => kind = s.clone(),
            ("seed", Value::Number(x)) => seed = *x,
            _ => {
                return Err(invalid(
                    "gen_noise accepts kind=\"white\"|\"pink\"|\"brown\" and seed=int",
                ))
            }
        }
    }
    let count = check_count(count, 4096, "Count", span)?;
    let mut state = seed_state(seed, span)?;
    let mut raw = Vec::with_capacity(count);
    match kind.as_str() {
        "white" => {
            for _ in 0..count {
                raw.push(2.0 * next_unit_f64(&mut state) - 1.0);
            }
        }
        "pink" => {
            // Paul Kellet's pink noise filter normalized
            let (mut b0, mut b1, mut b2, mut b3, mut b4, mut b5, mut b6) =
                (0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0);
            for _ in 0..count {
                let white = 2.0 * next_unit_f64(&mut state) - 1.0;
                b0 = 0.99886 * b0 + white * 0.0555179;
                b1 = 0.99332 * b1 + white * 0.0750759;
                b2 = 0.96900 * b2 + white * 0.1538520;
                b3 = 0.86650 * b3 + white * 0.3104856;
                b4 = 0.55000 * b4 + white * 0.5329522;
                b5 = -0.7616 * b5 - white * 0.0168980;
                let pink = (b0 + b1 + b2 + b3 + b4 + b5 + b6 + white * 0.5362) * 0.11;
                b6 = white * 0.115926;
                raw.push(pink.clamp(-1.0, 1.0));
            }
        }
        "brown" => {
            let mut acc = 0.0;
            for _ in 0..count {
                let white = 2.0 * next_unit_f64(&mut state) - 1.0;
                acc = (acc + white * 0.25).clamp(-1.0, 1.0);
                raw.push(acc);
            }
        }
        _ => return Err(invalid("gen_noise kind must be white, pink, or brown")),
    }
    Ok(Value::List(raw.into_iter().map(Value::Number).collect()))
}

fn logistic_map(args: &[Value], kwargs: &[(String, Value)], span: Span) -> Result<Value> {
    let invalid = |msg: &str| ErrorSource::Argument(msg.into()).with_span(span);
    if !kwargs.is_empty() {
        return Err(invalid(
            "logistic_map takes positional arguments (r, x0, count)",
        ));
    }
    let [Value::Number(r), Value::Number(x0), Value::Number(count)] = args else {
        return Err(invalid("Use logistic_map(r, x0, count)"));
    };
    if !r.is_finite() || !(0.0..=4.0).contains(r) || !x0.is_finite() || !(0.0..=1.0).contains(x0) {
        return Err(invalid(
            "logistic_map requires 0 <= r <= 4 and 0 <= x0 <= 1",
        ));
    }
    let count = check_count(*count, 4096, "Count", span)?;
    let mut x = *x0;
    let mut out = Vec::with_capacity(count);
    for _ in 0..count {
        out.push(Value::Number(x));
        x = r * x * (1.0 - x);
    }
    Ok(Value::List(out))
}

fn fibonacci(args: &[Value], kwargs: &[(String, Value)], span: Span) -> Result<Value> {
    if !kwargs.is_empty() {
        return Err(
            ErrorSource::Argument("fibonacci takes one integer count".into()).with_span(span),
        );
    }
    let [Value::Number(n)] = args else {
        return Err(ErrorSource::Argument("Use fibonacci(count)".into()).with_span(span));
    };
    let count = check_count(*n, 75, "Fibonacci count", span)?;
    let mut out = Vec::with_capacity(count);
    let (mut a, mut b) = (0u64, 1u64);
    for _ in 0..count {
        out.push(Value::Number(a as f64));
        let next = a.saturating_add(b);
        a = b;
        b = next;
    }
    Ok(Value::List(out))
}

fn prime_numbers(args: &[Value], kwargs: &[(String, Value)], span: Span) -> Result<Value> {
    if !kwargs.is_empty() {
        return Err(
            ErrorSource::Argument("prime_numbers takes one integer count".into()).with_span(span),
        );
    }
    let [Value::Number(n)] = args else {
        return Err(ErrorSource::Argument("Use prime_numbers(count)".into()).with_span(span));
    };
    let count = check_count(*n, 2048, "Prime count", span)?;
    let mut primes = Vec::with_capacity(count);
    let mut cand = 2u64;
    while primes.len() < count {
        if primes
            .iter()
            .take_while(|&&p| p * p <= cand)
            .all(|&p| (cand / p) * p != cand)
        {
            primes.push(cand);
        }
        cand += 1;
    }
    Ok(Value::List(
        primes
            .into_iter()
            .map(|p| Value::Number(p as f64))
            .collect(),
    ))
}

fn extract_f64_vec(items: &[Value], span: Span) -> Result<Vec<f64>> {
    items
        .iter()
        .map(|v| match v {
            Value::Number(x) if x.is_finite() => Ok(*x),
            _ => {
                Err(ErrorSource::Type("Vector must contain finite numbers".into()).with_span(span))
            }
        })
        .collect()
}

fn vector_scale(args: &[Value], kwargs: &[(String, Value)], span: Span) -> Result<Value> {
    let invalid = |msg: &str| ErrorSource::Argument(msg.into()).with_span(span);
    if !kwargs.is_empty() {
        return Err(invalid("vector_scale takes (values, low, high)"));
    }
    let [Value::List(items), Value::Number(low), Value::Number(high)] = args else {
        return Err(invalid("Use vector_scale(values, low, high)"));
    };
    let vals = extract_f64_vec(items, span)?;
    if vals.is_empty() {
        return Ok(Value::List(Vec::new()));
    }
    let min = vals.iter().copied().fold(f64::INFINITY, f64::min);
    let max = vals.iter().copied().fold(f64::NEG_INFINITY, f64::max);
    let span_in = max - min;
    let out = vals
        .into_iter()
        .map(|v| {
            let scaled = if span_in.abs() < 1e-12 {
                0.5 * (*low + *high)
            } else {
                low + ((v - min) / span_in) * (high - low)
            };
            Value::Number(scaled)
        })
        .collect();
    Ok(Value::List(out))
}

fn vector_smooth(args: &[Value], kwargs: &[(String, Value)], span: Span) -> Result<Value> {
    let invalid = |msg: &str| ErrorSource::Argument(msg.into()).with_span(span);
    let (items, mut window) = match args {
        [Value::List(v)] => (v.as_slice(), 3i32),
        [Value::List(v), Value::Number(w)] => (v.as_slice(), integer(*w, "Window", span)?),
        _ => return Err(invalid("Use vector_smooth(values, window=3)")),
    };
    for (k, v) in kwargs {
        match (k.as_str(), v) {
            ("window", Value::Number(w)) => window = integer(*w, "Window", span)?,
            _ => return Err(invalid("vector_smooth accepts window=int")),
        }
    }
    if !(1..=128).contains(&window) {
        return Err(invalid("Smoothing window must be 1..=128"));
    }
    let vals = extract_f64_vec(items, span)?;
    let half = (window / 2) as isize;
    let n = vals.len() as isize;
    let mut out = Vec::with_capacity(vals.len());
    for i in 0..n {
        let start = (i - half).max(0) as usize;
        let end = (i + half).min(n - 1) as usize;
        let sum: f64 = vals[start..=end].iter().sum();
        out.push(Value::Number(sum / (end - start + 1) as f64));
    }
    Ok(Value::List(out))
}

fn vector_invert(args: &[Value], kwargs: &[(String, Value)], span: Span) -> Result<Value> {
    if !kwargs.is_empty() {
        return Err(ErrorSource::Argument("vector_invert takes one list".into()).with_span(span));
    }
    let [Value::List(items)] = args else {
        return Err(ErrorSource::Argument("Use vector_invert(values)".into()).with_span(span));
    };
    let vals = extract_f64_vec(items, span)?;
    if vals.is_empty() {
        return Ok(Value::List(Vec::new()));
    }
    let min = vals.iter().copied().fold(f64::INFINITY, f64::min);
    let max = vals.iter().copied().fold(f64::NEG_INFINITY, f64::max);
    let mid = min + max;
    Ok(Value::List(
        vals.into_iter().map(|v| Value::Number(mid - v)).collect(),
    ))
}

fn normalized_positions(vals: &[f64]) -> Vec<f64> {
    if vals.is_empty() {
        return Vec::new();
    }
    let min = vals.iter().copied().fold(f64::INFINITY, f64::min);
    let max = vals.iter().copied().fold(f64::NEG_INFINITY, f64::max);
    let span = max - min;
    vals.iter()
        .map(|&v| {
            if span.abs() < 1e-12 {
                0.5
            } else {
                ((v - min) / span).clamp(0.0, 1.0)
            }
        })
        .collect()
}

fn vector_to_pitch(args: &[Value], kwargs: &[(String, Value)], span: Span) -> Result<Value> {
    let invalid = |msg: &str| ErrorSource::Argument(msg.into()).with_span(span);
    let (items, low_v, high_v, mut scale_opt) = match args {
        [Value::List(v), lo, hi] => (v.as_slice(), lo, hi, None),
        [Value::List(v), lo, hi, Value::List(sc)] => (v.as_slice(), lo, hi, Some(sc.as_slice())),
        _ => return Err(invalid("Use vector_to_pitch(values, low, high, scale=[])")),
    };
    for (k, v) in kwargs {
        match (k.as_str(), v) {
            ("scale", Value::List(sc)) => scale_opt = Some(sc.as_slice()),
            _ => return Err(invalid("vector_to_pitch accepts scale=pitch_list")),
        }
    }
    let vals = extract_f64_vec(items, span)?;
    if vals.is_empty() {
        return Ok(Value::List(Vec::new()));
    }
    let low = playable_pitch(low_v).ok_or_else(|| invalid("low must be a playable pitch"))?;
    let high = playable_pitch(high_v).ok_or_else(|| invalid("high must be a playable pitch"))?;
    let lo_semi = low.sounding_semitone();
    let hi_semi = high.sounding_semitone();
    if lo_semi > hi_semi {
        return Err(invalid("low pitch cannot exceed high pitch"));
    }

    let mut palette: Vec<Pitch> = Vec::new();
    if let Some(scale) = scale_opt.filter(|s| !s.is_empty()) {
        let mut pcs = Vec::new();
        for item in scale {
            match item {
                Value::Pitch(p) => pcs.push(p.pitch_class.0),
                Value::PitchClass(pc) => pcs.push(pc.0),
                _ => return Err(invalid("scale must contain pitches or pitch classes")),
            }
        }
        for m in lo_semi..=hi_semi {
            if pcs.contains(&(m.rem_euclid(12) as u8)) {
                palette.push(low.transpose(m - lo_semi));
            }
        }
    }
    if palette.is_empty() {
        for m in lo_semi..=hi_semi {
            palette.push(low.transpose(m - lo_semi));
        }
    }

    let norms = normalized_positions(&vals);
    Ok(Value::List(
        norms
            .into_iter()
            .map(|t| {
                let idx =
                    ((t * (palette.len() - 1) as f64).round() as usize).min(palette.len() - 1);
                Value::Pitch(palette[idx])
            })
            .collect(),
    ))
}

fn vector_to_rhythm(args: &[Value], kwargs: &[(String, Value)], span: Span) -> Result<Value> {
    let invalid = |msg: &str| ErrorSource::Argument(msg.into()).with_span(span);
    if !kwargs.is_empty() {
        return Err(invalid(
            "vector_to_rhythm takes positional arguments (values, palette)",
        ));
    }
    let [Value::List(items), Value::List(palette)] = args else {
        return Err(invalid("Use vector_to_rhythm(values, palette)"));
    };
    if palette.is_empty() {
        return Err(invalid("Rhythm palette cannot be empty"));
    }
    for p in palette {
        if !matches!(p, Value::Duration(_) | Value::Rest) {
            return Err(invalid("Rhythm palette must contain durations or ~ rests"));
        }
    }
    let vals = extract_f64_vec(items, span)?;
    let norms = normalized_positions(&vals);
    Ok(Value::List(
        norms
            .into_iter()
            .map(|t| {
                let idx =
                    ((t * (palette.len() - 1) as f64).round() as usize).min(palette.len() - 1);
                palette[idx].clone()
            })
            .collect(),
    ))
}

fn vector_to_dynamic(args: &[Value], kwargs: &[(String, Value)], span: Span) -> Result<Value> {
    let invalid = |msg: &str| ErrorSource::Argument(msg.into()).with_span(span);
    const LEVEL_TABLE: [(&str, Dynamic); 10] = [
        ("pppp", Dynamic::Pppp),
        ("ppp", Dynamic::Ppp),
        ("pp", Dynamic::Pp),
        ("p", Dynamic::P),
        ("mp", Dynamic::Mp),
        ("mf", Dynamic::Mf),
        ("f", Dynamic::F),
        ("ff", Dynamic::Ff),
        ("fff", Dynamic::Fff),
        ("ffff", Dynamic::Ffff),
    ];
    let dyn_index = |val: &Value| -> Result<usize> {
        let name = match val {
            Value::String(s) => s.to_ascii_lowercase(),
            Value::Dynamic(d) => format!("{d:?}").to_ascii_lowercase(),
            _ => {
                return Err(invalid(
                    "Dynamic bounds must be dynamic names such as \"pp\" or \"ff\"",
                ))
            }
        };
        LEVEL_TABLE
            .iter()
            .position(|(k, _)| *k == name)
            .ok_or_else(|| invalid("Unsupported dynamic level name"))
    };
    let (items, mut low_idx, mut high_idx) = match args {
        [Value::List(v)] => (v.as_slice(), 2usize, 7usize), // pp..ff
        [Value::List(v), lo, hi] => (v.as_slice(), dyn_index(lo)?, dyn_index(hi)?),
        _ => {
            return Err(invalid(
                "Use vector_to_dynamic(values, low=\"pp\", high=\"ff\")",
            ))
        }
    };
    for (k, v) in kwargs {
        match k.as_str() {
            "low" => low_idx = dyn_index(v)?,
            "high" => high_idx = dyn_index(v)?,
            _ => {
                return Err(invalid(
                    "vector_to_dynamic accepts low and high dynamic strings",
                ))
            }
        }
    }
    if low_idx > high_idx {
        std::mem::swap(&mut low_idx, &mut high_idx);
    }
    let vals = extract_f64_vec(items, span)?;
    let norms = normalized_positions(&vals);
    let count = high_idx - low_idx;
    Ok(Value::List(
        norms
            .into_iter()
            .map(|t| {
                let idx = low_idx + ((t * count as f64).round() as usize).min(count);
                Value::Dynamic(LEVEL_TABLE[idx].1)
            })
            .collect(),
    ))
}
