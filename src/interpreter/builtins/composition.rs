use super::{
    mark_transformed,
    orchestration::{fits_register, registers_for},
    score_grid::append_transformed,
    sequence::integer,
    BuiltinFunction, BuiltinRegistry,
};
use crate::analysis::ScoreAnalysis;
use crate::common::fraction::Fraction;
use crate::core::{context::cue, Attribute, EventContent, MusicalEvent, Score};
use crate::errors::{AddSpan, ErrorSource, Result, Span};
use crate::interpreter::{Value, WORK_LIMIT};
use std::collections::BTreeSet;

pub(super) fn register(registry: &mut BuiltinRegistry) {
    use Composition::*;
    for (function, parameters, summary) in [
        (
            Hocket,
            "phrase, routes, voices",
            "Distribute attacks across interlocking voices while preserving the original rhythm.",
        ),
        (
            Distribute,
            "phrase, routes, voices",
            "Orchestrate each attack for a chosen group of voices, with doublings and dropouts.",
        ),
        (
            Arrange,
            "score, order",
            "Assemble a form by reordering or repeating numbered movements.",
        ),
        (
            Form,
            "score",
            "List the exact bounds of movements and rehearsal sections in score order.",
        ),
        (
            Texture,
            "score",
            "Report each section's peak voice density and each part's sounding register.",
        ),
        (
            Density,
            "score",
            "Measure simultaneous written voices at each change in the score's texture.",
        ),
        (
            Recurrence,
            "score, transposed=false",
            "Find repeated rehearsal sections, optionally under a common transposition.",
        ),
        (
            PitchCounts,
            "score",
            "Count written noteheads by sounding pitch, keeping cent offsets.",
        ),
        (
            RhythmCounts,
            "score",
            "Count attacks and rests by exact written duration across voices.",
        ),
        (
            Phrases,
            "score, minimum_gap=1/8",
            "Locate likely phrase boundaries in each written voice.",
        ),
        (
            Cadences,
            "score",
            "Find tonal cadence candidates in declared concert keys.",
        ),
        (TonalCadences, "score", "Report cadences in declared keys, at key changes and in evidence-supported local keys."),
        (EnsembleBoundaries, "score, tolerance=1/8", "Find coordinated phrase endings across independently timed voices."),
        (RomanNumerals, "score", "Identify chords and Roman numerals at harmonic changes against the active key."),
        (
            Orchestrate,
            "phrase, registers, densities",
            "Distribute attacks using per-voice pitch ranges and attack-by-attack density.",
        ),
    ] {
        registry.register(Box::new(function), parameters, summary);
    }
}

enum Composition {
    Hocket,
    Distribute,
    Arrange,
    Form,
    Texture,
    Density,
    Recurrence,
    PitchCounts,
    RhythmCounts,
    Phrases,
    Cadences,
    TonalCadences,
    EnsembleBoundaries,
    RomanNumerals,
    Orchestrate,
}

impl BuiltinFunction for Composition {
    fn name(&self) -> &'static str {
        match self {
            Self::Hocket => "hocket",
            Self::Distribute => "distribute_texture",
            Self::Arrange => "arrange_movements",
            Self::Form => "form_sections",
            Self::Texture => "texture_profile",
            Self::Density => "voice_density",
            Self::Recurrence => "section_recurrence",
            Self::PitchCounts => "pitch_histogram",
            Self::RhythmCounts => "rhythm_histogram",
            Self::Phrases => "phrase_spans",
            Self::Cadences => "cadence_candidates",
            Self::TonalCadences => "tonal_cadences",
            Self::EnsembleBoundaries => "ensemble_boundaries",
            Self::RomanNumerals => "roman_numerals",
            Self::Orchestrate => "orchestrate",
        }
    }

    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        let span = *span;
        match (self, args, kwargs) {
            (
                Self::Hocket | Self::Distribute,
                [phrase, Value::List(routes), Value::Number(voices)],
                [],
            ) => {
                return distribute(
                    phrase,
                    routes,
                    *voices,
                    matches!(self, Self::Distribute),
                    span,
                );
            }
            (Self::Arrange, [Value::Score(score), Value::List(order)], []) => {
                return arrange(score, order, span);
            }
            (Self::Orchestrate, [phrase, Value::List(registers), Value::List(densities)], []) => {
                return orchestrate(phrase, registers, densities, span);
            }
            (Self::Hocket | Self::Distribute | Self::Arrange | Self::Orchestrate, _, _) => {
                return Err(ErrorSource::Argument(
                    match self {
                        Self::Hocket => "Use hocket(phrase, routes, voices)",
                        Self::Distribute => "Use distribute_texture(phrase, routes, voices)",
                        Self::Orchestrate => "Use orchestrate(phrase, registers, densities)",
                        _ => "Use arrange_movements(score, order)",
                    }
                    .into(),
                )
                .with_span(span));
            }
            _ => {}
        }
        let [Value::Score(score)] = args else {
            return Err(
                ErrorSource::Argument(format!("{} needs an evaluated score", self.name()))
                    .with_span(span),
            );
        };
        let mut minimum_gap = Fraction::new(1, 8);
        let mut tolerance = Fraction::new(1, 8);
        let mut transposed = false;
        match kwargs {
            [] => {}
            [(name, Value::Boolean(value))]
                if matches!(self, Self::Recurrence) && name == "transposed" =>
            {
                transposed = *value;
            }
            [(name, Value::Duration(value))]
                if matches!(self, Self::Phrases)
                    && name == "minimum_gap"
                    && value.fraction.numerator > 0 =>
            {
                minimum_gap = value.fraction;
            }
            [(name, Value::Duration(value))]
                if matches!(self, Self::EnsembleBoundaries) && name == "tolerance" =>
            {
                tolerance = value.fraction;
            }
            _ => {
                return Err(ErrorSource::Argument(format!(
                    "Unexpected arguments for {}",
                    self.name()
                ))
                .with_span(span))
            }
        };
        let analysis = ScoreAnalysis::from_score(score)?;
        let rows = match self {
            Self::Form => analysis
                .form_sections()
                .iter()
                .map(|section| {
                    Value::List(vec![
                        number(section.movement + 1),
                        Value::String(section.name.clone()),
                        Value::String(section.label.clone().unwrap_or_default()),
                        time(section.span.start),
                        time(section.span.end),
                    ])
                })
                .collect(),
            Self::Texture => analysis
                .texture_sections()
                .into_iter()
                .map(|section| {
                    let parts = section
                        .parts
                        .into_iter()
                        .map(|part| {
                            Value::List(vec![
                                number(part.part),
                                Value::String(part.name),
                                Value::Number(f64::from(*part.sounding_range.start())),
                                Value::Number(f64::from(*part.sounding_range.end())),
                                number(part.peak_voices),
                            ])
                        })
                        .collect();
                    Value::List(vec![
                        number(section.movement),
                        Value::String(section.name),
                        Value::String(section.rehearsal.unwrap_or_default()),
                        time(section.range.start),
                        time(section.range.end),
                        number(section.peak_voices),
                        Value::List(parts),
                    ])
                })
                .collect(),
            Self::Density => analysis
                .voice_density()
                .into_iter()
                .map(|(start, end, voices)| {
                    Value::List(vec![
                        time(start),
                        time(end),
                        Value::Number(f64::from(voices)),
                    ])
                })
                .collect(),
            Self::Recurrence => analysis
                .section_recurrences(transposed, WORK_LIMIT)?
                .into_iter()
                .map(|(first, repeat, cents)| {
                    Value::List(vec![
                        number(first),
                        number(repeat),
                        Value::Number(f64::from(cents)),
                    ])
                })
                .collect(),
            Self::PitchCounts => analysis
                .pitch_counts()
                .into_iter()
                .map(|(cents, count)| {
                    Value::List(vec![Value::Number(f64::from(cents) / 100.0), number(count)])
                })
                .collect(),
            Self::RhythmCounts => analysis
                .duration_counts()?
                .into_iter()
                .map(|(duration, (attacks, rests))| {
                    Value::List(vec![time(duration), number(attacks), number(rests)])
                })
                .collect(),
            Self::Phrases => analysis
                .phrase_spans(minimum_gap)?
                .into_iter()
                .map(|phrase| {
                    let address = &analysis.voices[phrase.lane].address;
                    Value::List(vec![
                        number(address.movement + 1),
                        number(address.part + 1),
                        Value::Number(f64::from(address.staff.unwrap_or(0))),
                        number(address.voice + 1),
                        time(phrase.range.start),
                        time(phrase.range.end),
                        Value::String(phrase.boundary.into()),
                    ])
                })
                .collect(),
            Self::Cadences | Self::TonalCadences => (if matches!(self, Self::TonalCadences) {
                analysis.tonal_cadences(score)?
            } else {
                analysis.cadence_candidates(score)?
            })
            .into_iter()
            .map(|cadence| {
                let mut row = vec![
                    number(cadence.movement + 1),
                    time(cadence.range.start),
                    time(cadence.arrival),
                    time(cadence.range.end),
                    Value::String(cadence.kind.into()),
                ];
                if matches!(self, Self::TonalCadences) {
                    row.extend([
                        Value::String(cadence.key),
                        Value::String(cadence.evidence.into()),
                    ]);
                }
                Value::List(row)
            })
            .collect(),
            Self::EnsembleBoundaries => analysis
                .ensemble_boundaries(&analysis.phrase_spans(minimum_gap)?, tolerance)?
                .into_iter()
                .map(|boundary| {
                    Value::List(vec![
                        number(boundary.movement + 1),
                        time(boundary.range.start),
                        time(boundary.earliest),
                        time(boundary.range.end),
                        number(boundary.ending),
                        number(boundary.active),
                    ])
                })
                .collect(),
            Self::RomanNumerals => analysis
                .roman_numerals(score)?
                .into_iter()
                .map(|chord| {
                    Value::List(vec![
                        number(chord.movement + 1),
                        time(chord.range.start),
                        time(chord.range.end),
                        Value::String(chord.roman),
                        Value::String(chord.chord_name),
                        Value::String(chord.key),
                    ])
                })
                .collect(),
            Self::Hocket | Self::Distribute | Self::Arrange | Self::Orchestrate => unreachable!(),
        };
        Ok(Value::List(rows))
    }
}

fn number(value: usize) -> Value {
    Value::Number(value as f64)
}

fn time(value: Fraction) -> Value {
    Value::String(value.to_string())
}

fn arrange(score: &Score, order: &[Value], span: Span) -> Result<Value> {
    let invalid = |message: &str| ErrorSource::Argument(message.into()).with_span(span);
    if score.timeline.is_some() || order.is_empty() {
        return Err(invalid(
            "Use a score with explicit movements and a nonempty order",
        ));
    }
    let mut budget = WORK_LIMIT;
    let mut movements = Vec::new();
    let mut cue_ids = BTreeSet::new();
    for item in order {
        let Value::Number(index) = item else {
            return Err(invalid("The order must contain one-based movement numbers"));
        };
        let index = integer(*index, "Movement number", span)?;
        let movement = usize::try_from(index)
            .ok()
            .and_then(|index| index.checked_sub(1))
            .and_then(|index| score.movements.get(index))
            .ok_or_else(|| invalid("Movement number is out of bounds"))?;
        let context = score
            .context_changes
            .iter()
            .chain(&movement.context_changes)
            .chain(&movement.timeline.context_changes);
        if let Some(cue) = cue(context) {
            if !cue_ids.insert(cue.id.as_str()) {
                return Err(invalid(&format!(
                    "Cue '{}' cannot occur twice in one arrangement",
                    cue.id
                )));
            }
        }
        let work = movement
            .timeline
            .parts
            .iter()
            .map(|part| part.total_event_count().max(1))
            .sum::<usize>()
            .max(1);
        budget = budget
            .checked_sub(work)
            .ok_or_else(|| invalid("The arranged score exceeds the evaluation work limit"))?;
        movements.push(movement.clone());
    }
    Ok(Value::Score(Score {
        name: score.name.clone(),
        context_changes: score.context_changes.clone(),
        timeline: None,
        movements,
    }))
}

fn distribute(
    phrase: &Value,
    routes: &[Value],
    voices: f64,
    allow_groups: bool,
    span: Span,
) -> Result<Value> {
    let invalid = |message: &str| ErrorSource::Argument(message.into()).with_span(span);
    let voices = integer(voices, "Voice count", span)?;
    if !(1..=32).contains(&voices) {
        return Err(invalid("Choose one to 32 texture voices"));
    }
    route_phrase(phrase, voices as usize, routes.len(), span, |index, _| {
        let owners = match &routes[index] {
            Value::List(group) if allow_groups => group.as_slice(),
            route @ Value::Number(_) if !allow_groups => std::slice::from_ref(route),
            _ => {
                return Err(invalid(if allow_groups {
                    "Supply one list of voice numbers per note or chord attack"
                } else {
                    "Supply one voice number per note or chord attack"
                }))
            }
        };
        let mut selected = [false; 32];
        for owner in owners {
            let Value::Number(owner) = owner else {
                return Err(invalid("Voice numbers must be integers"));
            };
            let owner = integer(*owner, "Texture voice", span)?;
            if !(1..=voices).contains(&owner) {
                return Err(invalid("Texture voice number is out of bounds"));
            }
            if std::mem::replace(&mut selected[owner as usize - 1], true) {
                return Err(invalid("A route lists the same voice twice"));
            }
        }
        Ok(selected)
    })
}

fn orchestrate(
    phrase: &Value,
    registers: &[Value],
    densities: &[Value],
    span: Span,
) -> Result<Value> {
    let invalid = |message: &str| ErrorSource::Argument(message.into()).with_span(span);
    let registers = registers_for(registers, span)?;
    let mut assignments = [0_usize; 32];
    route_phrase(
        phrase,
        registers.len(),
        densities.len(),
        span,
        |index, event| {
            let Value::Number(density) = densities[index] else {
                return Err(invalid("Orchestration densities must be integers"));
            };
            let density = integer(density, "Orchestration density", span)?;
            if !(0..=registers.len() as i32).contains(&density) {
                return Err(invalid(
                    "Orchestration density must be between zero and the number of voices",
                ));
            }
            let density = density as usize;
            let mut eligible = [0; 32];
            let mut count = 0;
            for (voice, register) in registers.iter().enumerate() {
                if fits_register(event, register) {
                    eligible[count] = voice;
                    count += 1;
                }
            }
            if density > count {
                return Err(invalid(&format!(
                    "Attack {} needs {density} voices, and only {count} registers fit",
                    index + 1
                )));
            }
            eligible[..count].sort_unstable_by_key(|&voice| (assignments[voice], voice));
            let mut selected = [false; 32];
            for &voice in &eligible[..density] {
                assignments[voice] += 1;
                selected[voice] = true;
            }
            Ok(selected)
        },
    )
}

fn route_phrase(
    phrase: &Value,
    voices: usize,
    route_count: usize,
    span: Span,
    mut select: impl FnMut(usize, &MusicalEvent) -> Result<[bool; 32]>,
) -> Result<Value> {
    let invalid = |message: &str| ErrorSource::Argument(message.into()).with_span(span);
    let zero = Fraction::new(0, 1);
    let mut events = Vec::new();
    let mut cursor = zero;
    append_transformed(phrase.clone(), &mut cursor, &mut events, span)?;
    if events.is_empty() || events.len() > WORK_LIMIT / voices {
        return Err(invalid(
            "Use a nonempty phrase within the texture work limit",
        ));
    }
    if events
        .iter()
        .filter(|event| !matches!(event.content, EventContent::Rest))
        .count()
        != route_count
    {
        return Err(invalid("Supply one routing entry per note or chord attack"));
    }
    let mut lanes: Vec<_> = (0..voices)
        .map(|_| Vec::with_capacity(events.len()))
        .collect();
    let mut lane_dynamics = vec![None; voices];
    let mut dynamic = None;
    let mut at = zero;
    let mut attack = 0;
    for mut event in events {
        if event.offset != at
            || event.attributes.iter().any(|mark| {
                matches!(
                    mark,
                    Attribute::SlurStart
                        | Attribute::SlurEnd
                        | Attribute::Pizzicato
                        | Attribute::Arco
                )
            })
        {
            return Err(invalid(
                "Texture routing needs a contiguous phrase without spanning slurs or instrument changes",
            ));
        }
        at = (at + event.duration.fraction).checked(span)?;
        dynamic = event.dynamic.or(dynamic);
        let selected = if matches!(event.content, EventContent::Rest) {
            [false; 32]
        } else {
            let selected = select(attack, &event)?;
            attack += 1;
            selected
        };
        mark_transformed(&mut event.source, span);
        for (index, lane) in lanes.iter_mut().enumerate() {
            if selected[index] {
                let mut event = event.clone();
                if lane_dynamics[index] != dynamic {
                    event.dynamic = dynamic;
                }
                lane_dynamics[index] = dynamic;
                lane.push(Value::MusicalEvent(event));
            } else {
                lane.push(Value::MusicalEvent(
                    MusicalEvent::rest(event.duration).with_offset(event.offset),
                ));
            }
        }
    }
    Ok(Value::List(lanes.into_iter().map(Value::List).collect()))
}
