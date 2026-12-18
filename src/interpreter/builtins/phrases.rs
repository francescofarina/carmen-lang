use super::functional::recalculate_phrase_offsets_if_events;
use super::sequence::integer;
use super::{mark_transformed, BuiltinFunction, BuiltinRegistry};
use crate::common::fraction::Fraction;
use crate::core::{Attribute, Chord, Dynamic, EventContent, MusicalEvent, Pitch};
use crate::errors::{AddSpan, ErrorSource, Result, Span};
use crate::interpreter::Value;
use std::collections::BTreeSet;

pub(super) fn register(registry: &mut BuiltinRegistry) {
    use OmnBuiltin::*;
    for (function, parameters, summary) in [
        (
            ExtractPitches,
            "phrase, include_rests=false",
            "Extract pitches and chords from a timed phrase.",
        ),
        (
            ExtractRhythms,
            "phrase",
            "Extract exact durations from every event and rest in a phrase.",
        ),
        (
            ExtractDynamics,
            "phrase",
            "Extract dynamic markings from sounding events in a phrase.",
        ),
        (
            ExtractArticulations,
            "phrase",
            "Extract articulation attribute lists from sounding events in a phrase.",
        ),
        (
            MakePhrase,
            "durations, pitches, dynamics=[], articulations=[]",
            "Assemble a timed phrase from independent rhythm, pitch, dynamic, and articulation streams.",
        ),
        (
            FilterTie,
            "phrase",
            "Merge consecutive identical pitches or chords into sustained durations.",
        ),
        (
            FilterRepeat,
            "phrase",
            "Replace consecutive repeated pitches or chords with rests of equal duration.",
        ),
        (
            MergeRests,
            "phrase",
            "Consolidate adjacent rests into single combined rests.",
        ),
        (
            SplitVoices,
            "phrase",
            "Decompose a chordal phrase into a list of monophonic voice phrases.",
        ),
        (
            DemixChords,
            "phrase, voice_index",
            "Extract a single voice (0 = lowest, -1 = highest) from a chord sequence.",
        ),
        (
            MergeVoices,
            "phrases",
            "Combine multiple monophonic phrases into a single chordal phrase by exact onset alignment.",
        ),
        (
            UniquePitches,
            "chord_or_list, by_pitch_class=false",
            "Remove duplicate pitches (or pitch classes) from a chord or pitch list.",
        ),
        (
            Augment,
            "phrase_or_duration, factor=2",
            "Scale durations in a phrase or duration by a positive rational factor.",
        ),
        (
            Diminish,
            "phrase_or_duration, factor=2",
            "Divide durations in a phrase or duration by a positive rational factor.",
        ),
        (
            InvertRhythm,
            "phrase, pitch=c4",
            "Swap sounding events and rests across a phrase while keeping total duration.",
        ),
        (
            Subdivide,
            "phrase, divisor",
            "Split each sounding event in a phrase into divisor equal subdivisions.",
        ),
        (
            Polyrhythm,
            "patterns, span",
            "Proportionally fit one or more rhythmic proportion lists into an exact rational span.",
        ),
        (
            MetricShift,
            "phrase, offset",
            "Shift a phrase in time by inserting a leading rest of the given duration.",
        ),
        (
            RetrogradeRhythm,
            "phrase",
            "Reverse the rhythmic durations and rest placement while keeping pitch order forward.",
        ),
        (
            RetrogradePitches,
            "phrase",
            "Reverse only the pitches and chords while preserving the written rhythm and rests.",
        ),
    ] {
        registry.register(Box::new(function), parameters, summary);
    }
}

enum OmnBuiltin {
    ExtractPitches,
    ExtractRhythms,
    ExtractDynamics,
    ExtractArticulations,
    MakePhrase,
    FilterTie,
    FilterRepeat,
    MergeRests,
    SplitVoices,
    DemixChords,
    MergeVoices,
    UniquePitches,
    Augment,
    Diminish,
    InvertRhythm,
    Subdivide,
    Polyrhythm,
    MetricShift,
    RetrogradeRhythm,
    RetrogradePitches,
}

impl BuiltinFunction for OmnBuiltin {
    fn name(&self) -> &'static str {
        match self {
            Self::ExtractPitches => "extract_pitches",
            Self::ExtractRhythms => "extract_rhythms",
            Self::ExtractDynamics => "extract_dynamics",
            Self::ExtractArticulations => "extract_articulations",
            Self::MakePhrase => "make_phrase",
            Self::FilterTie => "filter_tie",
            Self::FilterRepeat => "filter_repeat",
            Self::MergeRests => "merge_rests",
            Self::SplitVoices => "split_voices",
            Self::DemixChords => "demix_chords",
            Self::MergeVoices => "merge_voices",
            Self::UniquePitches => "unique_pitches",
            Self::Augment => "augment",
            Self::Diminish => "diminish",
            Self::InvertRhythm => "invert_rhythm",
            Self::Subdivide => "subdivide",
            Self::Polyrhythm => "polyrhythm",
            Self::MetricShift => "metric_shift",
            Self::RetrogradeRhythm => "retrograde_rhythm",
            Self::RetrogradePitches => "retrograde_pitches",
        }
    }

    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        let invalid = |msg: &str| ErrorSource::Argument(msg.into()).with_span(*span);
        match (self, args, kwargs) {
            (Self::ExtractPitches, [phrase], kwargs) => {
                let include_rests = match kwargs {
                    [] => false,
                    [(k, Value::Boolean(b))] if k == "include_rests" => *b,
                    _ => {
                        return Err(invalid(
                            "extract_pitches accepts optional include_rests=bool",
                        ))
                    }
                };
                let events = flatten_events(phrase, *span)?;
                let mut out = Vec::new();
                for event in events {
                    match event.content {
                        EventContent::Note(p) => out.push(Value::Pitch(p)),
                        EventContent::Chord(c) => out.push(Value::Chord(c)),
                        EventContent::Rest if include_rests => out.push(Value::Rest),
                        EventContent::Rest | EventContent::Sequence(_) => {}
                    }
                }
                Ok(Value::List(out))
            }
            (Self::ExtractRhythms, [phrase], []) => {
                let events = flatten_events(phrase, *span)?;
                Ok(Value::List(
                    events
                        .into_iter()
                        .map(|e| Value::Duration(e.duration))
                        .collect(),
                ))
            }
            (Self::ExtractDynamics, [phrase], []) => {
                let events = flatten_events(phrase, *span)?;
                let mut out = Vec::new();
                for event in events {
                    if !matches!(event.content, EventContent::Rest) {
                        out.push(match event.dynamic {
                            Some(Dynamic::Velocity(v)) => Value::Number(f64::from(v)),
                            Some(d) => Value::Dynamic(d),
                            None => Value::Nil,
                        });
                    }
                }
                Ok(Value::List(out))
            }
            (Self::ExtractArticulations, [phrase], []) => {
                let events = flatten_events(phrase, *span)?;
                let mut out = Vec::new();
                for event in events {
                    if !matches!(event.content, EventContent::Rest) {
                        let attrs = event.attributes.into_iter().map(Value::Attribute).collect();
                        out.push(Value::List(attrs));
                    }
                }
                Ok(Value::List(out))
            }
            (Self::MakePhrase, args, kwargs) => make_phrase(args, kwargs, *span),
            (Self::FilterTie, [phrase], []) => filter_tie(phrase, *span),
            (Self::FilterRepeat, [phrase], []) => filter_repeat(phrase, *span),
            (Self::MergeRests, [phrase], []) => merge_rests(phrase, *span),
            (Self::SplitVoices, [phrase], []) => split_voices(phrase, *span),
            (Self::DemixChords, [phrase, Value::Number(voice)], []) => {
                let idx = integer(*voice, "Voice index", *span)?;
                demix_chords(phrase, idx, *span)
            }
            (Self::MergeVoices, [Value::List(phrases)], []) => merge_voices(phrases, *span),
            (Self::UniquePitches, [target], kwargs) => {
                let by_pc = match kwargs {
                    [] => false,
                    [(k, Value::Boolean(b))] if k == "by_pitch_class" => *b,
                    _ => {
                        return Err(invalid(
                            "unique_pitches accepts optional by_pitch_class=bool",
                        ))
                    }
                };
                unique_pitches(target, by_pc, *span)
            }
            (Self::Augment, [target], []) => scale_durations(target, 2.0, *span),
            (Self::Augment, [target, Value::Number(factor)], []) => {
                scale_durations(target, *factor, *span)
            }
            (Self::Augment, [target], [(k, Value::Number(factor))]) if k == "factor" => {
                scale_durations(target, *factor, *span)
            }
            (Self::Diminish, [target], []) => scale_durations(target, 0.5, *span),
            (Self::Diminish, [target, Value::Number(factor)], [])
            | (Self::Diminish, [target], [(_, Value::Number(factor))])
                if kwargs.is_empty() || kwargs[0].0 == "factor" =>
            {
                if *factor <= 0.0 || !factor.is_finite() {
                    return Err(invalid("diminish factor must be a positive finite number"));
                }
                scale_durations(target, 1.0 / *factor, *span)
            }
            (Self::InvertRhythm, [phrase], []) => {
                invert_rhythm(phrase, Pitch::from_midi(60), *span)
            }
            (Self::InvertRhythm, [phrase, Value::Pitch(pitch)], []) => {
                invert_rhythm(phrase, *pitch, *span)
            }
            (Self::InvertRhythm, [phrase], [(k, Value::Pitch(pitch))]) if k == "pitch" => {
                invert_rhythm(phrase, *pitch, *span)
            }
            (Self::Subdivide, [phrase, Value::Number(divisor)], []) => {
                let divisor = integer(*divisor, "Subdivision divisor", *span)?;
                subdivide_phrase(phrase, divisor, *span)
            }
            (Self::Polyrhythm, [Value::List(patterns), Value::Duration(span_dur)], []) => {
                polyrhythm(patterns, *span_dur, *span)
            }
            (Self::MetricShift, [phrase, Value::Duration(offset)], []) => {
                metric_shift(phrase, *offset, *span)
            }
            (Self::RetrogradeRhythm, [phrase], []) => retrograde_rhythm(phrase, *span),
            (Self::RetrogradePitches, [phrase], []) => retrograde_pitches(phrase, *span),
            _ => Err(invalid("Invalid arguments for phrase function")),
        }
    }
}

pub(super) fn flatten_events(value: &Value, span: Span) -> Result<Vec<MusicalEvent>> {
    fn collect(
        value: &Value,
        out: &mut Vec<MusicalEvent>,
        base: Fraction,
        span: Span,
    ) -> Result<()> {
        match value {
            Value::MusicalEvent(event) => match &event.content {
                EventContent::Sequence(children) => {
                    let mut local = base;
                    for child in children {
                        collect(
                            &Value::MusicalEvent(child.clone()),
                            out,
                            (local + child.offset).checked(span)?,
                            span,
                        )?;
                        local = base;
                    }
                }
                _ => {
                    let mut cloned = event.clone();
                    cloned.offset = (base + event.offset).checked(span)?;
                    out.push(cloned);
                }
            },
            Value::List(items) => {
                for item in items {
                    collect(item, out, base, span)?;
                }
            }
            _ => {
                return Err(
                    ErrorSource::Type("Expected a timed musical event or phrase".into())
                        .with_span(span),
                )
            }
        }
        Ok(())
    }
    let mut out = Vec::new();
    collect(value, &mut out, Fraction::new(0, 1), span)?;
    let mut offset = Fraction::new(0, 1);
    for event in &mut out {
        event.offset = offset;
        offset = (offset + event.duration.fraction).checked(span)?;
    }
    Ok(out)
}

fn events_to_phrase(mut events: Vec<MusicalEvent>, span: Span) -> Result<Value> {
    let mut offset = Fraction::new(0, 1);
    for event in &mut events {
        event.offset = offset;
        offset = (offset + event.total_duration()).checked(span)?;
    }
    Ok(Value::List(
        events.into_iter().map(Value::MusicalEvent).collect(),
    ))
}

fn parse_dynamic_value(val: &Value, span: Span) -> Result<Option<Dynamic>> {
    match val {
        Value::Nil => Ok(None),
        Value::Dynamic(d) => Ok(Some(*d)),
        Value::String(s) => s
            .parse::<Dynamic>()
            .map(Some)
            .map_err(|e| e.with_span(span)),
        Value::Number(n) if n.fract() == 0.0 && (1.0..=127.0).contains(n) => {
            Ok(Some(Dynamic::Velocity(*n as u8)))
        }
        _ => Err(ErrorSource::Type(
            "Dynamics must be dynamic markings, strings, velocities (1..127), or nil".into(),
        )
        .with_span(span)),
    }
}

fn parse_attr_group(val: &Value, span: Span) -> Result<Vec<Attribute>> {
    let items = match val {
        Value::List(items) => items.as_slice(),
        Value::Nil => return Ok(Vec::new()),
        single => std::slice::from_ref(single),
    };
    let mut out = Vec::with_capacity(items.len());
    for item in items {
        let attr = match item {
            Value::Attribute(a) => a.clone(),
            Value::String(s) => s.parse::<Attribute>().map_err(|e| e.with_span(span))?,
            _ => {
                return Err(
                    ErrorSource::Type("Expected an articulation name".into()).with_span(span)
                )
            }
        };
        if !out.contains(&attr) {
            out.push(attr);
        }
    }
    Ok(out)
}

fn make_phrase(args: &[Value], kwargs: &[(String, Value)], span: Span) -> Result<Value> {
    let invalid = |msg: &str| ErrorSource::Argument(msg.into()).with_span(span);
    let (durations, pitches, mut dynamics, mut articulations) = match args {
        [Value::List(d), Value::List(p)] => (d.as_slice(), p.as_slice(), None, None),
        [Value::List(d), Value::List(p), Value::List(dyn_list)] => {
            (d.as_slice(), p.as_slice(), Some(dyn_list.as_slice()), None)
        }
        [Value::List(d), Value::List(p), Value::List(dyn_list), Value::List(attr_list)] => (
            d.as_slice(),
            p.as_slice(),
            Some(dyn_list.as_slice()),
            Some(attr_list.as_slice()),
        ),
        _ => {
            return Err(invalid(
                "Use make_phrase(durations, pitches, [dynamics], [articulations])",
            ))
        }
    };
    for (key, value) in kwargs {
        match (key.as_str(), value) {
            ("dynamics", Value::List(list)) if dynamics.is_none() => {
                dynamics = Some(list.as_slice())
            }
            ("articulations", Value::List(list)) if articulations.is_none() => {
                articulations = Some(list.as_slice())
            }
            _ => {
                return Err(invalid(
                    "make_phrase accepts optional dynamics=[...] and articulations=[...] lists",
                ))
            }
        }
    }
    let dynamics = dynamics.unwrap_or(&[]);
    let articulations = articulations.unwrap_or(&[]);
    if durations.is_empty() || pitches.is_empty() {
        return Err(invalid(
            "make_phrase requires non-empty durations and pitches",
        ));
    }
    let parsed_durs: Vec<_> = durations
        .iter()
        .map(|d| match d {
            Value::Duration(dur) if dur.fraction.numerator > 0 => Ok(*dur),
            _ => Err(
                ErrorSource::Type("Durations must be positive durations".into()).with_span(span),
            ),
        })
        .collect::<Result<_>>()?;
    let parsed_dyns: Vec<Option<Dynamic>> = dynamics
        .iter()
        .map(|d| parse_dynamic_value(d, span))
        .collect::<Result<_>>()?;
    let parsed_attrs: Vec<Vec<Attribute>> = articulations
        .iter()
        .map(|a| parse_attr_group(a, span))
        .collect::<Result<_>>()?;

    let total = parsed_durs.len().max(pitches.len());
    let mut events = Vec::with_capacity(total);
    let mut sounding_idx = 0usize;
    for i in 0..total {
        let dur = parsed_durs[i % parsed_durs.len()];
        let pitch_val = &pitches[i % pitches.len()];
        let mut event = match pitch_val {
            Value::Pitch(p) => MusicalEvent::note(*p, dur),
            Value::Chord(c) if !c.pitches.is_empty() => MusicalEvent::chord(c.clone(), dur),
            Value::Rest => MusicalEvent::rest(dur),
            _ => {
                return Err(ErrorSource::Type(
                    "make_phrase pitches must be pitches, nonempty chords, or ~ rests".into(),
                )
                .with_span(span))
            }
        };
        if !matches!(event.content, EventContent::Rest) {
            if !parsed_dyns.is_empty() {
                event.dynamic = parsed_dyns[sounding_idx % parsed_dyns.len()];
            }
            if !parsed_attrs.is_empty() {
                event.attributes = parsed_attrs[sounding_idx % parsed_attrs.len()].clone();
            }
            sounding_idx += 1;
        }
        events.push(event);
    }
    events_to_phrase(events, span)
}

fn same_sounding_content(a: &EventContent, b: &EventContent) -> bool {
    match (a, b) {
        (EventContent::Note(p1), EventContent::Note(p2)) => {
            p1.sounding_cents() == p2.sounding_cents()
        }
        (EventContent::Chord(c1), EventContent::Chord(c2)) => {
            if c1.pitches.len() != c2.pitches.len() {
                return false;
            }
            let mut s1: Vec<_> = c1.pitches.iter().map(Pitch::sounding_cents).collect();
            let mut s2: Vec<_> = c2.pitches.iter().map(Pitch::sounding_cents).collect();
            s1.sort_unstable();
            s2.sort_unstable();
            s1 == s2
        }
        _ => false,
    }
}

fn filter_tie(phrase: &Value, span: Span) -> Result<Value> {
    let events = flatten_events(phrase, span)?;
    let mut out: Vec<MusicalEvent> = Vec::with_capacity(events.len());
    for event in events {
        if let Some(prev) = out.last_mut() {
            if same_sounding_content(&prev.content, &event.content) {
                prev.duration.fraction =
                    (prev.duration.fraction + event.duration.fraction).checked(span)?;
                if event.attributes.contains(&Attribute::SlurEnd)
                    && !prev.attributes.contains(&Attribute::SlurEnd)
                {
                    prev.attributes.push(Attribute::SlurEnd);
                }
                mark_transformed(&mut prev.source, span);
                continue;
            }
        }
        out.push(event);
    }
    events_to_phrase(out, span)
}

fn filter_repeat(phrase: &Value, span: Span) -> Result<Value> {
    let events = flatten_events(phrase, span)?;
    let mut out: Vec<MusicalEvent> = Vec::with_capacity(events.len());
    let mut last_sounding: Option<EventContent> = None;
    for mut event in events {
        if matches!(event.content, EventContent::Rest) {
            last_sounding = None;
            out.push(event);
        } else if last_sounding
            .as_ref()
            .is_some_and(|prev| same_sounding_content(prev, &event.content))
        {
            let mut rest = MusicalEvent::rest(event.duration);
            rest.source = event.source;
            mark_transformed(&mut rest.source, span);
            out.push(rest);
        } else {
            last_sounding = Some(event.content.clone());
            mark_transformed(&mut event.source, span);
            out.push(event);
        }
    }
    events_to_phrase(out, span)
}

fn merge_rests(phrase: &Value, span: Span) -> Result<Value> {
    let events = flatten_events(phrase, span)?;
    let mut out: Vec<MusicalEvent> = Vec::with_capacity(events.len());
    for event in events {
        if matches!(event.content, EventContent::Rest) {
            if let Some(prev) = out.last_mut() {
                if matches!(prev.content, EventContent::Rest) {
                    prev.duration.fraction =
                        (prev.duration.fraction + event.duration.fraction).checked(span)?;
                    continue;
                }
            }
        }
        out.push(event);
    }
    events_to_phrase(out, span)
}

fn sorted_pitches(content: &EventContent) -> Vec<Pitch> {
    match content {
        EventContent::Note(p) => vec![*p],
        EventContent::Chord(c) => {
            let mut pitches = c.pitches.clone();
            pitches.sort_by_key(Pitch::sounding_cents);
            pitches
        }
        _ => Vec::new(),
    }
}

fn split_voices(phrase: &Value, span: Span) -> Result<Value> {
    let events = flatten_events(phrase, span)?;
    let max_voices = events
        .iter()
        .map(|e| match &e.content {
            EventContent::Note(_) => 1,
            EventContent::Chord(c) => c.pitches.len(),
            _ => 0,
        })
        .max()
        .unwrap_or(0)
        .max(1);
    let mut voices = vec![Vec::with_capacity(events.len()); max_voices];
    for event in &events {
        let pitches = sorted_pitches(&event.content);
        for (v, voice) in voices.iter_mut().enumerate() {
            let mut item = if let Some(&pitch) = pitches.get(v) {
                let mut note = MusicalEvent::note(pitch, event.duration);
                note.dynamic = event.dynamic;
                note.attributes = event.attributes.clone();
                note
            } else {
                MusicalEvent::rest(event.duration)
            };
            item.source = event.source.clone();
            mark_transformed(&mut item.source, span);
            voice.push(item);
        }
    }
    let result = voices
        .into_iter()
        .map(|voice| events_to_phrase(voice, span))
        .collect::<Result<Vec<_>>>()?;
    Ok(Value::List(result))
}

fn demix_chords(phrase: &Value, voice_index: i32, span: Span) -> Result<Value> {
    let events = flatten_events(phrase, span)?;
    let mut out = Vec::with_capacity(events.len());
    for event in events {
        let pitches = sorted_pitches(&event.content);
        let picked = if pitches.is_empty() {
            None
        } else if voice_index >= 0 {
            pitches.get(voice_index as usize).copied()
        } else {
            let from_top = (-voice_index) as usize;
            pitches.len().checked_sub(from_top).map(|idx| pitches[idx])
        };
        let mut item = match picked {
            Some(pitch) => {
                let mut note = MusicalEvent::note(pitch, event.duration);
                note.dynamic = event.dynamic;
                note.attributes = event.attributes.clone();
                note
            }
            None => MusicalEvent::rest(event.duration),
        };
        item.source = event.source;
        mark_transformed(&mut item.source, span);
        out.push(item);
    }
    events_to_phrase(out, span)
}

fn merge_voices(phrases: &[Value], span: Span) -> Result<Value> {
    if phrases.is_empty() {
        return Ok(Value::List(Vec::new()));
    }
    let mut voice_events = Vec::with_capacity(phrases.len());
    let mut grid = BTreeSet::new();
    grid.insert(Fraction::new(0, 1));
    let mut max_end = Fraction::new(0, 1);

    for phrase in phrases {
        let events = flatten_events(phrase, span)?;
        let mut cursor = Fraction::new(0, 1);
        let mut timed = Vec::with_capacity(events.len());
        for ev in events {
            let start = cursor;
            let end = (cursor + ev.duration.fraction).checked(span)?;
            grid.insert(start);
            grid.insert(end);
            if end > max_end {
                max_end = end;
            }
            timed.push((start, end, ev));
            cursor = end;
        }
        voice_events.push(timed);
    }

    let boundaries: Vec<Fraction> = grid.into_iter().collect();
    let mut merged = Vec::new();
    for pair in boundaries.windows(2) {
        let (seg_start, seg_end) = (pair[0], pair[1]);
        let seg_dur = crate::core::Duration {
            fraction: (seg_end - seg_start).checked(span)?,
        };
        let mut pitches = Vec::new();
        let mut dyn_val = None;
        let mut attrs = Vec::new();
        for voice in &voice_events {
            for (s, e, ev) in voice {
                if *s <= seg_start && seg_end <= *e {
                    if *s == seg_start {
                        dyn_val = dyn_val.or(ev.dynamic);
                        for a in &ev.attributes {
                            if !attrs.contains(a) {
                                attrs.push(a.clone());
                            }
                        }
                    }
                    match &ev.content {
                        EventContent::Note(p) => pitches.push(*p),
                        EventContent::Chord(c) => pitches.extend(&c.pitches),
                        _ => {}
                    }
                    break;
                }
            }
        }
        let mut event = if pitches.is_empty() {
            MusicalEvent::rest(seg_dur)
        } else if pitches.len() == 1 {
            MusicalEvent::note(pitches[0], seg_dur)
        } else {
            MusicalEvent::chord(Chord { pitches }, seg_dur)
        };
        event.dynamic = dyn_val;
        event.attributes = attrs;
        merged.push(event);
    }
    events_to_phrase(merged, span)
}

fn unique_pitches(target: &Value, by_pc: bool, span: Span) -> Result<Value> {
    let dedup = |pitches: &[Pitch]| -> Vec<Pitch> {
        let mut seen_cents = Vec::new();
        let mut seen_pcs = Vec::new();
        let mut out = Vec::new();
        for &p in pitches {
            if by_pc {
                if !seen_pcs.contains(&p.pitch_class.0) {
                    seen_pcs.push(p.pitch_class.0);
                    out.push(p);
                }
            } else if !seen_cents.contains(&p.sounding_cents()) {
                seen_cents.push(p.sounding_cents());
                out.push(p);
            }
        }
        out
    };
    match target {
        Value::Chord(c) => Ok(Value::Chord(Chord {
            pitches: dedup(&c.pitches),
        })),
        Value::List(items) => {
            let pitches: Vec<Pitch> = items
                .iter()
                .map(|v| match v {
                    Value::Pitch(p) => Ok(*p),
                    _ => Err(
                        ErrorSource::Type("unique_pitches list must contain pitches".into())
                            .with_span(span),
                    ),
                })
                .collect::<Result<_>>()?;
            Ok(Value::List(
                dedup(&pitches).into_iter().map(Value::Pitch).collect(),
            ))
        }
        _ => Err(
            ErrorSource::Type("unique_pitches expects a chord or list of pitches".into())
                .with_span(span),
        ),
    }
}

fn scale_durations(target: &Value, factor_f64: f64, span: Span) -> Result<Value> {
    if !factor_f64.is_finite() || factor_f64 <= 0.0 {
        return Err(ErrorSource::Argument(
            "Scaling factor must be a positive finite number".into(),
        )
        .with_span(span));
    }
    let factor = Fraction::from_decimal(factor_f64, span)?;
    fn scale_event(event: &mut MusicalEvent, factor: Fraction, span: Span) -> Result<()> {
        event.duration.fraction = (event.duration.fraction * factor).checked(span)?;
        event.offset = (event.offset * factor).checked(span)?;
        mark_transformed(&mut event.source, span);
        if let EventContent::Sequence(children) = &mut event.content {
            for child in children {
                scale_event(child, factor, span)?;
            }
        }
        Ok(())
    }
    match target {
        Value::Duration(d) => Ok(Value::Duration(crate::core::Duration {
            fraction: (d.fraction * factor).checked(span)?,
        })),
        Value::MusicalEvent(e) => {
            let mut ev = e.clone();
            scale_event(&mut ev, factor, span)?;
            Ok(Value::MusicalEvent(ev))
        }
        Value::List(items) => {
            let mut out = items.clone();
            for item in &mut out {
                *item = scale_durations(item, factor_f64, span)?;
            }
            recalculate_phrase_offsets_if_events(&mut out, span)?;
            Ok(Value::List(out))
        }
        _ => Err(ErrorSource::Type(
            "augment/diminish expect a duration, musical event, or timed phrase".into(),
        )
        .with_span(span)),
    }
}

fn invert_rhythm(phrase: &Value, default_pitch: Pitch, span: Span) -> Result<Value> {
    let events = flatten_events(phrase, span)?;
    let mut out = Vec::with_capacity(events.len());
    for mut event in events {
        match event.content {
            EventContent::Rest => {
                event.content = EventContent::Note(default_pitch);
            }
            EventContent::Note(_) | EventContent::Chord(_) => {
                event.content = EventContent::Rest;
                event.dynamic = None;
                event.attributes.clear();
            }
            EventContent::Sequence(_) => {}
        }
        mark_transformed(&mut event.source, span);
        out.push(event);
    }
    events_to_phrase(out, span)
}

fn subdivide_phrase(phrase: &Value, divisor: i32, span: Span) -> Result<Value> {
    if !(1..=32).contains(&divisor) {
        return Err(
            ErrorSource::Argument("Subdivision divisor must be between 1 and 32".into())
                .with_span(span),
        );
    }
    let events = flatten_events(phrase, span)?;
    let div = Fraction::new(divisor as u32, 1);
    let mut out = Vec::new();
    for event in events {
        if matches!(event.content, EventContent::Rest) {
            out.push(event);
            continue;
        }
        let sub_dur = crate::core::Duration {
            fraction: (event.duration.fraction / div).checked(span)?,
        };
        for i in 0..divisor {
            let mut sub = MusicalEvent {
                duration: sub_dur,
                content: event.content.clone(),
                dynamic: event.dynamic,
                attributes: if i == 0 {
                    event.attributes.clone()
                } else {
                    Vec::new()
                },
                offset: Fraction::new(0, 1),
                source: event.source.clone(),
                anchor: if i == 0 { event.anchor.clone() } else { None },
            };
            mark_transformed(&mut sub.source, span);
            out.push(sub);
        }
    }
    events_to_phrase(out, span)
}

fn polyrhythm(patterns: &[Value], total_span: crate::core::Duration, span: Span) -> Result<Value> {
    if total_span.fraction.numerator == 0 {
        return Err(
            ErrorSource::Argument("Polyrhythm span must be positive".into()).with_span(span),
        );
    }
    let normalize_one = |items: &[Value]| -> Result<Value> {
        if items.is_empty() {
            return Err(
                ErrorSource::Argument("Polyrhythm pattern cannot be empty".into()).with_span(span),
            );
        }
        let mut weights = Vec::with_capacity(items.len());
        let mut sum = Fraction::new(0, 1);
        for item in items {
            let w = match item {
                Value::Duration(d) if d.fraction.numerator > 0 => d.fraction,
                Value::Number(n) if n.is_finite() && *n > 0.0 => Fraction::from_decimal(*n, span)?,
                _ => {
                    return Err(ErrorSource::Type(
                        "Polyrhythm proportions must be positive numbers or durations".into(),
                    )
                    .with_span(span))
                }
            };
            sum = (sum + w).checked(span)?;
            weights.push(w);
        }
        let durs = weights
            .into_iter()
            .map(|w| {
                let scaled = ((w / sum) * total_span.fraction).checked(span)?;
                Ok(Value::Duration(crate::core::Duration { fraction: scaled }))
            })
            .collect::<Result<Vec<_>>>()?;
        Ok(Value::List(durs))
    };

    if patterns.iter().all(|v| matches!(v, Value::List(_))) && !patterns.is_empty() {
        let out = patterns
            .iter()
            .map(|p| {
                let Value::List(inner) = p else {
                    unreachable!()
                };
                normalize_one(inner)
            })
            .collect::<Result<Vec<_>>>()?;
        Ok(Value::List(out))
    } else {
        normalize_one(patterns)
    }
}

fn metric_shift(phrase: &Value, offset: crate::core::Duration, span: Span) -> Result<Value> {
    let mut events = flatten_events(phrase, span)?;
    if offset.fraction.numerator > 0 {
        events.insert(0, MusicalEvent::rest(offset));
    }
    events_to_phrase(events, span)
}

fn retrograde_rhythm(phrase: &Value, span: Span) -> Result<Value> {
    let events = flatten_events(phrase, span)?;
    let mut sounding_slots: Vec<MusicalEvent> = events
        .iter()
        .filter(|e| !matches!(e.content, EventContent::Rest))
        .cloned()
        .collect();
    let mut sounding_iter = sounding_slots.drain(..);
    let mut out = Vec::with_capacity(events.len());
    for rev in events.iter().rev() {
        if matches!(rev.content, EventContent::Rest) {
            out.push(MusicalEvent::rest(rev.duration));
        } else {
            let mut ev = sounding_iter.next().expect("matching sounding count");
            ev.duration = rev.duration;
            mark_transformed(&mut ev.source, span);
            out.push(ev);
        }
    }
    events_to_phrase(out, span)
}

fn retrograde_pitches(phrase: &Value, span: Span) -> Result<Value> {
    let events = flatten_events(phrase, span)?;
    let mut contents: Vec<EventContent> = events
        .iter()
        .filter(|e| !matches!(e.content, EventContent::Rest))
        .map(|e| e.content.clone())
        .collect();
    contents.reverse();
    let mut content_iter = contents.into_iter();
    let mut out = Vec::with_capacity(events.len());
    for mut event in events {
        if !matches!(event.content, EventContent::Rest) {
            event.content = content_iter.next().expect("matching sounding count");
            mark_transformed(&mut event.source, span);
        }
        out.push(event);
    }
    events_to_phrase(out, span)
}
