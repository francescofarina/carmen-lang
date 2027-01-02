//! Builtin functions for the Carmen interpreter.
//!
//! This module provides the core library of musical analysis and transformation
//! functions available to Carmen programs. Functions include pitch operations,
//! set theory analysis, transposition, inversion, and other music-theoretical
//! computations.

use super::{semitone_count, Value};
use crate::common::fraction::Fraction;
use crate::core::traits::{Invert as CoreInvert, Transpose as CoreTranspose};
use crate::core::*;
use crate::errors::{AddSpan, ErrorSource, Result, Span};
use crate::interpreter::arg_extraction::*;
use crate::{extract_args, extract_two};

mod catalog;
mod composition;
mod counterpoint;
mod functional;
mod generators;
mod grid;
mod harmonize;
mod materials;
mod orchestration;
mod phrases;
mod ranked_paths;
mod score_grid;
mod sequence;
mod set_theory;
mod spectral;
mod stochastic;
mod study;
mod tonality;
mod voicing;

/// Trait defining the interface for builtin functions.
///
/// All builtin functions must implement this trait to be callable from Carmen code.
/// The trait provides a uniform interface for function dispatch and error handling.
pub trait BuiltinFunction {
    /// Returns the function's name.
    fn name(&self) -> &'static str;

    /// Executes the function with the given arguments.
    ///
    /// # Arguments
    /// * `args` - Positional arguments passed to the function
    /// * `kwargs` - Named arguments (keyword arguments) passed to the function
    /// * `span` - Source location for error reporting
    ///
    /// # Returns
    /// The result of the function execution as a `Value`
    ///
    /// # Errors
    /// Returns an error if argument validation fails or the operation cannot be completed
    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value>;
}

/// Calculates the interval in semitones between two pitches.
///
/// # Arguments
/// * `pitch1` - First pitch
/// * `pitch2` - Second pitch
/// * `ordered` (optional) - If `true`, returns signed interval; if `false`, returns absolute interval
pub struct PitchInterval;
impl BuiltinFunction for PitchInterval {
    fn name(&self) -> &'static str {
        "pitch_interval"
    }

    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        check_interval_pair(args, *span)?;
        let (p1, p2) = extract_two!(args, span, Pitch);
        let ordered = ordered_argument(kwargs, *span)?;
        let cents = p2.sounding_cents() - p1.sounding_cents();
        Ok(Value::Number(
            f64::from(if ordered { cents } else { cents.abs() }) / 100.0,
        ))
    }
}

/// Calculates the interval in semitones between two pitch classes.
///
/// # Arguments
/// * `pc1` - First pitch class (0-11)
/// * `pc2` - Second pitch class (0-11)
/// * `ordered` (optional) - If `true`, returns signed interval; if `false`, returns absolute interval
pub struct PitchClassInterval;
impl BuiltinFunction for PitchClassInterval {
    fn name(&self) -> &'static str {
        "pitch_class_interval"
    }

    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        check_interval_pair(args, *span)?;
        let (pc1, pc2) = extract_two!(args, span, PitchClass);
        let ordered = ordered_argument(kwargs, *span)?;
        let interval = crate::core::pitch_class_interval(&pc1, &pc2, ordered);
        Ok(Value::Number(interval as f64))
    }
}

fn check_interval_pair(args: &[Value], span: Span) -> Result<()> {
    let count = match args {
        [Value::Tuple(values)] => values.len(),
        [Value::Chord(chord)] => chord.pitches.len(),
        args => args.len(),
    };
    if count != 2 {
        return Err(
            ErrorSource::Argument("Expected exactly two pitches or pitch classes".into())
                .with_span(span),
        );
    }
    Ok(())
}

fn ordered_argument(kwargs: &[(String, Value)], span: Span) -> Result<bool> {
    match kwargs {
        [] => Ok(false),
        [(name, Value::Boolean(ordered))] if name == "ordered" => Ok(*ordered),
        _ => Err(
            ErrorSource::Argument("Expected a single boolean 'ordered' argument".into())
                .with_span(span),
        ),
    }
}

/// Transposes musical objects by a specified number of semitones.
///
/// This function can transpose pitches, pitch classes, pitch class sets, chords,
/// musical events, and lists of musical objects.
///
/// # Arguments
/// * `object` - The musical object to transpose
/// * `semitones` - Number of semitones to transpose (positive = up, negative = down)
pub struct Transpose;
impl BuiltinFunction for Transpose {
    fn name(&self) -> &'static str {
        "transpose"
    }

    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        let args = match args {
            [Value::Tuple(values)] => values.as_slice(),
            args => args,
        };
        let ([object, Value::Number(semitones)], []) = (args, kwargs) else {
            return Err(ErrorSource::Argument(
                "transpose needs a musical object and a signed 32-bit integer".into(),
            )
            .with_span(*span));
        };
        transpose_value(object, semitone_count(*semitones, *span)?, *span)
    }
}

fn transpose_value(object: &Value, semitones: i32, span: Span) -> Result<Value> {
    match object {
        Value::Pitch(p) => Ok(Value::Pitch(p.transpose(semitones))),
        Value::PitchClass(pc) => Ok(Value::PitchClass(pc.transpose(semitones))),
        Value::PitchClassSet(pcs) => Ok(Value::PitchClassSet(pcs.transpose(semitones))),
        Value::Chord(chord) => Ok(Value::Chord(chord.transpose(semitones))),
        Value::MusicalEvent(event) => {
            Ok(Value::MusicalEvent(event.transposed(semitones, Some(span))))
        }
        Value::Rest => Ok(Value::Rest),
        Value::Scoped { changes, value } => Ok(Value::Scoped {
            changes: changes.clone(),
            value: Box::new(transpose_value(value, semitones, span)?),
        }),
        Value::List(events) | Value::Tuple(events) => {
            let events = events
                .iter()
                .map(|event| transpose_value(event, semitones, span))
                .collect::<Result<_>>()?;
            Ok(if matches!(object, Value::Tuple(_)) {
                Value::Tuple(events)
            } else {
                Value::List(events)
            })
        }
        _ => Err(ErrorSource::Type("Cannot transpose this type".into()).with_span(span)),
    }
}

/// Reorders sounding pitch groups without moving their rhythmic slots.
pub struct ShufflePitches;
impl BuiltinFunction for ShufflePitches {
    fn name(&self) -> &'static str {
        "shuffle_pitches"
    }

    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        let ([phrase, Value::Number(seed)], []) = (args, kwargs) else {
            return Err(ErrorSource::Argument(
                "shuffle_pitches needs a timed phrase and a signed 32-bit integer seed".into(),
            )
            .with_span(*span));
        };
        let mut state = seed_state(*seed, *span)?;
        let mut output = phrase.clone();
        let slots = phrase_pitch_slots(&mut output, self.name(), *span)?;
        let mut pitches: Vec<_> = slots
            .iter()
            .map(|(content, source)| ((*content).clone(), source.as_deref().copied()))
            .collect();
        for i in (1..pitches.len()).rev() {
            let choice = sample_below(&mut state, (i + 1) as u64) as usize;
            pitches.swap(i, choice);
        }
        for ((slot, origin), (pitch, source)) in slots.into_iter().zip(pitches) {
            *slot = pitch;
            *origin = source.map(Box::new);
            mark_transformed(origin, *span);
        }
        Ok(output)
    }
}

struct WithGrace;
impl BuiltinFunction for WithGrace {
    fn name(&self) -> &'static str {
        "with_grace"
    }

    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        let invalid = || {
            ErrorSource::Argument(
            "Use with_grace(timed note or chord, timed grace note, slashed = true). Give the grace a standard note value with up to three dots.".into(),
        ).with_span(*span)
        };
        let [Value::MusicalEvent(main), Value::MusicalEvent(grace)] = args else {
            return Err(invalid());
        };
        let EventContent::Note(pitch) = grace.content else {
            return Err(invalid());
        };
        let slashed = match kwargs {
            [] => false,
            [(name, Value::Boolean(slashed))] if name == "slashed" => *slashed,
            _ => return Err(invalid()),
        };
        if !matches!(main.content, EventContent::Note(_) | EventContent::Chord(_))
            || crate::core::grace_spelling(grace.duration).is_none()
        {
            return Err(invalid());
        }
        let mut main = main.clone();
        main.add_attribute(Attribute::Grace {
            pitch,
            duration: grace.duration,
            slashed,
        });
        Ok(Value::MusicalEvent(main))
    }
}

/// Identifies a specific written occurrence for a pitch correction.
struct Anchor;
impl BuiltinFunction for Anchor {
    fn name(&self) -> &'static str {
        "anchor"
    }

    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        if let ([Value::MusicalEvent(event), Value::String(label)], []) = (args, kwargs) {
            if matches!(
                event.content,
                EventContent::Note(_) | EventContent::Chord(_)
            ) && !label.trim().is_empty()
            {
                let mut event = event.clone();
                event.anchor = Some(label.trim().into());
                return Ok(Value::MusicalEvent(event));
            }
        }
        Err(ErrorSource::Argument(
            "anchor needs one timed note or chord and a nonempty name".into(),
        )
        .with_span(*span))
    }
}

/// Fits a new pitch group to each sounding slot without changing the rhythm.
pub struct WithPitches;
impl BuiltinFunction for WithPitches {
    fn name(&self) -> &'static str {
        "with_pitches"
    }

    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        let ([phrase, Value::List(pitches)], []) = (args, kwargs) else {
            return Err(ErrorSource::Argument(
                "with_pitches needs a timed phrase and a list of pitches or chords".into(),
            )
            .with_span(*span));
        };
        let mut output = phrase.clone();
        let slots = phrase_pitch_slots(&mut output, self.name(), *span)?;
        if slots.len() != pitches.len() {
            return Err(ErrorSource::Argument(format!(
                "with_pitches needs {} pitch groups, received {}",
                slots.len(),
                pitches.len()
            ))
            .with_span(*span));
        }
        for (index, ((slot, source), pitch)) in slots.into_iter().zip(pitches).enumerate() {
            *slot = match pitch {
                Value::Pitch(note) => EventContent::Note(*note),
                Value::Chord(chord) if !chord.pitches.is_empty() => {
                    EventContent::Chord(chord.clone())
                }
                _ => {
                    return Err(ErrorSource::Type(format!(
                        "with_pitches group {} must be a pitch with an octave or a nonempty chord",
                        index + 1
                    ))
                    .with_span(*span));
                }
            };
            mark_transformed(source, *span);
        }
        Ok(output)
    }
}

type PitchSlot<'a> = (&'a mut EventContent, &'a mut Option<Box<NoteSource>>);

fn phrase_pitch_slots<'a>(
    phrase: &'a mut Value,
    name: &str,
    span: Span,
) -> Result<Vec<PitchSlot<'a>>> {
    fn collect<'a>(
        value: &'a mut Value,
        slots: &mut Vec<PitchSlot<'a>>,
        name: &str,
        span: Span,
    ) -> Result<()> {
        match value {
            Value::MusicalEvent(event) => pitch_slots(event, slots),
            Value::Scoped { value, .. } => collect(value, slots, name, span)?,
            Value::List(items) => {
                for item in items {
                    collect(item, slots, name, span)?;
                }
            }
            _ => {
                return Err(
                    ErrorSource::Type(format!("{name} needs a timed phrase")).with_span(span)
                )
            }
        }
        Ok(())
    }
    let mut slots = Vec::new();
    collect(phrase, &mut slots, name, span)?;
    Ok(slots)
}

/// Creates an exact duration, including fractions outside the literal syntax.
struct ExactDuration;
impl BuiltinFunction for ExactDuration {
    fn name(&self) -> &'static str {
        "duration"
    }

    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        if let ([Value::Number(n), Value::Number(d)], []) = (args, kwargs) {
            let valid = |n: f64| n.fract() == 0.0 && (1.0..=f64::from(u32::MAX)).contains(&n);
            if valid(*n) && valid(*d) {
                return Ok(Value::Duration(Duration::from_fraction(
                    *n as u32, *d as u32,
                )));
            }
        }
        Err(ErrorSource::Argument(
            "duration needs a positive integer numerator and denominator".into(),
        )
        .with_span(*span))
    }
}

/// Replaces the written dynamics of a phrase, one marking per note or chord.
pub struct WithDynamics;
impl BuiltinFunction for WithDynamics {
    fn name(&self) -> &'static str {
        "with_dynamics"
    }

    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        let ([phrase, Value::List(markings)], []) = (args, kwargs) else {
            return Err(ErrorSource::Argument(
                "with_dynamics needs a timed phrase and a list of dynamic markings".into(),
            )
            .with_span(*span));
        };
        let dynamics = markings
            .iter()
            .map(|marking| phrases::parse_dynamic_value(marking, *span))
            .collect::<Result<Vec<_>>>()?;
        let mut dynamics = dynamics.into_iter();
        let mut output = phrase.clone();
        let count_error = || {
            ErrorSource::Argument("with_dynamics needs one marking per note or chord".into())
                .with_span(*span)
        };
        visit_timed_events(&mut output, self.name(), *span, &mut |event| {
            replace_dynamics(event, &mut dynamics, *span)
                .then_some(())
                .ok_or_else(count_error)
        })?;
        if dynamics.next().is_some() {
            return Err(count_error());
        }
        Ok(output)
    }
}

fn visit_timed_events(
    value: &mut Value,
    name: &str,
    span: Span,
    visit: &mut impl FnMut(&mut MusicalEvent) -> Result<()>,
) -> Result<()> {
    match value {
        Value::MusicalEvent(event) => visit(event),
        Value::Scoped { value, .. } => visit_timed_events(value, name, span, visit),
        Value::List(items) => items
            .iter_mut()
            .try_for_each(|value| visit_timed_events(value, name, span, visit)),
        _ => Err(ErrorSource::Type(format!("{name} needs a timed phrase")).with_span(span)),
    }
}

fn replace_dynamics(
    event: &mut MusicalEvent,
    dynamics: &mut impl Iterator<Item = Option<Dynamic>>,
    span: Span,
) -> bool {
    event.dynamic = match &mut event.content {
        EventContent::Sequence(events) => {
            if !events
                .iter_mut()
                .all(|event| replace_dynamics(event, dynamics, span))
            {
                return false;
            }
            None
        }
        EventContent::Rest => None,
        EventContent::Note(_) | EventContent::Chord(_) => {
            let Some(dynamic) = dynamics.next() else {
                return false;
            };
            if let Some(source) = &mut event.source {
                source.transformation = Some(span);
                source.occurrence = None;
            }
            dynamic
        }
    };
    true
}

struct WithArticulations;
impl BuiltinFunction for WithArticulations {
    fn name(&self) -> &'static str {
        "with_articulations"
    }

    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        let invalid = |message: &str| ErrorSource::Argument(message.into()).with_span(*span);
        let ([phrase, Value::List(groups)], []) = (args, kwargs) else {
            return Err(invalid(
                "with_articulations needs a timed phrase and a list of articulation groups",
            ));
        };
        let mut groups = groups.iter();
        let mut output = phrase.clone();
        replace_articulations(&mut output, &mut groups, *span)?;
        if groups.next().is_some() {
            return Err(invalid(
                "with_articulations needs one group per note or chord",
            ));
        }
        Ok(output)
    }
}

fn replace_articulations(
    value: &mut Value,
    groups: &mut std::slice::Iter<'_, Value>,
    span: Span,
) -> Result<()> {
    fn replace(
        event: &mut MusicalEvent,
        groups: &mut std::slice::Iter<'_, Value>,
        span: Span,
    ) -> Result<()> {
        let slur =
            |attribute: &Attribute| matches!(attribute, Attribute::SlurStart | Attribute::SlurEnd);
        match &mut event.content {
            EventContent::Sequence(children) => {
                event.attributes.retain(slur);
                for child in children {
                    replace(child, groups, span)?;
                }
            }
            EventContent::Rest => {}
            EventContent::Note(_) | EventContent::Chord(_) => {
                let group = groups.next().ok_or_else(|| {
                    ErrorSource::Argument(
                        "with_articulations needs one group per note or chord".into(),
                    )
                    .with_span(span)
                })?;
                let values = match group {
                    Value::List(values) => values,
                    value => std::slice::from_ref(value),
                };
                event.attributes.retain(slur);
                for value in values {
                    let attribute = match value {
                        Value::Attribute(attribute) => attribute.clone(),
                        Value::String(name) => name
                            .parse::<Attribute>()
                            .map_err(|error| error.with_span(span))?,
                        _ => {
                            return Err(ErrorSource::Type("Expected an articulation name".into())
                                .with_span(span))
                        }
                    };
                    if slur(&attribute) {
                        return Err(ErrorSource::Argument(
                            "Keep slur endpoints on the written phrase".into(),
                        )
                        .with_span(span));
                    }
                    if !event.attributes.contains(&attribute) {
                        event.attributes.push(attribute);
                    }
                }
                mark_transformed(&mut event.source, span);
            }
        }
        Ok(())
    }

    visit_timed_events(value, "with_articulations", span, &mut |event| {
        replace(event, groups, span)
    })
}

/// Applies one exact duration per note, chord, or rest in a phrase.
pub struct WithRhythm;
impl BuiltinFunction for WithRhythm {
    fn name(&self) -> &'static str {
        "with_rhythm"
    }

    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        let ([phrase, Value::List(values)], []) = (args, kwargs) else {
            return Err(ErrorSource::Argument(
                "with_rhythm needs a timed phrase and a list of durations".into(),
            )
            .with_span(*span));
        };
        let mut durations = values.iter();
        let mut output = phrase.clone();
        let mut cursor = Fraction::new(0, 1);
        retime_phrase(&mut output, &mut durations, &mut cursor, *span)?;
        if durations.next().is_some() {
            return Err(ErrorSource::Argument(
                "with_rhythm needs one duration per note, chord, or rest".into(),
            )
            .with_span(*span));
        }
        Ok(output)
    }
}

fn retime_phrase(
    phrase: &mut Value,
    durations: &mut std::slice::Iter<'_, Value>,
    cursor: &mut Fraction,
    span: Span,
) -> Result<()> {
    match phrase {
        Value::MusicalEvent(event) => {
            event.offset = *cursor;
            *cursor = (*cursor + retime(event, durations, span)?).checked(span)?;
        }
        Value::List(items) => {
            for item in items {
                retime_phrase(item, durations, cursor, span)?;
            }
        }
        Value::Scoped { value, changes } => {
            let start = *cursor;
            let old = super::value_duration(value, span)?;
            retime_phrase(value, durations, cursor, span)?;
            for change in changes {
                match &mut change.value {
                    MetadataValue::Automation(gesture) => {
                        gesture.retime((*cursor - start).checked(span)?, span)?;
                    }
                    MetadataValue::TargetHairpin(target) if target.duration == old => {
                        target.duration = (*cursor - start).checked(span)?;
                    }
                    MetadataValue::Hairpin(from, to, _) | MetadataValue::Ottava(from, to, _)
                        if from.numerator == 0
                            && *to == old
                            && change.time_offset.numerator == 0 =>
                    {
                        *to = (*cursor - start).checked(span)?;
                    }
                    _ => {
                        return Err(ErrorSource::Music(
                            "Only whole-phrase gestures can follow a rhythm change.".into(),
                        )
                        .with_span(span))
                    }
                }
            }
        }
        _ => {
            return Err(ErrorSource::Type("with_rhythm needs a timed phrase".into()).with_span(span))
        }
    }
    Ok(())
}

fn retime(
    event: &mut MusicalEvent,
    durations: &mut std::slice::Iter<'_, Value>,
    span: Span,
) -> Result<crate::common::fraction::Fraction> {
    use crate::common::fraction::Fraction;
    let length = match &mut event.content {
        EventContent::Sequence(events) => {
            let mut time = Fraction::new(0, 1);
            for child in events {
                child.offset = time;
                time = (time + retime(child, durations, span)?).checked(span)?;
            }
            time
        }
        _ => match durations.next() {
            Some(Value::Duration(duration)) if duration.fraction.numerator > 0 => {
                duration.fraction.checked(span)?
            }
            Some(_) => {
                return Err(ErrorSource::Type(
                    "with_rhythm needs positive durations such as 1/8".into(),
                )
                .with_span(span))
            }
            None => {
                return Err(ErrorSource::Argument(
                    "with_rhythm needs one duration per note, chord, or rest".into(),
                )
                .with_span(span))
            }
        },
    };
    event.duration.fraction = length;
    if let Some(source) = &mut event.source {
        source.transformation = Some(span);
        source.occurrence = None;
    }
    Ok(length)
}

fn pitch_slots<'a>(event: &'a mut MusicalEvent, slots: &mut Vec<PitchSlot<'a>>) {
    match &mut event.content {
        EventContent::Sequence(events) => {
            for event in events {
                pitch_slots(event, slots);
            }
        }
        content @ (EventContent::Note(_) | EventContent::Chord(_)) => {
            slots.push((content, &mut event.source));
        }
        EventContent::Rest => {}
    }
}

fn mark_transformed(source: &mut Option<Box<NoteSource>>, span: Span) {
    if let Some(source) = source {
        source.transformation = Some(span);
        source.occurrence = None;
    }
}

fn seed_state(seed: f64, span: Span) -> Result<u64> {
    let seed = sequence::integer(seed, "Seed", span)?;
    Ok(u64::from(seed as u32))
}

fn sample_below(state: &mut u64, bound: u64) -> u64 {
    let threshold = bound.wrapping_neg() % bound;
    loop {
        let word = shuffle_word(state);
        if word >= threshold {
            return word % bound;
        }
    }
}

// SplitMix64 with an explicit word size keeps saved scores reproducible.
fn shuffle_word(state: &mut u64) -> u64 {
    *state = state.wrapping_add(0x9e3779b97f4a7c15);
    let word = (*state ^ (*state >> 30)).wrapping_mul(0xbf58476d1ce4e5b9);
    let word = (word ^ (word >> 27)).wrapping_mul(0x94d049bb133111eb);
    word ^ (word >> 31)
}

fn next_unit_f64(state: &mut u64) -> f64 {
    ((shuffle_word(state) >> 11) as f64) / ((1u64 << 53) as f64)
}

/// Inverts musical objects around a specified axis pitch class.
///
/// Inversion reflects pitches or pitch classes around an axis, preserving
/// interval relationships but reversing their direction.
///
/// # Arguments
/// * `object` - The musical object to invert
/// * `axis` - The pitch class to use as the inversion axis
pub struct Invert;
impl BuiltinFunction for Invert {
    fn name(&self) -> &'static str {
        "invert"
    }

    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        let values = extract_mixed_args(args, span)?;

        if values.len() != 2 || !kwargs.is_empty() {
            return Err(ErrorSource::Argument(
                "invert requires 2 positional arguments".to_string(),
            )
            .with_span(*span));
        }

        // Try to extract axis as PitchClass first, then as Pitch
        if let Some(axis_pc) = <Value as ValueExtractor<PitchClass>>::extract(&values[1]) {
            // Chromatic inversion around pitch class axis
            match &values[0] {
                Value::Number(n) => {
                    if *n >= 0.0 && *n <= 11.0 && n.fract() == 0.0 {
                        let pc = PitchClass::new(*n as u8);
                        let inverted = pc.invert(&axis_pc);
                        Ok(Value::Number(inverted.0 as f64))
                    } else {
                        Err(ErrorSource::Type(
                            "Number must be integer 0-11 for pitch class inversion".to_string(),
                        )
                        .with_span(*span))
                    }
                }
                Value::PitchClass(pc) => Ok(Value::PitchClass(pc.invert(&axis_pc))),
                Value::PitchClassSet(pcs) => Ok(Value::PitchClassSet(pcs.invert(&axis_pc))),
                Value::Pitch(p) => Ok(Value::Pitch(p.invert(&axis_pc))),
                phrase => invert_phrase(phrase, &axis_pc, *span),
            }
        } else if let Some(axis_pitch) = <Value as ValueExtractor<Pitch>>::extract(&values[1]) {
            // Pitch inversion around specific pitch axis
            match &values[0] {
                Value::Pitch(p) => Ok(Value::Pitch(p.invert(&axis_pitch))),
                phrase @ (Value::Chord(_)
                | Value::List(_)
                | Value::MusicalEvent(_)
                | Value::Rest) => invert_phrase(phrase, &axis_pitch, *span),
                _ => Err(ErrorSource::Type(
                    "When using a pitch as axis, can only invert pitches, chords, or timed phrases"
                        .to_string(),
                )
                .with_span(*span)),
            }
        } else {
            Err(
                ErrorSource::Argument("Second argument must be a pitch class or pitch".to_string())
                    .with_span(*span),
            )
        }
    }
}

fn invert_phrase<A>(phrase: &Value, axis: &A, span: Span) -> Result<Value>
where
    Pitch: CoreInvert<A>,
    Chord: CoreInvert<A>,
{
    if let Value::Chord(chord) = phrase {
        return Ok(Value::Chord(chord.invert(axis)));
    }
    if matches!(phrase, Value::Rest) {
        return Ok(Value::Rest);
    }
    let mut output = phrase.clone();
    for (pitch, source) in phrase_pitch_slots(&mut output, "invert", span)? {
        *pitch = match pitch {
            EventContent::Note(note) => EventContent::Note(note.invert(axis)),
            EventContent::Chord(chord) => EventContent::Chord(chord.invert(axis)),
            _ => unreachable!("pitch slots contain only notes and chords"),
        };
        mark_transformed(source, span);
    }
    Ok(output)
}

fn pitch_class_set_argument(
    args: &[Value],
    kwargs: &[(String, Value)],
    span: Span,
) -> Result<PitchClassSet> {
    let ([set], []) = (args, kwargs) else {
        return Err(
            ErrorSource::Argument("Expected one pitch-class set argument".into()).with_span(span),
        );
    };
    match set {
        Value::PitchClassSet(set) => Ok(set.clone()),
        Value::Set(values) => {
            let classes = values.iter().map(ValueExtractor::<PitchClass>::extract);
            classes
                .collect::<Option<Vec<_>>>()
                .map(PitchClassSet::new)
                .ok_or_else(|| {
                    ErrorSource::Type(
                        "A pitch-class set needs pitch classes or integers from 0 to 11".into(),
                    )
                    .with_span(span)
                })
        }
        _ => Err(ErrorSource::Type("Expected a pitch-class set".into()).with_span(span)),
    }
}

/// Computes the normal form of a pitch class set.
///
/// Normal form is the most compact representation of a pitch class set,
/// starting from the pitch class that produces the smallest intervals.
///
/// # Arguments
/// * `set` - A pitch class set or collection of pitch classes
pub struct NormalForm;
impl BuiltinFunction for NormalForm {
    fn name(&self) -> &'static str {
        "normal_form"
    }

    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        let set = pitch_class_set_argument(args, kwargs, *span)?;
        Ok(Value::PitchClassSet(set.normal_form()))
    }
}

/// Computes the prime form of a pitch class set.
///
/// Prime form is the most compact representation of a set class,
/// considering both the set and its inversion, transposed to start at 0.
///
/// # Arguments
/// * `set` - A pitch class set or collection of pitch classes/numbers
pub struct PrimeForm;
impl BuiltinFunction for PrimeForm {
    fn name(&self) -> &'static str {
        "prime_form"
    }

    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        let set = pitch_class_set_argument(args, kwargs, *span)?;
        Ok(Value::PitchClassSet(set.prime_form()))
    }
}

/// Computes the interval class vector of a pitch class set.
///
/// The interval class vector shows the frequency of each interval class (1-6)
/// within the set, providing a compact representation of its intervallic content.
///
/// # Arguments
/// * `set` - A pitch class set
///
/// # Returns
/// A list of 6 numbers representing the count of each interval class
pub struct IntervalClassVector;
impl BuiltinFunction for IntervalClassVector {
    fn name(&self) -> &'static str {
        "interval_class_vector"
    }

    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        let set = pitch_class_set_argument(args, kwargs, *span)?;
        let counts = set
            .interval_class_vector()
            .into_iter()
            .map(|n| Value::Number(f64::from(n)));
        Ok(Value::List(counts.collect()))
    }
}

/// Computes the set class of a pitch class set.
///
/// A set class contains all transpositions and inversions of a given pitch class set.
/// This function returns all members of the set class.
///
/// # Arguments
/// * `set` - A pitch class set or collection of pitch classes/numbers
///
/// # Returns
/// A list of pitch class sets representing all members of the set class
pub struct SetClass;
impl BuiltinFunction for SetClass {
    fn name(&self) -> &'static str {
        "set_class"
    }

    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        let set = pitch_class_set_argument(args, kwargs, *span)?;
        Ok(Value::List(
            set.set_class()
                .into_iter()
                .map(Value::PitchClassSet)
                .collect(),
        ))
    }
}

/// Calculates the interval class between two pitch classes.
///
/// Interval class reduces all intervals to their smallest form (1-6 semitones),
/// treating intervals and their inversions as equivalent.
///
/// # Arguments
/// * `pc1` - First pitch class
/// * `pc2` - Second pitch class
///
/// # Returns
/// An interval class number from 1 to 6
pub struct IntervalClass;
impl BuiltinFunction for IntervalClass {
    fn name(&self) -> &'static str {
        "interval_class"
    }

    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        check_interval_pair(args, *span)?;
        if !kwargs.is_empty() {
            return Err(
                ErrorSource::Argument("interval_class takes positional arguments".into())
                    .with_span(*span),
            );
        }
        let (pc1, pc2) = extract_two!(args, span, PitchClass);
        let ic = pc1.interval_class_to(&pc2);
        Ok(Value::Number(ic as f64))
    }
}

/// Computes the interval class content of a pitch class set.
///
/// Returns the same six pair counts as the interval class vector.
///
/// # Arguments
/// * `set` - A pitch class set
///
/// # Returns
/// A list of 6 numbers representing the count of each interval class (1-6)
pub struct IntervalClassContent;
impl BuiltinFunction for IntervalClassContent {
    fn name(&self) -> &'static str {
        "interval_class_content"
    }

    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        IntervalClassVector.call(args, kwargs, span)
    }
}

/// Registry for all builtin functions available in the Carmen interpreter.
///
/// The registry manages function registration, lookup, and dispatch. It provides
/// a centralized way to access all builtin functions and their aliases.
pub struct BuiltinRegistry {
    functions: std::collections::HashMap<String, RegisteredBuiltin>,
}

pub(super) const ALIASES: [(&str, &str); 8] = [
    ("pi", "pitch_interval"),
    ("T", "transpose"),
    ("pci", "pitch_class_interval"),
    ("I", "invert"),
    ("ic", "interval_class"),
    ("ic_vector", "interval_class_vector"),
    ("extract_durations", "extract_rhythms"),
    ("chord_analysis", "roman_numerals"),
];

#[derive(Clone, Copy)]
pub struct FunctionHelp {
    pub name: &'static str,
    pub parameters: &'static str,
    pub summary: &'static str,
    pub category: &'static str,
    pub example: &'static str,
}

impl FunctionHelp {
    pub fn signature(&self) -> String {
        format!("{}({})", self.name, self.parameters)
    }
}

struct RegisteredBuiltin {
    function: Implementation,
    help: FunctionHelp,
}

type ContextualBuiltin =
    fn(&mut super::Interpreter, &[Value], &[(String, Value)], Span) -> Result<Value>;

enum Implementation {
    Plain(Box<dyn BuiltinFunction>),
    Contextual(ContextualBuiltin),
}

fn builtin_catalog() -> &'static [FunctionHelp] {
    static CATALOG: std::sync::OnceLock<Vec<FunctionHelp>> = std::sync::OnceLock::new();
    CATALOG.get_or_init(|| {
        let registry = BuiltinRegistry::new();
        let mut entries: Vec<_> = registry
            .functions
            .values()
            .map(|entry| entry.help)
            .chain(
                ALIASES
                    .into_iter()
                    .filter_map(|(alias, name)| registry.help(alias, name)),
            )
            .collect();
        entries.sort_unstable_by_key(|help| help.name);
        entries
    })
}

pub fn function_categories() -> &'static [&'static str] {
    catalog::CATEGORIES
}

/// Search the built-in functions and aliases by name, parameters, category, or purpose.
pub fn search_functions(query: &str) -> Vec<FunctionHelp> {
    search_functions_in_category(query, None)
}

/// Search the built-in functions and aliases, optionally filtered by catalog category.
pub fn search_functions_in_category(query: &str, category: Option<&str>) -> Vec<FunctionHelp> {
    let query = query.trim().to_lowercase();
    let category = category.map(str::trim).filter(|c| !c.is_empty());
    builtin_catalog()
        .iter()
        .copied()
        .filter(|help| {
            let category_matches =
                category.is_none_or(|cat| help.category.eq_ignore_ascii_case(cat));
            category_matches
                && (query.is_empty()
                    || help.name.to_lowercase().contains(&query)
                    || help.parameters.to_lowercase().contains(&query)
                    || help.summary.to_lowercase().contains(&query)
                    || help.category.to_lowercase().contains(&query))
        })
        .collect()
}

pub use crate::editor::source_completions;
pub use set_theory::{forte_label_for_pcs, forte_z_mate_for_pcs};

pub(crate) fn function_help(name: &str) -> Option<FunctionHelp> {
    let catalog = builtin_catalog();
    catalog
        .binary_search_by_key(&name, |help| help.name)
        .ok()
        .map(|index| catalog[index])
}

/// Find names in the current source without any project bindings.
pub fn function_completions(
    source: &str,
    cursor: usize,
) -> Option<(std::ops::Range<usize>, Vec<String>)> {
    source_completions(source, cursor, std::iter::empty())
}

pub(crate) fn print_functions(query: &str) {
    print_functions_with_category(query, None);
}

pub(crate) fn print_functions_with_category(query: &str, category: Option<&str>) {
    let matches = search_functions_in_category(query, category);
    if matches.is_empty() {
        match category {
            Some(cat) if !query.is_empty() => {
                println!("No functions match \"{query}\" in category \"{cat}\".")
            }
            Some(cat) => println!("No functions in category \"{cat}\"."),
            None => println!("No functions match \"{query}\"."),
        }
    }
    for help in matches {
        println!("[{}] {}  {}", help.category, help.signature(), help.summary);
    }
}

impl Default for BuiltinRegistry {
    fn default() -> Self {
        Self::new()
    }
}

impl BuiltinRegistry {
    /// Creates a new registry with all builtin functions registered.
    pub fn new() -> Self {
        let mut registry = Self {
            functions: std::collections::HashMap::new(),
        };
        study::register(&mut registry);
        spectral::register(&mut registry);

        registry.register(
            Box::new(PitchInterval),
            "pitch1, pitch2, ordered=false",
            "Measure the distance between two pitches in semitones.",
        );
        registry.register(
            Box::new(Transpose),
            "object, semitones",
            "Move pitches or a phrase up or down by semitones.",
        );
        registry.register(
            Box::new(ShufflePitches),
            "phrase, seed",
            "Reorder notes and chords reproducibly while keeping their rhythm.",
        );
        registry.register(
            Box::new(WithPitches),
            "phrase, pitches",
            "Fit new pitches or chords to the rhythm and expression of a phrase.",
        );
        registry.register(
            Box::new(Anchor),
            "note_or_chord, name",
            "Name one written occurrence so a correction can follow it through edits.",
        );
        registry.register(
            Box::new(WithGrace),
            "note_or_chord, grace, slashed = false",
            "Place a short grace note before a written note or chord.",
        );
        registry.register(
            Box::new(WithRhythm),
            "phrase, durations",
            "Change the rhythm of a phrase while keeping its notes, chords, rests and expression.",
        );
        registry.register(
            Box::new(ExactDuration),
            "numerator, denominator",
            "Create a positive duration as an exact fraction of a whole note.",
        );
        registry.register(
            Box::new(WithDynamics),
            "phrase, markings",
            "Shape a phrase with new dynamics while keeping its pitches, rhythm and articulations.",
        );
        registry.register(
            Box::new(WithArticulations),
            "phrase, groups",
            "Change staccato, accent and tenuto while keeping pitches, rhythm, dynamics and slurs.",
        );
        registry.register(
            Box::new(WithText),
            "event_or_phrase, label",
            "Attach a text expression marking (e.g. \"dolce\", \"espressivo\") to an event or first note of a phrase.",
        );
        registry.register(
            Box::new(TotalDuration),
            "phrase",
            "Return the total duration of an event, phrase, voice, staff, part, or timeline.",
        );
        registry.register(
            Box::new(RestFor),
            "phrase",
            "Return a single rest matching the total duration of the given phrase or section.",
        );
        registry.register(
            Box::new(Pedal),
            "phrase",
            "Wrap a phrase with pedal_down on its first sounding event and pedal_up on its last.",
        );
        registry.register(
            Box::new(Ottava),
            "phrase, kind",
            "Scope an ottava spanner (\"8va\", \"8vb\", \"15ma\", \"15mb\") to the duration of a phrase.",
        );
        registry.register(
            Box::new(Hairpin),
            "phrase, kind",
            "Scope a dynamic hairpin (\"crescendo\" or \"diminuendo\") to the duration of a phrase.",
        );
        registry.register(
            Box::new(DynamicDirection::Crescendo),
            "phrase, from, to",
            "Grow between two named dynamics over the written phrase. The ending level carries in this voice.",
        );
        registry.register(
            Box::new(DynamicDirection::Diminuendo),
            "phrase, from, to",
            "Fade between two named dynamics over the written phrase. The ending level carries in this voice.",
        );
        registry.register(
            Box::new(Automate),
            "phrase, parameter, points",
            "Move a Spectra control during one phrase using exact whole-note positions from the phrase start.",
        );
        registry.register(
            Box::new(Spectra),
            "harmonics=..., attack=0, decay=0, sustain=1, release=0, target=[], cutoff=0, routes=[], lanes=[], notation=\"off\", modules=..., connections=[], macros=[], layout=[]",
            "Build a Spectra or Spectra Modular instrument. Set notation to \"performance\" or \"technical\" to print its automation lanes.",
        );
        registry.register(
            Box::new(voicing::VoiceLead),
            "from, target, low, high",
            "Voice a target chord within a register while minimizing total semitone motion.",
        );
        registry.register(
            Box::new(harmonize::Harmonize),
            "chords, ranges, fixed=..., max_leap=7, spacing=[19, 12, 12], alternative=1",
            "Solve four voices across a chord progression using ranges, fixed notes, spacing and movement rules.",
        );
        registry.register(
            Box::new(Invert),
            "object, axis",
            "Reflect a pitch or pitch-class set around an axis.",
        );
        registry.register(
            Box::new(PitchClassInterval),
            "class1, class2, ordered=false",
            "Measure the distance between two pitch classes.",
        );
        registry.register(
            Box::new(NormalForm),
            "set",
            "Arrange a pitch-class set in its most compact ordering.",
        );
        registry.register(
            Box::new(PrimeForm),
            "set",
            "Find the representative of a pitch-class set under transposition and inversion.",
        );
        registry.register(
            Box::new(IntervalClassVector),
            "set",
            "Count the occurrences of each interval class in a pitch-class set.",
        );
        registry.register(
            Box::new(SetClass),
            "set",
            "List the transpositions and inversions of a pitch-class set.",
        );
        registry.register(
            Box::new(IntervalClass),
            "class1, class2",
            "Find the smallest interval between two pitch classes.",
        );
        registry.register(
            Box::new(IntervalClassContent),
            "set",
            "Count pitch-class pairs by interval class, from 1 through 6.",
        );
        sequence::register(&mut registry);
        grid::register(&mut registry);
        score_grid::register(&mut registry);
        registry.register(
            Box::new(RhythmPhrase),
            "pitches, states, step",
            "Realize a grid of rests, attacks and holds as a timed phrase.",
        );
        materials::register(&mut registry);
        generators::register(&mut registry);
        composition::register(&mut registry);
        orchestration::register(&mut registry);
        functional::register(&mut registry);
        phrases::register(&mut registry);
        tonality::register(&mut registry);
        set_theory::register(&mut registry);
        counterpoint::register(&mut registry);
        stochastic::register(&mut registry);

        registry
    }

    /// Registers a builtin function in the registry.
    ///
    /// # Arguments
    /// * `func` - The function implementation to register
    fn register(
        &mut self,
        function: Box<dyn BuiltinFunction>,
        parameters: &'static str,
        summary: &'static str,
    ) {
        let name = function.name();
        self.insert(name, parameters, summary, Implementation::Plain(function));
    }

    fn insert(
        &mut self,
        name: &'static str,
        parameters: &'static str,
        summary: &'static str,
        function: Implementation,
    ) {
        let (category, example) = catalog::metadata(name);
        let help = FunctionHelp {
            name,
            parameters,
            summary,
            category,
            example,
        };
        self.functions
            .insert(name.to_owned(), RegisteredBuiltin { function, help });
    }

    pub(super) fn help(&self, label: &'static str, name: &str) -> Option<FunctionHelp> {
        self.functions.get(name).map(|entry| {
            let (category, example) = catalog::metadata(label);
            FunctionHelp {
                name: label,
                category,
                example,
                ..entry.help
            }
        })
    }

    pub(super) fn parameters(&self, name: &str) -> Option<&'static str> {
        self.functions.get(name).map(|entry| entry.help.parameters)
    }

    pub(super) fn contextual(&self, name: &str) -> Option<ContextualBuiltin> {
        match self.functions.get(name)?.function {
            Implementation::Contextual(call) => Some(call),
            Implementation::Plain(_) => None,
        }
    }

    /// Calls a builtin function by name with the provided arguments.
    ///
    /// # Arguments
    /// * `name` - The function name to call
    /// * `args` - Positional arguments to pass to the function
    /// * `kwargs` - Named arguments to pass to the function
    /// * `span` - Source location for error reporting
    ///
    /// # Returns
    /// The result of the function call
    ///
    /// # Errors
    /// Returns an error if the function is not found or the call fails
    pub fn call(
        &self,
        name: &str,
        args: &[Value],
        kwargs: &[(String, Value)],
        span: &Span,
    ) -> Result<Value> {
        match self.functions.get(name).map(|entry| &entry.function) {
            Some(Implementation::Plain(function)) => function.call(args, kwargs, span),
            Some(Implementation::Contextual(_)) => Err(ErrorSource::Runtime(format!(
                "{name} requires a Carmen interpreter"
            ))
            .with_span(*span)),
            None => Err(
                ErrorSource::Runtime(format!("Unknown builtin function: {name}")).with_span(*span),
            ),
        }
    }

    /// Returns a list of all registered function names.
    ///
    /// This is useful for auto-completion and help systems.
    pub fn get_function_names(&self) -> Vec<&str> {
        self.functions.keys().map(|s| s.as_str()).collect()
    }
}

struct RhythmPhrase;

impl BuiltinFunction for RhythmPhrase {
    fn name(&self) -> &'static str {
        "rhythm_phrase"
    }

    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        use crate::core::MusicalEvent;
        let invalid = |message: String| ErrorSource::Argument(message).with_span(*span);
        let ([Value::List(pitches), Value::List(states), Value::Duration(step)], []) =
            (args, kwargs)
        else {
            return Err(invalid("Use rhythm_phrase(pitches, states, step)".into()));
        };
        if states.is_empty() || step.fraction.numerator == 0 {
            return Err(invalid(
                "Give the rhythm a nonempty grid and a positive step".into(),
            ));
        }
        let mut pitches = pitches.iter();
        let mut events: Vec<MusicalEvent> = Vec::new();
        let mut sounding = false;
        for (index, state) in states.iter().enumerate() {
            match state {
                Value::Number(0.0) => {
                    sounding = false;
                    events.push(MusicalEvent::rest(*step));
                }
                Value::Number(1.0) => {
                    sounding = true;
                    events.push(match pitches.next() {
                        Some(Value::Pitch(pitch)) => MusicalEvent::note(*pitch, *step),
                        Some(Value::Chord(chord)) => MusicalEvent::chord(chord.clone(), *step),
                        _ => {
                            return Err(invalid(format!(
                                "Rhythm step {} needs another pitch or chord",
                                index + 1
                            )))
                        }
                    });
                }
                Value::Number(2.0) if sounding => {
                    let event = events.last_mut().expect("hold follows an attack");
                    event.duration.fraction =
                        (event.duration.fraction + step.fraction).checked(*span)?;
                }
                _ => {
                    return Err(invalid(format!(
                        "Rhythm step {} needs 0 (rest), 1 (attack), or 2 (hold after an attack)",
                        index + 1
                    )))
                }
            }
        }
        if pitches.next().is_some() {
            return Err(invalid(
                "The rhythm has fewer attacks than supplied pitch groups".into(),
            ));
        }
        Ok(Value::List(
            events.into_iter().map(Value::MusicalEvent).collect(),
        ))
    }
}

struct WithText;

impl BuiltinFunction for WithText {
    fn name(&self) -> &'static str {
        "with_text"
    }

    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        let invalid = |msg: &str| ErrorSource::Argument(msg.into()).with_span(*span);
        if !kwargs.is_empty() {
            return Err(invalid(
                "with_text takes positional arguments (event_or_phrase, label)",
            ));
        }
        let [target, Value::String(label)] = args else {
            return Err(invalid("Use with_text(event_or_phrase, label)"));
        };
        let label = label.trim();
        if label.is_empty() {
            return Err(invalid("with_text label cannot be empty"));
        }
        match target {
            Value::MusicalEvent(event) => {
                let mut ev = event.clone();
                ev.add_attribute(Attribute::Text(label.to_string()));
                mark_transformed(&mut ev.source, *span);
                Ok(Value::MusicalEvent(ev))
            }
            Value::List(items) if !items.is_empty() => {
                let mut out = items.clone();
                let mut attached = false;
                for item in &mut out {
                    if let Value::MusicalEvent(ev) = item {
                        if !matches!(ev.content, EventContent::Rest) {
                            ev.add_attribute(Attribute::Text(label.to_string()));
                            mark_transformed(&mut ev.source, *span);
                            attached = true;
                            break;
                        }
                    }
                }
                if !attached {
                    return Err(invalid("with_text phrase has no sounding note or chord"));
                }
                Ok(Value::List(out))
            }
            _ => Err(invalid(
                "with_text expects a timed event or nonempty phrase",
            )),
        }
    }
}

struct TotalDuration;

impl BuiltinFunction for TotalDuration {
    fn name(&self) -> &'static str {
        "total_duration"
    }

    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        let ([target], []) = (args, kwargs) else {
            return Err(ErrorSource::Argument("Use total_duration(phrase)".into()).with_span(*span));
        };
        let dur = super::value_duration(target, *span)?;
        Ok(Value::Duration(Duration::from_fraction(
            dur.numerator,
            dur.denominator,
        )))
    }
}

struct RestFor;

impl BuiltinFunction for RestFor {
    fn name(&self) -> &'static str {
        "rest_for"
    }

    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        let ([target], []) = (args, kwargs) else {
            return Err(ErrorSource::Argument("Use rest_for(phrase)".into()).with_span(*span));
        };
        let dur = super::value_duration(target, *span)?;
        if dur.numerator == 0 {
            return Err(
                ErrorSource::Argument("rest_for expects a positive duration".into())
                    .with_span(*span),
            );
        }
        Ok(Value::MusicalEvent(MusicalEvent::rest(
            Duration::from_fraction(dur.numerator, dur.denominator),
        )))
    }
}

fn attach_pedal(value: &Value, span: Span) -> Result<Value> {
    fn find_edges(
        value: &Value,
        seen: &mut usize,
        first: &mut Option<usize>,
        last: &mut Option<usize>,
    ) {
        match value {
            Value::MusicalEvent(ev) => {
                if !matches!(ev.content, EventContent::Rest) {
                    let idx = *seen;
                    *seen += 1;
                    if first.is_none() {
                        *first = Some(idx);
                    }
                    *last = Some(idx);
                }
            }
            Value::List(items) => {
                for item in items {
                    find_edges(item, seen, first, last);
                }
            }
            Value::Scoped { value, .. } => find_edges(value, seen, first, last),
            _ => {}
        }
    }
    fn rewrite(value: &Value, seen: &mut usize, first: usize, last: usize, span: Span) -> Value {
        match value {
            Value::MusicalEvent(ev) => {
                let mut cloned = ev.clone();
                if !matches!(ev.content, EventContent::Rest) {
                    let idx = *seen;
                    *seen += 1;
                    if idx == first {
                        cloned.add_attribute(Attribute::PedalDown);
                        mark_transformed(&mut cloned.source, span);
                    }
                    if idx == last {
                        cloned.add_attribute(Attribute::PedalUp);
                        mark_transformed(&mut cloned.source, span);
                    }
                }
                Value::MusicalEvent(cloned)
            }
            Value::List(items) => Value::List(
                items
                    .iter()
                    .map(|item| rewrite(item, seen, first, last, span))
                    .collect(),
            ),
            Value::Scoped { changes, value } => Value::Scoped {
                changes: changes.clone(),
                value: Box::new(rewrite(value, seen, first, last, span)),
            },
            other => other.clone(),
        }
    }
    let (mut seen, mut first, mut last) = (0, None, None);
    find_edges(value, &mut seen, &mut first, &mut last);
    let (Some(first), Some(last)) = (first, last) else {
        return Err(ErrorSource::Argument(
            "pedal expects a phrase with at least one sounding note".into(),
        )
        .with_span(span));
    };
    let mut seen = 0;
    Ok(rewrite(value, &mut seen, first, last, span))
}

struct Pedal;

impl BuiltinFunction for Pedal {
    fn name(&self) -> &'static str {
        "pedal"
    }

    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        let ([target], []) = (args, kwargs) else {
            return Err(ErrorSource::Argument("Use pedal(phrase)".into()).with_span(*span));
        };
        attach_pedal(target, *span)
    }
}

struct Ottava;

impl BuiltinFunction for Ottava {
    fn name(&self) -> &'static str {
        "ottava"
    }

    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        let ([target, Value::String(kind)], []) = (args, kwargs) else {
            return Err(ErrorSource::Argument(
                "Use ottava(phrase, \"8va\"|\"8vb\"|\"15ma\"|\"15mb\")".into(),
            )
            .with_span(*span));
        };
        let octaves = match kind.as_str() {
            "8va" => 1,
            "8vb" => -1,
            "15ma" => 2,
            "15mb" => -2,
            _ => {
                return Err(ErrorSource::Argument(
                    "ottava expects \"8va\", \"8vb\", \"15ma\", or \"15mb\"".into(),
                )
                .with_span(*span))
            }
        };
        let dur = super::value_duration(target, *span)?;
        if dur.numerator == 0 {
            return Err(
                ErrorSource::Argument("ottava expects a nonempty phrase".into()).with_span(*span),
            );
        }
        Ok(Value::Scoped {
            changes: vec![ContextChange {
                key: MetadataKey::Ottava,
                value: MetadataValue::Ottava(Fraction::new(0, 1), dur, octaves),
                time_offset: Fraction::new(0, 1),
            }],
            value: Box::new(target.clone()),
        })
    }
}

struct Hairpin;

impl BuiltinFunction for Hairpin {
    fn name(&self) -> &'static str {
        "hairpin"
    }

    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        let ([target, Value::String(kind)], []) = (args, kwargs) else {
            return Err(ErrorSource::Argument(
                "Use hairpin(phrase, \"crescendo\"|\"diminuendo\")".into(),
            )
            .with_span(*span));
        };
        let crescendo = match kind.as_str() {
            "crescendo" => true,
            "diminuendo" => false,
            _ => {
                return Err(ErrorSource::Argument(
                    "hairpin expects \"crescendo\" or \"diminuendo\"".into(),
                )
                .with_span(*span))
            }
        };
        let dur = super::value_duration(target, *span)?;
        if dur.numerator == 0 {
            return Err(
                ErrorSource::Argument("hairpin expects a nonempty phrase".into()).with_span(*span),
            );
        }
        Ok(Value::Scoped {
            changes: vec![ContextChange {
                key: MetadataKey::Hairpin,
                value: MetadataValue::Hairpin(Fraction::new(0, 1), dur, crescendo),
                time_offset: Fraction::new(0, 1),
            }],
            value: Box::new(target.clone()),
        })
    }
}

enum DynamicDirection {
    Crescendo,
    Diminuendo,
}

impl BuiltinFunction for DynamicDirection {
    fn name(&self) -> &'static str {
        match self {
            Self::Crescendo => "crescendo",
            Self::Diminuendo => "diminuendo",
        }
    }

    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        let invalid = |message: &str| ErrorSource::Music(message.into()).with_span(*span);
        let ([phrase, Value::String(from), Value::String(to)], []) = (args, kwargs) else {
            return Err(invalid(
                "Use crescendo(phrase, \"p\", \"mf\") or diminuendo(phrase, \"mf\", \"pp\").",
            ));
        };
        let level = |name: &str| {
            name.parse::<Dynamic>()
                .ok()
                .filter(|level| matches!(level,
                    Dynamic::Pppp | Dynamic::Ppp | Dynamic::Pp | Dynamic::P | Dynamic::Mp
                    | Dynamic::Mf | Dynamic::F | Dynamic::Ff | Dynamic::Fff | Dynamic::Ffff
                ))
                .ok_or_else(|| invalid("Choose sustained dynamics from pppp to ffff, not attacks such as fp or sfz."))
        };
        let (from, to) = (level(from)?, level(to)?);
        match self {
            Self::Crescendo if from.to_velocity() >= to.to_velocity() => {
                return Err(invalid("A crescendo must end louder than it starts."));
            }
            Self::Diminuendo if from.to_velocity() <= to.to_velocity() => {
                return Err(invalid("A diminuendo must end softer than it starts."));
            }
            _ => {}
        }
        let duration = super::value_duration(phrase, *span)?;
        let gesture = DynamicGesture {
            from,
            to,
            duration,
            voice: None,
            source: *span,
            occurrence: None,
        };
        if duration.numerator == 0 || !validate_target(phrase, &gesture)? {
            return Err(invalid(
                "A target hairpin needs at least one sounding note or chord.",
            ));
        }
        Ok(Value::Scoped {
            changes: vec![ContextChange {
                key: MetadataKey::Hairpin,
                value: MetadataValue::TargetHairpin(Box::new(gesture)),
                time_offset: Fraction::new(0, 1),
            }],
            value: Box::new(phrase.clone()),
        })
    }
}

fn validate_target(phrase: &Value, target: &DynamicGesture) -> Result<bool> {
    fn event(note: &MusicalEvent, target: &DynamicGesture, cursor: &mut Fraction) -> Result<bool> {
        let end = (*cursor + note.total_duration()).checked(target.source)?;
        target.validate_event(note, cursor.numerator == 0, end == target.duration)?;
        if let EventContent::Sequence(children) = &note.content {
            let mut sounding = false;
            for child in children {
                sounding |= event(child, target, cursor)?;
            }
            return Ok(sounding);
        }
        *cursor = end;
        Ok(!matches!(note.content, EventContent::Rest))
    }
    fn visit(value: &Value, target: &DynamicGesture, cursor: &mut Fraction) -> Result<bool> {
        let invalid = |message: &str| ErrorSource::Music(message.into()).with_span(target.source);
        match value {
            Value::MusicalEvent(note) => event(note, target, cursor),
            Value::List(items) => {
                let mut sounding = false;
                for item in items {
                    sounding |= visit(item, target, cursor)?;
                }
                Ok(sounding)
            }
            Value::Scoped { changes, value } => {
                if changes.iter().any(|c| c.key == MetadataKey::Hairpin) {
                    return Err(invalid("Hairpins cannot overlap inside a target gesture."));
                }
                visit(value, target, cursor)
            }
            Value::Tuple(_) => Err(invalid(
                "Apply a target hairpin to one voice inside the tuple, or use separate staves.",
            )),
            _ => Err(invalid(
                "A target hairpin needs a timed phrase in one voice.",
            )),
        }
    }
    let mut cursor = Fraction::new(0, 1);
    let sounding = visit(phrase, target, &mut cursor)?;
    debug_assert_eq!(cursor, target.duration);
    Ok(sounding)
}

struct Automate;

impl BuiltinFunction for Automate {
    fn name(&self) -> &'static str {
        "automate"
    }

    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        let ([phrase, Value::String(parameter), Value::List(points)], []) = (args, kwargs) else {
            return Err(ErrorSource::Argument(
                "Use automate(phrase, \"cutoff\", [(0, 500), (1, 3000)])".into(),
            )
            .with_span(*span));
        };
        if !matches!(
            phrase,
            Value::MusicalEvent(_) | Value::List(_) | Value::Tuple(_) | Value::Scoped { .. }
        ) {
            return Err(ErrorSource::Type("automate needs a timed phrase".into()).with_span(*span));
        }
        let duration = super::value_duration(phrase, *span)?;
        let gesture = crate::spectra::Automation::new(
            parameter,
            points,
            crate::spectra::AutomationScope::Phrase { duration },
            *span,
        )?;
        Ok(Value::Scoped {
            changes: vec![ContextChange {
                key: MetadataKey::Automation,
                value: MetadataValue::Automation(Box::new(gesture)),
                time_offset: Fraction::new(0, 1),
            }],
            value: Box::new(phrase.clone()),
        })
    }
}

pub struct Spectra;

impl BuiltinFunction for Spectra {
    fn name(&self) -> &'static str {
        "spectra"
    }

    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        if !args.is_empty() {
            return Err(ErrorSource::Runtime(
                "Use named arguments: spectra(harmonics = [...], ...)".into(),
            )
            .with_span(*span));
        }
        crate::spectra::from_kwargs(kwargs)
            .map_err(|msg| ErrorSource::Runtime(msg).with_span(*span))
    }
}
