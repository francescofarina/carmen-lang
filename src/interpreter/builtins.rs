//! Builtin functions for the Carmen interpreter.
//!
//! This module provides the core library of musical analysis and transformation
//! functions available to Carmen programs. Functions include pitch operations,
//! set theory analysis, transposition, inversion, and other music-theoretical
//! computations.

use super::Value;
use crate::core::traits::{Invert as CoreInvert, Transpose as CoreTranspose};
use crate::core::*;
use crate::errors::{AddSpan, ErrorSource, Result, Span};
use crate::interpreter::arg_extraction::*;
use crate::{extract_args, extract_two};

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
        let (p1, p2) = extract_two!(args, span, Pitch);
        let ordered = extract_kwarg(kwargs, "ordered", false);
        let interval = crate::core::pitch_interval(&p1, &p2, ordered);
        Ok(Value::Number(interval as f64))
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
        let (pc1, pc2) = extract_two!(args, span, PitchClass);
        let ordered = extract_kwarg(kwargs, "ordered", false);
        let interval = crate::core::pitch_class_interval(&pc1, &pc2, ordered);
        Ok(Value::Number(interval as f64))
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

    fn call(&self, args: &[Value], _kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        let values = extract_mixed_args(args, span)?;

        if values.len() < 2 {
            return Err(
                ErrorSource::Argument("transpose requires 2 arguments".to_string())
                    .with_span(*span),
            );
        }

        let semitones = match <Value as ValueExtractor<f64>>::extract(&values[1]) {
            Some(n) => n as i32,
            None => {
                return Err(
                    ErrorSource::Argument("Second argument must be a number".to_string())
                        .with_span(*span),
                )
            }
        };

        match &values[0] {
            Value::Pitch(p) => Ok(Value::Pitch(p.transpose(semitones))),
            Value::PitchClass(pc) => Ok(Value::PitchClass(pc.transpose(semitones))),
            Value::PitchClassSet(pcs) => Ok(Value::PitchClassSet(pcs.transpose(semitones))),
            Value::Chord(chord) => Ok(Value::Chord(chord.transpose(semitones))),
            Value::MusicalEvent(event) => Ok(Value::MusicalEvent(
                event.transposed(semitones, Some(*span)),
            )),
            Value::Rest => Ok(Value::Rest),
            Value::List(events) => {
                let transposed: Result<Vec<Value>> = events
                    .iter()
                    .map(|event| self.call(&[event.clone(), values[1].clone()], &[], span))
                    .collect();
                Ok(Value::List(transposed?))
            }
            _ => Err(ErrorSource::Type("Cannot transpose this type".to_string()).with_span(*span)),
        }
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
        if !seed.is_finite()
            || seed.fract() != 0.0
            || !(f64::from(i32::MIN)..=f64::from(i32::MAX)).contains(seed)
        {
            return Err(ErrorSource::Argument(
                "shuffle_pitches seed must be a signed 32-bit integer".into(),
            )
            .with_span(*span));
        }
        let mut output = phrase.clone();
        let slots = phrase_pitch_slots(&mut output, self.name(), *span)?;
        let mut pitches: Vec<_> = slots
            .iter()
            .map(|(content, source)| ((*content).clone(), source.as_deref().copied()))
            .collect();
        let mut state = u64::from(*seed as i32 as u32);
        for i in (1..pitches.len()).rev() {
            let bound = (i + 1) as u64;
            let threshold = bound.wrapping_neg() % bound;
            let choice = loop {
                let word = shuffle_word(&mut state);
                if word >= threshold {
                    break (word % bound) as usize;
                }
            };
            pitches.swap(i, choice);
        }
        for ((slot, origin), (pitch, source)) in slots.into_iter().zip(pitches) {
            *slot = pitch;
            *origin = source.map(|source| {
                Box::new(NoteSource {
                    transformation: Some(*span),
                    occurrence: None,
                    ..source
                })
            });
        }
        Ok(output)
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
            if let Some(source) = source {
                source.transformation = Some(*span);
                source.occurrence = None;
            }
        }
        Ok(output)
    }
}

type PitchSlot<'a> = (&'a mut EventContent, &'a mut Option<Box<NoteSource>>);

fn timed_values<'a>(phrase: &'a mut Value, name: &str, span: Span) -> Result<&'a mut [Value]> {
    match phrase {
        event @ Value::MusicalEvent(_) => Ok(std::slice::from_mut(event)),
        Value::List(events) => Ok(events),
        _ => Err(ErrorSource::Type(format!("{name} needs a timed phrase")).with_span(span)),
    }
}

fn phrase_pitch_slots<'a>(
    phrase: &'a mut Value,
    name: &str,
    span: Span,
) -> Result<Vec<PitchSlot<'a>>> {
    let mut slots = Vec::new();
    for value in timed_values(phrase, name, span)? {
        let Value::MusicalEvent(event) = value else {
            return Err(
                ErrorSource::Type(format!("{name} needs a list of timed musical events"))
                    .with_span(span),
            );
        };
        pitch_slots(event, &mut slots);
    }
    Ok(slots)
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
            .map(|marking| match marking {
                Value::Dynamic(dynamic) => Ok(*dynamic),
                Value::String(name) => name
                    .parse::<Dynamic>()
                    .map_err(|error| error.with_span(*span)),
                _ => Err(ErrorSource::Type(
                    "with_dynamics needs dynamic markings such as \"pp\", \"mf\", or \"f\"".into(),
                )
                .with_span(*span)),
            })
            .collect::<Result<Vec<_>>>()?;
        let mut dynamics = dynamics.into_iter();
        let mut output = phrase.clone();
        let count_error = || {
            ErrorSource::Argument("with_dynamics needs one marking per note or chord".into())
                .with_span(*span)
        };
        for value in timed_values(&mut output, self.name(), *span)? {
            let Value::MusicalEvent(event) = value else {
                return Err(ErrorSource::Type(
                    "with_dynamics needs a list of timed musical events".into(),
                )
                .with_span(*span));
            };
            if !replace_dynamics(event, &mut dynamics, *span) {
                return Err(count_error());
            }
        }
        if dynamics.next().is_some() {
            return Err(count_error());
        }
        Ok(output)
    }
}

fn replace_dynamics(
    event: &mut MusicalEvent,
    dynamics: &mut impl Iterator<Item = Dynamic>,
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
            Some(dynamic)
        }
    };
    true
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
        let mut offset = crate::common::fraction::Fraction::new(0, 1);
        for value in timed_values(&mut output, self.name(), *span)? {
            let Value::MusicalEvent(event) = value else {
                return Err(ErrorSource::Type(
                    "with_rhythm needs a list of timed musical events".into(),
                )
                .with_span(*span));
            };
            event.offset = offset;
            offset = (offset + retime(event, &mut durations, *span)?).checked(*span)?;
        }
        if durations.next().is_some() {
            return Err(ErrorSource::Argument(
                "with_rhythm needs one duration per note, chord, or rest".into(),
            )
            .with_span(*span));
        }
        Ok(output)
    }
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

// SplitMix64 with an explicit word size keeps saved scores reproducible.
fn shuffle_word(state: &mut u64) -> u64 {
    *state = state.wrapping_add(0x9e3779b97f4a7c15);
    let word = (*state ^ (*state >> 30)).wrapping_mul(0xbf58476d1ce4e5b9);
    let word = (word ^ (word >> 27)).wrapping_mul(0x94d049bb133111eb);
    word ^ (word >> 31)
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

    fn call(&self, args: &[Value], _kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        let values = extract_mixed_args(args, span)?;

        if values.len() < 2 {
            return Err(
                ErrorSource::Argument("invert requires 2 arguments".to_string()).with_span(*span),
            );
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
                _ => Err(ErrorSource::Type("Cannot invert this type".to_string()).with_span(*span)),
            }
        } else if let Some(axis_pitch) = <Value as ValueExtractor<Pitch>>::extract(&values[1]) {
            // Pitch inversion around specific pitch axis
            match &values[0] {
                Value::Pitch(p) => Ok(Value::Pitch(p.invert(&axis_pitch))),
                _ => Err(ErrorSource::Type(
                    "When using a pitch as axis, can only invert pitches".to_string(),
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

    fn call(&self, args: &[Value], _kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        if args.len() != 1 {
            return Err(
                ErrorSource::Argument("normal_form requires 1 argument".to_string())
                    .with_span(*span),
            );
        }

        match &args[0] {
            Value::PitchClassSet(pcs) => {
                let normal = pcs.normal_form();
                Ok(Value::PitchClassSet(normal))
            }
            Value::Set(values) => {
                // Convert set of numbers to pitch class set
                let mut classes = Vec::new();
                for val in values {
                    if let Value::PitchClass(n) = val {
                        classes.push(*n);
                    }
                }
                let pcs = PitchClassSet::new(classes);
                let normal = pcs.normal_form();
                Ok(Value::PitchClassSet(normal))
            }
            _ => Err(
                ErrorSource::Type("normal_form requires a pitch class set".to_string())
                    .with_span(*span),
            ),
        }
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

    fn call(&self, args: &[Value], _kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        if args.len() != 1 {
            return Err(
                ErrorSource::Argument("prime_form requires 1 argument".to_string())
                    .with_span(*span),
            );
        }

        match &args[0] {
            Value::PitchClassSet(pcs) => {
                let prime = pcs.prime_form();
                Ok(Value::PitchClassSet(prime))
            }
            Value::Set(values) => {
                let mut classes = Vec::new();
                for val in values {
                    match val {
                        Value::PitchClass(pc) => classes.push(*pc),
                        Value::Number(n) if *n >= 0.0 && *n <= 11.0 && n.fract() == 0.0 => {
                            classes.push(PitchClass::new(*n as u8));
                        }
                        _ => {}
                    }
                }
                let pcs = PitchClassSet::new(classes);
                let prime = pcs.prime_form();
                Ok(Value::PitchClassSet(prime))
            }
            _ => Err(
                ErrorSource::Type("prime_form requires a pitch class set".to_string())
                    .with_span(*span),
            ),
        }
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

    fn call(&self, args: &[Value], _kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        if args.len() != 1 {
            return Err(ErrorSource::Argument(
                "interval_class_vector requires 1 argument".to_string(),
            )
            .with_span(*span));
        }

        match &args[0] {
            Value::PitchClassSet(pcs) => {
                let icv = pcs.interval_class_vector();
                let values: Vec<Value> = icv.into_iter().map(|n| Value::Number(n as f64)).collect();
                Ok(Value::List(values))
            }
            _ => Err(ErrorSource::Type(
                "interval_class_vector requires a pitch class set".to_string(),
            )
            .with_span(*span)),
        }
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

    fn call(&self, args: &[Value], _kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        if args.len() != 1 {
            return Err(
                ErrorSource::Argument("set_class requires 1 argument".to_string()).with_span(*span),
            );
        }

        match &args[0] {
            Value::PitchClassSet(pcs) => {
                let set_class = pcs.set_class();
                let values: Vec<Value> = set_class.into_iter().map(Value::PitchClassSet).collect();
                Ok(Value::List(values))
            }
            Value::Set(values) => {
                let mut classes = Vec::new();
                for val in values {
                    match val {
                        Value::PitchClass(pc) => classes.push(*pc),
                        Value::Number(n) if *n >= 0.0 && *n <= 11.0 && n.fract() == 0.0 => {
                            classes.push(PitchClass::new(*n as u8));
                        }
                        _ => {}
                    }
                }
                let pcs = PitchClassSet::new(classes);
                let set_class = pcs.set_class();
                let values: Vec<Value> = set_class.into_iter().map(Value::PitchClassSet).collect();
                Ok(Value::List(values))
            }
            _ => Err(
                ErrorSource::Type("set_class requires a pitch class set".to_string())
                    .with_span(*span),
            ),
        }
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

    fn call(&self, args: &[Value], _kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        let (pc1, pc2) = extract_two!(args, span, PitchClass);
        let ic = pc1.interval_class_to(&pc2);
        Ok(Value::Number(ic as f64))
    }
}

/// Computes the interval class content of a pitch class set.
///
/// This is similar to interval class vector but manually calculates the count
/// of each interval class by examining all pairs within the set.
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

    fn call(&self, args: &[Value], _kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        if args.len() != 1 {
            return Err(ErrorSource::Argument(
                "interval_class_content requires 1 argument".to_string(),
            )
            .with_span(*span));
        }

        match &args[0] {
            Value::PitchClassSet(pcs) => {
                let mut content = std::collections::HashMap::new();
                let classes: Vec<PitchClass> = pcs.classes.iter().cloned().collect();

                for i in 0..classes.len() {
                    for j in (i + 1)..classes.len() {
                        let ic = classes[i].interval_class_to(&classes[j]);
                        *content.entry(ic).or_insert(0) += 1;
                    }
                }

                let result: Vec<Value> = (1..=6)
                    .map(|i| Value::Number(*content.get(&i).unwrap_or(&0) as f64))
                    .collect();

                Ok(Value::List(result))
            }
            _ => Err(ErrorSource::Type(
                "interval_class_content requires a pitch class set".to_string(),
            )
            .with_span(*span)),
        }
    }
}

/// Registry for all builtin functions available in the Carmen interpreter.
///
/// The registry manages function registration, lookup, and dispatch. It provides
/// a centralized way to access all builtin functions and their aliases.
pub struct BuiltinRegistry {
    functions: std::collections::HashMap<String, RegisteredBuiltin>,
}

pub(super) const ALIASES: [(&str, &str); 6] = [
    ("pi", "pitch_interval"),
    ("T", "transpose"),
    ("pci", "pitch_class_interval"),
    ("I", "invert"),
    ("ic", "interval_class"),
    ("ic_vector", "interval_class_vector"),
];

#[derive(Clone, Copy)]
pub struct FunctionHelp {
    pub name: &'static str,
    pub parameters: &'static str,
    pub summary: &'static str,
}

impl FunctionHelp {
    pub fn signature(&self) -> String {
        format!("{}({})", self.name, self.parameters)
    }
}

struct RegisteredBuiltin {
    function: Box<dyn BuiltinFunction>,
    help: FunctionHelp,
}

/// Search the built-in functions and aliases by name, parameters, or purpose.
pub fn search_functions(query: &str) -> Vec<FunctionHelp> {
    let registry = BuiltinRegistry::new();
    let query = query.trim().to_lowercase();
    let mut matches: Vec<_> = registry
        .functions
        .values()
        .map(|entry| entry.help)
        .chain(
            ALIASES
                .into_iter()
                .filter_map(|(alias, name)| registry.help(alias, name)),
        )
        .filter(|help| {
            query.is_empty()
                || help.name.to_lowercase().contains(&query)
                || help.parameters.to_lowercase().contains(&query)
                || help.summary.to_lowercase().contains(&query)
        })
        .collect();
    matches.sort_unstable_by_key(|help| help.name);
    matches
}

/// Find names for an editor cursor, with the byte range of the identifier to replace.
pub fn source_completions(
    source: &str,
    cursor: usize,
    project_names: impl IntoIterator<Item = String>,
) -> Option<(std::ops::Range<usize>, Vec<String>)> {
    use crate::lexer::{source_bindings, syntax_spans, SyntaxKind};

    let before = source.get(..cursor)?;
    let word = |ch: char| ch.is_ascii_alphanumeric() || ch == '_';
    let start = before.trim_end_matches(word).len();
    let end = source.len() - source[cursor..].trim_start_matches(word).len();
    let prefix = &source[start..cursor];
    if source[..start].ends_with(['@', '#'])
        || source[start..end].starts_with(|ch: char| ch.is_ascii_digit())
    {
        return None;
    }
    let spans = syntax_spans(source);
    if spans.iter().any(|span| {
        matches!(span.kind, SyntaxKind::Comment | SyntaxKind::String)
            && span.range.start <= cursor
            && cursor <= span.range.end
    }) {
        return None;
    }
    let mut names: Vec<_> = search_functions("")
        .into_iter()
        .map(|help| help.name.to_owned())
        .chain(source_bindings(source, Some(cursor)))
        .chain(project_names)
        .collect();
    names.retain(|name| name.starts_with(prefix) && name != &source[start..end]);
    names.sort_unstable();
    names.dedup();
    Some((start..end, names))
}

/// Find names in the current source without any project bindings.
pub fn function_completions(
    source: &str,
    cursor: usize,
) -> Option<(std::ops::Range<usize>, Vec<String>)> {
    source_completions(source, cursor, std::iter::empty())
}

pub(crate) fn print_functions(query: &str) {
    let matches = search_functions(query);
    if matches.is_empty() {
        println!("No functions match \"{query}\".");
    }
    for help in matches {
        println!("{}  {}", help.signature(), help.summary);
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
            Box::new(WithRhythm),
            "phrase, durations",
            "Change the rhythm of a phrase while keeping its notes, chords, rests and expression.",
        );
        registry.register(
            Box::new(WithDynamics),
            "phrase, markings",
            "Shape a phrase with new dynamics while keeping its pitches, rhythm and articulations.",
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
        let help = FunctionHelp {
            name,
            parameters,
            summary,
        };
        self.functions
            .insert(name.to_owned(), RegisteredBuiltin { function, help });
    }

    pub(super) fn help(&self, label: &'static str, name: &str) -> Option<FunctionHelp> {
        self.functions.get(name).map(|entry| FunctionHelp {
            name: label,
            ..entry.help
        })
    }

    pub(super) fn parameters(&self, name: &str) -> Option<&'static str> {
        self.functions.get(name).map(|entry| entry.help.parameters)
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
        self.functions
            .get(name)
            .ok_or_else(|| {
                ErrorSource::Runtime(format!("Unknown builtin function: {name}")).with_span(*span)
            })?
            .function
            .call(args, kwargs, span)
    }

    /// Returns a list of all registered function names.
    ///
    /// This is useful for auto-completion and help systems.
    pub fn get_function_names(&self) -> Vec<&str> {
        self.functions.keys().map(|s| s.as_str()).collect()
    }
}
