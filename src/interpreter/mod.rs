//! Carmen language interpreter.
//!
//! This module contains the core interpreter for the Carmen music programming language.
//! It provides runtime evaluation of Carmen AST nodes, value representation, environment
//! management, and execution of musical programs.
//!
//! # Key Components
//!
//! * [`Value`] - Runtime representation of all Carmen values
//! * [`Interpreter`] - Main interpreter engine that evaluates Carmen programs
//! * [`Environment`] - Variable scope management with builtin function registration
//! * [`BuiltinRegistry`] - Registry of builtin functions available to programs
//!
//! # Value System
//!
//! The interpreter uses a dynamic type system where all runtime values are represented
//! by the [`Value`] enum. This includes:
//! - Basic types: numbers, strings, booleans
//! - Musical types: pitches, chords, durations, dynamics
//! - Collection types: lists, tuples, sets
//! - Structural types: musical events, parts, scores
//! - Function types: user-defined and builtin functions
//!
//! # Execution Model
//!
//! Programs are executed statement by statement, with expressions evaluated recursively.
//! The interpreter maintains a stack of scopes for variable binding and supports
//! control flow constructs like conditionals, loops, and function calls.

pub mod arg_extraction;
pub mod builtins;

use crate::ast::*;
use crate::common::fraction::Fraction;
use crate::core::*;
use crate::errors::{AddSpan, CarmenError, CoreResult, ErrorSource, Result, Span};
use builtins::BuiltinRegistry;
use std::collections::HashMap;
use std::fmt;
use std::str::FromStr;

/// Runtime representation of all Carmen values.
///
/// This enum encompasses all possible values that can exist during Carmen program execution,
/// from basic types like numbers and strings to complex musical structures like scores.
/// The type system is dynamic, allowing values to be converted and combined at runtime.
#[derive(Debug, Clone, PartialEq)]
pub enum Value {
    /// Floating-point number (covers integers as well)
    Number(f64),
    /// Text string
    String(String),
    /// Boolean true/false value
    Boolean(bool),
    /// Musical pitch with octave information
    Pitch(Pitch),
    /// Pitch class without octave (0-11)
    PitchClass(PitchClass),
    /// Set of pitch classes for set theory analysis
    PitchClassSet(PitchClassSet),
    /// Musical duration (note length)
    Duration(Duration),
    /// Dynamic marking (pp, mf, ff, etc.)
    Dynamic(Dynamic),
    /// Performance attribute (staccato, legato, etc.)
    Attribute(Attribute),
    /// Musical chord (multiple simultaneous pitches)
    Chord(Chord),
    /// Musical rest (silence)
    Rest,
    /// Ordered collection of values
    List(Vec<Value>),
    /// Fixed-size ordered collection, often used for chords
    Tuple(Vec<Value>),
    /// Unordered collection of unique values
    Set(Vec<Value>),
    /// Musical event with timing and content
    MusicalEvent(MusicalEvent),
    /// Musical part containing staves and events
    Part(Part),
    /// Musical staff with multiple voices
    Staff(Staff),
    /// Timeline containing multiple parts
    Timeline(Timeline),
    /// Movement containing a timeline and metadata
    Movement(Movement),
    /// Complete musical score with movements or timeline
    Score(Score),
    /// Metadata key for score/part/staff annotation
    MetadataKey(MetadataKey),
    /// Metadata value for score/part/staff annotation
    MetadataValue(MetadataValue),
    /// Context change (tempo, key signature, etc.)
    ContextChange(ContextChange),
    /// A phrase or event wrapped with scoped context changes (e.g. ottava, hairpin).
    Scoped {
        changes: Vec<ContextChange>,
        value: Box<Value>,
    },
    /// User-defined function with parameters, body, and captured lexical bindings
    Function {
        name: String,
        params: Vec<String>,
        body: Vec<SpannedStatement>,
        captured_env: Vec<(String, Value)>,
    },
    /// Reference to a builtin function
    BuiltinFunction(String),
    /// Null/empty value
    Nil,
}

impl fmt::Display for Value {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Value::Number(n) => write!(f, "{n}"),
            Value::String(s) => write!(f, "\"{s}\""),
            Value::Boolean(b) => write!(f, "{b}"),
            Value::Pitch(p) => write!(f, "{}", p.source()),
            Value::PitchClass(pc) => write!(f, "{}", pc.written_note_name()),
            Value::PitchClassSet(pcs) => {
                let mut classes: Vec<_> = pcs.classes.iter().collect();
                classes.sort_by_key(|pc| pc.0); // sort by pitch class number

                let names: Vec<String> = classes.iter().map(|&pc| format!("{}", pc.0)).collect();
                write!(f, "{{{}}}", names.join(", "))
            }
            Value::Duration(d) => write!(f, "{}", d.to_fractional_string()),
            Value::Dynamic(d) => write!(f, "{d:?}"),
            Value::Attribute(attr) => write!(f, "{attr:?}"),
            Value::Rest => write!(f, "~"),
            Value::Chord(chord) => {
                let notes: Vec<String> = chord.pitches.iter().map(Pitch::source).collect();
                write!(f, "({})", notes.join(", "))
            }
            Value::List(items) => {
                let formatted: Vec<String> = items.iter().map(|v| format!("{v}")).collect();
                write!(f, "[{}]", formatted.join(", "))
            }
            Value::Tuple(items) => {
                let formatted: Vec<String> = items.iter().map(|v| format!("{v}")).collect();
                write!(f, "({})", formatted.join(", "))
            }
            Value::Set(items) => {
                let formatted: Vec<String> = items.iter().map(|v| format!("{v}")).collect();
                write!(f, "{{{}}}", formatted.join(", "))
            }
            Value::MusicalEvent(event) => {
                let duration_str = event.duration.to_fractional_string();
                let content_str = match &event.content {
                    EventContent::Note(pitch) => pitch.source(),
                    EventContent::Chord(chord) => {
                        let notes: Vec<String> = chord.pitches.iter().map(Pitch::source).collect();
                        format!("({})", notes.join(", "))
                    }
                    EventContent::Rest => "~".to_string(),
                    EventContent::Sequence(events) => {
                        format!("[{} events]", events.len())
                    }
                };

                let mut parts = vec![duration_str, content_str];

                if let Some(dynamic) = &event.dynamic {
                    parts.push(format!("{dynamic:?}").to_lowercase());
                }

                if !event.attributes.is_empty() {
                    let attrs: Vec<String> = event
                        .attributes
                        .iter()
                        .map(|a| format!("{a:?}").to_lowercase())
                        .collect();
                    parts.push(attrs.join(" "));
                }

                write!(f, "{}", parts.join(" "))
            }
            Value::Part(part) => {
                let event_count = part.total_event_count();
                let mut result = if let Some(name) = &part.name {
                    format!("Part \"{name}\"")
                } else {
                    "Part".to_string()
                };

                if !part.staves.is_empty() {
                    result.push_str(&format!(
                        " ({} staves, {} events, {} whole notes)",
                        part.staves.len(),
                        event_count,
                        part.total_duration()
                    ));

                    // Add staff breakdown
                    let staff_info: Vec<String> = part
                        .staves
                        .iter()
                        .map(|s| {
                            let voices_count = s.voices.len();
                            let events_count: usize = s.voices.iter().map(|v| v.events.len()).sum();
                            let voice_str = if voices_count == 1 { "voice" } else { "voices" };
                            format!(
                                "S{}: {} {}, {} events",
                                s.number, voices_count, voice_str, events_count
                            )
                        })
                        .collect();

                    if staff_info.len() <= 4 {
                        result.push_str(&format!(" [{}]", staff_info.join(", ")));
                    } else {
                        result.push_str(&format!(
                            " [{}... +{}]",
                            staff_info[..3].join(", "),
                            staff_info.len() - 3
                        ));
                    }
                } else {
                    result.push_str(&format!(
                        " ({} events, {} whole notes)",
                        event_count,
                        part.total_duration()
                    ));
                }

                write!(f, "{result}")
            }

            Value::Staff(staff) => {
                let voices_count = staff.voices.len();
                let events_count: usize = staff.voices.iter().map(|v| v.events.len()).sum();
                let voice_str = if voices_count == 1 { "voice" } else { "voices" };
                write!(
                    f,
                    "Staff {} ({} {}, {} events, {} whole notes)",
                    staff.number,
                    voices_count,
                    voice_str,
                    events_count,
                    staff.total_duration()
                )
            }
            Value::Timeline(timeline) => {
                let total_events: usize =
                    timeline.parts.iter().map(|p| p.total_event_count()).sum();
                let total_staves: usize =
                    timeline.parts.iter().map(|p| p.staves.len().max(1)).sum();

                let mut result = format!(
                    "Timeline ({} parts, {} staves, {} events, {} whole notes)",
                    timeline.parts.len(),
                    total_staves,
                    total_events,
                    timeline.total_duration()
                );

                // Add part breakdown
                let part_info: Vec<String> = timeline
                    .parts
                    .iter()
                    .map(|p| {
                        let name = if let Some(name) = &p.name {
                            format!("\"{name}\"")
                        } else {
                            "Unnamed".to_string()
                        };

                        if p.staves.is_empty() {
                            format!("{}: {}", name, p.events.len())
                        } else {
                            format!("{}: {}s+{}", name, p.staves.len(), p.events.len())
                        }
                    })
                    .collect();

                if !part_info.is_empty() && part_info.len() <= 3 {
                    result.push_str(&format!(" [{}]", part_info.join(", ")));
                } else if !part_info.is_empty() {
                    result.push_str(&format!(
                        " [{}... +{}]",
                        part_info[..2].join(", "),
                        part_info.len() - 2
                    ));
                }

                write!(f, "{result}")
            }
            Value::Movement(movement) => {
                let mut result = if let Some(name) = &movement.name {
                    format!("Movement \"{name}\"")
                } else {
                    "Movement".to_string()
                };

                let total_events: usize = movement
                    .timeline
                    .parts
                    .iter()
                    .map(|p| p.total_event_count())
                    .sum();
                result.push_str(&format!(
                    " ({} parts, {} events, {} whole notes)",
                    movement.timeline.parts.len(),
                    total_events,
                    movement.total_duration()
                ));

                // Add part summary
                let part_info: Vec<String> = movement
                    .timeline
                    .parts
                    .iter()
                    .map(|p| {
                        if let Some(name) = &p.name {
                            format!("\"{name}\"")
                        } else {
                            "Unnamed".to_string()
                        }
                    })
                    .collect();

                if !part_info.is_empty() {
                    if part_info.len() <= 3 {
                        result.push_str(&format!(" [{}]", part_info.join(", ")));
                    } else {
                        result.push_str(&format!(
                            " [{}... +{} more]",
                            part_info[..2].join(", "),
                            part_info.len() - 2
                        ));
                    }
                }

                write!(f, "{result}")
            }
            Value::Score(score) => {
                let mut result = if let Some(name) = &score.name {
                    format!("Score \"{name}\"")
                } else {
                    "Score".to_string()
                };

                if score.is_multi_movement() {
                    let parts = score.timelines().flat_map(|(timeline, _)| &timeline.parts);
                    let total_parts = parts.clone().count();
                    let total_events: usize = parts.map(Part::total_event_count).sum();

                    result.push_str(&format!(
                        " ({} movements, {} parts total, {} events, {} whole notes)",
                        score.movements.len(),
                        total_parts,
                        total_events,
                        score.total_duration()
                    ));

                    // Add movement summary
                    let movement_names: Vec<String> = score
                        .movements
                        .iter()
                        .enumerate()
                        .map(|(i, m)| {
                            if let Some(name) = &m.name {
                                format!("\"{name}\"")
                            } else {
                                format!("Movement {}", i + 1)
                            }
                        })
                        .collect();

                    if movement_names.len() <= 3 {
                        result.push_str(&format!(" [{}]", movement_names.join(", ")));
                    } else {
                        result.push_str(&format!(
                            " [{}... +{} more]",
                            movement_names[..2].join(", "),
                            movement_names.len() - 2
                        ));
                    }
                } else if let Some(timeline) = &score.timeline {
                    let total_events: usize =
                        timeline.parts.iter().map(|p| p.total_event_count()).sum();
                    result.push_str(&format!(
                        " ({} parts, {} events, {} whole notes)",
                        timeline.parts.len(),
                        total_events,
                        score.total_duration()
                    ));
                }

                write!(f, "{result}")
            }
            Value::Function { name, params, .. } => {
                write!(f, "Function {}({})", name, params.join(", "))
            }
            Value::BuiltinFunction(name) => {
                write!(f, "BuiltinFunction {name}")
            }
            Value::MetadataKey(key) => write!(f, "MetadataKey({key:?})"),
            Value::MetadataValue(value) => write!(f, "MetadataValue({value:?})"),
            Value::ContextChange(change) => write!(f, "ContextChange({change:?})"),
            Value::Scoped { value, .. } => write!(f, "Scoped({value})"),
            Value::Nil => write!(f, "nil"),
        }
    }
}

impl Value {
    fn clone_work(&self) -> usize {
        let children = match self {
            Self::String(value) => value.len(),
            Self::List(values) | Self::Tuple(values) | Self::Set(values) => {
                values.iter().map(Self::clone_work).sum()
            }
            Self::Function { captured_env, .. } => captured_env
                .iter()
                .map(|(_, value)| 1 + value.clone_work())
                .sum(),
            Self::MusicalEvent(event) => event.atomic_event_count(),
            Self::Staff(staff) => staff
                .voices
                .iter()
                .flat_map(|voice| &voice.events)
                .map(MusicalEvent::atomic_event_count)
                .sum(),
            Self::Part(part) => part.total_event_count(),
            Self::Timeline(timeline) => timeline.parts.iter().map(Part::total_event_count).sum(),
            Self::Movement(movement) => movement
                .timeline
                .parts
                .iter()
                .map(Part::total_event_count)
                .sum(),
            Self::Score(score) => score
                .timelines()
                .flat_map(|(timeline, _)| &timeline.parts)
                .map(Part::total_event_count)
                .sum(),
            Self::Scoped { changes, value } => {
                let points: usize = changes
                    .iter()
                    .map(|change| match &change.value {
                        MetadataValue::Automation(gesture) => gesture.points.len(),
                        _ => 0,
                    })
                    .sum();
                changes.len() + points + value.clone_work()
            }
            _ => 0,
        };
        1 + children
    }

    /// Returns the type name of this value as a string.
    ///
    /// Used for error messages and debugging output.
    pub fn type_name(&self) -> &'static str {
        match self {
            Value::Number(_) => "number",
            Value::String(_) => "string",
            Value::Boolean(_) => "boolean",
            Value::Pitch(_) => "pitch",
            Value::PitchClass(_) => "pitch_class",
            Value::PitchClassSet(_) => "pitch_class_set",
            Value::Duration(_) => "duration",
            Value::Dynamic(_) => "dynamic",
            Value::Attribute(_) => "attribute",
            Value::Chord(_) => "chord",
            Value::Rest => "rest",
            Value::List(_) => "list",
            Value::Tuple(_) => "tuple",
            Value::Set(_) => "set",
            Value::MusicalEvent(_) => "musical_event",
            Value::Part(_) => "part",
            Value::Staff(_) => "staff",
            Value::Timeline(_) => "timeline",
            Value::Movement(_) => "movement",
            Value::Score(_) => "score",
            Value::MetadataKey(_) => "metadata_key",
            Value::MetadataValue(_) => "metadata_value",
            Value::ContextChange(_) => "context_change",
            Value::Scoped { .. } => "scoped",
            Value::Function { .. } => "function",
            Value::BuiltinFunction(_) => "builtin_function",
            Value::Nil => "nil",
        }
    }

    /// Determines if this value is considered "truthy" in boolean contexts.
    ///
    /// # Truthy values
    /// - All values except: `false`, `nil`, `0.0`, and empty strings/lists
    pub fn is_truthy(&self) -> bool {
        match self {
            Value::Boolean(b) => *b,
            Value::Nil => false,
            Value::Number(n) => *n != 0.0,
            Value::String(s) => !s.is_empty(),
            Value::List(l) => !l.is_empty(),
            _ => true,
        }
    }
}

impl From<f64> for Value {
    fn from(value: f64) -> Self {
        Value::Number(value)
    }
}

impl From<Value> for Option<f64> {
    fn from(value: Value) -> Self {
        match value {
            Value::Number(n) => Some(n),
            _ => None,
        }
    }
}

impl From<Value> for Option<bool> {
    fn from(value: Value) -> Self {
        Some(value.is_truthy())
    }
}

impl From<PitchClass> for Value {
    fn from(pc: PitchClass) -> Self {
        Value::PitchClass(pc)
    }
}

impl From<Value> for Option<PitchClass> {
    fn from(value: Value) -> Self {
        match value {
            Value::PitchClass(pc) => Some(pc),
            Value::Number(n) if (0.0..=11.0).contains(&n) && n.fract() == 0.0 => {
                Some(PitchClass::new(n as u8))
            }
            _ => None,
        }
    }
}

impl From<Pitch> for Value {
    fn from(pitch: Pitch) -> Self {
        Value::Pitch(pitch)
    }
}

impl From<Value> for Option<Pitch> {
    fn from(value: Value) -> Self {
        match value {
            Value::Pitch(p) => Some(p),
            _ => None,
        }
    }
}

impl TryFrom<SpannedLiteral> for Value {
    type Error = CarmenError;

    fn try_from(literal: SpannedLiteral) -> Result<Self> {
        match literal.node {
            Literal::Number(value) => Ok(Value::Number(value)),
            Literal::String(value) => Ok(Value::String(value)),
            Literal::Boolean(value) => Ok(Value::Boolean(value)),
            Literal::Pitch {
                note,
                accidentals,
                octave,
            } => {
                if let Some(octave) = octave {
                    let octave = i8::try_from(octave).map_err(|_| {
                        ErrorSource::Music(format!("Written octave out of range: {octave}"))
                            .with_span(literal.span)
                    })?;
                    Pitch::from_note_name(&note, accidentals, octave)
                        .map(Value::Pitch)
                        .map_err(|e| e.with_span(literal.span))
                } else {
                    // Pitch class
                    PitchClass::from_note_name(&note, accidentals)
                        .map(Value::PitchClass)
                        .map_err(|e| e.with_span(literal.span))
                }
            }
            Literal::Duration {
                numerator,
                denominator,
                dots,
            } => {
                let base_fraction = Fraction::new(numerator, denominator);
                let final_fraction = base_fraction.with_dots(dots).checked(literal.span)?;
                Ok(Value::Duration(Duration {
                    fraction: final_fraction,
                }))
            }
            Literal::Dynamic(value) => Dynamic::from_str(&value)
                .map(Value::Dynamic)
                .map_err(|e| e.with_span(literal.span)),
            Literal::Attribute(value) => Attribute::from_str(&value)
                .map(Value::Attribute)
                .map_err(|e| e.with_span(literal.span)),
            Literal::Rest { .. } => Ok(Value::Rest),
        }
    }
}

impl TryFrom<Value> for MetadataKey {
    type Error = ErrorSource;

    fn try_from(value: Value) -> CoreResult<Self> {
        if let Value::String(s) = value {
            match s.as_str() {
                "title" => Ok(MetadataKey::Title),
                "composer" => Ok(MetadataKey::Composer),
                "copyright" => Ok(MetadataKey::Copyright),
                "tempo" => Ok(MetadataKey::Tempo),
                "time_signature" => Ok(MetadataKey::TimeSignature),
                "barline" => Ok(MetadataKey::Barline),
                "pickup" => Ok(MetadataKey::Pickup),
                "key_signature" => Ok(MetadataKey::KeySignature),
                "clef" => Ok(MetadataKey::Clef),
                "instrument" => Ok(MetadataKey::Instrument),
                "channel" => Ok(MetadataKey::Channel),
                "offset" => Ok(MetadataKey::Offset),
                "rehearsal" => Ok(MetadataKey::Rehearsal),
                "player" => Ok(MetadataKey::Player),
                "transpose_instrument" => Ok(MetadataKey::TransposeInstrument),
                "midi_program" => Ok(MetadataKey::MidiProgram),
                "midi_event" => Ok(MetadataKey::MidiEvent),
                "automation" => Ok(MetadataKey::Automation),
                "hairpin" => Ok(MetadataKey::Hairpin),
                "ottava" => Ok(MetadataKey::Ottava),
                "tempo_ramp" => Ok(MetadataKey::TempoRamp),
                "repeat" => Ok(MetadataKey::Repeat),
                "volta" => Ok(MetadataKey::Volta),

                "harmonics" => Ok(MetadataKey::Harmonics),
                "synth" => Ok(MetadataKey::Synth),
                "soundfont" => Ok(MetadataKey::SoundFont),
                "page" => Ok(MetadataKey::Page),
                "heading_font" => Ok(MetadataKey::HeadingFont),
                "cue" => Ok(MetadataKey::Cue),
                "replace_pitch" => Ok(MetadataKey::ReplacePitch),
                _ => Err(ErrorSource::Argument(format!("Invalid metadata key: {s}"))),
            }
        } else {
            Err(ErrorSource::Type(
                "Expected string for metadata key".to_string(),
            ))
        }
    }
}

fn valid_meter(numerator: f64, denominator: f64) -> bool {
    [numerator, denominator]
        .iter()
        .all(|n| n.fract() == 0.0 && (1.0..=f64::from(u32::MAX)).contains(n))
}

impl TryFrom<Value> for MetadataValue {
    type Error = ErrorSource;

    fn try_from(value: Value) -> CoreResult<Self> {
        match value {
            Value::String(s) => Ok(MetadataValue::String(s)),
            Value::Number(n) => Ok(MetadataValue::Number(n)),
            Value::List(l) => {
                if l.len() == 2 {
                    if let (Value::Number(num), Value::Number(den)) = (&l[0], &l[1]) {
                        if valid_meter(*num, *den) {
                            return Ok(MetadataValue::TimeSignature(*num as u32, *den as u32));
                        }
                    }
                }
                Err(ErrorSource::Type(
                    "Expected [numerator, denominator] for TimeSignature".to_string(),
                ))
            }

            _ => Err(ErrorSource::Type(format!(
                "Unsupported value type for metadata: {}",
                value.type_name()
            ))),
        }
    }
}

/// Variable binding environment with scope management.
///
/// The environment maintains a stack of scopes for variable lookup and binding.
/// It includes a registry of builtin functions that are automatically available
/// to all Carmen programs.
pub struct Environment {
    /// Stack of variable scopes (innermost scope is last)
    scopes: Vec<HashMap<String, Value>>,
    /// Registry of builtin functions
    builtins: BuiltinRegistry,
}

impl Default for Environment {
    fn default() -> Self {
        Self::new()
    }
}

impl Environment {
    /// Creates a new environment with a global scope and registered builtins.
    pub fn new() -> Self {
        let mut env = Self {
            scopes: vec![HashMap::new()],
            builtins: BuiltinRegistry::new(),
        };
        env.define_builtins();
        env
    }

    /// Pushes a new variable scope onto the stack.
    ///
    /// Used when entering function calls or block expressions.
    pub fn push_scope(&mut self) {
        self.scopes.push(HashMap::new());
    }

    /// Pops the most recent variable scope from the stack.
    ///
    /// The global scope is never popped, ensuring at least one scope remains.
    pub fn pop_scope(&mut self) {
        if self.scopes.len() > 1 {
            self.scopes.pop();
        }
    }

    /// Defines a variable in the current (innermost) scope.
    ///
    /// If the variable already exists in the current scope, it is overwritten.
    pub fn define(&mut self, name: &str, value: Value) {
        if let Some(scope) = self.scopes.last_mut() {
            scope.insert(name.to_string(), value);
        }
    }

    /// Looks up a variable by name, searching from innermost to outermost scope.
    ///
    /// Returns the first matching variable found, or `None` if not found.
    pub fn get(&self, name: &str) -> Option<&Value> {
        for scope in self.scopes.iter().rev() {
            if let Some(value) = scope.get(name) {
                return Some(value);
            }
        }
        None
    }

    /// Captures all bindings from local scopes (excluding global scope).
    pub fn capture_locals(&self) -> Vec<(String, Value)> {
        let mut captured = HashMap::new();
        for scope in self.scopes.iter().skip(1) {
            for (name, value) in scope {
                captured.insert(name.clone(), value.clone());
            }
        }
        captured.into_iter().collect()
    }

    /// Registers all builtin functions and their aliases in the global scope.
    fn define_builtins(&mut self) {
        // Register builtin functions
        let function_names: Vec<String> = self
            .builtins
            .get_function_names()
            .into_iter()
            .map(|name| name.to_string())
            .collect();
        for name in &function_names {
            self.define(name, Value::BuiltinFunction(name.clone()));
        }

        for (alias, name) in builtins::ALIASES {
            self.define(alias, Value::BuiltinFunction(name.to_owned()));
        }
    }
}

/// Control flow states during program execution.
///
/// Used to handle early returns from functions and control structures.
#[allow(clippy::large_enum_variant)]
#[derive(Debug, Clone, PartialEq)]
pub enum ControlFlow {
    /// Normal execution continues
    None,
    /// Return from current function with a value
    Return(Value),
}

/// Result of executing a statement or expression.
///
/// Distinguishes between normal value results and control flow changes.
#[derive(Debug, Clone, PartialEq)]
pub enum ExecutionResult {
    /// Normal execution produced a value
    Value(Value),
    /// Control flow change (return, etc.)
    Control(ControlFlow),
}

impl ExecutionResult {
    /// Converts this execution result into a value.
    ///
    /// Control flow results are converted to their contained values,
    /// with `ControlFlow::None` becoming `Value::Nil`.
    pub fn into_value(self) -> Value {
        match self {
            ExecutionResult::Value(val) => val,
            ExecutionResult::Control(ControlFlow::Return(val)) => val,
            ExecutionResult::Control(ControlFlow::None) => Value::Nil,
        }
    }

    /// Returns `true` if this result represents a return statement.
    pub fn is_return(&self) -> bool {
        matches!(self, ExecutionResult::Control(ControlFlow::Return(_)))
    }
}

enum EvalExit {
    Error(CarmenError),
    Return(Box<Value>),
}

type EvalResult<T> = std::result::Result<T, EvalExit>;

const WORK_LIMIT: usize = 1_000_000;

impl From<CarmenError> for EvalExit {
    fn from(error: CarmenError) -> Self {
        Self::Error(error)
    }
}

/// The main Carmen interpreter.
///
/// Evaluates Carmen AST nodes and executes programs. Maintains program state
/// including variable bindings and timing information for musical constructs.
pub struct Interpreter {
    remaining_work: usize,
    call_depth: usize,
    trace_source: bool,
    cancellation: Option<crate::EvaluationCancellation>,
    /// Variable binding environment
    environment: Environment,
    /// Current time offset for musical event placement
    current_time_offset: Fraction,
}

impl Default for Interpreter {
    fn default() -> Self {
        Self::new()
    }
}

impl Interpreter {
    /// Creates a new interpreter with a fresh environment.
    pub fn new() -> Self {
        Self {
            environment: Environment::new(),
            remaining_work: 0,
            call_depth: 0,
            trace_source: false,
            cancellation: None,
            current_time_offset: Fraction::new(0, 1),
        }
    }

    pub(crate) fn with_source_trace(mut self) -> Self {
        self.trace_source = true;
        self
    }

    pub(crate) fn with_cancellation(mut self, cancellation: crate::EvaluationCancellation) -> Self {
        self.cancellation = Some(cancellation);
        self
    }

    /// Returns all available symbols (variables and functions) in the environment.
    ///
    /// Useful for auto-completion and introspection in REPL environments.
    pub fn get_all_symbols(&self) -> Vec<String> {
        let mut symbols = Vec::new();
        for scope in &self.environment.scopes {
            symbols.extend(scope.keys().cloned());
        }
        symbols.extend(
            self.environment
                .builtins
                .get_function_names()
                .into_iter()
                .map(String::from),
        );
        symbols.sort();
        symbols.dedup();
        symbols
    }

    pub(crate) fn completion_label(&self, name: &str) -> String {
        match self.environment.get(name) {
            Some(Value::BuiltinFunction(builtin)) => {
                self.environment.builtins.parameters(builtin).map_or_else(
                    || name.to_owned(),
                    |parameters| format!("{name}({parameters})"),
                )
            }
            Some(Value::Function { params, .. }) => format!("{name}({})", params.join(", ")),
            _ => name.to_owned(),
        }
    }

    /// Gets the value of a variable by name.
    ///
    /// Returns `None` if the variable is not defined.
    pub fn get_variable(&self, name: &str) -> Option<Value> {
        self.environment.get(name).cloned()
    }

    /// Interprets a complete Carmen program.
    ///
    /// Executes all statements in sequence and returns the value of the last
    /// expression statement, or the returned value if a return statement is encountered.
    pub fn interpret(&mut self, program: &Program) -> Result<Value> {
        self.remaining_work = WORK_LIMIT;
        fn instrument_override(statement: &SpannedStatement) -> Option<(&str, &SpannedExpression)> {
            match &statement.node {
                Statement::Metadata { key, value, .. }
                    if key == "soundfont"
                        || (key == "midi_program"
                            && matches!(value.node, Expression::Tuple { .. })) =>
                {
                    Some((key, value))
                }
                _ => None,
            }
        }
        let choices = program
            .statements
            .iter()
            .filter_map(instrument_override)
            .map(|(key, value)| crate::soundfont::assignment(key, value))
            .collect::<Result<Vec<_>>>()?;
        let mut value = Value::Nil;
        let mut result_statement = None;
        for statement in &program.statements {
            if instrument_override(statement).is_some() {
                continue;
            }
            if matches!(&statement.node, Statement::Metadata { key, .. } if key == "automation") {
                return Err(ErrorSource::Music(
                    "Set @automation at the start of a player part.".into(),
                )
                .with_span(statement.span));
            }
            result_statement = Some(&statement.node);
            match self.execute_statement(statement) {
                Ok(result) => value = result,
                Err(EvalExit::Return(result)) => {
                    value = *result;
                    break;
                }
                Err(EvalExit::Error(error)) => return Err(error),
            }
        }
        if let Value::Score(score) = &mut value {
            crate::soundfont::assign(score, choices)?;
            crate::spectra::automation::prepare_score(score)?;
        } else if matches!(
            result_statement,
            Some(Statement::Expression(_) | Statement::Return { .. })
        ) {
            crate::spectra::automation::check_standalone(&value)?;
        }
        Ok(value)
    }

    fn charge(&mut self, work: usize, span: Span) -> Result<()> {
        if let Some(cancellation) = &self.cancellation {
            cancellation.check(span)?;
        }
        self.remaining_work = self.remaining_work.checked_sub(work).ok_or_else(|| {
            ErrorSource::Runtime("Evaluation exceeded its work limit".into()).with_span(span)
        })?;
        Ok(())
    }

    fn scoped<T>(&mut self, run: impl FnOnce(&mut Self) -> EvalResult<T>) -> EvalResult<T> {
        let depth = self.environment.scopes.len();
        let time = self.current_time_offset;
        self.environment.push_scope();
        let result = run(self);
        self.environment.scopes.truncate(depth);
        self.current_time_offset = time;
        result
    }

    #[inline(never)]
    fn execute_block(&mut self, statements: &[SpannedStatement]) -> EvalResult<Value> {
        let mut value = Value::Nil;
        for statement in statements {
            value = self.execute_statement(statement)?;
        }
        Ok(value)
    }

    fn musical_body(
        &mut self,
        body: &SpannedExpression,
        mut collect: impl FnMut(&mut Self, Value, Span) -> Result<()>,
    ) -> EvalResult<()> {
        self.scoped(|this| {
            this.current_time_offset = Fraction::new(0, 1);
            if let Expression::Block { statements, .. } = &body.node {
                for statement in statements {
                    let mut value = this.execute_statement(statement)?;
                    if this.trace_source {
                        if let Statement::Expression(expression) = &statement.node {
                            mark_note_occurrence(&mut value, expression);
                        }
                    }
                    if matches!(
                        statement.node,
                        Statement::Expression(_) | Statement::Metadata { .. }
                    ) {
                        collect(this, value, statement.span)?;
                    }
                }
            } else {
                let mut value = this.evaluate_expression(body)?;
                if this.trace_source {
                    mark_note_occurrence(&mut value, body);
                }
                collect(this, value, body.span)?;
            }
            Ok(())
        })
    }

    /// Creates a properly typed metadata value from a generic value.
    ///
    /// Validates that the value is appropriate for the given metadata key
    /// and converts it to the correct `MetadataValue` variant.
    fn create_metadata_value(
        &self,
        key: &MetadataKey,
        value: Value,
        span: &crate::errors::Span,
    ) -> Result<MetadataValue> {
        match key {
            MetadataKey::ReplacePitch => {
                if let Value::Tuple(values) = value {
                    if let [Value::String(player), Value::String(section), time, Value::Pitch(from), Value::Pitch(to)] =
                        values.as_slice()
                    {
                        let target = match time {
                            Value::Duration(duration) => {
                                Some(PitchTarget::Offset(duration.fraction))
                            }
                            Value::Number(n) if *n == 0.0 => {
                                Some(PitchTarget::Offset(Fraction::new(0, 1)))
                            }
                            Value::String(label) if !label.trim().is_empty() => {
                                Some(PitchTarget::Anchor(label.trim().to_owned()))
                            }
                            _ => None,
                        };
                        if let Some(target) = target
                            .filter(|_| !player.trim().is_empty() && !section.trim().is_empty())
                        {
                            return Ok(MetadataValue::PitchOverride(PitchOverride {
                                player: player.trim().to_owned(),
                                section: section.trim().to_owned(),
                                target,
                                from: *from,
                                to: *to,
                            }));
                        }
                    }
                }
                Err(ErrorSource::Music("Use @replace_pitch (player, rehearsal label, anchor name or offset, written pitch, new pitch)".into()).with_span(*span))
            }
            MetadataKey::Cue => {
                if let Value::Tuple(values) = value {
                    if let [Value::String(id), Value::String(revision), Value::String(time), rate_val, Value::String(picture)] =
                        values.as_slice()
                    {
                        let label = |text: &str| {
                            !text.is_empty()
                                && text.len() <= 80
                                && text.bytes().all(|byte| {
                                    byte.is_ascii_alphanumeric() || matches!(byte, b'-' | b'_')
                                })
                        };
                        let path = picture.is_empty()
                            || (!picture.contains(['\\', ':'])
                                && !picture.chars().any(char::is_control)
                                && picture
                                    .split('/')
                                    .all(|part| !part.is_empty() && part != ".." && part != "."));
                        let normalized_time = time.replace(';', ":");
                        let has_semicolon = time.contains(';');
                        let clock: Option<Vec<u8>> = normalized_time
                            .split(':')
                            .map(|term| {
                                (term.len() == 2 && term.bytes().all(|byte| byte.is_ascii_digit()))
                                    .then(|| term.parse::<u8>().ok())
                                    .flatten()
                            })
                            .collect();
                        let rate_spec: Option<(u8, bool, bool)> = match rate_val {
                            Value::Number(r) if (*r - 24.0).abs() < 1e-6 => {
                                Some((24, false, false))
                            }
                            Value::Number(r) if (*r - 25.0).abs() < 1e-6 => {
                                Some((25, false, false))
                            }
                            Value::Number(r) if (*r - 30.0).abs() < 1e-6 => {
                                Some((30, false, has_semicolon))
                            }
                            Value::Number(r) if (*r - 50.0).abs() < 1e-6 => {
                                Some((50, false, false))
                            }
                            Value::Number(r) if (*r - 60.0).abs() < 1e-6 => {
                                Some((60, false, false))
                            }
                            Value::Number(r) if (*r - 23.976).abs() < 0.01 => {
                                Some((24, true, false))
                            }
                            Value::Number(r) if (*r - 29.97).abs() < 0.01 => {
                                Some((30, true, has_semicolon))
                            }
                            Value::String(s) => match s.trim().to_ascii_lowercase().as_str() {
                                "23.976" => Some((24, true, false)),
                                "24" => Some((24, false, false)),
                                "25" => Some((25, false, false)),
                                "29.97" => Some((30, true, has_semicolon)),
                                "29.97df" | "29.97_df" => Some((30, true, true)),
                                "30" => Some((30, false, has_semicolon)),
                                "50" => Some((50, false, false)),
                                "60" => Some((60, false, false)),
                                _ => None,
                            },
                            _ => None,
                        };
                        if let (
                            Some([hours, minutes, seconds, frames]),
                            Some((rate, ntsc, drop_frame)),
                        ) = (clock.as_deref(), rate_spec)
                        {
                            let valid_df =
                                !(drop_frame && *minutes % 10 != 0 && *seconds == 0 && *frames < 2);
                            if label(id)
                                && label(revision)
                                && path
                                && valid_df
                                && *hours < 24
                                && *minutes < 60
                                && *seconds < 60
                                && *frames < rate
                            {
                                return Ok(MetadataValue::Cue(crate::core::Cue {
                                    id: id.clone(),
                                    revision: revision.clone(),
                                    picture: picture.clone(),
                                    rate,
                                    ntsc,
                                    drop_frame,
                                    clock: [*hours, *minutes, *seconds, *frames],
                                }));
                            }
                        }
                    }
                }
                Err(ErrorSource::Music("Use @cue (ID, revision, \"HH:MM:SS:FF\", 23.976/24/25/29.97/\"29.97df\"/30/50/60, relative picture path or empty string)".into()).with_span(*span))
            }
            MetadataKey::MidiProgram => match value {
                Value::Number(n) if n.fract() == 0.0 && (1.0..=128.0).contains(&n) => {
                    Ok(MetadataValue::Number(n))
                }
                _ => Err(ErrorSource::Music(
                    "MIDI program must be an integer from 1 to 128".into(),
                )
                .with_span(*span)),
            },
            MetadataKey::Repeat
            | MetadataKey::Hairpin
            | MetadataKey::Volta
            | MetadataKey::Ottava => {
                let invalid = || {
                    ErrorSource::Music(
        "Use @repeat (start, end, 2–8), @hairpin (start, end, \"crescendo\" or \"diminuendo\"), or @ottava (start, end, \"8va\"/\"8vb\"/\"15ma\"/\"15mb\") with increasing whole-note offsets. Use @volta (first ending start, second ending start, second ending end).".into()
    ).with_span(*span)
                };
                let Value::Tuple(items) = value else {
                    return Err(invalid());
                };
                let [start, end, setting] = items.as_slice() else {
                    return Err(invalid());
                };
                let time = |value: &Value| match value {
                    Value::Duration(time) => time.fraction.checked(*span),
                    Value::Number(time)
                        if time.fract() == 0.0 && (0.0..=f64::from(u32::MAX)).contains(time) =>
                    {
                        Ok(Fraction::new(*time as u32, 1))
                    }
                    _ => Err(invalid()),
                };
                let (start, end) = (time(start)?, time(end)?);
                if start >= end {
                    return Err(invalid());
                }
                if matches!(key, MetadataKey::Volta) {
                    let finish = time(setting)?;
                    if finish <= end {
                        return Err(invalid());
                    }
                    return Ok(MetadataValue::Volta(start, end, finish));
                }
                match (key, setting) {
                    (MetadataKey::Hairpin, Value::String(kind))
                        if kind == "crescendo" || kind == "diminuendo" =>
                    {
                        Ok(MetadataValue::Hairpin(start, end, kind == "crescendo"))
                    }
                    (MetadataKey::Ottava, Value::String(kind)) => {
                        let octaves = match kind.as_str() {
                            "8va" => 1,
                            "8vb" => -1,
                            "15ma" => 2,
                            "15mb" => -2,
                            _ => return Err(invalid()),
                        };
                        Ok(MetadataValue::Ottava(start, end, octaves))
                    }
                    (MetadataKey::Repeat, Value::Number(plays))
                        if plays.fract() == 0.0 && (2.0..=8.0).contains(plays) =>
                    {
                        Ok(MetadataValue::Repeat(start, end, *plays as u8))
                    }
                    _ => Err(invalid()),
                }
            }
            MetadataKey::TempoRamp => {
                let invalid = || {
                    ErrorSource::Music(
                        "Use @tempo_ramp (start, end, target_bpm) or (start, end, target_bpm, label) with increasing whole-note offsets and a positive target BPM.".into(),
                    )
                    .with_span(*span)
                };
                let Value::Tuple(items) = value else {
                    return Err(invalid());
                };
                let (start, end, target, label) = match items.as_slice() {
                    [start, end, target] => (start, end, target, None),
                    [start, end, target, Value::String(label)] => {
                        let trimmed = label.trim();
                        if trimmed.is_empty() {
                            return Err(invalid());
                        }
                        (start, end, target, Some(trimmed.to_string()))
                    }
                    _ => return Err(invalid()),
                };
                let time = |value: &Value| match value {
                    Value::Duration(time) => time.fraction.checked(*span),
                    Value::Number(time)
                        if time.fract() == 0.0 && (0.0..=f64::from(u32::MAX)).contains(time) =>
                    {
                        Ok(Fraction::new(*time as u32, 1))
                    }
                    _ => Err(invalid()),
                };
                let (start, end) = (time(start)?, time(end)?);
                let Value::Number(target_bpm) = target else {
                    return Err(invalid());
                };
                if start >= end || !target_bpm.is_finite() || *target_bpm <= 0.0 {
                    return Err(invalid());
                }
                Ok(MetadataValue::TempoRamp(start, end, *target_bpm, label))
            }
            MetadataKey::MidiEvent => {
                let invalid = || {
                    ErrorSource::Music(
                    "Use @midi_event (offset, \"cc\", controller, value), (offset, \"bend\", -8192 to 8191), or (offset, \"program\", 1 to 128)".into()
                ).with_span(*span)
                };
                let Value::Tuple(items) = value else {
                    return Err(invalid());
                };
                let [time, Value::String(kind), arguments @ ..] = items.as_slice() else {
                    return Err(invalid());
                };
                let time = match time {
                    Value::Duration(time) => time.fraction.checked(*span)?,
                    Value::Number(time)
                        if time.fract() == 0.0 && (0.0..=f64::from(u32::MAX)).contains(time) =>
                    {
                        Fraction::new(*time as u32, 1)
                    }
                    _ => return Err(invalid()),
                };
                let number = |value: &Value, low: i32, high: i32| {
                    let Value::Number(value) = value else {
                        return Err(invalid());
                    };
                    if value.fract() != 0.0 || !(f64::from(low)..=f64::from(high)).contains(value) {
                        return Err(invalid());
                    }
                    Ok(*value as i32)
                };
                let event = match (kind.as_str(), arguments) {
                    ("cc", [controller, value]) => MidiEvent::Control(
                        number(controller, 0, 127)? as u8,
                        number(value, 0, 127)? as u8,
                    ),
                    ("bend", [bend]) => MidiEvent::Bend(number(bend, -8192, 8191)? as i16),
                    ("program", [program]) => MidiEvent::Program(number(program, 1, 128)? as u8),
                    _ => return Err(invalid()),
                };
                Ok(MetadataValue::MidiEvent(time, event))
            }
            MetadataKey::SoundFont => Err(ErrorSource::Music(
                "Write @soundfont outside the score as a top-level declaration".into(),
            )
            .with_span(*span)),
            MetadataKey::Synth => crate::spectra::synth(&value)
                .map_err(|message| ErrorSource::Music(message).with_span(*span)),
            MetadataKey::Automation => {
                let invalid = || {
                    ErrorSource::Music(
                        "Use @automation (\"cutoff\", [(0, 500), (1, 3000)]); at the start of a part.".into(),
                    )
                    .with_span(*span)
                };
                let Value::Tuple(fields) = value else {
                    return Err(invalid());
                };
                let [Value::String(parameter), Value::List(points)] = fields.as_slice() else {
                    return Err(invalid());
                };
                let lane = crate::spectra::Automation::new(
                    parameter,
                    points,
                    crate::spectra::AutomationScope::Part,
                    *span,
                )?;
                Ok(MetadataValue::Automation(Box::new(lane)))
            }
            MetadataKey::Harmonics => crate::spectra::harmonics(&value)
                .map_err(|message| ErrorSource::Music(message).with_span(*span)),
            MetadataKey::HeadingFont => {
                if let Value::String(family) = value {
                    let family = family.trim();
                    if !family.is_empty()
                        && !family.contains(',')
                        && !family.chars().any(char::is_control)
                    {
                        return Ok(MetadataValue::String(family.into()));
                    }
                }
                Err(ErrorSource::Music(
                    "Use @heading_font with one font family name or \"default\"".into(),
                )
                .with_span(*span))
            }
            MetadataKey::Page => {
                let invalid = || {
                    ErrorSource::Music("Use @page (paper, orientation, staff size). Choose a3, a4, b4 or letter, portrait or landscape, and 10 to 40 points".into()).with_span(*span)
                };
                let Value::Tuple(values) = value else {
                    return Err(invalid());
                };
                let [Value::String(paper), Value::String(orientation), Value::Number(points)] =
                    values.as_slice()
                else {
                    return Err(invalid());
                };
                let paper = match paper.to_ascii_lowercase().as_str() {
                    "a3" => PaperSize::A3,
                    "a4" => PaperSize::A4,
                    "b4" => PaperSize::B4,
                    "letter" => PaperSize::Letter,
                    _ => return Err(invalid()),
                };
                let landscape = match orientation.to_ascii_lowercase().as_str() {
                    "portrait" => false,
                    "landscape" => true,
                    _ => return Err(invalid()),
                };
                if !(10.0..=40.0).contains(points) {
                    return Err(invalid());
                }
                Ok(MetadataValue::Page(paper, landscape, *points))
            }
            MetadataKey::TransposeInstrument => {
                if let Value::Tuple(values) = value {
                    if let [Value::Number(diatonic), Value::Number(chromatic)] = values.as_slice() {
                        if diatonic.fract() == 0.0
                            && chromatic.fract() == 0.0
                            && (-28.0..=28.0).contains(diatonic)
                            && (-48.0..=48.0).contains(chromatic)
                        {
                            let diatonic = *diatonic as i8;
                            let chromatic = *chromatic as i8;
                            let natural = 12 * diatonic.div_euclid(7)
                                + [0, 2, 4, 5, 7, 9, 11][diatonic.rem_euclid(7) as usize];
                            if (natural - chromatic).abs() <= 2 {
                                return Ok(MetadataValue::InstrumentTransposition(
                                    diatonic, chromatic,
                                ));
                            }
                        }
                    }
                }
                Err(ErrorSource::Music("Instrument transposition needs a compatible pair of signed diatonic steps and chromatic semitones".into()).with_span(*span))
            }
            MetadataKey::Rehearsal | MetadataKey::Player => match value {
                Value::String(s) if !s.trim().is_empty() && !s.chars().any(char::is_control) => {
                    Ok(MetadataValue::String(s.trim().to_owned()))
                }
                _ => Err(ErrorSource::Music(format!(
                    "Use a nonempty, single-line value for '{key}'"
                ))
                .with_span(*span)),
            },
            MetadataKey::Title
            | MetadataKey::Composer
            | MetadataKey::Copyright
            | MetadataKey::Instrument => match value {
                Value::String(s) => Ok(MetadataValue::String(s)),
                _ => Err(
                    ErrorSource::Type(format!("Expected string for metadata key '{key}'"))
                        .with_span(*span),
                ),
            },
            MetadataKey::Channel => match value {
                Value::Number(n) if n.fract() == 0.0 && (1.0..=16.0).contains(&n) => {
                    Ok(MetadataValue::Number(n))
                }
                _ => Err(
                    ErrorSource::Music("MIDI channel must be an integer from 1 to 16".into())
                        .with_span(*span),
                ),
            },
            MetadataKey::Tempo | MetadataKey::Offset => match value {
                Value::Number(n) => Ok(MetadataValue::Number(n)),
                Value::Duration(duration) if matches!(key, MetadataKey::Offset) => {
                    Ok(MetadataValue::Offset(duration.fraction.checked(*span)?))
                }
                _ if matches!(key, MetadataKey::Offset) => Err(ErrorSource::Music(
                    "Use a whole-note offset such as @offset 1/4; or @offset 0.25;".into(),
                )
                .with_span(*span)),
                _ => Err(
                    ErrorSource::Type(format!("Expected number for metadata key '{key}'"))
                        .with_span(*span),
                ),
            },
            MetadataKey::Pickup => match value {
                Value::Duration(duration) if duration.fraction.numerator > 0 => {
                    Ok(MetadataValue::Pickup(duration.fraction))
                }
                _ => Err(ErrorSource::Music(
                    "Use @pickup with a positive duration, such as 1/4".into(),
                )
                .with_span(*span)),
            },
            MetadataKey::TimeSignature => match value {
                Value::String(s) if s.trim().eq_ignore_ascii_case("free") => {
                    Ok(MetadataValue::FreeMeter)
                }
                Value::Tuple(l) if l.len() == 2 => {
                    if let (Value::Number(num), Value::Number(den)) = (&l[0], &l[1]) {
                        if valid_meter(*num, *den) {
                            return Ok(MetadataValue::TimeSignature(*num as u32, *den as u32));
                        }
                    }
                    Err(ErrorSource::Type(
                        "Expected tuple of two numbers for time signature".to_string(),
                    )
                    .with_span(*span))
                }
                _ => Err(ErrorSource::Type(
                    "Expected tuple of (num, den) or \"free\" for time signature".to_string(),
                )
                .with_span(*span)),
            },
            MetadataKey::Barline => match value {
                Value::String(kind)
                    if matches!(kind.as_str(), "|" | "||" | "|." | "dashed" | "dotted") =>
                {
                    Ok(MetadataValue::Barline(kind))
                }
                _ => Err(ErrorSource::Argument(
                    "Expected @barline \"|\", \"||\", \"|.\", \"dashed\", or \"dotted\"".into(),
                )
                .with_span(*span)),
            },
            MetadataKey::KeySignature => match value {
                Value::String(s) => {
                    let mut words = s.split_whitespace();
                    let tonic = words.next().ok_or_else(|| {
                        ErrorSource::Argument("Expected a tonic for key signature".to_string())
                            .with_span(*span)
                    })?;
                    let mode = words.next().unwrap_or("major").to_ascii_lowercase();
                    let minor = match mode.as_str() {
                        "major" => false,
                        "minor" => true,
                        _ => {
                            return Err(ErrorSource::Argument(format!(
                                "Unsupported key signature mode '{mode}'"
                            ))
                            .with_span(*span))
                        }
                    };
                    KeySignature::from_tonic(tonic, minor)
                        .map(MetadataValue::KeySignature)
                        .ok_or_else(|| {
                            ErrorSource::Argument(format!("Unsupported {mode} key signature '{s}'"))
                                .with_span(*span)
                        })
                }
                _ => Err(
                    ErrorSource::Type("Expected string for key signature".to_string())
                        .with_span(*span),
                ),
            },
            MetadataKey::Clef => match value {
                Value::String(s) => Clef::from_str(&s)
                    .map(MetadataValue::Clef)
                    .map_err(|e| e.with_span(*span)),
                _ => {
                    Err(ErrorSource::Type("Expected string for clef".to_string()).with_span(*span))
                }
            },
        }
    }

    /// Propagates octave information through a sequence of values.
    ///
    /// When a pitch is encountered, its octave becomes the default for subsequent
    /// pitch classes. This allows writing `[c4, d, e, f]` instead of `[c4, d4, e4, f4]`.
    fn propagate_implicit_octaves(&self, values: &mut Vec<Value>) {
        let mut last_octave: Option<i8> = None;
        for value in values {
            process_value_octaves(value, &mut last_octave);
        }
    }

    /// Executes a single statement and returns the result.
    ///
    /// Handles variable declarations, function definitions, return statements,
    /// metadata declarations, and expression statements.
    #[inline(never)]
    fn execute_statement(&mut self, statement: &SpannedStatement) -> EvalResult<Value> {
        self.charge(1, statement.span)?;
        match &statement.node {
            Statement::Expression(expr) => self.evaluate_expression(expr),
            Statement::VariableDeclaration { name, value, .. } => {
                let val = self.evaluate_expression(value)?;
                self.environment.define(name, val.clone());
                Ok(val)
            }
            Statement::ControlDeclaration { name, value, .. } => {
                let value = Value::Number(f64::from(value.node));
                self.environment.define(name, value.clone());
                Ok(value)
            }
            Statement::FunctionDeclaration {
                name, params, body, ..
            } => self.define_function_statement(name, params, body),
            Statement::Return { value, .. } => self.execute_return_statement(value.as_ref()),
            Statement::Metadata { key, value, .. } => {
                let mut result = self.execute_metadata_statement(key, value)?;
                if let Value::ContextChange(change) = &mut result {
                    match &mut change.value {
                        MetadataValue::Automation(gesture) => gesture.source = statement.span,
                        MetadataValue::String(label) if change.key == MetadataKey::Rehearsal => {
                            change.value = MetadataValue::Rehearsal(Box::new(Rehearsal {
                                label: std::mem::take(label),
                                source: statement.span,
                            }));
                        }
                        _ => {}
                    }
                }
                Ok(result)
            }
        }
    }

    #[inline(never)]
    fn define_function_statement(
        &mut self,
        name: &str,
        params: &[String],
        body: &[SpannedStatement],
    ) -> EvalResult<Value> {
        let captured_env = self.environment.capture_locals();
        let function = Value::Function {
            name: name.to_string(),
            params: params.to_vec(),
            body: body.to_vec(),
            captured_env,
        };
        self.environment.define(name, function.clone());
        Ok(function)
    }

    #[inline(never)]
    fn execute_return_statement(&mut self, value: Option<&SpannedExpression>) -> EvalResult<Value> {
        let val = if let Some(expr) = value {
            self.evaluate_expression(expr)?
        } else {
            Value::Nil
        };
        Err(EvalExit::Return(Box::new(val)))
    }

    #[inline(never)]
    fn execute_metadata_statement(
        &mut self,
        key: &str,
        value: &SpannedExpression,
    ) -> EvalResult<Value> {
        let mut evaluated_value = self.evaluate_expression(value)?;
        let metadata_key = MetadataKey::try_from(Value::String(key.to_string()))
            .map_err(|e| e.with_span(value.span))?;
        let mut time_offset = self.current_time_offset;
        if matches!(
            metadata_key,
            MetadataKey::Tempo
                | MetadataKey::TimeSignature
                | MetadataKey::Barline
                | MetadataKey::KeySignature
        ) {
            if let Value::Tuple(values) = &mut evaluated_value {
                if let [_, Value::Duration(position)] = values.as_slice() {
                    time_offset = position.fraction.checked(value.span)?;
                    evaluated_value = values.remove(0);
                }
            }
        }
        let metadata_value =
            self.create_metadata_value(&metadata_key, evaluated_value, &value.span)?;

        let change = ContextChange {
            key: metadata_key,
            value: metadata_value,
            time_offset,
        };
        Ok(Value::ContextChange(change))
    }

    fn append_part_event(
        &mut self,
        part: &mut Part,
        mut event: MusicalEvent,
        span: Span,
    ) -> Result<()> {
        event.offset = self.current_time_offset;
        self.current_time_offset = (event.offset + event.total_duration()).checked(span)?;
        part.add_event(event);
        Ok(())
    }

    fn append_staff_value(
        &mut self,
        staff: &mut Staff,
        value: Value,
        span: &crate::errors::Span,
    ) -> Result<()> {
        let (passage, changes) = match value {
            Value::MusicalEvent(_) | Value::List(_) | Value::Tuple(_) | Value::Scoped { .. } => {
                collect_passage(value, *span)?
            }
            Value::ContextChange(change) => {
                if !matches!(change.key, MetadataKey::Hairpin | MetadataKey::Ottava) {
                    check_print_scope(&change, *span)?;
                }
                if matches!(change.key, MetadataKey::Repeat | MetadataKey::Volta) {
                    return Err(ErrorSource::Music(
                        "Set @repeat and @volta in a timeline or movement.".into(),
                    )
                    .with_span(*span));
                }
                staff.add_context_change(change);

                return Ok(());
            }
            _ => return check_unused_music(&value, *span),
        };

        let start = self.current_time_offset;
        for change in changes {
            staff.add_context_change(shift_context_change(change, start, *span)?);
        }
        // All voices in a statement start together. The longest voice sets the next onset.
        let voices = match passage {
            Passage::Single(voice) => vec![voice],
            Passage::Parallel(voices) => voices,
        };
        staff
            .voices
            .resize_with(staff.voices.len().max(voices.len()), Voice::new);
        for (target, passage) in staff.voices.iter_mut().zip(voices) {
            self.current_time_offset = self
                .current_time_offset
                .max((start + passage.total_duration()).checked(*span)?);
            target
                .events
                .extend(passage.events.into_iter().map(|mut event| {
                    event.offset += start;
                    event
                }));
        }
        Ok(())
    }

    /// Evaluates an expression and returns its value.
    ///
    /// This is the core evaluation function that handles all expression types
    /// including literals, variables, function calls, control structures, and
    /// musical constructs.
    fn evaluate_expression(&mut self, expression: &SpannedExpression) -> EvalResult<Value> {
        self.charge(1, expression.span)?;
        match &expression.node {
            Expression::Literal(literal) => self.evaluate_literal_expr(literal, expression.span),
            Expression::Identifier(name) => self.evaluate_identifier_expr(name, expression.span),
            Expression::Binary {
                left,
                operator,
                right,
            } => self.evaluate_binary_expr(left, operator, right, expression.span),
            Expression::Unary { operator, operand } => {
                let val = self.evaluate_expression(operand)?;
                Ok(self.evaluate_unary_op(operator, &val, &expression.span)?)
            }
            Expression::Call {
                callee,
                args,
                kwargs,
            } => self.evaluate_call_expr(callee, args, kwargs, expression.span),
            Expression::Index { object, index } => {
                let object_val = self.evaluate_expression(object)?;
                let index_val = self.evaluate_expression(index)?;
                self.evaluate_index(&object_val, &index_val, &expression.span)
            }
            Expression::Lambda { params, body } => self.evaluate_lambda_expr(params, body),
            Expression::Pipe { left, right } => {
                self.evaluate_pipe_expr(left, right, expression.span)
            }
            Expression::List { elements, .. } => self.evaluate_list_expr(elements),
            Expression::Tuple { elements, .. } => self.evaluate_tuple_expr(elements),
            Expression::Set { elements, .. } => self.evaluate_set_expr(elements),
            Expression::Block { statements, .. } => {
                self.scoped(|this| this.execute_block(statements))
            }
            Expression::If {
                condition,
                then_branch,
                else_branch,
                ..
            } => {
                let condition_val = self.evaluate_expression(condition)?;

                if condition_val.is_truthy() {
                    self.evaluate_expression(then_branch)
                } else if let Some(else_expr) = else_branch {
                    self.evaluate_expression(else_expr)
                } else {
                    Ok(Value::Nil)
                }
            }
            Expression::For {
                variable,
                iterable,
                body,
            } => self.evaluate_for_expr(variable, iterable, body, expression.span),
            Expression::While { condition, body } => {
                self.evaluate_while_expr(condition, body, expression.span)
            }
            Expression::PitchClassSet { classes, .. } => {
                let pitch_classes: Vec<PitchClass> =
                    classes.iter().map(|&n| PitchClass::new(n)).collect();
                Ok(Value::PitchClassSet(PitchClassSet::new(pitch_classes)))
            }

            Expression::MusicalEvent { .. }
            | Expression::Part { .. }
            | Expression::Staff { .. }
            | Expression::Timeline { .. }
            | Expression::Movement { .. }
            | Expression::Score { .. } => self.evaluate_music(expression),
        }
    }

    #[inline(never)]
    fn evaluate_literal_expr(&mut self, literal: &Literal, span: Span) -> EvalResult<Value> {
        if let Literal::String(value) = literal {
            self.charge(value.len(), span)?;
        }
        Ok(SpannedLiteral {
            node: literal.clone(),
            span,
        }
        .try_into()?)
    }

    #[inline(never)]
    fn evaluate_identifier_expr(&mut self, name: &str, span: Span) -> EvalResult<Value> {
        let work = self
            .environment
            .get(name)
            .ok_or_else(|| {
                ErrorSource::Runtime(format!("Undefined variable '{name}'")).with_span(span)
            })?
            .clone_work();
        self.charge(work, span)?;
        Ok(self.environment.get(name).cloned().unwrap())
    }

    #[inline(never)]
    fn evaluate_binary_expr(
        &mut self,
        left: &SpannedExpression,
        operator: &BinaryOp,
        right: &SpannedExpression,
        span: Span,
    ) -> EvalResult<Value> {
        let left_val = self.evaluate_expression(left)?;
        match (operator, &left_val) {
            (BinaryOp::And, Value::Boolean(false)) | (BinaryOp::Or, Value::Boolean(true)) => {
                return Ok(left_val)
            }
            _ => {}
        }
        let right_val = self.evaluate_expression(right)?;
        Ok(self.evaluate_binary_op(&left_val, operator, &right_val, &span)?)
    }

    #[inline(never)]
    fn evaluate_call_expr(
        &mut self,
        callee: &SpannedExpression,
        args: &[SpannedExpression],
        kwargs: &[(String, SpannedExpression)],
        span: Span,
    ) -> EvalResult<Value> {
        let function = self.evaluate_expression(callee)?;
        let arg_values: EvalResult<Vec<Value>> = args
            .iter()
            .map(|arg| self.evaluate_expression(arg))
            .collect();
        let arg_values = arg_values?;

        let kwarg_values: EvalResult<Vec<(String, Value)>> = kwargs
            .iter()
            .map(|(name, expr)| Ok((name.clone(), self.evaluate_expression(expr)?)))
            .collect();
        let kwarg_values = kwarg_values?;

        self.call_function(&function, &arg_values, &kwarg_values, &span)
    }

    #[inline(never)]
    fn evaluate_lambda_expr(
        &mut self,
        params: &[String],
        body: &[SpannedStatement],
    ) -> EvalResult<Value> {
        let captured_env = self.environment.capture_locals();
        Ok(Value::Function {
            name: "<lambda>".to_string(),
            params: params.to_vec(),
            body: body.to_vec(),
            captured_env,
        })
    }

    #[inline(never)]
    fn evaluate_list_expr(&mut self, elements: &[SpannedExpression]) -> EvalResult<Value> {
        let values: EvalResult<Vec<Value>> = elements
            .iter()
            .map(|elem| self.evaluate_expression(elem))
            .collect();
        let mut values = values?;
        self.propagate_implicit_octaves(&mut values);
        Ok(Value::List(values))
    }

    #[inline(never)]
    fn evaluate_tuple_expr(&mut self, elements: &[SpannedExpression]) -> EvalResult<Value> {
        let values: EvalResult<Vec<Value>> = elements
            .iter()
            .map(|elem| self.evaluate_expression(elem))
            .collect();
        let mut values = values?;
        self.propagate_implicit_octaves(&mut values);

        if values.iter().all(|v| matches!(v, Value::Pitch(_))) {
            let pitches: Vec<Pitch> = values
                .into_iter()
                .map(|v| match v {
                    Value::Pitch(p) => p,
                    _ => unreachable!(),
                })
                .collect();
            Ok(Value::Chord(Chord { pitches }))
        } else {
            Ok(Value::Tuple(values))
        }
    }

    #[inline(never)]
    fn evaluate_set_expr(&mut self, elements: &[SpannedExpression]) -> EvalResult<Value> {
        let values: EvalResult<Vec<Value>> = elements
            .iter()
            .map(|elem| self.evaluate_expression(elem))
            .collect();
        Ok(Value::Set(dedup_values(values?)))
    }

    #[inline(never)]
    fn evaluate_pipe_expr(
        &mut self,
        left: &SpannedExpression,
        right: &SpannedExpression,
        span: Span,
    ) -> EvalResult<Value> {
        let left_val = self.evaluate_expression(left)?;
        match right {
            Spanned {
                node:
                    Expression::Call {
                        callee,
                        args,
                        kwargs,
                    },
                ..
            } => {
                let function = self.evaluate_expression(callee)?;
                let mut arg_values = vec![left_val];
                for arg in args {
                    arg_values.push(self.evaluate_expression(arg)?);
                }

                let kwarg_values: EvalResult<Vec<(String, Value)>> = kwargs
                    .iter()
                    .map(|(name, expr)| Ok((name.clone(), self.evaluate_expression(expr)?)))
                    .collect();
                let kwarg_values = kwarg_values?;
                self.call_function(&function, &arg_values, &kwarg_values, &span)
            }
            _ => Err(
                ErrorSource::Runtime("Pipe right side must be a function call".to_string())
                    .with_span(span)
                    .into(),
            ),
        }
    }

    #[inline(never)]
    fn evaluate_for_expr(
        &mut self,
        variable: &str,
        iterable: &SpannedExpression,
        body: &SpannedExpression,
        span: Span,
    ) -> EvalResult<Value> {
        let iterable_val = self.evaluate_expression(iterable)?;
        match iterable_val {
            Value::List(items) => self.scoped(|this| {
                let mut results = Vec::with_capacity(items.len());
                for item in items {
                    this.environment.define(variable, item);
                    results.push(this.evaluate_expression(body)?);
                }
                Ok(Value::List(results))
            }),
            _ => Err(
                ErrorSource::Runtime("For loop requires iterable".to_string())
                    .with_span(span)
                    .into(),
            ),
        }
    }

    #[inline(never)]
    fn evaluate_while_expr(
        &mut self,
        condition: &SpannedExpression,
        body: &SpannedExpression,
        span: Span,
    ) -> EvalResult<Value> {
        let mut results = Vec::new();
        let mut iterations = 0;
        const MAX_ITERATIONS: usize = 10000;

        while iterations < MAX_ITERATIONS {
            let condition_val = self.evaluate_expression(condition)?;
            if !condition_val.is_truthy() {
                break;
            }

            results.push(self.evaluate_expression(body)?);
            iterations += 1;
        }

        if iterations >= MAX_ITERATIONS {
            return Err(
                ErrorSource::Runtime("While loop exceeded maximum iterations".to_string())
                    .with_span(span)
                    .into(),
            );
        }

        Ok(Value::List(results))
    }

    #[inline(never)]
    fn evaluate_music(&mut self, expression: &SpannedExpression) -> EvalResult<Value> {
        match &expression.node {
            Expression::MusicalEvent {
                duration,
                pitches,
                dynamic,
                attributes,
                ..
            } => {
                let duration_val = self.evaluate_expression(duration)?;
                let pitches_val = self.evaluate_expression(pitches)?;

                let duration = match duration_val {
                    Value::Duration(d) => d,
                    _ => {
                        return Err(ErrorSource::Runtime("Expected duration".to_string())
                            .with_span(expression.span)
                            .into())
                    }
                };

                let source = match &pitches_val {
                    Value::Pitch(_) | Value::Chord(_) | Value::Tuple(_) => {
                        self.note_source(pitches)
                    }
                    _ => None,
                };
                let content = match pitches_val {
                    Value::Pitch(p) => EventContent::Note(p),
                    Value::Chord(c) => EventContent::Chord(c),
                    Value::Rest => EventContent::Rest,
                    Value::List(elements) => {
                        let mut events = Vec::new();
                        let mut current_offset = Fraction::new(0, 1);

                        let authored = match &pitches.node {
                            Expression::List { elements, .. } => elements.as_slice(),
                            _ => &[],
                        };
                        let source_at = |index| {
                            let origin = authored.get(index).unwrap_or(pitches.as_ref());
                            self.note_source(origin)
                        };
                        for (index, element) in elements.into_iter().enumerate() {
                            match element {
                                Value::MusicalEvent(mut event) => {
                                    event.offset = current_offset;
                                    current_offset = (current_offset + event.total_duration())
                                        .checked(expression.span)?;
                                    events.push(event);
                                }
                                Value::Pitch(pitch) => {
                                    let mut event = MusicalEvent::note(pitch, duration);
                                    event.source = source_at(index);
                                    event.offset = current_offset;
                                    events.push(event);
                                    current_offset = (current_offset + duration.fraction)
                                        .checked(expression.span)?;
                                }
                                Value::Rest => {
                                    let mut rest_event = MusicalEvent::rest(duration);
                                    rest_event.offset = current_offset;
                                    events.push(rest_event);
                                    current_offset = (current_offset + duration.fraction)
                                        .checked(expression.span)?;
                                }
                                Value::Chord(chord) => {
                                    let mut chord_event = MusicalEvent::chord(chord, duration);
                                    chord_event.source = source_at(index);
                                    chord_event.offset = current_offset;
                                    events.push(chord_event);
                                    current_offset = (current_offset + duration.fraction)
                                        .checked(expression.span)?;
                                }
                                _ => {
                                    let message =
                                        "Expected musical event, pitch, chord or rest in sequence";
                                    return Err(ErrorSource::Runtime(message.into())
                                        .with_span(expression.span)
                                        .into());
                                }
                            }
                        }

                        EventContent::Sequence(events)
                    }
                    Value::Tuple(pitches) => {
                        let pitch_vec: EvalResult<Vec<Pitch>> = pitches
                            .into_iter()
                            .map(|p| match p {
                                Value::Pitch(pitch) => Ok(pitch),
                                _ => Err(ErrorSource::Runtime(
                                    "Expected pitch in tuple chord".to_string(),
                                )
                                .with_span(expression.span)
                                .into()),
                            })
                            .collect();
                        EventContent::Chord(Chord {
                            pitches: pitch_vec?,
                        })
                    }
                    _ => {
                        return Err(ErrorSource::Runtime(
                            "Expected pitch, chord, or list of pitches".to_string(),
                        )
                        .with_span(expression.span)
                        .into())
                    }
                };

                let mut event = MusicalEvent {
                    duration,
                    content,
                    dynamic: None,
                    attributes: Vec::new(),
                    offset: Fraction::new(0, 1),
                    source,
                    anchor: None,
                };

                if let Some(dyn_expr) = dynamic {
                    let dyn_val = self.evaluate_expression(dyn_expr)?;
                    if let Value::Dynamic(d) = dyn_val {
                        event.dynamic = Some(d);
                    }
                }

                for attr_expr in attributes {
                    let attr_val = self.evaluate_expression(attr_expr)?;
                    if let Value::Attribute(a) = attr_val {
                        event.attributes.push(a);
                    }
                }

                Ok(Value::MusicalEvent(event))
            }
            Expression::Part { name, body, .. } => {
                let part_name = if let Some(name_expr) = name {
                    let name_val = self.evaluate_expression(name_expr)?;
                    match name_val {
                        Value::String(s) => Some(s),
                        _ => None,
                    }
                } else {
                    None
                };

                let mut part = Part::new(part_name);
                let mut direct_gesture = None;
                if self.trace_source && self.call_depth == 0 {
                    part.source = Some(Box::new(expression.span));
                }
                self.musical_body(body, |this, value, span| {
                    match value {
                        Value::MusicalEvent(event) => {
                            this.append_part_event(&mut part, event, span)?
                        }
                        Value::Staff(staff) => part.add_staff(staff),
                        Value::ContextChange(change) => {
                            if change.key == MetadataKey::Automation && !part.staves.is_empty() {
                                return Err(ErrorSource::Music(
                                    "Set @automation at the start of a part before any staff."
                                        .into(),
                                )
                                .with_span(span));
                            }
                            match (&change.key, &change.value) {
                                (MetadataKey::Repeat | MetadataKey::Volta, _) => {
                                    return Err(ErrorSource::Music(
                                        "Set @repeat and @volta in a timeline or movement.".into(),
                                    )
                                    .with_span(span));
                                }
                                (MetadataKey::Instrument, MetadataValue::String(name)) => {
                                    part.set_instrument(name.clone())
                                }
                                (MetadataKey::Channel, MetadataValue::Number(channel)) => {
                                    part.set_channel(*channel as u8)
                                }
                                (MetadataKey::Offset, MetadataValue::Number(offset)) => {
                                    part.set_offset(Fraction::from_decimal(*offset, span)?);
                                }
                                (MetadataKey::Offset, MetadataValue::Offset(offset)) => {
                                    part.set_offset(*offset);
                                }
                                (
                                    MetadataKey::TransposeInstrument
                                    | MetadataKey::MidiProgram
                                    | MetadataKey::MidiEvent
                                    | MetadataKey::Automation
                                    | MetadataKey::Harmonics
                                    | MetadataKey::Synth
                                    | MetadataKey::Page
                                    | MetadataKey::HeadingFont,
                                    _,
                                ) if change.time_offset.numerator != 0 => {
                                    return Err(ErrorSource::Music(format!(
                                        "Set @{} at the start of a part",
                                        change.key
                                    ))
                                    .with_span(span));
                                }
                                _ => {}
                            }
                            part.add_context_change(change);
                        }
                        Value::List(_) | Value::Tuple(_) | Value::Scoped { .. } => {
                            let (passage, changes) = collect_passage(value, span)?;
                            match passage {
                                Passage::Single(voice) => {
                                    let start = this.current_time_offset;
                                    for change in changes {
                                        if change.key != MetadataKey::Automation {
                                            direct_gesture.get_or_insert(span);
                                        }
                                        let local = shift_context_change(change, start, span)?;
                                        part.add_context_change(local);
                                    }
                                    for event in voice.events {
                                        this.append_part_event(&mut part, event, span)?;
                                    }
                                }
                                Passage::Parallel(voices) => {
                                    part.add_staff(Staff {
                                        number: (part.staves.len() + 1) as u32,
                                        voices,
                                        context_changes: changes,
                                    });
                                }
                            }
                        }
                        _ => check_unused_music(&value, span)?,
                    }
                    Ok(())
                })?;
                if let Some(span) = direct_gesture.filter(|_| !part.staves.is_empty()) {
                    return Err(ErrorSource::Music(
                        "Put the scoped phrase in its own staff, or use @hairpin or @ottava on the part to affect every staff.".into(),
                    )
                    .with_span(span)
                    .into());
                }
                part.total_duration().checked(expression.span)?;
                prepare_part(&mut part, expression.span)?;
                Ok(Value::Part(part))
            }
            Expression::Staff { number, body, .. } => {
                let number_val = self.evaluate_expression(number)?;
                let number = match number_val {
                    Value::Number(n)
                        if n.is_finite()
                            && n >= 0.0
                            && n <= f64::from(u32::MAX)
                            && n.fract() == 0.0 =>
                    {
                        n as u32
                    }
                    Value::Number(_) => {
                        return Err(ErrorSource::Runtime(
                            "Staff number must be a non-negative integer".to_string(),
                        )
                        .with_span(expression.span)
                        .into())
                    }
                    _ => {
                        return Err(
                            ErrorSource::Runtime("Expected number for staff".to_string())
                                .with_span(expression.span)
                                .into(),
                        )
                    }
                };

                let mut staff = Staff::new(number);
                self.musical_body(body, |this, value, span| {
                    this.append_staff_value(&mut staff, value, &span)
                })?;
                Ok(Value::Staff(staff))
            }
            Expression::Timeline { body, .. } => {
                let mut timeline = Timeline::default();
                self.musical_body(body, |_, value, span| {
                    match value {
                        Value::Part(part) => timeline.add_part(part),
                        Value::List(parts) => {
                            for value in parts {
                                if let Value::Part(part) = value {
                                    timeline.add_part(part);
                                } else {
                                    check_unused_music(&value, span)?;
                                }
                            }
                        }
                        Value::ContextChange(change) => {
                            check_print_scope(&change, span)?;
                            timeline.add_context_change(change);
                        }
                        _ => check_unused_music(&value, span)?,
                    }
                    Ok(())
                })?;
                crate::core::context::apply_pitch_overrides(&mut timeline, expression.span)?;
                Ok(Value::Timeline(timeline))
            }
            Expression::Movement { name, body, .. } => {
                let movement_name = if let Some(name_expr) = name {
                    let name_val = self.evaluate_expression(name_expr)?;
                    match name_val {
                        Value::String(s) => Some(s),
                        _ => None,
                    }
                } else {
                    None
                };

                let mut movement = Movement::new(movement_name);
                let mut first_timeline = None;
                let block = matches!(body.node, Expression::Block { .. });
                self.musical_body(body, |_, value, span| {
                    match value {
                        Value::Timeline(timeline) => {
                            claim_timeline(&mut first_timeline, span)?;
                            movement.set_timeline(timeline);
                        }
                        Value::ContextChange(change) => {
                            check_print_scope(&change, span)?;
                            movement.add_context_change(change);
                        }
                        _ if block => check_unused_music(&value, span)?,
                        _ => {
                            return Err(ErrorSource::Runtime(
                                "Movement body must contain a timeline or context changes".into(),
                            )
                            .with_span(span))
                        }
                    }
                    Ok(())
                })?;
                Ok(Value::Movement(movement))
            }
            Expression::Score { name, body, .. } => {
                let score_name = if let Some(name_expr) = name {
                    let name_val = self.evaluate_expression(name_expr)?;
                    match name_val {
                        Value::String(s) => Some(s),
                        _ => None,
                    }
                } else {
                    None
                };

                let mut score = Score {
                    name: score_name,
                    ..Score::default()
                };
                let mut first_timeline = None;
                self.musical_body(body, |_, value, span| {
                    let values = match value {
                        Value::List(values) => values,
                        value => vec![value],
                    };
                    for value in values {
                        match value {
                            Value::Timeline(timeline) => {
                                claim_timeline(&mut first_timeline, span)?;
                                score.set_timeline(timeline);
                            }
                            Value::Movement(movement) => score.add_movement(movement),
                            Value::ContextChange(change) => {
                                check_part_scope(&change, span)?;
                                score.add_context_change(change)
                            }
                            _ => check_unused_music(&value, span)?,
                        }
                    }
                    Ok(())
                })?;
                score.total_duration().checked(expression.span)?;
                context::check_rehearsals(&score)?;
                Ok(Value::Score(score))
            }
            _ => unreachable!("Only musical expressions are dispatched here"),
        }
    }

    fn note_source(&self, expression: &SpannedExpression) -> Option<Box<NoteSource>> {
        self.trace_source.then(|| {
            Box::new(NoteSource {
                authored: expression.span,
                transformation: None,
                occurrence: None,
            })
        })
    }

    /// Evaluates a binary operation between two values.
    ///
    /// Handles arithmetic, comparison, logical, and musical operations
    /// like transposition and duration arithmetic.
    #[inline(never)]
    fn evaluate_binary_op(
        &mut self,
        left: &Value,
        operator: &BinaryOp,
        right: &Value,
        span: &crate::errors::Span,
    ) -> Result<Value> {
        match (left, operator, right) {
            // Arithmetic operations
            (Value::Number(a), BinaryOp::Add, Value::Number(b)) => Ok(Value::Number(a + b)),
            (Value::Number(a), BinaryOp::Subtract, Value::Number(b)) => Ok(Value::Number(a - b)),
            (Value::Number(a), BinaryOp::Multiply, Value::Number(b)) => Ok(Value::Number(a * b)),
            (Value::Number(a), BinaryOp::Divide, Value::Number(b)) => {
                if *b == 0.0 {
                    Err(ErrorSource::Runtime("Division by zero".to_string()).with_span(*span))
                } else {
                    Ok(Value::Number(a / b))
                }
            }
            (Value::Number(_), BinaryOp::Modulo, Value::Number(b)) if *b == 0.0 => {
                Err(ErrorSource::Runtime("Modulo by zero".into()).with_span(*span))
            }
            (Value::Number(a), BinaryOp::Modulo, Value::Number(b)) => Ok(Value::Number(a % b)),

            // String concatenation
            (Value::String(a), BinaryOp::Add, Value::String(b)) => {
                self.charge(a.len() + b.len(), *span)?;
                Ok(Value::String(format!("{a}{b}")))
            }

            // List operations
            (Value::List(a), BinaryOp::Add, Value::List(b)) => {
                self.charge(a.iter().chain(b).map(Value::clone_work).sum(), *span)?;
                let mut result = a.clone();
                result.extend(b.iter().cloned());
                Ok(Value::List(result))
            }
            (Value::List(a), BinaryOp::Multiply, Value::Number(n)) => {
                if *n < 0.0 || n.fract() != 0.0 {
                    return Err(ErrorSource::Argument(
                        "List repetition count must be a non-negative integer".into(),
                    )
                    .with_span(*span));
                }
                let n = *n as usize;
                if a.is_empty() {
                    return Ok(Value::List(Vec::new()));
                }
                let work: usize = a.iter().map(Value::clone_work).sum();
                self.charge(work.saturating_mul(n), *span)?;
                let count = a.len() * n;
                let mut result = Vec::with_capacity(count);
                for _ in 0..n {
                    result.extend(a.iter().cloned());
                }
                Ok(Value::List(result))
            }

            // Duration operations
            (Value::Duration(a), BinaryOp::Add, Value::Duration(b)) => {
                Ok(Value::Duration(Duration {
                    fraction: (a + b).fraction.checked(*span)?,
                }))
            }
            (Value::Duration(a), BinaryOp::Subtract, Value::Duration(b)) => {
                if a.fraction <= b.fraction {
                    return Err(ErrorSource::Music(
                        "Duration subtraction must leave a positive duration".into(),
                    )
                    .with_span(*span));
                }
                Ok(Value::Duration(Duration {
                    fraction: (a.fraction - b.fraction).checked(*span)?,
                }))
            }
            (Value::Duration(a), BinaryOp::Multiply, Value::Number(b)) => {
                if !b.is_finite() || *b < 0.0 {
                    return Err(ErrorSource::Music(
                        "Duration multiplier must be a non-negative finite number".into(),
                    )
                    .with_span(*span));
                }
                let scaled = if b.fract() == 0.0 && *b <= f64::from(u32::MAX) {
                    (a * (*b as u32)).fraction.checked(*span)?
                } else {
                    let factor = Fraction::from_decimal(*b, *span)?;
                    (a.fraction * factor).checked(*span)?
                };
                Ok(Value::Duration(Duration { fraction: scaled }))
            }
            (Value::Duration(a), BinaryOp::Divide, Value::Number(b)) => {
                if !b.is_finite() || *b <= 0.0 {
                    return Err(ErrorSource::Music(
                        "Duration divisor must be a positive finite number".into(),
                    )
                    .with_span(*span));
                }
                let factor = Fraction::from_decimal(*b, *span)?;
                if factor.numerator == 0 {
                    return Err(ErrorSource::Runtime("Division by zero".into()).with_span(*span));
                }
                Ok(Value::Duration(Duration {
                    fraction: (a.fraction / factor).checked(*span)?,
                }))
            }
            (Value::Duration(a), BinaryOp::Divide, Value::Duration(b)) => {
                if b.fraction.numerator == 0 {
                    return Err(ErrorSource::Runtime("Division by zero".into()).with_span(*span));
                }
                let num = f64::from(a.fraction.numerator) * f64::from(b.fraction.denominator);
                let den = f64::from(a.fraction.denominator) * f64::from(b.fraction.numerator);
                Ok(Value::Number(num / den))
            }

            // Set & PitchClassSet algebra
            (Value::PitchClassSet(a), BinaryOp::Add, Value::PitchClassSet(b)) => {
                let mut classes = a.classes.clone();
                classes.extend(b.classes.iter().copied());
                Ok(Value::PitchClassSet(PitchClassSet { classes }))
            }
            (Value::PitchClassSet(a), BinaryOp::Subtract, Value::PitchClassSet(b)) => {
                let classes = a
                    .classes
                    .iter()
                    .copied()
                    .filter(|pc| !b.classes.contains(pc))
                    .collect();
                Ok(Value::PitchClassSet(PitchClassSet { classes }))
            }
            (Value::PitchClassSet(a), BinaryOp::Intersection, Value::PitchClassSet(b)) => {
                let classes = a
                    .classes
                    .iter()
                    .copied()
                    .filter(|pc| b.classes.contains(pc))
                    .collect();
                Ok(Value::PitchClassSet(PitchClassSet { classes }))
            }
            (Value::Set(a), BinaryOp::Add, Value::Set(b)) => {
                self.charge(a.len() + b.len(), *span)?;
                let mut combined = a.clone();
                combined.extend(b.iter().cloned());
                Ok(Value::Set(dedup_values(combined)))
            }
            (Value::Set(a), BinaryOp::Subtract, Value::Set(b)) => {
                let filtered = a.iter().filter(|item| !b.contains(item)).cloned().collect();
                Ok(Value::Set(filtered))
            }
            (Value::Set(a), BinaryOp::Intersection, Value::Set(b)) => {
                let intersected = a.iter().filter(|item| b.contains(item)).cloned().collect();
                Ok(Value::Set(intersected))
            }
            (Value::PitchClassSet(a), BinaryOp::Add, Value::Set(b)) if b.is_empty() => {
                Ok(Value::PitchClassSet(a.clone()))
            }
            (Value::Set(a), BinaryOp::Add, Value::PitchClassSet(b)) if a.is_empty() => {
                Ok(Value::PitchClassSet(b.clone()))
            }
            (Value::PitchClassSet(a), BinaryOp::Subtract, Value::Set(b)) if b.is_empty() => {
                Ok(Value::PitchClassSet(a.clone()))
            }
            (Value::PitchClassSet(_), BinaryOp::Intersection, Value::Set(b)) if b.is_empty() => {
                Ok(Value::Set(Vec::new()))
            }
            (Value::Set(a), BinaryOp::Intersection, Value::PitchClassSet(_)) if a.is_empty() => {
                Ok(Value::Set(Vec::new()))
            }

            // Pitch transposition
            (Value::Pitch(p), BinaryOp::Add, Value::Number(n)) => {
                Ok(Value::Pitch(p.transpose(semitone_count(*n, *span)?)))
            }
            (Value::Pitch(p), BinaryOp::Subtract, Value::Number(n)) => {
                Ok(Value::Pitch(p.transpose(semitone_count(-n, *span)?)))
            }

            // Pitch class transposition
            (Value::PitchClass(pc), BinaryOp::Add, Value::Number(n)) => {
                Ok(Value::PitchClass(pc.transpose(semitone_count(*n, *span)?)))
            }
            (Value::PitchClass(pc), BinaryOp::Subtract, Value::Number(n)) => {
                Ok(Value::PitchClass(pc.transpose(semitone_count(-n, *span)?)))
            }

            // Pitch class set transposition
            // Part concatenation
            (Value::Part(a), BinaryOp::Add, Value::Part(b)) => {
                self.charge(a.total_event_count() + b.total_event_count(), *span)?;
                let mut part = a.merge(b);
                part.total_duration().checked(*span)?;
                prepare_part(&mut part, *span)?;
                Ok(Value::Part(part))
            }

            // Pitch class set transposition
            (Value::PitchClassSet(pcs), BinaryOp::Add, Value::Number(n)) => Ok(
                Value::PitchClassSet(pcs.transpose(semitone_count(*n, *span)?)),
            ),
            (Value::PitchClassSet(pcs), BinaryOp::Subtract, Value::Number(n)) => Ok(
                Value::PitchClassSet(pcs.transpose(semitone_count(-n, *span)?)),
            ),

            // Comparison operations
            (Value::Number(a), BinaryOp::Equal, Value::Number(b)) => Ok(Value::Boolean(a == b)),
            (Value::Number(a), BinaryOp::NotEqual, Value::Number(b)) => Ok(Value::Boolean(a != b)),
            (Value::Number(a), BinaryOp::Less, Value::Number(b)) => Ok(Value::Boolean(a < b)),
            (Value::Number(a), BinaryOp::Greater, Value::Number(b)) => Ok(Value::Boolean(a > b)),
            (Value::Number(a), BinaryOp::LessEqual, Value::Number(b)) => Ok(Value::Boolean(a <= b)),
            (Value::Number(a), BinaryOp::GreaterEqual, Value::Number(b)) => {
                Ok(Value::Boolean(a >= b))
            }

            (Value::String(a), BinaryOp::Equal, Value::String(b)) => Ok(Value::Boolean(a == b)),
            (Value::String(a), BinaryOp::NotEqual, Value::String(b)) => Ok(Value::Boolean(a != b)),

            (Value::Boolean(a), BinaryOp::Equal, Value::Boolean(b)) => Ok(Value::Boolean(a == b)),
            (Value::Boolean(a), BinaryOp::NotEqual, Value::Boolean(b)) => {
                Ok(Value::Boolean(a != b))
            }

            (
                Value::PitchClassSet(a),
                op @ (BinaryOp::Equal | BinaryOp::NotEqual),
                Value::PitchClassSet(b),
            ) => Ok(Value::Boolean((a == b) == matches!(op, BinaryOp::Equal))),
            (Value::Set(a), op @ (BinaryOp::Equal | BinaryOp::NotEqual), Value::Set(b)) => {
                let eq = a.len() == b.len() && a.iter().all(|item| b.contains(item));
                Ok(Value::Boolean(eq == matches!(op, BinaryOp::Equal)))
            }

            (a, operation @ (BinaryOp::Equal | BinaryOp::NotEqual), b)
                if matches!(
                    (a, b),
                    (Value::Pitch(_), Value::Pitch(_))
                        | (Value::PitchClass(_), Value::PitchClass(_))
                        | (Value::Duration(_), Value::Duration(_))
                        | (Value::Chord(_), Value::Chord(_))
                        | (Value::Dynamic(_), Value::Dynamic(_))
                        | (Value::Attribute(_), Value::Attribute(_))
                        | (Value::List(_), Value::List(_))
                        | (Value::Tuple(_), Value::Tuple(_))
                        | (Value::Nil, Value::Nil)
                        | (Value::Rest, _)
                        | (_, Value::Rest)
                ) =>
            {
                self.charge(a.clone_work().min(b.clone_work()), *span)?;
                Ok(Value::Boolean(
                    (a == b) == matches!(operation, BinaryOp::Equal),
                ))
            }

            // Logical operations
            (Value::Boolean(a), BinaryOp::And, Value::Boolean(b)) => Ok(Value::Boolean(*a && *b)),
            (Value::Boolean(a), BinaryOp::Or, Value::Boolean(b)) => Ok(Value::Boolean(*a || *b)),

            _ => Err(ErrorSource::Type(format!(
                "Unsupported operation: {} {:?} {}",
                left.type_name(),
                operator,
                right.type_name()
            ))
            .with_span(*span)),
        }
    }

    /// Evaluates a unary operation on a value.
    ///
    /// Supports negation for numbers and logical NOT for booleans.
    #[inline(never)]
    fn evaluate_unary_op(
        &self,
        operator: &UnaryOp,
        operand: &Value,
        span: &crate::errors::Span,
    ) -> Result<Value> {
        match (operator, operand) {
            (UnaryOp::Minus, Value::Number(n)) => Ok(Value::Number(-n)),
            (UnaryOp::Not, Value::Boolean(b)) => Ok(Value::Boolean(!b)),
            (UnaryOp::Not, val) => Ok(Value::Boolean(!val.is_truthy())),
            _ => Err(ErrorSource::Type(format!(
                "Unsupported unary operation: {:?} {}",
                operator,
                operand.type_name()
            ))
            .with_span(*span)),
        }
    }

    /// Calls a function (user-defined or builtin) with the given arguments.
    ///
    /// For user-defined functions, creates a new scope, binds parameters,
    /// and executes the function body. For builtin functions, delegates
    /// to the builtin registry.
    #[inline(never)]
    fn call_function(
        &mut self,
        function: &Value,
        args: &[Value],
        kwargs: &[(String, Value)],
        span: &Span,
    ) -> EvalResult<Value> {
        const MAX_CALL_DEPTH: usize = 16;
        match function {
            Value::Function {
                params,
                body,
                captured_env,
                ..
            } => {
                if !kwargs.is_empty() {
                    return Err(ErrorSource::Argument(
                        "User-defined functions take positional arguments".into(),
                    )
                    .with_span(*span)
                    .into());
                }
                if args.len() != params.len() {
                    return Err(ErrorSource::Runtime(format!(
                        "Expected {} arguments, got {}",
                        params.len(),
                        args.len()
                    ))
                    .with_span(*span)
                    .into());
                }
                if self.call_depth >= MAX_CALL_DEPTH {
                    return Err(ErrorSource::Runtime("Function call depth exceeded".into())
                        .with_span(*span)
                        .into());
                }
                self.call_depth += 1;
                let result = self.scoped(|this| {
                    for (name, value) in captured_env {
                        this.charge(value.clone_work(), *span)?;
                        this.environment.define(name, value.clone());
                    }
                    for (param, arg) in params.iter().zip(args) {
                        this.charge(arg.clone_work(), *span)?;
                        this.environment.define(param, arg.clone());
                    }
                    this.execute_block(body)
                });
                self.call_depth -= 1;
                match result {
                    Err(EvalExit::Return(value)) => Ok(*value),
                    result => result,
                }
            }
            Value::BuiltinFunction(name) => {
                let value = if let Some(call) = self.environment.builtins.contextual(name) {
                    if self.call_depth >= MAX_CALL_DEPTH {
                        return Err(ErrorSource::Runtime("Function call depth exceeded".into())
                            .with_span(*span)
                            .into());
                    }
                    self.call_depth += 1;
                    let result = call(self, args, kwargs, *span);
                    self.call_depth -= 1;
                    result?
                } else {
                    self.environment.builtins.call(name, args, kwargs, span)?
                };
                self.charge(value.clone_work(), *span)?;
                Ok(value)
            }
            _ => Err(ErrorSource::Runtime("Not a function".into())
                .with_span(*span)
                .into()),
        }
    }

    #[inline(never)]
    fn evaluate_index(&mut self, object: &Value, index: &Value, span: &Span) -> EvalResult<Value> {
        let Value::Number(idx) = index else {
            return Err(ErrorSource::Type("Index must be an integer".into())
                .with_span(*span)
                .into());
        };
        if idx.fract() != 0.0 || !idx.is_finite() {
            return Err(ErrorSource::Argument("Index must be an integer".into())
                .with_span(*span)
                .into());
        }
        let resolve = |len: usize| -> Result<usize> {
            let len_i = len as i64;
            let raw = *idx as i64;
            let resolved = if raw < 0 { len_i + raw } else { raw };
            if resolved < 0 || resolved >= len_i {
                Err(
                    ErrorSource::Argument(format!("Index {raw} out of bounds for length {len}"))
                        .with_span(*span),
                )
            } else {
                Ok(resolved as usize)
            }
        };
        let value = match object {
            Value::List(items) | Value::Tuple(items) => {
                let i = resolve(items.len())?;
                items[i].clone()
            }
            Value::Chord(chord) => {
                let i = resolve(chord.pitches.len())?;
                Value::Pitch(chord.pitches[i])
            }
            Value::String(text) => {
                let count = text.chars().count();
                let i = resolve(count)?;
                let ch = text.chars().nth(i).unwrap();
                Value::String(ch.to_string())
            }
            _ => {
                return Err(
                    ErrorSource::Type(format!("Cannot index into {}", object.type_name()))
                        .with_span(*span)
                        .into(),
                );
            }
        };
        self.charge(value.clone_work(), *span)?;
        Ok(value)
    }
}

fn dedup_values(values: Vec<Value>) -> Vec<Value> {
    let mut unique = Vec::with_capacity(values.len());
    for value in values {
        if !unique.contains(&value) {
            unique.push(value);
        }
    }
    unique
}

fn semitone_count(number: f64, span: Span) -> Result<i32> {
    if number.fract() != 0.0 || !(f64::from(i32::MIN)..=f64::from(i32::MAX)).contains(&number) {
        return Err(
            ErrorSource::Argument("Transposition must be a signed 32-bit integer".into())
                .with_span(span),
        );
    }
    Ok(number as i32)
}

pub(crate) fn prepare_part(part: &mut Part, span: Span) -> Result<()> {
    crate::core::dynamics::prepare(part)?;
    if crate::spectra::Patch::for_part(part).is_some() {
        let mut sounds = part
            .context_changes
            .iter()
            .filter(|change| matches!(change.key, MetadataKey::Harmonics | MetadataKey::Synth));
        if sounds
            .next()
            .is_some_and(|change| change.time_offset.numerator != 0)
            || sounds.next().is_some()
        {
            return Err(ErrorSource::Music(
                "A Spectra patch includes harmonics. Use one @synth at the start of the part."
                    .into(),
            )
            .with_span(span));
        }
    }
    crate::spectra::automation::prepare_part(part, Fraction::new(0, 1))
}

fn check_print_scope(change: &ContextChange, span: Span) -> Result<()> {
    check_part_scope(change, span)?;
    if matches!(change.key, MetadataKey::Page | MetadataKey::HeadingFont) {
        return Err(ErrorSource::Music(format!(
            "Set @{} directly in the score or at the start of a player part",
            change.key
        ))
        .with_span(span));
    }
    Ok(())
}

fn check_part_scope(change: &ContextChange, span: Span) -> Result<()> {
    if change.key == MetadataKey::Hairpin {
        return Err(ErrorSource::Music("Set @hairpin in a part or staff.".into()).with_span(span));
    }
    if change.key == MetadataKey::Ottava {
        return Err(ErrorSource::Music("Set @ottava in a part or staff.".into()).with_span(span));
    }
    if matches!(
        change.key,
        MetadataKey::MidiEvent | MetadataKey::Synth | MetadataKey::Automation
    ) {
        return Err(ErrorSource::Music(format!(
            "Set @{} at the start of a player part",
            change.key
        ))
        .with_span(span));
    }
    Ok(())
}

pub(crate) fn value_duration(value: &Value, span: Span) -> Result<Fraction> {
    match value {
        Value::MusicalEvent(event) => event.total_duration().checked(span),
        Value::List(items) => items.iter().try_fold(Fraction::new(0, 1), |sum, item| {
            (sum + value_duration(item, span)?).checked(span)
        }),
        Value::Scoped { value, .. } => value_duration(value, span),
        Value::Tuple(items) => {
            let mut max = Fraction::new(0, 1);
            for item in items {
                max = max.max(value_duration(item, span)?);
            }
            Ok(max)
        }
        Value::Staff(staff) => staff.total_duration().checked(span),
        Value::Part(part) => part.total_duration().checked(span),
        Value::Timeline(timeline) => timeline.total_duration().checked(span),
        Value::Duration(duration) => duration.fraction.checked(span),
        _ => Err(
            ErrorSource::Type("Expected a timed musical phrase or event".into()).with_span(span),
        ),
    }
}

fn shift_context_change(
    mut change: ContextChange,
    offset: Fraction,
    span: Span,
) -> Result<ContextChange> {
    match &mut change.value {
        MetadataValue::Hairpin(start, end, _)
        | MetadataValue::VoiceHairpin { start, end, .. }
        | MetadataValue::Ottava(start, end, _) => {
            *start = (*start + offset).checked(span)?;
            *end = (*end + offset).checked(span)?;
        }
        _ => {
            change.time_offset = (change.time_offset + offset).checked(span)?;
        }
    }
    Ok(change)
}

fn claim_timeline(first: &mut Option<Span>, span: Span) -> Result<()> {
    if let Some(previous) = first {
        return Err(ErrorSource::Music(format!(
            "A second timeline would replace the one at {}. Put simultaneous parts in one timeline or use separate movements.",
            previous.start
        ))
        .with_span(span));
    }
    *first = Some(span);
    Ok(())
}

fn check_unused_music(value: &Value, span: Span) -> Result<()> {
    match value {
        Value::Pitch(_) | Value::PitchClass(_) | Value::Chord(_) | Value::Rest => Err(
            ErrorSource::Music(
                "Missing duration. Write 1/4 d4 or group notes as 1/4 [d4, f, a, g].".into(),
            )
            .with_span(span),
        ),
        Value::List(items) | Value::Tuple(items) => items
            .iter()
            .try_for_each(|item| check_unused_music(item, span)),
        Value::MusicalEvent(_)
        | Value::Scoped { .. }
        | Value::Staff(_)
        | Value::Part(_)
        | Value::Timeline(_)
        | Value::Movement(_)
        | Value::Score(_) => Err(ErrorSource::Music(format!(
            "Cannot place {} here. Write music in a part or staff, parts in a timeline, and movements in a score.",
            value.type_name()
        ))
        .with_span(span)),
        _ => Ok(()),
    }
}

enum Passage {
    Single(Voice),
    Parallel(Vec<Voice>),
}

pub(crate) fn target_selection(value: &Value, span: Span) -> Option<Part> {
    let (Passage::Single(voice), changes) = collect_passage(value.clone(), span).ok()? else {
        return None;
    };
    if !changes
        .iter()
        .any(|c| matches!(c.value, MetadataValue::TargetHairpin(_)))
    {
        return None;
    }
    let mut part = Part::new(Some("Selection".into()));
    part.events = voice.events;
    part.context_changes = changes;
    prepare_part(&mut part, span).ok()?;
    Some(part)
}

fn collect_passage(mut value: Value, span: Span) -> Result<(Passage, Vec<ContextChange>)> {
    let mut changes = Vec::new();
    while let Value::Scoped {
        changes: outer,
        value: inner,
    } = value
    {
        changes.extend(outer);
        value = *inner;
    }
    let Value::Tuple(elements) = value else {
        let voice = collect_voice_with_context(value, &mut changes, span)?;
        check_scoped_changes(std::slice::from_ref(&voice), &changes, span)?;
        return Ok((Passage::Single(voice), changes));
    };
    let count = elements.len();
    let mut voices = Vec::with_capacity(count);
    for (index, element) in elements.into_iter().enumerate() {
        let first_change = changes.len();
        let voice = collect_voice_with_context(element, &mut changes, span)?;
        if count > 1 {
            for change in &mut changes[first_change..] {
                if let MetadataValue::TargetHairpin(target) = &mut change.value {
                    target.voice = Some(index);
                    continue;
                }
                let MetadataValue::Hairpin(start, end, crescendo) = change.value else {
                    return Err(ErrorSource::Music(format!(
                        "Applying {} to voice {} would affect the whole staff. Apply it to the complete tuple or place this voice on a separate staff.",
                        change.key,
                        index + 1
                    ))
                    .with_span(span));
                };
                change.value = MetadataValue::VoiceHairpin {
                    voice: index,
                    start,
                    end,
                    crescendo,
                };
            }
        }
        voices.push(voice);
    }
    debug_assert_eq!(voices.len(), count);
    check_scoped_changes(&voices, &changes, span)?;
    Ok((Passage::Parallel(voices), changes))
}

fn check_scoped_changes(voices: &[Voice], changes: &[ContextChange], span: Span) -> Result<()> {
    if changes.len() > 1 {
        let zero = Fraction::new(0, 1);
        let length = voices
            .iter()
            .map(Voice::total_duration)
            .max()
            .unwrap_or(zero);
        let local = changes.iter().map(|change| (change, zero));
        context::resolved_hairpins(local.clone(), length)
            .map_err(|error| error.source.with_span(span))?;
        context::ottavas(local, length).map_err(|error| error.source.with_span(span))?;
    }
    Ok(())
}

fn collect_voice_with_context(
    value: Value,
    changes: &mut Vec<ContextChange>,
    span: Span,
) -> Result<Voice> {
    fn walk(
        value: Value,
        cursor: &mut Fraction,
        voice: &mut Voice,
        changes: &mut Vec<ContextChange>,
        span: Span,
    ) -> Result<()> {
        match value {
            Value::MusicalEvent(mut event) => {
                event.offset = *cursor;
                *cursor = (*cursor + event.total_duration()).checked(span)?;
                voice.add_event(event);
            }
            Value::List(items) => {
                for item in items {
                    walk(item, cursor, voice, changes, span)?;
                }
            }
            Value::Scoped {
                changes: scoped_changes,
                value,
            } => {
                let start = *cursor;
                for change in scoped_changes {
                    changes.push(shift_context_change(change, start, span)?);
                }
                walk(*value, cursor, voice, changes, span)?;
            }
            Value::Tuple(_) => {
                return Err(ErrorSource::Music(
                    "Write a simultaneous tuple as its own staff statement, not inside a single voice or list.".into(),
                )
                .with_span(span));
            }
            Value::Nil => {}
            other => {
                check_unused_music(&other, span)?;
                return Err(ErrorSource::Music(format!(
                    "Expected a timed note, chord or rest in this phrase, got {}.",
                    other.type_name()
                ))
                .with_span(span));
            }
        }
        Ok(())
    }
    let mut voice = Voice::new();
    let mut cursor = Fraction::new(0, 1);
    walk(value, &mut cursor, &mut voice, changes, span)?;
    debug_assert_eq!(voice.total_duration(), cursor);
    Ok(voice)
}

fn mark_note_occurrence(value: &mut Value, expression: &SpannedExpression) {
    match (&expression.node, value) {
        (Expression::List { elements }, Value::List(items))
        | (Expression::Tuple { elements }, Value::Tuple(items)) => {
            debug_assert_eq!(elements.len(), items.len());
            for (item, element) in items.iter_mut().zip(elements) {
                mark_note_occurrence(item, element);
            }
        }
        (Expression::Identifier(_) | Expression::Call { .. } | Expression::Pipe { .. }, value) => {
            visit_note_occurrences(value, expression.span)
        }
        _ => {}
    }
}

fn visit_note_occurrences(value: &mut Value, span: Span) {
    match value {
        Value::MusicalEvent(event) => event.visit_sources(&mut |source| {
            if source.transformation.is_some() {
                source.occurrence = Some(span);
            }
        }),
        Value::List(items) | Value::Tuple(items) => {
            for item in items {
                visit_note_occurrences(item, span);
            }
        }
        Value::Scoped { changes, value } => {
            for change in changes {
                match &mut change.value {
                    MetadataValue::Automation(gesture) => gesture.occurrence = Some(span),
                    MetadataValue::TargetHairpin(target) => target.occurrence = Some(span),
                    _ => {}
                }
            }
            visit_note_occurrences(value, span);
        }
        _ => {}
    }
}

/// Recursively processes values to propagate octave information.
///
/// Updates the `last_octave` tracker based on pitches encountered,
/// and converts pitch classes to pitches when an octave is available.
fn process_value_octaves(value: &mut Value, last_octave: &mut Option<i8>) {
    fn last_event_octave(event: &MusicalEvent) -> Option<i8> {
        match &event.content {
            EventContent::Note(pitch) => Some(pitch.octave),
            EventContent::Chord(chord) => chord.pitches.last().map(|pitch| pitch.octave),
            EventContent::Sequence(events) => events.iter().rev().find_map(last_event_octave),
            EventContent::Rest => None,
        }
    }
    match value {
        Value::Pitch(p) => {
            *last_octave = Some(p.octave);
        }
        Value::PitchClass(pc) => {
            if let Some(oct) = *last_octave {
                *value = Value::Pitch(Pitch {
                    pitch_class: *pc,
                    octave: oct,
                });
            }
        }
        Value::List(values) | Value::Tuple(values) => {
            for val in values {
                process_value_octaves(val, last_octave);
            }
        }
        Value::MusicalEvent(event) => {
            *last_octave = last_event_octave(event).or(*last_octave);
        }
        Value::Chord(chord) => {
            *last_octave = chord
                .pitches
                .last()
                .map(|pitch| pitch.octave)
                .or(*last_octave);
        }
        _ => {}
    }
}
