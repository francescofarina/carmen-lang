//! Core music theory types and functionality.
//!
//! This module provides fundamental music theory concepts including:
//! - Pitch classes and pitches with MIDI conversion
//! - Pitch class sets with set theory operations (normal form, prime form, interval class vectors)
//! - Musical durations with dotted notes and tuplet support
//! - Musical events, voices, staves, parts, and complete scores
//! - Key signatures, dynamics, and musical attributes
//! - Transposition and inversion operations

pub(crate) mod context;
pub(crate) mod dynamics;
mod pitch;
pub mod traits;

use crate::common::fraction::{Fraction, TupletInfo};
use crate::errors::{ErrorSource, Span};
pub use dynamics::DynamicGesture;
pub use pitch::{Pitch, PitchClass};
use std::cmp::Ordering;
use std::collections::HashSet;
use std::hash::{Hash, Hasher};
use std::ops::{Add, Mul};
use std::str::FromStr;
pub use traits::{Interval, Invert, Transpose};

/// A collection of unique pitch classes, used in atonal music analysis.
///
/// Provides set theory operations like normal form, prime form, and interval class vectors.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PitchClassSet {
    pub classes: HashSet<PitchClass>,
}

impl Hash for PitchClassSet {
    fn hash<H: Hasher>(&self, state: &mut H) {
        // Convert to sorted vector for consistent hashing
        let mut classes: Vec<u8> = self.classes.iter().map(|pc| pc.0).collect();
        classes.sort();
        classes.hash(state);
    }
}

impl Ord for PitchClassSet {
    fn cmp(&self, other: &Self) -> Ordering {
        // Compare based on normal form
        let self_normal: Vec<u8> = self.classes.iter().map(|pc| pc.0).collect::<Vec<_>>();
        let other_normal: Vec<u8> = other.classes.iter().map(|pc| pc.0).collect::<Vec<_>>();

        let mut self_sorted = self_normal;
        let mut other_sorted = other_normal;
        self_sorted.sort();
        other_sorted.sort();

        self_sorted.cmp(&other_sorted)
    }
}

impl PartialOrd for PitchClassSet {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

impl PitchClassSet {
    pub fn new(classes: Vec<PitchClass>) -> Self {
        Self {
            classes: classes.into_iter().collect(),
        }
    }

    pub fn from_u8_values(values: Vec<u8>) -> Self {
        let classes = values.into_iter().map(PitchClass::new).collect();
        Self { classes }
    }

    pub fn from_pitches(pitches: &[Pitch]) -> Self {
        let classes = pitches.iter().map(|p| p.pitch_class).collect();
        Self { classes }
    }

    /// Computes the normal form of the pitch class set.
    ///
    /// Normal form is the most compact ordering of the set, starting from 0,
    /// with the smallest possible span. This provides a canonical representation
    /// for comparing sets regardless of transposition.
    pub fn normal_form(&self) -> PitchClassSet {
        if self.classes.is_empty() {
            return PitchClassSet::new(Vec::new());
        }

        let mut classes: Vec<u8> = self.classes.iter().map(|pc| pc.0).collect();
        classes.sort();

        let mut best_rotation = Vec::new();
        let mut best_span = 12; // Initialize to maximum possible span

        for i in 0..classes.len() {
            let mut rotation = classes[i..].to_vec();
            rotation.extend_from_slice(&classes[..i]);

            // Normalize to start from 0
            let first = rotation[0];
            let normalized: Vec<u8> = rotation
                .iter()
                .map(|&x| (((x as i32 - first as i32) % 12 + 12) % 12) as u8)
                .collect();

            let span = self.span(&normalized);
            if span < best_span || (span == best_span && normalized < best_rotation) {
                best_rotation = normalized;
                best_span = span;
            }
        }

        PitchClassSet::from_u8_values(best_rotation)
    }

    /// Computes the prime form of the pitch class set.
    ///
    /// Prime form is the most compact form among the set and its inversion,
    /// providing a canonical representation that's invariant under both
    /// transposition and inversion. This is used to identify set classes.
    pub fn prime_form(&self) -> PitchClassSet {
        if self.classes.is_empty() {
            return PitchClassSet::new(Vec::new());
        }

        let normal = self.normal_form();
        let inverted = self.invert(&PitchClass::new(0)).normal_form();

        if inverted < normal {
            inverted
        } else {
            normal
        }
    }

    /// Generates all members of the set class (transpositions and inversions).
    ///
    /// Returns all 24 possible transformations (12 transpositions × 2 for inversion)
    /// of the set, which together form the complete set class.
    pub fn set_class(&self) -> Vec<PitchClassSet> {
        let mut result = Vec::new();
        let mut seen = std::collections::HashSet::new();

        // Generate all transpositions and inversions
        for t in 0..12 {
            // Transposition
            let transposed = self.transpose(t);
            if seen.insert(transposed.clone()) {
                result.push(transposed);
            }

            // Inversion then transposition
            for axis in 0..12 {
                let inverted = self.invert(&PitchClass::new(axis)).transpose(t);
                if seen.insert(inverted.clone()) {
                    result.push(inverted);
                }
            }
        }

        // Sort by the set itself (using the Ord implementation)
        result.sort();
        result
    }

    fn span(&self, classes: &[u8]) -> u8 {
        if classes.is_empty() {
            return 0;
        }
        (((classes[classes.len() - 1] as i32 - classes[0] as i32) % 12 + 12) % 12) as u8
    }

    /// Calculates the interval class vector of the set.
    ///
    /// Returns a 6-element array counting occurrences of each interval class (1-6)
    /// between all pairs of pitch classes in the set. This provides a unique
    /// "fingerprint" for many set classes, useful for analysis and comparison.
    ///
    /// # Returns
    /// Array where index 0 = minor seconds/major sevenths (ic1),
    /// index 1 = major seconds/minor sevenths (ic2), etc.
    pub fn interval_class_vector(&self) -> [u8; 6] {
        let mut icv = [0; 6];
        let classes: Vec<PitchClass> = self.classes.iter().cloned().collect();

        for i in 0..classes.len() {
            for j in (i + 1)..classes.len() {
                let pc1 = classes[i];
                let pc2 = classes[j];
                let ic = pc1.interval_class_to(&pc2);
                if ic > 0 && ic <= 6 {
                    icv[ic as usize - 1] += 1;
                }
            }
        }

        icv
    }
}

impl Transpose for PitchClassSet {
    fn transpose(&self, semitones: i32) -> Self {
        let classes = self
            .classes
            .iter()
            .map(|pc| pc.transpose(semitones))
            .collect();
        Self { classes }
    }
}

impl Invert<PitchClass> for PitchClassSet {
    fn invert(&self, axis: &PitchClass) -> Self {
        let classes = self.classes.iter().map(|pc| pc.invert(axis)).collect();
        Self { classes }
    }
}

/// Represents a musical duration as a fraction of a whole note.
///
/// Supports standard note values (whole, half, quarter, etc.), dotted notes,
/// and complex tuplets. All durations are stored as exact fractions to avoid
/// floating-point precision issues.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Duration {
    pub fraction: Fraction,
}

impl Duration {
    pub fn from_fraction(numerator: u32, denominator: u32) -> Self {
        Self {
            fraction: Fraction::new(numerator, denominator),
        }
    }

    pub fn whole() -> Self {
        Self::from_fraction(1, 1)
    }

    pub fn half() -> Self {
        Self::from_fraction(1, 2)
    }

    pub fn quarter() -> Self {
        Self::from_fraction(1, 4)
    }

    pub fn eighth() -> Self {
        Self::from_fraction(1, 8)
    }

    pub fn sixteenth() -> Self {
        Self::from_fraction(1, 16)
    }

    /// Creates a dotted version of this duration.
    ///
    /// Each dot adds half the value of the previous duration.
    /// For example, a dotted quarter note = 1/4 + 1/8 = 3/8.
    pub fn with_dots(&self, dots: u32) -> Self {
        Self {
            fraction: self.fraction.with_dots(dots),
        }
    }

    pub fn fraction(&self) -> &Fraction {
        &self.fraction
    }

    /// Returns tuplet information if this duration represents a tuplet.
    pub fn to_tuplet_info(&self) -> Option<TupletInfo> {
        self.fraction.to_tuplet_info()
    }

    /// Returns true if this duration cannot be represented as a standard binary division.
    pub fn is_tuplet(&self) -> bool {
        !self.fraction.is_standard_binary()
    }

    pub fn to_fractional_string(&self) -> String {
        format!("{}", self.fraction)
    }

    pub fn to_f64(&self) -> f64 {
        self.fraction.to_f64()
    }
}

impl<'b> Add<&'b Duration> for &Duration {
    type Output = Duration;

    fn add(self, other: &'b Duration) -> Self::Output {
        Duration {
            fraction: self.fraction + other.fraction,
        }
    }
}

impl Mul<u32> for &Duration {
    type Output = Duration;

    fn mul(self, rhs: u32) -> Self::Output {
        Duration {
            fraction: self.fraction * rhs,
        }
    }
}

impl Mul<Fraction> for &Duration {
    type Output = Duration;

    fn mul(self, rhs: Fraction) -> Self::Output {
        Duration {
            fraction: self.fraction * rhs,
        }
    }
}

/// Musical dynamics (volume/intensity markings).
///
/// Represents standard dynamic markings from pppp (very very quiet) to ffff (very very loud),
/// plus the ability to specify exact MIDI velocity values.
#[derive(Debug, Clone, Copy, PartialEq)]
pub enum Dynamic {
    Pppp,
    Ppp,
    Pp,
    P,
    Mp,
    Mf,
    F,
    Ff,
    Fff,
    Ffff,
    Sfz,
    Sffz,
    Sfffz,
    Fp,
    Sfp,
    Rfz,
    Velocity(u8), // MIDI velocity 0-127
}

impl FromStr for Dynamic {
    type Err = ErrorSource;

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        match s {
            "pppp" => Ok(Dynamic::Pppp),
            "ppp" => Ok(Dynamic::Ppp),
            "pp" => Ok(Dynamic::Pp),
            "p" => Ok(Dynamic::P),
            "mp" => Ok(Dynamic::Mp),
            "mf" => Ok(Dynamic::Mf),
            "f" => Ok(Dynamic::F),
            "ff" => Ok(Dynamic::Ff),
            "fff" => Ok(Dynamic::Fff),
            "ffff" => Ok(Dynamic::Ffff),
            "sfz" => Ok(Dynamic::Sfz),
            "sffz" => Ok(Dynamic::Sffz),
            "sfffz" => Ok(Dynamic::Sfffz),
            "fp" => Ok(Dynamic::Fp),
            "sfp" => Ok(Dynamic::Sfp),
            "rfz" => Ok(Dynamic::Rfz),
            _ => Err(ErrorSource::Argument(format!("Invalid dynamic: {s}"))),
        }
    }
}

impl Dynamic {
    /// Converts the dynamic marking to a MIDI velocity value (0-127).
    pub fn to_velocity(&self) -> u8 {
        match self {
            Dynamic::Pppp => 8,
            Dynamic::Ppp => 16,
            Dynamic::Pp => 32,
            Dynamic::P => 48,
            Dynamic::Mp => 64,
            Dynamic::Mf => 80,
            Dynamic::F => 96,
            Dynamic::Ff => 112,
            Dynamic::Fff => 120,
            Dynamic::Ffff => 127,
            Dynamic::Sfz => 112,
            Dynamic::Sffz => 122,
            Dynamic::Sfffz => 127,
            Dynamic::Fp => 104,
            Dynamic::Sfp => 112,
            Dynamic::Rfz => 108,
            Dynamic::Velocity(v) => *v,
        }
    }

    /// Dynamic level that carries forward to subsequent events after this marking.
    pub(crate) fn trailing(self, previous: Self) -> Self {
        match self {
            Self::Sfz | Self::Sffz | Self::Sfffz | Self::Rfz => previous,
            Self::Fp | Self::Sfp => Self::P,
            other => other,
        }
    }

    pub(crate) fn is_fp_drop(self) -> bool {
        matches!(self, Self::Fp | Self::Sfp)
    }
}

/// Musical articulation and expression attributes.
///
/// These modify how notes are played or performed.
#[derive(Debug, Clone, PartialEq)]
pub enum Attribute {
    Staccato,
    Accent,
    Tenuto,
    Fermata,
    SlurStart,
    SlurEnd,
    Pizzicato,
    Arco,
    Marcato,
    Staccatissimo,
    Portato,
    Trill,
    Mordent,
    Turn,
    Tremolo,
    Harmonic,
    Glissando,
    SnapPizz,
    ColLegno,
    SulPont,
    SulTasto,
    ConSord,
    SenzaSord,
    PedalDown,
    PedalUp,
    XNotehead,
    Muted,
    StaffUp,
    StaffDown,
    Tie,
    Text(String),
    Grace {
        pitch: Pitch,
        duration: Duration,
        slashed: bool,
    },
}

impl Attribute {
    fn map_pitch(self, change: impl FnOnce(Pitch) -> Pitch) -> Self {
        match self {
            Self::Grace {
                pitch,
                duration,
                slashed,
            } => Self::Grace {
                pitch: change(pitch),
                duration,
                slashed,
            },
            other => other,
        }
    }
}

pub(crate) fn grace_spelling(duration: Duration) -> Option<(u32, u32)> {
    for power in 0..=7 {
        let base = Fraction::new(1, 1 << power);
        for dots in 0..=3 {
            if base.with_dots(dots) == duration.fraction {
                return Some((power, dots));
            }
        }
    }
    None
}

impl FromStr for Attribute {
    type Err = ErrorSource;

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        match s {
            "staccato" => Ok(Attribute::Staccato),
            "accent" => Ok(Attribute::Accent),
            "tenuto" => Ok(Attribute::Tenuto),
            "fermata" => Ok(Attribute::Fermata),
            "slur_start" => Ok(Attribute::SlurStart),
            "slur_end" => Ok(Attribute::SlurEnd),
            "pizzicato" => Ok(Attribute::Pizzicato),
            "arco" => Ok(Attribute::Arco),
            "marcato" => Ok(Attribute::Marcato),
            "staccatissimo" => Ok(Attribute::Staccatissimo),
            "portato" => Ok(Attribute::Portato),
            "trill" => Ok(Attribute::Trill),
            "mordent" => Ok(Attribute::Mordent),
            "turn" => Ok(Attribute::Turn),
            "tremolo" => Ok(Attribute::Tremolo),
            "harmonic" => Ok(Attribute::Harmonic),
            "glissando" => Ok(Attribute::Glissando),
            "snap_pizz" => Ok(Attribute::SnapPizz),
            "col_legno" => Ok(Attribute::ColLegno),
            "sul_pont" => Ok(Attribute::SulPont),
            "sul_tasto" => Ok(Attribute::SulTasto),
            "con_sord" => Ok(Attribute::ConSord),
            "senza_sord" => Ok(Attribute::SenzaSord),
            "pedal_down" => Ok(Attribute::PedalDown),
            "pedal_up" => Ok(Attribute::PedalUp),
            "x_notehead" => Ok(Attribute::XNotehead),
            "muted" => Ok(Attribute::Muted),
            "staff_up" => Ok(Attribute::StaffUp),
            "staff_down" => Ok(Attribute::StaffDown),
            "tie" => Ok(Attribute::Tie),
            _ => Err(ErrorSource::Argument(format!("Invalid attribute: {s}"))),
        }
    }
}

/// A collection of pitches played simultaneously.
#[derive(Debug, Clone, PartialEq)]
pub struct Chord {
    pub pitches: Vec<Pitch>,
}

impl Chord {
    pub fn to_pitch_class_set(&self) -> PitchClassSet {
        PitchClassSet::from_pitches(&self.pitches)
    }
}

impl Transpose for Chord {
    fn transpose(&self, semitones: i32) -> Self {
        let pitches = self
            .pitches
            .iter()
            .map(|p| p.transpose(semitones))
            .collect();
        Self { pitches }
    }
}

impl Invert<PitchClass> for Chord {
    fn invert(&self, axis: &PitchClass) -> Self {
        let pitches = self.pitches.iter().map(|p| p.invert(axis)).collect();
        Self { pitches }
    }
}

impl Invert<Pitch> for Chord {
    fn invert(&self, axis: &Pitch) -> Self {
        let pitches = self.pitches.iter().map(|p| p.invert(axis)).collect();
        Self { pitches }
    }
}

/// The musical content of an event - what is actually played or heard.
#[derive(Debug, Clone, PartialEq)]
pub enum EventContent {
    Note(Pitch),                 // A single note
    Chord(Chord),                // Multiple notes played together
    Rest,                        // Rest
    Sequence(Vec<MusicalEvent>), // A sequence of sub-events
}

/// A complete musical event with timing, content, and expression information.
///
/// This represents any musical occurrence - notes, chords, rests, or sequences
/// of other events. It includes all the information needed to render the event
/// in a musical context.
#[derive(Debug, Clone)]
pub struct MusicalEvent {
    pub duration: Duration,         // How long the event lasts
    pub content: EventContent,      // What is played (note, chord, rest, sequence)
    pub dynamic: Option<Dynamic>,   // Volume/intensity
    pub attributes: Vec<Attribute>, // Aattributes
    pub offset: Fraction,           // Timing offset from the expected position
    /// Editor navigation spans, when evaluated with source tracing enabled.
    pub source: Option<Box<NoteSource>>,
    /// A source label identifying this occurrence for written corrections.
    pub anchor: Option<Box<str>>,
}

/// Locations within the source that produced a sounding note.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct NoteSource {
    pub authored: Span,
    pub transformation: Option<Span>,
    pub occurrence: Option<Span>,
}

impl PartialEq for MusicalEvent {
    fn eq(&self, other: &Self) -> bool {
        self.duration == other.duration
            && self.content == other.content
            && self.dynamic == other.dynamic
            && self.attributes == other.attributes
            && self.offset == other.offset
    }
}

impl MusicalEvent {
    fn new(duration: Duration, content: EventContent) -> Self {
        Self {
            duration,
            content,
            dynamic: None,
            attributes: Vec::new(),
            offset: Fraction::new(0, 1),
            source: None,
            anchor: None,
        }
    }

    pub(crate) fn visit_sources(&mut self, visit: &mut impl FnMut(&mut NoteSource)) {
        if let Some(source) = &mut self.source {
            visit(source);
        }
        if let EventContent::Sequence(events) = &mut self.content {
            for event in events {
                event.visit_sources(visit);
            }
        }
    }

    pub fn note(pitch: Pitch, duration: Duration) -> Self {
        Self::new(duration, EventContent::Note(pitch))
    }

    pub fn chord(chord: Chord, duration: Duration) -> Self {
        Self::new(duration, EventContent::Chord(chord))
    }

    pub fn rest(duration: Duration) -> Self {
        Self::new(duration, EventContent::Rest)
    }

    pub fn set_dynamic(&mut self, dynamic: Dynamic) {
        self.dynamic = Some(dynamic);
    }

    pub fn with_dynamic(mut self, dynamic: Dynamic) -> Self {
        self.set_dynamic(dynamic);
        self
    }

    pub fn add_attribute(&mut self, attribute: Attribute) {
        self.attributes.push(attribute);
    }

    pub fn with_attribute(mut self, attribute: Attribute) -> Self {
        self.add_attribute(attribute);
        self
    }

    pub fn set_attributes(&mut self, attributes: Vec<Attribute>) {
        self.attributes = attributes;
    }

    pub fn with_attributes(mut self, attributes: Vec<Attribute>) -> Self {
        self.set_attributes(attributes);
        self
    }

    pub fn set_offset(&mut self, offset: Fraction) {
        self.offset = offset;
    }

    pub fn with_offset(mut self, offset: Fraction) -> Self {
        self.set_offset(offset);
        self
    }

    /// Counts the number of atomic (non-sequence) events contained within this event.
    pub fn atomic_event_count(&self) -> usize {
        match &self.content {
            EventContent::Sequence(events) => events.iter().map(|e| e.atomic_event_count()).sum(),
            _ => 1,
        }
    }

    /// Calculates the total duration including any nested sequences.
    pub fn total_duration(&self) -> Fraction {
        match &self.content {
            EventContent::Sequence(events) => {
                if let Some(last_event) = events.last() {
                    last_event.offset + last_event.total_duration()
                } else {
                    Fraction::new(0, 1)
                }
            }
            _ => self.duration.fraction,
        }
    }
}

impl Transpose for MusicalEvent {
    fn transpose(&self, semitones: i32) -> Self {
        self.transposed(semitones, None)
    }
}

impl MusicalEvent {
    pub(crate) fn transposed(&self, semitones: i32, at: Option<Span>) -> Self {
        let content = match &self.content {
            EventContent::Note(pitch) => EventContent::Note(pitch.transpose(semitones)),
            EventContent::Chord(chord) => EventContent::Chord(chord.transpose(semitones)),
            EventContent::Rest => EventContent::Rest,
            EventContent::Sequence(events) => {
                EventContent::Sequence(events.iter().map(|e| e.transposed(semitones, at)).collect())
            }
        };
        let mut source = self.source.clone();
        if let (Some(source), Some(span)) = (&mut source, at) {
            source.transformation = Some(span);
            source.occurrence = None;
        }
        Self {
            content,
            duration: self.duration,
            dynamic: self.dynamic,
            attributes: self
                .attributes
                .iter()
                .map(|a| a.clone().map_pitch(|pitch| pitch.transpose(semitones)))
                .collect(),
            offset: self.offset,
            source,
            anchor: self.anchor.clone(),
        }
    }
}

impl Invert<PitchClass> for MusicalEvent {
    fn invert(&self, axis: &PitchClass) -> Self {
        let content = match &self.content {
            EventContent::Note(pitch) => EventContent::Note(pitch.invert(axis)),
            EventContent::Chord(chord) => EventContent::Chord(chord.invert(axis)),
            EventContent::Rest => EventContent::Rest,
            EventContent::Sequence(events) => {
                EventContent::Sequence(events.iter().map(|e| e.invert(axis)).collect())
            }
        };

        Self {
            content,
            duration: self.duration,
            dynamic: self.dynamic,
            attributes: self
                .attributes
                .iter()
                .map(|a| a.clone().map_pitch(|pitch| pitch.invert(axis)))
                .collect(),
            offset: self.offset,
            source: self.source.clone(),
            anchor: self.anchor.clone(),
        }
    }
}

impl Invert<Pitch> for MusicalEvent {
    fn invert(&self, axis: &Pitch) -> Self {
        let content = match &self.content {
            EventContent::Note(pitch) => EventContent::Note(pitch.invert(axis)),
            EventContent::Chord(chord) => EventContent::Chord(chord.invert(axis)),
            EventContent::Rest => EventContent::Rest,
            EventContent::Sequence(events) => {
                EventContent::Sequence(events.iter().map(|e| e.invert(axis)).collect())
            }
        };

        Self {
            content,
            duration: self.duration,
            dynamic: self.dynamic,
            attributes: self
                .attributes
                .iter()
                .map(|a| a.clone().map_pitch(|pitch| pitch.invert(axis)))
                .collect(),
            offset: self.offset,
            source: self.source.clone(),
            anchor: self.anchor.clone(),
        }
    }
}

/// Musical key signatures defining the tonal center and scale.
#[derive(Debug, Clone, PartialEq)]
pub enum KeySignature {
    Major(u8),       // Major keys: 0=C, 1=G, 2=D, etc.
    Minor(u8),       // Minor keys: 0=A, 1=E, 2=B, etc.
    Custom(Vec<u8>), // Custom
}

impl KeySignature {
    const MAJOR_TONICS: [&str; 15] = [
        "C", "G", "D", "A", "E", "B", "F#", "C#", "F", "Bb", "Eb", "Ab", "Db", "Gb", "Cb",
    ];
    const MINOR_TONICS: [&str; 15] = [
        "A", "E", "B", "F#", "C#", "G#", "D#", "A#", "D", "G", "C", "F", "Bb", "Eb", "Ab",
    ];

    pub(crate) fn from_tonic(tonic: &str, minor: bool) -> Option<Self> {
        let tonics = if minor {
            Self::MINOR_TONICS
        } else {
            Self::MAJOR_TONICS
        };
        let index = tonics
            .iter()
            .position(|name| name.eq_ignore_ascii_case(tonic))? as u8;
        Some(if minor {
            Self::Minor(index)
        } else {
            Self::Major(index)
        })
    }

    pub(crate) fn tonic_and_mode(&self) -> Option<(&'static str, &'static str)> {
        match *self {
            Self::Major(index) => Some((*Self::MAJOR_TONICS.get(index as usize)?, "major")),
            Self::Minor(index) => Some((*Self::MINOR_TONICS.get(index as usize)?, "minor")),
            Self::Custom(_) => None,
        }
    }
}

impl std::fmt::Display for KeySignature {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            KeySignature::Major(val) => {
                if let Some(tonic) = Self::MAJOR_TONICS.get(*val as usize) {
                    write!(f, "{tonic} Major")
                } else {
                    write!(f, "Unknown Major Key({val})")
                }
            }
            KeySignature::Minor(val) => {
                if let Some(tonic) = Self::MINOR_TONICS.get(*val as usize) {
                    write!(f, "{tonic} Minor")
                } else {
                    write!(f, "Unknown Minor Key({val})")
                }
            }
            KeySignature::Custom(vals) => write!(f, "Custom Key Signature {vals:?}"),
        }
    }
}

/// Keys for musical metadata that can change during a piece.
#[derive(Debug, Clone, PartialEq)]
pub enum MetadataKey {
    Title,
    Composer,
    Copyright,
    Tempo,
    TimeSignature,
    Barline,
    Pickup,
    KeySignature,
    Clef,
    Instrument,
    Channel,
    Offset,
    Rehearsal,
    Player,
    TransposeInstrument,
    MidiProgram,
    MidiEvent,
    Automation,
    Hairpin,
    Ottava,
    TempoRamp,
    Repeat,
    Volta,
    Harmonics,
    Synth,
    SoundFont,
    Page,
    HeadingFont,
    Cue,
    ReplacePitch,
}

impl std::fmt::Display for MetadataKey {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            MetadataKey::Title => write!(f, "title"),
            MetadataKey::Composer => write!(f, "composer"),
            MetadataKey::Copyright => write!(f, "copyright"),
            MetadataKey::Tempo => write!(f, "tempo"),
            MetadataKey::TimeSignature => write!(f, "time_signature"),
            MetadataKey::Barline => write!(f, "barline"),
            MetadataKey::Pickup => write!(f, "pickup"),
            MetadataKey::KeySignature => write!(f, "key_signature"),
            MetadataKey::Clef => write!(f, "clef"),
            MetadataKey::Instrument => write!(f, "instrument"),
            MetadataKey::Channel => write!(f, "channel"),
            MetadataKey::Offset => write!(f, "offset"),
            MetadataKey::Rehearsal => write!(f, "rehearsal"),
            MetadataKey::Player => write!(f, "player"),
            MetadataKey::TransposeInstrument => write!(f, "transpose_instrument"),
            MetadataKey::MidiProgram => write!(f, "midi_program"),
            MetadataKey::MidiEvent => write!(f, "midi_event"),
            MetadataKey::Automation => write!(f, "automation"),
            MetadataKey::Hairpin => write!(f, "hairpin"),
            MetadataKey::Ottava => write!(f, "ottava"),
            MetadataKey::TempoRamp => write!(f, "tempo_ramp"),
            MetadataKey::Repeat => write!(f, "repeat"),
            MetadataKey::Volta => write!(f, "volta"),

            MetadataKey::Harmonics => write!(f, "harmonics"),
            MetadataKey::Synth => write!(f, "synth"),
            MetadataKey::SoundFont => write!(f, "soundfont"),
            MetadataKey::Page => write!(f, "page"),
            MetadataKey::HeadingFont => write!(f, "heading_font"),
            MetadataKey::Cue => write!(f, "cue"),
            MetadataKey::ReplacePitch => write!(f, "replace_pitch"),
        }
    }
}

/// The declaration location is diagnostic provenance, not a musical property.
#[derive(Debug, Clone)]
pub struct Rehearsal {
    pub label: String,
    pub source: Span,
}

impl PartialEq for Rehearsal {
    fn eq(&self, other: &Self) -> bool {
        self.label == other.label
    }
}

/// Values for musical metadata, supporting various data types.
#[derive(Debug, Clone, PartialEq)]
pub enum MetadataValue {
    Cue(Cue),
    Rehearsal(Box<Rehearsal>),
    PitchOverride(PitchOverride),
    InstrumentTransposition(i8, i8),
    String(String),
    Number(f64),
    Harmonics(Vec<f64>),
    Synth(SynthSettings),
    Spectra(Box<crate::spectra::Patch>),
    SoundFont(Box<crate::soundfont::SoundFontChoice>),
    MidiEvent(Fraction, MidiEvent),
    Automation(Box<crate::spectra::Automation>),
    Hairpin(Fraction, Fraction, bool),
    TargetHairpin(Box<DynamicGesture>),
    /// A phrase wedge in one zero-based voice of a simultaneous staff.
    VoiceHairpin {
        voice: usize,
        start: Fraction,
        end: Fraction,
        crescendo: bool,
    },
    Ottava(Fraction, Fraction, i8),
    TempoRamp(Fraction, Fraction, f64, Option<String>),
    Repeat(Fraction, Fraction, u8),
    Volta(Fraction, Fraction, Fraction),

    Page(PaperSize, bool, f64),
    TimeSignature(u32, u32),
    FreeMeter,
    Barline(String),
    Offset(Fraction),
    Pickup(Fraction),
    KeySignature(KeySignature),
    Clef(Clef),
}

/// A channel message carried with a written part at an exact score position.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum MidiEvent {
    Control(u8, u8),
    Bend(i16),
    Program(u8),
}

/// A note envelope and the spectral shape it reaches by the end of its sounding duration.
#[derive(Debug, Clone, PartialEq)]
pub struct SynthSettings {
    pub attack_ms: f64,
    pub decay_ms: f64,
    pub sustain: f64,
    pub release_ms: f64,
    pub target: Vec<f64>,
    pub lowpass_hz: f64,
}

impl std::fmt::Display for MidiEvent {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Control(controller, value) => write!(f, "\"cc\", {controller}, {value}"),
            Self::Bend(value) => write!(f, "\"bend\", {value}"),
            Self::Program(program) => write!(f, "\"program\", {program}"),
        }
    }
}

impl std::fmt::Display for MetadataValue {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            MetadataValue::Cue(cue) => {
                write!(f, "{} {} at {}", cue.id, cue.revision, cue.timecode())
            }
            MetadataValue::PitchOverride(edit) => match &edit.target {
                PitchTarget::Offset(offset) => {
                    write!(f, "{} in {} at {offset}", edit.player, edit.section)
                }
                PitchTarget::Anchor(label) => {
                    write!(f, "{} in {} at anchor {label}", edit.player, edit.section)
                }
            },
            MetadataValue::InstrumentTransposition(diatonic, chromatic) => {
                write!(f, "({diatonic}, {chromatic})")
            }
            MetadataValue::String(s) => write!(f, "\"{s}\""),
            MetadataValue::Rehearsal(mark) => write!(f, "\"{}\"", mark.label),
            MetadataValue::Number(n) => write!(f, "{n}"),
            MetadataValue::MidiEvent(time, event) => write!(f, "({time}, {event})"),
            MetadataValue::Automation(gesture) => write!(f, "{gesture}"),
            MetadataValue::TargetHairpin(gesture) => {
                let from = format!("{:?}", gesture.from).to_ascii_lowercase();
                let to = format!("{:?}", gesture.to).to_ascii_lowercase();
                write!(f, "({from} to {to}, {})", gesture.duration)
            }
            MetadataValue::Hairpin(start, end, crescendo)
            | MetadataValue::VoiceHairpin {
                start,
                end,
                crescendo,
                ..
            } => {
                if let MetadataValue::VoiceHairpin { voice, .. } = self {
                    write!(f, "voice {}: ", voice + 1)?;
                }
                let kind = if *crescendo {
                    "crescendo"
                } else {
                    "diminuendo"
                };
                write!(f, "({start}, {end}, \"{kind}\")")
            }
            MetadataValue::Ottava(start, end, shift) => {
                let kind = match shift {
                    2 => "15ma",
                    1 => "8va",
                    -1 => "8vb",
                    -2 => "15mb",
                    _ => "8va",
                };
                write!(f, "({start}, {end}, \"{kind}\")")
            }
            MetadataValue::TempoRamp(start, end, target, label) => match label {
                Some(text) => write!(f, "({start}, {end}, {target}, \"{text}\")"),
                None => write!(f, "({start}, {end}, {target})"),
            },
            MetadataValue::Repeat(start, end, plays) => write!(f, "({start}, {end}, {plays})"),
            MetadataValue::Volta(start, middle, end) => write!(f, "({start}, {middle}, {end})"),

            MetadataValue::Harmonics(levels) => write!(f, "{levels:?}"),
            MetadataValue::Spectra(patch) => f.write_str(&patch.source()),
            MetadataValue::Synth(settings) => write!(
                f,
                "({}, {}, {}, {}, {:?}, {})",
                settings.attack_ms,
                settings.decay_ms,
                settings.sustain,
                settings.release_ms,
                settings.target,
                settings.lowpass_hz
            ),
            MetadataValue::SoundFont(choice) => write!(
                f,
                "({:?}, {}, {})",
                choice.file, choice.bank, choice.program
            ),
            MetadataValue::Page(paper, landscape, points) => {
                let orientation = if *landscape { "landscape" } else { "portrait" };
                write!(f, "(\"{}\", \"{orientation}\", {points})", paper.name())
            }
            MetadataValue::TimeSignature(num, den) => write!(f, "{num}/{den}"),
            MetadataValue::FreeMeter => write!(f, "\"free\""),
            MetadataValue::Barline(kind) => write!(f, "\"{kind}\""),
            MetadataValue::Offset(length) | MetadataValue::Pickup(length) => write!(f, "{length}"),
            MetadataValue::KeySignature(ks) => write!(f, "{ks}"),
            MetadataValue::Clef(c) => write!(f, "{c}"),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum PaperSize {
    A3,
    A4,
    B4,
    Letter,
}

impl PaperSize {
    pub(crate) fn name(self) -> &'static str {
        match self {
            Self::A3 => "a3",
            Self::A4 => "a4",
            Self::B4 => "b4",
            Self::Letter => "letter",
        }
    }
}

#[derive(Debug, Clone, PartialEq)]
pub struct PitchOverride {
    pub player: String,
    pub section: String,
    pub target: PitchTarget,
    pub from: Pitch,
    pub to: Pitch,
}

#[derive(Debug, Clone, PartialEq)]
pub enum PitchTarget {
    Offset(Fraction),
    Anchor(String),
}

/// A movement's placement on a picture timeline (non-drop or drop-frame SMPTE).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Cue {
    pub id: String,
    pub revision: String,
    pub picture: String,
    pub rate: u8,
    pub ntsc: bool,
    pub drop_frame: bool,
    pub clock: [u8; 4],
}

impl Cue {
    pub fn exact_fps(&self) -> f64 {
        if self.ntsc {
            f64::from(self.rate) * 1000.0 / 1001.0
        } else {
            f64::from(self.rate)
        }
    }

    pub fn rate_label(&self) -> String {
        match (self.rate, self.ntsc, self.drop_frame) {
            (24, true, _) => "23.976".into(),
            (30, true, false) => "29.97".into(),
            (30, true, true) => "29.97df".into(),
            (r, _, _) => r.to_string(),
        }
    }

    pub fn base_frame(&self) -> u64 {
        smpte_to_frames(self.clock, self.rate, self.drop_frame)
    }

    pub fn timecode(&self) -> String {
        format_smpte_clock(self.clock, self.drop_frame)
    }
}

pub fn format_smpte_clock(clock: [u8; 4], drop_frame: bool) -> String {
    let [hours, minutes, seconds, frames] = clock;
    let sep = if drop_frame { ';' } else { ':' };
    format!("{hours:02}:{minutes:02}:{seconds:02}{sep}{frames:02}")
}

pub fn smpte_to_frames(clock: [u8; 4], rate: u8, drop_frame: bool) -> u64 {
    let [h, m, s, f] = clock.map(u64::from);
    let r = u64::from(rate);
    let raw = (h * 3600 + m * 60 + s) * r + f;
    if drop_frame && rate == 30 {
        let total_minutes = h * 60 + m;
        raw - 2 * (total_minutes - total_minutes / 10)
    } else {
        raw
    }
}

pub fn frames_to_smpte_timecode(frame: u64, rate: u8, drop_frame: bool) -> String {
    let display_frames = if drop_frame && rate == 30 {
        let d = frame / 17_982;
        let m_rem = frame % 17_982;
        if m_rem < 1800 {
            frame + 18 * d
        } else {
            frame + 18 * d + 2 * ((m_rem - 2) / 1798)
        }
    } else {
        frame
    };
    let r = u64::from(rate);
    let seconds = display_frames / r;
    let clock = [
        (seconds / 3600) as u8,
        ((seconds / 60) % 60) as u8,
        (seconds % 60) as u8,
        (display_frames % r) as u8,
    ];
    format_smpte_clock(clock, drop_frame)
}

/// Represents a change in musical context (tempo, key signature, etc.) at a specific time.
#[derive(Debug, Clone, PartialEq)]
pub struct ContextChange {
    pub key: MetadataKey,      // What aspect of the context is changing
    pub value: MetadataValue,  // The new value
    pub time_offset: Fraction, // When the change occurs
}

/// Musical clefs that determine the pitch reference for staff notation.
#[derive(Debug, Clone, Copy, PartialEq, Default)]
pub enum Clef {
    #[default]
    Treble,
    Treble8,
    Bass,
    Bass8,
    Alto,
    Tenor,
}

impl std::fmt::Display for Clef {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{self:?}")
    }
}

impl FromStr for Clef {
    type Err = ErrorSource;

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        match s.to_lowercase().as_str() {
            "treble" => Ok(Clef::Treble),
            "treble_8" => Ok(Clef::Treble8),
            "bass" => Ok(Clef::Bass),
            "bass_8" => Ok(Clef::Bass8),
            "alto" => Ok(Clef::Alto),
            "tenor" => Ok(Clef::Tenor),
            _ => Err(ErrorSource::Argument(format!("Invalid clef: {s}"))),
        }
    }
}

/// A single melodic line or voice within a musical staff.
///
/// In musical notation, multiple voices can share the same staff.
#[derive(Debug, Clone, PartialEq, Default)]
pub struct Voice {
    pub events: Vec<MusicalEvent>,
}

impl Voice {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn add_event(&mut self, event: MusicalEvent) {
        self.events.push(event);
    }

    pub fn with_event(mut self, event: MusicalEvent) -> Self {
        self.add_event(event);
        self
    }

    pub fn total_duration(&self) -> Fraction {
        self.events
            .iter()
            .map(|e| e.offset + e.total_duration())
            .max()
            .unwrap_or_else(|| Fraction::new(0, 1))
    }
}

/// A musical staff containing one or more voices.
#[derive(Debug, Clone, PartialEq)]
pub struct Staff {
    pub number: u32,                         // Staff number for ordering
    pub voices: Vec<Voice>,                  // Independent voices on this staff
    pub context_changes: Vec<ContextChange>, // Staff-specific context changes
}

impl Staff {
    pub fn new(number: u32) -> Self {
        Self {
            number,
            voices: Vec::new(),
            context_changes: Vec::new(),
        }
    }

    pub fn add_voice(mut self, voice: Voice) -> Self {
        self.voices.push(voice);
        self
    }

    pub fn add_context_change(&mut self, change: ContextChange) {
        self.context_changes.push(change);
    }

    pub fn with_context_change(mut self, change: ContextChange) -> Self {
        self.add_context_change(change);
        self
    }

    pub fn total_duration(&self) -> Fraction {
        self.voices
            .iter()
            .map(|v| v.total_duration())
            .max()
            .unwrap_or_else(|| Fraction::new(0, 1))
    }
}

/// A musical part representing a single instrument or voice in an ensemble.
///
/// Parts can contain events directly or organize them into multiple staves
/// (e.g., piano parts typically have two staves for left and right hands).
#[derive(Debug, Clone)]
pub struct Part {
    pub name: Option<String>,                // Display name of the part
    pub instrument: Option<String>,          // Instrument name
    pub channel: Option<u8>,                 // MIDI channel assignment
    pub offset: Fraction,                    // Timing offset for the entire part
    pub events: Vec<MusicalEvent>,           // Events not assigned to specific staves
    pub context_changes: Vec<ContextChange>, // Part-level context changes
    pub staves: Vec<Staff>,                  // Multiple staves (e.g., piano grand staff)
    /// Origin of the opening part and its sound in a traced evaluation.
    pub source: Option<Box<Span>>,
}

impl PartialEq for Part {
    fn eq(&self, other: &Self) -> bool {
        self.name == other.name
            && self.instrument == other.instrument
            && self.channel == other.channel
            && self.offset == other.offset
            && self.events == other.events
            && self.context_changes == other.context_changes
            && self.staves == other.staves
    }
}

impl Default for Part {
    fn default() -> Self {
        Self {
            name: None,
            instrument: None,
            channel: None,
            offset: Fraction::new(0, 1),
            events: Vec::new(),
            context_changes: Vec::new(),
            staves: Vec::new(),
            source: None,
        }
    }
}

impl Part {
    pub fn soundfont(&self) -> Option<&crate::soundfont::SoundFontChoice> {
        self.context_changes
            .iter()
            .rev()
            .find_map(|change| match &change.value {
                MetadataValue::SoundFont(choice) => Some(choice.as_ref()),
                _ => None,
            })
    }
    pub fn player_id(&self) -> Option<&str> {
        self.context_changes
            .iter()
            .rev()
            .find_map(|change| match (&change.key, &change.value) {
                (MetadataKey::Player, MetadataValue::String(id)) => Some(id.as_str()),
                _ => None,
            })
    }
    /// General MIDI program number, using 1-based numbering.
    pub fn midi_program(&self) -> Option<u8> {
        self.context_changes
            .iter()
            .rev()
            .find_map(|change| match (&change.key, &change.value) {
                (MetadataKey::MidiProgram, MetadataValue::Number(program))
                    if program.fract() == 0.0 && (1.0..=128.0).contains(program) =>
                {
                    Some(*program as u8)
                }
                _ => None,
            })
    }
    /// Written-to-sounding offset in diatonic steps and chromatic semitones.
    pub fn instrument_transposition(&self) -> Option<(i8, i8)> {
        self.context_changes
            .iter()
            .rev()
            .find_map(|change| match (&change.key, &change.value) {
                (
                    MetadataKey::TransposeInstrument,
                    MetadataValue::InstrumentTransposition(diatonic, chromatic),
                ) => Some((*diatonic, *chromatic)),
                _ => None,
            })
    }
    pub fn new(name: Option<String>) -> Self {
        Self {
            name,
            ..Self::default()
        }
    }

    pub fn set_instrument(&mut self, instrument: String) {
        self.instrument = Some(instrument);
    }

    pub fn with_instrument(mut self, instrument: String) -> Self {
        self.set_instrument(instrument);
        self
    }

    pub fn set_channel(&mut self, channel: u8) {
        self.channel = Some(channel);
    }

    pub fn with_channel(mut self, channel: u8) -> Self {
        self.set_channel(channel);
        self
    }

    pub fn set_offset(&mut self, offset: Fraction) {
        self.offset = offset;
    }

    pub fn with_offset(mut self, offset: Fraction) -> Self {
        self.set_offset(offset);
        self
    }

    pub fn add_event(&mut self, event: MusicalEvent) {
        self.events.push(event);
    }

    pub fn with_event(mut self, event: MusicalEvent) -> Self {
        self.add_event(event);
        self
    }

    pub fn add_staff(&mut self, staff: Staff) {
        self.staves.push(staff);
    }

    pub fn with_staff(mut self, staff: Staff) -> Self {
        self.add_staff(staff);
        self
    }

    pub fn add_context_change(&mut self, change: ContextChange) {
        self.context_changes.push(change);
    }

    pub fn with_context_change(mut self, change: ContextChange) -> Self {
        self.add_context_change(change);
        self
    }

    /// Returns references to all events in this part, including those in staves.
    pub fn all_events(&self) -> Vec<&MusicalEvent> {
        let mut events = Vec::new();

        events.extend(self.events.iter());

        for staff in &self.staves {
            for voice in &staff.voices {
                events.extend(voice.events.iter());
            }
        }

        events
    }

    /// Counts all atomic events in this part (including nested sequences).
    pub fn total_event_count(&self) -> usize {
        let events_count: usize = self.events.iter().map(|e| e.atomic_event_count()).sum();
        let staves_count: usize = self
            .staves
            .iter()
            .map(|s| {
                s.voices
                    .iter()
                    .flat_map(|v| &v.events)
                    .map(|e| e.atomic_event_count())
                    .sum::<usize>()
            })
            .sum();
        events_count + staves_count
    }

    pub fn total_duration(&self) -> Fraction {
        let main_duration = self
            .events
            .iter()
            .map(|e| e.offset + e.total_duration())
            .max()
            .unwrap_or_else(|| Fraction::new(0, 1));

        let staff_duration = self
            .staves
            .iter()
            .map(|s| s.total_duration())
            .max()
            .unwrap_or_else(|| Fraction::new(0, 1));

        self.offset + main_duration.max(staff_duration)
    }

    /// Merges another part into this one, appending its content.
    ///
    /// The events, staves, and context changes from the `other` part are appended
    /// to this one, with their timing adjusted to occur after this part's content
    /// has finished.
    ///
    /// # Arguments
    ///
    /// * `other` - The part to merge into this one.
    ///
    /// # Returns
    ///
    /// A new `Part` containing the merged musical content.
    pub fn merge(&self, other: &Part) -> Part {
        // Keep the opening sound's origin: editing the left operand would
        // also change this concatenated track.
        let mut new_part = self.clone();
        let base_offset = self.total_duration() - self.offset + other.offset;

        // Merge top-level events from the other part, adjusting their offsets.
        new_part.events.extend(other.events.iter().map(|e| {
            let mut new_event = e.clone();
            new_event.offset = e.offset + base_offset;
            new_event
        }));

        let shift_context = |c: &ContextChange| match &c.value {
            MetadataValue::MidiEvent(delay, event) => ContextChange {
                time_offset: Fraction::new(0, 1),
                value: MetadataValue::MidiEvent(*delay + base_offset, *event),
                ..c.clone()
            },
            _ => ContextChange {
                time_offset: c.time_offset + base_offset,
                ..c.clone()
            },
        };

        // Merge context changes, adjusting their time offsets.
        new_part
            .context_changes
            .extend(other.context_changes.iter().map(shift_context));

        // Merge staves from the other part.
        for other_staff in &other.staves {
            if let Some(self_staff) = new_part
                .staves
                .iter_mut()
                .find(|s| s.number == other_staff.number)
            {
                // If a staff with the same number exists, merge the voices.
                self_staff
                    .context_changes
                    .extend(other_staff.context_changes.iter().map(shift_context));
                for (i, other_voice) in other_staff.voices.iter().enumerate() {
                    let new_events: Vec<MusicalEvent> = other_voice
                        .events
                        .iter()
                        .map(|e| {
                            let mut new_event = e.clone();
                            new_event.offset = e.offset + base_offset;
                            new_event
                        })
                        .collect();

                    if i < self_staff.voices.len() {
                        // Append events to the corresponding existing voice.
                        self_staff.voices[i].events.extend(new_events);
                    } else {
                        // If the other staff has more voices, add them as new voices.
                        let mut new_voice = Voice::new();
                        new_voice.events = new_events;
                        self_staff.voices.push(new_voice);
                    }
                }
            } else {
                // If the staff does not exist in the current part, add it as a new staff.
                let mut new_staff = other_staff.clone();
                new_staff.context_changes = other_staff
                    .context_changes
                    .iter()
                    .map(shift_context)
                    .collect();
                for voice in &mut new_staff.voices {
                    for event in &mut voice.events {
                        event.offset += base_offset;
                    }
                }
                new_part.staves.push(new_staff);
            }
        }

        new_part
    }
}

/// A collection of musical parts that play simultaneously.
///
/// Represents the complete musical content at a given level,
/// whether for a full score or a movement within a larger work.
#[derive(Debug, Clone, PartialEq, Default)]
pub struct Timeline {
    pub parts: Vec<Part>,                    // All parts in this timeline
    pub context_changes: Vec<ContextChange>, // Global context changes
}

impl Timeline {
    pub fn add_part(&mut self, part: Part) {
        self.parts.push(part);
    }

    pub fn with_part(mut self, part: Part) -> Self {
        self.parts.push(part);
        self
    }

    pub fn add_parts(&mut self, parts: Vec<Part>) {
        self.parts.extend(parts);
    }

    pub fn with_parts(mut self, parts: Vec<Part>) -> Self {
        self.parts.extend(parts);
        self
    }

    pub fn add_context_change(&mut self, change: ContextChange) {
        self.context_changes.push(change);
    }

    pub fn with_context_change(mut self, change: ContextChange) -> Self {
        self.add_context_change(change);
        self
    }

    pub fn total_duration(&self) -> Fraction {
        self.parts
            .iter()
            .map(|p| p.total_duration())
            .max()
            .unwrap_or_else(|| Fraction::new(0, 1))
    }
}

/// A single movement within a larger musical work.
///
/// Classical works often consist of multiple movements with different
/// tempos, keys, and characters (e.g., a symphony's four movements).
#[derive(Debug, Clone, PartialEq)]
pub struct Movement {
    pub name: Option<String>,                // Movement name or number
    pub timeline: Timeline,                  // The musical content
    pub context_changes: Vec<ContextChange>, // Movement-level context changes
}

impl Movement {
    pub fn new(name: Option<String>) -> Self {
        Self {
            name,
            timeline: Timeline::default(),
            context_changes: Vec::new(),
        }
    }

    pub fn set_timeline(&mut self, timeline: Timeline) {
        self.timeline = timeline;
    }

    pub fn with_timeline(mut self, timeline: Timeline) -> Self {
        self.set_timeline(timeline);
        self
    }

    pub fn add_context_change(&mut self, change: ContextChange) {
        self.context_changes.push(change);
    }

    pub fn with_context_change(mut self, change: ContextChange) -> Self {
        self.add_context_change(change);
        self
    }

    pub fn total_duration(&self) -> Fraction {
        self.timeline.total_duration()
    }
}

/// The top-level container for a complete musical work.
///
/// A score can either be:
/// - Multi-movement (symphony, sonata) with separate movements
/// - Single-timeline (song, short piece) with direct timeline
#[derive(Debug, Clone, Default, PartialEq)]
pub struct Score {
    pub name: Option<String>,                // Title of the work
    pub movements: Vec<Movement>,            // Multiple movements (if multi-movement)
    pub timeline: Option<Timeline>,          // Direct timeline (if single-movement)
    pub context_changes: Vec<ContextChange>, // Score-level context changes
}

impl Score {
    pub fn set_name(&mut self, name: String) {
        self.name = Some(name);
    }
    pub fn with_name(mut self, name: String) -> Self {
        self.set_name(name);
        self
    }

    pub fn add_movement(&mut self, movement: Movement) {
        self.movements.push(movement);
    }

    pub fn with_movement(mut self, movement: Movement) -> Self {
        self.add_movement(movement);
        self
    }

    pub fn set_timeline(&mut self, timeline: Timeline) {
        self.timeline = Some(timeline);
    }

    pub fn with_timeline(mut self, timeline: Timeline) -> Self {
        self.set_timeline(timeline);
        self
    }

    pub fn add_context_change(&mut self, change: ContextChange) {
        self.context_changes.push(change);
    }

    pub fn with_context_change(mut self, change: ContextChange) -> Self {
        self.add_context_change(change);
        self
    }

    /// Iterate the standalone timeline, if present, and then the named or unnamed movements.
    pub fn timelines(&self) -> impl Iterator<Item = (&Timeline, Option<&Movement>)> + Clone {
        self.timeline.iter().map(|timeline| (timeline, None)).chain(
            self.movements
                .iter()
                .map(|movement| (&movement.timeline, Some(movement))),
        )
    }

    /// Select a one-based movement in score order. A standalone timeline comes first.
    /// The result retains score and movement context and starts at the movement's own time zero.
    pub fn movement_score(&self, number: usize) -> Option<Self> {
        let mut timelines = self.timelines();
        let mut written_offset = Fraction::new(0, 1);
        let mut first_track = 0;
        for _ in 0..number.checked_sub(1)? {
            let (previous, _) = timelines.next()?;
            written_offset += previous.total_duration();
            first_track += previous.parts.len();
        }
        let (timeline, movement) = timelines.next()?;
        let mut result = Self {
            name: self.name.clone(),
            movements: movement.cloned().into_iter().collect(),
            timeline: movement.is_none().then(|| timeline.clone()),
            context_changes: self.context_changes.clone(),
        };
        // Only the performance clock resets on extraction. A patch's lanes
        // stay in the original written score, before delivery expands repeats.
        let selected = result
            .timeline
            .as_mut()
            .or_else(|| result.movements.first_mut().map(|m| &mut m.timeline))?;
        let players = selected.parts.len();
        for (player, part) in selected.parts.iter_mut().enumerate() {
            let authored_duration = part.total_duration() - part.offset;
            for change in &mut part.context_changes {
                if let MetadataValue::Spectra(patch) = &mut change.value {
                    patch.placement.get_or_insert(crate::spectra::Placement {
                        written_offset,
                        authored_duration,
                        track: first_track + player,
                        player,
                        players,
                    });
                }
            }
        }
        Some(result)
    }

    /// Render a one-based player part directly from its movement, retaining the shared
    /// clock, rehearsal marks and complete silence through the end of the movement.
    pub fn player_part(&self, movement: usize, player: usize) -> crate::errors::Result<Self> {
        use crate::errors::{AddSpan, Position};
        let span = Span::single(Position::start());
        let invalid =
            || ErrorSource::Music("No such movement or player part".into()).with_span(span);
        let mut score = self.movement_score(movement).ok_or_else(invalid)?;
        let (timeline, context) = if let Some(timeline) = &mut score.timeline {
            (timeline, score.context_changes.clone())
        } else {
            let movement = score.movements.first_mut().ok_or_else(invalid)?;
            let context = score
                .context_changes
                .iter()
                .chain(&movement.context_changes)
                .cloned()
                .collect();
            (&mut movement.timeline, context)
        };
        let context: Vec<_> = context
            .into_iter()
            .chain(timeline.context_changes.iter().cloned())
            .collect();
        let mut part = timeline
            .parts
            .get(player.checked_sub(1).ok_or_else(invalid)?)
            .cloned()
            .ok_or_else(invalid)?;
        let tempos = context::timeline_settings(timeline, &context, "tempos", |change| {
            match (&change.key, &change.value) {
                (MetadataKey::Tempo, MetadataValue::Number(bpm)) => Some(*bpm),
                _ => None,
            }
        })?;
        let meters = context::timeline_settings(timeline, &context, "time signatures", |change| {
            match (&change.key, &change.value) {
                (MetadataKey::TimeSignature, MetadataValue::TimeSignature(n, d)) => Some((*n, *d)),
                _ => None,
            }
        })?;
        let marks = context::rehearsal_marks(timeline, &context)?;
        let end = (timeline.total_duration().checked(span)? - part.offset).checked(span)?;
        let pad = |events: &mut Vec<MusicalEvent>| -> crate::errors::Result<()> {
            let last = events
                .iter()
                .map(|event| event.offset + event.total_duration())
                .max()
                .unwrap_or(Fraction::new(0, 1))
                .checked(span)?;
            if last < end {
                let mut tail = MusicalEvent::rest(Duration {
                    fraction: (end - last).checked(span)?,
                });
                tail.offset = last;
                events.push(tail);
            }
            Ok(())
        };
        if !part.events.is_empty() || part.staves.is_empty() {
            pad(&mut part.events)?;
        }
        for staff in &mut part.staves {
            if staff.voices.is_empty() {
                staff.voices.push(Voice::new());
            }
            for voice in &mut staff.voices {
                pad(&mut voice.events)?;
            }
        }
        for key in [MetadataKey::Page, MetadataKey::HeadingFont] {
            score.context_changes.extend(
                part.context_changes
                    .iter()
                    .rev()
                    .find(|change| change.key == key)
                    .cloned(),
            );
        }
        timeline.parts = vec![part];
        timeline
            .context_changes
            .extend(
                tempos
                    .into_iter()
                    .map(|(time_offset, tempo)| ContextChange {
                        time_offset,
                        key: MetadataKey::Tempo,
                        value: MetadataValue::Number(tempo),
                    }),
            );
        timeline
            .context_changes
            .extend(
                meters
                    .into_iter()
                    .map(|(time_offset, (n, d))| ContextChange {
                        time_offset,
                        key: MetadataKey::TimeSignature,
                        value: MetadataValue::TimeSignature(n, d),
                    }),
            );
        timeline
            .context_changes
            .extend(marks.into_iter().flat_map(|(time_offset, labels)| {
                labels.into_iter().map(move |label| ContextChange {
                    time_offset,
                    key: MetadataKey::Rehearsal,
                    value: MetadataValue::String(label),
                })
            }));
        Ok(score)
    }

    pub fn total_duration(&self) -> Fraction {
        self.timelines()
            .map(|(timeline, _)| timeline.total_duration())
            .sum()
    }

    /// Returns true if this score contains multiple movements.
    pub fn is_multi_movement(&self) -> bool {
        !self.movements.is_empty()
    }
}

/// Calculates the interval between two pitches in semitones.
///
/// # Arguments
/// * `ordered` - If true, returns signed interval (p2 - p1); if false, returns absolute value
pub fn pitch_interval(p1: &Pitch, p2: &Pitch, ordered: bool) -> i32 {
    let interval = p1.interval_to(p2);
    if ordered {
        interval
    } else {
        interval.abs()
    }
}

/// Calculates the interval between two pitch classes.
///
/// # Arguments
/// * `ordered` - If true, returns directed interval (0-11); if false, returns interval class (0-6)
pub fn pitch_class_interval(pc1: &PitchClass, pc2: &PitchClass, ordered: bool) -> u8 {
    if ordered {
        pc1.interval_to(pc2)
    } else {
        pc1.interval_class_to(pc2)
    }
}
