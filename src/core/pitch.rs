use super::{Interval, Invert, Transpose};
use crate::errors::{CoreResult, ErrorSource};
use std::hash::{Hash, Hasher};

#[derive(Debug, Clone, Copy)]
pub struct SpelledPitchClass(pub u8, Option<NoteSpelling>, i16);

/// Represents a pitch class in the chromatic scale (0-11).
///
/// A pitch class is an equivalence class of pitches that differ by octaves.
/// For example, all c notes (c4, c5, c6, etc.) belong to pitch class 0.
/// The 12 pitch classes correspond to the 12 semitones in an octave:
/// c=0, c#=1, d=2, d#=3, e=4, f=5, f#=6, g=7, g#=8, a=9, a#=10, b=11.
/// Use [`PitchClass::new`] to construct a chromatic pitch class from its number.
/// Read the chromatic value through `.0`.
pub type PitchClass = SpelledPitchClass;

/// Creates a pitch class from its raw chromatic value using the legacy constructor syntax.
#[allow(non_snake_case)]
pub const fn PitchClass(value: u8) -> PitchClass {
    SpelledPitchClass(value, None, 0)
}

#[derive(Debug, Clone, Copy)]
struct NoteSpelling {
    letter: char,
    accidentals: i8,
}

impl NoteSpelling {
    fn semitones_from_c(self) -> i32 {
        let naturals = [9, 11, 0, 2, 4, 5, 7]; // a through g
        naturals[(self.letter as u8 - b'a') as usize] + i32::from(self.accidentals)
    }

    fn note_name(self) -> String {
        let sign = if self.accidentals < 0 { "b" } else { "#" };
        format!(
            "{}{}",
            self.letter,
            sign.repeat(self.accidentals.unsigned_abs() as usize)
        )
    }
}

impl PitchClass {
    /// Creates a new pitch class, automatically wrapping values to 0-11 range.
    pub fn new(value: u8) -> Self {
        Self(value % 12, None, 0)
    }

    /// Creates a pitch class from a note name and accidentals.
    ///
    /// # Arguments
    /// * `note` - Base note name (c, d, e, f, g, a, b), case insensitive
    /// * `accidentals` - Number of semitones to adjust (positive for sharps, negative for flats)
    pub fn from_note_name(note: &str, accidentals: i32) -> CoreResult<Self> {
        let letter = match note.as_bytes() {
            [letter] if matches!(letter.to_ascii_lowercase(), b'a'..=b'g') => {
                letter.to_ascii_lowercase() as char
            }
            _ => return Err(ErrorSource::Music(format!("Invalid note name: {note}"))),
        };
        let accidentals = i8::try_from(accidentals).map_err(|_| {
            ErrorSource::Music(format!("Accidental count out of range: {accidentals}"))
        })?;
        let spelling = NoteSpelling {
            letter,
            accidentals,
        };
        let pitch_class = spelling.semitones_from_c().rem_euclid(12) as u8;
        Ok(Self(pitch_class, Some(spelling), 0))
    }

    /// Converts the pitch class to its enharmonic note name using sharps.
    ///
    /// Returns the simplest sharp-based representation of the pitch class.
    #[allow(clippy::wrong_self_convention)] // Preserve the public borrowed method signature.
    pub fn to_note_name(&self) -> String {
        self.canonical_spelling().note_name()
    }

    /// Returns the authored note name when there is one.
    pub fn written_note_name(&self) -> String {
        self.spelling().note_name()
    }

    fn canonical_spelling(&self) -> NoteSpelling {
        let letters = ['c', 'c', 'd', 'd', 'e', 'f', 'f', 'g', 'g', 'a', 'a', 'b'];
        let class = self.0 % 12;
        NoteSpelling {
            letter: letters[class as usize],
            accidentals: i8::from(matches!(class, 1 | 3 | 6 | 8 | 10)),
        }
    }

    fn spelling(&self) -> NoteSpelling {
        // `0` is public, so an edited chromatic value can invalidate an earlier spelling.
        self.1
            .filter(|spelling| spelling.semitones_from_c().rem_euclid(12) as u8 == self.0)
            .unwrap_or_else(|| self.canonical_spelling())
    }

    /// Calculates the interval class (smallest distance) between two pitch classes.
    ///
    /// Interval classes range from 0-6, representing the shortest path between
    /// pitch classes regardless of direction (up or down).
    pub fn interval_class_to(&self, other: &PitchClass) -> u8 {
        let interval = self.interval_to(other);
        std::cmp::min(interval, 12 - interval)
    }
}

impl PartialEq for PitchClass {
    fn eq(&self, other: &Self) -> bool {
        self.0 == other.0
    }
}

impl Eq for PitchClass {}

impl Hash for PitchClass {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.0.hash(state);
    }
}

impl Transpose for PitchClass {
    fn transpose(&self, semitones: i32) -> Self {
        let new_value = (i32::from(self.0) + semitones.rem_euclid(12)).rem_euclid(12) as u8;
        if new_value == self.0 {
            *self
        } else {
            Self::new(new_value)
        }
    }
}

impl Invert<PitchClass> for PitchClass {
    fn invert(&self, axis: &PitchClass) -> Self {
        let inverted = ((axis.0 as i32 - self.0 as i32) % 12 + 12) % 12;
        Self::new(inverted as u8)
    }
}

impl Interval for PitchClass {
    type Output = u8;
    fn interval_to(&self, other: &PitchClass) -> Self::Output {
        (((other.0 as i32 - self.0 as i32) % 12 + 12) % 12) as u8
    }
}

/// Represents a specific pitch with both pitch class and octave information.
///
/// The octave belongs to the written note. Equality and hashing compare the sounding pitch.
#[derive(Debug, Clone, Copy)]
pub struct Pitch {
    pub pitch_class: PitchClass,
    pub octave: i8,
}

impl Pitch {
    /// Creates a pitch from a MIDI note number (0-127).
    ///
    /// MIDI note 60 = c4 (middle C), 69 = a4 (440 Hz), etc.
    pub fn from_midi(midi_note: u8) -> Self {
        Self {
            pitch_class: PitchClass::new(midi_note % 12),
            octave: (midi_note / 12) as i8 - 1,
        }
    }

    /// Converts the pitch to a MIDI note number (0-127).
    ///
    /// Values are clamped to the valid MIDI range.
    pub fn to_midi(&self) -> u8 {
        self.sounding_semitone().clamp(0, 127) as u8
    }

    pub(crate) fn sounding_semitone(&self) -> i32 {
        12 * (i32::from(self.octave) + 1) + self.pitch_class.spelling().semitones_from_c()
    }

    /// The tuning displacement from the written chromatic pitch.
    pub fn cents(&self) -> i16 {
        self.pitch_class.2
    }

    pub(crate) fn with_cents(mut self, cents: i16) -> Self {
        self.pitch_class.2 = cents;
        self
    }

    pub fn sounding_cents(&self) -> i32 {
        100 * self.sounding_semitone() + i32::from(self.cents())
    }

    pub(crate) fn cents_from_hz(hz: f64) -> f64 {
        6900.0 + 1200.0 * (hz / 440.0).log2()
    }

    pub(crate) fn from_sounding_cents(cents: i32) -> Self {
        let midi = (cents + 50) / 100;
        Self::from_midi(midi as u8).with_cents((cents - midi * 100) as i16)
    }

    /// A Carmen expression that retains the pitch's spelling and tuning.
    pub fn source(&self) -> String {
        let note = self.to_note_name();
        if self.cents() == 0 {
            note
        } else {
            format!("tune({note}, {})", self.cents())
        }
    }

    /// Creates a pitch from note name, accidentals, and octave.
    pub fn from_note_name(note: &str, accidentals: i32, octave: i8) -> CoreResult<Self> {
        Ok(Self {
            pitch_class: PitchClass::from_note_name(note, accidentals)?,
            octave,
        })
    }

    pub fn to_note_name(&self) -> String {
        format!("{}{}", self.pitch_class.written_note_name(), self.octave)
    }

    /// Returns the written letter, accidental in semitones, and written octave.
    pub fn written(&self) -> (char, i8, i8) {
        let spelling = self.pitch_class.spelling();
        (spelling.letter, spelling.accidentals, self.octave)
    }
}

impl PartialEq for Pitch {
    fn eq(&self, other: &Self) -> bool {
        self.sounding_cents() == other.sounding_cents()
    }
}

impl Eq for Pitch {}

impl Hash for Pitch {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.sounding_cents().hash(state);
    }
}

impl Interval for Pitch {
    type Output = i32;
    fn interval_to(&self, other: &Pitch) -> Self::Output {
        other.sounding_semitone() - self.sounding_semitone()
    }
}

impl Transpose for Pitch {
    fn transpose(&self, semitones: i32) -> Self {
        if semitones == 0 {
            return *self;
        }
        let new_midi = (i64::from(self.to_midi()) + i64::from(semitones)).clamp(0, 127) as u8;
        Self::from_midi(new_midi).with_cents(self.cents())
    }
}

impl Invert<PitchClass> for Pitch {
    fn invert(&self, axis: &PitchClass) -> Self {
        let octave = self.sounding_semitone().div_euclid(12) - 1;
        Self {
            pitch_class: self.pitch_class.invert(axis),
            octave: octave.clamp(i32::from(i8::MIN), i32::from(i8::MAX)) as i8,
        }
        .with_cents(-self.cents())
    }
}

impl Invert<Pitch> for Pitch {
    fn invert(&self, axis: &Pitch) -> Self {
        let cents = (2 * axis.sounding_cents() - self.sounding_cents()).clamp(0, 12700);
        Self::from_sounding_cents(cents)
    }
}
