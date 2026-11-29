//! Musical fraction utilities for handling note durations, tuplets, and rhythmic calculations.
//!
//! This module provides a robust `Fraction` type for representing musical durations
//! as rational numbers, along with utilities for working with tuplets and dotted notes.

use crate::errors::{AddSpan, ErrorSource, Result as CarmenResult, Span};
use std::cmp::Ordering;
use std::fmt::{Display, Formatter, Result as FmtResult};
use std::iter::Sum;
use std::ops::{Add, AddAssign, Div, Mul, Sub, SubAssign};
use std::str::FromStr;

/// A struct representing a musical tuplet's properties.
///
/// Tuplets are rhythmic groupings where a certain number of notes are played
/// in the time normally occupied by a different number of notes. For example,
/// a triplet plays 3 notes in the time of 2 normal notes.
///
/// # Examples
///
/// ```
/// use carmen_lang::common::fraction::{TupletInfo, Fraction};
///
/// // A triplet: 3 eighth notes in the time of 2 eighth notes
/// let triplet = TupletInfo {
///     tuplet_number: 3,
///     normal_number: 2,
///     base_duration: 8,
/// };
///
/// // Each note in the triplet has duration 2/(8*3) = 1/12
/// let duration = triplet.tuplet_duration();
/// assert_eq!(duration, Fraction::new(1, 12));
/// ```
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct TupletInfo {
    /// The number of notes in the tuplet (e.g., 3 for a triplet).
    pub tuplet_number: u32,
    /// The number of normal notes that the tuplet fits into (e.g., 2 for a triplet).
    pub normal_number: u32,
    /// The denominator of the base note duration (e.g., 8 for an eighth-note-based tuplet).
    pub base_duration: u32,
}

impl TupletInfo {
    /// Calculates the duration of each individual note within the tuplet.
    ///
    /// The duration is calculated as: `normal_number / (base_duration * tuplet_number)`
    ///
    /// For a triplet (3 notes in time of 2), each note gets 2/3 of the base duration.
    /// If the base duration is an eighth note (1/8), each triplet note is 2/(8*3) = 1/12.
    pub fn tuplet_duration(&self) -> Fraction {
        Fraction::from_wide(
            self.normal_number.into(),
            u128::from(self.base_duration) * u128::from(self.tuplet_number),
        )
    }
}

/// Represents a rational number, always stored in its simplest form.
///
/// This type is specifically designed for musical duration calculations where
/// precision is critical. All fractions are automatically reduced to their
/// simplest form upon creation.
/// Arithmetic outside the representable range carries a zero denominator so callers
/// can distinguish overflow from a valid duration.
///
/// # Examples
///
/// ```
/// use carmen_lang::common::fraction::Fraction;
///
/// // Create a half note (1/2 duration)
/// let half_note = Fraction::new(1, 2);
///
/// // Create a quarter note (1/4 duration) - equivalent to 2/8
/// let quarter_note = Fraction::new(2, 8); // Automatically reduced to 1/4
/// assert_eq!(quarter_note, Fraction::new(1, 4));
///
/// // Add two quarter notes to get a half note
/// assert_eq!(quarter_note + quarter_note, half_note);
/// ```
#[derive(Debug, Clone, Copy, Eq)]
pub struct Fraction {
    pub numerator: u32,
    pub denominator: u32,
}

impl Fraction {
    /// Creates a new fraction in its simplest form.
    ///
    /// The fraction is automatically reduced using the greatest common divisor.
    ///
    /// # Panics
    ///
    /// Panics if the denominator is zero.
    ///
    /// # Examples
    ///
    /// ```
    /// use carmen_lang::common::fraction::Fraction;
    ///
    /// let f = Fraction::new(6, 8); // Automatically reduced to 3/4
    /// assert_eq!(f.numerator, 3);
    /// assert_eq!(f.denominator, 4);
    /// ```
    pub fn new(numerator: u32, denominator: u32) -> Self {
        if denominator == 0 {
            panic!("Denominator cannot be zero");
        }
        Self::from_wide(numerator.into(), denominator.into())
    }

    // Preserve the infallible arithmetic traits and let evaluation report overflow at its source.
    const INVALID: Self = Self {
        numerator: 1,
        denominator: 0,
    };

    fn from_wide(numerator: u128, denominator: u128) -> Self {
        if denominator == 0 {
            return Self::INVALID;
        }
        let (mut divisor, mut remainder) = (numerator, denominator);
        while remainder != 0 {
            (divisor, remainder) = (remainder, divisor % remainder);
        }
        match (
            u32::try_from(numerator / divisor),
            u32::try_from(denominator / divisor),
        ) {
            (Ok(numerator), Ok(denominator)) => Self {
                numerator,
                denominator,
            },
            _ => Self::INVALID,
        }
    }

    pub(crate) fn from_decimal(value: f64, span: Span) -> CarmenResult<Self> {
        if value == 0.0 {
            return Ok(Self::new(0, 1));
        }
        let decimal = value.to_string();
        let (whole, fractional) = decimal.split_once('.').unwrap_or((&decimal, ""));
        let numerator = format!("{whole}{fractional}").parse::<u128>();
        let denominator = 10u128.checked_pow(fractional.len() as u32);
        match (numerator, denominator) {
            (Ok(numerator), Some(denominator)) => Self::from_wide(numerator, denominator),
            _ => Self::INVALID,
        }
        .checked(span)
    }

    pub(crate) fn checked(self, span: Span) -> CarmenResult<Self> {
        if self.denominator == 0 {
            return Err(
                ErrorSource::Music("Rhythmic duration or offset out of range".into())
                    .with_span(span),
            );
        }
        Ok(self)
    }

    /// Converts the fraction to a floating-point number.
    ///
    /// # Examples
    ///
    /// ```
    /// use carmen_lang::common::fraction::Fraction;
    ///
    /// let quarter_note = Fraction::new(1, 4);
    /// assert_eq!(quarter_note.to_f64(), 0.25);
    /// ```
    pub fn to_f64(&self) -> f64 {
        self.numerator as f64 / self.denominator as f64
    }

    /// Checks if this fraction represents a standard binary musical duration.
    ///
    /// Standard binary durations are those that can be written with standard note values
    /// and dots in traditional musical notation. These have:
    /// - A denominator that is a power of 2 (1, 2, 4, 8, 16, etc.)
    /// - A numerator of the form 2^k - 1 (which allows for dotted notes)
    ///
    /// # Examples
    ///
    /// ```
    /// use carmen_lang::common::fraction::Fraction;
    ///
    /// // Standard durations
    /// assert!(Fraction::new(1, 4).is_standard_binary()); // Quarter note
    /// assert!(Fraction::new(3, 8).is_standard_binary()); // Dotted quarter note
    /// assert!(Fraction::new(1, 8).is_standard_binary()); // Eighth note
    ///
    /// // Non-standard durations (require tuplets)
    /// assert!(!Fraction::new(1, 6).is_standard_binary()); // Triplet eighth
    /// assert!(!Fraction::new(2, 3).is_standard_binary()); // Complex duration
    /// ```
    pub fn is_standard_binary(&self) -> bool {
        // Denominator must be a power of two.
        if self.denominator == 0 || (self.denominator & (self.denominator - 1)) != 0 {
            return false;
        }
        // Numerator must be of the form 2^k - 1, which means numerator + 1 is a power of two.
        if self.numerator == 0 {
            return false;
        }
        let n_plus_1 = u64::from(self.numerator) + 1;
        (n_plus_1 & (n_plus_1 - 1)) == 0
    }

    /// Returns a new fraction with the specified number of dots applied.
    ///
    /// In musical notation, dots extend a note's duration. Each dot adds half
    /// of the note's current duration. The mathematical formula for n dots is:
    /// `duration * (2^(n+1) - 1) / 2^n`
    ///
    /// # Examples
    ///
    /// ```
    /// use carmen_lang::common::fraction::Fraction;
    ///
    /// let quarter = Fraction::new(1, 4);
    ///
    /// // Single dot: quarter + eighth = 3/8
    /// let dotted_quarter = quarter.with_dots(1);
    /// assert_eq!(dotted_quarter, Fraction::new(3, 8));
    ///
    /// // Double dot: quarter + eighth + sixteenth = 7/16
    /// let double_dotted_quarter = quarter.with_dots(2);
    /// assert_eq!(double_dotted_quarter, Fraction::new(7, 16));
    /// ```
    pub fn with_dots(&self, dots: u32) -> Self {
        if dots == 0 {
            return *self;
        }
        if dots >= 63 {
            return Self::INVALID;
        }
        let multiplier = 1u128 << dots;
        Self::from_wide(
            u128::from(self.numerator) * (2 * multiplier - 1),
            u128::from(self.denominator) * multiplier,
        )
    }

    /// Converts this fraction to tuplet information if it represents a non-standard duration.
    ///
    /// Returns `None` if the fraction represents a standard binary duration that can be
    /// notated without tuplets. Otherwise, returns the tuplet information needed to
    /// represent this duration.
    ///
    /// The algorithm finds the closest longer standard duration as the tuplet base,
    /// then calculates how many tuplet notes fit in the time of how many normal notes.
    ///
    /// # Examples
    ///
    /// ```
    /// use carmen_lang::common::fraction::{Fraction, TupletInfo};
    ///
    /// // Standard duration - no tuplet needed
    /// let quarter = Fraction::new(1, 4);
    /// assert!(quarter.to_tuplet_info().is_none());
    ///
    /// // Triplet eighth note: 1/12 = 2/(8*3), so 3 notes in time of 2
    /// let triplet_eighth = Fraction::new(1, 12);
    /// let tuplet_info = triplet_eighth.to_tuplet_info().unwrap();
    /// assert_eq!(tuplet_info.tuplet_number, 3);
    /// assert_eq!(tuplet_info.normal_number, 2);
    /// assert_eq!(tuplet_info.base_duration, 8);
    /// ```
    pub fn to_tuplet_info(&self) -> Option<TupletInfo> {
        if self.is_standard_binary() || self.numerator == 0 || self.denominator == 0 {
            return None;
        }

        let mut base_duration: u64 = 1;
        while base_duration * u64::from(self.numerator) < u64::from(self.denominator) {
            base_duration *= 2;
        }
        let base_duration = (base_duration / 2).max(1) as u32;
        let ratio = Self::from_wide(
            u128::from(self.numerator) * u128::from(base_duration),
            self.denominator.into(),
        );
        Some(TupletInfo {
            tuplet_number: ratio.denominator,
            normal_number: ratio.numerator,
            base_duration,
        })
    }

    /// Returns the reciprocal of this fraction (denominator/numerator).
    ///
    /// # Panics
    ///
    /// Panics if the numerator is zero (division by zero).
    ///
    /// # Examples
    ///
    /// ```
    /// use carmen_lang::common::fraction::Fraction;
    ///
    /// let quarter = Fraction::new(1, 4);
    /// let reciprocal = quarter.reciprocal();
    /// assert_eq!(reciprocal, Fraction::new(4, 1));
    /// ```
    pub fn reciprocal(&self) -> Self {
        if self.denominator == 0 {
            return Self::INVALID;
        }
        if self.numerator == 0 {
            panic!("Cannot calculate the reciprocal of zero");
        }
        Self {
            numerator: self.denominator,
            denominator: self.numerator,
        }
    }
}

impl PartialEq for Fraction {
    fn eq(&self, other: &Self) -> bool {
        self.numerator == other.numerator && self.denominator == other.denominator
    }
}

impl PartialOrd for Fraction {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for Fraction {
    fn cmp(&self, other: &Self) -> Ordering {
        (self.numerator as u64 * other.denominator as u64)
            .cmp(&(other.numerator as u64 * self.denominator as u64))
    }
}

impl Display for Fraction {
    fn fmt(&self, f: &mut Formatter<'_>) -> FmtResult {
        write!(f, "{}/{}", self.numerator, self.denominator)
    }
}

impl FromStr for Fraction {
    type Err = &'static str;

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        let parts: Vec<&str> = s.split('/').collect();
        match *parts.as_slice() {
            [num_str] => {
                let numerator = num_str.parse::<u32>().map_err(|_| "Invalid numerator")?;
                Ok(Fraction::new(numerator, 1))
            }
            [num_str, den_str] => {
                let numerator = num_str.parse::<u32>().map_err(|_| "Invalid numerator")?;
                let denominator = den_str.parse::<u32>().map_err(|_| "Invalid denominator")?;
                if denominator == 0 {
                    Err("Denominator cannot be zero")
                } else {
                    Ok(Fraction::new(numerator, denominator))
                }
            }
            _ => Err("Invalid fraction format"),
        }
    }
}

impl Add for Fraction {
    type Output = Self;

    /// Adds two fractions using cross-multiplication.
    ///
    fn add(self, rhs: Self) -> Self::Output {
        Self::from_wide(
            u128::from(self.numerator) * u128::from(rhs.denominator)
                + u128::from(rhs.numerator) * u128::from(self.denominator),
            u128::from(self.denominator) * u128::from(rhs.denominator),
        )
    }
}

impl AddAssign for Fraction {
    fn add_assign(&mut self, rhs: Self) {
        *self = *self + rhs;
    }
}

impl AddAssign<u32> for Fraction {
    fn add_assign(&mut self, rhs: u32) {
        *self = *self + Self::new(rhs, 1);
    }
}

impl Add<u32> for Fraction {
    type Output = Self;

    fn add(self, rhs: u32) -> Self::Output {
        self + Self::new(rhs, 1)
    }
}

impl Sub for Fraction {
    type Output = Self;

    /// Subtracts two fractions using cross-multiplication.
    ///
    /// Returns 0/1 if the result would be negative (underflow protection).
    fn sub(self, rhs: Self) -> Self::Output {
        let numerator = (u128::from(self.numerator) * u128::from(rhs.denominator))
            .saturating_sub(u128::from(rhs.numerator) * u128::from(self.denominator));
        Self::from_wide(
            numerator,
            u128::from(self.denominator) * u128::from(rhs.denominator),
        )
    }
}

impl SubAssign for Fraction {
    fn sub_assign(&mut self, rhs: Self) {
        *self = *self - rhs;
    }
}

impl Sum<Fraction> for Fraction {
    fn sum<I: Iterator<Item = Fraction>>(iter: I) -> Self {
        iter.fold(Fraction::new(0, 1), |a, b| a + b)
    }
}

impl Mul for Fraction {
    type Output = Self;

    fn mul(self, rhs: Self) -> Self::Output {
        Self::from_wide(
            u128::from(self.numerator) * u128::from(rhs.numerator),
            u128::from(self.denominator) * u128::from(rhs.denominator),
        )
    }
}

impl Div for Fraction {
    type Output = Self;

    fn div(self, rhs: Self) -> Self::Output {
        if rhs.denominator == 0 {
            return Self::INVALID;
        }
        Self::from_wide(
            u128::from(self.numerator) * u128::from(rhs.denominator),
            u128::from(self.denominator) * u128::from(rhs.numerator),
        )
    }
}

impl Mul<u32> for Fraction {
    type Output = Self;

    fn mul(self, rhs: u32) -> Self::Output {
        Self::from_wide(
            u128::from(self.numerator) * u128::from(rhs),
            self.denominator.into(),
        )
    }
}
