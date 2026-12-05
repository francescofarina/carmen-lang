use super::{sequence::integer, study::playable_pitch, BuiltinFunction};
use crate::core::Pitch;
use crate::errors::{AddSpan, ErrorSource, Result, Span};
use crate::interpreter::Value;
use std::ops::RangeInclusive;

const VOICES: [&str; 4] = ["bass", "tenor", "alto", "soprano"];
// shortcut: Bound interactive search, revisit if wider ranges need a different solver.
const MAX_VOICINGS: usize = 768;
const WORK_LIMIT: usize = 8_000_000;
type Voicing = [u8; 4];

pub(super) struct Harmonize;

impl BuiltinFunction for Harmonize {
    fn name(&self) -> &'static str {
        "harmonize"
    }

    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        let invalid = |message: &str| ErrorSource::Argument(message.into()).with_span(*span);
        let [Value::List(chords), Value::List(ranges)] = args else {
            return Err(invalid(
                "harmonize needs a chord progression and four voice ranges",
            ));
        };
        if !(1..=64).contains(&chords.len()) {
            return Err(invalid("Supply 1 to 64 harmony bars"));
        }
        let mut settings = Settings::default();
        let mut fixed = None;
        let mut seen = [false; 4];
        for (name, value) in kwargs {
            let index = match (name.as_str(), value) {
                ("fixed", Value::List(rows)) if rows.len() == chords.len() => {
                    fixed = Some(rows);
                    0
                }
                ("max_leap", Value::Number(value)) => {
                    settings.max_leap = bounded(*value, "Maximum leap", 24, *span)?;
                    1
                }
                ("spacing", Value::List(values)) if values.len() == 3 => {
                    for (output, value) in settings.spacing.iter_mut().zip(values) {
                        let Value::Number(value) = value else {
                            return Err(invalid("Spacing needs three integer limits in semitones"));
                        };
                        *output = bounded(*value, "Spacing", 36, *span)?;
                    }
                    2
                }
                ("alternative", Value::Number(value)) => {
                    settings.alternative = usize::from(bounded(*value, "Alternative", 4, *span)?);
                    3
                }
                _ => return Err(invalid(
                    "Use fixed=[one row per bar], max_leap=1..24, spacing=[three limits], or alternative=1..4",
                )),
            };
            if std::mem::replace(&mut seen[index], true) {
                return Err(invalid("Supply each harmonize option once"));
            }
        }
        let ranges = voice_ranges(ranges, *span)?;
        let slots = chords
            .iter()
            .enumerate()
            .map(|(index, chord)| {
                Slot::new(
                    chord,
                    fixed.map(|rows| &rows[index]),
                    &ranges,
                    index + 1,
                    *span,
                )
            })
            .collect::<Result<Vec<_>>>()?;
        let voicings = solve(&slots, &ranges, settings, *span)?;
        Ok(Value::List(
            (0..4)
                .map(|voice| {
                    Value::List(
                        slots
                            .iter()
                            .zip(&voicings)
                            .map(|(slot, notes)| Value::Pitch(slot.pitch(voice, notes[voice])))
                            .collect(),
                    )
                })
                .collect(),
        ))
    }
}

#[derive(Clone, Copy)]
struct Settings {
    max_leap: u8,
    spacing: [u8; 3],
    alternative: usize,
}

impl Default for Settings {
    fn default() -> Self {
        Self {
            max_leap: 7,
            spacing: [19, 12, 12],
            alternative: 1,
        }
    }
}

fn bounded(number: f64, label: &str, maximum: u8, span: Span) -> Result<u8> {
    let value = integer(number, label, span)?;
    if (1..=i32::from(maximum)).contains(&value) {
        Ok(value as u8)
    } else {
        Err(ErrorSource::Argument(format!("{label} must be from 1 to {maximum}")).with_span(span))
    }
}

fn voice_ranges(values: &[Value], span: Span) -> Result<[RangeInclusive<u8>; 4]> {
    let mut ranges = Vec::new();
    for (value, voice) in values.iter().zip(VOICES) {
        let pair = match value {
            Value::Chord(pair) => pair.pitches.as_slice(),
            _ => &[],
        };
        let invalid = || {
            ErrorSource::Argument(format!(
                "The {voice} range needs a playable low and high pitch in ascending order"
            ))
            .with_span(span)
        };
        let [low, high] = pair else {
            return Err(invalid());
        };
        let low = playable_pitch(&Value::Pitch(*low))
            .ok_or_else(invalid)?
            .to_midi();
        let high = playable_pitch(&Value::Pitch(*high))
            .ok_or_else(invalid)?
            .to_midi();
        if low > high {
            return Err(
                ErrorSource::Argument(format!("The {voice} range is reversed")).with_span(span),
            );
        }
        ranges.push(low..=high);
    }
    if values.len() != VOICES.len() {
        return Err(ErrorSource::Argument(
            "Supply four (low, high) ranges in bass, tenor, alto, soprano order".into(),
        )
        .with_span(span));
    }
    Ok(ranges.try_into().expect("four validated ranges"))
}

struct Slot {
    members: [Option<Pitch>; 12],
    required: u16,
    fixed: [Option<Pitch>; 4],
}

impl Slot {
    fn new(
        chord: &Value,
        fixed: Option<&Value>,
        ranges: &[RangeInclusive<u8>; 4],
        bar: usize,
        span: Span,
    ) -> Result<Self> {
        let invalid = |message: &str| bar_error(bar, message, span);
        let Value::Chord(chord) = chord else {
            return Err(invalid("supply a chord such as (c4, e4, g4)"));
        };
        let mut members = [None; 12];
        let mut required = 0_u16;
        for pitch in &chord.pitches {
            let pitch = playable_pitch(&Value::Pitch(*pitch))
                .ok_or_else(|| invalid("chord notes must be playable twelve-tone pitches"))?;
            let class = usize::from(pitch.to_midi() % 12);
            members[class].get_or_insert(pitch);
            required |= 1 << class;
        }
        if !(3..=4).contains(&required.count_ones()) || chord.pitches.len() > 4 {
            return Err(invalid("a harmony needs three or four distinct pitch classes in a chord of at most four notes"));
        }
        let mut locked = [None; 4];
        match fixed {
            None | Some(Value::Rest) => {}
            Some(Value::List(notes)) if notes.len() == 4 => {
                for (voice, note) in notes.iter().enumerate() {
                    if matches!(note, Value::Rest) {
                        continue;
                    }
                    let name = VOICES[voice];
                    let pitch = playable_pitch(note).ok_or_else(|| {
                        invalid(&format!("fixed {name} needs a playable twelve-tone pitch"))
                    })?;
                    if !ranges[voice].contains(&pitch.to_midi()) {
                        return Err(invalid(&format!(
                            "fixed {name} {} is outside its range",
                            pitch.source()
                        )));
                    }
                    if members[usize::from(pitch.to_midi() % 12)].is_none() {
                        return Err(invalid(&format!(
                            "fixed {name} {} is outside the chord",
                            pitch.source()
                        )));
                    }
                    locked[voice] = Some(pitch);
                }
            }
            _ => {
                return Err(invalid(
                    "a fixed row needs [bass, tenor, alto, soprano] with ~ for free voices",
                ))
            }
        }
        Ok(Self {
            members,
            required,
            fixed: locked,
        })
    }

    fn pitch(&self, voice: usize, midi: u8) -> Pitch {
        if let Some(pitch) = self.fixed[voice] {
            return pitch;
        }
        let mut pitch = self.members[usize::from(midi % 12)].expect("voicing uses the chord");
        let octaves = (i32::from(midi) - pitch.sounding_semitone()) / 12;
        pitch.octave = (i32::from(pitch.octave) + octaves) as i8;
        pitch
    }

    fn voicings(
        &self,
        ranges: &[RangeInclusive<u8>; 4],
        spacing: [u8; 3],
        bar: usize,
        span: Span,
        work: &mut usize,
    ) -> Result<Vec<Voicing>> {
        let domains: [Vec<_>; 4] = std::array::from_fn(|voice| {
            self.fixed[voice].map_or_else(
                || {
                    ranges[voice]
                        .clone()
                        .filter(|midi| self.required & pitch_bit(*midi) != 0)
                        .collect()
                },
                |pitch| vec![pitch.to_midi()],
            )
        });
        if let Some(voice) = domains.iter().position(Vec::is_empty) {
            return Err(bar_error(
                bar,
                &format!(
                    "the {} range contains no notes from this chord",
                    VOICES[voice]
                ),
                span,
            ));
        }
        let mut voicings = Vec::new();
        let (mut complete, mut ordered) = (false, false);
        for &bass in &domains[0] {
            for &tenor in &domains[1] {
                let lower = pitch_bit(bass) | pitch_bit(tenor);
                for &alto in &domains[2] {
                    let three = lower | pitch_bit(alto);
                    for &soprano in &domains[3] {
                        charge(work, bar, span)?;
                        if three | pitch_bit(soprano) != self.required {
                            continue;
                        }
                        complete = true;
                        if !(bass < tenor && tenor < alto && alto < soprano) {
                            continue;
                        }
                        ordered = true;
                        if tenor - bass > spacing[0]
                            || alto - tenor > spacing[1]
                            || soprano - alto > spacing[2]
                        {
                            continue;
                        }
                        if voicings.len() == MAX_VOICINGS {
                            return Err(bar_error(
                                bar,
                                "too many voicings. Narrow the ranges or fix a voice",
                                span,
                            ));
                        }
                        voicings.push([bass, tenor, alto, soprano]);
                    }
                }
            }
        }
        if voicings.is_empty() {
            let reason = if !complete {
                "ranges and fixed notes cannot cover every chord tone"
            } else if !ordered {
                "a complete chord would require a voice crossing or unison"
            } else {
                "a complete ordered voicing exceeds the spacing limits"
            };
            return Err(bar_error(bar, reason, span));
        }
        Ok(voicings)
    }
}

fn pitch_bit(midi: u8) -> u16 {
    1 << (midi % 12)
}

fn bar_error(bar: usize, message: &str, span: Span) -> crate::errors::CarmenError {
    ErrorSource::Argument(format!("Bar {bar}: {message}")).with_span(span)
}

fn charge(work: &mut usize, bar: usize, span: Span) -> Result<()> {
    if *work == 0 {
        return Err(bar_error(
            bar,
            "search limit reached. Narrow voice ranges or solve a shorter passage",
            span,
        ));
    }
    *work -= 1;
    Ok(())
}

#[derive(Clone, Copy, Ord, PartialOrd, Eq, PartialEq)]
struct Path {
    motion: u32,
    previous: usize,
    rank: usize,
}

struct Node {
    pitches: Voicing,
    paths: Vec<Path>,
}

fn solve(
    slots: &[Slot],
    ranges: &[RangeInclusive<u8>; 4],
    settings: Settings,
    span: Span,
) -> Result<Vec<Voicing>> {
    let mut work = WORK_LIMIT;
    let mut rows: Vec<Vec<Node>> = Vec::with_capacity(slots.len());
    for (index, slot) in slots.iter().enumerate() {
        let bar = index + 1;
        let mut row = Vec::new();
        let mut within_leap = false;
        for pitches in slot.voicings(ranges, settings.spacing, bar, span, &mut work)? {
            let mut paths = Vec::new();
            if let Some(previous) = rows.last() {
                for (parent, node) in previous.iter().enumerate() {
                    charge(&mut work, bar, span)?;
                    let steps: [u8; 4] =
                        std::array::from_fn(|voice| pitches[voice].abs_diff(node.pitches[voice]));
                    if steps.iter().any(|step| *step > settings.max_leap) {
                        continue;
                    }
                    within_leap = true;
                    if has_parallel_perfect(&node.pitches, &pitches) {
                        continue;
                    }
                    let motion: u32 = steps.into_iter().map(u32::from).sum();
                    for (rank, path) in node.paths.iter().enumerate() {
                        keep_best(
                            &mut paths,
                            Path {
                                motion: path.motion + motion,
                                previous: parent,
                                rank,
                            },
                            settings.alternative,
                        );
                    }
                }
            } else {
                paths.push(Path {
                    motion: 0,
                    previous: 0,
                    rank: 0,
                });
            }
            if !paths.is_empty() {
                row.push(Node { pitches, paths });
            }
        }
        if row.is_empty() {
            let reason = if within_leap {
                "all reachable connections within the leap limit contain parallel fifths or octaves"
            } else {
                "no reachable voicing fits the maximum leap from the previous bar"
            };
            return Err(bar_error(bar, reason, span));
        }
        rows.push(row);
    }
    let mut endings = Vec::new();
    for (previous, node) in rows
        .last()
        .expect("at least one harmony")
        .iter()
        .enumerate()
    {
        for (rank, path) in node.paths.iter().enumerate() {
            keep_best(
                &mut endings,
                Path {
                    motion: path.motion,
                    previous,
                    rank,
                },
                settings.alternative,
            );
        }
    }
    let Some(end) = endings.get(settings.alternative - 1) else {
        return Err(ErrorSource::Argument(format!(
            "Only {} distinct harmonizations satisfy the constraints",
            endings.len()
        ))
        .with_span(span));
    };
    let (mut index, mut rank) = (end.previous, end.rank);
    let mut result = Vec::with_capacity(slots.len());
    for row in rows.into_iter().rev() {
        let node = &row[index];
        result.push(node.pitches);
        let path = node.paths[rank];
        (index, rank) = (path.previous, path.rank);
    }
    result.reverse();
    Ok(result)
}

fn keep_best(paths: &mut Vec<Path>, candidate: Path, limit: usize) {
    let at = paths.partition_point(|path| *path <= candidate);
    if at < limit {
        paths.insert(at, candidate);
        paths.truncate(limit);
    }
}

fn has_parallel_perfect(from: &Voicing, to: &Voicing) -> bool {
    for lower in 0..3 {
        let direction = to[lower].cmp(&from[lower]);
        if direction.is_eq() {
            continue;
        }
        for upper in lower + 1..4 {
            let interval = (to[upper] - to[lower]) % 12;
            if matches!(interval, 0 | 7)
                && (from[upper] - from[lower]) % 12 == interval
                && to[upper].cmp(&from[upper]) == direction
            {
                return true;
            }
        }
    }
    false
}
