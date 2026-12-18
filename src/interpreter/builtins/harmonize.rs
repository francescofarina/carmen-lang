use super::{
    ranked_paths::{self, Node, Path},
    sequence::integer,
    study::playable_pitch,
    BuiltinFunction,
};
use crate::core::Pitch;
use crate::errors::{AddSpan, ErrorSource, Result, Span};
use crate::interpreter::Value;
use std::ops::RangeInclusive;

const SATB_VOICES: [&str; 4] = ["bass", "tenor", "alto", "soprano"];
// shortcut: Bound interactive search, revisit if wider ranges need a different solver.
const MAX_VOICINGS: usize = 768;
const WORK_LIMIT: usize = 8_000_000;
type Voicing = Vec<u8>;

pub(super) struct Harmonize;

impl BuiltinFunction for Harmonize {
    fn name(&self) -> &'static str {
        "harmonize"
    }

    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        let invalid = |message: &str| ErrorSource::Argument(message.into()).with_span(*span);
        let [Value::List(chords), Value::List(ranges)] = args else {
            return Err(invalid(
                "harmonize needs a chord progression and voice ranges",
            ));
        };
        if !(1..=64).contains(&chords.len()) {
            return Err(invalid("Supply 1 to 64 harmony bars"));
        }
        let ranges = voice_ranges(ranges, *span)?;
        let n_voices = ranges.len();
        let mut settings = Settings::for_voices(n_voices);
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
                ("spacing", Value::List(values)) if values.len() == n_voices - 1 => {
                    let mut parsed = Vec::with_capacity(values.len());
                    for value in values {
                        let Value::Number(value) = value else {
                            return Err(invalid("Spacing needs integer limits in semitones"));
                        };
                        parsed.push(bounded(*value, "Spacing", 36, *span)?);
                    }
                    settings.spacing = parsed;
                    2
                }
                ("alternative", Value::Number(value)) => {
                    settings.alternative = usize::from(bounded(*value, "Alternative", 4, *span)?);
                    3
                }
                _ => {
                    return Err(invalid(
                        "Use fixed=[one row per bar], max_leap=1..24, spacing=[limits], or alternative=1..4",
                    ))
                }
            };
            if std::mem::replace(&mut seen[index], true) {
                return Err(invalid("Supply each harmonize option once"));
            }
        }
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
        let voicings = solve(&slots, &ranges, &settings, *span)?;
        Ok(Value::List(
            (0..n_voices)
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

#[derive(Clone)]
struct Settings {
    max_leap: u8,
    spacing: Vec<u8>,
    alternative: usize,
}

impl Settings {
    fn for_voices(n: usize) -> Self {
        let mut spacing = vec![12; n.saturating_sub(1)];
        if !spacing.is_empty() {
            spacing[0] = 19;
        }
        Self {
            max_leap: 7,
            spacing,
            alternative: 1,
        }
    }
}

fn voice_label(index: usize, total: usize) -> String {
    if total == 4 {
        SATB_VOICES[index].to_string()
    } else {
        format!("voice {}", index + 1)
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

fn voice_ranges(values: &[Value], span: Span) -> Result<Vec<RangeInclusive<u8>>> {
    if !(2..=6).contains(&values.len()) {
        return Err(ErrorSource::Argument(
            "Supply 2 to 6 (low, high) voice ranges in ascending voice order".into(),
        )
        .with_span(span));
    }
    let total = values.len();
    let mut ranges = Vec::with_capacity(total);
    for (i, value) in values.iter().enumerate() {
        let voice = voice_label(i, total);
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
    Ok(ranges)
}

struct Slot {
    members: [Option<Pitch>; 12],
    required: u16,
    fixed: Vec<Option<Pitch>>,
}

impl Slot {
    fn new(
        chord: &Value,
        fixed: Option<&Value>,
        ranges: &[RangeInclusive<u8>],
        bar: usize,
        span: Span,
    ) -> Result<Self> {
        let n_voices = ranges.len();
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
        let min_pcs = if n_voices >= 3 { 3 } else { 2 };
        let max_pcs = n_voices.min(6) as u32;
        if !(min_pcs..=max_pcs).contains(&required.count_ones())
            || chord.pitches.len() > n_voices.max(4)
        {
            return Err(invalid(
                "a harmony needs distinct chord tones matching the ensemble voice count",
            ));
        }
        let mut locked = vec![None; n_voices];
        match fixed {
            None | Some(Value::Rest) => {}
            Some(Value::List(notes)) if notes.len() == n_voices => {
                for (voice, note) in notes.iter().enumerate() {
                    if matches!(note, Value::Rest) {
                        continue;
                    }
                    let name = voice_label(voice, n_voices);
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
                    "a fixed row needs one entry per voice with ~ for free voices",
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
        ranges: &[RangeInclusive<u8>],
        spacing: &[u8],
        bar: usize,
        span: Span,
        work: &mut usize,
    ) -> Result<Vec<Voicing>> {
        let n_voices = ranges.len();
        let domains: Vec<Vec<u8>> = (0..n_voices)
            .map(|voice| {
                self.fixed[voice].map_or_else(
                    || {
                        ranges[voice]
                            .clone()
                            .filter(|midi| self.required & pitch_bit(*midi) != 0)
                            .collect()
                    },
                    |pitch| vec![pitch.to_midi()],
                )
            })
            .collect();
        if let Some(voice) = domains.iter().position(Vec::is_empty) {
            return Err(bar_error(
                bar,
                &format!(
                    "the {} range contains no notes from this chord",
                    voice_label(voice, n_voices)
                ),
                span,
            ));
        }

        let mut voicings = Vec::new();
        let mut current = Vec::with_capacity(n_voices);
        let mut complete = false;
        let mut ordered = false;

        #[allow(clippy::too_many_arguments)]
        fn search(
            slot: &Slot,
            domains: &[Vec<u8>],
            spacing: &[u8],
            voice: usize,
            mask: u16,
            current: &mut Vec<u8>,
            voicings: &mut Vec<Voicing>,
            complete: &mut bool,
            ordered: &mut bool,
            bar: usize,
            span: Span,
            work: &mut usize,
        ) -> Result<()> {
            if voice == domains.len() {
                charge(work, bar, span)?;
                if mask != slot.required {
                    return Ok(());
                }
                *complete = true;
                for i in 0..current.len() - 1 {
                    if current[i] >= current[i + 1] {
                        return Ok(());
                    }
                }
                *ordered = true;
                for i in 0..current.len() - 1 {
                    if current[i + 1] - current[i] > spacing[i] {
                        return Ok(());
                    }
                }
                if voicings.len() == MAX_VOICINGS {
                    return Err(bar_error(
                        bar,
                        "too many voicings. Narrow the ranges or fix a voice",
                        span,
                    ));
                }
                voicings.push(current.clone());
                return Ok(());
            }
            for &midi in &domains[voice] {
                if voice > 0 {
                    let prev = current[voice - 1];
                    if midi <= prev || midi - prev > spacing[voice - 1] {
                        continue;
                    }
                }
                current.push(midi);
                search(
                    slot,
                    domains,
                    spacing,
                    voice + 1,
                    mask | pitch_bit(midi),
                    current,
                    voicings,
                    complete,
                    ordered,
                    bar,
                    span,
                    work,
                )?;
                current.pop();
            }
            Ok(())
        }

        // Fast pass keeping ordered+spacing pruning; also verify completeness/ordering on failure
        search(
            self,
            &domains,
            spacing,
            0,
            0,
            &mut current,
            &mut voicings,
            &mut complete,
            &mut ordered,
            bar,
            span,
            work,
        )?;

        if voicings.is_empty() {
            // Check whether any complete voicing exists ignoring spacing/order to give accurate diagnostic
            let (has_complete, has_ordered) = check_feasibility(self.required, &domains);
            let reason = if !has_complete {
                "ranges and fixed notes cannot cover every chord tone"
            } else if !has_ordered {
                "a complete chord would require a voice crossing or unison"
            } else {
                "a complete ordered voicing exceeds the spacing limits"
            };
            return Err(bar_error(bar, reason, span));
        }
        Ok(voicings)
    }
}

fn check_feasibility(required: u16, domains: &[Vec<u8>]) -> (bool, bool) {
    struct FeasibilityState {
        complete: bool,
        ordered: bool,
        steps: usize,
    }
    fn dfs(
        required: u16,
        domains: &[Vec<u8>],
        voice: usize,
        prev: Option<u8>,
        mask: u16,
        ordered: bool,
        state: &mut FeasibilityState,
    ) {
        if state.ordered || state.steps > 50_000 {
            return;
        }
        state.steps += 1;
        if voice == domains.len() {
            if mask == required {
                state.complete = true;
                if ordered {
                    state.ordered = true;
                }
            }
            return;
        }
        for &m in &domains[voice] {
            let next_ordered = ordered && prev.is_none_or(|p| m > p);
            dfs(
                required,
                domains,
                voice + 1,
                Some(m),
                mask | pitch_bit(m),
                next_ordered,
                state,
            );
        }
    }
    let mut state = FeasibilityState {
        complete: false,
        ordered: false,
        steps: 0,
    };
    dfs(required, domains, 0, None, 0, true, &mut state);
    (state.complete, state.ordered)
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

fn solve(
    slots: &[Slot],
    ranges: &[RangeInclusive<u8>],
    settings: &Settings,
    span: Span,
) -> Result<Vec<Voicing>> {
    let mut work = WORK_LIMIT;
    let n_voices = ranges.len();
    let mut rows: Vec<Vec<Node<Voicing>>> = Vec::with_capacity(slots.len());
    for (index, slot) in slots.iter().enumerate() {
        let bar = index + 1;
        let mut row = Vec::new();
        let mut within_leap = false;
        for pitches in slot.voicings(ranges, &settings.spacing, bar, span, &mut work)? {
            let mut paths = Vec::new();
            if let Some(previous) = rows.last() {
                for (parent, node) in previous.iter().enumerate() {
                    charge(&mut work, bar, span)?;
                    let mut max_step = 0u8;
                    let mut motion = 0u64;
                    for (&pitch, &prev) in pitches.iter().zip(&node.value).take(n_voices) {
                        let step = pitch.abs_diff(prev);
                        if step > max_step {
                            max_step = step;
                        }
                        motion += u64::from(step);
                    }
                    if max_step > settings.max_leap {
                        continue;
                    }
                    within_leap = true;
                    if has_parallel_perfect(&node.value, &pitches) {
                        continue;
                    }
                    ranked_paths::extend(
                        &mut paths,
                        &node.paths,
                        parent,
                        motion,
                        settings.alternative,
                    );
                }
            } else {
                paths.push(Path::default());
            }
            if !paths.is_empty() {
                row.push(Node {
                    value: pitches,
                    paths,
                });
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
    ranked_paths::finish(rows, settings.alternative).map_err(|count| {
        ErrorSource::Argument(format!(
            "Only {count} distinct harmonizations satisfy the constraints"
        ))
        .with_span(span)
    })
}

fn has_parallel_perfect(from: &[u8], to: &[u8]) -> bool {
    let n = from.len();
    for lower in 0..n.saturating_sub(1) {
        let direction = to[lower].cmp(&from[lower]);
        if direction.is_eq() {
            continue;
        }
        for upper in lower + 1..n {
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
