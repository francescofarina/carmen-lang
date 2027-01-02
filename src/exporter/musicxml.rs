use super::{
    dynamics::{self, Mark},
    lilypond::flatten_events,
    Exporter,
};
use crate::common::{
    fraction::{Fraction, TupletInfo},
    utils::gcd,
};
use crate::core::{
    context::{
        measures, rehearsal_marks, timeline_pickup, timeline_settings, Measure, StaffNotation,
    },
    Attribute, Clef, ContextChange, Dynamic, EventContent, KeySignature, MetadataKey,
    MetadataValue, MusicalEvent, Part, Score,
};
use crate::errors::{Position, Result, Span};
use crate::performance::{invalid, timeline_tempos};
use crate::spectra::notation;
use serde_json::json;
use std::collections::{BTreeMap, BTreeSet};
use std::fmt::Write as _;
use std::io::Write;

pub struct MusicXmlExporter;

const ZERO: Fraction = Fraction {
    numerator: 0,
    denominator: 1,
};
pub(crate) const NOTE_TYPES: [&str; 11] = [
    "whole", "half", "quarter", "eighth", "16th", "32nd", "64th", "128th", "256th", "512th",
    "1024th",
];

fn checked(value: Fraction) -> Result<Fraction> {
    value.checked(Span::single(Position::start()))
}

pub(crate) fn escape(text: &str) -> String {
    text.chars().fold(String::new(), |mut escaped, ch| {
        match ch {
            '&' => escaped.push_str("&amp;"),
            '<' => escaped.push_str("&lt;"),
            '>' => escaped.push_str("&gt;"),
            c if c.is_control() && !matches!(c, '\r' | '\n' | '\t') => escaped.push('�'),
            c => escaped.push(c),
        }
        escaped
    })
}

fn include_denominator(grid: &mut u32, value: Fraction) -> Result<()> {
    let den = checked(value)?.denominator;
    // Keep MusicXML divisions within the recommended range for MIDI-compatible readers.
    *grid = (*grid / gcd(*grid, den))
        .checked_mul(den)
        .filter(|grid| *grid <= 4 * 16_383)
        .ok_or_else(|| invalid(format!("MusicXML cannot represent exact timing at {value}")))?;
    Ok(())
}

fn ticks(grid: u32, value: Fraction) -> u64 {
    u64::from(grid / value.denominator) * u64::from(value.numerator)
}

struct Wedge {
    kind: &'static str,
    voice: Option<usize>,
    placement: &'static str,
    mark: Mark,
}

impl Wedge {
    fn write(&self, out: &mut String, staff: usize, offset: u64) {
        write!(out, "<direction placement=\"{}\">", self.placement).unwrap();
        let wedge = |out: &mut String, kind: &str| {
            write!(out, "<direction-type><wedge type=\"{kind}\"").unwrap();
            if (2..=16).contains(&staff) {
                write!(out, " number=\"{staff}\"").unwrap();
            }
            out.push_str("/></direction-type>");
        };
        if matches!(self.mark, Mark::Turn(_)) {
            wedge(out, "stop");
        }
        if self.kind == "stop" {
            wedge(out, self.kind);
        }
        let level = match self.mark {
            Mark::Relative => None,
            Mark::Start(d) | Mark::Turn(d) | Mark::End(d) | Mark::BeforeReset(d) => Some(d),
        };
        let reset = matches!(self.mark, Mark::BeforeReset(_));
        if let Some(dynamic) = level {
            let name = format!("{dynamic:?}").to_ascii_lowercase();
            let shift = if reset { " relative-x=\"-30\"" } else { "" };
            write!(
                out,
                "<direction-type><dynamics{shift}><{name}/></dynamics></direction-type>"
            )
            .unwrap();
        }
        if self.kind != "stop" {
            wedge(out, self.kind);
        }
        let sound = level.filter(|_| !reset);
        let timing = if sound.is_some() {
            " sound=\"yes\""
        } else {
            ""
        };
        write!(out, "<offset{timing}>{offset}</offset>").unwrap();
        if let Some(voice) = self.voice {
            write!(out, "<voice>{voice}</voice>").unwrap();
        }
        write!(out, "<staff>{staff}</staff>").unwrap();
        if let Some(dynamic) = sound {
            let velocity = f64::from(dynamic.to_velocity()) * 100.0 / 90.0;
            write!(out, "<sound dynamics=\"{velocity}\"/>").unwrap();
        }
        out.push_str("</direction>\n");
    }
}

struct Staff {
    voices: Vec<Vec<MusicalEvent>>,
    clefs: BTreeMap<Fraction, Clef>,
    keys: BTreeMap<Fraction, (i16, &'static str)>,
    wedges: BTreeMap<Fraction, Vec<Wedge>>,
    ottavas: BTreeMap<Fraction, Vec<(&'static str, &'static str, u8)>>,
}

impl Staff {
    fn new<'a>(
        events: impl ExactSizeIterator<Item = &'a [MusicalEvent]>,
        voice_base: usize,
        context: impl Clone + Iterator<Item = (&'a ContextChange, Fraction)>,
        offset: Fraction,
        length: Fraction,
        name: &str,
        grid: &mut u32,
    ) -> Result<Self> {
        let StaffNotation {
            mut clefs,
            keys: written_keys,
        } = StaffNotation::from_context(context.clone())?;
        let pins = crate::core::context::resolved_hairpins(context.clone(), length)?;
        let mut ottavas = BTreeMap::<_, Vec<_>>::new();
        for (range, octaves) in crate::core::context::ottavas(context, length)? {
            include_denominator(grid, range.start)?;
            include_denominator(grid, range.end)?;
            let (placement, shift_type, size) = match octaves {
                1 => ("above", "down", 8),
                -1 => ("below", "up", 8),
                2 => ("above", "down", 15),
                -2 => ("below", "up", 15),
                _ => continue,
            };
            ottavas
                .entry(range.end)
                .or_default()
                .insert(0, (placement, "stop", size));
            ottavas
                .entry(range.start)
                .or_default()
                .push((placement, shift_type, size));
        }

        clefs.entry(ZERO).or_insert(Clef::Treble);
        let mut keys = BTreeMap::new();
        for (at, key) in written_keys {
            let (index, mode) = match key {
                KeySignature::Major(n) => (n, "major"),
                KeySignature::Minor(n) => (n, "minor"),
                KeySignature::Custom(_) => {
                    return Err(invalid(format!(
                        "MusicXML does not support the custom key in {name} at {at} whole notes"
                    )))
                }
            };
            let fifths = if index < 8 {
                i16::from(index)
            } else {
                7 - i16::from(index)
            };
            keys.insert(at, (fifths, mode));
        }
        for &at in clefs.keys().chain(keys.keys()) {
            include_denominator(grid, at)?;
        }
        let mut voices = Vec::new();
        for events in events {
            let mut events = flatten_events(events);
            events.sort_by_key(|event| event.offset);
            let mut end = ZERO;
            for event in &mut events {
                event.offset = checked(event.offset + offset)?;
                if event.offset < end || event.duration.fraction.numerator == 0 {
                    return Err(invalid(format!(
                        "Overlapping or empty event in {name} at {} whole notes",
                        event.offset
                    )));
                }
                end = checked(event.offset + event.duration.fraction)?;
                include_denominator(grid, event.offset)?;
                include_denominator(grid, end)?;
                if matches!(&event.content, EventContent::Chord(chord) if chord.pitches.is_empty())
                {
                    return Err(invalid(format!(
                        "Empty chord in {name} at {} whole notes",
                        event.offset
                    )));
                }
            }
            voices.push(events);
        }
        if voices.is_empty() {
            voices.push(Vec::new());
        }
        let mut edges = Vec::with_capacity(pins.len() * 2);
        for pin in &pins {
            let voice = dynamics::voice(pin).unwrap_or(0);
            let events = voices.get_mut(voice).ok_or_else(|| {
                invalid(format!(
                    "MusicXML hairpin in {name} at {} targets a missing voice",
                    pin.range.start
                ))
            })?;
            dynamics::append_edges(&mut edges, pin, events, ZERO)?;
        }
        let mut wedges = BTreeMap::<_, Vec<_>>::new();
        for edge in edges {
            include_denominator(grid, edge.at)?;
            let placement = if voices.len() > 1 && edge.voice.is_some_and(|v| v % 2 == 0) {
                "above"
            } else {
                "below"
            };
            wedges.entry(edge.at).or_default().push(Wedge {
                kind: edge.kind,
                voice: edge.voice.map(|index| voice_base + index + 1),
                placement,
                mark: edge.mark,
            });
        }
        Ok(Self {
            voices,
            clefs,
            keys,
            wedges,
            ottavas,
        })
    }
}

fn staves(
    part: &Part,
    global: &[ContextChange],
    length: Fraction,
    name: &str,
    grid: &mut u32,
) -> Result<Vec<Staff>> {
    let parent = global.iter().map(|change| (change, ZERO)).chain(
        part.context_changes
            .iter()
            .map(|change| (change, part.offset)),
    );
    let mut staves = Vec::new();
    if !part.events.is_empty() || part.staves.is_empty() {
        staves.push(Staff::new(
            std::iter::once(part.events.as_slice()),
            0,
            parent.clone(),
            part.offset,
            length,
            name,
            grid,
        )?);
    }
    let mut voice_base = staves.len();
    for staff in &part.staves {
        let context = parent.clone().chain(
            staff
                .context_changes
                .iter()
                .map(|change| (change, part.offset)),
        );
        staves.push(Staff::new(
            staff.voices.iter().map(|voice| voice.events.as_slice()),
            voice_base,
            context,
            part.offset,
            length,
            name,
            grid,
        )?);
        voice_base += staff.voices.len().max(1);
    }
    Ok(staves)
}

#[derive(Clone, Copy)]
struct Piece<'a> {
    at: Fraction,
    duration: Fraction,
    kind: &'static str,
    dots: u32,
    tuplet: Option<TupletInfo>,
    event: Option<&'a MusicalEvent>,
    tie_in: bool,
    tie_out: bool,
}

fn pieces<'a>(
    out: &mut Vec<Piece<'a>>,
    start: Fraction,
    end: Fraction,
    event: Option<&'a MusicalEvent>,
) -> Result<()> {
    let mut at = start;
    while at < end {
        let available = checked(end - at)?;
        let mut spelled = None;
        if available.denominator.is_power_of_two() {
            for (index, kind) in NOTE_TYPES.iter().enumerate() {
                let base = Fraction::new(1, 1 << index);
                if let Some((dots, duration)) = (0..=3)
                    .rev()
                    .map(|dots| (dots, base.with_dots(dots)))
                    .find(|(_, duration)| duration.denominator != 0 && *duration <= available)
                {
                    spelled = Some((*kind, dots, duration, None));
                    break;
                }
            }
        } else if let Some(info) = available.to_tuplet_info() {
            spelled = NOTE_TYPES
                .get(info.base_duration.trailing_zeros() as usize)
                .map(|kind| (*kind, 0, available, Some(info)));
        }
        let (kind, dots, duration, tuplet) = spelled.ok_or_else(|| {
            invalid(format!(
                "Unsupported MusicXML note length {available} at {at} whole notes"
            ))
        })?;
        let next = checked(at + duration)?;
        let sounding = event.is_some_and(|event| !matches!(event.content, EventContent::Rest));
        out.push(Piece {
            at,
            duration,
            kind,
            dots,
            tuplet,
            event,
            tie_in: sounding && event.is_some_and(|event| at > event.offset),
            tie_out: sounding
                && event.is_some_and(|event| next < event.offset + event.duration.fraction),
        });
        at = next;
    }
    Ok(())
}

fn move_cursor(out: &mut String, tag: &str, duration: u64) {
    if duration > 0 {
        writeln!(out, "<{tag}><duration>{duration}</duration></{tag}>").unwrap();
    }
}

fn spell<'a>(
    line: &mut Vec<Piece<'a>>,
    start: Fraction,
    end: Fraction,
    event: Option<&'a MusicalEvent>,
    marks: Option<&BTreeMap<Fraction, String>>,
) -> Result<()> {
    use std::ops::Bound::Excluded;

    if start >= end {
        return Ok(());
    }
    let mut cursor = start;
    for (&at, _) in marks
        .into_iter()
        .flat_map(|marks| marks.range((Excluded(start), Excluded(end))))
    {
        pieces(line, cursor, at, event)?;
        cursor = at;
    }
    pieces(line, cursor, end, event)
}

fn rest_half_bar_split((beats, beat_type): (u32, u32)) -> Option<Fraction> {
    match (beats, beat_type) {
        (4, 4) | (2, 2) => Some(Fraction::new(1, 2)),
        (6, 8) => Some(Fraction::new(3, 8)),
        (12, 8) => Some(Fraction::new(6, 8)),
        (6, 4) => Some(Fraction::new(3, 4)),
        _ => None,
    }
}

fn spell_rest_segment<'a>(
    line: &mut Vec<Piece<'a>>,
    start: Fraction,
    end: Fraction,
    head: &mut Option<&'a MusicalEvent>,
    measure: &Measure,
    meter: (u32, u32),
    is_pickup: bool,
) -> Result<()> {
    if start >= end {
        return Ok(());
    }
    if !is_pickup && start == measure.start && end == measure.end {
        return pieces(line, start, end, head.take());
    }

    let full_measure_len = Fraction::new(meter.0, meter.1);
    let bar_len = measure.end - measure.start;
    let pickup_shift = if is_pickup && bar_len < full_measure_len {
        full_measure_len - bar_len
    } else {
        ZERO
    };
    let rel_start = pickup_shift + (start - measure.start);
    let rel_end = pickup_shift + (end - measure.start);

    if let Some(mid) = rest_half_bar_split(meter) {
        if rel_start < mid && rel_end > mid {
            let abs_mid = measure.start + (mid - pickup_shift);
            spell_rest_segment(line, start, abs_mid, head, measure, meter, is_pickup)?;
            return spell_rest_segment(line, abs_mid, end, head, measure, meter, is_pickup);
        }
        let strong_half = matches!(meter, (4, 4) | (2, 2) | (6, 8) | (12, 8) | (6, 4))
            && ((rel_start == ZERO && rel_end == mid)
                || (rel_start == mid && rel_end == full_measure_len));
        if strong_half {
            return pieces(line, start, end, head.take());
        }
    }

    let boundaries = beam_boundaries(meter);
    let mut cursor = start;
    let mut prev_beat = boundaries
        .iter()
        .copied()
        .rfind(|&b| b <= rel_start)
        .unwrap_or(ZERO);

    let compound = is_compound_eighth_meter(meter);
    let two_eighths = Fraction::new(1, 4);
    let one_eighth = Fraction::new(1, 8);
    let three_eighths = Fraction::new(3, 8);

    let mut emit_beat_local =
        |seg_start: Fraction, seg_end: Fraction, beat_origin: Fraction| -> Result<()> {
            if seg_start >= seg_end {
                return Ok(());
            }
            let loc_start = pickup_shift + (seg_start - measure.start) - beat_origin;
            let loc_end = pickup_shift + (seg_end - measure.start) - beat_origin;
            if compound
                && loc_start == one_eighth
                && loc_end == three_eighths
                && (seg_end - seg_start) == two_eighths
            {
                let mid = seg_start + one_eighth;
                pieces(line, seg_start, mid, head.take())?;
                return pieces(line, mid, seg_end, head.take());
            }
            pieces(line, seg_start, seg_end, head.take())
        };

    for &boundary in &boundaries {
        if boundary > rel_start && boundary < rel_end {
            let abs_b = measure.start + (boundary - pickup_shift);
            emit_beat_local(cursor, abs_b, prev_beat)?;
            cursor = abs_b;
            prev_beat = boundary;
        }
    }
    emit_beat_local(cursor, end, prev_beat)
}

#[allow(clippy::too_many_arguments)]
fn spell_rests<'a>(
    line: &mut Vec<Piece<'a>>,
    start: Fraction,
    end: Fraction,
    mut head: Option<&'a MusicalEvent>,
    measure: &Measure,
    marks: Option<&BTreeMap<Fraction, String>>,
    meter: (u32, u32),
    is_pickup: bool,
) -> Result<()> {
    use std::ops::Bound::Excluded;

    if start >= end {
        return Ok(());
    }
    let mut cursor = start;
    for (&at, _) in marks
        .into_iter()
        .flat_map(|marks| marks.range((Excluded(start), Excluded(end))))
    {
        spell_rest_segment(line, cursor, at, &mut head, measure, meter, is_pickup)?;
        cursor = at;
    }
    spell_rest_segment(line, cursor, end, &mut head, measure, meter, is_pickup)
}

fn beam_levels(kind: &str) -> u8 {
    match kind {
        "eighth" => 1,
        "16th" => 2,
        "32nd" => 3,
        "64th" => 4,
        "128th" => 5,
        "256th" => 6,
        "512th" => 7,
        "1024th" => 8,
        _ => 0,
    }
}

fn is_multiple_of(pos: Fraction, unit: Fraction) -> bool {
    unit.numerator > 0
        && pos.denominator > 0
        && unit.denominator > 0
        && (u64::from(pos.numerator) * u64::from(unit.denominator))
            % (u64::from(pos.denominator) * u64::from(unit.numerator))
            == 0
}

fn is_compound_eighth_meter((beats, beat_type): (u32, u32)) -> bool {
    beat_type == 8 && (beats == 3 || (beats >= 6 && beats.is_multiple_of(3)))
}

fn beam_boundaries((beats, beat_type): (u32, u32)) -> Vec<Fraction> {
    match beat_type {
        8 => match beats {
            3 => vec![ZERO, Fraction::new(3, 8)],
            _ if beats >= 6 && beats.is_multiple_of(3) => (0..=beats)
                .step_by(3)
                .map(|b| Fraction::new(b, 8))
                .collect(),
            5 => vec![ZERO, Fraction::new(3, 8), Fraction::new(5, 8)],
            7 => vec![
                ZERO,
                Fraction::new(3, 8),
                Fraction::new(5, 8),
                Fraction::new(7, 8),
            ],
            _ => {
                let mut bounds: Vec<_> = (0..=beats)
                    .step_by(2)
                    .map(|b| Fraction::new(b, 8))
                    .collect();
                if !beats.is_multiple_of(2) {
                    bounds.push(Fraction::new(beats, 8));
                }
                bounds
            }
        },
        16 => {
            if beats == 3 {
                vec![ZERO, Fraction::new(3, 16)]
            } else if beats >= 6 && beats.is_multiple_of(3) {
                (0..=beats)
                    .step_by(3)
                    .map(|b| Fraction::new(b, 16))
                    .collect()
            } else if beats.is_multiple_of(4) {
                (0..=beats)
                    .step_by(4)
                    .map(|b| Fraction::new(b, 16))
                    .collect()
            } else if beats.is_multiple_of(2) {
                (0..=beats)
                    .step_by(2)
                    .map(|b| Fraction::new(b, 16))
                    .collect()
            } else {
                (0..=beats).map(|b| Fraction::new(b, 16)).collect()
            }
        }
        4 => (0..=beats).map(|b| Fraction::new(b, 4)).collect(),
        2 => (0..=beats.saturating_mul(2))
            .map(|b| Fraction::new(b, 4))
            .collect(),
        _ => (0..=beats).map(|b| Fraction::new(b, beat_type)).collect(),
    }
}

fn macro_eighth_spans((beats, beat_type): (u32, u32)) -> Vec<(Fraction, Fraction)> {
    match (beats, beat_type) {
        (4, 4) | (2, 2) => vec![
            (ZERO, Fraction::new(1, 2)),
            (Fraction::new(1, 2), Fraction::new(1, 1)),
        ],
        (2, 4) => vec![(ZERO, Fraction::new(1, 2))],
        (b, 2) if b >= 3 => (0..b)
            .map(|i| (Fraction::new(i, 2), Fraction::new(i + 1, 2)))
            .collect(),
        _ => Vec::new(),
    }
}

fn compute_beams(
    line: &[Piece<'_>],
    tuplet_groups: &[Option<usize>],
    measure: &Measure,
    meter: (u32, u32),
    is_pickup: bool,
) -> Vec<Vec<(u8, &'static str)>> {
    let mut beams = vec![Vec::new(); line.len()];
    if line.len() < 2 {
        return beams;
    }

    let full_measure_len = Fraction::new(meter.0, meter.1);
    let bar_len = measure.end - measure.start;
    let pickup_shift = if is_pickup && bar_len < full_measure_len {
        full_measure_len - bar_len
    } else {
        ZERO
    };

    let boundaries = beam_boundaries(meter);
    let max_group = boundaries.len().saturating_sub(2);
    let mut bar_pos = Vec::with_capacity(line.len());
    let mut levels = Vec::with_capacity(line.len());
    let mut beat_group = Vec::with_capacity(line.len());

    for piece in line {
        let pos = pickup_shift + (piece.at - measure.start);
        let sounding = piece
            .event
            .is_some_and(|event| !matches!(event.content, EventContent::Rest));
        bar_pos.push(pos);
        levels.push(if sounding { beam_levels(piece.kind) } else { 0 });
        let group = boundaries
            .partition_point(|&boundary| boundary <= pos)
            .saturating_sub(1)
            .min(max_group);
        beat_group.push(group);
    }

    let mut macro_group = vec![None; line.len()];
    for (span_idx, (m_start, m_end)) in macro_eighth_spans(meter).into_iter().enumerate() {
        let qualifies = !line.iter().enumerate().any(|(idx, piece)| {
            let start = bar_pos[idx];
            let end = start + piece.duration;
            start < m_end
                && end > m_start
                && levels[idx] > 0
                && (piece.kind != "eighth" || piece.dots > 0 || piece.tuplet.is_some())
        });
        if !qualifies {
            continue;
        }
        let mut idx = 0;
        while idx < line.len() {
            let in_span = bar_pos[idx] >= m_start
                && bar_pos[idx] < m_end
                && levels[idx] == 1
                && line[idx].dots == 0
                && line[idx].tuplet.is_none();
            if !in_span {
                idx += 1;
                continue;
            }
            let run_start = idx;
            while idx + 1 < line.len()
                && line[idx].at + line[idx].duration == line[idx + 1].at
                && bar_pos[idx + 1] >= m_start
                && bar_pos[idx + 1] < m_end
                && levels[idx + 1] == 1
                && line[idx + 1].dots == 0
                && line[idx + 1].tuplet.is_none()
            {
                idx += 1;
            }
            if idx - run_start + 1 >= 3 {
                for slot in &mut macro_group[run_start..=idx] {
                    *slot = Some(span_idx);
                }
            }
            idx += 1;
        }
    }

    let connects = |i: usize| -> bool {
        if levels[i] == 0 || levels[i + 1] == 0 {
            return false;
        }
        if line[i].at + line[i].duration != line[i + 1].at {
            return false;
        }
        if let (Some(a), Some(b)) = (tuplet_groups[i], tuplet_groups[i + 1]) {
            if a != b {
                return false;
            }
            return true;
        }
        if tuplet_groups[i].is_some() || tuplet_groups[i + 1].is_some() {
            return false;
        }
        beat_group[i] == beat_group[i + 1]
            || (macro_group[i].is_some() && macro_group[i] == macro_group[i + 1])
    };

    let compound = is_compound_eighth_meter(meter);
    let eighth_unit = Fraction::new(1, 8);
    let quarter_unit = Fraction::new(1, 4);
    let breaks_secondary = |left_idx: usize, right_idx: usize, level: u8| -> bool {
        if tuplet_groups[left_idx] != tuplet_groups[right_idx] {
            return true;
        }
        if compound || level >= 3 {
            is_multiple_of(bar_pos[right_idx], eighth_unit)
        } else {
            is_multiple_of(bar_pos[right_idx], quarter_unit)
        }
    };

    let mut start = 0;
    while start < line.len() {
        if levels[start] == 0 {
            start += 1;
            continue;
        }
        let mut end = start;
        while end + 1 < line.len() && connects(end) {
            end += 1;
        }
        let run_len = end - start + 1;
        if run_len >= 2 {
            for (j, idx) in (start..=end).enumerate() {
                let primary = if j == 0 {
                    "begin"
                } else if j + 1 == run_len {
                    "end"
                } else {
                    "continue"
                };
                beams[idx].push((1, primary));
                for k in 2..=levels[idx] {
                    let prev_has =
                        j > 0 && levels[idx - 1] >= k && !breaks_secondary(idx - 1, idx, k);
                    let next_has = j + 1 < run_len
                        && levels[idx + 1] >= k
                        && !breaks_secondary(idx, idx + 1, k);
                    let kind = match (prev_has, next_has) {
                        (true, true) => "continue",
                        (false, true) => "begin",
                        (true, false) => "end",
                        (false, false) => {
                            if j == 0 {
                                "forward hook"
                            } else if j + 1 == run_len || line[idx - 1].dots > 0 {
                                "backward hook"
                            } else if line[idx + 1].dots > 0
                                || is_multiple_of(bar_pos[idx], eighth_unit)
                            {
                                "forward hook"
                            } else {
                                "backward hook"
                            }
                        }
                    };
                    beams[idx].push((k, kind));
                }
            }
        }
        start = end + 1;
    }

    beams
}

#[allow(clippy::too_many_arguments)]
fn flush_rest<'a>(
    pending: &mut Option<(Fraction, Fraction, Option<&'a MusicalEvent>)>,
    line: &mut Vec<Piece<'a>>,
    measure: &Measure,
    marks: Option<&BTreeMap<Fraction, String>>,
    meter: (u32, u32),
    is_pickup: bool,
) -> Result<()> {
    if let Some((start, end, head)) = pending.take() {
        spell_rests(line, start, end, head, measure, marks, meter, is_pickup)?;
    }
    Ok(())
}

#[allow(clippy::too_many_arguments)]
fn queue_rest<'a>(
    pending: &mut Option<(Fraction, Fraction, Option<&'a MusicalEvent>)>,
    start: Fraction,
    end: Fraction,
    event: Option<&'a MusicalEvent>,
    line: &mut Vec<Piece<'a>>,
    measure: &Measure,
    marks: Option<&BTreeMap<Fraction, String>>,
    meter: (u32, u32),
    is_pickup: bool,
) -> Result<()> {
    if start >= end {
        return Ok(());
    }
    let has_dynamic = event
        .filter(|ev| ev.offset == start)
        .and_then(|ev| ev.dynamic)
        .is_some();
    if has_dynamic {
        flush_rest(pending, line, measure, marks, meter, is_pickup)?;
        *pending = Some((start, end, event));
        return Ok(());
    }
    match pending {
        Some((_, p_end, _)) if *p_end == start => {
            *p_end = end;
        }
        _ => {
            flush_rest(pending, line, measure, marks, meter, is_pickup)?;
            *pending = Some((start, end, None));
        }
    }
    Ok(())
}

#[allow(clippy::too_many_arguments)]
fn write_voice(
    out: &mut String,
    voice: &[MusicalEvent],
    measure: &Measure,
    (staff, voice_number): (usize, usize),
    grid: u32,
    marks: Option<&BTreeMap<Fraction, String>>,
    staves: &[Staff],
    (meter, is_pickup): ((u32, u32), bool),
    last_dynamic: &mut Option<(Fraction, Dynamic)>,
) -> Result<()> {
    let first =
        voice.partition_point(|event| event.offset + event.duration.fraction <= measure.start);
    let mut cursor = measure.start;
    let mut line = Vec::new();
    let mut pending_rest: Option<(Fraction, Fraction, Option<&MusicalEvent>)> = None;

    for event in voice[first..]
        .iter()
        .take_while(|event| event.offset < measure.end)
    {
        let start = event.offset.max(measure.start);
        if marks.is_some() {
            queue_rest(
                &mut pending_rest,
                cursor,
                start,
                None,
                &mut line,
                measure,
                marks,
                meter,
                is_pickup,
            )?;
        }
        cursor = (event.offset + event.duration.fraction).min(measure.end);
        if matches!(event.content, EventContent::Rest) && event.attributes.is_empty() {
            queue_rest(
                &mut pending_rest,
                start,
                cursor,
                Some(event),
                &mut line,
                measure,
                marks,
                meter,
                is_pickup,
            )?;
        } else {
            flush_rest(
                &mut pending_rest,
                &mut line,
                measure,
                marks,
                meter,
                is_pickup,
            )?;
            spell(&mut line, start, cursor, Some(event), marks)?;
        }
        if !matches!(event.content, EventContent::Rest)
            && event.attributes.contains(&Attribute::Tie)
        {
            if let Some(last) = line.last_mut() {
                if last.event.is_some_and(|e| std::ptr::eq(e, event)) {
                    last.tie_out = true;
                }
            }
        }
    }
    if marks.is_some() {
        queue_rest(
            &mut pending_rest,
            cursor,
            measure.end,
            None,
            &mut line,
            measure,
            marks,
            meter,
            is_pickup,
        )?;
    }
    flush_rest(
        &mut pending_rest,
        &mut line,
        measure,
        marks,
        meter,
        is_pickup,
    )?;
    let mut brackets = vec![(false, false); line.len()];
    let mut tuplet_groups = vec![None; line.len()];
    let mut remaining = 0u32;
    let mut current_tuplet_group = 0usize;
    for (index, piece) in line.iter().enumerate() {
        let piece_end = checked(piece.at + piece.duration)?;
        if let Some(info) = piece.tuplet {
            let start = remaining == 0;
            if start {
                remaining = info.tuplet_number;
                current_tuplet_group += 1;
            }
            tuplet_groups[index] = Some(current_tuplet_group);
            remaining -= 1;
            let stop = remaining == 0
                || line
                    .get(index + 1)
                    .is_none_or(|next| next.tuplet != Some(info) || next.at != piece_end);
            if stop {
                remaining = 0;
            }
            brackets[index] = (start, stop);
        }
    }
    let beams = compute_beams(&line, &tuplet_groups, measure, meter, is_pickup);
    let mut bar_accidentals = BTreeMap::new();
    let explicit_tie_in = |event: &MusicalEvent| -> bool {
        if matches!(event.content, EventContent::Rest) {
            return false;
        }
        let target_pitches: Vec<_> = match &event.content {
            EventContent::Note(p) => vec![p.sounding_semitone()],
            EventContent::Chord(c) => c.pitches.iter().map(|p| p.sounding_semitone()).collect(),
            EventContent::Rest | EventContent::Sequence(_) => return false,
        };
        voice.iter().any(|prev| {
            prev.attributes.contains(&Attribute::Tie)
                && prev.offset + prev.duration.fraction == event.offset
                && match &prev.content {
                    EventContent::Note(p) => target_pitches.contains(&p.sounding_semitone()),
                    EventContent::Chord(c) => c
                        .pitches
                        .iter()
                        .any(|p| target_pitches.contains(&p.sounding_semitone())),
                    EventContent::Rest | EventContent::Sequence(_) => false,
                }
        })
    };
    cursor = measure.start;
    for (index, piece) in line.iter_mut().enumerate() {
        if let Some(event) = piece.event {
            if piece.at == event.offset && explicit_tie_in(event) {
                piece.tie_in = true;
            }
        }
        move_cursor(out, "forward", ticks(grid, piece.at - cursor));
        if let Some(marking) = marks.and_then(|marks| marks.get(&piece.at)) {
            out.push_str(marking);
        }
        let note_staff = match piece.event {
            Some(event) if !matches!(event.content, EventContent::Rest) => {
                if event.attributes.contains(&Attribute::StaffUp) && staff > 1 {
                    staff - 1
                } else if event.attributes.contains(&Attribute::StaffDown) && staff < staves.len() {
                    staff + 1
                } else {
                    staff
                }
            }
            _ => staff,
        };
        let active_fifths = staves[note_staff - 1]
            .keys
            .range(..=piece.at)
            .next_back()
            .map_or(0, |(_, (fifths, _))| *fifths);
        cursor = checked(piece.at + piece.duration)?;
        write_piece(
            out,
            piece,
            note_staff,
            voice_number,
            grid,
            brackets[index],
            &beams[index],
            active_fifths,
            &mut bar_accidentals,
            &staves[staff - 1].wedges,
            last_dynamic,
        )?;
    }
    move_cursor(out, "forward", ticks(grid, measure.end - cursor));
    Ok(())
}

fn key_default_cents(fifths: i16, step: char) -> i16 {
    let step = step.to_ascii_uppercase();
    if fifths > 0 {
        let sharps = ['F', 'C', 'G', 'D', 'A', 'E', 'B'];
        if sharps
            .iter()
            .take((fifths as usize).min(7))
            .any(|&s| s == step)
        {
            100
        } else {
            0
        }
    } else if fifths < 0 {
        let flats = ['B', 'E', 'A', 'D', 'G', 'C', 'F'];
        if flats
            .iter()
            .take(((-fifths) as usize).min(7))
            .any(|&s| s == step)
        {
            -100
        } else {
            0
        }
    } else {
        0
    }
}

fn musicxml_accidental(total_cents: i16) -> Option<&'static str> {
    match total_cents {
        -250..=-175 => Some("flat-flat"),
        -174..=-150 => Some("three-quarters-flat"),
        -149..=-101 => Some("flat-down"),
        -100 => Some("flat"),
        -99..=-51 => Some("flat-up"),
        -50 => Some("quarter-flat"),
        -49..=-1 => Some("natural-down"),
        0 => Some("natural"),
        1..=49 => Some("natural-up"),
        50 => Some("quarter-sharp"),
        51..=99 => Some("sharp-down"),
        100 => Some("sharp"),
        101..=149 => Some("sharp-up"),
        150..=174 => Some("three-quarters-sharp"),
        175..=250 => Some("double-sharp"),
        _ => None,
    }
}

fn note_accidental(
    staff: usize,
    pitch: &crate::core::Pitch,
    tie_in: bool,
    active_fifths: i16,
    bar_accidentals: &mut BTreeMap<(usize, char, i32), i16>,
) -> Option<&'static str> {
    if tie_in {
        return None;
    }
    let (step, alter, octave) = pitch.written();
    let step = step.to_ascii_uppercase();
    let key = (staff, step, i32::from(octave));
    let total_cents = i16::from(alter) * 100 + pitch.cents();
    let expected = bar_accidentals
        .get(&key)
        .copied()
        .unwrap_or_else(|| key_default_cents(active_fifths, step));
    if total_cents != expected {
        bar_accidentals.insert(key, total_cents);
        musicxml_accidental(total_cents)
    } else {
        None
    }
}

fn write_pitch(out: &mut String, pitch: &crate::core::Pitch, at: Fraction) -> Result<()> {
    let (step, alter, octave) = pitch.written();
    let alter = f64::from(i16::from(alter) * 100 + pitch.cents()) / 100.0;
    if !(0..=9).contains(&octave) {
        return Err(invalid(format!(
            "MusicXML cannot write {} at {} whole notes",
            pitch.to_note_name(),
            at
        )));
    }
    write!(
        out,
        "<pitch><step>{}</step><alter>{alter}</alter><octave>{octave}</octave></pitch>",
        step.to_ascii_uppercase()
    )
    .unwrap();
    Ok(())
}

#[allow(clippy::too_many_arguments)]
fn write_piece(
    out: &mut String,
    piece: &Piece<'_>,
    staff: usize,
    voice: usize,
    grid: u32,
    bracket: (bool, bool),
    beams: &[(u8, &'static str)],
    active_fifths: i16,
    bar_accidentals: &mut BTreeMap<(usize, char, i32), i16>,
    wedges: &BTreeMap<Fraction, Vec<Wedge>>,
    last_dynamic: &mut Option<(Fraction, Dynamic)>,
) -> Result<()> {
    let marking = piece.event.filter(|event| event.offset == piece.at);
    if let Some(dynamic) = marking.and_then(|event| event.dynamic) {
        let is_attack = matches!(
            dynamic,
            Dynamic::Sfz
                | Dynamic::Sffz
                | Dynamic::Sfffz
                | Dynamic::Fp
                | Dynamic::Sfp
                | Dynamic::Rfz
        );
        let wedge_between = last_dynamic.is_some_and(|(prev_at, _)| {
            wedges.range(prev_at..=piece.at).any(|(&at, edges)| {
                edges.iter().any(|edge| {
                    edge.voice.is_none_or(|v| v == voice) && (at > prev_at || edge.kind != "stop")
                })
            })
        });
        let prev_dyn = last_dynamic.map_or(Dynamic::Mp, |(_, d)| d);
        let should_emit =
            is_attack || wedge_between || last_dynamic.map(|(_, d)| d) != Some(dynamic);
        *last_dynamic = Some((piece.at, dynamic.trailing(prev_dyn)));
        if should_emit {
            let (text, velocity) = match dynamic {
                Dynamic::Velocity(v) => (String::new(), v),
                Dynamic::Sfffz => (
                    "<other-dynamics>sfffz</other-dynamics>".to_string(),
                    dynamic.to_velocity(),
                ),
                named => (
                    format!("<{}/>", format!("{named:?}").to_ascii_lowercase()),
                    named.to_velocity(),
                ),
            };
            let direction = if text.is_empty() {
                "<words> </words>".into()
            } else {
                format!("<dynamics>{text}</dynamics>")
            };
            let velocity = f64::from(velocity) * 100.0 / 90.0;
            let placement = wedges
                .get(&piece.at)
                .and_then(|edges| {
                    edges.iter().find(|edge| {
                        edge.voice == Some(voice) && matches!(edge.mark, Mark::BeforeReset(_))
                    })
                })
                .map_or(String::new(), |edge| {
                    format!(" placement=\"{}\"", edge.placement)
                });
            writeln!(out, "<direction{placement}><direction-type>{direction}</direction-type><voice>{voice}</voice><staff>{staff}</staff><sound dynamics=\"{velocity}\"/></direction>").unwrap();
        }
    }
    if let Some(event) = marking {
        for attribute in &event.attributes {
            if let Attribute::Grace {
                pitch,
                duration,
                slashed,
            } = *attribute
            {
                let (power, dots) = crate::core::grace_spelling(duration)
                    .ok_or_else(|| invalid("Invalid written grace duration"))?;
                let slash = if slashed { "yes" } else { "no" };
                write!(out, "<note><grace slash=\"{slash}\"/>").unwrap();
                write_pitch(out, &pitch, piece.at)?;
                write!(
                    out,
                    "<voice>{voice}</voice><type>{}</type>",
                    NOTE_TYPES[power as usize]
                )
                .unwrap();
                for _ in 0..dots {
                    out.push_str("<dot/>");
                }
                if let Some(accidental) =
                    note_accidental(staff, &pitch, false, active_fifths, bar_accidentals)
                {
                    write!(out, "<accidental>{accidental}</accidental>").unwrap();
                }
                writeln!(out, "<staff>{staff}</staff></note>").unwrap();
            }
        }
    }
    let technique = marking.and_then(|event| {
        event
            .attributes
            .iter()
            .rev()
            .find_map(|attribute| match attribute {
                Attribute::Pizzicato => Some(("pizz.", "yes")),
                Attribute::Arco => Some(("arco", "no")),
                _ => None,
            })
    });
    if let Some((label, _)) = technique {
        writeln!(out, "<direction placement=\"above\"><direction-type><words>{label}</words></direction-type><voice>{voice}</voice><staff>{staff}</staff></direction>").unwrap();
    }
    if let Some(event) = marking {
        for attr in &event.attributes {
            let label = match attr {
                Attribute::ColLegno => Some("col legno".to_string()),
                Attribute::SulPont => Some("sul pont.".to_string()),
                Attribute::SulTasto => Some("sul tasto".to_string()),
                Attribute::ConSord => Some("con sord.".to_string()),
                Attribute::SenzaSord => Some("senza sord.".to_string()),
                Attribute::Text(text) => Some(escape(text)),
                _ => None,
            };
            if let Some(text) = label {
                writeln!(out, "<direction placement=\"above\"><direction-type><words>{text}</words></direction-type><voice>{voice}</voice><staff>{staff}</staff></direction>").unwrap();
            }
            if matches!(attr, Attribute::PedalDown | Attribute::PedalUp) {
                let kind = if matches!(attr, Attribute::PedalDown) {
                    "start"
                } else {
                    "stop"
                };
                writeln!(out, "<direction placement=\"below\"><direction-type><pedal type=\"{kind}\"/></direction-type><voice>{voice}</voice><staff>{staff}</staff></direction>").unwrap();
            }
        }
    }
    let pitches = match piece.event.map(|event| &event.content) {
        Some(EventContent::Note(pitch)) => std::slice::from_ref(pitch),
        Some(EventContent::Chord(chord)) => &chord.pitches,
        _ => &[],
    };
    for index in 0..pitches.len().max(1) {
        if let Some((_, pizzicato)) = technique.filter(|_| index == 0) {
            write!(out, "<note pizzicato=\"{pizzicato}\">").unwrap();
        } else {
            out.push_str("<note>");
        }

        if index > 0 {
            out.push_str("<chord/>");
        }
        if let Some(pitch) = pitches.get(index) {
            write_pitch(out, pitch, piece.at)?;
        } else {
            out.push_str("<rest/>");
        }
        write!(out, "<duration>{}</duration>", ticks(grid, piece.duration)).unwrap();
        for (tied, kind) in [(piece.tie_in, "stop"), (piece.tie_out, "start")] {
            if tied {
                write!(out, "<tie type=\"{kind}\"/>").unwrap();
            }
        }
        write!(out, "<voice>{voice}</voice><type>{}</type>", piece.kind).unwrap();
        for _ in 0..piece.dots {
            out.push_str("<dot/>");
        }
        if let Some(pitch) = pitches.get(index) {
            if let Some(accidental) =
                note_accidental(staff, pitch, piece.tie_in, active_fifths, bar_accidentals)
            {
                write!(out, "<accidental>{accidental}</accidental>").unwrap();
            }
        }
        if let Some(info) = piece.tuplet {
            write!(out, "<time-modification><actual-notes>{}</actual-notes><normal-notes>{}</normal-notes><normal-type>{}</normal-type></time-modification>", info.tuplet_number, info.normal_number, piece.kind).unwrap();
        }
        if !pitches.is_empty()
            && piece
                .event
                .is_some_and(|event| event.attributes.contains(&Attribute::XNotehead))
        {
            out.push_str("<notehead>x</notehead>");
        }
        write!(out, "<staff>{staff}</staff>").unwrap();
        if index == 0 {
            for &(level, kind) in beams {
                write!(out, "<beam number=\"{level}\">{kind}</beam>").unwrap();
            }
        }
        out.push_str("<notations>");
        for (tied, kind) in [(piece.tie_in, "stop"), (piece.tie_out, "start")] {
            if tied {
                write!(out, "<tied type=\"{kind}\"/>").unwrap();
            }
        }
        if index == 0 {
            if bracket.0 {
                out.push_str("<tuplet type=\"start\" bracket=\"yes\"/>");
            }
            if bracket.1 {
                out.push_str("<tuplet type=\"stop\"/>");
            }
            if let Some(event) = marking {
                let mut articulations = String::new();
                let mut ornaments = String::new();
                let mut technical = String::new();
                for attr in &event.attributes {
                    match attr {
                        Attribute::Staccato => articulations.push_str("<staccato/>"),
                        Attribute::Accent => articulations.push_str("<accent/>"),
                        Attribute::Tenuto => articulations.push_str("<tenuto/>"),
                        Attribute::Marcato => articulations.push_str("<strong-accent/>"),
                        Attribute::Staccatissimo => articulations.push_str("<staccatissimo/>"),
                        Attribute::Portato => articulations.push_str("<detached-legato/>"),
                        Attribute::Fermata => out.push_str("<fermata/>"),
                        Attribute::SlurStart => out.push_str("<slur type=\"start\"/>"),
                        Attribute::SlurEnd => out.push_str("<slur type=\"stop\"/>"),
                        Attribute::Trill => ornaments.push_str("<trill-mark/>"),
                        Attribute::Mordent => ornaments.push_str("<mordent/>"),
                        Attribute::Turn => ornaments.push_str("<turn/>"),
                        Attribute::Tremolo => {
                            ornaments.push_str("<tremolo type=\"single\">3</tremolo>")
                        }
                        Attribute::Harmonic => technical.push_str("<harmonic/>"),
                        Attribute::SnapPizz => technical.push_str("<snap-pizzicato/>"),
                        Attribute::Muted => technical.push_str("<stopped/>"),
                        Attribute::Glissando => out.push_str("<glissando type=\"start\"/>"),
                        Attribute::PedalDown
                        | Attribute::PedalUp
                        | Attribute::ColLegno
                        | Attribute::SulPont
                        | Attribute::SulTasto
                        | Attribute::ConSord
                        | Attribute::SenzaSord
                        | Attribute::XNotehead
                        | Attribute::StaffUp
                        | Attribute::StaffDown
                        | Attribute::Tie
                        | Attribute::Text(_)
                        | Attribute::Pizzicato
                        | Attribute::Arco
                        | Attribute::Grace { .. } => {}
                    }
                }
                if !articulations.is_empty() {
                    write!(out, "<articulations>{articulations}</articulations>").unwrap();
                }
                if !ornaments.is_empty() {
                    write!(out, "<ornaments>{ornaments}</ornaments>").unwrap();
                }
                if !technical.is_empty() {
                    write!(out, "<technical>{technical}</technical>").unwrap();
                }
            }
        }
        out.push_str("</notations></note>\n");
    }
    Ok(())
}

fn key_element(staff: usize, (fifths, mode): (i16, &str)) -> String {
    format!("<key number=\"{staff}\"><fifths>{fifths}</fifths><mode>{mode}</mode></key>")
}

fn clef_element(staff: usize, clef: Clef) -> String {
    let (sign, line, octave_change) = match clef {
        Clef::Treble => ("G", 2, None),
        Clef::Treble8 => ("G", 2, Some(-1)),
        Clef::Bass => ("F", 4, None),
        Clef::Bass8 => ("F", 4, Some(-1)),
        Clef::Alto => ("C", 3, None),
        Clef::Tenor => ("C", 4, None),
    };
    if let Some(oct) = octave_change {
        format!(
            "<clef number=\"{staff}\"><sign>{sign}</sign><line>{line}</line><clef-octave-change>{oct}</clef-octave-change></clef>"
        )
    } else {
        format!("<clef number=\"{staff}\"><sign>{sign}</sign><line>{line}</line></clef>")
    }
}

fn write_initial_context(
    out: &mut String,
    staves: &[Staff],
    measure: &Measure,
    starts_free: bool,
    grid: u32,
    transposition: Option<(i8, i8)>,
) {
    let mut initial = String::new();
    if measure.start == ZERO {
        write!(initial, "<divisions>{}</divisions>", grid / 4).unwrap();
    }
    for (index, staff) in staves.iter().enumerate() {
        if let Some(&key) = staff.keys.get(&measure.start) {
            initial.push_str(&key_element(index + 1, key));
        }
    }
    if starts_free {
        initial.push_str("<time><senza-misura/></time>");
    } else if let Some((n, d)) = measure.meter {
        write!(
            initial,
            "<time><beats>{n}</beats><beat-type>{d}</beat-type></time>"
        )
        .unwrap();
    }
    if measure.start == ZERO {
        write!(initial, "<staves>{}</staves>", staves.len()).unwrap();
    }
    for (index, staff) in staves.iter().enumerate() {
        if let Some(&clef) = staff.clefs.get(&measure.start) {
            initial.push_str(&clef_element(index + 1, clef));
        }
    }
    if let Some((diatonic, chromatic)) = transposition.filter(|_| measure.start == ZERO) {
        write!(initial, "<transpose><diatonic>{diatonic}</diatonic><chromatic>{chromatic}</chromatic></transpose>").unwrap();
    }
    if !initial.is_empty() {
        writeln!(out, "<attributes>{initial}</attributes>").unwrap();
    }
}

fn write_metronome(out: &mut String, bpm: f64) {
    writeln!(out, "<direction><direction-type><metronome><beat-unit>quarter</beat-unit><per-minute>{bpm}</per-minute></metronome></direction-type><sound tempo=\"{bpm}\"/></direction>").unwrap();
}

fn voice_marks(
    staff: &Staff,
    staff_number: usize,
    measure: &Measure,
    tempos: Option<&BTreeMap<Fraction, f64>>,
) -> BTreeMap<Fraction, String> {
    use std::ops::Bound::Excluded;

    let window = (Excluded(measure.start), Excluded(measure.end));
    let mut attributes = BTreeMap::<Fraction, String>::new();
    for (&at, &key) in staff.keys.range(window) {
        attributes
            .entry(at)
            .or_default()
            .push_str(&key_element(staff_number, key));
    }
    for (&at, &clef) in staff.clefs.range(window) {
        attributes
            .entry(at)
            .or_default()
            .push_str(&clef_element(staff_number, clef));
    }
    let mut marks: BTreeMap<_, _> = attributes
        .into_iter()
        .map(|(at, text)| (at, format!("<attributes>{text}</attributes>\n")))
        .collect();
    for (&at, &bpm) in tempos
        .into_iter()
        .flat_map(|map| map.range(measure.start..measure.end))
    {
        write_metronome(marks.entry(at).or_default(), bpm);
    }
    marks
}

fn timbre_summary(lane: &notation::Row<'_>, technical: bool) -> Option<(Fraction, String)> {
    fn number(point: &notation::Point) -> &str {
        point
            .label
            .split_whitespace()
            .next()
            .unwrap_or_default()
            .trim_end_matches('%')
    }

    let points: Vec<_> = lane.points.iter().filter(|p| p.actual).collect();
    if !technical && points.iter().any(|p| p.marked) {
        return None;
    }
    let first = points.first()?;
    let held = lane.points[0].held.as_deref();
    let at = if held.is_some() { lane.start } else { first.at };
    let mut text = lane.label.to_owned();
    if lane.first && lane.role != "AUTO" {
        write!(text, " [{}]", lane.role).unwrap();
    }
    if let [only] = points.as_slice() {
        if let Some(value) = held {
            write!(text, " ({value})").unwrap();
        } else if !only.label.is_empty() {
            write!(text, " {}", only.label).unwrap();
        }
    } else if technical {
        let last = points.last()?;
        let middle = &points[1..points.len() - 1];
        let distance = |p: &notation::Point| {
            let span = last.at.to_f64() - first.at.to_f64();
            if span <= 0.0 {
                return 0.0;
            }
            let x = (p.at.to_f64() - first.at.to_f64()) / span;
            (p.level - (first.level + x * (last.level - first.level))).abs()
        };
        if let Some(value) = held {
            write!(text, " ({value})→").unwrap();
        } else {
            write!(text, " {}→", number(first)).unwrap();
        }
        if let Some(bend) = middle
            .iter()
            .max_by(|a, b| distance(a).total_cmp(&distance(b)))
        {
            if distance(bend) > 0.01 {
                write!(text, "{}→", number(bend)).unwrap();
            }
        }
        text.push_str(&last.label);
    } else {
        text.push(' ');
        for pair in points.windows(2) {
            let arrow = match pair[0].level.total_cmp(&pair[1].level) {
                std::cmp::Ordering::Less => '↑',
                std::cmp::Ordering::Greater => '↓',
                std::cmp::Ordering::Equal => '–',
            };
            if !text.ends_with(arrow) {
                text.push(arrow);
            }
        }
    }
    if lane.restore {
        text.push_str(" · restore");
    }
    Some((at, text))
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum CuePriority {
    NamedOccurrence,
    Word,
    Restart,
    Occurrence,
    Boundary,
    Bend,
}

struct TimedCue {
    at: Fraction,
    text: String,
    priority: CuePriority,
}

const MAX_TIMBRE_WORDS: usize = 4;

fn select_timbre_words(cues: &mut Vec<TimedCue>) {
    use CuePriority::*;
    if cues.len() <= MAX_TIMBRE_WORDS {
        return;
    }
    let mut selected = Vec::with_capacity(MAX_TIMBRE_WORDS);
    let mut abridged = false;
    for priority in [NamedOccurrence, Word, Restart, Occurrence, Boundary, Bend] {
        let indices: Vec<_> = cues
            .iter()
            .enumerate()
            .filter_map(|(i, cue)| (cue.priority == priority).then_some(i))
            .collect();
        let count = indices.len().min(MAX_TIMBRE_WORDS - selected.len());
        if count < indices.len() && priority != Bend {
            abridged = true;
        }
        for i in 0..count {
            selected.push(indices[i * (indices.len() - 1) / (count - 1).max(1)]);
        }
    }
    debug_assert_eq!(selected.len(), MAX_TIMBRE_WORDS);
    let mut i = 0;
    cues.retain(|_| {
        i += 1;
        selected.contains(&(i - 1))
    });
    debug_assert_eq!(cues.len(), MAX_TIMBRE_WORDS);
    if abridged {
        cues[MAX_TIMBRE_WORDS - 1].text.push_str(" …");
    }
}

fn timbre_words(
    rows: &[notation::Row<'_>],
    technical: bool,
    restarts: &BTreeSet<Fraction>,
    words: &mut BTreeMap<Fraction, Vec<String>>,
) {
    for group in rows.chunk_by(|a, b| a.index == b.index) {
        let count = group
            .iter()
            .map(|r| {
                r.points
                    .iter()
                    .filter(|p| p.actual || p.at == r.start || (r.restore && p.at == r.end))
                    .count()
            })
            .sum::<usize>();
        let dense = count > MAX_TIMBRE_WORDS;
        let mut cues = Vec::new();
        for (index, lane) in group.iter().enumerate() {
            let marked = |p: &notation::Point| p.actual && p.marked;
            let first_word = lane.points.iter().position(marked);
            if dense {
                if let Some((at, text)) = timbre_summary(lane, technical) {
                    let priority = if first_word.is_some() {
                        CuePriority::NamedOccurrence
                    } else {
                        CuePriority::Occurrence
                    };
                    cues.push(TimedCue { at, text, priority });
                    for point in &lane.points {
                        if point.actual
                            && point.at != at
                            && !point.label.is_empty()
                            && restarts.contains(&point.at)
                        {
                            cues.push(TimedCue {
                                at: point.at,
                                text: format!("{} {}", lane.label, point.label),
                                priority: CuePriority::Restart,
                            });
                        }
                    }
                    continue;
                }
            }
            let shared_release = group
                .get(index + 1)
                .is_some_and(|next| next.start == lane.end);
            for (i, point) in lane.points.iter().enumerate() {
                let opening = point.at == lane.start;
                let restore = lane.restore && point.at == lane.end;
                if !opening && !point.actual && !restore {
                    continue;
                }
                if shared_release
                    && point.at == lane.end
                    && lane.points.len() == 2
                    && lane.points[0].held.is_some()
                {
                    continue;
                }
                if dense && !opening && !restore && !technical && !marked(point) {
                    continue;
                }
                let priority = if first_word == Some(i) {
                    CuePriority::NamedOccurrence
                } else if marked(point) {
                    CuePriority::Word
                } else if i == 0 && first_word.is_none() {
                    CuePriority::Occurrence
                } else if opening || point.at == lane.end {
                    CuePriority::Boundary
                } else {
                    CuePriority::Bend
                };
                let mut text = lane.label.to_owned();
                if opening && (!dense || lane.first) {
                    write!(text, " [{}]", lane.role).unwrap();
                }
                if let Some(value) = &point.held {
                    write!(text, " ({value})").unwrap();
                } else if !point.label.is_empty() {
                    write!(text, " {}", point.label).unwrap();
                }
                if restore {
                    text.push_str(" · restore");
                }
                if let Some(next) = lane
                    .points
                    .get(i + 1)
                    .filter(|_| technical || point.marked || point.label.is_empty())
                {
                    if next.level > point.level {
                        text.push_str(" ↑");
                    }
                    if next.level < point.level {
                        text.push_str(" ↓");
                    }
                }
                cues.push(TimedCue {
                    at: point.at,
                    text,
                    priority,
                });
            }
        }
        select_timbre_words(&mut cues);
        for cue in cues {
            words.entry(cue.at).or_default().push(cue.text);
        }
    }
}

// Standard, staff-local words for readers without a contour engraver. Instant
// replaces these directions with the same bar's graphical reading. Neither
// representation moves the note cursor or splits a held note.
fn write_timbre(
    id: &str,
    bar: &Measure,
    grid: u32,
    staves: usize,
    restarts: &BTreeSet<Fraction>,
    notation: &notation::Notation<'_>,
) -> String {
    use std::ops::Bound::Excluded;
    let reading = notation.bar(bar.start, bar.end);
    let restart = restarts.contains(&bar.start);
    let mut out = String::new();
    let mut words = BTreeMap::<Fraction, Vec<String>>::new();
    let offset = |at: Fraction| {
        let denominator = u64::from(at.denominator);
        let position = (u64::from(grid) * u64::from(at.numerator) + denominator / 2) / denominator;
        position - ticks(grid, bar.start)
    };
    if bar.start == ZERO && !reading.registration.is_empty() {
        words
            .entry(ZERO)
            .or_default()
            .push(reading.registration.join(" · "));
    }
    if restart && !reading.courtesy.is_empty() {
        let text = notation.words_courtesy(bar.start);
        if !text.is_empty() {
            words.entry(bar.start).or_default().push(text);
        }
    }
    let mut lanes = Vec::new();
    let length = (bar.end - bar.start).to_f64();
    let x = |at: Fraction| ((at.to_f64() - bar.start.to_f64()) / length).clamp(0.0, 1.0);
    let mut cues = Vec::new();
    for &at in restarts.range((Excluded(bar.start), Excluded(bar.end))) {
        let text = notation.courtesy(at);
        if !text.is_empty() {
            cues.push(json!({"at":at.to_string(),"x":x(at),"text":text}));
            let text = notation.words_courtesy(at);
            if !text.is_empty() {
                words.entry(at).or_default().push(text);
            }
        }
    }
    timbre_words(&reading.lanes, reading.technical, restarts, &mut words);
    for (row, lane) in reading.lanes.into_iter().enumerate() {
        let mut points = Vec::new();
        if lane.first && !lane.key.is_empty() {
            writeln!(out, "<direction id=\"{id}-key-{row}\" placement=\"below\"><direction-type><words font-size=\"9\">{} {}</words></direction-type><offset>{}</offset><staff>{staves}</staff></direction>", escape(lane.label), escape(lane.key), offset(lane.start)).unwrap();
        }
        for point in &lane.points {
            let mut data = json!({"x":x(point.at), "at":point.at.to_string(),
                "actual":point.actual,"level":point.level,"label":point.label,
                "offset":point.offset.to_string()});
            if point.actual && point.offset != point.word_offset {
                data["wordOffset"] = json!(point.word_offset.to_string());
            }
            points.push(data);
        }
        let mut data = json!({"parameter":lane.parameter,"label":lane.label,"role":lane.role,
            "key":lane.key,"points":points,"scope":lane.scope,"row":lane.index,
            "start":lane.start.to_string(),"end":lane.end.to_string()});
        if let Some(gesture) = lane.gesture {
            data["gesture"] = json!(gesture);
            data["origin"] = json!(lane.origin.to_string());
            data["duration"] = json!((lane.end - lane.start).to_string());
        }
        lanes.push(data);
    }
    let mut data = json!({"technical":reading.technical,"registration":reading.registration,
        "restart":restart,"courtesy":reading.courtesy,"lanes":lanes});
    if !cues.is_empty() {
        data["cues"] = cues.into();
    }
    writeln!(out, "<direction id=\"{id}\"><direction-type><other-direction print-object=\"no\">carmen:timbre {}</other-direction></direction-type><staff>1</staff></direction>", escape(&data.to_string())).unwrap();
    for (index, (at, labels)) in words.iter().enumerate() {
        let offset = offset(*at);
        debug_assert!(offset <= ticks(grid, bar.end - bar.start));
        for (line, label) in labels.iter().enumerate() {
            writeln!(out, "<direction id=\"{id}-{index}-{line}\" placement=\"above\"><direction-type><words font-size=\"9\" font-style=\"italic\">{}</words></direction-type><offset>{offset}</offset><staff>1</staff></direction>", escape(label)).unwrap();
        }
    }
    out
}

impl MusicXmlExporter {
    fn format(score: &Score) -> Result<String> {
        let mut timelines = score.timelines();
        let (timeline, movement) = timelines
            .next()
            .ok_or_else(|| invalid("MusicXML needs a score with parts"))?;
        if timelines.next().is_some() {
            return Err(invalid(
                "MusicXML export supports one movement. Select a movement with --export musicxml --movement N.",
            ));
        }
        let global: Vec<_> = score
            .context_changes
            .iter()
            .chain(
                movement
                    .into_iter()
                    .flat_map(|movement| &movement.context_changes),
            )
            .chain(&timeline.context_changes)
            .cloned()
            .collect();
        let mut meter =
            timeline_settings(
                timeline,
                &global,
                "time signatures",
                |change| match change.value {
                    MetadataValue::TimeSignature(n, d) => Some((n, d)),
                    _ => None,
                },
            )?;
        meter.entry(ZERO).or_insert((4, 4));
        if meter.values().any(|&(n, d)| n == 0 || d == 0) {
            return Err(invalid("MusicXML needs positive time-signature terms"));
        }
        let length = checked(timeline.total_duration())?;
        let (tempo, ramps) = timeline_tempos(timeline, &global, length)?;
        if let Some((&at, _)) = tempo
            .iter()
            .find(|(_, bpm)| !bpm.is_finite() || **bpm <= 0.0)
        {
            return Err(invalid(format!("Invalid tempo at {at} whole notes")));
        }
        let rehearsal = rehearsal_marks(timeline, &global)?;
        if length == ZERO || timeline.parts.is_empty() {
            return Err(invalid("MusicXML needs a score with timed material"));
        }
        let pickup = timeline_pickup(timeline, &global, &meter)?;
        let free_spans = crate::core::context::free_meter_spans(timeline, &global, length);
        let explicit_barlines = crate::core::context::barlines(timeline, &global);
        let mut hidden_barlines = std::collections::BTreeSet::new();
        let measures = if free_spans.is_empty() {
            measures(
                length,
                &meter,
                pickup,
                "MusicXML export is limited to 10,000 measures",
            )?
        } else {
            let base = measures(
                length,
                &meter,
                pickup,
                "MusicXML export is limited to 10,000 measures",
            )?;
            let mut out = Vec::new();
            let mut cursor = ZERO;
            let cap = Fraction::new(4, 1);
            while cursor < length {
                if out.len() >= 10_000 {
                    return Err(invalid("MusicXML export is limited to 10,000 measures"));
                }
                if let Some(free) = free_spans
                    .iter()
                    .find(|r| r.start <= cursor && cursor < r.end)
                {
                    let explicit_next = explicit_barlines
                        .range((
                            std::ops::Bound::Excluded(cursor),
                            std::ops::Bound::Excluded(free.end),
                        ))
                        .next()
                        .map(|(&at, _)| at);
                    let capped = checked(cursor + cap)?.min(free.end);
                    let next = explicit_next.map_or(capped, |at| at.min(capped));
                    if explicit_next != Some(next) && next < free.end {
                        hidden_barlines.insert(next);
                    }
                    out.push(Measure {
                        start: cursor,
                        end: next,
                        // Free-meter segments must stay implicit so readers don't number them.
                        partial: true,
                        meter: None,
                    });
                    cursor = next;
                } else {
                    let next_free = free_spans
                        .iter()
                        .find(|r| r.start > cursor)
                        .map(|r| r.start);
                    let base_bar = base.iter().find(|b| b.start <= cursor && cursor < b.end);
                    let next = base_bar
                        .map_or(length, |b| b.end)
                        .min(next_free.unwrap_or(length));
                    let meter_at = meter
                        .get(&cursor)
                        .copied()
                        .or_else(|| base_bar.filter(|b| b.start == cursor).and_then(|b| b.meter));
                    let partial = base_bar.is_some_and(|b| b.partial || next < b.end);
                    out.push(Measure {
                        start: cursor,
                        end: next,
                        partial,
                        meter: meter_at,
                    });
                    cursor = next;
                }
            }
            out
        };
        let repeats = crate::core::context::repeat_ranges(&global, length, &meter, pickup)?;
        let voltas = crate::core::context::volta_ranges(&global, &repeats, length, &meter, pickup)?;
        let mut starts = BTreeMap::new();
        let mut ends = BTreeMap::new();
        for (middle, (start, end)) in voltas {
            starts.insert(start, 1);
            starts.insert(middle, 2);
            ends.insert(middle, 1);
            ends.insert(end, 2);
        }
        let openings: std::collections::BTreeSet<_> =
            repeats.iter().map(|(range, _)| range.start).collect();
        let closings: BTreeMap<_, _> = repeats
            .iter()
            .map(|(range, plays)| (range.end, plays))
            .collect();
        let mut grid = 4;

        for bar in &measures {
            include_denominator(&mut grid, bar.end)?;
        }
        for &at in tempo.keys().chain(rehearsal.keys()) {
            include_denominator(&mut grid, at)?;
        }
        for ramp in &ramps {
            include_denominator(&mut grid, ramp.range.start)?;
            include_denominator(&mut grid, ramp.range.end)?;
        }
        let parts: Vec<_> = timeline
            .parts
            .iter()
            .enumerate()
            .map(|(index, part)| {
                let name = part
                    .name
                    .clone()
                    .or_else(|| part.instrument.clone())
                    .unwrap_or_else(|| format!("Part {}", index + 1));
                Ok((
                    escape(&name),
                    staves(part, &global, length, &name, &mut grid)?,
                    part.instrument_transposition(),
                ))
            })
            .collect::<Result<_>>()?;
        // Note durations have first claim on divisions. Optional, very fine
        // automation must never make an otherwise exportable score fail.
        let notation: Vec<_> = timeline
            .parts
            .iter()
            .map(|part| notation::for_part(part, ZERO, length))
            .collect();
        let mut restarts = BTreeSet::new();
        if notation.iter().any(Option::is_some) {
            restarts.insert(ZERO);
            restarts.extend(
                tempo
                    .keys()
                    .chain(rehearsal.keys())
                    .chain(explicit_barlines.keys()),
            );
            restarts.extend(
                openings
                    .iter()
                    .chain(closings.keys())
                    .chain(starts.keys())
                    .chain(ends.keys()),
            );
            restarts.extend(ramps.iter().map(|r| r.range.start));
        }
        for at in notation
            .iter()
            .flatten()
            .flat_map(|n| n.positions())
            .filter(|&at| at <= length)
        {
            if include_denominator(&mut grid, at).is_err() && grid < 3840 {
                grid *= 3840 / grid;
            }
        }
        let metadata = |key| {
            global.iter().rev().find_map(|change| match &change.value {
                MetadataValue::String(value) if change.key == key => Some(value.as_str()),
                _ => None,
            })
        };
        let mut out = String::from(
            "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<score-partwise version=\"4.0\">\n",
        );
        if let Some(title) = metadata(MetadataKey::Title).or(score.name.as_deref()) {
            writeln!(
                out,
                "<work><work-title>{}</work-title></work>",
                escape(title)
            )
            .unwrap();
        }
        if let Some(title) = movement.and_then(|movement| movement.name.as_deref()) {
            writeln!(out, "<movement-title>{}</movement-title>", escape(title)).unwrap();
        }
        if let Some(composer) = metadata(MetadataKey::Composer) {
            writeln!(
                out,
                "<identification><creator type=\"composer\">{}</creator></identification>",
                escape(composer)
            )
            .unwrap();
        }
        out.push_str("<part-list>\n");
        for (index, ((name, _, _), part)) in parts.iter().zip(&timeline.parts).enumerate() {
            let id = index + 1;
            write!(
                out,
                "<score-part id=\"P{id}\"><part-name>{name}</part-name>"
            )
            .unwrap();
            if let Some(program) = part.midi_program() {
                write!(out, "<score-instrument id=\"P{id}-I1\"><instrument-name>{name}</instrument-name></score-instrument><midi-instrument id=\"P{id}-I1\"><midi-program>{program}</midi-program></midi-instrument>").unwrap();
            }
            out.push_str("</score-part>\n");
        }
        out.push_str("</part-list>\n");
        for (index, (_, staves, transposition)) in parts.iter().enumerate() {
            writeln!(out, "<part id=\"P{}\">", index + 1).unwrap();
            let mut active_meter = (4u32, 4u32);
            let mut last_dynamics: BTreeMap<usize, (Fraction, Dynamic)> = BTreeMap::new();
            for (bar_index, bar) in measures.iter().enumerate() {
                if let Some(m) = bar.meter {
                    active_meter = m;
                }
                let starts_free = free_spans
                    .binary_search_by_key(&bar.start, |span| span.start)
                    .is_ok();
                let is_pickup = bar_index == 0 && pickup.is_some();
                let implicit = if bar.partial
                    && (is_pickup || starts_free || bar_index > 0 || bar.end == length)
                {
                    " implicit=\"yes\""
                } else {
                    ""
                };
                let bar_number = bar_index + usize::from(pickup.is_none());
                writeln!(out, "<measure number=\"{bar_number}\"{implicit}>").unwrap();
                write_initial_context(&mut out, staves, bar, starts_free, grid, *transposition);
                let opens = openings.contains(&bar.start);
                if opens || starts.contains_key(&bar.start) {
                    out.push_str("<barline location=\"left\">");
                    if opens {
                        out.push_str("<bar-style>heavy-light</bar-style>");
                    }
                    if let Some(number) = starts.get(&bar.start) {
                        write!(out, "<ending number=\"{number}\" type=\"start\"/>").unwrap();
                    }
                    if opens {
                        out.push_str("<repeat direction=\"forward\"/>");
                    }
                    out.push_str("</barline>\n");
                }
                for (staff, data) in staves.iter().enumerate() {
                    let wedges = data.wedges.range(bar.start..bar.end).chain(
                        data.wedges
                            .get_key_value(&bar.end)
                            .filter(|_| bar.end == length),
                    );
                    for (&at, events) in wedges {
                        for edge in events {
                            edge.write(&mut out, staff + 1, ticks(grid, at - bar.start));
                        }
                    }
                    let ottavas = data.ottavas.range(bar.start..bar.end).chain(
                        data.ottavas
                            .get_key_value(&bar.end)
                            .filter(|_| bar.end == length),
                    );
                    for (&at, events) in ottavas {
                        for &(placement, kind, size) in events {
                            writeln!(out, "<direction placement=\"{placement}\"><direction-type><octave-shift type=\"{kind}\" size=\"{size}\"/></direction-type><offset>{}</offset><staff>{}</staff></direction>", ticks(grid, at - bar.start), staff + 1).unwrap();
                        }
                    }
                }

                if index == 0 {
                    for ramp in &ramps {
                        let range = &ramp.range;
                        if range.start >= bar.start && range.start < bar.end {
                            // Dashes alone do not identify a tempo curve or its target before a new mark.
                            writeln!(
                                out,
                                "<direction placement=\"above\"><direction-type><words font-style=\"italic\">{}</words></direction-type><direction-type><dashes type=\"start\"/></direction-type><direction-type><other-direction print-object=\"no\">carmen:tempo-ramp {}</other-direction></direction-type><offset>{}</offset></direction>",
                                escape(&ramp.label),
                                ramp.target,
                                ticks(grid, range.start - bar.start)
                            )
                            .unwrap();
                        }
                        if (range.end >= bar.start && range.end < bar.end)
                            || (range.end == bar.end && bar.end == length)
                        {
                            write!(
                                out,
                                "<direction placement=\"above\"><direction-type><dashes type=\"stop\"/></direction-type><offset sound=\"yes\">{}</offset>",
                                ticks(grid, range.end - bar.start)
                            )
                            .unwrap();
                            if ramp.implicit_end {
                                write!(out, "<sound tempo=\"{}\"/>", ramp.target).unwrap();
                            }
                            out.push_str("</direction>\n");
                        }
                    }
                    for (&at, labels) in rehearsal.range(bar.start..bar.end) {
                        for label in labels {
                            writeln!(out, "<direction placement=\"above\"><direction-type><rehearsal>{}</rehearsal></direction-type><offset>{}</offset></direction>", escape(label), ticks(grid, at - bar.start)).unwrap();
                        }
                    }
                }
                let mut voice_number = 0;
                for (staff, staff_data) in staves.iter().enumerate() {
                    let mut marks = voice_marks(
                        staff_data,
                        staff + 1,
                        bar,
                        (index == 0 && staff == 0).then_some(&tempo),
                    );
                    if let Some(notation) = notation[index].as_ref().filter(|_| staff == 0) {
                        let cues = write_timbre(
                            &format!("carmen-timbre-{index}-{bar_index}"),
                            bar,
                            grid,
                            staves.len(),
                            &restarts,
                            notation,
                        );
                        marks.entry(bar.start).or_default().push_str(&cues);
                    }
                    for (voice, events) in staff_data.voices.iter().enumerate() {
                        if voice_number > 0 {
                            move_cursor(&mut out, "backup", ticks(grid, bar.end - bar.start));
                        }
                        voice_number += 1;
                        let mut voice_dyn = last_dynamics.get(&voice_number).copied();
                        write_voice(
                            &mut out,
                            events,
                            bar,
                            (staff + 1, voice_number),
                            grid,
                            (voice == 0).then_some(&marks),
                            staves,
                            (active_meter, is_pickup),
                            &mut voice_dyn,
                        )?;
                        if let Some(d) = voice_dyn {
                            last_dynamics.insert(voice_number, d);
                        }
                    }
                }
                if index == 0 && bar.end == length {
                    if let Some(&bpm) = tempo.get(&length) {
                        write_metronome(&mut out, bpm);
                    }
                }
                let closes = closings.get(&bar.end);
                let explicit_bar = explicit_barlines.get(&bar.end);
                let hidden_bar = hidden_barlines.contains(&bar.end);
                if closes.is_some()
                    || explicit_bar.is_some()
                    || hidden_bar
                    || bar.end == length
                    || ends.contains_key(&bar.end)
                {
                    out.push_str("<barline location=\"right\">");
                    if let Some(kind) = explicit_bar {
                        let style = match kind.as_str() {
                            "|" => "regular",
                            "||" => "light-light",
                            "|." => "light-heavy",
                            "dashed" => "dashed",
                            "dotted" => "dotted",
                            _ => "regular",
                        };
                        write!(out, "<bar-style>{style}</bar-style>").unwrap();
                    } else if closes.is_some() || bar.end == length {
                        out.push_str("<bar-style>light-heavy</bar-style>");
                    } else if hidden_bar {
                        out.push_str("<bar-style>none</bar-style>");
                    }
                    if let Some(number) = ends.get(&bar.end) {
                        write!(out, "<ending number=\"{number}\" type=\"stop\"/>").unwrap();
                    }
                    if let Some(plays) = closes {
                        write!(out, "<repeat direction=\"backward\" times=\"{plays}\"/>").unwrap();
                    }
                    out.push_str("</barline>\n");
                }
                out.push_str("</measure>\n");
            }
            out.push_str("</part>\n");
        }
        out.push_str("</score-partwise>\n");
        Ok(out)
    }
}

impl Exporter for MusicXmlExporter {
    fn export(&self, score: &Score, writer: &mut dyn Write) -> Result<()> {
        writer
            .write_all(Self::format(score)?.as_bytes())
            .map_err(|err| invalid(format!("Could not write MusicXML: {err}")))
    }

    fn file_extension(&self) -> &'static str {
        "musicxml"
    }
    fn format_name(&self) -> &'static str {
        "MusicXML"
    }
}
