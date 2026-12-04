//! Exact written-score analysis for passage inspection and revision comparison.

use crate::common::fraction::Fraction;
use crate::common::utils::gcd;
use crate::core::{
    context::{
        measures, rehearsal_marks, timeline_pickup, timeline_settings, Measure, MeterMap,
        StaffNotation,
    },
    Attribute, Clef, Dynamic, EventContent, KeySignature, MetadataKey, MetadataValue, MusicalEvent,
    Score,
};
use crate::cue_sheet::csv_text;
use crate::errors::{Position, Result, Span};
use crate::performance::invalid;
use std::collections::{BTreeMap, BTreeSet};
use std::fmt::Write;
use std::ops::Range;

const ZERO: Fraction = Fraction {
    numerator: 0,
    denominator: 1,
};
const SPAN: Span = Span {
    start: Position {
        line: 1,
        column: 1,
        offset: 0,
    },
    end: Position {
        line: 1,
        column: 1,
        offset: 0,
    },
};

/// A voice's address in an evaluated score. A direct part has no staff number.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct VoiceAddress {
    pub movement: usize,
    pub part: usize,
    pub name: String,
    pub staff: Option<u32>,
    pub voice: usize,
}

pub struct VoiceAnalysis {
    pub address: VoiceAddress,
    /// Distinct attacks, in whole notes. A chord has one attack.
    pub attacks: BTreeSet<Fraction>,
    events: Vec<WrittenEvent>,
    notation: StaffNotation,
}

#[derive(PartialEq)]
struct WrittenEvent {
    time: Range<Fraction>,
    pitches: Vec<(i32, String)>,
    dynamic: Option<Dynamic>,
    attributes: Vec<Attribute>,
}

pub struct ScoreAnalysis {
    pub voices: Vec<VoiceAnalysis>,
    pub length: Fraction,
    movement_names: Vec<String>,
    meters: MeterMap,
    pickups: Vec<Option<Fraction>>,
    form: Vec<FormSection>,
}

/// Which evaluated written attacks to include in a rhythm analysis export.
pub enum RhythmScope {
    Score,
    /// A one-based movement number in score order.
    Movement(usize),
    /// Two zero-based analysis voices in a half-open display range, in score-global whole notes.
    Passage {
        voices: [usize; 2],
        whole_notes: Range<f64>,
    },
}

struct FormSection {
    movement: usize,
    name: String,
    label: Option<String>,
    span: Range<Fraction>,
}

#[derive(PartialEq)]
struct SectionEvent<'a> {
    voice: (&'a str, Option<u32>, usize),
    at: Fraction,
    duration: Fraction,
    pitches: &'a [(i32, String)],
    dynamic: Option<Dynamic>,
    attributes: &'a [Attribute],
}

#[derive(Debug, PartialEq, Eq)]
pub enum FormChangeKind {
    Added,
    Removed,
    Ambiguous,
    Edited { position: bool, music: bool },
}

#[derive(Debug, PartialEq, Eq)]
pub struct FormChange {
    pub movement: String,
    pub section: Option<String>,
    pub kind: FormChangeKind,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ChangeKind {
    Rhythm,
    Pitch,
    Spelling,
    Markings,
    KeySignature,
    Clef,
}

impl ChangeKind {
    pub(crate) fn label(self) -> &'static str {
        match self {
            Self::Rhythm => "rhythm",
            Self::Pitch => "pitch",
            Self::Spelling => "spelling",
            Self::Markings => "markings",
            Self::KeySignature => "key signature",
            Self::Clef => "clef",
        }
    }
}

#[derive(Debug, PartialEq, Eq)]
pub struct BarChange {
    pub voice: VoiceAddress,
    pub bar: usize,
    pub range: Range<Fraction>,
    pub kinds: Vec<ChangeKind>,
}

#[derive(Debug, PartialEq, Eq)]
pub enum ScoreChanges {
    Bars(Vec<BarChange>),
    MeterMismatch(Fraction),
    StructureMismatch,
}

/// Compare a uniquely named movement in each score on its local written bar grid.
///
/// # Errors
/// Reports a missing or repeated movement name or invalid analysis timing.
pub fn compare_movement_bars(before: &Score, after: &Score, name: &str) -> Result<ScoreChanges> {
    fn select(score: &Score, name: &str, take: &str) -> Result<Score> {
        let mut matches = score
            .timelines()
            .enumerate()
            .filter_map(|(index, (_, movement))| {
                (!name.is_empty() && movement.and_then(|item| item.name.as_deref()) == Some(name))
                    .then_some(index + 1)
            });
        let number = matches
            .next()
            .ok_or_else(|| invalid(format!("No movement named '{name}' in {take}")))?;
        if matches.next().is_some() {
            return Err(invalid(format!(
                "Movement name '{name}' is repeated in {take}"
            )));
        }
        score
            .movement_score(number)
            .ok_or_else(|| invalid("No movement at that position"))
    }

    let before = ScoreAnalysis::from_score(&select(before, name, "the first take")?)?;
    let after = ScoreAnalysis::from_score(&select(after, name, "the second take")?)?;
    before.changed_bars(&after)
}

/// Format written bar changes as CSV. Bar offsets are in movement-local whole notes.
pub fn changed_bars_csv(changes: &[BarChange], movement: Option<&str>) -> String {
    let mut output = String::from(
        "movement,bar,part,part_name,staff,voice,bar_start_whole_notes,bar_end_whole_notes,change\r\n",
    );
    let movement = csv_text(movement.unwrap_or(""));
    for change in changes {
        let address = &change.voice;
        let part = csv_text(&address.name);
        let staff = address
            .staff
            .map_or_else(String::new, |staff| staff.to_string());
        for kind in change.kinds.iter().map(|kind| kind.label()) {
            write!(
                output,
                "{movement},{},{},{part},{staff},{},{},{},{kind}\r\n",
                change.bar,
                address.part + 1,
                address.voice + 1,
                change.range.start,
                change.range.end,
            )
            .unwrap();
        }
    }
    output
}

impl ScoreAnalysis {
    /// Collect written events and attack times while preserving voice boundaries.
    ///
    /// # Errors
    /// Reports invalid event timing or conflicting time signatures.
    pub fn from_score(score: &Score) -> Result<Self> {
        let mut analysis = Self {
            voices: Vec::new(),
            length: ZERO,
            movement_names: Vec::new(),
            meters: BTreeMap::new(),
            pickups: Vec::new(),
            form: Vec::new(),
        };
        for (timeline, movement) in score.timelines() {
            let movement_index = analysis.movement_names.len();
            let offset = analysis.length;
            let context: Vec<_> = score
                .context_changes
                .iter()
                .chain(movement.into_iter().flat_map(|m| &m.context_changes))
                .chain(&timeline.context_changes)
                .cloned()
                .collect();
            let name = movement
                .and_then(|movement| movement.name.clone())
                .filter(|name| !name.is_empty())
                .unwrap_or_else(|| {
                    if movement.is_some() {
                        format!("Movement {}", movement_index + 1)
                    } else {
                        "Score".to_owned()
                    }
                });
            let length = timeline.total_duration().checked(SPAN)?;
            let marks = rehearsal_marks(timeline, &context)?;
            let mut openings = marks.keys().copied().chain([length]).peekable();
            if let Some(&first) = openings.peek().filter(|&&first| first > ZERO) {
                analysis.form.push(FormSection {
                    movement: movement_index,
                    name: name.clone(),
                    label: None,
                    span: offset..(offset + first).checked(SPAN)?,
                });
            }
            for (at, labels) in &marks {
                openings.next();
                let Some(&end) = openings.peek() else {
                    continue;
                };
                let span = (offset + *at).checked(SPAN)?..(offset + end).checked(SPAN)?;
                for label in labels {
                    analysis.form.push(FormSection {
                        movement: movement_index,
                        name: name.clone(),
                        label: Some(label.clone()),
                        span: span.clone(),
                    });
                }
            }
            let mut meters = timeline_settings(timeline, &context, "time signatures", |change| {
                match (&change.key, &change.value) {
                    (MetadataKey::TimeSignature, MetadataValue::TimeSignature(n, d)) => {
                        Some((*n, *d))
                    }
                    _ => None,
                }
            })?;
            meters.entry(ZERO).or_insert((4, 4));
            analysis
                .pickups
                .push(timeline_pickup(timeline, &context, &meters)?);
            for (at, meter) in meters {
                if meter.0 == 0 || meter.1 == 0 {
                    return Err(invalid("Invalid analysis meter"));
                }
                analysis.meters.insert((offset + at).checked(SPAN)?, meter);
            }
            for (index, part) in timeline.parts.iter().enumerate() {
                let start = (offset + part.offset).checked(SPAN)?;
                let name = part
                    .name
                    .clone()
                    .or_else(|| part.instrument.clone())
                    .unwrap_or_else(|| format!("Part {}", index + 1));
                let parent = context.iter().map(|change| (change, ZERO)).chain(
                    part.context_changes
                        .iter()
                        .map(|change| (change, part.offset)),
                );
                let mut add = |staff,
                               voice,
                               events: &[MusicalEvent],
                               mut notation: StaffNotation|
                 -> Result<()> {
                    let address = VoiceAddress {
                        movement: movement_index,
                        part: index,
                        name: name.clone(),
                        staff,
                        voice,
                    };
                    let mut written = Vec::new();
                    collect(events, start, &mut written)?;
                    written.sort_by_key(|event| {
                        (event.time.start, event.time.end, event.pitches.is_empty())
                    });
                    let attacks = written
                        .iter()
                        .filter(|event| !event.pitches.is_empty())
                        .map(|event| event.time.start)
                        .collect();
                    notation.clefs.entry(ZERO).or_insert(Clef::Treble);
                    notation.keys.entry(ZERO).or_insert(KeySignature::Major(0));
                    analysis.voices.push(VoiceAnalysis {
                        address,
                        attacks,
                        events: written,
                        notation,
                    });
                    Ok(())
                };
                if !part.events.is_empty() || part.staves.is_empty() {
                    add(
                        None,
                        0,
                        &part.events,
                        StaffNotation::from_context(parent.clone())?,
                    )?;
                }
                for staff in &part.staves {
                    for (voice, content) in staff.voices.iter().enumerate() {
                        let context = parent.clone().chain(
                            staff
                                .context_changes
                                .iter()
                                .map(|change| (change, part.offset)),
                        );
                        add(
                            Some(staff.number),
                            voice,
                            &content.events,
                            StaffNotation::from_context(context)?,
                        )?;
                    }
                }
            }
            analysis.length = (offset + length).checked(SPAN)?;
            analysis.movement_names.push(name);
        }
        Ok(analysis)
    }

    /// Attacks shared exactly by two voice indices in this analysis.
    pub fn shared_attacks(&self, first: usize, second: usize) -> Option<Vec<Fraction>> {
        Some(
            self.voices
                .get(first)?
                .attacks
                .intersection(&self.voices.get(second)?.attacks)
                .copied()
                .collect(),
        )
    }

    /// Export distinct written attacks at exact, score-global offsets.
    ///
    /// Passage exports include lane, shared-attack status and display bounds. A chord
    /// has one attack and a rest has none. An empty selection produces a header only.
    /// # Errors
    /// Reports a nonexistent movement or voice, or invalid passage bounds.
    pub fn rhythm_csv(&self, scope: RhythmScope, take: Option<&str>) -> Result<String> {
        match &scope {
            RhythmScope::Movement(number) if !(1..=self.movement_names.len()).contains(number) => {
                return Err(invalid(format!("No movement numbered {number}")));
            }
            RhythmScope::Passage {
                voices,
                whole_notes,
            } => {
                if voices.iter().any(|index| *index >= self.voices.len()) {
                    return Err(invalid("Rhythm analysis voice no longer exists"));
                }
                if !whole_notes.start.is_finite()
                    || !whole_notes.end.is_finite()
                    || whole_notes.start < 0.0
                    || whole_notes.start >= whole_notes.end
                {
                    return Err(invalid("Rhythm analysis needs an increasing passage range"));
                }
            }
            _ => {}
        }
        let mut output = String::from(
            "take,movement,movement_name,part,part_name,staff,voice,lane,whole_note_offset,quarter_beat_offset,shared,range_start_whole_notes,range_end_whole_notes\r\n",
        );
        let take = csv_text(take.unwrap_or(""));
        for (index, voice) in self.voices.iter().enumerate() {
            let address = &voice.address;
            let movement = address.movement + 1;
            let (lane, other, range) = match &scope {
                RhythmScope::Movement(number) if *number != movement => continue,
                RhythmScope::Passage {
                    voices,
                    whole_notes,
                } => {
                    let Some(index_in_pair) = voices.iter().position(|selected| *selected == index)
                    else {
                        continue;
                    };
                    let other =
                        (voices[0] != voices[1]).then(|| &self.voices[voices[1 - index_in_pair]]);
                    (
                        if index_in_pair == 0 { "upper" } else { "lower" },
                        other,
                        Some(whole_notes),
                    )
                }
                _ => ("", None, None),
            };
            let movement_name = csv_text(&self.movement_names[address.movement]);
            let part_name = csv_text(&address.name);
            let staff = address
                .staff
                .map_or_else(String::new, |staff| staff.to_string());
            let bounds = range.map_or_else(
                || ",".to_owned(),
                |range| format!("{},{}", range.start, range.end),
            );
            for at in &voice.attacks {
                if range.is_some_and(|range| !range.contains(&at.to_f64())) {
                    continue;
                }
                let factor = gcd(at.denominator, 4);
                let quarter_beats = u64::from(at.numerator) * u64::from(4 / factor);
                let shared = other.map_or("", |other| {
                    if other.attacks.contains(at) {
                        "true"
                    } else {
                        "false"
                    }
                });
                write!(output, "{take},{movement},{movement_name},{},{part_name},{staff},{},{lane},{at},{quarter_beats}/{},{shared},{bounds}\r\n",
                    address.part + 1, address.voice + 1, at.denominator / factor,
                ).unwrap();
            }
        }
        Ok(output)
    }

    /// Match movements and rehearsal sections by name, then compare written events relative to each opening.
    pub fn changed_form(&self, other: &Self) -> Vec<FormChange> {
        let mut sections: BTreeMap<_, (Vec<_>, Vec<_>)> = BTreeMap::new();
        for section in &self.form {
            sections
                .entry((section.name.clone(), section.label.clone()))
                .or_default()
                .0
                .push(section);
        }
        for section in &other.form {
            sections
                .entry((section.name.clone(), section.label.clone()))
                .or_default()
                .1
                .push(section);
        }
        sections
            .into_iter()
            .filter_map(|((movement, section), (a, b))| {
                let repeated_movement = |form: &[FormSection]| {
                    let mut occurrences = form
                        .iter()
                        .filter(|item| item.name == movement)
                        .map(|item| item.movement);
                    occurrences
                        .next()
                        .is_some_and(|first| occurrences.any(|index| index != first))
                };
                let kind = match (a.as_slice(), b.as_slice()) {
                    _ if repeated_movement(&self.form) || repeated_movement(&other.form) => {
                        FormChangeKind::Ambiguous
                    }
                    ([], [_]) => FormChangeKind::Added,
                    ([_], []) => FormChangeKind::Removed,
                    ([a], [b]) => {
                        let position = a.span.start != b.span.start || a.movement != b.movement;
                        let music = a.span.end - a.span.start != b.span.end - b.span.start
                            || self.section_events(a) != other.section_events(b);
                        if !position && !music {
                            return None;
                        }
                        FormChangeKind::Edited { position, music }
                    }
                    _ => FormChangeKind::Ambiguous,
                };
                Some(FormChange {
                    movement,
                    section,
                    kind,
                })
            })
            .collect()
    }

    fn section_events(&self, section: &FormSection) -> Vec<SectionEvent<'_>> {
        let start = section.span.start;
        let mut result = Vec::new();
        for voice in self
            .voices
            .iter()
            .filter(|voice| voice.address.movement == section.movement)
        {
            let first = voice
                .events
                .partition_point(|event| event.time.start < start);
            for event in &voice.events[first..] {
                if event.time.start >= section.span.end {
                    break;
                }
                result.push(SectionEvent {
                    voice: (
                        voice.address.name.as_str(),
                        voice.address.staff,
                        voice.address.voice,
                    ),
                    at: event.time.start - start,
                    duration: event.time.end - event.time.start,
                    pitches: &event.pitches,
                    dynamic: event.dynamic,
                    attributes: &event.attributes,
                });
            }
        }
        result.sort_by_key(|event| (event.voice, event.at, event.duration));
        result
    }

    /// Compare written events by onset bar in two single-movement scores with matching grids.
    ///
    /// # Errors
    /// Reports unrepresentable bar boundaries or an analysis larger than 10,000 bars.
    pub fn changed_bars(&self, other: &Self) -> Result<ScoreChanges> {
        if self.movement_names.len() != 1
            || other.movement_names.len() != 1
            || !self
                .voices
                .iter()
                .map(|v| &v.address)
                .eq(other.voices.iter().map(|v| &v.address))
        {
            return Ok(ScoreChanges::StructureMismatch);
        }
        if self.pickups != other.pickups {
            return Ok(ScoreChanges::MeterMismatch(ZERO));
        }
        if self.meters != other.meters {
            let at = self
                .meters
                .keys()
                .chain(other.meters.keys())
                .filter(|at| self.meters.get(at) != other.meters.get(at))
                .min()
                .copied()
                .unwrap_or(ZERO);
            return Ok(ScoreChanges::MeterMismatch(at));
        }
        let bars = measures(
            self.length.max(other.length),
            &self.meters,
            self.pickups[0],
            "Analysis is limited to 10,000 bars",
        )?;
        if bars
            .last()
            .is_some_and(|bar| bar.start >= self.length.min(other.length))
        {
            return Ok(ScoreChanges::StructureMismatch);
        }
        let mut changes = Vec::new();
        for (a, b) in self.voices.iter().zip(&other.voices) {
            let before = by_bar(a, &bars);
            let after = by_bar(b, &bars);
            let keys: BTreeSet<_> = before.keys().chain(after.keys()).copied().collect();
            let mut kinds_by_bar = BTreeMap::new();
            for bar in keys {
                let first = before.get(&bar).map_or(&[][..], Vec::as_slice);
                let second = after.get(&bar).map_or(&[][..], Vec::as_slice);
                kinds_by_bar.insert(bar, change_kinds(first, second));
            }
            if a.address.voice == 0 {
                compare_notation(
                    &a.notation.keys,
                    &b.notation.keys,
                    &bars,
                    ChangeKind::KeySignature,
                    &mut kinds_by_bar,
                );
                compare_notation(
                    &a.notation.clefs,
                    &b.notation.clefs,
                    &bars,
                    ChangeKind::Clef,
                    &mut kinds_by_bar,
                );
            }
            changes.extend(kinds_by_bar.into_iter().filter_map(|(bar, kinds)| {
                (!kinds.is_empty()).then(|| BarChange {
                    voice: a.address.clone(),
                    bar: bar + 1,
                    range: bars[bar].start..bars[bar].end,
                    kinds,
                })
            }));
        }
        changes.sort_by_key(|change| change.bar);
        Ok(ScoreChanges::Bars(changes))
    }
}

fn compare_notation<T: PartialEq>(
    first: &BTreeMap<Fraction, T>,
    second: &BTreeMap<Fraction, T>,
    bars: &[Measure],
    kind: ChangeKind,
    changes: &mut BTreeMap<usize, Vec<ChangeKind>>,
) {
    let times: BTreeSet<_> = first.keys().chain(second.keys()).copied().collect();
    let mut previous = (None, None);
    for at in times {
        let effective = (
            first.range(..=at).next_back().map(|(_, v)| v),
            second.range(..=at).next_back().map(|(_, v)| v),
        );
        if effective.0 != effective.1 && effective != previous {
            let bar = bars.partition_point(|range| range.end <= at);
            if bar < bars.len() {
                let kinds = changes.entry(bar).or_default();
                if !kinds.contains(&kind) {
                    kinds.push(kind);
                }
            }
        }
        previous = effective;
    }
}

fn collect(
    events: &[MusicalEvent],
    offset: Fraction,
    written: &mut Vec<WrittenEvent>,
) -> Result<()> {
    for event in events {
        let start = (offset + event.offset).checked(SPAN)?;
        let pitches = match &event.content {
            EventContent::Sequence(inner) => {
                let index = written.len();
                collect(inner, start, written)?;
                if let Some(first) = written.get_mut(index) {
                    first.dynamic = first.dynamic.or(event.dynamic);
                    first.attributes.extend(&event.attributes);
                    normalize_attributes(&mut first.attributes);
                }
                continue;
            }
            EventContent::Note(pitch) => std::slice::from_ref(pitch),
            EventContent::Chord(chord) => &chord.pitches,
            EventContent::Rest => &[],
        };
        let end = (start + event.duration.fraction).checked(SPAN)?;
        let mut pitches: Vec<_> = pitches
            .iter()
            .map(|pitch| (pitch.sounding_semitone(), pitch.to_note_name()))
            .collect();
        pitches.sort_unstable();
        let mut attributes = event.attributes.clone();
        normalize_attributes(&mut attributes);
        written.push(WrittenEvent {
            time: start..end,
            pitches,
            dynamic: event.dynamic,
            attributes,
        });
    }
    Ok(())
}

fn normalize_attributes(attributes: &mut Vec<Attribute>) {
    attributes.sort_unstable_by_key(|&attribute| attribute as u8);
    attributes.dedup();
}

fn by_bar<'a>(
    voice: &'a VoiceAnalysis,
    bars: &[Measure],
) -> BTreeMap<usize, Vec<&'a WrittenEvent>> {
    let mut events: BTreeMap<_, Vec<_>> = BTreeMap::new();
    for event in &voice.events {
        let bar = bars.partition_point(|range| range.end <= event.time.start);
        if bar < bars.len() {
            events.entry(bar).or_default().push(event);
        }
    }
    events
}

fn change_kinds(first: &[&WrittenEvent], second: &[&WrittenEvent]) -> Vec<ChangeKind> {
    let timed =
        |event: &&WrittenEvent| (event.time.start, event.time.end, event.pitches.is_empty());
    let mut kinds = Vec::new();
    if !first.iter().map(timed).eq(second.iter().map(timed)) {
        kinds.push(ChangeKind::Rhythm);
    }
    let mut after = second.iter().peekable();
    for a in first {
        while after.peek().is_some_and(|b| timed(b) < timed(a)) {
            after.next();
        }
        let Some(b) = after.next_if(|b| timed(b) == timed(a)) else {
            continue;
        };
        if a.pitches != b.pitches {
            let kind = if a
                .pitches
                .iter()
                .map(|p| p.0)
                .eq(b.pitches.iter().map(|p| p.0))
            {
                ChangeKind::Spelling
            } else {
                ChangeKind::Pitch
            };
            if !kinds.contains(&kind) {
                kinds.push(kind);
            }
        }
        if (a.dynamic != b.dynamic || a.attributes != b.attributes)
            && !kinds.contains(&ChangeKind::Markings)
        {
            kinds.push(ChangeKind::Markings);
        }
    }
    kinds
}
