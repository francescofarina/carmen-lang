//! Exact written-score analysis for passage inspection and revision comparison.

use crate::common::fraction::Fraction;
use crate::core::{
    context::{measures, rehearsal_marks, timeline_settings, Measure, MeterMap},
    Attribute, Dynamic, EventContent, MetadataKey, MetadataValue, MusicalEvent, Score,
};
use crate::errors::{Position, Result, Span};
use crate::performance::invalid;
use std::collections::{BTreeMap, BTreeSet};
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
    sections: usize,
    meters: MeterMap,
    form: Vec<FormSection>,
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

impl ScoreAnalysis {
    /// Collect written events and attack times while preserving voice boundaries.
    ///
    /// # Errors
    /// Reports invalid event timing or conflicting time signatures.
    pub fn from_score(score: &Score) -> Result<Self> {
        let mut analysis = Self {
            voices: Vec::new(),
            length: ZERO,
            sections: 0,
            meters: BTreeMap::new(),
            form: Vec::new(),
        };
        for (timeline, movement) in score.timelines() {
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
                        format!("Movement {}", analysis.sections + 1)
                    } else {
                        "Score".to_owned()
                    }
                });
            let length = timeline.total_duration().checked(SPAN)?;
            let marks = rehearsal_marks(timeline, &context)?;
            let mut openings = marks.keys().copied().chain([length]).peekable();
            if let Some(&first) = openings.peek().filter(|&&first| first > ZERO) {
                analysis.form.push(FormSection {
                    movement: analysis.sections,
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
                        movement: analysis.sections,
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
                let mut add = |staff, voice, events: &[MusicalEvent]| -> Result<()> {
                    let address = VoiceAddress {
                        movement: analysis.sections,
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
                    analysis.voices.push(VoiceAnalysis {
                        address,
                        attacks,
                        events: written,
                    });
                    Ok(())
                };
                if !part.events.is_empty() || part.staves.is_empty() {
                    add(None, 0, &part.events)?;
                }
                for staff in &part.staves {
                    for (voice, content) in staff.voices.iter().enumerate() {
                        add(Some(staff.number), voice, &content.events)?;
                    }
                }
            }
            analysis.length = (offset + length).checked(SPAN)?;
            analysis.sections += 1;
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
        if self.sections != 1
            || other.sections != 1
            || !self
                .voices
                .iter()
                .map(|v| &v.address)
                .eq(other.voices.iter().map(|v| &v.address))
        {
            return Ok(ScoreChanges::StructureMismatch);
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
            for bar in keys {
                let first = before.get(&bar).map_or(&[][..], Vec::as_slice);
                let second = after.get(&bar).map_or(&[][..], Vec::as_slice);
                let kinds = change_kinds(first, second);
                if !kinds.is_empty() {
                    changes.push(BarChange {
                        voice: a.address.clone(),
                        bar: bar + 1,
                        range: bars[bar].start..bars[bar].end,
                        kinds,
                    });
                }
            }
        }
        changes.sort_by_key(|change| change.bar);
        Ok(ScoreChanges::Bars(changes))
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
                    first.dynamic = event.dynamic.or(first.dynamic);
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
