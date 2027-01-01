//! Exact written-score analysis for passage inspection and revision comparison.

mod attack_map;
mod expression;
mod phrases;
pub use attack_map::attack_map_svg;
pub use expression::{ExpressionChange, ExpressionImpact, ExpressionKind};
pub use phrases::{CadenceCandidate, EnsembleBoundary, PhraseSpan};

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
    /// Distinct attacks in whole notes. A chord counts once if any pitch starts a new note.
    pub attacks: BTreeSet<Fraction>,
    events: Vec<WrittenEvent>,
    sounding_shift: i32,
    notation: StaffNotation,
    expression: expression::Context,
}

#[derive(PartialEq)]
struct WrittenEvent {
    time: Range<Fraction>,
    pitches: Vec<(i32, String, i32)>,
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

pub(crate) struct FormSection {
    pub(crate) movement: usize,
    pub(crate) name: String,
    pub(crate) label: Option<String>,
    pub(crate) span: Range<Fraction>,
}

/// Register and simultaneous written voices over a rehearsal section or movement.
#[derive(Debug, PartialEq, Eq)]
pub struct TextureSection {
    pub movement: usize,
    pub name: String,
    pub rehearsal: Option<String>,
    pub range: Range<Fraction>,
    pub peak_voices: usize,
    pub parts: Vec<TexturePart>,
}

#[derive(Debug, PartialEq, Eq)]
pub struct TexturePart {
    pub part: usize,
    pub name: String,
    /// Minimum and maximum transposed chromatic pitches, in MIDI note coordinates.
    pub sounding_range: std::ops::RangeInclusive<i32>,
    pub peak_voices: usize,
}

/// Export sounding register and simultaneous voice counts for each section and part.
pub fn texture_csv(sections: &[TextureSection]) -> String {
    let mut output = String::from("movement,movement_name,rehearsal,start_whole_notes,end_whole_notes,ensemble_peak_voices,part,part_name,lowest_midi,highest_midi,part_peak_voices\r\n");
    for section in sections {
        let name = csv_text(&section.name);
        let rehearsal = csv_text(section.rehearsal.as_deref().unwrap_or(""));
        let row = format!(
            "{},{name},{rehearsal},{},{},{}",
            section.movement, section.range.start, section.range.end, section.peak_voices
        );
        if section.parts.is_empty() {
            write!(output, "{row},,,,,\r\n").unwrap();
        }
        for part in &section.parts {
            write!(
                output,
                "{row},{},{},{},{},{}\r\n",
                part.part,
                csv_text(&part.name),
                part.sounding_range.start(),
                part.sounding_range.end(),
                part.peak_voices
            )
            .unwrap();
        }
    }
    output
}

#[derive(Default)]
struct TextureTotals {
    pitches: Option<(i32, i32)>,
    boundaries: BTreeMap<Fraction, i32>,
}

impl TextureTotals {
    fn peak(&self) -> usize {
        let mut active = 0;
        let mut peak = 0;
        for delta in self.boundaries.values() {
            active += delta;
            peak = peak.max(active);
        }
        peak as usize
    }

    fn add_voice(&mut self, span: &Range<Fraction>) {
        *self.boundaries.entry(span.start).or_default() += 1;
        *self.boundaries.entry(span.end).or_default() -= 1;
    }
}

#[derive(PartialEq)]
struct SectionEvent<'a> {
    voice: (&'a str, Option<u32>, usize),
    at: Fraction,
    duration: Fraction,
    pitches: &'a [(i32, String, i32)],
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
    /// Written expression points and affected performance ranges, clipped to this bar.
    pub expression: Vec<ExpressionChange>,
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
        for kind in change.labels() {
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

/// Find overlapping transposed matches by searching for the motif's directed intervals.
pub fn motif_occurrences(line: &[i32], motif: &[i32]) -> Vec<usize> {
    let pattern: Vec<_> = motif
        .windows(2)
        .map(|pair| i64::from(pair[1]) - i64::from(pair[0]))
        .collect();
    if pattern.is_empty() {
        return Vec::new();
    }
    let mut prefix = vec![0; pattern.len()];
    for index in 1..pattern.len() {
        prefix[index] = match_interval(&pattern, &prefix, prefix[index - 1], pattern[index]);
    }
    let mut matches = Vec::new();
    let mut length = 0;
    for (index, pair) in line.windows(2).enumerate() {
        length = match_interval(
            &pattern,
            &prefix,
            length,
            i64::from(pair[1]) - i64::from(pair[0]),
        );
        if length == pattern.len() {
            matches.push(index + 1 - length);
            length = prefix[length - 1];
        }
    }
    matches
}

fn match_interval(pattern: &[i64], prefix: &[usize], mut length: usize, interval: i64) -> usize {
    while length > 0 && interval != pattern[length] {
        length = prefix[length - 1];
    }
    length + usize::from(interval == pattern[length])
}

/// Exact pitch-class changes in a performance, including its realized ornaments.
/// For untransposed notes as written, use [`ScoreAnalysis::written_harmony`].
pub fn harmonic_changes(
    performance: &crate::performance::Performance,
) -> Vec<(Fraction, Vec<i32>)> {
    let notes = performance.tracks.iter().flat_map(|track| &track.notes);
    pitch_class_changes(
        performance.length,
        notes.map(|note| (note.start..note.end, note.pitch.sounding_cents())),
    )
}

fn pitch_class_changes(
    length: Fraction,
    notes: impl Iterator<Item = (Range<Fraction>, i32)>,
) -> Vec<(Fraction, Vec<i32>)> {
    let mut times = BTreeMap::<Fraction, Vec<(i32, i32)>>::new();
    for (time, cents) in notes {
        if !time.is_empty() {
            let class = cents.rem_euclid(1200);
            times.entry(time.start).or_default().push((class, 1));
            times.entry(time.end).or_default().push((class, -1));
        }
    }
    let mut active = BTreeMap::<i32, i32>::new();
    let mut previous = Vec::new();
    let mut changes = Vec::new();
    for (time, events) in times {
        if time >= length {
            break;
        }
        for (class, delta) in events {
            *active.entry(class).or_default() += delta;
        }
        active.retain(|_, count| *count != 0);
        let pitches: Vec<_> = active.keys().copied().collect();
        if pitches != previous {
            previous = pitches.clone();
            changes.push((time, pitches));
        }
    }
    changes
}

/// Written pitch-class changes and the individual notes behind them.
pub struct WrittenHarmony<'a> {
    /// Exact score-global times and distinct cent classes in 0..1200.
    pub changes: Vec<(Fraction, Vec<i32>)>,
    /// Ordered by attack, including reattacks and octave doublings.
    pub notes: Vec<WrittenNote<'a>>,
}

/// One written pitch, with tied continuations joined to the original attack.
pub struct WrittenNote<'a> {
    pub voice: &'a VoiceAddress,
    /// Half-open span in whole notes from the start of the score.
    pub time: Range<Fraction>,
    /// Carmen pitch spelling at the attack, including any tuning offset.
    pub written: &'a str,
    /// Absolute cents before instrument transposition.
    pub cents: i32,
    /// Written dynamic at the attack, before performance adjustments.
    pub velocity: u8,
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
        let comparable = score.timelines().nth(1).is_none();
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
                let first_voice = analysis.voices.len();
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
                    let mut attacks = BTreeSet::new();
                    visit_written_notes(&address, &written, |note| {
                        attacks.insert(note.time.start);
                    });
                    notation.clefs.entry(ZERO).or_insert(Clef::Treble);
                    notation.keys.entry(ZERO).or_insert(KeySignature::Major(0));
                    analysis.voices.push(VoiceAnalysis {
                        address,
                        attacks,
                        events: written,
                        sounding_shift: part
                            .instrument_transposition()
                            .map_or(0, |(_, shift)| i32::from(shift)),
                        notation,
                        expression: expression::Context::default(),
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
                if comparable {
                    expression::collect_part(
                        part,
                        &mut analysis.voices[first_voice..],
                        length,
                        offset,
                    )?;
                }
            }
            analysis.length = (offset + length).checked(SPAN)?;
            analysis.movement_names.push(name);
        }
        Ok(analysis)
    }

    /// Analyze timed written notes, joining ties without realizing ornaments or gates.
    pub fn written_harmony(&self) -> WrittenHarmony<'_> {
        let mut notes = Vec::new();
        for voice in &self.voices {
            visit_written_notes(&voice.address, &voice.events, |note| {
                if !note.time.is_empty() {
                    notes.push(note);
                }
            });
        }
        notes.sort_by_key(|note| note.time.start);
        let changes = pitch_class_changes(
            self.length,
            notes.iter().map(|note| (note.time.clone(), note.cents)),
        );
        WrittenHarmony { changes, notes }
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

    /// Attacks shared by at least two distinct selected voices. Coincidences are exact.
    pub fn coincident_attacks(&self, lanes: &[usize]) -> Option<Vec<Fraction>> {
        let mut seen = BTreeSet::new();
        let mut shared = BTreeSet::new();
        for index in lanes.iter().copied().collect::<BTreeSet<_>>() {
            for &at in &self.voices.get(index)?.attacks {
                if !seen.insert(at) {
                    shared.insert(at);
                }
            }
        }
        Some(shared.into_iter().collect())
    }

    /// Exact sounding register and peak number of active voices within each section.
    /// A chord counts as one active voice. Releases at the next attack do not overlap.
    pub fn texture_sections(&self) -> Vec<TextureSection> {
        let mut totals = Vec::with_capacity(self.form.len());
        totals.resize_with(self.form.len(), BTreeMap::new);
        for voice in &self.voices {
            let mut last_end = ZERO;
            let ends: Vec<_> = voice
                .events
                .iter()
                .map(|event| {
                    last_end = last_end.max(event.time.end);
                    last_end
                })
                .collect();
            for (section, parts) in self
                .form
                .iter()
                .zip(&mut totals)
                .filter(|(section, _)| section.movement == voice.address.movement)
            {
                let start = ends.partition_point(|end| *end <= section.span.start);
                let events = voice.events[start..]
                    .iter()
                    .take_while(|event| event.time.start < section.span.end);
                let mut active: Option<Range<Fraction>> = None;
                for event in events.filter(|event| {
                    !event.pitches.is_empty() && event.time.end > section.span.start
                }) {
                    let span = event.time.start.max(section.span.start)
                        ..event.time.end.min(section.span.end);
                    if span.is_empty() {
                        continue;
                    }
                    let (_, totals): &mut (&str, TextureTotals) = parts
                        .entry(voice.address.part)
                        .or_insert_with(|| (voice.address.name.as_str(), TextureTotals::default()));
                    let low = event.pitches[0].0 + voice.sounding_shift;
                    let high = event.pitches[event.pitches.len() - 1].0 + voice.sounding_shift;
                    totals.pitches = Some(
                        totals
                            .pitches
                            .map_or((low, high), |(a, b)| (a.min(low), b.max(high))),
                    );
                    if let Some(previous) = active
                        .as_mut()
                        .filter(|previous| previous.end >= span.start)
                    {
                        previous.end = previous.end.max(span.end);
                    } else if let Some(previous) = active.replace(span) {
                        totals.add_voice(&previous);
                    }
                }
                if let Some(span) = active {
                    parts
                        .get_mut(&voice.address.part)
                        .unwrap()
                        .1
                        .add_voice(&span);
                }
            }
        }
        self.form
            .iter()
            .zip(totals)
            .map(|(section, parts)| {
                let mut ensemble = TextureTotals::default();
                let parts = parts
                    .into_iter()
                    .filter_map(|(part, (name, totals))| {
                        for (&at, &delta) in &totals.boundaries {
                            *ensemble.boundaries.entry(at).or_default() += delta;
                        }
                        let (low, high) = totals.pitches?;
                        Some(TexturePart {
                            part: part + 1,
                            name: name.into(),
                            sounding_range: low..=high,
                            peak_voices: totals.peak(),
                        })
                    })
                    .collect();
                TextureSection {
                    movement: section.movement + 1,
                    name: section.name.clone(),
                    rehearsal: section.label.clone(),
                    range: section.span.clone(),
                    peak_voices: ensemble.peak(),
                    parts,
                }
            })
            .collect()
    }

    pub(crate) fn form_sections(&self) -> &[FormSection] {
        &self.form
    }

    pub(crate) fn voice_density(&self) -> Vec<(Fraction, Fraction, i32)> {
        let mut totals = TextureTotals::default();
        for voice in &self.voices {
            let mut active: Option<Range<Fraction>> = None;
            for event in &voice.events {
                if event.pitches.is_empty() || event.time.is_empty() {
                    continue;
                }
                if let Some(span) = active.as_mut().filter(|span| span.end >= event.time.start) {
                    span.end = span.end.max(event.time.end);
                } else if let Some(span) = active.replace(event.time.clone()) {
                    totals.add_voice(&span);
                }
            }
            if let Some(span) = active {
                totals.add_voice(&span);
            }
        }
        totals.boundaries.entry(self.length).or_default();
        let mut previous = ZERO;
        let mut density = 0;
        let mut profile = Vec::new();
        for (at, delta) in totals.boundaries {
            if delta == 0 && at != self.length {
                continue;
            }
            if at > previous {
                profile.push((previous, at, density));
            }
            previous = at;
            density += delta;
        }
        profile
    }

    pub(crate) fn pitch_counts(&self) -> BTreeMap<i32, usize> {
        let mut counts = BTreeMap::new();
        for voice in &self.voices {
            for event in &voice.events {
                for (_, _, cents) in &event.pitches {
                    *counts
                        .entry(*cents + voice.sounding_shift * 100)
                        .or_default() += 1;
                }
            }
        }
        counts
    }

    pub(crate) fn duration_counts(&self) -> Result<BTreeMap<Fraction, (usize, usize)>> {
        let mut counts = BTreeMap::<_, (usize, usize)>::new();
        for event in self.voices.iter().flat_map(|voice| &voice.events) {
            let duration = (event.time.end - event.time.start).checked(SPAN)?;
            let (attacks, rests) = counts.entry(duration).or_default();
            if event.pitches.is_empty() {
                *rests += 1;
            } else {
                *attacks += 1;
            }
        }
        Ok(counts)
    }

    pub(crate) fn section_recurrences(
        &self,
        transposed: bool,
        mut budget: usize,
    ) -> Result<Vec<(usize, usize, i32)>> {
        let limit = || invalid("Section recurrence exceeds the analysis work limit");
        budget = budget
            .checked_sub(self.form.len().saturating_mul(self.voices.len()))
            .ok_or_else(limit)?;
        let mut players = BTreeMap::new();
        for voice in &self.voices {
            let address = &voice.address;
            let part = players
                .entry((address.movement, &address.name))
                .or_insert(address.part);
            if *part != address.part {
                return Err(invalid(
                    "Section recurrence needs distinct part names in each movement",
                ));
            }
        }
        let mut first = BTreeMap::new();
        let mut matches = Vec::new();
        for (index, section) in self.form.iter().enumerate() {
            let events = self.section_events(section);
            for event in &events {
                budget = budget
                    .checked_sub(1 + event.pitches.len())
                    .ok_or_else(limit)?;
            }
            let Some(anchor) = events
                .iter()
                .find_map(|event| event.pitches.iter().map(|pitch| pitch.2).min())
            else {
                continue;
            };
            let base = if transposed { anchor } else { 0 };
            let key = events
                .iter()
                .map(|event| {
                    let mut pitches: Vec<_> =
                        event.pitches.iter().map(|pitch| pitch.2 - base).collect();
                    pitches.sort_unstable();
                    Ok((
                        event.voice,
                        event.at.checked(SPAN)?,
                        event.duration.checked(SPAN)?,
                        pitches,
                    ))
                })
                .collect::<Result<Vec<_>>>()?;
            let length = (section.span.end - section.span.start).checked(SPAN)?;
            let (original, pitch) = *first.entry((length, key)).or_insert((index, base));
            if original != index {
                matches.push((original + 1, index + 1, base - pitch));
            }
        }
        Ok(matches)
    }

    /// Export distinct written attacks at exact, score-global offsets.
    ///
    /// Passage exports include lane, shared-attack status and display bounds. A chord
    /// has one attack and a rest has none. An empty selection produces a header only.
    /// # Errors
    /// Reports a nonexistent movement or voice, or invalid passage bounds.
    pub fn rhythm_csv(&self, scope: RhythmScope, take: Option<&str>) -> Result<String> {
        match scope {
            RhythmScope::Score => self.write_rhythm_csv(None, None, take),
            RhythmScope::Movement(number) => self.write_rhythm_csv(Some(number), None, take),
            RhythmScope::Passage {
                voices,
                whole_notes,
            } => self.write_rhythm_csv(None, Some((&voices, &whole_notes, true)), take),
        }
    }

    /// Export numbered voices in selection order, with exact written coincidences.
    pub fn rhythm_lanes_csv(
        &self,
        voices: &[usize],
        range: Range<f64>,
        take: Option<&str>,
    ) -> Result<String> {
        self.write_rhythm_csv(None, Some((voices, &range, false)), take)
    }

    fn write_rhythm_csv(
        &self,
        movement: Option<usize>,
        passage: Option<(&[usize], &Range<f64>, bool)>,
        take: Option<&str>,
    ) -> Result<String> {
        if let Some(number) =
            movement.filter(|number| !(1..=self.movement_names.len()).contains(number))
        {
            return Err(invalid(format!("No movement numbered {number}")));
        }
        let shared = if let Some((voices, range, _)) = passage {
            if !range.start.is_finite()
                || !range.end.is_finite()
                || range.start < 0.0
                || range.start >= range.end
            {
                return Err(invalid("Rhythm analysis needs an increasing passage range"));
            }
            self.coincident_attacks(voices)
                .ok_or_else(|| invalid("Rhythm analysis voice no longer exists"))?
        } else {
            Vec::new()
        };
        let mut output = String::from(
            "take,movement,movement_name,part,part_name,staff,voice,lane,whole_note_offset,quarter_beat_offset,shared,range_start_whole_notes,range_end_whole_notes\r\n",
        );
        let take = csv_text(take.unwrap_or(""));
        for (index, voice) in self.voices.iter().enumerate() {
            let address = &voice.address;
            let number = address.movement + 1;
            if movement.is_some_and(|movement| movement != number) {
                continue;
            }
            let (lane, show_shared, range) = if let Some((voices, range, legacy)) = passage {
                let Some(lane) = voices.iter().position(|&selected| selected == index) else {
                    continue;
                };
                let label = if legacy {
                    if lane == 0 { "upper" } else { "lower" }.into()
                } else {
                    (lane + 1).to_string()
                };
                (label, !legacy || voices[0] != voices[1], Some(range))
            } else {
                (String::new(), false, None)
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
                let shared = if !show_shared {
                    ""
                } else if shared.binary_search(at).is_ok() {
                    "true"
                } else {
                    "false"
                };
                write!(output, "{take},{number},{movement_name},{},{part_name},{staff},{},{lane},{at},{quarter_beats}/{},{shared},{bounds}\r\n",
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

    /// Compare written events and expression in two single-movement scores with matching grids.
    /// Player-wide controls use the player's first voice; scoped wedges retain their voice.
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
        let mut budget = expression::DETAIL_LIMIT;
        for (a, b) in self.voices.iter().zip(&other.voices) {
            let mut kinds_by_bar = BTreeMap::new();
            let mut details = expression::compare(a, b, &bars, &mut budget)?;
            if a.events != b.events {
                let before = by_bar(a, &bars);
                let after = by_bar(b, &bars);
                let keys: BTreeSet<_> = before.keys().chain(after.keys()).copied().collect();
                for bar in keys {
                    let first = before.get(&bar).map_or(&[][..], Vec::as_slice);
                    let second = after.get(&bar).map_or(&[][..], Vec::as_slice);
                    let mut markings = Vec::new();
                    let kinds = change_kinds(first, second, &mut markings);
                    if !markings.is_empty() {
                        budget = budget.checked_sub(markings.len()).ok_or_else(|| {
                            invalid("Expression comparison exceeds the work limit")
                        })?;
                        details.entry(bar).or_default().extend(markings);
                    }
                    if !kinds.is_empty() {
                        kinds_by_bar.insert(bar, kinds);
                    }
                }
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
            for &bar in details.keys() {
                let kinds = kinds_by_bar.entry(bar).or_default();
                if !kinds.contains(&ChangeKind::Markings) {
                    kinds.push(ChangeKind::Markings);
                }
            }
            changes.extend(kinds_by_bar.into_iter().map(|(bar, kinds)| {
                debug_assert!(!kinds.is_empty() && bar < bars.len());
                BarChange {
                    voice: a.address.clone(),
                    bar: bar + 1,
                    range: bars[bar].start..bars[bar].end,
                    kinds,
                    expression: details.remove(&bar).unwrap_or_default(),
                }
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

fn visit_written_notes<'a>(
    voice: &'a VoiceAddress,
    events: &'a [WrittenEvent],
    mut visit: impl FnMut(WrittenNote<'a>),
) {
    let mut ties = BTreeMap::<_, WrittenNote<'_>>::new();
    let mut dynamic = Dynamic::Mp;
    for event in events {
        let attack = event.dynamic.unwrap_or(dynamic);
        dynamic = attack.trailing(dynamic);
        let tied = event.attributes.contains(&Attribute::Tie);
        for &(semitone, ref written, cents) in &event.pitches {
            // Match playback ties by sounding pitch, including enharmonic spellings.
            let pitch = (semitone, cents);
            let mut note = WrittenNote {
                voice,
                time: event.time.clone(),
                written,
                cents,
                velocity: attack.to_velocity(),
            };
            if let Some(mut held) = ties.remove(&pitch) {
                if held.time.end == event.time.start {
                    held.time.end = event.time.end;
                    note = held;
                } else {
                    visit(held);
                }
            }
            if tied {
                ties.insert(pitch, note);
            } else {
                visit(note);
            }
        }
    }
    ties.into_values().for_each(visit);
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
                    first.attributes.extend(event.attributes.iter().cloned());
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
            .map(|pitch| {
                (
                    pitch.sounding_semitone(),
                    pitch.source(),
                    pitch.sounding_cents(),
                )
            })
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
    attributes.sort_by(|a, b| attr_order(a).cmp(&attr_order(b)));
    attributes.dedup_by(|a, b| !matches!(a, Attribute::Grace { .. }) && *a == *b);
}

fn attr_order(attribute: &Attribute) -> (u8, &str) {
    match attribute {
        Attribute::Staccato => (0, ""),
        Attribute::Accent => (1, ""),
        Attribute::Tenuto => (2, ""),
        Attribute::Fermata => (3, ""),
        Attribute::SlurStart => (4, ""),
        Attribute::SlurEnd => (5, ""),
        Attribute::Pizzicato => (6, ""),
        Attribute::Arco => (7, ""),
        Attribute::Marcato => (8, ""),
        Attribute::Staccatissimo => (9, ""),
        Attribute::Portato => (10, ""),
        Attribute::Trill => (11, ""),
        Attribute::Mordent => (12, ""),
        Attribute::Turn => (13, ""),
        Attribute::Tremolo => (14, ""),
        Attribute::Harmonic => (15, ""),
        Attribute::Glissando => (16, ""),
        Attribute::SnapPizz => (17, ""),
        Attribute::ColLegno => (18, ""),
        Attribute::SulPont => (19, ""),
        Attribute::SulTasto => (20, ""),
        Attribute::ConSord => (21, ""),
        Attribute::SenzaSord => (22, ""),
        Attribute::PedalDown => (23, ""),
        Attribute::PedalUp => (24, ""),
        Attribute::XNotehead => (25, ""),
        Attribute::Muted => (26, ""),
        Attribute::StaffUp => (27, ""),
        Attribute::StaffDown => (28, ""),
        Attribute::Tie => (29, ""),
        Attribute::Text(label) => (30, label.as_str()),
        Attribute::Grace { .. } => (31, ""),
    }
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

fn change_kinds(
    first: &[&WrittenEvent],
    second: &[&WrittenEvent],
    details: &mut Vec<ExpressionChange>,
) -> Vec<ChangeKind> {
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
                .map(|p| p.2)
                .eq(b.pitches.iter().map(|p| p.2))
            {
                ChangeKind::Spelling
            } else {
                ChangeKind::Pitch
            };
            if !kinds.contains(&kind) {
                kinds.push(kind);
            }
        }
        if a.dynamic != b.dynamic || a.attributes != b.attributes {
            if !kinds.contains(&ChangeKind::Markings) {
                kinds.push(ChangeKind::Markings);
            }
            details.push(ExpressionChange {
                kind: ExpressionKind::Note,
                parameter: None,
                impact: ExpressionImpact::Written(a.time.start),
            });
        }
    }
    kinds
}

/// Checks a score for common multi-staff alignment and pedal pairing issues.
pub fn score_warnings(score: &Score) -> Vec<String> {
    fn check_pedals(events: &[MusicalEvent], label: &str, warnings: &mut Vec<String>) {
        let mut flat = Vec::new();
        fn collect<'a>(
            events: &'a [MusicalEvent],
            base: Fraction,
            out: &mut Vec<(Fraction, &'a [Attribute])>,
        ) {
            for ev in events {
                let at = base + ev.offset;
                if !ev.attributes.is_empty() {
                    out.push((at, &ev.attributes));
                }
                if let EventContent::Sequence(inner) = &ev.content {
                    collect(inner, at, out);
                }
            }
        }
        collect(events, Fraction::new(0, 1), &mut flat);
        flat.sort_by_key(|(at, _)| *at);
        let mut depth = 0i32;
        for (_, attrs) in flat {
            for attr in attrs {
                match attr {
                    Attribute::PedalDown => depth += 1,
                    Attribute::PedalUp => {
                        if depth == 0 {
                            warnings.push(format!(
                                "{label} has pedal_up without a matching pedal_down"
                            ));
                        } else {
                            depth -= 1;
                        }
                    }
                    _ => {}
                }
            }
        }
        if depth > 0 {
            warnings.push(format!("{label} has {depth} unreleased pedal_down"));
        }
    }

    let mut warnings = Vec::new();
    for (timeline, _) in score.timelines() {
        for part in &timeline.parts {
            let part_name = part
                .name
                .as_deref()
                .or(part.instrument.as_deref())
                .unwrap_or("Part");
            if part.staves.len() > 1 {
                let lengths: Vec<_> = part
                    .staves
                    .iter()
                    .map(|staff| (staff.number, staff.total_duration()))
                    .collect();
                if let Some(&max_dur) = lengths.iter().map(|(_, d)| d).max() {
                    for (num, dur) in lengths {
                        if dur != max_dur {
                            warnings.push(format!(
                                "{part_name} staff {num} ends at {dur} while longest staff ends at {max_dur}"
                            ));
                        }
                    }
                }
            }
            if !part.events.is_empty() {
                check_pedals(&part.events, part_name, &mut warnings);
            }
            for staff in &part.staves {
                let label = format!("{part_name} staff {}", staff.number);
                for voice in &staff.voices {
                    check_pedals(&voice.events, &label, &mut warnings);
                }
            }
        }
    }
    warnings
}
