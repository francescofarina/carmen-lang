use super::{ScoreAnalysis, SPAN, ZERO};
use crate::common::fraction::Fraction;
use crate::core::{
    context::StaffNotation, Attribute, KeySignature, MetadataKey, MetadataValue, Score,
};
use crate::errors::Result;
use std::collections::BTreeMap;
use std::ops::Range;

#[derive(Debug, PartialEq, Eq)]
pub struct PhraseSpan {
    /// Zero-based index in `ScoreAnalysis::voices`.
    pub lane: usize,
    pub range: Range<Fraction>,
    pub boundary: &'static str,
}

#[derive(Debug, PartialEq, Eq)]
pub struct EnsembleBoundary {
    pub movement: usize,
    pub range: Range<Fraction>,
    pub earliest: Fraction,
    pub ending: usize,
    pub active: usize,
}

#[derive(Debug, PartialEq, Eq)]
pub struct CadenceCandidate {
    /// Zero-based movement index.
    pub movement: usize,
    pub range: Range<Fraction>,
    pub arrival: Fraction,
    pub kind: &'static str,
    pub key: String,
    pub evidence: &'static str,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RomanNumeralChord {
    /// Zero-based movement index.
    pub movement: usize,
    pub range: Range<Fraction>,
    pub roman: String,
    pub chord_name: String,
    pub key: String,
    pub pitch_classes: Vec<u8>,
}

impl ScoreAnalysis {
    /// Group nearby phrase endings when a majority of locally active written voices close.
    ///
    /// # Errors
    /// Reports unrepresentable distances between written endings.
    pub fn ensemble_boundaries(
        &self,
        phrases: &[PhraseSpan],
        tolerance: Fraction,
    ) -> Result<Vec<EnsembleBoundary>> {
        let mut by_movement = BTreeMap::<_, Vec<_>>::new();
        for phrase in phrases {
            if phrase.range.is_empty() {
                return Err(crate::performance::invalid("Invalid phrase range"));
            }
            let voice = self
                .voices
                .get(phrase.lane)
                .ok_or_else(|| crate::performance::invalid("Invalid phrase voice"))?;
            by_movement
                .entry(voice.address.movement)
                .or_default()
                .push(phrase);
        }
        let mut boundaries = Vec::new();
        for (movement, mut ends) in by_movement {
            ends.sort_unstable_by_key(|phrase| (phrase.range.end, phrase.lane));
            let mut starts = ends.clone();
            starts.sort_unstable_by_key(|phrase| phrase.range.start);
            let mut active = BTreeMap::<usize, usize>::new();
            let mut opening = 0;
            let mut release = 0;
            let mut index = 0;
            while index < ends.len() {
                let earliest = ends[index].range.end;
                let begin = index;
                let mut ending = BTreeMap::new();
                while let Some(phrase) = ends.get(index) {
                    if (phrase.range.end - earliest).checked(SPAN)? > tolerance {
                        break;
                    }
                    ending.entry(phrase.lane).or_insert(phrase.range.start);
                    index += 1;
                }
                let latest = ends[index - 1].range.end;
                while opening < starts.len() && starts[opening].range.start < latest {
                    *active.entry(starts[opening].lane).or_default() += 1;
                    opening += 1;
                }
                while release < begin && ends[release].range.end < earliest {
                    let lane = ends[release].lane;
                    let count = active
                        .get_mut(&lane)
                        .expect("ended phrases were counted at their start");
                    *count -= 1;
                    if *count == 0 {
                        active.remove(&lane);
                    }
                    release += 1;
                }
                if ending.len() >= 2 && ending.len() > active.len() / 2 {
                    let start = *ending
                        .values()
                        .min()
                        .expect("the group has multiple voices");
                    boundaries.push(EnsembleBoundary {
                        movement,
                        range: start..latest,
                        earliest,
                        ending: ending.len(),
                        active: active.len(),
                    });
                }
            }
        }
        Ok(boundaries)
    }

    /// Locate phrase spans using written rests, fermatas and local lengthening.
    ///
    /// # Errors
    /// Reports unrepresentable timing between attacks.
    pub fn phrase_spans(&self, minimum_gap: Fraction) -> Result<Vec<PhraseSpan>> {
        let mut spans = Vec::new();
        for (lane, voice) in self.voices.iter().enumerate() {
            let events: Vec<_> = voice
                .events
                .iter()
                .filter(|event| !event.pitches.is_empty() && !event.time.is_empty())
                .collect();
            let Some(first) = events.first() else {
                continue;
            };
            let mut start = first.time.start;
            let mut end = start;
            let mut previous_duration = ZERO;
            let mut fermata = false;
            for (index, event) in events.iter().enumerate() {
                let duration = (event.time.end - event.time.start).checked(SPAN)?;
                if event.time.end >= end {
                    fermata |= event.attributes.contains(&Attribute::Fermata);
                    end = event.time.end;
                }
                let next = events.get(index + 1);
                let boundary = match next {
                    None => Some(if fermata { "fermata" } else { "end" }),
                    Some(next) if next.time.start < end => None,
                    Some(_) if fermata => Some("fermata"),
                    Some(next)
                        if next.time.start > end
                            && (next.time.start - end).checked(SPAN)? >= minimum_gap =>
                    {
                        Some("rest")
                    }
                    Some(next)
                        if event.time.start > start
                            && event.time.end == end
                            && event.pitches.len() == 1
                            && next.pitches.len() == 1 =>
                    {
                        let half = (duration / Fraction::new(2, 1)).checked(SPAN)?;
                        let next_duration = (next.time.end - next.time.start).checked(SPAN)?;
                        (half >= previous_duration
                            && half >= next_duration
                            && (event.pitches[0].2 - next.pitches[0].2).abs() >= 500)
                            .then_some("lengthening")
                    }
                    _ => None,
                };
                if let Some(boundary) = boundary {
                    spans.push(PhraseSpan {
                        lane,
                        range: start..end,
                        boundary,
                    });
                    if let Some(next) = next {
                        start = next.time.start;
                    }
                    end = start;
                    fermata = false;
                }
                previous_duration = duration;
            }
        }
        Ok(spans)
    }

    /// Read tonal cadence candidates from adjacent sounding harmonies in declared concert keys.
    ///
    /// # Errors
    /// Reports unrepresentable key, movement, or harmony timing.
    pub fn cadence_candidates(&self, score: &Score) -> Result<Vec<CadenceCandidate>> {
        self.cadences(score, false)
    }

    /// Follow explicit key changes and detect local keys approached by a predominant and dominant.
    ///
    /// # Errors
    /// Reports unrepresentable key, movement, or harmony timing.
    pub fn tonal_cadences(&self, score: &Score) -> Result<Vec<CadenceCandidate>> {
        self.cadences(score, true)
    }

    /// Analyze vertical harmonies across movements and assign chord symbols and Roman numerals.
    ///
    /// # Errors
    /// Reports unrepresentable timing.
    pub fn roman_numerals(&self, score: &Score) -> Result<Vec<RomanNumeralChord>> {
        let mut results = Vec::new();
        let mut offset = ZERO;
        let mut voices = self.voices.iter().peekable();
        for (movement, (timeline, definition)) in score.timelines().enumerate() {
            let end = (offset + timeline.total_duration().checked(SPAN)?).checked(SPAN)?;
            let context = score
                .context_changes
                .iter()
                .chain(definition.into_iter().flat_map(|m| &m.context_changes))
                .chain(&timeline.context_changes);
            let mut keys: BTreeMap<_, _> =
                StaffNotation::from_context(context.map(|change| (change, offset)))?
                    .keys
                    .into_iter()
                    .map(|(at, key)| (at, tonal_key(&key)))
                    .collect();
            for part in &timeline.parts {
                if part
                    .instrument_transposition()
                    .is_some_and(|(_, shift)| shift != 0)
                {
                    continue;
                }
                for change in &part.context_changes {
                    if let (MetadataKey::KeySignature, MetadataValue::KeySignature(key)) =
                        (&change.key, &change.value)
                    {
                        let at = ((offset + part.offset).checked(SPAN)? + change.time_offset)
                            .checked(SPAN)?;
                        keys.entry(at).or_insert_with(|| tonal_key(key));
                    }
                }
            }
            let mut changes = BTreeMap::<Fraction, Vec<(i32, i32)>>::new();
            while let Some(voice) = voices.next_if(|voice| voice.address.movement == movement) {
                for event in voice.events.iter().filter(|event| !event.time.is_empty()) {
                    for &(_, _, cents) in &event.pitches {
                        let pitch = cents + voice.sounding_shift * 100;
                        changes
                            .entry(event.time.start)
                            .or_default()
                            .push((pitch, 1));
                        changes.entry(event.time.end).or_default().push((pitch, -1));
                    }
                }
            }
            for &at in keys.keys().filter(|&&at| at < end) {
                changes.entry(at).or_default();
            }
            changes.entry(end).or_default();
            let mut active = BTreeMap::<i32, i32>::new();
            let mut prev_slice: Option<(Fraction, u16, i32, TonalKey)> = None;
            for (at, delta) in changes {
                if let Some((slice_start, mask, bass, key)) = prev_slice.take() {
                    if at > slice_start && mask.count_ones() >= 3 {
                        if let Some((roman, chord_name, pcs)) =
                            identify_roman_chord(mask, bass, key)
                        {
                            let can_merge =
                                results.last().is_some_and(|last: &RomanNumeralChord| {
                                    last.movement == movement
                                        && last.range.end == slice_start
                                        && last.roman == roman
                                        && last.key == key.label()
                                });
                            if can_merge {
                                if let Some(last) = results.last_mut() {
                                    last.range.end = at;
                                }
                            } else {
                                results.push(RomanNumeralChord {
                                    movement,
                                    range: slice_start..at,
                                    roman,
                                    chord_name,
                                    key: key.label(),
                                    pitch_classes: pcs,
                                });
                            }
                        }
                    }
                }
                for (pitch, change) in delta {
                    let count = active.entry(pitch).or_default();
                    *count += change;
                    if *count == 0 {
                        active.remove(&pitch);
                    }
                }
                if at < end {
                    let key = keys
                        .range(..=at)
                        .next_back()
                        .and_then(|(_, k)| *k)
                        .unwrap_or(TonalKey {
                            tonic: 0,
                            minor: false,
                        });
                    if let Some(h) = harmony(at, &active, Some(key)) {
                        prev_slice = Some((at, h.sound.0, h.sound.1, key));
                    }
                }
            }
            offset = end;
        }
        Ok(results)
    }

    fn cadences(&self, score: &Score, local_keys: bool) -> Result<Vec<CadenceCandidate>> {
        let mut candidates = Vec::new();
        let mut offset = ZERO;
        let mut voices = self.voices.iter().peekable();
        for (movement, (timeline, definition)) in score.timelines().enumerate() {
            let end = (offset + timeline.total_duration().checked(SPAN)?).checked(SPAN)?;
            let context = score
                .context_changes
                .iter()
                .chain(definition.into_iter().flat_map(|m| &m.context_changes))
                .chain(&timeline.context_changes);
            let mut keys: BTreeMap<_, _> =
                StaffNotation::from_context(context.map(|change| (change, offset)))?
                    .keys
                    .into_iter()
                    .map(|(at, key)| (at, tonal_key(&key)))
                    .collect();
            if local_keys {
                let mut concert = BTreeMap::new();
                for part in &timeline.parts {
                    if part
                        .instrument_transposition()
                        .is_some_and(|(_, shift)| shift != 0)
                    {
                        continue;
                    }
                    for change in &part.context_changes {
                        if let (MetadataKey::KeySignature, MetadataValue::KeySignature(key)) =
                            (&change.key, &change.value)
                        {
                            let at = ((offset + part.offset).checked(SPAN)? + change.time_offset)
                                .checked(SPAN)?;
                            let key = tonal_key(key);
                            let entry = concert.entry(at).or_insert(key);
                            if *entry != key {
                                *entry = None;
                            }
                        }
                    }
                }
                for (at, key) in concert {
                    keys.entry(at).or_insert(key);
                }
            }
            let mut changes = BTreeMap::<Fraction, Vec<(i32, i32)>>::new();
            while let Some(voice) = voices.next_if(|voice| voice.address.movement == movement) {
                if keys.is_empty() && !local_keys {
                    continue;
                }
                for event in voice.events.iter().filter(|event| !event.time.is_empty()) {
                    for &(_, _, cents) in &event.pitches {
                        let pitch = cents + voice.sounding_shift * 100;
                        changes
                            .entry(event.time.start)
                            .or_default()
                            .push((pitch, 1));
                        changes.entry(event.time.end).or_default().push((pitch, -1));
                    }
                }
            }
            for &at in keys.keys().filter(|&&at| at < end) {
                changes.entry(at).or_default();
            }
            let mut active = BTreeMap::<i32, i32>::new();
            let mut approach: Option<Harmony> = None;
            let mut previous: Option<Harmony> = None;
            let mut previous_end = offset;
            let mut current: Option<Harmony> = None;
            changes.entry(end).or_default();
            for (at, delta) in changes {
                for (pitch, change) in delta {
                    let count = active.entry(pitch).or_default();
                    *count += change;
                    if *count == 0 {
                        active.remove(&pitch);
                    }
                }
                let key = keys.range(..=at).next_back().and_then(|(_, key)| *key);
                let next = (at < end).then(|| harmony(at, &active, key)).flatten();
                if current
                    .as_ref()
                    .zip(next.as_ref())
                    .is_some_and(|(a, b)| a.sound == b.sound && a.key == b.key)
                {
                    continue;
                }
                if local_keys && next.is_some() {
                    if let Some(chord) = &current {
                        if !stable(chord.at, at)? {
                            current = next;
                            continue;
                        }
                    }
                }
                if let (Some(prior), Some(chord)) = (&previous, &current) {
                    if stable(prior.at, previous_end)?
                        && stable(chord.at, at)?
                        && !stable(previous_end, chord.at)?
                    {
                        let ends_phrase = at == end || active.is_empty();
                        let mut match_key = chord
                            .key
                            .filter(|_| local_keys || chord.key == prior.key)
                            .and_then(|key| {
                                cadence(prior, chord, key, ends_phrase).map(|kind| {
                                    (
                                        kind,
                                        key,
                                        if chord.key == prior.key {
                                            "declared"
                                        } else {
                                            "key change"
                                        },
                                    )
                                })
                            });
                        if match_key.is_none() && local_keys {
                            if let Some(approach) = &approach {
                                if stable(approach.at, prior.at)? {
                                    match_key = inferred_cadence(approach, prior, chord);
                                }
                            }
                        }
                        if let Some((kind, key, evidence)) = match_key {
                            candidates.push(CadenceCandidate {
                                movement,
                                range: prior.at..at,
                                arrival: chord.at,
                                kind,
                                key: key.label(),
                                evidence,
                            });
                        }
                    }
                }
                approach = previous;
                previous = current;
                previous_end = at;
                current = next;
            }
            offset = end;
        }
        Ok(candidates)
    }
}

struct Harmony {
    at: Fraction,
    key: Option<TonalKey>,
    sound: (u16, i32, i32),
}

#[derive(Clone, Copy, PartialEq, Eq)]
struct TonalKey {
    tonic: i32,
    minor: bool,
}

impl TonalKey {
    fn label(self) -> String {
        let names = [
            "C", "C#", "D", "Eb", "E", "F", "F#", "G", "Ab", "A", "Bb", "B",
        ];
        format!(
            "{} {}",
            names[self.tonic as usize],
            if self.minor { "minor" } else { "major" }
        )
    }

    fn degree(self, pitch: i32) -> i32 {
        (pitch / 100 - self.tonic).rem_euclid(12)
    }

    fn triad(self, root: i32, third: i32, fifth: i32) -> u16 {
        [root, third, fifth].into_iter().fold(0, |mask, step| {
            mask | (1 << (self.tonic + step).rem_euclid(12))
        })
    }

    fn predominants(self) -> [u16; 2] {
        [
            self.triad(5, if self.minor { 8 } else { 9 }, 0),
            self.triad(2, 5, if self.minor { 8 } else { 9 }),
        ]
    }
}

fn stable(start: Fraction, end: Fraction) -> Result<bool> {
    Ok((end - start).checked(SPAN)? >= Fraction::new(1, 8))
}

fn tonal_key(key: &KeySignature) -> Option<TonalKey> {
    let (index, minor) = match key {
        KeySignature::Major(index) => (i32::from(*index), false),
        KeySignature::Minor(index) => (i32::from(*index), true),
        KeySignature::Custom(_) => return None,
    };
    let fifths = if index <= 7 { index } else { 7 - index };
    let natural_tonic = if minor { 9 } else { 0 };
    Some(TonalKey {
        tonic: (natural_tonic + 7 * fifths).rem_euclid(12),
        minor,
    })
}

fn harmony(at: Fraction, active: &BTreeMap<i32, i32>, key: Option<TonalKey>) -> Option<Harmony> {
    let (&bass, _) = active.first_key_value()?;
    let (&top, _) = active.last_key_value()?;
    let mut classes = 0;
    for &pitch in active.keys() {
        if pitch % 100 != 0 {
            return None;
        }
        classes |= 1 << (pitch / 100).rem_euclid(12);
    }
    Some(Harmony {
        at,
        key,
        sound: (classes, bass, top),
    })
}

fn cadence(from: &Harmony, to: &Harmony, key: TonalKey, ends_phrase: bool) -> Option<&'static str> {
    let minor = key.minor;
    let degree = |pitch| key.degree(pitch);
    let triad = |root, third, fifth| key.triad(root, third, fifth);
    let dominant = triad(7, 11, 2);
    let tonic_triad = triad(0, if minor { 3 } else { 4 }, 7);
    let [subdominant, supertonic] = key.predominants();
    let partial_seventh = triad(7, 11, 5);
    let is_dominant = [
        dominant,
        dominant | (1 << (key.tonic + 5).rem_euclid(12)),
        partial_seventh,
    ]
    .contains(&from.sound.0);
    if to.sound.0 == tonic_triad {
        if is_dominant {
            return Some(
                if degree(from.sound.1) == 7 && degree(to.sound.1) == 0 && degree(to.sound.2) == 0 {
                    "perfect authentic"
                } else {
                    "imperfect authentic"
                },
            );
        }
        if from.sound.0 == subdominant {
            return Some("plagal");
        }
    } else if is_dominant
        && to.sound.0
            == if minor {
                triad(8, 0, 3)
            } else {
                triad(9, 0, 4)
            }
    {
        return Some("deceptive");
    } else if ends_phrase
        && to.sound.0 == dominant
        && degree(to.sound.1) == 7
        && [tonic_triad, subdominant, supertonic].contains(&from.sound.0)
    {
        return Some("half");
    }
    None
}

fn inferred_cadence(
    approach: &Harmony,
    from: &Harmony,
    to: &Harmony,
) -> Option<(&'static str, TonalKey, &'static str)> {
    if to.sound.0.count_ones() != 3 {
        return None;
    }
    let mut choices = (0..12)
        .flat_map(|tonic| [false, true].map(|minor| TonalKey { tonic, minor }))
        .filter(|&key| key.predominants().contains(&approach.sound.0))
        .filter_map(|key| {
            cadence(from, to, key, false)
                .filter(|kind| kind.ends_with("authentic"))
                .map(|kind| (kind, key, "local"))
        });
    let first = choices.next()?;
    if choices.next().is_none() {
        Some(first)
    } else {
        None
    }
}

fn identify_roman_chord(
    mask: u16,
    bass_cents: i32,
    key: TonalKey,
) -> Option<(String, String, Vec<u8>)> {
    const NOTE_NAMES: [&str; 12] = [
        "C", "C#", "D", "Eb", "E", "F", "F#", "G", "Ab", "A", "Bb", "B",
    ];
    #[derive(Clone, Copy)]
    struct Template {
        intervals: &'static [u8],
        suffix: &'static str,
        lower: bool,
        dim_mark: &'static str,
        is_seventh: bool,
    }
    const TEMPLATES: &[Template] = &[
        Template {
            intervals: &[0, 4, 7, 11],
            suffix: "maj7",
            lower: false,
            dim_mark: "",
            is_seventh: true,
        },
        Template {
            intervals: &[0, 4, 7, 10],
            suffix: "7",
            lower: false,
            dim_mark: "",
            is_seventh: true,
        },
        Template {
            intervals: &[0, 3, 7, 10],
            suffix: "m7",
            lower: true,
            dim_mark: "",
            is_seventh: true,
        },
        Template {
            intervals: &[0, 3, 6, 10],
            suffix: "m7b5",
            lower: true,
            dim_mark: "ø",
            is_seventh: true,
        },
        Template {
            intervals: &[0, 3, 6, 9],
            suffix: "dim7",
            lower: true,
            dim_mark: "o",
            is_seventh: true,
        },
        Template {
            intervals: &[0, 3, 7, 11],
            suffix: "mMaj7",
            lower: true,
            dim_mark: "",
            is_seventh: true,
        },
        Template {
            intervals: &[0, 4, 10],
            suffix: "7",
            lower: false,
            dim_mark: "",
            is_seventh: true,
        },
        Template {
            intervals: &[0, 4, 11],
            suffix: "maj7",
            lower: false,
            dim_mark: "",
            is_seventh: true,
        },
        Template {
            intervals: &[0, 3, 10],
            suffix: "m7",
            lower: true,
            dim_mark: "",
            is_seventh: true,
        },
        Template {
            intervals: &[0, 4, 7],
            suffix: "",
            lower: false,
            dim_mark: "",
            is_seventh: false,
        },
        Template {
            intervals: &[0, 3, 7],
            suffix: "m",
            lower: true,
            dim_mark: "",
            is_seventh: false,
        },
        Template {
            intervals: &[0, 3, 6],
            suffix: "dim",
            lower: true,
            dim_mark: "o",
            is_seventh: false,
        },
        Template {
            intervals: &[0, 4, 8],
            suffix: "aug",
            lower: false,
            dim_mark: "+",
            is_seventh: false,
        },
        Template {
            intervals: &[0, 5, 7],
            suffix: "sus4",
            lower: false,
            dim_mark: "sus4",
            is_seventh: false,
        },
        Template {
            intervals: &[0, 2, 7],
            suffix: "sus2",
            lower: false,
            dim_mark: "sus2",
            is_seventh: false,
        },
    ];

    let bass_pc = (bass_cents / 100).rem_euclid(12) as u8;
    let pcs: Vec<u8> = (0..12u8).filter(|&pc| (mask & (1 << pc)) != 0).collect();

    for tpl in TEMPLATES {
        let mut tpl_base = 0u16;
        for &iv in tpl.intervals {
            tpl_base |= 1 << iv;
        }
        // Prefer root == bass_pc first, then other rotations
        let roots: Vec<u8> = std::iter::once(bass_pc)
            .chain((0..12u8).filter(|&r| r != bass_pc))
            .collect();
        for root in roots {
            let rotated = (0..12u8).fold(0u16, |acc, iv| {
                if (tpl_base & (1 << iv)) != 0 {
                    acc | (1 << ((root + iv) % 12))
                } else {
                    acc
                }
            });
            if rotated != mask {
                continue;
            }
            let bass_iv = (12 + bass_pc - root) % 12;
            let figure = if tpl.is_seventh {
                match bass_iv {
                    0 => "7",
                    3 | 4 => "65",
                    6 | 7 => "43",
                    _ => "42",
                }
            } else {
                match bass_iv {
                    0 => "",
                    2..=5 => "6",
                    _ => "64",
                }
            };
            let rel_degree = (i32::from(root) - key.tonic).rem_euclid(12) as usize;
            let major_numerals = [
                "I", "bII", "II", "bIII", "III", "IV", "#IV", "V", "bVI", "VI", "bVII", "VII",
            ];
            let minor_numerals = [
                "I", "bII", "II", "III", "#III", "IV", "#IV", "V", "VI", "#VI", "VII", "#VII",
            ];
            let base_num = if key.minor {
                minor_numerals[rel_degree]
            } else {
                major_numerals[rel_degree]
            };
            let numeral = if tpl.lower {
                base_num.to_ascii_lowercase()
            } else {
                base_num.to_string()
            };
            let roman = if tpl.suffix == "maj7" {
                format!("{numeral}maj{figure}")
            } else {
                format!("{numeral}{}{figure}", tpl.dim_mark)
            };
            let chord_name = if root == bass_pc {
                format!("{}{}", NOTE_NAMES[root as usize], tpl.suffix)
            } else {
                format!(
                    "{}{}/{}",
                    NOTE_NAMES[root as usize], tpl.suffix, NOTE_NAMES[bass_pc as usize]
                )
            };
            return Some((roman, chord_name, pcs));
        }
    }
    None
}
