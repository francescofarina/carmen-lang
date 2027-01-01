//! Convert an editable partwise MusicXML score to Carmen source.

use crate::common::fraction::Fraction;
use crate::common::utils::quote;
use crate::core::context::measures;
use crate::core::{Attribute, Dynamic, Pitch};
use crate::errors::{Position, Span};
use crate::exporter::musicxml::NOTE_TYPES;
use roxmltree::{Document, Node, ParsingOptions};
use std::collections::{BTreeMap, BTreeSet};
use std::fmt::Write;
use std::fs::File;
use std::io::{BufRead, BufReader, Read};
use std::ops::Bound::Excluded;
use std::path::Path;
use std::str::FromStr;

type Time = Fraction;
type Xml<'a> = Node<'a, 'a>;
type Changes = BTreeMap<(Time, String), String>;
type Staff = BTreeMap<String, Vec<Event>>;
type Warnings = BTreeMap<String, (usize, String)>;
type Result<T> = std::result::Result<T, String>;

const ZERO: Time = Time {
    numerator: 0,
    denominator: 1,
};
const MAX_XML_BYTES: u64 = 32 * 1024 * 1024;

pub struct MusicXmlImport {
    pub source: String,
    pub warnings: Vec<String>,
}

struct Event {
    start: Time,
    end: Time,
    pitches: Vec<String>,
    ties: Vec<Tie>,
    markings: Vec<String>,
    measure: usize,
    graces: Vec<(String, String, bool)>,
}

struct RawEvent {
    m_idx: usize,
    staff: u32,
    voice: String,
    start: Time,
    end: Time,
    pitches: Vec<String>,
    ties: Vec<Tie>,
    markings: Vec<String>,
    graces: Vec<(String, String, bool)>,
}

struct RawDynamic {
    m_idx: usize,
    offset: Time,
    staff: Option<String>,
    voice: Option<String>,
    name: String,
    location: String,
}

struct RawPedal {
    m_idx: usize,
    offset: Time,
    staff: u32,
    voice: Option<String>,
    kind: String,
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum WedgeEdge {
    Start(&'static str),
    Continue,
    Stop,
}

#[derive(Clone, Copy, PartialEq)]
enum WedgeLevel {
    Unmarked,
    Named(Dynamic),
    Ambiguous,
}

struct RawWedge {
    m_idx: usize,
    offset: Time,
    staff: u32,
    voice: Option<String>,
    number: String,
    edge: WedgeEdge,
    level: WedgeLevel,
    location: String,
}

struct VoiceWedge {
    end: Time,
    kind: &'static str,
    levels: Option<(Dynamic, Dynamic)>,
}

type VoiceWedges = BTreeMap<String, BTreeMap<Time, VoiceWedge>>;

struct RawChange {
    m_idx: usize,
    staff: u32,
    offset: Time,
    kind: String,
    argument: String,
    location: String,
}

struct RawGlobalChange {
    m_idx: usize,
    offset: Time,
    kind: String,
    argument: String,
    location: String,
}

#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum EndingKind {
    Start,
    Stop,
    Discontinue,
}

#[derive(Clone, PartialEq, Eq, PartialOrd, Ord)]
struct RawEnding {
    boundary: usize,
    numbers: Vec<u8>,
    kind: EndingKind,
}

#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
struct RawRepeat {
    boundary: usize,
    forward: bool,
    plays: u8,
}

struct MeasureMeta {
    length: Time,
    numbered_zero: bool,
    implicit: bool,
    barline: Option<&'static str>,
    dacapo: bool,
    dalsegno: Option<String>,
    segno: Option<String>,
    coda: Option<String>,
    tocoda: Option<String>,
    fine: bool,
}

impl Default for MeasureMeta {
    fn default() -> Self {
        Self {
            length: ZERO,
            numbered_zero: false,
            implicit: false,
            barline: None,
            dacapo: false,
            dalsegno: None,
            segno: None,
            coda: None,
            tocoda: None,
            fine: false,
        }
    }
}

#[derive(Clone, Copy, Default)]
struct Tie {
    start: bool,
    stop: bool,
}

struct Part {
    name: String,
    midi_program: Option<u8>,
    measures: Vec<MeasureMeta>,
    transposition: Option<(i32, i32)>,
    raw_events: Vec<RawEvent>,
    raw_changes: Vec<RawChange>,
    raw_global: Vec<RawGlobalChange>,
    raw_dynamics: Vec<RawDynamic>,
    raw_pedals: Vec<RawPedal>,
    raw_wedges: Vec<RawWedge>,
    raw_endings: Vec<RawEnding>,
    raw_repeats: Vec<RawRepeat>,
    mid_measure_repeat: bool,
    malformed_repeats: bool,
    staves: BTreeMap<u32, Staff>,
    changes: BTreeMap<u32, Changes>,
    midi_events: Vec<(Time, String)>,
}

fn child<'a>(node: Xml<'a>, name: &str) -> Option<Xml<'a>> {
    node.children().find(|node| node.has_tag_name(name))
}

fn value<'a>(node: Xml<'a>, name: &str) -> Option<&'a str> {
    child(node, name)
        .and_then(|node| node.text())
        .map(str::trim)
}

fn limited(time: Time) -> Result<Time> {
    time.checked(Span::single(Position::start()))
        .map_err(|e| e.to_string())
}

fn duration(node: Xml<'_>, divisions: u32) -> Result<Time> {
    let units = value(node, "duration")
        .and_then(|value| value.parse::<u32>().ok())
        .filter(|&value| value != 0)
        .ok_or("Expected a positive integer MusicXML duration")?;
    let denominator = divisions
        .checked_mul(4)
        .filter(|d| *d > 0)
        .ok_or("Expected valid MusicXML divisions before timed events")?;
    Ok(Time::new(units, denominator))
}

fn warn(warnings: &mut Warnings, kind: &str, location: &str) {
    warnings
        .entry(kind.to_owned())
        .and_modify(|(count, _)| *count += 1)
        .or_insert((1, location.to_owned()));
}

fn read_midi_program(definition: Xml<'_>, warnings: &mut Warnings, name: &str) -> Option<u8> {
    let mut programs = definition
        .children()
        .filter(|node| node.has_tag_name("midi-instrument"))
        .filter_map(|node| value(node, "midi-program"));
    let raw = programs.next()?;
    let single = programs.next().is_none()
        && definition
            .children()
            .filter(|node| node.has_tag_name("score-instrument"))
            .nth(1)
            .is_none();
    if let Some(program @ 1..=128) = raw.parse::<u8>().ok().filter(|_| single) {
        return Some(program);
    }
    warn(warnings, "Unsupported or ambiguous MIDI program", name);
    None
}

fn change(
    changes: &mut Changes,
    at: Time,
    kind: &str,
    argument: String,
    where_at: &str,
) -> Result<()> {
    if let Some(earlier) = changes.insert((at, kind.to_owned()), argument.clone()) {
        if earlier != argument {
            return Err(format!(
                "{where_at}: conflicting {kind} settings at {at} whole notes"
            ));
        }
    }
    Ok(())
}

fn parse_plus_u32(raw: &str) -> Option<(u32, usize)> {
    let mut sum = 0u32;
    let mut terms = 0usize;
    for term in raw.split('+') {
        let value = term.trim().parse::<u32>().ok().filter(|&n| n > 0)?;
        sum = sum.checked_add(value)?;
        terms += 1;
    }
    (terms > 0).then_some((sum, terms))
}

fn read_sound(
    sound: Xml<'_>,
    tempo: Option<f64>,
    m_idx: usize,
    offset: Time,
    meta: &mut MeasureMeta,
    raw_global: &mut Vec<RawGlobalChange>,
    location: &str,
) -> bool {
    let mut recognized = false;
    if let Some(tempo) = tempo {
        raw_global.push(RawGlobalChange {
            m_idx,
            offset,
            kind: "tempo".into(),
            argument: tempo.to_string(),
            location: location.to_owned(),
        });
        recognized = true;
    }
    if sound.attribute("dacapo") == Some("yes") {
        meta.dacapo = true;
        recognized = true;
    }
    if let Some(ds) = sound.attribute("dalsegno") {
        meta.dalsegno = Some(ds.trim().to_owned());
        recognized = true;
    }
    if let Some(segno) = sound.attribute("segno") {
        meta.segno = Some(segno.trim().to_owned());
        recognized = true;
    }
    if let Some(coda) = sound.attribute("coda") {
        meta.coda = Some(coda.trim().to_owned());
        recognized = true;
    }
    if let Some(tocoda) = sound.attribute("tocoda") {
        meta.tocoda = Some(tocoda.trim().to_owned());
        recognized = true;
    }
    if sound.attribute("fine") == Some("yes") {
        meta.fine = true;
        recognized = true;
    }
    recognized
}

fn read_part(node: Xml<'_>, name: &str, warnings: &mut Warnings) -> Result<Part> {
    let mut part = Part {
        name: name.into(),
        midi_program: None,
        measures: Vec::new(),
        transposition: None,
        raw_events: Vec::new(),
        raw_changes: Vec::new(),
        raw_global: Vec::new(),
        raw_dynamics: Vec::new(),
        raw_pedals: Vec::new(),
        raw_wedges: Vec::new(),
        raw_endings: Vec::new(),
        raw_repeats: Vec::new(),
        mid_measure_repeat: false,
        malformed_repeats: false,
        staves: BTreeMap::new(),
        changes: BTreeMap::new(),
        midi_events: Vec::new(),
    };
    let mut divisions = 0;
    let mut running_length = ZERO;
    let mut graces: BTreeMap<_, Vec<_>> = BTreeMap::new();
    let mut open_ramp = None;

    for measure in node.children().filter(|node| node.has_tag_name("measure")) {
        let m_idx = part.measures.len();
        let location = format!(
            "{name}, measure {}",
            measure.attribute("number").unwrap_or("?")
        );
        let mut meta = MeasureMeta {
            numbered_zero: measure.attribute("number") == Some("0"),
            implicit: measure.attribute("implicit") == Some("yes"),
            ..Default::default()
        };
        let mut cursor = ZERO;
        let mut furthest = ZERO;
        let mut previous: Option<(u32, String, Time)> = None;
        for element in measure.children().filter(Node::is_element) {
            let at = cursor;
            let parsed: Result<()> = (|| {
                match element.tag_name().name() {
                    "attributes" => {
                        if let Some(raw) = value(element, "divisions") {
                            divisions = raw
                                .parse::<u32>()
                                .ok()
                                .filter(|n| *n > 0)
                                .ok_or("Invalid divisions")?;
                        }
                        let mut times = element
                            .children()
                            .filter(|child| child.has_tag_name("time"));
                        if let Some(time) = times.next() {
                            if times.next().is_some() {
                                return Err("Composite or unmeasured time signature cannot be imported without changing the bar grid".into());
                            }
                            let beats_nodes: Vec<_> = time
                                .children()
                                .filter(|n| n.has_tag_name("beats"))
                                .collect();
                            let beat_type_nodes: Vec<_> = time
                                .children()
                                .filter(|n| n.has_tag_name("beat-type"))
                                .collect();
                            let unmeasured = child(time, "senza-misura").is_some()
                                || child(time, "senza-measure").is_some()
                                || time.attribute("symbol") == Some("senza-measure")
                                || (beats_nodes.is_empty() && beat_type_nodes.is_empty());
                            if unmeasured {
                                part.raw_global.push(RawGlobalChange {
                                    m_idx,
                                    offset: at,
                                    kind: "time_signature".into(),
                                    argument: quote("free"),
                                    location: location.clone(),
                                });
                                warn(
                                    warnings,
                                    "Unmeasured time signature imported as free meter",
                                    &location,
                                );
                            } else {
                                if beats_nodes.is_empty()
                                    || (beat_type_nodes.len() != beats_nodes.len()
                                        && beat_type_nodes.len() != 1)
                                {
                                    return Err("Composite or unmeasured time signature cannot be imported without changing the bar grid".into());
                                }
                                let parsed_beats: Vec<_> = beats_nodes
                                    .iter()
                                    .filter_map(|n| n.text().and_then(parse_plus_u32))
                                    .collect();
                                let parsed_types: Vec<_> = beat_type_nodes
                                    .iter()
                                    .filter_map(|n| {
                                        n.text()
                                            .and_then(|t| t.trim().parse::<u32>().ok())
                                            .filter(|&v| v > 0)
                                    })
                                    .collect();
                                if parsed_beats.len() != beats_nodes.len()
                                    || parsed_types.len() != beat_type_nodes.len()
                                {
                                    return Err("Composite or unmeasured time signature cannot be imported without changing the bar grid".into());
                                }
                                let (num, den, composite) = if parsed_beats.len() == 1 {
                                    let (num, terms) = parsed_beats[0];
                                    (num, parsed_types[0], terms > 1)
                                } else {
                                    let mut total = ZERO;
                                    for (idx, (b, _)) in parsed_beats.iter().enumerate() {
                                        let bt = parsed_types
                                            .get(idx)
                                            .copied()
                                            .unwrap_or(parsed_types[0]);
                                        total = limited(total + Time::new(*b, bt))?;
                                    }
                                    (total.numerator, total.denominator, true)
                                };
                                if composite {
                                    warn(
                                        warnings,
                                        "Composite time signature summed to single meter",
                                        &location,
                                    );
                                }
                                part.raw_global.push(RawGlobalChange {
                                    m_idx,
                                    offset: at,
                                    kind: "time_signature".into(),
                                    argument: format!("{num}/{den}"),
                                    location: location.clone(),
                                });
                            }
                        }
                        for clef in element.children().filter(|node| node.has_tag_name("clef")) {
                            let staff = clef
                                .attribute("number")
                                .unwrap_or("1")
                                .parse::<u32>()
                                .map_err(|_| "Invalid clef staff")?;
                            let octave_change =
                                value(clef, "clef-octave-change").filter(|v| *v != "0");
                            let name =
                                match (value(clef, "sign"), value(clef, "line"), octave_change) {
                                    (Some("G"), Some("2"), None) => Some("treble"),
                                    (Some("G"), Some("2"), Some("-1")) => Some("treble_8"),
                                    (Some("F"), Some("4"), None) => Some("bass"),
                                    (Some("F"), Some("4"), Some("-1")) => Some("bass_8"),
                                    (Some("C"), Some("3"), None) => Some("alto"),
                                    (Some("C"), Some("4"), None) => Some("tenor"),
                                    _ => None,
                                };
                            if let Some(name) = name {
                                part.raw_changes.push(RawChange {
                                    m_idx,
                                    staff,
                                    offset: at,
                                    kind: "clef".into(),
                                    argument: quote(name),
                                    location: location.clone(),
                                });
                            } else {
                                warn(warnings, "Unsupported clef", &location);
                            }
                        }
                        for transpose in element
                            .children()
                            .filter(|node| node.has_tag_name("transpose"))
                        {
                            if transpose.attribute("number").is_some()
                                || child(transpose, "double").is_some()
                            {
                                return Err("Staff-specific and doubled transpositions require manual conversion".into());
                            }
                            let pair = read_transposition(transpose)?;
                            if m_idx == 0 && at == ZERO {
                                if part.transposition.is_some_and(|existing| existing != pair) {
                                    return Err("Conflicting instrument transpositions".into());
                                }
                                part.transposition = Some(pair);
                            } else if pair != part.transposition.unwrap_or((0, 0)) {
                                return Err(
                                    "Instrument transposition changes during the movement".into()
                                );
                            }
                        }
                        for key in element.children().filter(|node| node.has_tag_name("key")) {
                            const MAJOR: [&str; 15] = [
                                "Cb", "Gb", "Db", "Ab", "Eb", "Bb", "F", "C", "G", "D", "A", "E",
                                "B", "F#", "C#",
                            ];
                            const MINOR: [&str; 15] = [
                                "Ab", "Eb", "Bb", "F", "C", "G", "D", "A", "E", "B", "F#", "C#",
                                "G#", "D#", "A#",
                            ];
                            let mode = value(key, "mode").unwrap_or("major");
                            let fifths = value(key, "fifths")
                                .and_then(|raw| raw.parse::<i32>().ok())
                                .filter(|n| (-7..=7).contains(n));
                            if let Some(fifths) =
                                fifths.filter(|_| matches!(mode, "major" | "minor"))
                            {
                                let tonic = if mode == "major" { MAJOR } else { MINOR }
                                    [(fifths + 7) as usize];
                                let staff = key
                                    .attribute("number")
                                    .unwrap_or("0")
                                    .parse::<u32>()
                                    .map_err(|_| "Invalid key staff")?;
                                part.raw_changes.push(RawChange {
                                    m_idx,
                                    staff,
                                    offset: at,
                                    kind: "key_signature".into(),
                                    argument: quote(&format!("{tonic} {mode}")),
                                    location: location.clone(),
                                });
                            } else {
                                warn(warnings, "Unsupported key signature", &location);
                            }
                        }
                    }
                    "backup" | "forward" => {
                        let amount = duration(element, divisions)?;
                        cursor = if element.has_tag_name("backup") {
                            if amount > cursor {
                                return Err("Backup crosses the start of the measure".into());
                            }
                            limited(cursor - amount)?
                        } else {
                            limited(cursor + amount)?
                        };
                        furthest = furthest.max(cursor);
                        previous = None;
                    }
                    "note" => {
                        let staff = value(element, "staff")
                            .unwrap_or("1")
                            .parse::<u32>()
                            .ok()
                            .filter(|n| *n > 0)
                            .ok_or("Invalid note staff")?;
                        let voice = value(element, "voice").unwrap_or("1");
                        let chord = child(element, "chord").is_some();
                        if let Some(grace) = child(element, "grace") {
                            let kind = value(element, "type").unwrap_or("eighth");
                            let power = NOTE_TYPES
                                .iter()
                                .position(|known| *known == kind)
                                .filter(|&power| power <= 7);
                            let dots = element.children().filter(|n| n.has_tag_name("dot")).count();
                            if let (false, Some(pitch), Some(power), 0..=3) =
                                (chord, child(element, "pitch"), power, dots)
                            {
                                graces.entry((staff, voice.to_owned())).or_default().push((
                                    format!("1/{}{}", 1 << power, ".".repeat(dots)),
                                    read_pitch(pitch)?,
                                    grace.attribute("slash") == Some("yes"),
                                ));
                            } else {
                                warn(warnings, "Unsupported grace event omitted", &location);
                            }
                            previous = None;
                            return Ok(());
                        }
                        let time = duration(element, divisions)?;
                        let pitch = if let Some(pitch) = child(element, "pitch") {
                            Some(read_pitch(pitch)?)
                        } else {
                            if child(element, "rest").is_none() {
                                warn(warnings, "Unpitched notes replaced by rests", &location);
                            }
                            None
                        };
                        let markings = note_markings(element, warnings, &location);
                        let tie = note_tie(element);
                        if chord {
                            let (prev_staff, prev_voice, start) = previous
                                .as_ref()
                                .filter(|(s, v, _)| *s == staff && v == voice)
                                .map(|(s, v, at)| (*s, v.as_str(), *at))
                                .ok_or("Chord has no preceding note in its voice")?;
                            let last = part
                                .raw_events
                                .iter_mut()
                                .rev()
                                .find(|e| {
                                    e.m_idx == m_idx
                                        && e.staff == prev_staff
                                        && e.voice == prev_voice
                                })
                                .filter(|last| last.start == start && !last.pitches.is_empty())
                                .ok_or("Chord has no pitched first note")?;
                            if limited(start + time)? != last.end {
                                return Err("Chord members have different durations".into());
                            }
                            if let Some(pitch) = pitch {
                                last.pitches.push(pitch);
                                last.ties.push(tie);
                            }
                            for marking in markings {
                                if !last.markings.contains(&marking) {
                                    last.markings.push(marking);
                                }
                            }
                        } else {
                            cursor = limited(cursor + time)?;
                            furthest = furthest.max(cursor);
                            previous = Some((staff, voice.to_owned(), at));
                            let graces = graces
                                .remove(&(staff, voice.to_owned()))
                                .unwrap_or_default();
                            if pitch.is_none() && !graces.is_empty() {
                                warn(warnings, "Grace notes before a rest omitted", &location);
                            }
                            part.raw_events.push(RawEvent {
                                m_idx,
                                staff,
                                voice: voice.to_owned(),
                                graces: if pitch.is_some() { graces } else { Vec::new() },
                                start: at,
                                end: limited(at + time)?,
                                ties: pitch.as_ref().map(|_| tie).into_iter().collect(),
                                pitches: pitch.into_iter().collect(),
                                markings,
                            });
                        }
                    }
                    "direction" => {
                        let offset = value(element, "offset")
                            .unwrap_or("0")
                            .parse::<i32>()
                            .map_err(|_| "Invalid direction offset")?;
                        let mut position = at;
                        if offset != 0 {
                            let units = divisions
                                .checked_mul(4)
                                .filter(|n| *n > 0)
                                .ok_or("Direction offset needs divisions")?;
                            let distance = Time::new(offset.unsigned_abs(), units);
                            if offset < 0 && distance > cursor {
                                return Err("Direction extends before the measure".into());
                            }
                            position = limited(if offset < 0 {
                                at - distance
                            } else {
                                at + distance
                            })?;
                        }
                        read_direction(
                            element,
                            m_idx,
                            position,
                            &mut meta,
                            &mut part,
                            &mut open_ramp,
                            warnings,
                            &location,
                        )?;
                    }
                    "sound" => {
                        if !read_sound(
                            element,
                            sound_tempo(element),
                            m_idx,
                            at,
                            &mut meta,
                            &mut part.raw_global,
                            &location,
                        ) {
                            warn(warnings, "Unsupported element <sound>", &location);
                        }
                    }
                    "barline" | "print" => {}
                    name => warn(
                        warnings,
                        &format!("Unsupported element <{name}>"),
                        &location,
                    ),
                }
                Ok(())
            })();
            parsed.map_err(|error| format!("{location}: {error}"))?;
        }
        meta.length = furthest;
        for barline in measure.children().filter(|n| n.has_tag_name("barline")) {
            let boundary = match barline.attribute("location").unwrap_or("right") {
                "left" => m_idx,
                "right" => m_idx + 1,
                _ => {
                    warn(warnings, "Mid-measure repeat omitted", &location);
                    part.mid_measure_repeat = true;
                    continue;
                }
            };
            if let Some(ending) = child(barline, "ending") {
                let numbers = ending.attribute("number").and_then(|raw| {
                    raw.split(',')
                        .map(|n| n.trim().parse::<u8>().ok().filter(|&v| v > 0))
                        .collect::<Option<Vec<u8>>>()
                        .filter(|list| !list.is_empty())
                });
                let kind = match ending.attribute("type") {
                    Some("start") => Some(EndingKind::Start),
                    Some("stop") => Some(EndingKind::Stop),
                    Some("discontinue") => Some(EndingKind::Discontinue),
                    _ => None,
                };
                if let (Some(numbers), Some(kind)) = (numbers, kind) {
                    part.raw_endings.push(RawEnding {
                        boundary,
                        numbers,
                        kind,
                    });
                } else {
                    part.malformed_repeats = true;
                }
            }
            let Some(repeat) = child(barline, "repeat") else {
                if boundary == m_idx + 1 {
                    meta.barline = match value(barline, "bar-style") {
                        Some("regular") => Some("|"),
                        Some("light-light") => Some("||"),
                        Some("light-heavy") => Some("|."),
                        Some("dashed") => Some("dashed"),
                        Some("dotted") => Some("dotted"),
                        _ => None,
                    };
                }
                continue;
            };
            match repeat.attribute("direction") {
                Some("forward") => part.raw_repeats.push(RawRepeat {
                    boundary,
                    forward: true,
                    plays: 0,
                }),
                Some("backward") => {
                    let plays = repeat.attribute("times").unwrap_or("2").parse::<u8>().ok();
                    if let Some(plays @ 2..=8) = plays {
                        part.raw_repeats.push(RawRepeat {
                            boundary,
                            forward: false,
                            plays,
                        });
                    } else {
                        warn(
                            warnings,
                            "Invalid repeat range or play count omitted",
                            &location,
                        );
                    }
                }
                _ => warn(warnings, "Unsupported repeat mark omitted", &location),
            }
        }
        running_length = limited(running_length + meta.length)?;
        if running_length > Time::new(10_000, 1) {
            return Err(format!(
                "{location}: import exceeds the 10,000 whole-note duration limit"
            ));
        }
        part.measures.push(meta);
    }
    if !graces.is_empty() {
        warn(warnings, "Grace notes with no following note omitted", name);
    }
    Ok(part)
}

fn read_pitch(node: Xml<'_>) -> Result<String> {
    let step = value(node, "step")
        .filter(|s| matches!(*s, "A" | "B" | "C" | "D" | "E" | "F" | "G"))
        .ok_or("Invalid pitch step")?;
    let octave = value(node, "octave")
        .and_then(|text| text.parse::<i8>().ok())
        .filter(|n| (0..=9).contains(n))
        .ok_or("Carmen imports pitch octaves 0 through 9")?;
    let cents = value(node, "alter").unwrap_or("0").parse::<f64>()
        .ok().map(|value| value * 100.0)
        .filter(|value| (-299.0..=299.0).contains(value) && (value.round() - value).abs() < 1e-7)
        .ok_or("Unsupported pitch alteration. Carmen imports up to double accidentals plus a cent offset.")?
        .round() as i16;
    let accidental = i32::from(cents / 100);
    Pitch::from_note_name(&step.to_ascii_lowercase(), accidental, octave)
        .map(|pitch| pitch.with_cents(cents % 100).source())
        .map_err(|error| error.to_string())
}

fn read_transposition(node: Xml<'_>) -> Result<(i32, i32)> {
    let parse = |name, default| -> Result<i32> {
        value(node, name).map_or(Ok(default), |raw| {
            raw.parse::<i32>()
                .ok()
                .filter(|n| (-48..=48).contains(n))
                .ok_or_else(|| format!("Invalid transposition {name}"))
        })
    };
    let chromatic = parse("chromatic", 0)?;
    let octaves = parse("octave-change", 0)?;
    let absolute = chromatic.abs();
    let steps = absolute / 12 * 7 + [0, 1, 1, 2, 2, 3, 3, 4, 5, 5, 6, 6][(absolute % 12) as usize];
    let diatonic = parse("diatonic", chromatic.signum() * steps)?;
    Ok((diatonic + octaves * 7, chromatic + octaves * 12))
}

fn note_markings(note: Xml<'_>, warnings: &mut Warnings, location: &str) -> Vec<String> {
    let mut markings = Vec::new();
    for notation in note
        .children()
        .filter(|node| node.has_tag_name("notations"))
    {
        for marking in notation.children().filter(Node::is_element) {
            let name = marking.tag_name().name();
            match name {
                "articulations" | "ornaments" | "technical" | "dynamics" => {
                    for mark in marking.children().filter(Node::is_element) {
                        let symbol = mark.tag_name().name();
                        if name == "ornaments" && matches!(symbol, "wavy-line" | "accidental-mark")
                        {
                            continue;
                        }
                        let mapped = match symbol {
                            "strong-accent" => Some("marcato"),
                            "detached-legato" => Some("portato"),
                            "trill-mark" | "shake" => Some("trill"),
                            "inverted-mordent" => Some("mordent"),
                            "inverted-turn" | "delayed-turn" => Some("turn"),
                            "snap-pizzicato" => Some("snap_pizz"),
                            "stopped" => Some("muted"),
                            _ => None,
                        };
                        let text = if name == "dynamics" && symbol == "other-dynamics" {
                            mark.text().map(str::trim).unwrap_or(symbol)
                        } else {
                            mapped.unwrap_or(symbol)
                        };
                        let resolved = text;
                        let supported = if name == "dynamics" {
                            Dynamic::from_str(resolved).is_ok()
                        } else {
                            Attribute::from_str(resolved).is_ok()
                        };
                        if supported {
                            markings.push(resolved.to_owned());
                        } else {
                            warn(
                                warnings,
                                &format!("Unsupported marking <{symbol}>"),
                                location,
                            );
                        }
                    }
                }
                "tied" | "tuplet" => {}
                "fermata" => markings.push("fermata".into()),
                "glissando" => {
                    if marking.attribute("type") != Some("stop") {
                        markings.push("glissando".into());
                    }
                }
                "slur"
                    if marking
                        .attribute("number")
                        .is_none_or(|number| number == "1") =>
                {
                    match marking.attribute("type") {
                        Some("start") => markings.push("slur_start".into()),
                        Some("stop") => markings.push("slur_end".into()),
                        _ => warn(warnings, "Unsupported slur continuation", location),
                    }
                }
                _ => warn(
                    warnings,
                    &format!("Unsupported notation <{name}>"),
                    location,
                ),
            }
        }
    }
    if matches!(
        child(note, "notehead")
            .and_then(|node| node.text())
            .map(str::trim),
        Some("x" | "cross")
    ) {
        markings.push("x_notehead".into());
    }
    match note.attribute("pizzicato") {
        Some("yes") => markings.push("pizzicato".into()),
        Some("no") => markings.push("arco".into()),
        _ => {}
    }
    for (field, message) in [
        ("cue", "Cue notes imported as regular notes"),
        ("lyric", "Lyrics omitted"),
    ] {
        if child(note, field).is_some() {
            warn(warnings, message, location);
        }
    }
    markings
}

fn note_tie(note: Xml<'_>) -> Tie {
    let mut result = Tie::default();
    let sound_ties = note.children().filter(|node| node.has_tag_name("tie"));
    let written_ties = note
        .children()
        .filter(|node| node.has_tag_name("notations"))
        .flat_map(|node| node.children().filter(|child| child.has_tag_name("tied")));
    for tie in sound_ties.chain(written_ties) {
        match tie.attribute("type") {
            Some("start") => result.start = true,
            Some("stop") => result.stop = true,
            Some("continue") => {
                result.start = true;
                result.stop = true;
            }
            _ => {}
        }
    }
    result
}

fn join_tied_notes(
    events: &mut Vec<Event>,
    changes: &BTreeSet<Time>,
    warnings: &mut Warnings,
    location: &str,
) {
    let rearticulated = |warnings: &mut Warnings, event: &Event| {
        warn(
            warnings,
            "Unmatched, partial, or interrupted tie rearticulated",
            &format!("{location}, measure {}", event.measure),
        );
    };
    let mut merged: Vec<Event> = Vec::with_capacity(events.len());
    for mut event in std::mem::take(events) {
        let incoming = event.ties.iter().any(|tie| tie.stop);
        if let Some(previous) = merged.last_mut() {
            let outgoing = previous.ties.iter().any(|tie| tie.start);
            if incoming
                && outgoing
                && previous.end == event.start
                && previous.pitches == event.pitches
                && previous.ties.iter().all(|tie| tie.start)
                && event.ties.iter().all(|tie| tie.stop)
                && event.markings.is_empty()
                && event.graces.is_empty()
                && event.end - previous.start <= Time::new(4, 1)
                && changes
                    .range((Excluded(previous.start), Excluded(event.end)))
                    .next()
                    .is_none()
            {
                previous.end = event.end;
                previous.ties = event
                    .ties
                    .into_iter()
                    .map(|tie| Tie {
                        start: tie.start,
                        stop: false,
                    })
                    .collect();
                continue;
            }
            if previous.end == event.start && (outgoing || incoming) {
                let mut out_pitches: Vec<&str> = previous
                    .pitches
                    .iter()
                    .zip(&previous.ties)
                    .filter(|(_, tie)| tie.start)
                    .map(|(p, _)| p.as_str())
                    .collect();
                let mut in_pitches: Vec<&str> = event
                    .pitches
                    .iter()
                    .zip(&event.ties)
                    .filter(|(_, tie)| tie.stop)
                    .map(|(p, _)| p.as_str())
                    .collect();
                out_pitches.sort_unstable();
                in_pitches.sort_unstable();
                if !out_pitches.is_empty() && out_pitches == in_pitches {
                    if !previous.markings.iter().any(|m| m == "tie") {
                        previous.markings.push("tie".into());
                    }
                    for tie in &mut previous.ties {
                        tie.start = false;
                    }
                    for tie in &mut event.ties {
                        tie.stop = false;
                    }
                    merged.push(event);
                    continue;
                }
            }
            if outgoing || incoming {
                rearticulated(warnings, if outgoing { previous } else { &event });
            }
        } else if incoming {
            rearticulated(warnings, &event);
        }
        merged.push(event);
    }
    if let Some(event) = merged
        .last()
        .filter(|event| event.ties.iter().any(|tie| tie.start))
    {
        rearticulated(warnings, event);
    }
    *events = merged;
}

fn positive_tempo(value: &str) -> Option<f64> {
    value
        .parse::<f64>()
        .ok()
        .filter(|tempo| tempo.is_finite() && *tempo > 0.0)
}

fn sound_tempo(sound: Xml<'_>) -> Option<f64> {
    sound.attribute("tempo").and_then(positive_tempo)
}

fn metronome_tempo(mark: Xml<'_>) -> Option<f64> {
    if child(mark, "beat-unit-tied").is_some() {
        return None;
    }
    let bpm = positive_tempo(value(mark, "per-minute")?)?;
    let unit = value(mark, "beat-unit")?;
    let beat = match unit {
        "maxima" => Time::new(8, 1),
        "long" => Time::new(4, 1),
        "breve" => Time::new(2, 1),
        _ => Time::new(1, 1 << NOTE_TYPES.iter().position(|&kind| kind == unit)?),
    };
    let dots = mark
        .children()
        .filter(|dot| dot.has_tag_name("beat-unit-dot"))
        .count();
    let tempo = bpm * 4.0 * beat.with_dots(dots as u32).to_f64();
    (tempo.is_finite() && tempo > 0.0).then_some(tempo)
}

// Dashes also extend lyrics and playing instructions. Only recover a marked tempo
// curve, using its matching stop for the actual duration after measure alignment.
fn tempo_ramp_edge<'a>(
    node: Xml<'a>,
    open: &mut Option<(&'a str, f64)>,
    consumed: &mut Vec<Xml<'a>>,
) -> Option<(&'static str, String)> {
    let types = node.children().filter(|n| n.has_tag_name("direction-type"));
    let dashes = types.clone().find_map(|n| child(n, "dashes"))?;
    let number = dashes.attribute("number").unwrap_or("1");
    match dashes.attribute("type")? {
        "start" => {
            let (marker, target) = types.clone().find_map(|n| {
                let marker = child(n, "other-direction")?;
                let bpm = marker.text()?.trim().strip_prefix("carmen:tempo-ramp ")?;
                Some((marker, positive_tempo(bpm)?))
            })?;
            consumed.extend([dashes, marker]);
            let mut args = target.to_string();
            if let Some(words) = types
                .filter_map(|n| child(n, "words"))
                .min_by_key(|n| n.attribute("font-style") != Some("italic"))
            {
                consumed.push(words);
                if let Some(label) = words.text().map(str::trim).filter(|s| !s.is_empty()) {
                    write!(args, ", {}", quote(label)).unwrap();
                }
            }
            *open = Some((number, target));
            Some(("tempo_ramp_start", args))
        }
        "stop" if open.is_some_and(|(id, _)| id == number) => {
            consumed.push(dashes);
            *open = None;
            Some(("tempo_ramp_end", String::new()))
        }
        _ => None,
    }
}

fn wedge_level(node: Xml<'_>) -> WedgeLevel {
    let mut dynamics = node
        .children()
        .filter(|n| n.has_tag_name("direction-type"))
        .flat_map(|n| n.children().filter(|n| n.has_tag_name("dynamics")));
    let Some(dynamic) = dynamics.next() else {
        return WedgeLevel::Unmarked;
    };
    let mut children = dynamic.children().filter(Node::is_element);
    let level = children
        .next()
        .and_then(|n| n.tag_name().name().parse::<Dynamic>().ok());
    match level {
        Some(
            d @ (Dynamic::Pppp
            | Dynamic::Ppp
            | Dynamic::Pp
            | Dynamic::P
            | Dynamic::Mp
            | Dynamic::Mf
            | Dynamic::F
            | Dynamic::Ff
            | Dynamic::Fff
            | Dynamic::Ffff),
        ) if dynamics.next().is_none() && children.next().is_none() => WedgeLevel::Named(d),
        _ => WedgeLevel::Ambiguous,
    }
}

fn read_wedges(
    node: Xml<'_>,
    m_idx: usize,
    at: Time,
    part: &mut Part,
    warnings: &mut Warnings,
    location: &str,
) -> Result<bool> {
    let mut wedges = node
        .children()
        .filter(|n| n.has_tag_name("direction-type"))
        .flat_map(|n| n.children().filter(|n| n.has_tag_name("wedge")))
        .peekable();
    if wedges.peek().is_none() {
        return Ok(false);
    }
    let mut voices = node.children().filter(|n| n.has_tag_name("voice"));
    let voice = voices.next().map(|n| n.text().unwrap_or("").trim());
    if voices.next().is_some() || voice == Some("") {
        return Err("Expected one nonempty hairpin voice or no voice".into());
    }
    let staff = value(node, "staff")
        .unwrap_or("1")
        .parse::<u32>()
        .ok()
        .filter(|&staff| staff > 0)
        .ok_or("Invalid hairpin staff")?;
    let level = wedge_level(node);
    if level != WedgeLevel::Unmarked {
        let mut group = wedges.clone();
        let first = group.next().expect("at least one wedge");
        if let Some(second) = group.next() {
            let turn = first.attribute("type") == Some("stop")
                && matches!(second.attribute("type"), Some("crescendo" | "diminuendo"))
                && first.attribute("number").unwrap_or("1")
                    == second.attribute("number").unwrap_or("1")
                && group.next().is_none();
            if !turn {
                warn(
                    warnings,
                    "Ambiguous dynamics shared by multiple wedges omitted",
                    location,
                );
                return Ok(true);
            }
        }
    }
    for wedge in wedges {
        let edge = match wedge.attribute("type") {
            Some("crescendo") => WedgeEdge::Start("crescendo"),
            Some("diminuendo") => WedgeEdge::Start("diminuendo"),
            Some("continue") => WedgeEdge::Continue,
            Some("stop") => WedgeEdge::Stop,
            _ => {
                warn(warnings, "Unsupported hairpin direction omitted", location);
                continue;
            }
        };
        part.raw_wedges.push(RawWedge {
            m_idx,
            offset: at,
            staff,
            voice: voice.map(str::to_owned),
            number: wedge.attribute("number").unwrap_or("1").to_owned(),
            edge,
            level,
            location: location.to_owned(),
        });
    }
    Ok(true)
}

#[allow(clippy::too_many_arguments)]
fn read_direction<'a>(
    node: Xml<'a>,
    m_idx: usize,
    at: Time,
    meta: &mut MeasureMeta,
    part: &mut Part,
    open_ramp: &mut Option<(&'a str, f64)>,
    warnings: &mut Warnings,
    location: &str,
) -> Result<()> {
    let grouped_wedge = read_wedges(node, m_idx, at, part, warnings, location)?;
    let raw_global = &mut part.raw_global;
    let dynamics = &mut part.raw_dynamics;
    let pedals = &mut part.raw_pedals;
    let previous = *open_ramp;
    let mut consumed = Vec::new();
    if let Some((kind, argument)) = tempo_ramp_edge(node, open_ramp, &mut consumed) {
        raw_global.push(RawGlobalChange {
            m_idx,
            offset: at,
            kind: kind.into(),
            argument,
            location: location.to_owned(),
        });
    }
    // A stop's playback target is already carried by the curve, but a different
    // sound tempo is an explicit change and must survive even at the final barline.
    let implicit_end = previous.filter(|_| open_ramp.is_none()).map(|(_, bpm)| bpm);
    let has_sound_tempo = child(node, "sound")
        .map(|sound| {
            let tempo = sound_tempo(sound);
            let explicit = tempo.filter(|bpm| Some(*bpm) != implicit_end);
            read_sound(sound, explicit, m_idx, at, meta, raw_global, location);
            explicit.is_some()
        })
        .unwrap_or(false);
    for direction in node
        .children()
        .filter(|node| node.has_tag_name("direction-type"))
        .flat_map(|node| node.children().filter(Node::is_element))
        .filter(|node| !consumed.contains(node))
    {
        let name = direction.tag_name().name();
        match name {
            "rehearsal" => {
                if let Some(label) = direction
                    .text()
                    .map(str::trim)
                    .filter(|label| !label.is_empty())
                {
                    raw_global.push(RawGlobalChange {
                        m_idx,
                        offset: at,
                        kind: format!("rehearsal {}", quote(label)),
                        argument: String::new(),
                        location: location.to_owned(),
                    });
                }
            }
            "metronome" if has_sound_tempo => {}
            "metronome" => {
                if let Some(bpm) = metronome_tempo(direction) {
                    raw_global.push(RawGlobalChange {
                        m_idx,
                        offset: at,
                        kind: "tempo".into(),
                        argument: bpm.to_string(),
                        location: location.to_owned(),
                    });
                } else {
                    warn(warnings, "Unsupported metronome mark", location);
                }
            }
            "segno" => {
                let id = direction.attribute("id").unwrap_or("").trim().to_owned();
                meta.segno.get_or_insert(id);
            }
            "coda" => {
                let id = direction.attribute("id").unwrap_or("").trim().to_owned();
                meta.coda.get_or_insert(id);
            }
            "pedal" => {
                if let Some(kind @ ("start" | "stop" | "change" | "continue")) =
                    direction.attribute("type")
                {
                    let staff = value(node, "staff")
                        .unwrap_or("1")
                        .parse::<u32>()
                        .ok()
                        .filter(|&staff| staff > 0)
                        .ok_or("Invalid pedal staff")?;
                    pedals.push(RawPedal {
                        m_idx,
                        offset: at,
                        staff,
                        voice: value(node, "voice").map(str::to_owned),
                        kind: kind.to_owned(),
                    });
                } else {
                    warn(warnings, "Unsupported pedal direction", location);
                }
            }
            "words"
                if matches!(
                    direction.text().map(str::trim),
                    Some("pizz." | "pizzicato" | "arco")
                ) =>
            {
                let name = if direction.text().map(str::trim) == Some("arco") {
                    "arco"
                } else {
                    "pizzicato"
                };
                dynamics.push(RawDynamic {
                    m_idx,
                    offset: at,
                    staff: value(node, "staff").map(str::to_owned),
                    voice: value(node, "voice").map(str::to_owned),
                    name: name.to_owned(),
                    location: location.to_owned(),
                });
            }
            "words"
                if direction.text().is_some_and(|raw| {
                    let lower = raw.trim().to_ascii_lowercase();
                    match lower.as_str() {
                        "fine" => {
                            meta.fine = true;
                            true
                        }
                        "d.c." | "da capo" | "dc" | "d.c. al fine" | "da capo al fine"
                        | "d.c. al coda" | "da capo al coda" => {
                            meta.dacapo = true;
                            true
                        }
                        "d.s." | "dal segno" | "ds" | "d.s. al fine" | "dal segno al fine"
                        | "d.s. al coda" | "dal segno al coda" => {
                            meta.dalsegno.get_or_insert_with(String::new);
                            true
                        }
                        "to coda" | "al coda" => {
                            meta.tocoda.get_or_insert_with(String::new);
                            true
                        }
                        _ => false,
                    }
                }) => {}
            "wedge" => {}
            "dynamics" if grouped_wedge => {}
            "dynamics" => {
                let mut marks = direction.children().filter(Node::is_element);
                let name = marks.next().map(|mark| {
                    let tag = mark.tag_name().name();
                    if tag == "other-dynamics" {
                        mark.text().map(str::trim).unwrap_or(tag)
                    } else {
                        tag
                    }
                });
                if let (Some(name), None) = (name, marks.next()) {
                    if Dynamic::from_str(name).is_ok() {
                        dynamics.push(RawDynamic {
                            m_idx,
                            offset: at,
                            staff: value(node, "staff").map(str::to_owned),
                            voice: value(node, "voice").map(str::to_owned),
                            name: name.to_owned(),
                            location: location.to_owned(),
                        });
                        continue;
                    }
                }
                warn(warnings, "Unsupported dynamic direction", location);
            }
            _ => warn(
                warnings,
                &format!("Unsupported direction <{name}>"),
                location,
            ),
        }
    }
    Ok(())
}

fn source_time(time: Time) -> String {
    if time.denominator == 1 {
        time.numerator.to_string()
    } else {
        source_offset(time)
    }
}

fn source_offset(time: Time) -> String {
    if time > Time::new(4, 1) || time.denominator > 128 {
        format!("duration({}, {})", time.numerator, time.denominator)
    } else {
        format!("{}/{}", time.numerator, time.denominator)
    }
}

fn event_line(events: &mut Vec<String>, mut duration: Time, body: &str) -> Result<()> {
    if body == "~" {
        if duration.denominator > 128 {
            events.push(format!("rest_for({})", source_offset(duration)));
            return Ok(());
        }
        while duration > Time::new(4, 1) {
            events.push("4/1 ~".into());
            duration = limited(duration - Time::new(4, 1))?;
        }
    }
    if duration != ZERO {
        if duration.denominator > 128 || duration > Time::new(4, 1) {
            return Err(format!(
                "Carmen cannot write the exact duration {duration} for {body}"
            ));
        }
        events.push(format!(
            "{}/{} {body}",
            duration.numerator, duration.denominator
        ));
    }
    Ok(())
}

fn pair_wedges(
    part: &mut Part,
    bar_sequence: &[usize],
    slot_starts: &[Time],
    end: Time,
    warnings: &mut Warnings,
) -> Result<BTreeMap<u32, VoiceWedges>> {
    debug_assert_eq!(slot_starts.len(), bar_sequence.len() + 1);
    let mut marks = Vec::new();
    for (slot, &measure) in bar_sequence.iter().enumerate() {
        let first = part.raw_wedges.partition_point(|w| w.m_idx < measure);
        for w in part.raw_wedges[first..]
            .iter()
            .take_while(|w| w.m_idx == measure)
        {
            if marks.len() >= 1_000_000 {
                return Err(format!(
                    "{}: too many unfolded hairpin directions",
                    part.name
                ));
            }
            marks.push((limited(slot_starts[slot] + w.offset)?, w));
        }
    }
    marks.sort_by_key(|(at, w)| (*at, w.edge != WedgeEdge::Stop));
    let mut open = BTreeMap::new();
    let mut ends = BTreeMap::new();
    let mut scoped = BTreeMap::<u32, VoiceWedges>::new();
    for (at, w) in marks {
        let key = (w.staff, w.number.as_str());
        let voice = w.voice.as_deref();
        if let WedgeEdge::Start(kind) = w.edge {
            if open.remove(&key).is_some() {
                warn(
                    warnings,
                    "Ambiguous hairpins with the same number omitted",
                    &w.location,
                );
                continue;
            }
            open.insert(key, (at, kind, voice, w.location.as_str(), w.level));
            continue;
        }
        let Some((start, kind, target, location, opening)) = open.remove(&key) else {
            warn(
                warnings,
                "Hairpin stop or continuation without a matching start omitted",
                &w.location,
            );
            continue;
        };
        if let (Some(from), Some(to)) = (target, voice) {
            if from != to {
                warn(
                    warnings,
                    "Hairpin with conflicting voice targets omitted",
                    &format!("{}, staff {}, voices {from} and {to}", w.location, w.staff),
                );
                continue;
            }
        }
        let target = target.or(voice);
        if w.edge == WedgeEdge::Continue {
            let opening = if w.level == WedgeLevel::Unmarked {
                opening
            } else {
                WedgeLevel::Ambiguous
            };
            open.insert(key, (start, kind, target, location, opening));
            continue;
        }
        let Some(voices) = part.staves.get(&w.staff) else {
            warn(
                warnings,
                "Hairpin targeting a missing staff omitted",
                location,
            );
            continue;
        };
        if start >= at || at > end || ends.get(&w.staff).is_some_and(|&until| until > start) {
            warn(
                warnings,
                "Overlapping or out-of-range hairpin omitted",
                &format!("{location}, staff {}, {start} to {at} whole notes", w.staff),
            );
            continue;
        }
        let levels = match (opening, w.level) {
            (WedgeLevel::Unmarked, WedgeLevel::Unmarked) => None,
            (WedgeLevel::Named(from), WedgeLevel::Named(to))
                if from != to
                    && (from.to_velocity() < to.to_velocity()) == (kind == "crescendo") =>
            {
                Some((from, to))
            }
            _ => {
                let reason = match (opening, w.level) {
                    (WedgeLevel::Ambiguous, _) | (_, WedgeLevel::Ambiguous) => {
                        "Hairpin with ambiguous or transient boundary dynamics omitted"
                    }
                    (WedgeLevel::Unmarked, _) | (_, WedgeLevel::Unmarked) => {
                        "Hairpin with incomplete grouped dynamics omitted"
                    }
                    _ => "Hairpin with contradictory endpoint levels omitted",
                };
                warn(
                    warnings,
                    reason,
                    &format!("{location}, staff {}, {start} to {at} whole notes", w.staff),
                );
                continue;
            }
        };
        let target = match (target, levels) {
            (None, Some(_)) if voices.len() == 1 => voices.keys().next().map(String::as_str),
            (None, Some(_)) => {
                warn(
                    warnings,
                    "Named hairpin without a unique written voice omitted",
                    location,
                );
                continue;
            }
            _ => target,
        };
        if let Some(voice) = target {
            if !voices.contains_key(voice) {
                warn(
                    warnings,
                    "Hairpin targeting a missing voice omitted",
                    &format!("{location}, staff {}, voice '{voice}'", w.staff),
                );
                continue;
            }
            if voices.len() > 1 || levels.is_some() {
                scoped
                    .entry(w.staff)
                    .or_default()
                    .entry(voice.to_owned())
                    .or_default()
                    .insert(
                        start,
                        VoiceWedge {
                            end: at,
                            kind,
                            levels,
                        },
                    );
                ends.insert(w.staff, at);
                continue;
            }
            warn(
                warnings,
                "Voice hairpin on a single-voice staff imported as a staff hairpin",
                location,
            );
        }
        ends.insert(w.staff, at);
        let pin = format!(
            "hairpin ({}, {}, \"{kind}\")",
            source_time(start),
            source_time(at)
        );
        part.changes
            .entry(w.staff)
            .or_default()
            .insert((ZERO, pin), String::new());
    }
    for (_, _, _, location, _) in open.into_values() {
        warn(
            warnings,
            "Hairpin start without a matching stop omitted",
            location,
        );
    }
    Ok(scoped)
}

fn voice_boundary(events: &[Event], at: Time, preserve_ties: bool) -> bool {
    let index = events.partition_point(|event| event.start < at);
    let crosses_event = index > 0
        && at < events[index - 1].end
        && (!events[index - 1].pitches.is_empty() || !events[index - 1].markings.is_empty());
    let interrupts_tie = preserve_ties
        && events
            .get(index)
            .is_some_and(|event| event.start == at && event.ties.iter().any(|tie| tie.stop));
    !crosses_event && !interrupts_tie
}

fn change_fits(voices: &Staff, at: Time, preserve_ties: bool) -> bool {
    voices
        .values()
        .all(|events| voice_boundary(events, at, preserve_ties))
}

fn target_conflict(events: &[Event], from: Time, pin: &VoiceWedge) -> Option<&'static str> {
    let (opening, _) = pin.levels?;
    let first = events.partition_point(|event| event.start < from);
    let last = events.partition_point(|event| event.start < pin.end);
    debug_assert!(first <= last && last <= events.len());
    let tied = |event: &Event| event.markings.iter().any(|m| m == "tie");
    if first > 0 && events[first - 1].end == from && tied(&events[first - 1])
        || last > first && events[last - 1].end == pin.end && tied(&events[last - 1])
    {
        return Some("Named hairpin cutting through a tie omitted");
    }
    let phrase = &events[first..last];
    if !phrase.iter().any(|event| !event.pitches.is_empty()) {
        return Some("Named hairpin without a sounding note omitted");
    }
    for event in phrase {
        for mark in &event.markings {
            if Dynamic::from_str(mark).is_ok_and(|d| event.start != from || d != opening) {
                return Some("Named hairpin conflicting with an internal dynamic omitted");
            }
            if matches!(
                Attribute::from_str(mark),
                Ok(Attribute::Accent
                    | Attribute::Marcato
                    | Attribute::Harmonic
                    | Attribute::ConSord
                    | Attribute::Muted)
            ) {
                return Some("Named hairpin conflicting with a velocity articulation omitted");
            }
        }
    }
    None
}

fn write_lane(
    lane: &mut Vec<String>,
    events: &[Event],
    index: &mut usize,
    span: std::ops::Range<Time>,
    location: &str,
) -> Result<()> {
    debug_assert!(span.start <= span.end && *index <= events.len());
    let mut cursor = span.start;
    while let Some(event) = events.get(*index).filter(|event| event.start < span.end) {
        *index += 1;
        if event.pitches.is_empty() && event.markings.is_empty() {
            continue;
        }
        if event.start < cursor {
            return Err(format!(
                "{location}: overlapping events in one voice at {}",
                event.start
            ));
        }
        event_line(lane, limited(event.start - cursor)?, "~")?;
        let mut body = match event.pitches.as_slice() {
            [] => "~".into(),
            [pitch] => pitch.clone(),
            chord => format!("({})", chord.join(", ")),
        };
        for marking in &event.markings {
            write!(body, " {marking}").unwrap();
        }
        event_line(lane, limited(event.end - event.start)?, &body)?;
        if let Some(line) = lane.last_mut() {
            for (length, pitch, slashed) in &event.graces {
                *line = format!("with_grace({line}, {length} {pitch}, slashed = {slashed})");
            }
        }
        cursor = event.end;
    }
    if cursor > span.end {
        return Err(format!(
            "{location}: a marked rest crosses a context change"
        ));
    }
    debug_assert!(*index <= events.len() && cursor <= span.end);
    event_line(lane, limited(span.end - cursor)?, "~")
}

fn write_staff(
    out: &mut String,
    voices: &mut Staff,
    changes: Changes,
    wedges: VoiceWedges,
    end: Time,
    warnings: &mut Warnings,
    location: &str,
) -> Result<()> {
    let change_times: BTreeSet<_> = changes.keys().map(|(at, _)| *at).collect();
    for (voice, events) in voices.iter_mut() {
        if let Some(pins) = wedges.get(voice) {
            let mut edges = change_times.clone();
            edges.extend(pins.iter().flat_map(|(&start, pin)| [start, pin.end]));
            join_tied_notes(events, &edges, warnings, location);
        } else {
            join_tied_notes(events, &change_times, warnings, location);
        }
    }
    let mut boundaries = BTreeMap::<Time, Vec<String>>::new();
    boundaries.entry(ZERO).or_default();
    for ((at, name), argument) in changes {
        if at >= end
            || voices.values().any(|events| {
                let i = events.partition_point(|event| event.start < at);
                i > 0 && at < events[i - 1].end && !events[i - 1].pitches.is_empty()
            })
        {
            warn(
                warnings,
                &format!("Setting @{name} inside a held note or beyond the music"),
                location,
            );
            continue;
        }
        let command = if argument.is_empty() {
            format!("@{name};")
        } else {
            format!("@{name} {argument};")
        };
        boundaries.entry(at).or_default().push(command);
    }
    let mut boundaries = boundaries.into_iter().chain([(end, Vec::new())]).peekable();
    let mut cursors = vec![0; voices.len()];
    let mut ordered: Vec<_> = voices.iter().collect();
    ordered.sort_by_key(|(id, _)| id.parse::<u32>().unwrap_or(u32::MAX));
    while let Some((start, commands)) = boundaries.next() {
        let Some((finish, _)) = boundaries.peek() else {
            break;
        };
        for command in commands {
            writeln!(out, "      {command}").unwrap();
        }
        let mut lines = Vec::new();
        for (&(voice, events), index) in ordered.iter().zip(&mut cursors) {
            let mut lane = Vec::new();
            let mut cursor = start;
            if let Some(pins) = wedges.get(voice) {
                for (&from, pin) in pins.range(start..*finish) {
                    let reason = if pin.end > *finish {
                        Some("Voice hairpin crossing a staff context change omitted")
                    } else if !voice_boundary(events, from, false)
                        || !voice_boundary(events, pin.end, false)
                    {
                        Some("Voice hairpin with an edge inside a held note or marked rest omitted")
                    } else {
                        target_conflict(events, from, pin)
                    };
                    if let Some(reason) = reason {
                        warn(
                            warnings,
                            reason,
                            &format!(
                                "{location}, voice {voice}, {from} to {} whole notes",
                                pin.end
                            ),
                        );
                        continue;
                    }
                    write_lane(&mut lane, events, index, cursor..from, location)?;
                    let mut phrase = Vec::new();
                    write_lane(&mut phrase, events, index, from..pin.end, location)?;
                    debug_assert!(!phrase.is_empty());
                    let phrase = phrase.join(", ");
                    lane.push(if let Some((opening, closing)) = pin.levels {
                        let opening = format!("{opening:?}").to_ascii_lowercase();
                        let closing = format!("{closing:?}").to_ascii_lowercase();
                        format!("{}([{phrase}], \"{opening}\", \"{closing}\")", pin.kind)
                    } else {
                        format!("hairpin([{phrase}], \"{}\")", pin.kind)
                    });
                    cursor = pin.end;
                }
            }
            write_lane(&mut lane, events, index, cursor..*finish, location)?;
            lines.push(lane);
        }
        if lines.len() == 1 {
            for event in &lines[0] {
                writeln!(out, "      {event};").unwrap();
            }
        } else {
            out.push_str("      (\n");
            for lane in lines {
                writeln!(out, "        [{}],", lane.join(", ")).unwrap();
            }
            out.push_str("      );\n");
        }
    }
    Ok(())
}

/// Read a plain MusicXML score or the primary score declared by a compressed MusicXML container.
pub fn import_musicxml_file(path: &Path) -> Result<MusicXmlImport> {
    let file = File::open(path).map_err(|error| error.to_string())?;
    let mut input = BufReader::new(file);
    let compressed = input
        .fill_buf()
        .map_err(|error| error.to_string())?
        .starts_with(b"PK\x03\x04")
        || path
            .extension()
            .is_some_and(|extension| extension.eq_ignore_ascii_case("mxl"));
    if !compressed {
        return import_musicxml(&bounded_xml(input, MAX_XML_BYTES)?);
    }
    if input
        .get_ref()
        .metadata()
        .map_err(|error| error.to_string())?
        .len()
        > 64 * 1024 * 1024
    {
        return Err("The compressed MusicXML file exceeds the 64 MiB import limit".into());
    }
    let mut archive =
        zip::ZipArchive::new(input).map_err(|error| format!("MusicXML ZIP: {error}"))?;
    let contents = archive
        .by_name("META-INF/container.xml")
        .map_err(|error| format!("MusicXML container: {error}"))?;
    let manifest = bounded_xml(contents, 64 * 1024)?;
    let document = Document::parse_with_options(
        &manifest,
        ParsingOptions {
            allow_dtd: true,
            nodes_limit: 1024,
            ..Default::default()
        },
    )
    .map_err(|error| format!("MusicXML container: {error}"))?;
    let root = document.root_element();
    let score_path = root
        .has_tag_name("container")
        .then(|| child(root, "rootfiles"))
        .flatten()
        .and_then(|files| child(files, "rootfile"))
        .and_then(|entry| entry.attribute("full-path"))
        .filter(|name| {
            name.split('/').all(|part| !matches!(part, "" | "." | ".."))
                && !name.contains(['\\', ':'])
        })
        .ok_or("MusicXML container has no valid primary score path")?;
    let score = archive
        .by_name(score_path)
        .map_err(|error| format!("MusicXML score {score_path}: {error}"))?;
    import_musicxml(&bounded_xml(score, MAX_XML_BYTES)?)
}

fn bounded_xml(input: impl Read, maximum: u64) -> Result<String> {
    let mut xml = String::new();
    input
        .take(maximum + 1)
        .read_to_string(&mut xml)
        .map_err(|error| format!("Could not read UTF-8 MusicXML: {error}"))?;
    if xml.len() as u64 > maximum {
        return Err("MusicXML document exceeds the import size limit".into());
    }
    Ok(xml)
}

struct EndingSpan {
    start: usize,
    end: usize,
    passes: Vec<u8>,
}

fn free_meter_spans_from_global(global: &Changes, end: Time) -> Vec<std::ops::Range<Time>> {
    let mut events = BTreeMap::new();
    for ((at, kind), arg) in global {
        if kind == "time_signature" {
            events.insert(*at, arg == "\"free\"");
        }
    }
    let mut spans = Vec::new();
    let mut active_start = None;
    for (at, is_free) in events {
        if at >= end {
            break;
        }
        match (active_start, is_free) {
            (None, true) => active_start = Some(at),
            (Some(start), false) => {
                if at > start {
                    spans.push(start..at);
                }
                active_start = None;
            }
            _ => {}
        }
    }
    if let Some(start) = active_start {
        if end > start {
            spans.push(start..end);
        }
    }
    spans
}

fn pair_endings(raw_endings: &BTreeSet<RawEnding>) -> (Vec<EndingSpan>, bool) {
    let mut list: Vec<_> = raw_endings.iter().cloned().collect();
    list.sort_by_key(|e| {
        (
            e.boundary,
            e.kind != EndingKind::Stop && e.kind != EndingKind::Discontinue,
        )
    });
    let mut spans = Vec::new();
    let mut open: Option<(usize, Vec<u8>)> = None;
    let mut malformed = false;
    for item in list {
        match item.kind {
            EndingKind::Start => {
                if open.replace((item.boundary, item.numbers)).is_some() {
                    malformed = true;
                }
            }
            EndingKind::Stop | EndingKind::Discontinue => {
                if let Some((start, nums)) = open.take() {
                    if nums == item.numbers && start < item.boundary {
                        spans.push(EndingSpan {
                            start,
                            end: item.boundary,
                            passes: nums,
                        });
                    } else {
                        malformed = true;
                    }
                } else {
                    malformed = true;
                }
            }
        }
    }
    if open.is_some() {
        malformed = true;
    }
    (spans, malformed)
}

fn unfold_measures(
    num_bars: usize,
    forward_at: &[bool],
    backward_at: &[Option<u8>],
    ending_spans: &[EndingSpan],
    nav: &[MeasureMeta],
) -> Result<Vec<usize>> {
    struct Frame {
        start: usize,
        pass: u8,
    }
    let mut unfolded = Vec::new();
    let mut stack: Vec<Frame> = Vec::new();
    let mut repeat_origin = 0usize;
    let mut b = 0usize;
    let mut jumped = false;
    let mut steps = 0usize;
    let mut tocoda_taken = false;

    let find_segno = |id: &str| -> Option<usize> {
        if !id.is_empty() {
            if let Some(pos) = nav.iter().position(|m| m.segno.as_deref() == Some(id)) {
                return Some(pos);
            }
        }
        nav.iter().position(|m| m.segno.is_some())
    };
    let find_coda = |id: &str| -> Option<usize> {
        if !id.is_empty() {
            if let Some(pos) = nav.iter().position(|m| m.coda.as_deref() == Some(id)) {
                return Some(pos);
            }
        }
        nav.iter().position(|m| m.coda.is_some())
    };

    while b < num_bars {
        steps += 1;
        if steps > 40_000 || unfolded.len() >= 10_000 {
            return Err("Unfolded repeat navigation exceeds the 10,000-bar limit".into());
        }
        if !jumped && forward_at[b] && stack.last().is_none_or(|f| f.start != b) {
            stack.push(Frame { start: b, pass: 1 });
        }
        if !jumped {
            let current_pass = stack.last().map_or(1, |f| f.pass);
            if let Some(ending) = ending_spans.iter().find(|e| e.start == b) {
                if !ending.passes.contains(&current_pass) {
                    b = ending.end;
                    if !ending_spans.iter().any(|e| e.start == b) {
                        stack.pop();
                        repeat_origin = b;
                    }
                    continue;
                }
            }
        }

        unfolded.push(b);

        if jumped {
            if nav[b].fine {
                break;
            }
            if !tocoda_taken {
                if let Some(coda_id) = &nav[b].tocoda {
                    if let Some(coda_bar) = find_coda(coda_id) {
                        tocoda_taken = true;
                        b = coda_bar;
                        continue;
                    }
                }
            }
            b += 1;
            continue;
        }

        let boundary = b + 1;
        let mut jumped_repeat = false;
        if let Some(plays) = backward_at[boundary] {
            let ending_at_boundary = ending_spans.iter().find(|e| e.end == boundary);
            if stack.is_empty() {
                let can_repeat = if let Some(e) = ending_at_boundary {
                    e.passes.contains(&1)
                } else {
                    1 < plays
                };
                if can_repeat {
                    stack.push(Frame {
                        start: repeat_origin,
                        pass: 2,
                    });
                    b = repeat_origin;
                    jumped_repeat = true;
                } else {
                    repeat_origin = boundary;
                }
            } else if let Some(frame) = stack.last_mut() {
                let can_repeat = if let Some(e) = ending_at_boundary {
                    e.passes.contains(&frame.pass)
                } else {
                    frame.pass < plays
                };
                if can_repeat {
                    frame.pass += 1;
                    b = frame.start;
                    jumped_repeat = true;
                } else {
                    stack.pop();
                    if stack.is_empty() {
                        repeat_origin = boundary;
                    }
                }
            }
        } else if ending_spans.iter().any(|e| e.end == boundary) {
            stack.pop();
            if stack.is_empty() {
                repeat_origin = boundary;
            }
        }
        if jumped_repeat {
            continue;
        }

        if nav[b].dacapo {
            jumped = true;
            stack.clear();
            b = 0;
            continue;
        }
        if let Some(ds_id) = &nav[b].dalsegno {
            if let Some(segno_bar) = find_segno(ds_id) {
                jumped = true;
                stack.clear();
                b = segno_bar;
                continue;
            }
        }

        b = boundary;
    }
    Ok(unfolded)
}

fn attach_pedal(
    staves: &mut BTreeMap<u32, Staff>,
    midi_events: &mut Vec<(Time, String)>,
    at: Time,
    staff: u32,
    voice: Option<&str>,
    marking: &str,
    by_end: bool,
) {
    let mut try_attach = |allow_rest: bool| -> bool {
        let Some(voices) = staves.get_mut(&staff) else {
            return false;
        };
        for (v_name, events) in voices.iter_mut() {
            if voice.is_some_and(|target| target != v_name.as_str()) {
                continue;
            }
            let found = if by_end {
                events.iter_mut().find(|e| {
                    let dur = e.end - e.start;
                    at > ZERO
                        && e.end == at
                        && (!e.pitches.is_empty()
                            || (allow_rest && dur <= Time::new(4, 1) && dur.denominator <= 128))
                })
            } else {
                let idx = events.partition_point(|e| e.start < at);
                events.get_mut(idx).filter(|e| {
                    let dur = e.end - e.start;
                    e.start == at
                        && (!e.pitches.is_empty()
                            || (allow_rest && dur <= Time::new(4, 1) && dur.denominator <= 128))
                })
            };
            if let Some(event) = found {
                if !event.markings.iter().any(|m| m == marking) {
                    event.markings.push(marking.to_owned());
                }
                return true;
            }
        }
        false
    };
    if !try_attach(false) && !try_attach(true) {
        let value = if marking == "pedal_down" { 127 } else { 0 };
        midi_events.push((at, format!("\"cc\", 64, {value}")));
    }
}

/// Import a plain UTF-8 score-partwise MusicXML document as editable Carmen source.
///
/// # Errors
/// Reports malformed XML, unsupported timing or pitches, and invalid part data.
pub fn import_musicxml(xml: &str) -> Result<MusicXmlImport> {
    if xml.len() as u64 > MAX_XML_BYTES {
        return Err("MusicXML exceeds the 32 MiB import limit".into());
    }
    let document = Document::parse_with_options(
        xml,
        ParsingOptions {
            allow_dtd: true,
            nodes_limit: 2_000_000,
            ..Default::default()
        },
    )
    .map_err(|error| format!("MusicXML: {error}"))?;
    let score = document.root_element();
    if !score.has_tag_name("score-partwise") {
        return Err("Use a score-partwise MusicXML document".into());
    }
    let definitions = child(score, "part-list")
        .ok_or("MusicXML has no part list")?
        .children()
        .filter_map(|part| part.attribute("id").map(|id| (id, part)))
        .collect::<BTreeMap<_, _>>();
    let title = value(score, "movement-title")
        .or_else(|| child(score, "work").and_then(|work| value(work, "work-title")))
        .unwrap_or("Imported Score");
    let composer = child(score, "identification")
        .and_then(|id| {
            id.children().find(|node| {
                node.has_tag_name("creator") && node.attribute("type") == Some("composer")
            })
        })
        .and_then(|node| node.text());
    let mut source = format!("score {} {{\n", quote(title));
    if let Some(composer) = composer {
        writeln!(source, "  @composer {};", quote(composer)).unwrap();
    }
    source.push_str("  timeline {\n");
    let mut warnings = Warnings::new();
    let mut parts = Vec::new();
    for node in score.children().filter(|node| node.has_tag_name("part")) {
        let definition = node
            .attribute("id")
            .and_then(|id| definitions.get(id).copied())
            .ok_or("MusicXML part is missing its named part-list entry")?;
        let name = value(definition, "part-name")
            .ok_or("MusicXML part is missing its named part-list entry")?;
        let mut part = read_part(node, name, &mut warnings)?;
        part.midi_program = read_midi_program(definition, &mut warnings, name);
        parts.push(part);
    }
    if parts.is_empty() {
        return Err("MusicXML has no timed music".into());
    }

    // Stage 2: Align measures across parts and pad minor length/count mismatches.
    let num_bars = parts.iter().map(|p| p.measures.len()).max().unwrap_or(0);
    let mut aligned_lens = vec![ZERO; num_bars];
    for (i, slot) in aligned_lens.iter_mut().enumerate() {
        *slot = parts
            .iter()
            .filter_map(|p| p.measures.get(i).map(|m| m.length))
            .max()
            .unwrap_or(ZERO);
    }
    let first_name = parts[0].name.clone();
    let first_bar_count = parts[0].measures.len();
    for (p_idx, part) in parts.iter_mut().enumerate() {
        for (i, &aligned_len) in aligned_lens.iter().enumerate().take(part.measures.len()) {
            let diff = aligned_len - part.measures[i].length;
            if diff > Time::new(1, 1) {
                return Err(format!(
                    "{}: measure {} does not align with {}. Check for missing rests or an irregular bar.",
                    part.name,
                    i + 1,
                    first_name
                ));
            }
            if diff > ZERO {
                part.measures[i].length = aligned_len;
                warn(
                    &mut warnings,
                    "Minor measure-length mismatch between parts padded with silence",
                    &part.name,
                );
            }
        }
        if p_idx > 0 && part.measures.len() != first_bar_count {
            warn(
                &mut warnings,
                "Measure count difference between parts padded with silence",
                &part.name,
            );
        }
        if part.measures.len() < num_bars {
            for &len in &aligned_lens[part.measures.len()..] {
                part.measures.push(MeasureMeta {
                    length: len,
                    ..Default::default()
                });
            }
        }
    }

    let mut written_starts = Vec::with_capacity(num_bars + 1);
    let mut acc = ZERO;
    written_starts.push(acc);
    for &len in &aligned_lens {
        acc = limited(acc + len)?;
        written_starts.push(acc);
    }
    let written_end = *written_starts.last().unwrap_or(&ZERO);
    if written_end == ZERO {
        return Err("MusicXML has no timed music".into());
    }

    let mut written_global = Changes::new();
    for part in &parts {
        for g in &part.raw_global {
            let at = limited(written_starts[g.m_idx] + g.offset)?;
            change(
                &mut written_global,
                at,
                &g.kind,
                g.argument.clone(),
                &g.location,
            )?;
        }
    }
    let written_free_spans = free_meter_spans_from_global(&written_global, written_end);

    // Stage 3: Inspect repeats, voltas, and D.S./D.C. navigation and unfold when needed.
    let mut forward_at = vec![false; num_bars + 1];
    let mut backward_at: Vec<Option<u8>> = vec![None; num_bars + 1];
    let mut raw_endings = BTreeSet::new();
    let mut nav: Vec<MeasureMeta> = (0..num_bars).map(|_| MeasureMeta::default()).collect();
    for part in &parts {
        for r in &part.raw_repeats {
            if r.forward {
                forward_at[r.boundary] = true;
            } else {
                backward_at[r.boundary] =
                    Some(backward_at[r.boundary].map_or(r.plays, |p| p.max(r.plays)));
            }
        }
        for e in &part.raw_endings {
            raw_endings.insert(e.clone());
        }
        for (i, m) in part.measures.iter().enumerate() {
            nav[i].dacapo |= m.dacapo;
            nav[i].fine |= m.fine;
            if nav[i].dalsegno.is_none() {
                nav[i].dalsegno.clone_from(&m.dalsegno);
            }
            if nav[i].segno.is_none() {
                nav[i].segno.clone_from(&m.segno);
            }
            if nav[i].coda.is_none() {
                nav[i].coda.clone_from(&m.coda);
            }
            if nav[i].tocoda.is_none() {
                nav[i].tocoda.clone_from(&m.tocoda);
            }
        }
    }

    let (ending_spans, malformed_ending_pairs) = pair_endings(&raw_endings);
    let mut simple_repeats = Vec::new();
    let mut repeat_stack: Vec<usize> = Vec::new();
    let mut repeat_origin = 0usize;
    let mut has_nested_repeat = false;
    let mut invalid_repeat_range = false;
    for b in 0..=num_bars {
        if forward_at[b] {
            if !repeat_stack.is_empty() {
                has_nested_repeat = true;
            }
            repeat_stack.push(b);
        }
        if let Some(plays) = backward_at[b] {
            let start = repeat_stack.pop().unwrap_or(repeat_origin);
            if start < b {
                simple_repeats.push((start, b, plays));
                if repeat_stack.is_empty() {
                    repeat_origin = b;
                }
            } else {
                invalid_repeat_range = true;
            }
        }
    }
    let unclosed_repeat_start = !repeat_stack.is_empty();

    let has_ds_dc = nav.iter().any(|m| m.dacapo || m.dalsegno.is_some());
    let has_multi_volta = ending_spans
        .iter()
        .any(|e| e.passes.len() > 1 || e.passes.iter().any(|&n| n > 2))
        || {
            let mut simple_volta_ok = ending_spans.len() % 2 == 0;
            for pair in ending_spans.chunks(2) {
                match pair {
                    [e1, e2]
                        if e1.passes == [1]
                            && e2.passes == [2]
                            && e1.end == e2.start
                            && simple_repeats.iter().any(|(head, tail, plays)| {
                                *head < e1.start && *tail == e1.end && *plays == 2
                            })
                            && !simple_repeats
                                .iter()
                                .any(|(head, _, _)| e1.end <= *head && *head < e2.end) => {}
                    _ => simple_volta_ok = false,
                }
            }
            !simple_volta_ok
        };
    let has_repeat_in_free = simple_repeats.iter().any(|&(s, e, _)| {
        let rep_start = written_starts[s];
        let rep_end = written_starts[e];
        written_free_spans
            .iter()
            .any(|free| rep_start < free.end && free.start < rep_end)
    });
    let has_malformed_repeats = malformed_ending_pairs
        || parts
            .iter()
            .any(|p| p.mid_measure_repeat || p.malformed_repeats);

    let (bar_sequence, emit_repeats) = if has_malformed_repeats && !has_ds_dc {
        if has_nested_repeat {
            warn(
                &mut warnings,
                "Nested repeat starts omitted from playback",
                &first_name,
            );
        }
        if invalid_repeat_range {
            warn(
                &mut warnings,
                "Invalid repeat range or play count omitted",
                &first_name,
            );
        }
        if unclosed_repeat_start {
            warn(
                &mut warnings,
                "Repeat start without an end omitted",
                &first_name,
            );
        }
        warn(
            &mut warnings,
            "Complex repeat navigation kept in written order",
            &first_name,
        );
        ((0..num_bars).collect::<Vec<_>>(), false)
    } else if has_nested_repeat || has_multi_volta || has_ds_dc || has_repeat_in_free {
        let unfolded = unfold_measures(num_bars, &forward_at, &backward_at, &ending_spans, &nav)?;
        warn(
            &mut warnings,
            "Expanded complex repeat or D.S./D.C. navigation into written bars",
            &first_name,
        );
        (unfolded, false)
    } else {
        if invalid_repeat_range {
            warn(
                &mut warnings,
                "Invalid repeat range or play count omitted",
                &first_name,
            );
        }
        if unclosed_repeat_start {
            warn(
                &mut warnings,
                "Repeat start without an end omitted",
                &first_name,
            );
        }
        ((0..num_bars).collect::<Vec<_>>(), true)
    };

    // Stage 4: Materialize timestamps along bar_sequence (before join_tied_notes!).
    let mut slot_starts = Vec::with_capacity(bar_sequence.len() + 1);
    let mut aligned_measures = Vec::with_capacity(bar_sequence.len());
    let mut cursor = ZERO;
    slot_starts.push(cursor);
    for &m_idx in &bar_sequence {
        cursor = limited(cursor + aligned_lens[m_idx])?;
        if cursor > Time::new(10_000, 1) {
            return Err(format!(
                "{first_name}: import exceeds the 10,000 whole-note duration limit"
            ));
        }
        aligned_measures.push(cursor);
        slot_starts.push(cursor);
    }
    let end = *slot_starts.last().unwrap_or(&ZERO);
    if end == ZERO {
        return Err("MusicXML has no timed music".into());
    }

    // Track written measure effective time signatures so unfolded non-sequential jumps restore meter.
    let mut written_bar_meter = Vec::with_capacity(num_bars);
    let mut cur_meter = "4/4".to_owned();
    for m_idx in 0..num_bars {
        let m_start = written_starts[m_idx];
        let m_end = written_starts[m_idx + 1];
        if let Some(arg) = written_global.get(&(m_start, "time_signature".into())) {
            cur_meter = arg.clone();
        }
        written_bar_meter.push(cur_meter.clone());
        for ((at, kind), arg) in written_global.range((
            std::ops::Bound::Excluded((m_start, String::new())),
            std::ops::Bound::Excluded((m_end, String::new())),
        )) {
            let _ = at;
            if kind == "time_signature" {
                cur_meter = arg.clone();
            }
        }
    }

    let mut global = Changes::new();
    let mut prev_unfolded_meter = "4/4".to_owned();
    for (slot_idx, &m_idx) in bar_sequence.iter().enumerate() {
        let slot_start = slot_starts[slot_idx];
        let has_start_meter = parts.iter().any(|part| {
            part.raw_global
                .iter()
                .any(|g| g.m_idx == m_idx && g.kind == "time_signature" && g.offset == ZERO)
        });
        let expected_meter = &written_bar_meter[m_idx];
        if slot_idx > 0 && !has_start_meter && expected_meter != &prev_unfolded_meter {
            change(
                &mut global,
                slot_start,
                "time_signature",
                expected_meter.clone(),
                &first_name,
            )?;
            prev_unfolded_meter = expected_meter.clone();
        }
        for part in &parts {
            for g in &part.raw_global {
                if g.m_idx == m_idx {
                    let at = limited(slot_start + g.offset)?;
                    change(&mut global, at, &g.kind, g.argument.clone(), &g.location)?;
                    if g.kind == "time_signature" {
                        prev_unfolded_meter = g.argument.clone();
                    }
                }
            }
        }
    }

    let free_spans = free_meter_spans_from_global(&global, end);
    let meter: BTreeMap<_, _> = global
        .iter()
        .filter(|((_, kind), _)| kind == "time_signature")
        .filter_map(|((at, _), value)| {
            if value == "\"free\"" {
                return None;
            }
            let time: Time = value.parse().ok()?;
            Some((*at, (time.numerator, time.denominator)))
        })
        .collect();
    let opening = aligned_lens[0];
    let (beats, unit) = meter.get(&ZERO).copied().unwrap_or((4, 4));
    // An implicit first bar can be cut short by a meter change, not an anacrusis.
    let changed_meter = global
        .get(&(opening, "time_signature".into()))
        .is_some_and(|next| {
            next != global
                .get(&(ZERO, "time_signature".into()))
                .map_or("4/4", String::as_str)
        });
    let pickup = (bar_sequence.first() == Some(&0)
        && num_bars > 1
        && opening > ZERO
        && opening < Time::new(beats, unit)
        && !free_spans.first().is_some_and(|s| s.start == ZERO)
        && parts.iter().any(|part| {
            let first = &part.measures[0];
            first.numbered_zero || (first.implicit && !changed_meter)
        }))
    .then_some(opening);
    if let Some(pickup) = pickup {
        writeln!(
            source,
            "    @pickup {}/{};",
            pickup.numerator, pickup.denominator
        )
        .unwrap();
    }
    let imported = measures(end, &meter, pickup, "MusicXML exceeds the 10,000-bar limit")
        .map_err(|error| error.to_string())?;
    let overlaps_free = |start: Time, stop: Time| -> bool {
        free_spans
            .iter()
            .any(|span| start < span.end && span.start < stop)
    };
    if free_spans.is_empty() {
        let matching = imported
            .iter()
            .zip(&aligned_measures)
            .take_while(|(bar, end)| bar.end == **end)
            .count();
        if matching < imported.len().max(aligned_measures.len()) {
            warn(
                &mut warnings,
                "Irregular measure boundaries will change in Carmen",
                &format!("{first_name}, measure at position {}", matching + 1),
            );
        }
    } else {
        let aligned_starts_ends = aligned_measures.iter().enumerate().map(|(i, &e)| {
            let s = if i == 0 {
                ZERO
            } else {
                aligned_measures[i - 1]
            };
            (s, e)
        });
        let mismatch = aligned_starts_ends.enumerate().find(|(_, (s, e))| {
            !overlaps_free(*s, *e) && !imported.iter().any(|bar| bar.start == *s && bar.end == *e)
        });
        if let Some((idx, _)) = mismatch {
            warn(
                &mut warnings,
                "Irregular measure boundaries will change in Carmen",
                &format!("{first_name}, measure at position {}", idx + 1),
            );
        }
    }

    if emit_repeats {
        let mut previous = ZERO;
        for (start_b, stop_b, plays) in simple_repeats {
            let start = written_starts[start_b];
            let stop = written_starts[stop_b];
            if start >= previous
                && imported.iter().any(|bar| bar.start == start)
                && imported.iter().any(|bar| bar.end == stop)
            {
                writeln!(
                    source,
                    "    @repeat ({}, {}, {plays});",
                    source_time(start),
                    source_time(stop)
                )
                .unwrap();
                for pair in ending_spans.chunks(2) {
                    if let [e1, e2] = pair {
                        if e1.end == stop_b {
                            writeln!(
                                source,
                                "    @volta ({}, {}, {});",
                                source_time(written_starts[e1.start]),
                                source_time(written_starts[e1.end]),
                                source_time(written_starts[e2.end])
                            )
                            .unwrap();
                        }
                    }
                }
                previous = stop;
            } else {
                warn(
                    &mut warnings,
                    "Conflicting or displaced repeat omitted",
                    &first_name,
                );
            }
        }
    }

    // Stage 5: Materialize part events, hairpins, pedals, dynamics, then join_tied_notes & write_staff.
    for part in &mut parts {
        for slot_idx in 0..bar_sequence.len() {
            let m_idx = bar_sequence[slot_idx];
            let slot_start = slot_starts[slot_idx];
            for ch in &part.raw_changes {
                if ch.m_idx == m_idx {
                    let at = limited(slot_start + ch.offset)?;
                    change(
                        part.changes.entry(ch.staff).or_default(),
                        at,
                        &ch.kind,
                        ch.argument.clone(),
                        &ch.location,
                    )?;
                }
            }
            for ev in &part.raw_events {
                if ev.m_idx == m_idx {
                    part.staves
                        .entry(ev.staff)
                        .or_default()
                        .entry(ev.voice.clone())
                        .or_default()
                        .push(Event {
                            start: limited(slot_start + ev.start)?,
                            end: limited(slot_start + ev.end)?,
                            pitches: ev.pitches.clone(),
                            ties: ev.ties.clone(),
                            markings: ev.markings.clone(),
                            measure: slot_idx + 1,
                            graces: ev.graces.clone(),
                        });
                }
            }
        }
        if part.staves.is_empty() {
            part.staves
                .entry(1)
                .or_default()
                .entry("1".into())
                .or_default();
        }
        for staff in part.staves.values_mut() {
            for events in staff.values_mut() {
                events.sort_by_key(|event| event.start);
            }
        }

        // Materialize and attach pedals along the unfolded timeline.
        for (slot_idx, &m_idx) in bar_sequence.iter().enumerate() {
            let slot_start = slot_starts[slot_idx];
            for p in &part.raw_pedals {
                if p.m_idx != m_idx {
                    continue;
                }
                let at = limited(slot_start + p.offset)?;
                match p.kind.as_str() {
                    "start" => attach_pedal(
                        &mut part.staves,
                        &mut part.midi_events,
                        at,
                        p.staff,
                        p.voice.as_deref(),
                        "pedal_down",
                        false,
                    ),
                    "stop" => attach_pedal(
                        &mut part.staves,
                        &mut part.midi_events,
                        at,
                        p.staff,
                        p.voice.as_deref(),
                        "pedal_up",
                        true,
                    ),
                    "change" => {
                        attach_pedal(
                            &mut part.staves,
                            &mut part.midi_events,
                            at,
                            p.staff,
                            p.voice.as_deref(),
                            "pedal_up",
                            true,
                        );
                        attach_pedal(
                            &mut part.staves,
                            &mut part.midi_events,
                            at,
                            p.staff,
                            p.voice.as_deref(),
                            "pedal_down",
                            false,
                        );
                    }
                    "continue" => {}
                    _ => {}
                }
            }
        }

        // Materialize and attach dynamics & playing techniques (supporting between-staff & tied notes).
        for (slot_idx, &m_idx) in bar_sequence.iter().enumerate() {
            let slot_start = slot_starts[slot_idx];
            for dynamic in &part.raw_dynamics {
                if dynamic.m_idx != m_idx {
                    continue;
                }
                let at = limited(slot_start + dynamic.offset)?;
                let technique = matches!(dynamic.name.as_str(), "pizzicato" | "arco");
                let compatible = |event: &Event| {
                    event.markings.iter().all(|mark| {
                        mark == &dynamic.name
                            || if technique {
                                !matches!(mark.as_str(), "pizzicato" | "arco")
                            } else {
                                Dynamic::from_str(mark).is_err()
                            }
                    })
                };

                let mut matched = 0usize;
                for (&staff_num, voices) in &mut part.staves {
                    if dynamic
                        .staff
                        .as_deref()
                        .is_some_and(|number| number.parse::<u32>() != Ok(staff_num))
                    {
                        continue;
                    }
                    for (voice_id, events) in voices {
                        if dynamic
                            .voice
                            .as_deref()
                            .is_some_and(|number| number != voice_id.as_str())
                        {
                            continue;
                        }
                        let idx = events.partition_point(|e| e.start < at);
                        if let Some(event) = events
                            .get_mut(idx)
                            .filter(|e| e.start == at && !e.pitches.is_empty() && compatible(e))
                        {
                            if !event.markings.iter().any(|m| m == &dynamic.name) {
                                event.markings.push(dynamic.name.clone());
                            }
                            matched += 1;
                        }
                    }
                }
                if matched == 0 {
                    for (&staff_num, voices) in &mut part.staves {
                        if dynamic
                            .staff
                            .as_deref()
                            .is_some_and(|number| number.parse::<u32>() != Ok(staff_num))
                        {
                            continue;
                        }
                        for (voice_id, events) in voices {
                            if dynamic
                                .voice
                                .as_deref()
                                .is_some_and(|number| number != voice_id.as_str())
                            {
                                continue;
                            }
                            let idx = events.partition_point(|e| e.start <= at);
                            if let Some(event) = events[idx..]
                                .iter_mut()
                                .find(|e| !e.pitches.is_empty() && compatible(e))
                            {
                                if !event.markings.iter().any(|m| m == &dynamic.name) {
                                    event.markings.push(dynamic.name.clone());
                                }
                                matched += 1;
                            }
                        }
                    }
                }
                if matched == 0 {
                    warn(
                        &mut warnings,
                        if technique {
                            "Playing technique has no unique compatible event at its onset"
                        } else {
                            "Dynamic direction has no unique compatible event at its onset"
                        },
                        &dynamic.location,
                    );
                }
            }
        }
    }

    for (slot, &m_idx) in bar_sequence.iter().enumerate() {
        let at = slot_starts[slot + 1];
        if let Some(style) = parts.iter().find_map(|part| part.measures[m_idx].barline) {
            if at > ZERO && (at != end || style != "|.") {
                writeln!(source, "    @barline (\"{style}\", {});", source_offset(at)).unwrap();
            }
        }
    }
    let mut open_ramp = None;
    for (key, argument) in global {
        let (at, kind) = (key.0, key.1.as_str());
        match kind {
            "tempo_ramp_start" => {
                open_ramp = Some((at, argument));
                continue;
            }
            "tempo_ramp_end" => {
                if let Some((start, args)) = open_ramp
                    .take()
                    .filter(|(start, _)| *start < at && at <= end)
                {
                    writeln!(
                        source,
                        "    @tempo_ramp ({}, {}, {args});",
                        source_time(start),
                        source_time(at)
                    )
                    .unwrap();
                } else {
                    warn(&mut warnings, "Unmatched tempo ramp omitted", &first_name);
                }
                continue;
            }
            "tempo" | "time_signature" if at > ZERO && at <= end => {
                // Placing a global change on a staff would interrupt a tie across it.
                let argument = match argument.split_once('/') {
                    Some((n, d)) => format!("({n}, {d})"),
                    None => argument,
                };
                writeln!(source, "    @{kind} ({argument}, {});", source_offset(at)).unwrap();
                continue;
            }
            _ => {}
        }
        let mut staves = parts.iter().enumerate().flat_map(|(index, part)| {
            part.staves
                .iter()
                .map(move |(&staff, voices)| ((index, staff), voices))
        });
        // Prefer a staff where the change leaves both held notes and ties intact.
        let ((part, staff), _) = staves
            .clone()
            .find(|(_, voices)| change_fits(voices, key.0, true))
            .or_else(|| {
                staves
                    .clone()
                    .find(|(_, voices)| change_fits(voices, key.0, false))
            })
            .or_else(|| staves.next())
            .ok_or("MusicXML has no staffs")?;
        parts[part]
            .changes
            .entry(staff)
            .or_default()
            .insert(key, argument);
    }
    if open_ramp.is_some() {
        warn(&mut warnings, "Unmatched tempo ramp omitted", &first_name);
    }
    for part in &mut parts {
        writeln!(source, "    part {} {{", quote(&part.name)).unwrap();
        if let Some(program) = part.midi_program {
            writeln!(source, "      @midi_program {program};").unwrap();
        }
        if let Some((diatonic, chromatic)) = part.transposition {
            writeln!(
                source,
                "      @transpose_instrument ({diatonic}, {chromatic});"
            )
            .unwrap();
        }
        for (at, event_args) in &part.midi_events {
            writeln!(
                source,
                "      @midi_event ({}, {event_args});",
                source_time(*at)
            )
            .unwrap();
        }
        let mut wedges = pair_wedges(part, &bar_sequence, &slot_starts, end, &mut warnings)?;
        let shared = part.changes.remove(&0).unwrap_or_default();
        for (staff, voices) in &mut part.staves {
            writeln!(source, "      staff {staff} {{").unwrap();
            let mut changes = shared.clone();
            changes.extend(part.changes.remove(staff).unwrap_or_default());
            write_staff(
                &mut source,
                voices,
                changes,
                wedges.remove(staff).unwrap_or_default(),
                end,
                &mut warnings,
                &format!("{}, staff {staff}", part.name),
            )?;
            source.push_str("      };\n");
        }
        source.push_str("    };\n");
    }
    source.push_str("  };\n};\n");
    crate::run(&source)
        .map_err(|error| format!("Generated Carmen score could not be evaluated: {error}"))?;
    Ok(MusicXmlImport {
        source,
        warnings: warnings
            .into_iter()
            .map(|(message, (count, first))| format!("{message} ({count}, first in {first})"))
            .collect(),
    })
}
