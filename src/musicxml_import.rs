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

struct DirectionDynamic<'a> {
    at: Time,
    staff: Option<&'a str>,
    voice: Option<&'a str>,
    name: &'a str,
    location: String,
}

#[derive(Clone, Copy, Default)]
struct Tie {
    start: bool,
    stop: bool,
}

struct Part {
    name: String,
    midi_program: Option<u8>,
    length: Time,
    measures: Vec<Time>,
    pickup: bool,
    transposition: Option<(i32, i32)>,
    staves: BTreeMap<u32, Staff>,
    changes: BTreeMap<u32, Changes>,
    complex_repeats: bool,
    endings: BTreeSet<(Time, u8, bool)>,
    repeats: Vec<(Time, Time, u8)>,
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

fn read_part(
    node: Xml<'_>,
    name: &str,
    global: &mut Changes,
    warnings: &mut Warnings,
) -> Result<Part> {
    let mut part = Part {
        name: name.into(),
        midi_program: None,
        length: ZERO,
        measures: Vec::new(),
        pickup: false,
        transposition: None,
        staves: BTreeMap::new(),
        changes: BTreeMap::new(),
        complex_repeats: false,
        endings: BTreeSet::new(),
        repeats: Vec::new(),
    };
    let mut divisions = 0;
    let mut dynamics = Vec::new();
    let mut wedge_marks = Vec::new();
    let mut repeat_start = None;
    let mut repeat_origin = ZERO;

    let mut graces: BTreeMap<_, Vec<_>> = BTreeMap::new();
    for measure in node.children().filter(|node| node.has_tag_name("measure")) {
        let location = format!(
            "{name}, measure {}",
            measure.attribute("number").unwrap_or("?")
        );
        let mut cursor = ZERO;
        let mut furthest = ZERO;
        let mut previous = None;
        for element in measure.children().filter(Node::is_element) {
            let at =
                limited(part.length + cursor).map_err(|error| format!("{location}: {error}"))?;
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
                            let meter = value(time, "beats").zip(value(time, "beat-type")).filter(
                                |(a, b)| {
                                    times.next().is_none()
                                        && time
                                            .children()
                                            .filter(|node| node.has_tag_name("beats"))
                                            .count()
                                            == 1
                                        && time
                                            .children()
                                            .filter(|node| node.has_tag_name("beat-type"))
                                            .count()
                                            == 1
                                        && [a, b]
                                            .iter()
                                            .all(|n| n.parse::<u32>().is_ok_and(|n| n > 0))
                                },
                            );
                            if let Some((beats, beat)) = meter {
                                change(
                                    global,
                                    at,
                                    "time_signature",
                                    format!("{beats}/{beat}"),
                                    &location,
                                )?;
                            } else {
                                return Err("Composite or unmeasured time signature cannot be imported without changing the bar grid".into());
                            }
                        }
                        for clef in element.children().filter(|node| node.has_tag_name("clef")) {
                            let staff = clef
                                .attribute("number")
                                .unwrap_or("1")
                                .parse::<u32>()
                                .map_err(|_| "Invalid clef staff")?;
                            let name = match (
                                value(clef, "sign"),
                                value(clef, "line"),
                                child(clef, "clef-octave-change"),
                            ) {
                                (Some("G"), Some("2"), None) => Some("treble"),
                                (Some("F"), Some("4"), None) => Some("bass"),
                                (Some("C"), Some("3"), None) => Some("alto"),
                                (Some("C"), Some("4"), None) => Some("tenor"),
                                _ => None,
                            };
                            if let Some(name) = name {
                                change(
                                    part.changes.entry(staff).or_default(),
                                    at,
                                    "clef",
                                    quote(name),
                                    &location,
                                )?;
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
                            if at == ZERO {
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
                                change(
                                    part.changes.entry(staff).or_default(),
                                    at,
                                    "key_signature",
                                    quote(&format!("{tonic} {mode}")),
                                    &location,
                                )?;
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
                                graces.entry((staff, voice)).or_default().push((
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

                        let notes = part
                            .staves
                            .entry(staff)
                            .or_default()
                            .entry(voice.to_owned())
                            .or_default();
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
                            let start = previous
                                .filter(|&(s, v, _)| s == staff && v == voice)
                                .map(|(_, _, at)| at)
                                .ok_or("Chord has no preceding note in its voice")?;
                            let last = notes
                                .last_mut()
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
                            previous = Some((staff, voice, at));
                            let graces = graces.remove(&(staff, voice)).unwrap_or_default();
                            if pitch.is_none() && !graces.is_empty() {
                                warn(warnings, "Grace notes before a rest omitted", &location);
                            }
                            notes.push(Event {
                                graces: if pitch.is_some() { graces } else { Vec::new() },

                                start: at,
                                end: limited(at + time)?,
                                ties: pitch.as_ref().map(|_| tie).into_iter().collect(),
                                pitches: pitch.into_iter().collect(),
                                markings,
                                measure: part.measures.len() + 1,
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
                        for wedge in element
                            .children()
                            .filter(|n| n.has_tag_name("direction-type"))
                            .flat_map(|n| n.children().filter(|n| n.has_tag_name("wedge")))
                        {
                            let staff = value(element, "staff")
                                .unwrap_or("1")
                                .parse::<u32>()
                                .ok()
                                .filter(|&staff| staff > 0)
                                .ok_or("Invalid hairpin staff")?;
                            wedge_marks.push((
                                position,
                                staff,
                                wedge.attribute("number").unwrap_or("1"),
                                wedge.attribute("type"),
                                location.clone(),
                            ));
                        }
                        read_direction(
                            element,
                            position,
                            global,
                            &mut dynamics,
                            warnings,
                            &location,
                        )?;
                    }
                    "sound" => {
                        if let Some(tempo) = sound_tempo(element) {
                            change(global, at, "tempo", tempo.to_string(), &location)?;
                        } else {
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
        if part.measures.is_empty() {
            part.pickup = measure.attribute("implicit") == Some("yes")
                || measure.attribute("number") == Some("0");
        }
        let bar_end = limited(part.length + furthest)?;
        for barline in measure.children().filter(|n| n.has_tag_name("barline")) {
            let at = match barline.attribute("location").unwrap_or("right") {
                "left" => part.length,
                "right" => bar_end,
                _ => {
                    warn(warnings, "Mid-measure repeat omitted", &location);
                    part.complex_repeats |= child(barline, "ending").is_some();
                    continue;
                }
            };
            if let Some(ending) = child(barline, "ending") {
                match (ending.attribute("number"), ending.attribute("type")) {
                    (Some("1" | "2"), Some("start" | "stop" | "discontinue")) => {
                        let number = if ending.attribute("number") == Some("1") {
                            1
                        } else {
                            2
                        };
                        part.endings.insert((
                            at,
                            number,
                            ending.attribute("type") == Some("start"),
                        ));
                    }
                    _ => part.complex_repeats = true,
                }
            }
            let Some(repeat) = child(barline, "repeat") else {
                continue;
            };
            match repeat.attribute("direction") {
                Some("forward") => {
                    if repeat_start
                        .replace(at)
                        .is_some_and(|previous| previous != at)
                    {
                        warn(
                            warnings,
                            "Nested repeat starts omitted from playback",
                            &location,
                        );
                        part.complex_repeats = true;
                    }
                }
                Some("backward") => {
                    let start = repeat_start.take().unwrap_or(repeat_origin);
                    let plays = repeat.attribute("times").unwrap_or("2").parse::<u8>().ok();
                    if let Some(plays @ 2..=8) = plays.filter(|_| start < at) {
                        part.repeats.push((start, at, plays));
                        repeat_origin = at;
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
        part.length = bar_end;

        if part.length > Time::new(10_000, 1) {
            return Err(format!(
                "{location}: import exceeds the 10,000 whole-note duration limit"
            ));
        }
        part.measures.push(part.length);
    }
    if repeat_start.is_some() {
        warn(warnings, "Repeat start without an end omitted", name);
    }
    wedge_marks.sort_by_key(|(at, _, _, kind, _)| (*at, *kind != Some("stop")));
    let mut open = BTreeMap::new();
    let mut ends = BTreeMap::new();
    for (at, staff, number, kind, location) in wedge_marks {
        match kind {
            Some("crescendo" | "diminuendo") => {
                if open.insert((staff, number), (at, kind.unwrap())).is_some() {
                    warn(warnings, "Unmatched hairpin start omitted", &location);
                }
            }
            Some("stop") => {
                if let Some((start, kind)) = open
                    .remove(&(staff, number))
                    .filter(|(start, _)| *start < at)
                {
                    if part.staves.contains_key(&staff)
                        && at <= part.length
                        && ends.get(&staff).is_none_or(|&end| end <= start)
                    {
                        ends.insert(staff, at);
                        part.changes.entry(staff).or_default().insert(
                            (
                                ZERO,
                                format!(
                                    "hairpin ({}, {}, \"{kind}\")",
                                    source_time(start),
                                    source_time(at)
                                ),
                            ),
                            String::new(),
                        );
                    } else {
                        warn(
                            warnings,
                            "Overlapping or out-of-range hairpin omitted",
                            &location,
                        );
                    }
                } else {
                    warn(
                        warnings,
                        "Hairpin stop without a matching start omitted",
                        &location,
                    );
                }
            }
            Some("continue") => {}
            _ => warn(warnings, "Unsupported hairpin direction omitted", &location),
        }
    }
    if !open.is_empty() {
        warn(
            warnings,
            "Hairpin start without a matching stop omitted",
            name,
        );
    }
    if !graces.is_empty() {
        warn(warnings, "Grace notes with no following note omitted", name);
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
    for dynamic in dynamics {
        let technique = matches!(dynamic.name, "pizzicato" | "arco");
        let mut matching = part
            .staves
            .iter_mut()
            .filter(|(staff, _)| {
                dynamic
                    .staff
                    .is_none_or(|number| number.parse::<u32>() == Ok(**staff))
            })
            .flat_map(|(_, voices)| voices.iter_mut())
            .filter(|(voice, _)| dynamic.voice.is_none_or(|number| number == voice.as_str()))
            .filter_map(|(_, events)| {
                let next = events.partition_point(|event| event.start < dynamic.at);
                events
                    .get_mut(next)
                    .filter(|event| event.start == dynamic.at)
            });
        let first = matching.next();
        if let (Some(event), None) = (first, matching.next()) {
            if !event.ties.iter().any(|tie| tie.stop)
                && event.markings.iter().all(|mark| {
                    mark == dynamic.name
                        || if technique {
                            !matches!(mark.as_str(), "pizzicato" | "arco")
                        } else {
                            Dynamic::from_str(mark).is_err()
                        }
                })
            {
                if !event.markings.iter().any(|mark| mark == dynamic.name) {
                    event.markings.push(dynamic.name.to_owned());
                }
                continue;
            }
        }
        warn(
            warnings,
            if technique {
                "Playing technique has no unique compatible event at its onset"
            } else {
                "Dynamic direction has no unique compatible event at its onset"
            },
            &dynamic.location,
        );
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
                        let mapped = match symbol {
                            "strong-accent" => Some("marcato"),
                            "detached-legato" => Some("portato"),
                            "trill-mark" => Some("trill"),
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
    for event in std::mem::take(events) {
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

fn read_direction<'a>(
    node: Xml<'a>,
    at: Time,
    global: &mut Changes,
    dynamics: &mut Vec<DirectionDynamic<'a>>,
    warnings: &mut Warnings,
    location: &str,
) -> Result<()> {
    let tempo = child(node, "sound").and_then(sound_tempo);
    if let Some(tempo) = tempo {
        change(global, at, "tempo", tempo.to_string(), location)?;
    }
    for direction in node
        .children()
        .filter(|node| node.has_tag_name("direction-type"))
        .flat_map(|node| node.children().filter(Node::is_element))
    {
        let name = direction.tag_name().name();
        match name {
            "rehearsal" => {
                if let Some(label) = direction
                    .text()
                    .map(str::trim)
                    .filter(|label| !label.is_empty())
                {
                    global.insert((at, format!("rehearsal {}", quote(label))), String::new());
                }
            }
            "metronome" if tempo.is_some() => {}
            "metronome" => {
                if let Some(bpm) = metronome_tempo(direction) {
                    change(global, at, "tempo", bpm.to_string(), location)?;
                } else {
                    warn(warnings, "Unsupported metronome mark", location);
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
                dynamics.push(DirectionDynamic {
                    at,
                    staff: value(node, "staff"),
                    voice: value(node, "voice"),
                    name,
                    location: location.to_owned(),
                });
            }
            "wedge" => {}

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
                        dynamics.push(DirectionDynamic {
                            at,
                            staff: value(node, "staff"),
                            voice: value(node, "voice"),
                            name,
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
    } else if time > Time::new(4, 1) || time.denominator > 128 {
        format!("duration({}, {})", time.numerator, time.denominator)
    } else {
        format!("{}/{}", time.numerator, time.denominator)
    }
}

fn event_line(events: &mut Vec<String>, mut duration: Time, body: &str) -> Result<()> {
    if body == "~" {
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

fn change_fits(voices: &Staff, at: Time, preserve_ties: bool) -> bool {
    voices.values().all(|events| {
        let index = events.partition_point(|event| event.start < at);
        let crosses_event = index > 0
            && at < events[index - 1].end
            && (!events[index - 1].pitches.is_empty() || !events[index - 1].markings.is_empty());
        let interrupts_tie = preserve_ties
            && events
                .get(index)
                .is_some_and(|event| event.start == at && event.ties.iter().any(|tie| tie.stop));
        !crosses_event && !interrupts_tie
    })
}

fn write_staff(
    out: &mut String,
    voices: &mut Staff,
    changes: Changes,
    end: Time,
    warnings: &mut Warnings,
    location: &str,
) -> Result<()> {
    let change_times: BTreeSet<_> = changes.keys().map(|(at, _)| *at).collect();
    for events in voices.values_mut() {
        join_tied_notes(events, &change_times, warnings, location);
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
    while let Some((start, commands)) = boundaries.next() {
        let Some((finish, _)) = boundaries.peek() else {
            break;
        };
        for command in commands {
            writeln!(out, "      {command}").unwrap();
        }
        let mut lines = Vec::new();
        for ((_, events), index) in voices.iter().zip(&mut cursors) {
            let mut lane = Vec::new();
            let mut cursor = start;
            while let Some(event) = events.get(*index).filter(|event| event.start < *finish) {
                if event.pitches.is_empty() && event.markings.is_empty() {
                    *index += 1;
                    continue;
                }
                if event.start < cursor {
                    return Err(format!(
                        "{location}: overlapping events in one voice at {}",
                        event.start
                    ));
                }
                event_line(&mut lane, limited(event.start - cursor)?, "~")?;
                let mut body = match event.pitches.as_slice() {
                    [] => "~".into(),
                    [pitch] => pitch.clone(),
                    chord => format!("({})", chord.join(", ")),
                };
                for marking in &event.markings {
                    write!(body, " {marking}").unwrap();
                }
                event_line(&mut lane, limited(event.end - event.start)?, &body)?;
                if let Some(line) = lane.last_mut() {
                    for (length, pitch, slashed) in &event.graces {
                        *line =
                            format!("with_grace({line}, {length} {pitch}, slashed = {slashed})");
                    }
                }

                cursor = event.end;
                *index += 1;
            }
            if cursor > *finish {
                return Err(format!(
                    "{location}: a marked rest crosses a context change"
                ));
            }
            event_line(&mut lane, limited(*finish - cursor)?, "~")?;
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
    let mut global = Changes::new();
    let mut parts = Vec::new();
    for node in score.children().filter(|node| node.has_tag_name("part")) {
        let definition = node
            .attribute("id")
            .and_then(|id| definitions.get(id).copied())
            .ok_or("MusicXML part is missing its named part-list entry")?;
        let name = value(definition, "part-name")
            .ok_or("MusicXML part is missing its named part-list entry")?;
        let mut part = read_part(node, name, &mut global, &mut warnings)?;
        part.midi_program = read_midi_program(definition, &mut warnings, name);
        if let Some(first) = parts.first() {
            let first: &Part = first;
            if let Some(measure) = first
                .measures
                .iter()
                .zip(&part.measures)
                .position(|(a, b)| a != b)
            {
                return Err(format!("{name}: measure {} does not align with {}. Check for missing rests or an irregular bar.", measure + 1, first.name));
            }
            if first.measures.len() != part.measures.len() {
                return Err(format!("{name}: measure count differs from {}", first.name));
            }
        }
        parts.push(part);
    }
    let end = parts
        .iter()
        .map(|part| part.length)
        .max()
        .filter(|end| *end > ZERO)
        .ok_or("MusicXML has no timed music")?;
    let meter: BTreeMap<_, _> = global
        .iter()
        .filter(|((_, kind), _)| kind == "time_signature")
        .filter_map(|((at, _), value)| {
            let time: Time = value.parse().ok()?;
            Some((*at, (time.numerator, time.denominator)))
        })
        .collect();
    let pickup = parts
        .iter()
        .find(|part| part.pickup && part.measures.len() > 1)
        .map(|part| part.measures[0])
        .filter(|&pickup| {
            let (beats, unit) = meter.get(&ZERO).copied().unwrap_or((4, 4));
            pickup > ZERO && pickup < Time::new(beats, unit)
        });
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
    let first = &parts[0];
    let matching = imported
        .iter()
        .zip(&first.measures)
        .take_while(|(bar, end)| bar.end == **end)
        .count();
    if matching < imported.len().max(first.measures.len()) {
        warn(
            &mut warnings,
            "Irregular measure boundaries will change in Carmen",
            &format!("{}, measure at position {}", first.name, matching + 1),
        );
    }
    let repeats: BTreeSet<_> = parts
        .iter()
        .flat_map(|part| part.repeats.iter().copied())
        .collect();
    let endings: BTreeSet<_> = parts
        .iter()
        .flat_map(|part| part.endings.iter().copied())
        .collect();
    let endings: Vec<_> = endings.into_iter().collect();
    let mut voltas = Vec::new();
    let mut complex = parts.iter().any(|part| part.complex_repeats);
    for group in endings.chunks(4) {
        match group {
            [(start, 1, true), (middle, 1, false), (again, 2, true), (end, 2, false)]
                if start < middle
                    && middle == again
                    && middle < end
                    && repeats.iter().any(|(head, tail, plays)| {
                        head < start && tail == middle && *plays == 2
                    })
                    && !repeats
                        .iter()
                        .any(|(head, _, _)| middle <= head && head < end)
                    && imported.iter().any(|bar| bar.start == *start)
                    && imported.iter().any(|bar| bar.end == *end) =>
            {
                voltas.push((*start, *middle, *end));
            }
            _ => complex = true,
        }
    }
    if complex {
        warn(
            &mut warnings,
            "Complex repeat navigation kept in written order",
            &first.name,
        );
    } else {
        let mut previous = ZERO;
        for (start, stop, plays) in repeats {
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
                for &(first_ending, middle, end) in &voltas {
                    if middle == stop {
                        writeln!(
                            source,
                            "    @volta ({}, {}, {});",
                            source_time(first_ending),
                            source_time(middle),
                            source_time(end)
                        )
                        .unwrap();
                    }
                }
                previous = stop;
            } else {
                warn(
                    &mut warnings,
                    "Conflicting or displaced repeat omitted",
                    &first.name,
                );
            }
        }
    }
    for (key, argument) in global {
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
        let shared = part.changes.remove(&0).unwrap_or_default();
        for (staff, voices) in &mut part.staves {
            writeln!(source, "      staff {staff} {{").unwrap();
            let mut changes = shared.clone();
            changes.extend(part.changes.remove(staff).unwrap_or_default());
            write_staff(&mut source, voices, changes, end, &mut warnings, &part.name)?;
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
