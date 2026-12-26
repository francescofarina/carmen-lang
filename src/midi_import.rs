//! Convert score material in a Standard MIDI File to editable Carmen source.

use crate::common::fraction::Fraction;
use crate::common::utils::quote;
use crate::core::{context::measures, MidiEvent, Pitch};
use crate::interpreter::Value;
use crate::performance::Performance;
use midly::{Format, MetaMessage, MidiMessage, Timing, TrackEventKind};
use std::collections::{BTreeMap, BTreeSet, VecDeque};
use std::fmt::Write;
use std::fs::File;
use std::io::Read;
use std::path::Path;

type Result<T> = std::result::Result<T, String>;
const MAX_FILE: usize = 16 * 1024 * 1024;
const MAX_EVENTS: usize = 200_000;

pub struct MidiImport {
    pub source: String,
    pub warnings: Vec<String>,
}

#[derive(Default)]
struct Channel {
    program: Option<u8>,
    midi_events: Vec<(u32, MidiEvent)>,
    pending: BTreeMap<u8, VecDeque<(u32, u8)>>,
    notes: Vec<Note>,
}

struct Note {
    start: u32,
    end: u32,
    pitch: u8,
    velocity: u8,
}

struct Part {
    track: usize,
    title: String,
    channel: u8,
    material: Channel,
}

struct Clock {
    tempo: BTreeMap<Fraction, u32>,
    meter: BTreeMap<Fraction, (u32, u32)>,
    key: BTreeMap<Fraction, (i8, bool)>,
}

fn setting<T: Copy + PartialEq>(
    map: &mut BTreeMap<Fraction, T>,
    at: Fraction,
    value: T,
    name: &str,
) -> Result<()> {
    if map.insert(at, value).is_some_and(|old| old != value) {
        return Err(format!("Conflicting MIDI {name} at {at} whole notes"));
    }
    Ok(())
}

/// Read a MIDI file. `grid` is the optional number of equal steps in a whole note.
pub fn import_midi_file(path: &Path, grid: Option<u16>) -> Result<MidiImport> {
    let mut bytes = Vec::new();
    File::open(path)
        .and_then(|file| file.take(MAX_FILE as u64 + 1).read_to_end(&mut bytes))
        .map_err(|err| err.to_string())?;
    let title = path
        .file_stem()
        .and_then(|stem| stem.to_str())
        .unwrap_or("MIDI Import");
    import_midi(&bytes, title, grid)
}

pub fn import_midi(bytes: &[u8], title: &str, grid: Option<u16>) -> Result<MidiImport> {
    if bytes.len() > MAX_FILE {
        return Err("MIDI import is limited to 16 MiB".into());
    }
    if grid.is_some_and(|steps| !(1..=128).contains(&steps)) {
        return Err("Choose a MIDI quantization grid from 1 to 128 steps per whole note".into());
    }
    let (header, tracks) = midly::parse(bytes).map_err(|err| err.to_string())?;
    let Timing::Metrical(ppq) = header.timing else {
        return Err("MIDI import needs a file timed in ticks per beat. Export with a beat grid instead of SMPTE timing.".into());
    };
    if header.format == Format::Sequential || ppq.as_int() == 0 {
        return Err(
            "MIDI import needs a Type 0 or Type 1 file with a positive ticks-per-beat resolution"
                .into(),
        );
    }
    let ticks_per_whole = u32::from(ppq.as_int()) * 4;
    let time = |tick| Fraction::new(tick, ticks_per_whole);
    let mut clock = Clock {
        tempo: BTreeMap::new(),
        meter: BTreeMap::new(),
        key: BTreeMap::new(),
    };
    let mut warnings = BTreeSet::new();
    let mut parts = Vec::new();
    let mut unassigned = BTreeMap::<u8, Vec<(u32, MidiEvent)>>::new();
    let mut length = 0;
    let mut event_count = 0;
    let declared_tracks = tracks.size_hint().0;
    let mut track_count = 0;
    for (index, events) in tracks.enumerate() {
        let track = index + 1;
        track_count = track;
        let events = events.map_err(|err| format!("Track {track}: {err}"))?;
        let mut title = String::new();
        let mut channels = BTreeMap::<u8, Channel>::new();
        let mut tick = 0u32;
        let mut finished = false;
        for event in events {
            event_count += 1;
            if event_count > MAX_EVENTS {
                return Err("MIDI import is limited to 200,000 events. Split the file into passages or tracks.".into());
            }
            let event = event.map_err(|err| format!("Track {track}: {err}"))?;
            if finished {
                return Err(format!(
                    "Track {track} has MIDI events after its end marker"
                ));
            }
            tick = tick
                .checked_add(event.delta.as_int())
                .ok_or("MIDI tick position exceeds the supported range")?;
            match event.kind {
                TrackEventKind::Meta(MetaMessage::TrackName(name)) if title.is_empty() => {
                    title = clean(&String::from_utf8_lossy(name));
                }
                TrackEventKind::Meta(MetaMessage::Tempo(value)) => {
                    let value = value.as_int();
                    if value == 0 {
                        return Err(format!("Track {track}: tempo is zero at tick {tick}"));
                    }
                    setting(&mut clock.tempo, time(tick), value, "tempos")?;
                }
                TrackEventKind::Meta(MetaMessage::TimeSignature(n, exp, _, _)) => {
                    if n == 0 || exp > 7 {
                        return Err(format!("Track {track}: unsupported meter at tick {tick}"));
                    }
                    setting(&mut clock.meter, time(tick), (n.into(), 1 << exp), "meters")?;
                }
                TrackEventKind::Meta(MetaMessage::EndOfTrack) => finished = true,
                TrackEventKind::Meta(MetaMessage::KeySignature(sf, minor)) => {
                    if (-7..=7).contains(&sf) {
                        setting(&mut clock.key, time(tick), (sf, minor), "key signatures")?;
                    } else {
                        warnings.insert("Unsupported MIDI key signature was omitted.");
                    }
                }
                TrackEventKind::SysEx(_) | TrackEventKind::Escape(_) => {
                    warnings.insert("System-exclusive or escaped MIDI messages were omitted.");
                }
                TrackEventKind::Midi { channel, message } => {
                    let number = channel.as_int() + 1;
                    let material = channels.entry(number).or_default();
                    match message {
                        MidiMessage::NoteOn { key, vel } if vel.as_int() > 0 => {
                            let pending = material.pending.entry(key.as_int()).or_default();
                            if !pending.is_empty() {
                                warnings.insert("Overlapping attacks on the same pitch and channel were paired in attack order.");
                            }
                            pending.push_back((tick, vel.as_int()));
                        }
                        MidiMessage::NoteOff { key, .. } | MidiMessage::NoteOn { key, .. } => {
                            let pitch = key.as_int();
                            let Some((start, velocity)) = material
                                .pending
                                .get_mut(&pitch)
                                .and_then(VecDeque::pop_front)
                            else {
                                warnings.insert(
                                    "Note releases without a matching attack were omitted.",
                                );
                                continue;
                            };
                            if start == tick {
                                warnings.insert("Notes with a zero-tick duration were omitted.");
                            } else {
                                material.notes.push(Note {
                                    start,
                                    end: tick,
                                    pitch,
                                    velocity,
                                });
                            }
                        }
                        MidiMessage::ProgramChange { program } => {
                            let program = program.as_int() + 1;
                            if tick == 0 {
                                material.program = Some(program);
                            } else {
                                material
                                    .midi_events
                                    .push((tick, MidiEvent::Program(program)));
                            }
                        }
                        MidiMessage::PitchBend { bend } => {
                            material
                                .midi_events
                                .push((tick, MidiEvent::Bend(bend.as_int())));
                        }
                        MidiMessage::Controller { controller, value } => {
                            material.midi_events.push((
                                tick,
                                MidiEvent::Control(controller.as_int(), value.as_int()),
                            ));
                        }
                        MidiMessage::Aftertouch { .. } | MidiMessage::ChannelAftertouch { .. } => {
                            warnings.insert("MIDI pressure messages were omitted.");
                        }
                    }
                }
                _ => {}
            }
        }
        if !finished {
            return Err(format!("Track {track} is missing its MIDI end marker"));
        }
        length = length.max(tick);
        for material in channels.values_mut() {
            for (pitch, queue) in std::mem::take(&mut material.pending) {
                for (start, velocity) in queue {
                    if tick > start {
                        material.notes.push(Note {
                            start,
                            end: tick,
                            pitch,
                            velocity,
                        });
                        warnings.insert("Notes without a release were clamped to the track end.");
                    } else {
                        warnings.insert("Notes with a zero-tick duration were omitted.");
                    }
                }
            }
        }
        let count = channels
            .values()
            .filter(|channel| !channel.notes.is_empty())
            .count();
        let title = if title.is_empty() {
            format!("Track {track}")
        } else {
            title
        };
        for (channel, material) in channels {
            if !material.notes.is_empty() {
                parts.push(Part {
                    track,
                    channel,
                    title: if count > 1 {
                        format!("{title} · Channel {channel}")
                    } else {
                        title.clone()
                    },
                    material,
                });
            } else if !material.midi_events.is_empty() || material.program.is_some() {
                let events = unassigned.entry(channel).or_default();
                if let Some(program) = material.program {
                    events.push((0, MidiEvent::Program(program)));
                }
                events.extend(material.midi_events);
            }
        }
    }
    if track_count != declared_tracks || (header.format == Format::SingleTrack && track_count != 1)
    {
        return Err("MIDI track count does not match the file header".into());
    }
    if parts.is_empty() {
        return Err("MIDI file has no notes of positive duration".into());
    }
    for (channel, events) in unassigned {
        let mut receivers = parts.iter_mut().filter(|part| part.channel == channel);
        match (receivers.next(), receivers.next()) {
            (Some(part), None) => {
                part.material.midi_events.extend(events);
                part.material.midi_events.sort_by_key(|event| event.0);
            }
            _ => {
                warnings.insert("Channel messages on a separate track without one matching player were omitted.");
            }
        }
    }

    let steps = u32::from(grid.unwrap_or(0));
    let snap = |tick: u32| -> Result<u32> {
        if steps == 0 {
            return Ok(tick);
        }
        let ticks = u64::from(ticks_per_whole);
        u32::try_from((u64::from(tick) * u64::from(steps) + ticks / 2) / ticks)
            .map_err(|_| "Quantized MIDI position exceeds the supported range".into())
    };
    let denominator = grid.map_or(ticks_per_whole, u32::from);
    let mut end = if grid.is_some() {
        u32::try_from((u64::from(length) * u64::from(steps)).div_ceil(u64::from(ticks_per_whole)))
            .map_err(|_| "Quantized MIDI length exceeds the supported range")?
    } else {
        length
    };
    for part in &mut parts {
        for note in &mut part.material.notes {
            note.start = snap(note.start)?;
            note.end = snap(note.end)?;
            if note.end <= note.start {
                note.end = note
                    .start
                    .checked_add(1)
                    .ok_or("MIDI note exceeds the supported range")?;
            }
            end = end.max(note.end);
        }
    }
    let end_time = Fraction::new(end, denominator);
    measures(
        end_time,
        &clock.meter,
        None,
        "MIDI import exceeds the 10,000-bar limit",
    )
    .map_err(|err| err.to_string())?;
    let mut source = format!("score {} {{\n  timeline {{\n", quote(&clean(title)));
    write_clock(&mut source, clock);
    let mut names = BTreeSet::new();
    let mut used_channels = BTreeSet::new();
    for part in parts {
        let mut name = part.title;
        if !names.insert(name.clone()) {
            let base = format!("{name} (track {}, channel {})", part.track, part.channel);
            name = base.clone();
            let mut suffix = 2;
            while !names.insert(name.clone()) {
                name = format!("{base} #{suffix}");
                suffix += 1;
            }
        }
        writeln!(source, "    part {} {{", quote(&name)).unwrap();
        if used_channels.insert(part.channel) {
            writeln!(source, "      @channel {};", part.channel).unwrap();
        } else {
            warnings.insert("Tracks sharing a MIDI channel were kept as separate parts. Review channel routing before exporting MIDI.");
        }
        if let Some(program) = part.material.program {
            writeln!(source, "      @midi_program {program};").unwrap();
        }
        for (tick, event) in part.material.midi_events {
            let position = if tick == 0 {
                "0".into()
            } else {
                duration_source(time(tick))
            };
            writeln!(source, "      @midi_event ({position}, {event});").unwrap();
        }
        let voices = voice_lanes(part.material.notes, &mut warnings);
        if voices.len() > 1 {
            source.push_str("      (\n");
        }
        for voice in &voices {
            write_voice(&mut source, voice, end, denominator, voices.len() > 1);
        }
        if voices.len() > 1 {
            source.push_str("      );\n");
        }
        source.push_str("    };\n");
    }
    source.push_str("  };\n};\n");
    let Value::Score(score) =
        crate::run(&source).map_err(|err| format!("Generated Carmen score: {err}"))?
    else {
        return Err("MIDI import did not generate a Carmen score".into());
    };
    Performance::from_score(&score)
        .map_err(|err| format!("Generated Carmen performance: {err}"))?;
    Ok(MidiImport {
        source,
        warnings: warnings.into_iter().map(str::to_owned).collect(),
    })
}

fn clean(name: &str) -> String {
    name.chars()
        .take(160)
        .map(|ch| if ch.is_control() { ' ' } else { ch })
        .collect::<String>()
        .trim()
        .to_owned()
}

fn write_clock(out: &mut String, clock: Clock) {
    const MAJOR: [&str; 15] = [
        "Cb", "Gb", "Db", "Ab", "Eb", "Bb", "F", "C", "G", "D", "A", "E", "B", "F#", "C#",
    ];
    const MINOR: [&str; 15] = [
        "Ab", "Eb", "Bb", "F", "C", "G", "D", "A", "E", "B", "F#", "C#", "G#", "D#", "A#",
    ];
    let zero = Fraction::new(0, 1);
    for (at, micros) in clock.tempo {
        let bpm = 60_000_000.0 / f64::from(micros);
        if at == zero {
            writeln!(out, "    @tempo {bpm};").unwrap();
        } else {
            writeln!(out, "    @tempo ({bpm}, {});", duration_source(at)).unwrap();
        }
    }
    for (at, (n, d)) in clock.meter {
        if at == zero {
            writeln!(out, "    @time_signature {n}/{d};").unwrap();
        } else {
            writeln!(
                out,
                "    @time_signature (({n}, {d}), {});",
                duration_source(at)
            )
            .unwrap();
        }
    }
    for (at, (sf, minor)) in clock.key {
        let idx = (sf + 7) as usize;
        let tonic = if minor { MINOR[idx] } else { MAJOR[idx] };
        let mode = if minor { "minor" } else { "major" };
        let label = quote(&format!("{tonic} {mode}"));
        if at == zero {
            writeln!(out, "    @key_signature {label};").unwrap();
        } else {
            writeln!(
                out,
                "    @key_signature ({label}, {});",
                duration_source(at)
            )
            .unwrap();
        }
    }
}

fn literal(time: Fraction) -> bool {
    time.denominator <= 128 && time.numerator <= 4 * time.denominator
}

fn duration_source(time: Fraction) -> String {
    let Fraction {
        numerator: n,
        denominator: d,
    } = time;
    if literal(time) {
        format!("{n}/{d}")
    } else {
        format!("duration({n}, {d})")
    }
}

struct Chord {
    start: u32,
    end: u32,
    velocity: u8,
    pitches: Vec<u8>,
}

fn voice_lanes(mut notes: Vec<Note>, warnings: &mut BTreeSet<&str>) -> Vec<Vec<Chord>> {
    notes.sort_by_key(|n| (n.start, n.end, n.velocity, n.pitch));
    let mut latest = [0; 128];
    let mut chords: Vec<Chord> = Vec::new();
    for Note {
        start,
        end,
        pitch,
        velocity,
    } in notes
    {
        if latest[pitch as usize] > start {
            warnings.insert("A part contains overlapping notes on the same key. Use exact timing or separate those notes before exporting MIDI.");
        }
        latest[pitch as usize] = latest[pitch as usize].max(end);
        if let Some(chord) = chords.last_mut().filter(|c| {
            (c.start, c.end, c.velocity) == (start, end, velocity)
                && c.pitches.last() != Some(&pitch)
        }) {
            chord.pitches.push(pitch);
        } else {
            chords.push(Chord {
                start,
                end,
                velocity,
                pitches: vec![pitch],
            });
        }
    }
    let mut lanes: Vec<Vec<Chord>> = Vec::new();
    let mut endings: BTreeSet<(u32, usize)> = BTreeSet::new();
    for chord in chords {
        if endings.first().is_some_and(|&(end, _)| end <= chord.start) {
            let (_, lane) = endings.pop_first().unwrap();
            endings.insert((chord.end, lane));
            lanes[lane].push(chord);
        } else {
            endings.insert((chord.end, lanes.len()));
            lanes.push(vec![chord]);
        }
    }
    lanes
}

fn pitch_source(key: u8) -> String {
    if key >= 12 {
        Pitch::from_midi(key).source()
    } else {
        format!("transpose({}, -12)", Pitch::from_midi(key + 12).source())
    }
}

fn named_dynamic(velocity: u8) -> Option<&'static str> {
    match velocity {
        8 => Some("pppp"),
        16 => Some("ppp"),
        32 => Some("pp"),
        48 => Some("p"),
        64 => Some("mp"),
        80 => Some("mf"),
        96 => Some("f"),
        112 => Some("ff"),
        120 => Some("fff"),
        127 => Some("ffff"),
        _ => None,
    }
}

#[derive(Clone, Copy)]
enum DynSpec {
    None,
    Named(&'static str),
    Velocity(u8),
}

struct VoiceItem {
    dur: Fraction,
    pitches: String,
    dyn_spec: DynSpec,
    tie: bool,
}

fn push_voice_items(
    items: &mut Vec<VoiceItem>,
    mut dur: Fraction,
    pitches: &str,
    dyn_spec: DynSpec,
    has_non_literal: &mut bool,
) {
    if dur.denominator > 128 {
        *has_non_literal = true;
        items.push(VoiceItem {
            dur,
            pitches: pitches.to_owned(),
            dyn_spec,
            tie: false,
        });
        return;
    }
    let four = Fraction::new(4, 1);
    let mut first = true;
    while dur > four {
        items.push(VoiceItem {
            dur: four,
            pitches: pitches.to_owned(),
            dyn_spec: if first { dyn_spec } else { DynSpec::None },
            tie: pitches != "~",
        });
        dur -= four;
        first = false;
    }
    if dur.numerator > 0 {
        items.push(VoiceItem {
            dur,
            pitches: pitches.to_owned(),
            dyn_spec: if first { dyn_spec } else { DynSpec::None },
            tie: false,
        });
    }
}

fn format_voice_item(item: &VoiceItem, use_placeholder: bool) -> String {
    let dur = if use_placeholder {
        "1/4".to_owned()
    } else {
        format!("{}/{}", item.dur.numerator, item.dur.denominator)
    };
    let tie = if item.tie { " tie" } else { "" };
    match item.dyn_spec {
        DynSpec::None => format!("{dur} {}{tie}", item.pitches),
        DynSpec::Named(name) => format!("{dur} {} {name}{tie}", item.pitches),
        DynSpec::Velocity(vel) => {
            format!("with_dynamics({dur} {}{tie}, [{vel}])", item.pitches)
        }
    }
}

fn write_voice(out: &mut String, voice: &[Chord], end: u32, denominator: u32, polyphonic: bool) {
    let mut items = Vec::new();
    let mut has_non_literal = false;
    let mut carrying_vel: u8 = 64; // VoiceStyle starts at Dynamic::Mp (velocity 64).
    let mut cursor = 0;
    for chord in voice {
        if cursor < chord.start {
            push_voice_items(
                &mut items,
                Fraction::new(chord.start - cursor, denominator),
                "~",
                DynSpec::None,
                &mut has_non_literal,
            );
        }
        let pitches = match chord.pitches.as_slice() {
            [pitch] => pitch_source(*pitch),
            pitches => format!(
                "({})",
                pitches
                    .iter()
                    .copied()
                    .map(pitch_source)
                    .collect::<Vec<_>>()
                    .join(", ")
            ),
        };
        let dyn_spec = if chord.velocity == carrying_vel {
            DynSpec::None
        } else {
            carrying_vel = chord.velocity;
            match named_dynamic(chord.velocity) {
                Some(name) => DynSpec::Named(name),
                None => DynSpec::Velocity(chord.velocity),
            }
        };
        push_voice_items(
            &mut items,
            Fraction::new(chord.end - chord.start, denominator),
            &pitches,
            dyn_spec,
            &mut has_non_literal,
        );
        cursor = chord.end;
    }
    if cursor < end {
        push_voice_items(
            &mut items,
            Fraction::new(end - cursor, denominator),
            "~",
            DynSpec::None,
            &mut has_non_literal,
        );
    }

    let indent = if polyphonic { "        " } else { "      " };
    if !polyphonic && !has_non_literal {
        for item in &items {
            writeln!(out, "{indent}{};", format_voice_item(item, false)).unwrap();
        }
        return;
    }

    writeln!(out, "{indent}[").unwrap();
    for item in &items {
        writeln!(
            out,
            "{indent}  {},",
            format_voice_item(item, has_non_literal)
        )
        .unwrap();
    }
    let suffix = if polyphonic { "," } else { ";" };
    if has_non_literal {
        let rhythms = items
            .iter()
            .map(|item| duration_source(item.dur))
            .collect::<Vec<_>>();
        writeln!(
            out,
            "{indent}] |> with_rhythm([{}]){suffix}",
            rhythms.join(", ")
        )
        .unwrap();
    } else {
        writeln!(out, "{indent}]{suffix}").unwrap();
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn file(format: u16, tracks: &[&[u8]]) -> Vec<u8> {
        let mut midi = b"MThd\0\0\0\x06".to_vec();
        midi.extend(format.to_be_bytes());
        midi.extend((tracks.len() as u16).to_be_bytes());
        midi.extend(480u16.to_be_bytes());
        for track in tracks {
            midi.extend(b"MTrk");
            midi.extend((track.len() as u32).to_be_bytes());
            midi.extend(*track);
        }
        midi
    }

    fn performance(imported: &MidiImport) -> Performance {
        let Value::Score(score) = crate::run(&imported.source).unwrap() else {
            panic!("Expected a score")
        };
        Performance::from_score(&score).unwrap()
    }

    #[test]
    fn keeps_polyphonic_attacks_velocities_and_a_clock_change_inside_held_notes() {
        let clock = b"\0\xff\x51\x03\x07\xa1\x20\0\xff\x58\x04\x04\x02\x18\x08\x81\x70\xff\x51\x03\x09\x27\xc0\0\xff\x58\x04\x03\x02\x18\x08\x8d\x10\xff\x2f\0";
        let keys = b"\0\xff\x03\x04Keys\0\xc0\0\0\x90\x3c\x5a\0\x40\x5a\x7f\x3e\x41\x7a\x3e\0\x81\x67\x80\x3c\0\0\x40\0\x8b\x20\xff\x2f\0";
        let other = b"\0\xff\x03\x04Bass\0\xc1\x20\x83\x60\x91\0\x7f\x83\x60\x81\0\0\0\xff\x2f\0";
        let data = file(1, &[clock, keys, other]);
        let imported = import_midi(&data, "Session", None).unwrap();
        assert!(imported.warnings.is_empty(), "{:?}", imported.warnings);
        let score = performance(&imported);
        let at_change = Fraction::new(1, 8);
        assert_eq!(score.tempos[&at_change], 600_000);
        assert_eq!(score.meters[&at_change], (3, 4));
        assert_eq!(score.length, Fraction::new(1, 1));
        assert_eq!(score.tracks[0].name, "Keys");
        assert_eq!(score.tracks[0].channel, Some(1));
        let notes: Vec<_> = score.tracks[0]
            .notes
            .iter()
            .map(|n| (n.midi, n.velocity, n.start, n.end))
            .collect();
        assert_eq!(
            notes,
            [
                (60, 90, Fraction::new(0, 1), Fraction::new(1, 4)),
                (64, 90, Fraction::new(0, 1), Fraction::new(1, 4)),
                (62, 65, Fraction::new(127, 1920), Fraction::new(249, 1920)),
            ]
        );
        let bass = &score.tracks[1];
        assert_eq!(bass.channel, Some(2));
        assert_eq!(bass.programs[&Fraction::new(0, 1)], 32);
        assert_eq!(bass.notes[0].midi, 0);

        let quantized = performance(&import_midi(&data, "Session", Some(16)).unwrap());
        assert_eq!(quantized.tracks[0].notes[2].start, Fraction::new(1, 16));
        assert_eq!(quantized.tracks[0].notes[2].end, Fraction::new(1, 8));
        assert_eq!(quantized.tempos, score.tempos);
    }

    #[test]
    fn preserves_expression_and_rejects_missing_releases_and_malformed_files() {
        let controlled = b"\0\x90\x3c\x71\0\xb0\x40\x7f\0\xe0\0\x50\x01\x80\x3c\0\0\xff\x2f\0";
        let imported = import_midi(&file(0, &[controlled]), "Sketch", Some(16)).unwrap();
        assert!(imported.warnings.is_empty(), "{:?}", imported.warnings);
        assert!(imported
            .source
            .contains("@midi_event (0, \"cc\", 64, 127);"));
        assert!(imported.source.contains("@midi_event (0, \"bend\", 2048);"));
        assert_eq!(
            performance(&imported).tracks[0].notes[0].end,
            Fraction::new(1, 16)
        );
        let hanging = b"\0\x90\x3c\x71\x81\x70\xff\x2f\0";
        let clamped = import_midi(&file(0, &[hanging]), "Sketch", None).unwrap();
        assert!(
            clamped
                .warnings
                .iter()
                .any(|w| w.contains("clamped to the track end")),
            "{:?}",
            clamped.warnings
        );
        assert_eq!(
            performance(&clamped).tracks[0].notes[0].end,
            Fraction::new(1, 8)
        );
        let mut truncated = file(0, &[controlled]);
        truncated.pop();
        assert!(import_midi(&truncated, "Sketch", None).is_err());
        assert!(import_midi(&file(0, &[controlled]), "Sketch", Some(0)).is_err());
    }

    #[test]
    fn round_trip_keeps_timed_expression_after_a_note_edit() {
        use crate::exporter::{midi::MidiExporter, Exporter};
        let notes = b"\0\xc0\x04\0\x90\x3c\x71\x81\x70\x80\x3c\0\x81\x70\x90\x3e\x60\x83\x60\x80\x3e\0\0\xff\x2f\0";
        let control = b"\0\xb0\x40\x7f\x81\x70\xb0\x0b\x64\0\xe0\0\x50\x81\x70\xc0\x48\x83\x60\xb0\x40\0\0\xe0\0\x40\0\xff\x2f\0";
        let imported = import_midi(&file(1, &[notes, control]), "Expression", None).unwrap();
        assert!(imported.warnings.is_empty(), "{:?}", imported.warnings);
        let original = performance(&imported);
        let source = imported.source.replace("c4", "e4");
        let Value::Score(edited) = crate::run(&source).unwrap() else {
            panic!("Expected editable score")
        };
        let mut midi = Vec::new();
        MidiExporter.export(&edited, &mut midi).unwrap();
        let reopened = performance(&import_midi(&midi, "Edited expression", None).unwrap());
        assert_eq!(
            reopened.tracks[0].midi_events,
            original.tracks[0].midi_events
        );
        assert_eq!(reopened.tracks[0].programs, original.tracks[0].programs);
        let notes = &reopened.tracks[0].notes;
        assert_eq!((notes[0].midi, notes[1].midi), (64, 62));
        assert_eq!(notes[0].end, original.tracks[0].notes[0].end);
        let clip = MidiExporter::clip_score(&edited, 0.2, 0.45).unwrap();
        let clipped = performance(&import_midi(&clip, "Clip", None).unwrap());
        let events = &clipped.tracks[0].midi_events;
        assert_eq!(
            events[0],
            (Fraction::new(0, 1), MidiEvent::Control(64, 127))
        );
        assert_eq!(
            events.last().map(|event| event.1),
            Some(MidiEvent::Control(64, 0))
        );
    }
}
