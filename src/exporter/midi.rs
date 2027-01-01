use super::{DeliveryReport, Exporter};
use crate::common::fraction::Fraction;
use crate::core::{Cue, MetadataKey, MetadataValue, MidiEvent, Part, Score};
use crate::errors::Result;
use crate::performance::{
    controller_default, invalid, Performance, PerformanceNote, PerformanceTrack,
};
use crate::spectra::AutomationScope;
use std::collections::{BTreeMap, BTreeSet};
use std::io::Write;

pub struct MidiExporter;

// Divisible by 3, 5 and 7 with room for binary subdivisions.
const PPQ: u16 = 20_160;
const MAX_DELTA: u64 = 0x0fff_ffff;
const MIDI_BEND_RANGE: u8 = 2;
const MPE_BEND_RANGE: u8 = 48;

// Selector MSB controller, parameter MSB, parameter LSB.
type Parameter = (u8, u8, u8);
const PITCH_RANGE: Parameter = (101, 0, 0);

fn parameter_controls((select, msb, lsb): Parameter, [high, low]: [u8; 2]) -> [(u8, u8); 6] {
    [
        (select, msb),
        (select - 1, lsb),
        (6, high),
        (38, low),
        (101, 127),
        (100, 127),
    ]
}

fn ticks(time: Fraction) -> u64 {
    let denominator = u64::from(time.denominator);
    (u64::from(time.numerator) * u64::from(PPQ) * 4 + denominator / 2) / denominator
}

fn release_tick(note: &PerformanceNote, start: u64) -> u64 {
    ticks(note.sounding_end).max(start + 1).min(ticks(note.end))
}

fn in_clip(note: &PerformanceNote, (origin, limit): (u64, u64)) -> bool {
    let start = ticks(note.start);
    start < limit && release_tick(note, start) > origin
}

fn clip_gain(note: &PerformanceNote, clip: (u64, u64)) -> bool {
    let points = note.expression_points();
    if points.is_empty() || !in_clip(note, clip) {
        return false;
    }
    let (origin, limit) = clip;
    points.windows(2).any(|pair| {
        let (start, from) = pair[0];
        let (end, to) = pair[1];
        ticks(start) < limit && ticks(end) > origin && (from != 1.0 || to != 1.0)
    }) || points
        .last()
        .is_some_and(|&(at, gain)| ticks(at) < limit && gain != 1.0)
}

fn inspect_clip(
    report: &mut DeliveryReport,
    clip: (u64, u64),
    part: &Part,
    movement: Fraction,
    track: &PerformanceTrack,
) {
    let (origin, limit) = clip;
    debug_assert!(origin < limit);
    report.held_note_curves += track
        .notes
        .iter()
        .filter(|note| clip_gain(note, clip))
        .count();
    for &(at, event) in &track.midi_events {
        if ticks(at) >= limit {
            break;
        }
        if let MidiEvent::Control(cc, _) = event {
            report.controllers.insert(cc);
        }
    }
    let mut part_end = None;
    for (at, gesture) in part.automation() {
        let start = movement + part.offset + at;
        let end = match gesture.scope {
            AutomationScope::Part => {
                *part_end.get_or_insert_with(|| movement + part.total_duration())
            }
            AutomationScope::Phrase { duration } => start + duration,
        };
        debug_assert!(start < end);
        if ticks(start) < limit && ticks(end) > origin {
            report.include_gesture(&gesture.parameter);
        }
    }
}

fn delta(out: &mut Vec<u8>, mut value: u64) -> Result<()> {
    if value > MAX_DELTA {
        return Err(invalid("MIDI delay exceeds the file format limit"));
    }
    let mut bytes = [0; 4];
    let mut index = 3;
    bytes[index] = (value & 0x7f) as u8;
    while value > 0x7f {
        value >>= 7;
        index -= 1;
        bytes[index] = (value & 0x7f) as u8 | 0x80;
    }
    out.extend_from_slice(&bytes[index..]);
    Ok(())
}

fn chunk(out: &mut Vec<u8>, track: &[u8]) -> Result<()> {
    let len = u32::try_from(track.len()).map_err(|_| invalid("MIDI track too large"))?;
    out.extend_from_slice(b"MTrk");
    out.extend_from_slice(&len.to_be_bytes());
    out.extend_from_slice(track);
    Ok(())
}

fn write_event(track: &mut Vec<u8>, cursor: &mut u64, time: u64, bytes: &[u8]) -> Result<()> {
    delta(track, time - *cursor)?;
    track.extend_from_slice(bytes);
    *cursor = time;
    Ok(())
}

struct RoutedTrack<'a> {
    part: &'a PerformanceTrack,
    channels: BTreeMap<i16, u8>,
    notes: Vec<&'a PerformanceNote>,
}

fn route_tracks(
    tracks: &[PerformanceTrack],
    clip: Option<(u64, u64)>,
    player: Option<usize>,
) -> Result<Vec<RoutedTrack<'_>>> {
    if player.is_none() && tracks.len() > 16 {
        return Err(invalid("MIDI export supports up to 16 part channels"));
    }
    let mut used = BTreeSet::new();
    for channel in tracks.iter().filter_map(|track| track.channel) {
        if !(1..=16).contains(&channel) || !used.insert(channel - 1) {
            return Err(invalid("MIDI parts need distinct channels from 1 to 16"));
        }
    }
    let mut available = (0..16).filter(|ch| *ch != 9 && !used.contains(ch));
    // Later fixed channels are reserved, but later automatic channels cannot affect a solo.
    let mut routed = Vec::new();
    for (index, part) in tracks.iter().enumerate() {
        let channel = part
            .channel
            .map(|ch| ch - 1)
            .or_else(|| available.next())
            .ok_or_else(|| invalid("No MIDI channel is available for another part"))?;
        let mut notes: Vec<_> = part
            .notes
            .iter()
            .filter(|note| clip.is_none_or(|span| in_clip(note, span)))
            .collect();
        notes.sort_by_key(|note| (note.start, note.midi));
        let base = notes
            .iter()
            .map(|note| note.pitch.cents())
            .min_by_key(|cents| cents.abs())
            .unwrap_or(0);
        let mut channels = BTreeMap::from([(base, channel)]);
        for note in &notes {
            let cents = note.pitch.cents();
            if channel == 9 && cents != 0 {
                return Err(invalid(
                    "MIDI channel 10 cannot render microtonal percussion",
                ));
            }
            if let std::collections::btree_map::Entry::Vacant(entry) = channels.entry(cents) {
                entry.insert(available.next().ok_or_else(|| {
                    invalid("MIDI has no free channels for the distinct tunings in this passage")
                })?);
            }
        }
        if player.is_none_or(|selected| selected == index) {
            routed.push(RoutedTrack {
                part,
                channels,
                notes,
            });
            if player.is_some() {
                break;
            }
        }
    }
    Ok(routed)
}

impl MidiExporter {
    /// Export the written clock for a picture-synchronized delivery.
    pub fn written_score(score: &Score) -> Result<Vec<u8>> {
        let (performance, cue) = player_performance(score, false)?;
        Self::encode(&performance, None, cue.as_ref(), None)
    }

    /// Export the full score as MPE (MIDI Polyphonic Expression) with ±48 semitone per-note bends.
    pub fn export_mpe(score: &Score) -> Result<Vec<u8>> {
        let (performance, cue) = player_performance(score, true)?;
        Self::encode_mpe(&performance, cue.as_ref())
    }

    /// Export a passage while retaining the full score's player tracks and routing.
    pub fn clip_score(score: &Score, start: f64, end: f64) -> Result<Vec<u8>> {
        Self::clip(&player_performance(score, false)?.0, start, end)
    }

    /// Names that identify a single MIDI player in the complete score.
    pub fn clip_player_names(score: &Score) -> Result<Vec<String>> {
        let mut names = BTreeMap::new();
        for track in player_performance(score, false)?.0.tracks {
            *names.entry(track.name).or_insert(0) += 1;
        }
        Ok(names
            .into_iter()
            .filter_map(|(name, count)| (count == 1).then_some(name))
            .collect())
    }

    /// Export one uniquely named player, with its original routing and the full passage clock.
    pub fn clip_player(score: &Score, start: f64, end: f64, player: &str) -> Result<Vec<u8>> {
        let (performance, _) = player_performance(score, false)?;
        let index = Self::player_index(&performance, player)?;
        Self::clip_tracks(&performance, start, end, Some(index))
    }

    /// Encode a written-time clip and report only its selected player and tick window.
    pub fn clip_with_report(
        score: &Score,
        start: f64,
        end: f64,
        player: Option<&str>,
    ) -> Result<(Vec<u8>, DeliveryReport)> {
        let clip = Self::clip_ticks(score.total_duration(), start, end)?;
        let mut report = DeliveryReport::default();
        let (performance, _) = player_performance_with(score, false, |part, movement, track| {
            if player.is_none_or(|name| name == track.name) {
                inspect_clip(&mut report, clip, part, movement, track);
            }
        })?;
        let index = player
            .map(|name| Self::player_index(&performance, name))
            .transpose()?;
        let bytes = Self::encode(&performance, Some(clip), None, index)?;
        Ok((bytes, report))
    }

    fn player_index(performance: &Performance, player: &str) -> Result<usize> {
        let mut matches = performance
            .tracks
            .iter()
            .enumerate()
            .filter(|(_, track)| track.name == player);
        let (index, _) = matches
            .next()
            .ok_or_else(|| invalid(format!("Unknown MIDI player '{player}'")))?;
        if matches.next().is_some() {
            return Err(invalid(format!("MIDI player name '{player}' is ambiguous")));
        }
        Ok(index)
    }

    /// Export a passage in whole-note units, rebased to zero at the existing MIDI resolution.
    pub fn clip(performance: &Performance, start: f64, end: f64) -> Result<Vec<u8>> {
        Self::clip_tracks(performance, start, end, None)
    }

    fn clip_tracks(
        performance: &Performance,
        start: f64,
        end: f64,
        player: Option<usize>,
    ) -> Result<Vec<u8>> {
        let clip = Self::clip_ticks(performance.length, start, end)?;
        Self::encode(performance, Some(clip), None, player)
    }

    fn clip_ticks(length: Fraction, start: f64, end: f64) -> Result<(u64, u64)> {
        if !start.is_finite() || !end.is_finite() || start < 0.0 || end > length.to_f64() {
            return Err(invalid("MIDI passage is outside the score"));
        }
        let to_ticks = |time: f64| (time * f64::from(PPQ) * 4.0).round() as u64;
        let (start, end) = (to_ticks(start), to_ticks(end));
        if start >= end {
            return Err(invalid("Select a passage of at least one MIDI tick"));
        }
        Ok((start, end))
    }

    fn encode(
        performance: &Performance,
        clip: Option<(u64, u64)>,
        cue: Option<&Cue>,
        player: Option<usize>,
    ) -> Result<Vec<u8>> {
        let routed = match (route_tracks(&performance.tracks, clip, player), player) {
            // An explicit channel still works on its own when the ensemble cannot fit.
            (Err(_), Some(index)) if performance.tracks[index].channel.is_some() => {
                route_tracks(std::slice::from_ref(&performance.tracks[index]), clip, None)?
            }
            (result, _) => result?,
        };
        let (origin, limit) = clip.unwrap_or((0, ticks(performance.length)));
        let end = limit - origin;
        let mut output = b"MThd\x00\x00\x00\x06".to_vec();
        // Keep the player and clock in one receiving lane for a single-player clip.
        let multi_track = player.is_none();
        let tracks = if multi_track {
            performance.tracks.len() as u16 + 1
        } else {
            1
        };
        output.extend_from_slice(&u16::from(multi_track).to_be_bytes());
        output.extend_from_slice(&tracks.to_be_bytes());
        output.extend_from_slice(&PPQ.to_be_bytes());

        let mut clock: Vec<_> = settings(&performance.tempos, clip)
            .map(|(at, micros)| {
                let [_, high, middle, low] = micros.to_be_bytes();
                (at, vec![0xff, 0x51, 3, high, middle, low])
            })
            .collect();
        for (at, (num, den)) in settings(&performance.meters, clip) {
            if !(1..=255).contains(&num) || !den.is_power_of_two() {
                return Err(invalid(format!(
                    "MIDI cannot represent the meter {num}/{den}"
                )));
            }
            clock.push((
                at,
                vec![0xff, 0x58, 4, num as u8, den.trailing_zeros() as u8, 24, 8],
            ));
        }
        clock.sort_by_key(|event| event.0);
        if multi_track {
            let mut track = Vec::new();
            if let Some(cue) = cue {
                let [hours, minutes, seconds, frames] = cue.clock;
                let rate = match (cue.rate, cue.ntsc) {
                    (24, _) => 0,
                    (25, _) => 0x20,
                    (30, true) => 0x40,
                    (30, false) => 0x60,
                    _ => {
                        return Err(invalid(
                            "MIDI SMPTE offset supports 23.976, 24, 25, 29.97, and 30 fps",
                        ))
                    }
                };
                track.extend_from_slice(&[
                    0,
                    0xff,
                    0x54,
                    5,
                    rate | hours,
                    minutes,
                    seconds,
                    frames,
                    0,
                ]);
            }
            let mut cursor = 0;
            for (time, event) in &clock {
                write_event(&mut track, &mut cursor, *time, event)?;
            }
            delta(&mut track, end - cursor)?;
            track.extend_from_slice(&[0xff, 0x2f, 0]);
            chunk(&mut output, &track)?;
            clock.clear();
        }

        for RoutedTrack {
            part,
            channels,
            notes,
        } in routed
        {
            let mut active_pitch: [[Option<(u64, usize, usize)>; 128]; 16] = [[None; 128]; 16];
            let mut events: Vec<(u64, u8, u8, u8, u8)> =
                Vec::with_capacity(notes.len() * 2 + part.programs.len());
            for note in notes {
                let start = ticks(note.start);
                let end = release_tick(note, start);
                let (start, end) = (start.max(origin) - origin, end.min(limit) - origin);
                if start >= end {
                    return Err(invalid(format!(
                        "Note in {} is too short for MIDI",
                        part.name
                    )));
                }
                let note_channel = channels[&note.pitch.cents()];
                if let Some((prev_start, prev_on, prev_off)) =
                    active_pitch[note_channel as usize][note.midi as usize]
                {
                    let prev_end = events[prev_off].0;
                    if prev_end > start {
                        if prev_start == start {
                            // Merge exact simultaneous unisons into one note event.
                            events[prev_off].0 = prev_end.max(end);
                            events[prev_on].4 = events[prev_on].4.max(note.velocity);
                            continue;
                        }
                        // NoteOff sorts before NoteOn (priority 0 < 2), so clipping re-articulates cleanly.
                        events[prev_off].0 = start;
                    }
                }
                let on_idx = events.len();
                events.push((start, 2, note_channel, note.midi, note.velocity));
                let off_idx = events.len();
                events.push((end, 0, note_channel, note.midi, 0));
                active_pitch[note_channel as usize][note.midi as usize] =
                    Some((start, on_idx, off_idx));
            }
            if channels.keys().any(|&cents| cents != 0)
                && part.midi_events.iter().any(|(_, event)| {
                    matches!(
                        event,
                        MidiEvent::Bend(_) | MidiEvent::Control(6 | 38 | 96 | 97 | 100 | 101, _)
                    )
                })
            {
                return Err(invalid(format!(
                    "{} mixes channel pitch automation with individually tuned notes. Split them into separate parts.",
                    part.name
                )));
            }
            for (&cents, &note_channel) in &channels {
                let techniques = technique_programs(part, cents)?;
                let programs = techniques.as_ref().unwrap_or(&part.programs);

                for (time, program) in settings(programs, clip) {
                    events.push((time, 1, note_channel, program, 0));
                }
            }
            events.sort_unstable();
            let mut track = vec![0, 0xff, 0x03];
            delta(&mut track, part.name.len() as u64)?;
            track.extend_from_slice(part.name.as_bytes());
            let mut cursor = 0;
            for (&cents, &note_channel) in channels.iter().filter(|(cents, _)| **cents != 0) {
                // Set the bend range explicitly and deselect the RPN before any note starts.
                for (control, value) in parameter_controls(PITCH_RANGE, [MIDI_BEND_RANGE, 0]) {
                    write_event(
                        &mut track,
                        &mut cursor,
                        0,
                        &[note_channel | 0xb0, control, value],
                    )?;
                }
                let range = f64::from(MIDI_BEND_RANGE) * 100.0;
                let bend = (8192.0 + f64::from(cents) * (8192.0 / range)).round() as u16;
                write_event(
                    &mut track,
                    &mut cursor,
                    0,
                    &[note_channel | 0xe0, (bend & 127) as u8, (bend >> 7) as u8],
                )?;
            }
            let mut channel_events = clock.clone();
            for &(time, event) in &part.midi_events {
                let time = ticks(time);
                if time > limit || (clip.is_some() && time == limit) {
                    continue;
                }
                let time = time.saturating_sub(origin);
                for &channel in channels.values() {
                    let bytes = match event {
                        MidiEvent::Control(controller, value) => {
                            [channel | 0xb0, controller, value]
                        }
                        MidiEvent::Bend(value) => {
                            let raw = (i32::from(value) + 8192) as u16;
                            [channel | 0xe0, (raw & 127) as u8, (raw >> 7) as u8]
                        }
                        MidiEvent::Program(_) => continue,
                    };
                    channel_events.push((time, bytes.to_vec()));
                }
            }
            if clip.is_some()
                && part
                    .midi_events
                    .iter()
                    .rev()
                    .find_map(|&(time, event)| match event {
                        MidiEvent::Control(64, value) if ticks(time) < limit => Some(value >= 64),
                        _ => None,
                    })
                    == Some(true)
            {
                for &channel in channels.values() {
                    channel_events.push((end, vec![channel | 0xb0, 64, 0]));
                }
            }
            channel_events.sort_by_key(|event| event.0);
            let mut clock_events = channel_events.iter().peekable();
            for (time, kind, channel, pitch, velocity) in events {
                while let Some((at, event)) = clock_events.next_if(|(at, _)| *at <= time) {
                    write_event(&mut track, &mut cursor, *at, event)?;
                }
                if kind == 1 {
                    write_event(&mut track, &mut cursor, time, &[channel | 0xc0, pitch])?;
                } else {
                    write_event(
                        &mut track,
                        &mut cursor,
                        time,
                        &[
                            channel | if kind == 2 { 0x90 } else { 0x80 },
                            pitch,
                            velocity,
                        ],
                    )?;
                }
            }
            for (at, event) in clock_events {
                write_event(&mut track, &mut cursor, *at, event)?;
            }
            delta(&mut track, end - cursor)?;
            track.extend_from_slice(&[0xff, 0x2f, 0]);
            chunk(&mut output, &track)?;
        }
        Ok(output)
    }

    fn encode_mpe(performance: &Performance, cue: Option<&Cue>) -> Result<Vec<u8>> {
        let end = ticks(performance.length);
        let mut output = b"MThd\x00\x00\x00\x06".to_vec();
        let lanes = mpe_events(performance)?;
        let tracks = u16::try_from(lanes.len() + 1).map_err(|_| invalid("Too many MPE tracks"))?;
        output.extend_from_slice(&1u16.to_be_bytes());
        output.extend_from_slice(&tracks.to_be_bytes());
        output.extend_from_slice(&PPQ.to_be_bytes());

        // Tempo / Meter / Cue / MPE Zone Configuration track
        let mut clock: Vec<_> = settings(&performance.tempos, None)
            .map(|(at, micros)| {
                let [_, high, middle, low] = micros.to_be_bytes();
                (at, vec![0xff, 0x51, 3, high, middle, low])
            })
            .collect();
        for (at, (num, den)) in settings(&performance.meters, None) {
            if !(1..=255).contains(&num) || !den.is_power_of_two() {
                return Err(invalid(format!(
                    "MIDI cannot represent the meter {num}/{den}"
                )));
            }
            clock.push((
                at,
                vec![0xff, 0x58, 4, num as u8, den.trailing_zeros() as u8, 24, 8],
            ));
        }
        clock.sort_by_key(|event| event.0);
        let mut tempo_track = Vec::new();
        if let Some(cue) = cue {
            let [hours, minutes, seconds, frames] = cue.clock;
            let rate = match (cue.rate, cue.ntsc) {
                (24, _) => 0,
                (25, _) => 0x20,
                (30, true) => 0x40,
                (30, false) => 0x60,
                _ => {
                    return Err(invalid(
                        "MIDI SMPTE offset supports 23.976, 24, 25, 29.97, and 30 fps",
                    ))
                }
            };
            tempo_track.extend_from_slice(&[
                0,
                0xff,
                0x54,
                5,
                rate | hours,
                minutes,
                seconds,
                frames,
                0,
            ]);
        }
        let mut cursor = 0;
        // MPE Lower Zone Configuration on master ch 0 (15 member channels 2..=16)
        for (ctrl, val) in [(101, 0), (100, 6), (6, 15), (101, 127), (100, 127)] {
            write_event(&mut tempo_track, &mut cursor, 0, &[0xb0, ctrl, val])?;
        }
        // Set ±48 semitone pitch-bend sensitivity on member channels 1..=15
        for ch in 1u8..=15 {
            for (ctrl, val) in parameter_controls(PITCH_RANGE, [MPE_BEND_RANGE, 0]) {
                write_event(&mut tempo_track, &mut cursor, 0, &[ch | 0xb0, ctrl, val])?;
            }
        }
        for (time, event) in &clock {
            write_event(&mut tempo_track, &mut cursor, *time, event)?;
        }
        delta(&mut tempo_track, end - cursor)?;
        tempo_track.extend_from_slice(&[0xff, 0x2f, 0]);
        chunk(&mut output, &tempo_track)?;

        for MpeTrack { name, mut events } in lanes {
            // Only forced same-tick handoffs can combine two already ordered timelines.
            events.sort_by_key(|(at, _)| *at);
            let mut track = vec![0, 0xff, 0x03];
            delta(&mut track, name.len() as u64)?;
            track.extend_from_slice(name.as_bytes());
            let mut tcursor = 0;
            for (at, bytes) in events {
                write_event(&mut track, &mut tcursor, at, &bytes)?;
            }
            delta(&mut track, end - tcursor)?;
            track.extend_from_slice(&[0xff, 0x2f, 0]);
            chunk(&mut output, &track)?;
        }
        Ok(output)
    }
}

fn parameter_default(parameter: Parameter) -> [u8; 2] {
    match parameter {
        PITCH_RANGE => [MIDI_BEND_RANGE, 0],
        (101, 0, 1 | 2) => [64, 0],
        _ => [0, 0],
    }
}

#[derive(Default)]
struct MpeTrack {
    name: String,
    events: Vec<(u64, Vec<u8>)>,
}

impl MpeTrack {
    fn parameter(&mut self, at: u64, ch: u8, parameter: Parameter, data: [u8; 2]) {
        for (cc, value) in parameter_controls(parameter, data) {
            self.events.push((at, vec![ch | 0xb0, cc, value]));
        }
    }
}

#[derive(Clone, Default)]
struct MpeState {
    program: Option<u8>,
    controls: BTreeMap<u8, u8>,
    selected: Option<Parameter>,
    parameters: BTreeMap<Parameter, [u8; 2]>,
    bend: i16,
}

impl MpeState {
    fn apply(&mut self, event: MidiEvent) {
        match event {
            MidiEvent::Program(program) => self.program = Some(program - 1),
            MidiEvent::Bend(value) => self.bend = value,
            MidiEvent::Control(121, _) => {
                // Reset All Controllers leaves bank, mix, effects and parameter values intact.
                self.controls.retain(
                    |cc, _| matches!(cc, 0 | 7 | 8 | 10 | 32 | 39 | 40 | 42 | 70..=79 | 91..=95),
                );
                self.selected = None;
                self.bend = 0;
            }
            MidiEvent::Control(cc @ 98..=101, value) => {
                let select = cc | 1;
                let (_, mut msb, mut lsb) = self
                    .selected
                    .filter(|p| p.0 == select)
                    .unwrap_or((select, 127, 127));
                if cc == select {
                    msb = value;
                } else {
                    lsb = value;
                }
                self.selected = ((msb, lsb) != (127, 127)).then_some((select, msb, lsb));
            }
            MidiEvent::Control(cc @ (6 | 38 | 96 | 97), value) => {
                if let Some(parameter) = self.selected {
                    let data = self
                        .parameters
                        .entry(parameter)
                        .or_insert_with(|| parameter_default(parameter));
                    match cc {
                        6 => data[0] = value,
                        38 => data[1] = value,
                        96 => data[0] = data[0].saturating_add(1).min(127),
                        _ => data[0] = data[0].saturating_sub(1),
                    }
                }
            }
            MidiEvent::Control(cc, value) if cc < 120 => {
                self.controls.insert(cc, value);
            }
            MidiEvent::Control(..) => {}
        }
    }

    fn pedal(&self) -> bool {
        self.controls.get(&64).is_some_and(|&v| v >= 64)
    }

    fn pitch(&self, ch: u8, cents: i16) -> Vec<u8> {
        // Keep the member's ±48 sensitivity fixed. RPN 0 sets the source wheel's range.
        let [semitones, fine] = self
            .parameters
            .get(&PITCH_RANGE)
            .copied()
            .unwrap_or_else(|| parameter_default(PITCH_RANGE));
        let range = f64::from(semitones) * 100.0 + f64::from(fine);
        let member_range = f64::from(MPE_BEND_RANGE) * 100.0;
        let raw = (8192.0
            + (f64::from(self.bend) * range + f64::from(cents) * 8192.0) / member_range)
            .round()
            .clamp(0.0, 16383.0) as u16;
        vec![ch | 0xe0, (raw & 127) as u8, (raw >> 7) as u8]
    }

    fn setup(&self, previous: &Self, track: &mut MpeTrack, at: u64, ch: u8) {
        for &cc in previous.controls.keys() {
            if !self.controls.contains_key(&cc) {
                let default = match cc {
                    70..=79 => 64,
                    _ => controller_default(cc).unwrap_or(0),
                };
                track.events.push((at, vec![ch | 0xb0, cc, default]));
            }
        }
        for (&cc, &value) in &self.controls {
            if previous.controls.get(&cc) != Some(&value) {
                track.events.push((at, vec![ch | 0xb0, cc, value]));
            }
        }
        for &param in previous.parameters.keys() {
            if param != PITCH_RANGE && !self.parameters.contains_key(&param) {
                track.parameter(at, ch, param, parameter_default(param));
            }
        }
        for (&param, &data) in &self.parameters {
            if param != PITCH_RANGE && previous.parameters.get(&param) != Some(&data) {
                track.parameter(at, ch, param, data);
            }
        }
        let bank_changed = [0, 32]
            .iter()
            .any(|cc| self.controls.get(cc) != previous.controls.get(cc));
        if self.program != previous.program || (bank_changed && self.program.is_some()) {
            track
                .events
                .push((at, vec![ch | 0xc0, self.program.unwrap_or(0)]));
        }
    }
}

#[derive(Default)]
struct MpeMember<'a> {
    player: usize,
    note: Option<&'a PerformanceNote>,
    sustained: bool,
    released: u64,
    previous: MpeState,
}

impl MpeMember<'_> {
    fn finish(&mut self, player: &MpeState, track: &mut MpeTrack, at: u64, ch: u8) {
        if self
            .note
            .take()
            .is_some_and(|note| note.pitch.cents() != 0 || player.bend != 0)
        {
            track.events.push((at, vec![ch | 0xe0, 0, 64]));
        }
        self.released = at;
        self.sustained = false;
        self.previous.clone_from(player);
    }
}

fn mpe_events(performance: &Performance) -> Result<Vec<MpeTrack>> {
    enum Action<'a> {
        Change(MidiEvent),
        Release(&'a PerformanceNote),
        Attack(&'a PerformanceNote),
    }
    let mut actions = Vec::new();
    for (index, part) in performance.tracks.iter().enumerate() {
        for &(at, event) in &part.midi_events {
            actions.push((ticks(at), index, Action::Change(event)));
        }
        for (&at, &program) in &part.programs {
            actions.push((
                ticks(at),
                index,
                Action::Change(MidiEvent::Program(program + 1)),
            ));
        }
        for note in &part.notes {
            let start = ticks(note.start);
            let release = release_tick(note, start);
            if release <= start {
                return Err(invalid("Note is too short for MPE MIDI"));
            }
            actions.push((start, index, Action::Attack(note)));
            actions.push((release, index, Action::Release(note)));
        }
    }
    actions.sort_by_key(|(at, _, action)| {
        (
            *at,
            match action {
                Action::Change(_) => 0,
                Action::Release(_) => 1,
                Action::Attack(_) => 2,
            },
        )
    });
    let mut players = vec![MpeState::default(); performance.tracks.len()];
    let mut members: [MpeMember; 15] = Default::default();
    let mut lanes: Vec<_> = (0..players.len()).collect();
    let mut tracks: Vec<_> = performance
        .tracks
        .iter()
        .map(|part| MpeTrack {
            name: part.name.clone(),
            events: Vec::with_capacity(part.notes.len() * 3),
        })
        .collect();
    for (at, index, action) in actions {
        let player = &mut players[index];
        let lane = lanes[index];
        match action {
            Action::Change(event) => {
                let track = &mut tracks[lane];
                player.apply(event);
                for (slot, member) in members.iter_mut().enumerate() {
                    let Some(note) = member.note.filter(|_| member.player == index) else {
                        continue;
                    };
                    let ch = slot as u8 + 1;
                    let pitch = || player.pitch(ch, note.pitch.cents());
                    match event {
                        MidiEvent::Control(98..=101, _) => {}
                        MidiEvent::Control(6 | 38 | 96 | 97, _) => match player.selected {
                            Some(PITCH_RANGE) => track.events.push((at, pitch())),
                            Some(param) => {
                                track.parameter(at, ch, param, player.parameters[&param])
                            }
                            None => {}
                        },
                        MidiEvent::Control(cc, value) => {
                            track.events.push((at, vec![ch | 0xb0, cc, value]));
                            if cc == 121 {
                                track.events.push((at, pitch()));
                            }
                        }
                        MidiEvent::Bend(_) => track.events.push((at, pitch())),
                        MidiEvent::Program(p) => track.events.push((at, vec![ch | 0xc0, p - 1])),
                    }
                    if member.sustained && !player.pedal() {
                        member.finish(player, track, at, ch);
                    }
                }
            }
            Action::Release(note) => {
                let (slot, member) = members
                    .iter_mut()
                    .enumerate()
                    .find(|(_, m)| m.note.is_some_and(|n| std::ptr::eq(n, note)))
                    .ok_or_else(|| invalid("Missing MPE member at key release"))?;
                let track = &mut tracks[lane];
                let ch = slot as u8 + 1;
                track.events.push((at, vec![ch | 0x80, note.midi, 0]));
                if player.pedal() {
                    member.sustained = true;
                } else {
                    member.finish(player, track, at, ch);
                }
            }
            Action::Attack(note) => {
                let (slot, member) = members.iter_mut().enumerate()
                    .filter(|(_, m)| m.note.is_none())
                    // Reattacks can reuse their own release, leaving idle members for new players.
                    .min_by_key(|(_, m)| match (at > 0 && m.released == at, lanes[m.player] == lane) {
                        (true, true) => 0,
                        (false, _) => 1,
                        (true, false) => 2,
                    })
                    .ok_or_else(|| invalid("MPE requires more than 15 member channels at this point. Reduce overlapping notes."))?;
                // SMF gives no ordering across tracks. If no spare member exists,
                // serialize the two players in one lane without retiming either note.
                if at > 0 && member.released == at && lanes[member.player] != lane {
                    let old = lanes[member.player];
                    let mut previous = std::mem::take(&mut tracks[old]);
                    tracks[lane].name.push_str(" / ");
                    tracks[lane].name.push_str(&previous.name);
                    tracks[lane].events.append(&mut previous.events);
                    for id in &mut lanes {
                        if *id == old {
                            *id = lane;
                        }
                    }
                }
                let ch = slot as u8 + 1;
                let track = &mut tracks[lane];
                player.setup(&member.previous, track, at, ch);
                member.player = index;
                member.note = Some(note);
                track
                    .events
                    .push((at, player.pitch(ch, note.pitch.cents())));
                track
                    .events
                    .push((at, vec![ch | 0x90, note.midi, note.velocity]));
            }
        }
    }
    let end = ticks(performance.length);
    for (slot, member) in members.iter_mut().enumerate().filter(|(_, m)| m.sustained) {
        let ch = slot as u8 + 1;
        let track = &mut tracks[lanes[member.player]];
        track.events.push((end, vec![ch | 0xb0, 64, 0]));
        member.finish(&players[member.player], track, end, ch);
    }
    Ok(tracks
        .into_iter()
        .enumerate()
        .filter_map(|(i, track)| (lanes[i] == i).then_some(track))
        .collect())
}

pub struct MidiMpeExporter;

impl Exporter for MidiMpeExporter {
    fn export(&self, score: &Score, writer: &mut dyn Write) -> Result<()> {
        self.export_with_report(score, writer).map(drop)
    }

    fn export_with_report(&self, score: &Score, writer: &mut dyn Write) -> Result<DeliveryReport> {
        let (performance, cue) = player_performance(score, true)?;
        let data = MidiExporter::encode_mpe(&performance, cue.as_ref())?;
        writer
            .write_all(&data)
            .map_err(|e| invalid(format!("Failed to write MPE MIDI: {e}")))?;
        Ok(DeliveryReport::from_performance(&performance).with_score_controls(score))
    }

    fn file_extension(&self) -> &'static str {
        "mid"
    }

    fn format_name(&self) -> &'static str {
        "MIDI (MPE)"
    }
}

fn technique_programs(
    part: &PerformanceTrack,
    cents: i16,
) -> Result<Option<BTreeMap<Fraction, u8>>> {
    if !part
        .notes
        .iter()
        .any(|note| note.pizzicato && note.pitch.cents() == cents)
    {
        return Ok(None);
    }
    let mut onsets = BTreeMap::new();
    for note in part.notes.iter().filter(|note| note.pitch.cents() == cents) {
        if onsets
            .insert(note.start, note.pizzicato)
            .is_some_and(|previous| previous != note.pizzicato)
        {
            return Err(invalid(format!(
                "{} plays arco and pizzicato together. Use separate player parts for MIDI.",
                part.name
            )));
        }
    }
    let mut programs = part.programs.clone();
    let mut previous = false;
    for (at, pizzicato) in onsets {
        if pizzicato != previous {
            let authored = part
                .programs
                .range(..=at)
                .next_back()
                .map_or(48, |(_, program)| *program);
            programs.insert(at, if pizzicato { 45 } else { authored });
            previous = pizzicato;
        } else if pizzicato && part.programs.contains_key(&at) {
            programs.insert(at, 45);
        }
    }
    Ok(Some(programs))
}

fn player_identity(part: &Part) -> Option<(bool, &str)> {
    part.context_changes
        .iter()
        .rev()
        .find_map(|change| match (&change.key, &change.value) {
            (MetadataKey::Player, MetadataValue::String(id)) => Some((true, id.as_str())),
            _ => None,
        })
        .or_else(|| {
            part.name
                .as_deref()
                .filter(|name| !name.is_empty())
                .map(|name| (false, name))
        })
}

fn player_performance(score: &Score, delivery: bool) -> Result<(Performance, Option<Cue>)> {
    player_performance_with(score, delivery, |_, _, _| {})
}

fn player_performance_with(
    score: &Score,
    delivery: bool,
    mut inspect: impl FnMut(&Part, Fraction, &PerformanceTrack),
) -> Result<(Performance, Option<Cue>)> {
    let (mut performance, movements) = if delivery {
        Performance::delivery_with_movements(score)?
    } else {
        Performance::from_score_with_movements(score)?
    };

    let cue = if let [movement] = movements.as_slice() {
        movement.cue.clone()
    } else {
        None
    };
    let mut ambiguous = BTreeSet::new();
    for (timeline, _) in score.timelines() {
        let mut local = BTreeSet::new();
        for id in timeline.parts.iter().filter_map(player_identity) {
            if !local.insert(id) {
                if id.0 {
                    return Err(invalid(format!(
                        "Player ID '{}' occurs more than once in a movement",
                        id.1
                    )));
                }
                ambiguous.insert(id);
            }
        }
    }
    let mut sources = std::mem::take(&mut performance.tracks).into_iter();
    let mut players: BTreeMap<(bool, &str), usize> = BTreeMap::new();
    let mut tracks: Vec<PerformanceTrack> = Vec::new();
    for ((timeline, _), movement) in score.timelines().zip(movements) {
        for (part, mut track) in timeline
            .parts
            .iter()
            .zip(sources.by_ref().take(movement.tracks.len()))
        {
            let identity = player_identity(part).filter(|id| !ambiguous.contains(id));
            if let Some((true, name)) = identity {
                track.name = name.to_owned();
            }
            inspect(part, movement.range.start, &track);
            if let Some(id) = identity {
                if let Some(&index) = players.get(&id) {
                    let player = &mut tracks[index];
                    if player.channel.is_some()
                        && track.channel.is_some()
                        && player.channel != track.channel
                    {
                        return Err(invalid(format!(
                            "Player '{}' changes MIDI channel between movements",
                            id.1
                        )));
                    }
                    player.channel = player.channel.or(track.channel);
                    player.notes.append(&mut track.notes);
                    player.programs.append(&mut track.programs);
                    player.midi_events.append(&mut track.midi_events);
                    continue;
                }
                players.insert(id, tracks.len());
            }
            tracks.push(track);
        }
    }
    performance.tracks = tracks;
    Ok((performance, cue))
}

fn settings<T: Copy>(
    map: &BTreeMap<Fraction, T>,
    clip: Option<(u64, u64)>,
) -> impl Iterator<Item = (u64, T)> + '_ {
    let (start, end) = clip.unwrap_or((0, u64::MAX));
    let initial = clip
        .and_then(|_| map.iter().rev().find(|(at, _)| ticks(**at) <= start))
        .map(|(_, &value)| (0, value));
    initial
        .into_iter()
        .chain(map.iter().filter_map(move |(&at, &value)| {
            let at = ticks(at);
            (at < end && (clip.is_none() || at > start)).then(|| (at - start, value))
        }))
}

impl Exporter for MidiExporter {
    fn export(&self, score: &Score, writer: &mut dyn Write) -> Result<()> {
        self.export_with_report(score, writer).map(drop)
    }

    fn export_with_report(&self, score: &Score, writer: &mut dyn Write) -> Result<DeliveryReport> {
        let (performance, cue) = player_performance(score, true)?;
        let data = Self::encode(&performance, None, cue.as_ref(), None)?;
        writer
            .write_all(&data)
            .map_err(|e| invalid(format!("Failed to write MIDI: {e}")))?;
        Ok(DeliveryReport::from_performance(&performance).with_score_controls(score))
    }

    fn file_extension(&self) -> &'static str {
        "mid"
    }

    fn format_name(&self) -> &'static str {
        "MIDI"
    }
}
