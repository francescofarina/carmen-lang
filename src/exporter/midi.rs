use super::Exporter;
use crate::common::fraction::Fraction;
use crate::core::{Cue, MetadataKey, MetadataValue, MidiEvent, Part, Score};
use crate::errors::Result;
use crate::performance::{invalid, Performance, PerformanceTrack};
use std::collections::{BTreeMap, BTreeSet};
use std::io::Write;

pub struct MidiExporter;

// Divisible by 3, 5 and 7 with room for binary subdivisions.
const PPQ: u16 = 20_160;
const MAX_DELTA: u64 = 0x0fff_ffff;

fn ticks(time: Fraction) -> u64 {
    let denominator = u64::from(time.denominator);
    (u64::from(time.numerator) * u64::from(PPQ) * 4 + denominator / 2) / denominator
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
        Self::clip_tracks(&performance, start, end, Some(index))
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
        if !start.is_finite()
            || !end.is_finite()
            || start < 0.0
            || end > performance.length.to_f64()
        {
            return Err(invalid("MIDI passage is outside the score"));
        }
        let to_ticks = |time: f64| (time * f64::from(PPQ) * 4.0).round() as u64;
        let (start, end) = (to_ticks(start), to_ticks(end));
        if start >= end {
            return Err(invalid("Select a passage of at least one MIDI tick"));
        }
        Self::encode(performance, Some((start, end)), None, player)
    }

    fn encode(
        performance: &Performance,
        clip: Option<(u64, u64)>,
        cue: Option<&Cue>,
        player: Option<usize>,
    ) -> Result<Vec<u8>> {
        let explicitly_routed = player.filter(|&index| performance.tracks[index].channel.is_some());
        if explicitly_routed.is_none() && performance.tracks.len() > 16 {
            return Err(invalid("MIDI export supports up to 16 part channels"));
        }
        let mut used = BTreeSet::new();
        for (index, track) in performance.tracks.iter().enumerate() {
            let Some(channel) = track.channel else {
                continue;
            };
            if explicitly_routed.is_some_and(|selected| selected != index) {
                continue;
            }
            if !(1..=16).contains(&channel) || !used.insert(channel - 1) {
                return Err(invalid("MIDI parts need distinct channels from 1 to 16"));
            }
        }
        let mut available = (0..16).filter(|ch| *ch != 9 && !used.contains(ch));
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

        for (index, part) in performance.tracks.iter().enumerate() {
            if explicitly_routed.is_some_and(|selected| index != selected) {
                continue;
            }
            let channel = if let Some(channel) = part.channel {
                channel - 1
            } else {
                available
                    .next()
                    .ok_or_else(|| invalid("No MIDI channel is available for another part"))?
            };
            if player.is_some_and(|selected| selected != index) {
                continue;
            }
            let mut active_pitch: [[Option<(u64, usize, usize)>; 128]; 16] = [[None; 128]; 16];
            let mut events: Vec<(u64, u8, u8, u8, u8)> =
                Vec::with_capacity(part.notes.len() * 2 + part.programs.len());
            let mut ordered_notes: Vec<_> = part.notes.iter().collect();
            ordered_notes.sort_by_key(|note| (note.start, note.midi));
            let base_cents = ordered_notes
                .iter()
                .filter(|note| {
                    clip.is_none()
                        || (ticks(note.sounding_end) > origin && ticks(note.start) < limit)
                })
                .map(|note| note.pitch.cents())
                .min_by_key(|cents| cents.abs())
                .unwrap_or(0);
            if channel == 9 && base_cents != 0 {
                return Err(invalid(
                    "MIDI channel 10 cannot render microtonal percussion",
                ));
            }
            let mut channels = BTreeMap::from([(base_cents, channel)]);
            for note in ordered_notes {
                let start = ticks(note.start);
                let written_end = ticks(note.end);
                let end = ticks(note.sounding_end).max(start + 1).min(written_end);
                if clip.is_some() && (end <= origin || start >= limit) {
                    continue;
                }
                let (start, end) = (start.max(origin) - origin, end.min(limit) - origin);
                if start >= end {
                    return Err(invalid(format!(
                        "Note in {} is too short for MIDI",
                        part.name
                    )));
                }
                let cents = note.pitch.cents();
                let note_channel = match channels.entry(cents) {
                    std::collections::btree_map::Entry::Occupied(entry) => *entry.get(),
                    std::collections::btree_map::Entry::Vacant(entry) => {
                        if channel == 9 {
                            return Err(invalid(
                                "MIDI channel 10 cannot render microtonal percussion",
                            ));
                        }
                        *entry.insert(available.next().ok_or_else(|| {
                            invalid("MIDI has no free channels for the distinct tunings in this passage")
                        })?)
                    }
                };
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
                for (control, value) in
                    [(101, 0), (100, 0), (6, 2), (38, 0), (101, 127), (100, 127)]
                {
                    write_event(
                        &mut track,
                        &mut cursor,
                        0,
                        &[note_channel | 0xb0, control, value],
                    )?;
                }
                let bend = (8192.0 + f64::from(cents) * (8192.0 / 200.0)).round() as u16;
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
        let tracks = performance.tracks.len() as u16 + 1;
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
            for (ctrl, val) in [(101, 0), (100, 0), (6, 48), (38, 0), (101, 127), (100, 127)] {
                write_event(&mut tempo_track, &mut cursor, 0, &[ch | 0xb0, ctrl, val])?;
            }
        }
        for (time, event) in &clock {
            write_event(&mut tempo_track, &mut cursor, *time, event)?;
        }
        delta(&mut tempo_track, end - cursor)?;
        tempo_track.extend_from_slice(&[0xff, 0x2f, 0]);
        chunk(&mut output, &tempo_track)?;

        // A member channel belongs to the whole MPE zone, even across player tracks.
        let mut attacks =
            Vec::with_capacity(performance.tracks.iter().map(|part| part.notes.len()).sum());
        for (index, part) in performance.tracks.iter().enumerate() {
            for note in &part.notes {
                attacks.push((ticks(note.start), index, note));
            }
        }
        attacks.sort_by_key(|&(start, _, _)| start);
        let mut channels = [0u64; 15];
        let mut assigned = vec![Vec::new(); performance.tracks.len()];
        for (start, index, note) in attacks {
            let end = ticks(note.sounding_end).max(start + 1).min(ticks(note.end));
            if end <= start {
                return Err(invalid("Note is too short for MPE MIDI"));
            }
            let slot = channels.iter().position(|&release| release <= start)
                .ok_or_else(|| invalid("MPE requires more than 15 member channels at this point. Reduce overlapping notes."))?;
            channels[slot] = end;
            assigned[index].push((start, end, (slot + 1) as u8, note));
        }
        for (part, notes) in performance.tracks.iter().zip(assigned) {
            let mut mpe_events: Vec<(u64, u8, Vec<u8>)> = Vec::with_capacity(notes.len() * 3);
            for (at, prog) in &part.programs {
                mpe_events.push((ticks(*at), 0, vec![0xc0, *prog]));
            }
            for &(time, event) in &part.midi_events {
                let at = ticks(time);
                match event {
                    MidiEvent::Control(cc, val) => {
                        mpe_events.push((at, 1, vec![0xb0, cc, val]));
                    }
                    MidiEvent::Bend(val) => {
                        let raw = (i32::from(val) + 8192) as u16;
                        mpe_events.push((at, 1, vec![0xe0, (raw & 127) as u8, (raw >> 7) as u8]));
                    }
                    MidiEvent::Program(_) => {}
                }
            }
            for (start, note_end, ch, note) in notes {
                let cents = f64::from(note.pitch.cents());
                let bend = (8192.0 + cents * (8192.0 / 4800.0))
                    .round()
                    .clamp(0.0, 16383.0) as u16;
                mpe_events.push((
                    start,
                    2,
                    vec![ch | 0xe0, (bend & 127) as u8, (bend >> 7) as u8],
                ));
                mpe_events.push((start, 3, vec![ch | 0x90, note.midi, note.velocity]));
                mpe_events.push((note_end, 0, vec![ch | 0x80, note.midi, 0]));
            }
            mpe_events.sort_by_key(|(at, prio, _)| (*at, *prio));
            let mut track = vec![0, 0xff, 0x03];
            delta(&mut track, part.name.len() as u64)?;
            track.extend_from_slice(part.name.as_bytes());
            let mut tcursor = 0;
            for (at, _, bytes) in mpe_events {
                write_event(&mut track, &mut tcursor, at, &bytes)?;
            }
            delta(&mut track, end - tcursor)?;
            track.extend_from_slice(&[0xff, 0x2f, 0]);
            chunk(&mut output, &track)?;
        }
        Ok(output)
    }
}

pub struct MidiMpeExporter;

impl Exporter for MidiMpeExporter {
    fn export(&self, score: &Score, writer: &mut dyn Write) -> Result<()> {
        let data = MidiExporter::export_mpe(score)?;
        writer
            .write_all(&data)
            .map_err(|e| invalid(format!("Failed to write MPE MIDI: {e}")))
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
            if let Some(id) = player_identity(part).filter(|id| !ambiguous.contains(id)) {
                if id.0 {
                    track.name = id.1.to_owned();
                }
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
        let (performance, cue) = player_performance(score, true)?;
        let data = Self::encode(&performance, None, cue.as_ref(), None)?;
        writer
            .write_all(&data)
            .map_err(|e| invalid(format!("Failed to write MIDI: {e}")))
    }

    fn file_extension(&self) -> &'static str {
        "mid"
    }

    fn format_name(&self) -> &'static str {
        "MIDI"
    }
}
