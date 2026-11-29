use super::Exporter;
use crate::common::fraction::Fraction;
use crate::core::Score;
use crate::errors::Result;
use crate::performance::{invalid, Performance};
use std::collections::BTreeSet;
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

impl MidiExporter {
    fn encode(performance: &Performance) -> Result<Vec<u8>> {
        if performance.tracks.len() > 16 {
            return Err(invalid("MIDI export supports up to 16 part channels"));
        }
        let mut used = BTreeSet::new();
        for channel in performance.tracks.iter().filter_map(|track| track.channel) {
            if !(1..=16).contains(&channel) || !used.insert(channel - 1) {
                return Err(invalid("MIDI parts need distinct channels from 1 to 16"));
            }
        }
        let mut available = (0..16).filter(|ch| *ch != 9 && !used.contains(ch));
        let end = ticks(performance.length);
        let mut output = b"MThd\x00\x00\x00\x06\x00\x01".to_vec();
        output.extend_from_slice(&(performance.tracks.len() as u16 + 1).to_be_bytes());
        output.extend_from_slice(&PPQ.to_be_bytes());

        let mut events: Vec<_> = performance
            .tempos
            .iter()
            .map(|(&at, &micros)| {
                let [_, high, middle, low] = micros.to_be_bytes();
                (ticks(at), vec![0xff, 0x51, 3, high, middle, low])
            })
            .collect();
        for (&at, &(num, den)) in &performance.meters {
            if !(1..=255).contains(&num) || !den.is_power_of_two() {
                return Err(invalid(format!(
                    "MIDI cannot represent the meter {num}/{den}"
                )));
            }
            events.push((
                ticks(at),
                vec![0xff, 0x58, 4, num as u8, den.trailing_zeros() as u8, 24, 8],
            ));
        }
        events.sort_by_key(|event| event.0);
        let mut track = Vec::new();
        let mut cursor = 0;
        for (time, event) in events {
            delta(&mut track, time - cursor)?;
            track.extend_from_slice(&event);
            cursor = time;
        }
        delta(&mut track, end - cursor)?;
        track.extend_from_slice(&[0xff, 0x2f, 0]);
        chunk(&mut output, &track)?;

        for part in &performance.tracks {
            let channel = if let Some(channel) = part.channel {
                channel - 1
            } else {
                available
                    .next()
                    .ok_or_else(|| invalid("No MIDI channel is available for another part"))?
            };
            let mut by_pitch = [0; 128];
            let mut events = Vec::with_capacity(part.notes.len() * 2);
            for note in &part.notes {
                let start = ticks(note.start);
                let end = ticks(note.end);
                if start >= end {
                    return Err(invalid(format!(
                        "Note in {} is too short for MIDI",
                        part.name
                    )));
                }
                if by_pitch[note.midi as usize] > start {
                    return Err(invalid(format!(
                        "Overlapping {} notes in {} need separate MIDI parts",
                        note.pitch.to_note_name(),
                        part.name
                    )));
                }
                by_pitch[note.midi as usize] = end;
                events.push((start, true, note.midi, note.velocity));
                events.push((end, false, note.midi, 0));
            }
            events.sort_unstable();
            let mut track = vec![0, 0xff, 0x03];
            delta(&mut track, part.name.len() as u64)?;
            track.extend_from_slice(part.name.as_bytes());
            let mut cursor = 0;
            for (time, on, pitch, velocity) in events {
                delta(&mut track, time - cursor)?;
                track.extend_from_slice(&[channel | if on { 0x90 } else { 0x80 }, pitch, velocity]);
                cursor = time;
            }
            delta(&mut track, end - cursor)?;
            track.extend_from_slice(&[0xff, 0x2f, 0]);
            chunk(&mut output, &track)?;
        }
        Ok(output)
    }
}

impl Exporter for MidiExporter {
    fn export(&self, score: &Score, writer: &mut dyn Write) -> Result<()> {
        let data = Self::encode(&Performance::from_score(score)?)?;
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
