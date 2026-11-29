use carmen_lang::common::fraction::Fraction;
use carmen_lang::core::{EventContent, Score};

const TICKS_PER_QUARTER: u16 = 960;

fn ticks(time: Fraction) -> crate::Result<u32> {
    let denominator = u64::from(time.denominator);
    if denominator == 0 {
        return Err("MIDI time out of range".into());
    }
    let tick = (u64::from(time.numerator) * u64::from(TICKS_PER_QUARTER) * 4 + denominator / 2)
        / denominator;
    if tick > 0x0fff_ffff {
        return Err("MIDI time out of range".into());
    }
    Ok(tick as u32)
}

fn delta(out: &mut Vec<u8>, mut value: u32) {
    let mut bytes = [0; 4];
    let mut index = 3;
    bytes[index] = (value & 0x7f) as u8;
    while value > 0x7f {
        value >>= 7;
        index -= 1;
        bytes[index] = (value & 0x7f) as u8 | 0x80;
    }
    out.extend_from_slice(&bytes[index..]);
}

fn track(out: &mut Vec<u8>, data: &[u8]) {
    out.extend_from_slice(b"MTrk");
    out.extend_from_slice(&(data.len() as u32).to_be_bytes());
    out.extend_from_slice(data);
}

pub fn export(score: &Score) -> crate::Result<Vec<u8>> {
    let timeline = score.timeline.as_ref().ok_or("Expected a canon timeline")?;
    let end = ticks(score.total_duration())?;
    let mut out = b"MThd\x00\x00\x00\x06\x00\x01\x00\x03".to_vec();
    out.extend_from_slice(&TICKS_PER_QUARTER.to_be_bytes());
    let micros = (60_000_000 / super::realization::TEMPO_BPM).to_be_bytes();
    let mut conductor = vec![0, 0xff, 0x51, 3, micros[1], micros[2], micros[3]];
    conductor.extend_from_slice(&[0, 0xff, 0x58, 4, 4, 2, 24, 8]);
    delta(&mut conductor, end);
    conductor.extend_from_slice(&[0xff, 0x2f, 0]);
    track(&mut out, &conductor);
    if timeline.parts.len() != 2 {
        return Err("Expected two canon parts".into());
    }
    for ((channel, program, velocity, name), part) in [(0, 0, 84, "Piano"), (1, 42, 76, "Cello")]
        .into_iter()
        .zip(&timeline.parts)
    {
        let mut data = vec![0, 0xff, 0x03, name.len() as u8];
        data.extend_from_slice(name.as_bytes());
        data.extend_from_slice(&[0, 0xc0 | channel, program]);
        let mut cursor = 0;
        for event in &part.events {
            if let EventContent::Note(pitch) = event.content {
                let start = ticks(event.offset)?;
                let stop = ticks(event.offset + event.duration.fraction)?;
                delta(
                    &mut data,
                    start.checked_sub(cursor).ok_or("Overlapping canon notes")?,
                );
                data.extend_from_slice(&[0x90 | channel, pitch.to_midi(), velocity]);
                delta(
                    &mut data,
                    stop.checked_sub(start)
                        .filter(|&length| length > 0)
                        .ok_or("Canon note is too short for MIDI")?,
                );
                data.extend_from_slice(&[0x80 | channel, pitch.to_midi(), 0]);
                cursor = stop;
            }
        }
        delta(
            &mut data,
            end.checked_sub(cursor).ok_or("Invalid canon length")?,
        );
        data.extend_from_slice(&[0xff, 0x2f, 0]);
        track(&mut out, &data);
    }
    Ok(out)
}
