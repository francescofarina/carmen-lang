//! Bounded WAV previews for musical expressions in the CLI and editor clients.

use crate::audio::Clock;
use crate::interpreter::Value;
use crate::performance::{audition_score, Performance};
use std::io::Cursor;

const RATE: u32 = 22_050;
const PREVIEW_SECONDS: f64 = 12.0;

pub(crate) struct Preview {
    pub wav: Vec<u8>,
    pub truncated: bool,
}

pub(crate) fn render(value: &Value) -> Result<Preview, String> {
    let score = audition_score(value).ok_or("The expression does not produce playable music")?;
    let performance = Performance::from_score(&score).map_err(|error| error.to_string())?;
    if performance
        .tracks
        .iter()
        .all(|track| track.notes.is_empty())
    {
        return Err("The expression has no sounding notes".into());
    }

    let clock = Clock::new(&performance);
    let duration = clock.seconds(performance.length.to_f64());
    let truncated = duration > PREVIEW_SECONDS;
    let sample_count = (duration.min(PREVIEW_SECONDS) * f64::from(RATE)).ceil() as usize;
    let mut samples = vec![0.0_f64; sample_count];
    let mut work = 0;
    let frame = |time: crate::common::fraction::Fraction| {
        (clock.seconds(time.to_f64()).min(PREVIEW_SECONDS) * f64::from(RATE)).round() as usize
    };
    for track in &performance.tracks {
        for note in &track.notes {
            let start = frame(note.start);
            if start >= sample_count {
                break;
            }
            let end = frame(note.sounding_end).min(sample_count);
            if end <= start {
                continue;
            }
            work += end - start;
            if work > 8_000_000 {
                return Err(
                    "The preview is too dense. Audition a shorter musical expression".into(),
                );
            }
            let pitch = f64::from(note.midi) + f64::from(note.pitch.cents()) / 100.0;
            let step = std::f64::consts::TAU * 440.0 * 2.0_f64.powf((pitch - 69.0) / 12.0)
                / f64::from(RATE);
            let level = 0.16 * f64::from(note.velocity) / 127.0;
            for (offset, sample) in samples[start..end].iter_mut().enumerate() {
                let age = offset as f64;
                let remaining = (end - start - offset - 1) as f64;
                let envelope = (age / 110.0).min(remaining / 500.0).min(1.0);
                *sample += (age * step).sin() * level * envelope;
            }
        }
    }
    let mut wav = Vec::new();
    let mut writer = hound::WavWriter::new(
        Cursor::new(&mut wav),
        hound::WavSpec {
            channels: 1,
            sample_rate: RATE,
            bits_per_sample: 16,
            sample_format: hound::SampleFormat::Int,
        },
    )
    .map_err(|error| error.to_string())?;
    for sample in samples {
        writer
            .write_sample((sample.clamp(-1.0, 1.0) * f64::from(i16::MAX)) as i16)
            .map_err(|error| error.to_string())?;
    }
    writer.finalize().map_err(|error| error.to_string())?;
    Ok(Preview { wav, truncated })
}
