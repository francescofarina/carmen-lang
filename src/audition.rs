//! Bounded WAV previews for musical expressions in the CLI and editor clients.

use crate::audio::{charge_preview, AudioRender, AudioRenderOptions, Clock, SAMPLE_RATE};
use crate::core::Score;
use crate::interpreter::Value;
use crate::performance::{audition_score, Performance};
use crate::spectra::Patch;
use std::io::Cursor;

const RATE: u32 = 22_050;
const PREVIEW_SECONDS: f64 = 12.0;

pub(crate) struct Preview {
    pub wav: Vec<u8>,
    pub truncated: bool,
}

/// Output from [`render_source`] for browser and lightweight embedded previews.
pub enum SourceRender {
    /// Playable score/phrase rendered to a bounded WAV plus note summary JSON.
    Audio {
        wav: Vec<u8>,
        truncated: bool,
        notes_json: String,
    },
    /// Non-musical Carmen expression result formatted as text.
    Value(String),
}

/// Evaluate standalone Carmen source and render playable output or a formatted value.
pub fn render_source(source: &str) -> Result<SourceRender, String> {
    let value = crate::run(source).map_err(|error| error.to_string())?;
    let Some(score) = audition_score(&value) else {
        return Ok(SourceRender::Value(value.to_string()));
    };
    let (performance, _) =
        Performance::from_score_with_movements(&score).map_err(|error| error.to_string())?;
    let clock = Clock::new(&performance);
    let total_seconds = clock.seconds(performance.length.to_f64());
    let preview = render_window(&score, &performance, &clock, 0.0, total_seconds)?;
    let shown_seconds = total_seconds.min(PREVIEW_SECONDS);
    let mut notes = Vec::new();
    for (track_index, track) in performance.tracks.iter().enumerate() {
        for note in &track.notes {
            let start = clock.seconds(note.start.to_f64());
            if start >= shown_seconds {
                break;
            }
            let end = clock.seconds(note.sounding_end.to_f64()).min(shown_seconds);
            if end <= start {
                continue;
            }
            notes.push(serde_json::json!({
                "start": start,
                "end": end,
                "midi": note.midi,
                "cents": note.pitch.cents(),
                "track": track_index,
            }));
        }
    }
    let notes_json = serde_json::json!({
        "duration": shown_seconds,
        "totalDuration": total_seconds,
        "truncated": preview.truncated,
        "notes": notes,
    })
    .to_string();
    Ok(SourceRender::Audio {
        wav: preview.wav,
        truncated: preview.truncated,
        notes_json,
    })
}

pub(crate) fn render(value: &Value) -> Result<Preview, String> {
    render_bars(value, None)
}

pub(crate) fn render_bars(
    value: &Value,
    bars: Option<(usize, usize, usize)>,
) -> Result<Preview, String> {
    let score = audition_score(value).ok_or("The expression does not produce playable music")?;
    let (performance, movements) =
        Performance::from_score_with_movements(&score).map_err(|error| error.to_string())?;
    let window = if let Some((movement, first, last)) = bars {
        movements
            .get(
                movement
                    .checked_sub(1)
                    .ok_or("Choose a positive movement")?,
            )
            .ok_or("The selected movement is absent")?
            .bar_range(first..=last)
            .map_err(|error| error.to_string())?
    } else {
        crate::common::fraction::Fraction::new(0, 1)..performance.length
    };

    let clock = Clock::new(&performance);
    let origin = clock.seconds(window.start.to_f64());
    let duration = clock.seconds(window.end.to_f64()) - origin;
    render_window(&score, &performance, &clock, origin, duration)
}

fn render_window(
    score: &Score,
    performance: &Performance,
    clock: &Clock,
    origin: f64,
    duration: f64,
) -> Result<Preview, String> {
    if performance
        .tracks
        .iter()
        .all(|track| track.notes.is_empty())
    {
        return Err("The expression has no sounding notes".into());
    }

    let spectra: Vec<_> = score
        .timelines()
        .flat_map(|(t, _)| &t.parts)
        .map(|part| part.soundfont().is_none() && Patch::for_part(part).is_some())
        .collect();
    let has_patch = spectra.contains(&true);
    let rate = if has_patch { SAMPLE_RATE } else { RATE };
    let truncated = duration > PREVIEW_SECONDS;
    let sample_count = (duration.min(PREVIEW_SECONDS) * f64::from(rate)).ceil() as usize;
    let mut samples = vec![0.0_f64; sample_count];
    let mut remaining = 8_000_000;
    let frame = |time: crate::common::fraction::Fraction| {
        ((clock.seconds(time.to_f64()) - origin).clamp(0.0, PREVIEW_SECONDS) * f64::from(rate))
            .round() as usize
    };
    for (index, track) in performance.tracks.iter().enumerate() {
        if spectra[index] {
            // The renderer knows the sounding duration including pedal.
            continue;
        }
        for note in &track.notes {
            let start = frame(note.start);
            if start >= sample_count {
                break;
            }
            let end = frame(note.sounding_end).min(sample_count);
            if end <= start {
                continue;
            }
            charge_preview(&mut remaining, end - start).map_err(|e| e.source.to_string())?;
            let pitch = f64::from(note.midi) + f64::from(note.pitch.cents()) / 100.0;
            let step = std::f64::consts::TAU * 440.0 * 2.0_f64.powf((pitch - 69.0) / 12.0)
                / f64::from(rate);
            let vel = f64::from(note.velocity) / 127.0;
            // Squared velocity curve (GM2/SF2 standard) matching audio::AudioRender.
            let level = 0.25 * vel * vel;
            // Advance a unit phasor per sample. The preview bounds drift to 12 seconds.
            let (sin_step, cos_step) = step.sin_cos();
            let (mut sin, mut cos) = (0.0, 1.0);
            let partial = |n: f64, weight| {
                if step * n < std::f64::consts::PI {
                    weight
                } else {
                    0.0
                }
            };
            let h2 = partial(2.0, 0.35);
            let h3 = partial(3.0, 0.18);
            let h4 = partial(4.0, 0.08);
            let gain = level / (1.0 + h2 + h3 + h4);
            for (offset, sample) in samples[start..end].iter_mut().enumerate() {
                let age = offset as f64;
                let remaining = (end - start - offset - 1) as f64;
                let scale = f64::from(RATE) / f64::from(rate);
                let envelope = ((age / 110.0).min(remaining / 500.0) * scale).min(1.0);
                let sin2 = 2.0 * cos * sin;
                let sin3 = 2.0 * cos * sin2 - sin;
                let sin4 = 2.0 * cos * sin3 - sin2;
                *sample += (sin + h2 * sin2 + h3 * sin3 + h4 * sin4) * gain * envelope;
                (sin, cos) = (
                    sin * cos_step + cos * sin_step,
                    cos * cos_step - sin * sin_step,
                );
            }
        }
    }
    if has_patch {
        // Keep the compact preview's density limit and mono format, but do not
        // substitute its stock oscillator for an explicitly designed voice.
        let range =
            clock.score_time(origin)..clock.score_time(origin + duration.min(PREVIEW_SECONDS));
        let render = AudioRender::prepare(
            score,
            performance,
            range,
            |i| spectra[i],
            None,
            &AudioRenderOptions::default(),
            crate::audio::Mode::Preview(remaining),
        )
        .map_err(|error| error.source.to_string())?;
        let (mut left, mut right) = ([0.0; 1024], [0.0; 1024]);
        for (index, chunk) in samples.chunks_mut(left.len()).enumerate() {
            let count = render.fill(index * left.len(), &mut left, &mut right);
            for i in 0..count.min(chunk.len()) {
                chunk[i] += f64::from(left[i] + right[i]) / 1.64;
            }
        }
    }
    let mut wav = Vec::new();
    let mut writer = hound::WavWriter::new(
        Cursor::new(&mut wav),
        hound::WavSpec {
            channels: 1,
            sample_rate: rate,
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

#[cfg(test)]
mod tests {
    use super::{render_source, SourceRender};

    #[test]
    fn render_source_handles_playable_scores_and_values() {
        let audio = render_source("1/4 c4 |> transpose(7);").expect("playable phrase");
        match audio {
            SourceRender::Audio {
                wav,
                truncated,
                notes_json,
            } => {
                assert!(wav.starts_with(b"RIFF"));
                assert!(!truncated);
                let parsed: serde_json::Value = serde_json::from_str(&notes_json).unwrap();
                assert_eq!(parsed["notes"].as_array().unwrap()[0]["midi"], 67);
            }
            SourceRender::Value(_) => panic!("expected audio preview"),
        }
        let value = render_source("1 + 2;").expect("scalar value");
        assert!(matches!(value, SourceRender::Value(text) if text == "3"));
    }

    #[test]
    fn preview_matches_direct_synthesis_through_the_last_sample() {
        for pitch in ["a4", "c8"] {
            let source =
                format!("score {{ @tempo 20; timeline {{ part {{ 1/1 {pitch}; }}; }}; }};");
            let score = super::audition_score(&crate::run(&source).unwrap()).unwrap();
            let performance = super::Performance::from_score(&score).unwrap();
            let note = &performance.tracks[0].notes[0];
            let step =
                std::f64::consts::TAU * 440.0 * 2.0_f64.powf((f64::from(note.midi) - 69.0) / 12.0)
                    / f64::from(super::RATE);
            let gain = 0.25 * (f64::from(note.velocity) / 127.0).powi(2);
            let SourceRender::Audio { wav, .. } = render_source(&source).unwrap() else {
                panic!()
            };
            let reader = hound::WavReader::new(&wav[..]).unwrap();
            let count = reader.duration() as usize;
            assert_eq!(count, 12 * super::RATE as usize);
            for (i, sample) in reader.into_samples::<i16>().enumerate() {
                let mut wave = 0.0;
                let mut norm = 0.0;
                for (n, weight) in [(1.0, 1.0), (2.0, 0.35), (3.0, 0.18), (4.0, 0.08)] {
                    if step * n < std::f64::consts::PI {
                        wave += (i as f64 * (step * n)).sin() * weight;
                        norm += weight;
                    }
                }
                let envelope = (i as f64 / 110.0)
                    .min((count - i - 1) as f64 / 500.0)
                    .min(1.0);
                let expected = (wave / norm * gain * envelope * f64::from(i16::MAX)) as i16;
                assert!(
                    expected.abs_diff(sample.unwrap()) <= 1,
                    "{pitch} at sample {i}"
                );
            }
        }
    }

    #[test]
    fn render_source_uses_squared_velocity_curve() {
        let SourceRender::Audio { wav, .. } = render_source(
            "score \"D\" { @tempo 120; timeline { part \"Flute\" { 1/2 c5 p; 1/2 c5 f; }; }; };",
        )
        .expect("playable score") else {
            panic!("expected audio preview");
        };
        let mut i = 12;
        let mut data: &[u8] = &[];
        while i + 8 <= wav.len() {
            let id = &wav[i..i + 4];
            let sz = u32::from_le_bytes(wav[i + 4..i + 8].try_into().unwrap()) as usize;
            if id == b"data" {
                data = &wav[i + 8..i + 8 + sz];
                break;
            }
            i += 8 + sz + (sz & 1);
        }
        let peak = |start: usize, end: usize| {
            data[start * 2..end * 2]
                .as_chunks::<2>()
                .0
                .iter()
                .map(|c| i16::from_le_bytes([c[0], c[1]]).unsigned_abs())
                .max()
                .unwrap_or(0)
        };
        let p_peak = f64::from(peak(5_500, 16_500));
        let f_peak = f64::from(peak(27_500, 38_500));
        assert!(
            f_peak > p_peak * 3.5,
            "expected f/p > 3.5, got {}",
            f_peak / p_peak
        );
    }
}
