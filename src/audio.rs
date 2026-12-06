//! Shared stereo score renderer for Studio and WAV export.

use crate::core::{MetadataValue, Part, Score, SynthSettings};
use crate::errors::Result;
use crate::exporter::Exporter;
use crate::performance::{invalid, Performance};
use std::io::Write;
use std::ops::Range;

pub const SAMPLE_RATE: u32 = 44_100;
const BLOCK: usize = 8192;

pub(crate) struct WavExporter;

impl Exporter for WavExporter {
    fn export(&self, score: &Score, output: &mut dyn Write) -> Result<()> {
        let performance = Performance::from_score(score)?;
        AudioRender::new(
            score,
            &performance,
            0.0..performance.length.to_f64(),
            |_| true,
        )?
        .write_wav(output)
    }

    fn file_extension(&self) -> &'static str {
        "wav"
    }

    fn format_name(&self) -> &'static str {
        "WAV"
    }
}

pub(crate) struct Clock(Vec<(f64, f64, f64)>);

impl Clock {
    pub(crate) fn new(performance: &Performance) -> Self {
        let mut times = vec![(0.0, 0.0, 2.0)];
        for (at, micros) in &performance.tempos {
            let at = at.to_f64();
            let (from, elapsed, rate) = *times.last().unwrap();
            times.push((
                at,
                elapsed + (at - from) * rate,
                4.0 * f64::from(*micros) / 1_000_000.0,
            ));
        }
        Self(times)
    }

    pub(crate) fn seconds(&self, time: f64) -> f64 {
        let index = self
            .0
            .partition_point(|&(at, _, _)| at <= time)
            .saturating_sub(1);
        let (from, elapsed, rate) = self.0[index];
        elapsed + (time - from) * rate
    }
}

struct Envelope {
    attack: f64,
    decay: f64,
    sustain: f64,
    release: f64,
}

impl Envelope {
    fn gain(&self, elapsed: f64, remaining: f64) -> f64 {
        let climb = if self.attack > 0.0 {
            (elapsed / self.attack).min(1.0)
        } else {
            1.0
        };
        let decay = if elapsed < self.attack {
            1.0
        } else if self.decay > 0.0 {
            let progress = ((elapsed - self.attack) / self.decay).min(1.0);
            1.0 + (self.sustain - 1.0) * progress
        } else {
            self.sustain
        };
        let release = if self.release > 0.0 {
            remaining / self.release
        } else {
            1.0
        };
        (climb * decay).min(release)
    }
}

struct Tone {
    start: i64,
    end: i64,
    step: f64,
    level: f64,
    left: bool,
    envelope: Envelope,
    partials: Vec<(f64, f64)>,
}

/// A prepared audition region. Buffers can be rendered independently and in any order.
pub struct AudioRender {
    frames: usize,
    tones: Vec<Tone>,
    latest_ends: Vec<i64>,
}

impl AudioRender {
    /// Use whole-note offsets and a predicate over the evaluated performance tracks.
    pub fn new(
        score: &Score,
        performance: &Performance,
        range: Range<f64>,
        audible: impl Fn(usize) -> bool,
    ) -> Result<Self> {
        if !range.start.is_finite()
            || !range.end.is_finite()
            || range.start < 0.0
            || range.end > performance.length.to_f64() + 1e-8
            || range.end <= range.start
        {
            return Err(invalid("The audition range is outside the score"));
        }
        let rate = f64::from(SAMPLE_RATE);
        let clock = Clock::new(performance);
        let origin = clock.seconds(range.start);
        let frames = ((clock.seconds(range.end) - origin) * rate).ceil();
        if !(1.0..i64::MAX as f64).contains(&frames) {
            return Err(invalid("The audition range has no playable duration"));
        }
        let frames = frames as usize;
        let mut tones = Vec::new();
        let parts = score.timelines().flat_map(|(timeline, _)| &timeline.parts);
        for (index, (part, track)) in parts.zip(&performance.tracks).enumerate() {
            if !audible(index) {
                continue;
            }
            for note in &track.notes {
                if note.sounding_end.to_f64() <= range.start || note.start.to_f64() >= range.end {
                    continue;
                }
                let start = ((clock.seconds(note.start.to_f64()) - origin) * rate).round() as i64;
                let end =
                    ((clock.seconds(note.sounding_end.to_f64()) - origin) * rate).round() as i64;
                if end <= start {
                    continue;
                }
                let program = track
                    .programs
                    .range(..=note.start)
                    .next_back()
                    .map(|(_, &program)| program);
                let pitch = f64::from(note.midi) + f64::from(note.pitch.cents()) / 100.0;
                let hz = 440.0 * 2.0_f64.powf((pitch - 69.0) / 12.0);
                let left = index % 2 == 0;
                let (envelope, partials) = instrument(part, program, hz, left);
                tones.push(Tone {
                    start,
                    end,
                    step: std::f64::consts::TAU * hz / rate,
                    level: f64::from(note.velocity) / 127.0 * 0.18,
                    left,
                    envelope,
                    partials,
                });
            }
        }
        tones.sort_by_key(|tone| tone.start);
        let mut latest = i64::MIN;
        let latest_ends = tones
            .iter()
            .map(|tone| {
                latest = latest.max(tone.end);
                latest
            })
            .collect();
        Ok(Self {
            frames,
            tones,
            latest_ends,
        })
    }

    pub fn frame_count(&self) -> usize {
        self.frames
    }

    /// Write the requested frames to the leading portion of two equally sized channel buffers.
    pub fn fill(&self, start: usize, left: &mut [f32], right: &mut [f32]) -> usize {
        let length = left
            .len()
            .min(right.len())
            .min(self.frames.saturating_sub(start));
        if length == 0 {
            return 0;
        }
        left[..length].fill(0.0);
        right[..length].fill(0.0);
        let first = start as i64;
        let last = (start + length) as i64;
        let begin = self.latest_ends.partition_point(|&end| end <= first);
        for tone in &self.tones[begin..] {
            if tone.start >= last {
                break;
            }
            for frame in first.max(tone.start)..last.min(tone.end) {
                let age = (frame - tone.start) as f64;
                let tail = (tone.end - frame - 1) as f64;
                let fraction = age / (tone.end - tone.start) as f64;
                let phase = tone.step * age;
                let envelope = tone
                    .envelope
                    .gain(age, tail)
                    .min((frame + 1) as f64 / 160.0)
                    .min((self.frames as i64 - frame - 1) as f64 / 160.0);
                let wave: f64 = tone
                    .partials
                    .iter()
                    .enumerate()
                    .filter(|(_, (from, target))| *from != 0.0 || *target != 0.0)
                    .map(|(index, (from, target))| {
                        (from + (target - from) * fraction) * ((index + 1) as f64 * phase).sin()
                    })
                    .sum();
                let sample = (tone.level * envelope * wave) as f32;
                let index = (frame - first) as usize;
                left[index] += sample * if tone.left { 1.0 } else { 0.64 };
                right[index] += sample * if tone.left { 0.64 } else { 1.0 };
            }
        }
        for sample in left[..length].iter_mut().chain(&mut right[..length]) {
            *sample = sample.clamp(-1.0, 1.0);
        }
        length
    }

    /// Stream a stereo Float32 RIFF/WAVE file without buffering the complete piece.
    pub fn write_wav(&self, output: &mut dyn Write) -> Result<()> {
        let size = u32::try_from(self.frames.saturating_mul(8))
            .ok()
            .filter(|size| *size <= u32::MAX - 48)
            .ok_or_else(|| {
                invalid("The render is too large for WAV. Export a movement or player.")
            })?;
        let failure = |error| invalid(format!("Could not write audio: {error}"));
        let mut header = b"RIFF".to_vec();
        header.extend((size + 48).to_le_bytes());
        header.extend(b"WAVEfmt ");
        header.extend(16_u32.to_le_bytes());
        header.extend(3_u16.to_le_bytes());
        header.extend(2_u16.to_le_bytes());
        header.extend(SAMPLE_RATE.to_le_bytes());
        header.extend((SAMPLE_RATE * 8).to_le_bytes());
        header.extend(8_u16.to_le_bytes());
        header.extend(32_u16.to_le_bytes());
        header.extend(b"fact");
        header.extend(4_u32.to_le_bytes());
        header.extend((self.frames as u32).to_le_bytes());
        header.extend(b"data");
        header.extend(size.to_le_bytes());
        output.write_all(&header).map_err(failure)?;
        let mut left = vec![0.0; BLOCK];
        let mut right = vec![0.0; BLOCK];
        let mut bytes = Vec::with_capacity(BLOCK * 8);
        for position in (0..self.frames).step_by(BLOCK) {
            let count = self.fill(position, &mut left, &mut right);
            bytes.clear();
            for (&left, &right) in left[..count].iter().zip(&right[..count]) {
                bytes.extend(left.to_le_bytes());
                bytes.extend(right.to_le_bytes());
            }
            output.write_all(&bytes).map_err(failure)?;
        }
        Ok(())
    }
}

fn instrument(
    part: &Part,
    program: Option<u8>,
    hz: f64,
    left: bool,
) -> (Envelope, Vec<(f64, f64)>) {
    let (attack, second, third) = match program {
        Some(24..=39) => (110.0, 0.38, 0.18),
        Some(40..=55) => (1350.0, 0.42, 0.25),
        Some(56..=63) => (420.0, 0.6, 0.34),
        Some(64..=71) => (360.0, 0.14, 0.38),
        Some(72..=79) => (620.0, 0.1, 0.04),
        None => (290.0, if left { 0.25 } else { 0.4 }, 0.0),
        _ => (280.0, 0.28, 0.12),
    };
    let harmonics = part
        .context_changes
        .iter()
        .rev()
        .find_map(|change| match &change.value {
            MetadataValue::Harmonics(values) => Some(values.as_slice()),
            _ => None,
        });
    let settings = part
        .context_changes
        .iter()
        .rev()
        .find_map(|change| match &change.value {
            MetadataValue::Synth(settings) => Some(settings),
            _ => None,
        });
    let frames = |ms| ms * f64::from(SAMPLE_RATE) / 1000.0;
    let envelope = settings.map_or(
        Envelope {
            attack,
            decay: 0.0,
            sustain: 1.0,
            release: 1500.0,
        },
        |settings: &SynthSettings| Envelope {
            attack: frames(settings.attack_ms),
            decay: frames(settings.decay_ms),
            sustain: settings.sustain,
            release: frames(settings.release_ms),
        },
    );
    let default = [1.0, second, third];
    let from = harmonics.unwrap_or(&default);
    let target = settings
        .filter(|settings| !settings.target.is_empty())
        .map(|settings| settings.target.as_slice());
    let normal = if harmonics.is_some() {
        from.iter().sum::<f64>().max(1.0)
    } else {
        1.0
    };
    let target_normal = target.map_or(normal, |target| target.iter().sum::<f64>().max(1.0));
    let cutoff = settings.map_or(0.0, |settings| settings.lowpass_hz);
    let partials = (0..from.len().max(target.map_or(0, <[f64]>::len)))
        .map(|index| {
            let frequency = (index + 1) as f64 * hz;
            let gain = if frequency >= f64::from(SAMPLE_RATE) / 2.0 {
                0.0
            } else if cutoff > 0.0 {
                1.0 / (frequency / cutoff).hypot(1.0)
            } else {
                1.0
            };
            let start = from.get(index).copied().unwrap_or(0.0) / normal;
            let end = target.map_or(start, |values| {
                values.get(index).copied().unwrap_or(0.0) / target_normal
            });
            (start * gain, end * gain)
        })
        .collect();
    (envelope, partials)
}
