//! Shared stereo score renderer for Studio and WAV export.

use crate::core::{MetadataValue, MidiEvent, Part, Score, SynthSettings};
use crate::errors::Result;
use crate::exporter::Exporter;
use crate::performance::{invalid, Performance};
use crate::soundfont::{project_bank, SampleControl, SampleControlKind, SampleNote, SampleTrack};
use std::collections::HashMap;
use std::io::Write;
use std::ops::Range;
use std::path::Path;
use std::sync::Mutex;

pub const SAMPLE_RATE: u32 = 44_100;
const BLOCK: usize = 8192;

pub(crate) struct WavExporter<'a> {
    pub project: Option<&'a Path>,
}

impl Exporter for WavExporter<'_> {
    fn export(&self, score: &Score, output: &mut dyn Write) -> Result<()> {
        let performance = Performance::for_delivery(score)?;
        AudioRender::in_project(
            score,
            &performance,
            0.0..performance.length.to_f64(),
            |_| true,
            self.project,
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
    expression: Vec<(i64, f64)>,
    left: bool,
    envelope: Envelope,
    partials: Vec<(f64, f64)>,
}

impl Tone {
    fn gain_at(&self, frame: i64) -> f64 {
        let next = self.expression.partition_point(|(at, _)| *at <= frame);
        match (
            next.checked_sub(1).and_then(|i| self.expression.get(i)),
            self.expression.get(next),
        ) {
            (Some(&(start, from)), Some(&(end, to))) => {
                from + (to - from) * ((frame - start) as f64 / (end - start) as f64)
            }
            (Some(&(_, gain)), None) => gain,
            _ => 1.0,
        }
    }
}

/// A prepared audition region. Buffers can be rendered independently and in any order.
pub struct AudioRender {
    frames: usize,
    tones: Vec<Tone>,
    latest_ends: Vec<i64>,
    sampled: Vec<Mutex<SampleTrack>>,
}

impl AudioRender {
    /// Use whole-note offsets and a predicate over the evaluated performance tracks.
    pub fn new(
        score: &Score,
        performance: &Performance,
        range: Range<f64>,
        audible: impl Fn(usize) -> bool,
    ) -> Result<Self> {
        Self::in_project(score, performance, range, audible, None)
    }

    /// Resolve any sampled instruments relative to the canonical directory of the score entry.
    pub fn in_project(
        score: &Score,
        performance: &Performance,
        range: Range<f64>,
        audible: impl Fn(usize) -> bool,
        project: Option<&Path>,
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
        let mut sampled = Vec::new();
        let mut banks = HashMap::new();
        let parts = score.timelines().flat_map(|(timeline, _)| &timeline.parts);
        for (index, (part, track)) in parts.zip(&performance.tracks).enumerate() {
            if !audible(index) {
                continue;
            }
            let frame = |time: crate::common::fraction::Fraction| {
                ((clock.seconds(time.to_f64()) - origin) * rate).round() as i64
            };
            let default_program = part
                .instrument
                .as_deref()
                .or(part.name.as_deref())
                .and_then(named_program);
            let choice = part.soundfont();
            let mut sample_notes = Vec::new();
            let mut sample_controls = Vec::new();
            if choice.is_some() {
                for &(time, event) in &track.midi_events {
                    let t = time.to_f64();
                    if t > range.end || t < range.start - 1.0 {
                        continue;
                    }
                    let at = frame(time).max(0);
                    let kind = match event {
                        MidiEvent::Control(cc, val) => SampleControlKind::Control(cc, val),
                        MidiEvent::Bend(val) => SampleControlKind::Bend(val),
                        MidiEvent::Program(prog) => SampleControlKind::Program(prog),
                    };
                    sample_controls.push(SampleControl { at, kind });
                }
            }
            for note in &track.notes {
                if note.sounding_end.to_f64() <= range.start || note.start.to_f64() >= range.end {
                    continue;
                }
                let start = frame(note.start);
                let end = frame(note.sounding_end);
                if end <= start {
                    continue;
                }
                if choice.is_some() {
                    sample_notes.push(SampleNote {
                        start,
                        end,
                        key: note.midi,
                        cents: note.pitch.cents(),
                        velocity: note.velocity,
                    });
                    if !note.expression.is_empty() {
                        let expr_frames: Vec<(i64, f64)> = note
                            .expression
                            .iter()
                            .map(|&(t, gain)| (frame(t), gain))
                            .collect();
                        let mut f = start.max(0);
                        while f <= end {
                            let next = expr_frames.partition_point(|(at, _)| *at <= f);
                            let gain = match (
                                next.checked_sub(1).and_then(|i| expr_frames.get(i)),
                                expr_frames.get(next),
                            ) {
                                (Some(&(s, g0)), Some(&(e, g1))) if e > s => {
                                    g0 + (g1 - g0) * ((f - s) as f64 / (e - s) as f64)
                                }
                                (Some(&(_, g)), _) => g,
                                _ => 1.0,
                            };
                            let cc_val = (gain * 100.0).round().clamp(1.0, 127.0) as u8;
                            sample_controls.push(SampleControl {
                                at: f,
                                kind: SampleControlKind::Control(11, cc_val),
                            });
                            if f == end {
                                break;
                            }
                            f = (f + 512).min(end);
                        }
                        sample_controls.push(SampleControl {
                            at: end,
                            kind: SampleControlKind::Control(11, 100),
                        });
                    }
                    continue;
                }
                let program = track
                    .programs
                    .range(..=note.start)
                    .next_back()
                    .map(|(_, &program)| program)
                    .or(default_program);
                let pitch = f64::from(note.midi) + f64::from(note.pitch.cents()) / 100.0;
                let hz = 440.0 * 2.0_f64.powf((pitch - 69.0) / 12.0);
                let left = index % 2 == 0;
                let (envelope, partials) = instrument(
                    part,
                    if note.pizzicato { Some(45) } else { program },
                    hz,
                    left,
                );
                tones.push(Tone {
                    start,
                    end,
                    step: std::f64::consts::TAU * hz / rate,
                    level: f64::from(note.velocity) / 127.0 * 0.18,
                    expression: note
                        .expression
                        .iter()
                        .map(|&(time, gain)| (frame(time), gain))
                        .collect(),
                    left,
                    envelope,
                    partials,
                });
            }
            if let Some(choice) = choice.filter(|_| !sample_notes.is_empty()) {
                let bank = project_bank(project, choice, &mut banks)?;
                sampled.push(Mutex::new(SampleTrack::new(
                    &bank,
                    choice.clone(),
                    sample_notes,
                    sample_controls,
                )?));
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
            sampled,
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
                let sample = (tone.level * tone.gain_at(frame) * envelope * wave) as f32;
                let index = (frame - first) as usize;
                left[index] += sample * if tone.left { 1.0 } else { 0.64 };
                right[index] += sample * if tone.left { 0.64 } else { 1.0 };
            }
        }
        for track in &self.sampled {
            track
                .lock()
                .unwrap_or_else(|poisoned| poisoned.into_inner())
                .mix(
                    start,
                    &mut left[..length],
                    &mut right[..length],
                    self.frames,
                );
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
    let fallback = [1.0, if left { 0.25 } else { 0.4 }];
    let (attack, decay, sustain, release, default) = match program {
        // Program bytes are zero-based. The shape is attack, decay, sustain, release and partial amplitudes.
        Some(0..=3) => (3.0, 450.0, 0.24, 38.0, &[1.0, 0.63, 0.27, 0.15, 0.06][..]),
        Some(4..=7) => (2.0, 310.0, 0.26, 24.0, &[1.0, 0.14, 0.46, 0.07, 0.20][..]),
        Some(8..=15) => (
            1.5,
            210.0,
            0.09,
            50.0,
            &[1.0, 0.03, 0.10, 0.52, 0.04, 0.09][..],
        ),
        Some(16..=23) => (8.0, 0.0, 1.0, 16.0, &[1.0, 0.52, 0.06, 0.21][..]),
        Some(24..=31 | 45) => (2.5, 180.0, 0.17, 26.0, &[1.0, 0.44, 0.54, 0.22, 0.18][..]),
        Some(32..=39) => (4.0, 290.0, 0.40, 30.0, &[1.0, 0.72, 0.09, 0.09][..]),
        Some(40..=41 | 44 | 48..=51) => (
            63.0,
            75.0,
            0.90,
            56.0,
            &[1.0, 0.73, 0.56, 0.28, 0.25, 0.14][..],
        ),
        Some(42..=43) => (
            78.0,
            90.0,
            0.90,
            64.0,
            &[1.0, 0.36, 0.62, 0.11, 0.22, 0.09][..],
        ),
        Some(46..=47) => (3.0, 475.0, 0.16, 49.0, &[1.0, 0.29, 0.16, 0.09][..]),
        Some(52..=55) => (53.0, 0.0, 1.0, 54.0, &[1.0, 0.33, 0.53, 0.06][..]),
        Some(56..=63) => (
            19.0,
            80.0,
            0.82,
            24.0,
            &[1.0, 0.95, 0.62, 0.46, 0.32, 0.14][..],
        ),
        Some(71) => (
            27.0,
            65.0,
            0.94,
            36.0,
            &[1.0, 0.045, 0.57, 0.034, 0.21, 0.06][..],
        ),
        Some(64..=70) => (
            24.0,
            90.0,
            0.88,
            34.0,
            &[1.0, 0.22, 0.71, 0.14, 0.24, 0.11][..],
        ),
        Some(72..=79) => (34.0, 0.0, 1.0, 40.0, &[1.0, 0.12, 0.025, 0.014][..]),
        Some(80..=103) => (14.0, 0.0, 1.0, 37.0, &[1.0, 0.44, 0.33, 0.25, 0.19][..]),
        Some(104..=119) => (3.0, 245.0, 0.22, 35.0, &[1.0, 0.36, 0.21, 0.40][..]),
        _ => (290.0 / 44.1, 0.0, 1.0, 1500.0 / 44.1, &fallback[..]),
    };
    let frames = |ms| ms * f64::from(SAMPLE_RATE) / 1000.0;
    let envelope = settings.map_or(
        Envelope {
            attack: frames(attack),
            decay: frames(decay),
            sustain,
            release: frames(release),
        },
        |settings: &SynthSettings| Envelope {
            attack: frames(settings.attack_ms),
            decay: frames(settings.decay_ms),
            sustain: settings.sustain,
            release: frames(settings.release_ms),
        },
    );
    let from = harmonics.unwrap_or(default);
    let target = settings
        .filter(|settings| !settings.target.is_empty())
        .map(|settings| settings.target.as_slice());
    let normal = if harmonics.is_some() {
        from.iter().sum::<f64>().max(1.0)
    } else if program.is_some() {
        // Match the useful listening level of single-part tones without flattening their dynamics.
        from.iter()
            .map(|level| level * level)
            .sum::<f64>()
            .sqrt()
            .max(1.0)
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

fn named_program(instrument: &str) -> Option<u8> {
    Some(match instrument.trim().to_ascii_lowercase().as_str() {
        "piano" | "grand piano" | "acoustic grand piano" => 0,
        "electric piano" => 4,
        "harpsichord" => 6,
        "celesta" => 8,
        "glockenspiel" => 9,
        "vibraphone" => 11,
        "marimba" => 12,
        "xylophone" => 13,
        "organ" => 19,
        "guitar" | "acoustic guitar" => 24,
        "bass" | "acoustic bass" => 32,
        "violin" | "violins" => 40,
        "viola" | "violas" => 41,
        "cello" | "cellos" | "violoncello" => 42,
        "double bass" | "contrabass" => 43,
        "pizzicato strings" => 45,
        "harp" => 46,
        "timpani" => 47,
        "strings" | "string ensemble" => 48,
        "choir" => 52,
        "trumpet" => 56,
        "trombone" => 57,
        "tuba" => 58,
        "horn" | "french horn" => 60,
        "brass" => 61,
        "saxophone" | "alto sax" => 65,
        "oboe" => 68,
        "english horn" | "cor anglais" => 69,
        "bassoon" => 70,
        "clarinet" => 71,
        "piccolo" => 72,
        "flute" => 73,
        "recorder" => 74,
        _ => return None,
    })
}
