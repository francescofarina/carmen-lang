//! Polyphonic audio-to-Carmen drafting using an 88-key Constant-Q onset detector.

use std::collections::BTreeMap;
#[cfg(not(target_arch = "wasm32"))]
use std::path::Path;

#[derive(Debug, Clone, PartialEq)]
pub struct AudioImport {
    pub source: String,
    pub warnings: Vec<String>,
}

#[derive(Debug, Clone, Copy)]
struct DetectedNote {
    midi: u8,
    start_sec: f64,
    end_sec: f64,
}

const MIDI_MIN: u8 = 21; // A0
const MIDI_MAX: u8 = 108; // C8
const NUM_KEYS: usize = (MIDI_MAX - MIDI_MIN + 1) as usize;
const CQT_Q: f64 = 28.0;
const HOP_SEC: f64 = 0.035;
const MIN_WIN_SEC: f64 = 0.040;
const MAX_WIN_SEC: f64 = 0.260;
const ONSET_JUMP_DB: f64 = 5.5;
const RELEASE_DROP_DB: f64 = 10.0;
const MAX_DURATION_SEC: f64 = 30.0 * 60.0;

#[cfg(not(target_arch = "wasm32"))]
pub fn import_audio_file(
    path: &Path,
    grid: Option<u16>,
    tempo_bpm: Option<f64>,
) -> Result<AudioImport, String> {
    let ext = path
        .extension()
        .and_then(|e| e.to_str())
        .map(|e| e.to_ascii_lowercase())
        .unwrap_or_default();
    let title = path
        .file_stem()
        .and_then(|s| s.to_str())
        .filter(|s| !s.trim().is_empty())
        .unwrap_or("Audio Draft");

    let (samples, sample_rate) = if ext == "wav" {
        read_wav_mono(path)?
    } else {
        decode_non_wav_mono(path, &ext)?
    };
    import_audio_samples(&samples, sample_rate, title, grid, tempo_bpm)
}

#[cfg(not(target_arch = "wasm32"))]
fn read_wav_mono(path: &Path) -> Result<(Vec<f32>, u32), String> {
    let reader = hound::WavReader::open(path).map_err(|e| format!("Could not open WAV: {e}"))?;
    let spec = reader.spec();
    let channels = spec.channels as usize;
    if channels == 0 || spec.sample_rate == 0 {
        return Err("WAV file has invalid channel count or sample rate".into());
    }
    let total_frames = reader.duration() as f64 / spec.sample_rate as f64;
    if total_frames > MAX_DURATION_SEC {
        return Err("Audio file exceeds the 30-minute import limit".into());
    }
    let mut mono = Vec::with_capacity(reader.duration() as usize);
    match spec.sample_format {
        hound::SampleFormat::Float => {
            let mut acc = 0.0f32;
            let mut c = 0usize;
            for sample in reader.into_samples::<f32>() {
                acc += sample.map_err(|e| format!("Invalid WAV sample: {e}"))?;
                c += 1;
                if c == channels {
                    mono.push(acc / channels as f32);
                    acc = 0.0;
                    c = 0;
                }
            }
        }
        hound::SampleFormat::Int => {
            let scale = (1u64 << (spec.bits_per_sample.saturating_sub(1).min(31))) as f32;
            let mut acc = 0.0f32;
            let mut c = 0usize;
            for sample in reader.into_samples::<i32>() {
                acc += sample.map_err(|e| format!("Invalid WAV sample: {e}"))? as f32 / scale;
                c += 1;
                if c == channels {
                    mono.push(acc / channels as f32);
                    acc = 0.0;
                    c = 0;
                }
            }
        }
    }
    Ok((mono, spec.sample_rate))
}

#[cfg(all(target_os = "macos", not(target_arch = "wasm32")))]
fn decode_non_wav_mono(path: &Path, ext: &str) -> Result<(Vec<f32>, u32), String> {
    if !matches!(ext, "mp3" | "m4a" | "aac" | "aiff" | "aif" | "flac") {
        return Err(format!(
            "Unsupported audio format '.{ext}'. Use WAV, MP3, M4A, AAC, AIFF, or FLAC."
        ));
    }
    struct TempFile(std::path::PathBuf);
    impl Drop for TempFile {
        fn drop(&mut self) {
            let _ = std::fs::remove_file(&self.0);
        }
    }
    let nanos = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map(|d| d.as_nanos())
        .unwrap_or(0);
    let temp = TempFile(std::env::temp_dir().join(format!(
        "carmen_audio_import_{}_{nanos}.wav",
        std::process::id()
    )));
    let status = std::process::Command::new("/usr/bin/afconvert")
        .args(["-f", "WAVE", "-d", "LEI16@44100"])
        .arg(path)
        .arg(&temp.0)
        .status()
        .map_err(|e| format!("Could not run afconvert: {e}"))?;
    if !status.success() {
        return Err(format!("afconvert failed to decode '{}'", path.display()));
    }
    read_wav_mono(&temp.0)
}

#[cfg(all(not(target_os = "macos"), not(target_arch = "wasm32")))]
fn decode_non_wav_mono(_path: &Path, ext: &str) -> Result<(Vec<f32>, u32), String> {
    Err(format!(
        "Decoding '.{ext}' requires macOS afconvert. Convert the file to WAV first."
    ))
}

pub fn import_audio_samples(
    samples: &[f32],
    sample_rate: u32,
    title: &str,
    grid: Option<u16>,
    tempo_bpm: Option<f64>,
) -> Result<AudioImport, String> {
    if sample_rate == 0 {
        return Err("Sample rate must be positive".into());
    }
    let grid = grid.unwrap_or(16);
    if !(1..=64).contains(&grid) {
        return Err("Grid size must be between 1 and 64 steps per whole note".into());
    }
    let bpm = tempo_bpm.unwrap_or(120.0);
    if !bpm.is_finite() || !(20.0..=300.0).contains(&bpm) {
        return Err("Tempo must be between 20 and 300 BPM".into());
    }
    if samples.len() as f64 / sample_rate as f64 > MAX_DURATION_SEC {
        return Err("Audio exceeds the 30-minute import limit".into());
    }

    // Downsample to ~11-16 kHz (still well above C8 = 4186 Hz) so 88-key CQT stays fast.
    let factor = (sample_rate / 11_025).max(1) as usize;
    let sr = sample_rate as f64 / factor as f64;
    let mono: Vec<f32> = if factor == 1 {
        samples.to_vec()
    } else {
        samples
            .chunks(factor)
            .map(|chunk| chunk.iter().sum::<f32>() / chunk.len() as f32)
            .collect()
    };

    let notes = detect_notes(&mono, sr);
    let mut warnings = vec![
        "Draft transcription from audio onset detection; review pitches, pedal, and voicing."
            .into(),
    ];
    if notes.is_empty() {
        warnings.push("No clear pitched onsets were detected above the noise floor.".into());
    }
    let source = render_carmen_source(title, bpm, grid, &notes);
    #[cfg(not(target_arch = "wasm32"))]
    {
        match crate::run(&source) {
            Ok(crate::Value::Score(_)) => {}
            Ok(_) => return Err("Audio import did not generate a Carmen score".into()),
            Err(err) => return Err(format!("Generated Carmen score: {err}")),
        }
    }
    Ok(AudioImport { source, warnings })
}

fn gcd(mut a: u64, mut b: u64) -> u64 {
    while b != 0 {
        let t = b;
        b = a % b;
        a = t;
    }
    a.max(1)
}

fn push_event_steps(out: &mut String, steps: u64, grid: u16, body: &str) {
    let max_chunk = 4 * u64::from(grid);
    let mut rem = steps;
    while rem > 0 {
        let chunk = rem.min(max_chunk);
        let g = gcd(chunk, u64::from(grid));
        let n = chunk / g;
        let d = u64::from(grid) / g;
        out.push_str(&format!("      {n}/{d} {body};\n"));
        rem -= chunk;
    }
}

fn detect_notes(samples: &[f32], sr: f64) -> Vec<DetectedNote> {
    let hop = (HOP_SEC * sr).round().max(1.0) as usize;
    if samples.len() < hop {
        return Vec::new();
    }

    let freqs: [f64; NUM_KEYS] = std::array::from_fn(|k| {
        let midi = MIDI_MIN as f64 + k as f64;
        440.0 * 2.0f64.powf((midi - 69.0) / 12.0)
    });
    let wins: [usize; NUM_KEYS] = std::array::from_fn(|k| {
        let raw = (CQT_Q * sr / freqs[k]).round();
        raw.clamp(MIN_WIN_SEC * sr, MAX_WIN_SEC * sr) as usize
    });
    let hann: Vec<Vec<f64>> = wins
        .iter()
        .map(|&n| {
            (0..n)
                .map(|i| 0.5 * (1.0 - (2.0 * std::f64::consts::PI * i as f64 / n as f64).cos()))
                .collect()
        })
        .collect();

    let num_frames = samples.len().saturating_sub(hop) / hop + 1;
    let mut db_frames: Vec<[f64; NUM_KEYS]> = Vec::with_capacity(num_frames);
    let mut global_peak = -120.0f64;

    for frame_idx in 0..num_frames {
        let center = frame_idx * hop;
        let mut frame = [-120.0f64; NUM_KEYS];
        for k in 0..NUM_KEYS {
            let win = wins[k];
            if center + win > samples.len() {
                continue;
            }
            let omega = 2.0 * std::f64::consts::PI * freqs[k] / sr;
            let cos_w = omega.cos();
            let sin_w = omega.sin();
            let (mut re, mut im) = (0.0f64, 0.0f64);
            let (mut c, mut s) = (1.0f64, 0.0f64);
            let w = &hann[k];
            let slice = &samples[center..center + win];
            let mut weight_sum = 0.0f64;
            for (&x, &hw) in slice.iter().zip(w.iter()) {
                let wx = x as f64 * hw;
                re += wx * c;
                im -= wx * s;
                let next_c = c * cos_w - s * sin_w;
                let next_s = s * cos_w + c * sin_w;
                c = next_c;
                s = next_s;
                weight_sum += hw;
            }
            let mag = (re.hypot(im) * 2.0 / weight_sum.max(1.0)).max(1e-6);
            let db = 20.0 * mag.log10();
            frame[k] = db;
            if db > global_peak {
                global_peak = db;
            }
        }
        db_frames.push(frame);
    }

    if global_peak < -80.0 {
        return Vec::new();
    }
    let min_db = (global_peak - 36.0).max(-56.0);

    let mut active: [Option<(usize, f64)>; NUM_KEYS] = [None; NUM_KEYS];
    let mut last_onset: [Option<usize>; NUM_KEYS] = [None; NUM_KEYS];
    let mut notes = Vec::new();

    for f in 0..db_frames.len() {
        let raw = &db_frames[f];
        let prev = if f > 0 { &db_frames[f - 1] } else { raw };

        for k in 0..NUM_KEYS {
            let db = raw[k];
            // Close active note on release drop.
            if let Some((start_f, peak)) = active[k] {
                let new_peak = peak.max(db);
                active[k] = Some((start_f, new_peak));
                if db < new_peak - RELEASE_DROP_DB || db < min_db - 4.0 {
                    notes.push(DetectedNote {
                        midi: MIDI_MIN + k as u8,
                        start_sec: start_f as f64 * hop as f64 / sr,
                        end_sec: (f.max(start_f + 1)) as f64 * hop as f64 / sr,
                    });
                    active[k] = None;
                }
            }

            if db < min_db {
                continue;
            }
            let jump = if f == 0 { db - min_db } else { db - prev[k] };
            if jump < ONSET_JUMP_DB {
                continue;
            }
            if last_onset[k].is_some_and(|prev_f| f.saturating_sub(prev_f) < 2) {
                continue;
            }
            // Adjacent-semitone spectral leakage suppression (> 6 dB).
            let left_strong = k > 0 && raw[k - 1] > db + 6.0;
            let right_strong = k + 1 < NUM_KEYS && raw[k + 1] > db + 6.0;
            if left_strong || right_strong {
                continue;
            }
            // Overtone suppression (+12, +19, +24, +28 semitones below k).
            let is_overtone = [12usize, 19, 24, 28].iter().any(|&interval| {
                k >= interval && {
                    let fk = k - interval;
                    raw[fk] >= min_db && db <= raw[fk] - 2.0
                }
            });
            if is_overtone {
                continue;
            }

            // Re-articulate if already active.
            if let Some((start_f, _)) = active[k].take() {
                notes.push(DetectedNote {
                    midi: MIDI_MIN + k as u8,
                    start_sec: start_f as f64 * hop as f64 / sr,
                    end_sec: (f.max(start_f + 1)) as f64 * hop as f64 / sr,
                });
            }
            active[k] = Some((f, db));
            last_onset[k] = Some(f);
        }
    }

    let end_sec = db_frames.len() as f64 * hop as f64 / sr;
    for (k, slot) in active.into_iter().enumerate() {
        if let Some((start_f, _)) = slot {
            notes.push(DetectedNote {
                midi: MIDI_MIN + k as u8,
                start_sec: start_f as f64 * hop as f64 / sr,
                end_sec: end_sec.max((start_f + 1) as f64 * hop as f64 / sr),
            });
        }
    }
    notes.sort_by(|a, b| {
        a.start_sec
            .total_cmp(&b.start_sec)
            .then_with(|| a.midi.cmp(&b.midi))
    });
    notes
}

fn midi_to_carmen(midi: u8) -> String {
    const NAMES: [&str; 12] = [
        "c", "cs", "d", "ds", "e", "f", "fs", "g", "gs", "a", "as", "b",
    ];
    let octave = (midi as i32 / 12) - 1;
    format!("{}{}", NAMES[(midi % 12) as usize], octave)
}

fn render_staff_events(notes: &[DetectedNote], bpm: f64, grid: u16, total_steps: u64) -> String {
    let mut out = String::new();
    let mut cursor = 0u64;
    if !notes.is_empty() {
        let steps_per_sec = bpm / 60.0 / 4.0 * f64::from(grid);
        let mut by_step: BTreeMap<u64, Vec<u8>> = BTreeMap::new();
        let mut last_end = 0u64;
        for n in notes {
            let step = (n.start_sec * steps_per_sec).round().max(0.0) as u64;
            let end = ((n.end_sec * steps_per_sec).round() as u64).max(step + 1);
            last_end = last_end.max(end);
            let group = by_step.entry(step).or_default();
            if !group.contains(&n.midi) {
                group.push(n.midi);
            }
        }
        let steps: Vec<(u64, Vec<u8>)> = by_step.into_iter().collect();
        for (idx, (step, mut pitches)) in steps.iter().cloned().enumerate() {
            if step > cursor {
                push_event_steps(&mut out, step - cursor, grid, "~");
            }
            let next_step = steps.get(idx + 1).map_or(last_end, |(s, _)| *s);
            let dur = next_step.saturating_sub(step).max(1);
            pitches.sort_unstable();
            if pitches.len() == 1 {
                push_event_steps(&mut out, dur, grid, &midi_to_carmen(pitches[0]));
            } else {
                let chord = format!(
                    "({})",
                    pitches
                        .iter()
                        .map(|&m| midi_to_carmen(m))
                        .collect::<Vec<_>>()
                        .join(", ")
                );
                push_event_steps(&mut out, dur, grid, &chord);
            }
            cursor = step + dur;
        }
    }
    if total_steps > cursor {
        push_event_steps(&mut out, total_steps - cursor, grid, "~");
    } else if out.is_empty() {
        push_event_steps(&mut out, u64::from(grid), grid, "~");
    }
    out
}

fn render_carmen_source(title: &str, bpm: f64, grid: u16, notes: &[DetectedNote]) -> String {
    let escaped = title.replace('\\', "\\\\").replace('"', "\\\"");
    let rh: Vec<_> = notes.iter().copied().filter(|n| n.midi >= 60).collect();
    let lh: Vec<_> = notes.iter().copied().filter(|n| n.midi < 60).collect();
    let steps_per_sec = bpm / 60.0 / 4.0 * f64::from(grid);
    let total_steps = notes
        .iter()
        .map(|n| {
            let s = (n.start_sec * steps_per_sec).round().max(0.0) as u64;
            ((n.end_sec * steps_per_sec).round() as u64).max(s + 1)
        })
        .max()
        .unwrap_or(u64::from(grid));
    let bpm_str = if bpm.fract() == 0.0 {
        format!("{}", bpm as i64)
    } else {
        format!("{bpm:.1}")
    };
    format!(
        "// Drafted from audio onset detection — review pitches, rhythms, and dynamics.\n\
score \"{escaped}\" {{\n\
  timeline {{\n\
    @tempo {bpm_str};\n\
    @time_signature 4/4;\n\n\
    part \"Piano\" {{\n\
      @instrument \"piano\";\n\n\
      staff 1 {{\n\
        @clef \"treble\";\n\
{}\
      }};\n\n\
      staff 2 {{\n\
        @clef \"bass\";\n\
{}\
      }};\n\
    }};\n\
  }};\n\
}};\n",
        render_staff_events(&rh, bpm, grid, total_steps),
        render_staff_events(&lh, bpm, grid, total_steps),
    )
}
