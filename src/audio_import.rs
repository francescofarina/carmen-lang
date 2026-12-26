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

#[cfg(not(target_arch = "wasm32"))]
fn read_extended_f64(bytes: &[u8]) -> Option<f64> {
    if bytes.len() < 10 {
        return None;
    }
    let sign = (bytes[0] & 0x80) != 0;
    let exp = ((i32::from(bytes[0] & 0x7f)) << 8) | i32::from(bytes[1]);
    let mantissa = u64::from_be_bytes([
        bytes[2], bytes[3], bytes[4], bytes[5], bytes[6], bytes[7], bytes[8], bytes[9],
    ]);
    let mag = if exp == 0 && mantissa == 0 {
        0.0
    } else if exp == 0x7fff {
        return None;
    } else {
        (mantissa as f64 / (1u64 << 63) as f64) * 2.0f64.powi(exp - 16383)
    };
    Some(if sign { -mag } else { mag })
}

#[cfg(not(target_arch = "wasm32"))]
fn read_aiff_bytes(bytes: &[u8]) -> Result<(Vec<f32>, u32), String> {
    if bytes.len() < 12 || &bytes[0..4] != b"FORM" {
        return Err("Invalid AIFF header".into());
    }
    let form_type = &bytes[8..12];
    if form_type == b"AIFC" {
        return Err("Compressed AIFF-C requires external decoding".into());
    }
    if form_type != b"AIFF" {
        return Err("Unsupported AIFF form type".into());
    }
    let mut channels = 0usize;
    let mut num_frames = 0usize;
    let mut sample_size = 0u16;
    let mut sample_rate = 0u32;
    let mut comm_seen = false;
    let mut ssnd_slice: Option<&[u8]> = None;

    let mut pos = 12usize;
    while pos + 8 <= bytes.len() {
        let id = &bytes[pos..pos + 4];
        let size = u32::from_be_bytes([
            bytes[pos + 4],
            bytes[pos + 5],
            bytes[pos + 6],
            bytes[pos + 7],
        ]) as usize;
        pos += 8;
        if pos.saturating_add(size) > bytes.len() {
            return Err("Truncated AIFF chunk".into());
        }
        let body = &bytes[pos..pos + size];
        match id {
            b"COMM" => {
                if body.len() < 18 {
                    return Err("Invalid AIFF COMM chunk".into());
                }
                channels = u16::from_be_bytes([body[0], body[1]]) as usize;
                num_frames = u32::from_be_bytes([body[2], body[3], body[4], body[5]]) as usize;
                sample_size = u16::from_be_bytes([body[6], body[7]]);
                let sr = read_extended_f64(&body[8..18])
                    .filter(|sr| sr.is_finite() && *sr >= 1.0 && *sr <= f64::from(u32::MAX))
                    .ok_or("Invalid AIFF sample rate")?;
                sample_rate = sr.round() as u32;
                if channels == 0 || sample_rate == 0 || !matches!(sample_size, 8 | 16 | 24 | 32) {
                    return Err("Unsupported AIFF channel count, sample rate, or bit depth".into());
                }
                if num_frames as f64 / f64::from(sample_rate) > MAX_DURATION_SEC {
                    return Err("Audio file exceeds the 30-minute import limit".into());
                }
                comm_seen = true;
            }
            b"SSND" => {
                if body.len() < 8 {
                    return Err("Invalid AIFF SSND chunk".into());
                }
                let offset = u32::from_be_bytes([body[0], body[1], body[2], body[3]]) as usize;
                if 8usize.saturating_add(offset) > body.len() {
                    return Err("Truncated AIFF SSND offset".into());
                }
                ssnd_slice = Some(&body[8 + offset..]);
            }
            _ => {}
        }
        pos += size + (size & 1);
    }

    if !comm_seen {
        return Err("AIFF file is missing a COMM chunk".into());
    }
    let data = ssnd_slice.ok_or("AIFF file is missing an SSND chunk")?;
    let bytes_per_sample = usize::from(sample_size / 8);
    let expected = num_frames
        .checked_mul(channels)
        .and_then(|n| n.checked_mul(bytes_per_sample))
        .ok_or("AIFF sample count overflow")?;
    if data.len() < expected {
        return Err("Truncated AIFF audio data".into());
    }

    let mut mono = Vec::with_capacity(num_frames);
    let mut cursor = 0usize;
    for _ in 0..num_frames {
        let mut acc = 0.0f32;
        for _ in 0..channels {
            let s = match sample_size {
                8 => f32::from(data[cursor] as i8) / 128.0,
                16 => f32::from(i16::from_be_bytes([data[cursor], data[cursor + 1]])) / 32768.0,
                24 => {
                    let sign = if data[cursor] & 0x80 != 0 { 0xff } else { 0x00 };
                    let val = i32::from_be_bytes([
                        sign,
                        data[cursor],
                        data[cursor + 1],
                        data[cursor + 2],
                    ]);
                    val as f32 / 8_388_608.0
                }
                32 => {
                    let val = i32::from_be_bytes([
                        data[cursor],
                        data[cursor + 1],
                        data[cursor + 2],
                        data[cursor + 3],
                    ]);
                    val as f32 / 2_147_483_648.0
                }
                _ => unreachable!(),
            };
            acc += s;
            cursor += bytes_per_sample;
        }
        mono.push(acc / channels as f32);
    }
    Ok((mono, sample_rate))
}

#[cfg(not(target_arch = "wasm32"))]
fn read_aiff_mono(path: &Path) -> Result<(Vec<f32>, u32), String> {
    use std::io::Read;
    const MAX_AIFF_BYTES: u64 = 512 * 1024 * 1024;
    let file = std::fs::File::open(path).map_err(|e| format!("Could not open AIFF: {e}"))?;
    let mut bytes = Vec::new();
    file.take(MAX_AIFF_BYTES + 1)
        .read_to_end(&mut bytes)
        .map_err(|e| format!("Could not read AIFF: {e}"))?;
    if bytes.len() as u64 > MAX_AIFF_BYTES {
        return Err("AIFF file exceeds the 512 MiB import limit".into());
    }
    read_aiff_bytes(&bytes)
}

#[cfg(not(target_arch = "wasm32"))]
fn run_ffmpeg(path: &Path, out_wav: &Path, ext: &str) -> Result<(Vec<f32>, u32), String> {
    let output = std::process::Command::new("ffmpeg")
        .args(["-nostdin", "-y", "-v", "error", "-i"])
        .arg(path)
        .args(["-ac", "1", "-ar", "44100", "-f", "wav"])
        .arg(out_wav)
        .output()
        .map_err(|e| {
            if e.kind() == std::io::ErrorKind::NotFound {
                format!(
                    "Decoding '.{ext}' requires ffmpeg on PATH (or convert the file to WAV first)."
                )
            } else {
                format!("Could not run ffmpeg: {e}")
            }
        })?;
    if !output.status.success() {
        let stderr = String::from_utf8_lossy(&output.stderr).trim().to_owned();
        return Err(if stderr.is_empty() {
            format!("ffmpeg failed to decode '{}'", path.display())
        } else {
            format!("ffmpeg failed to decode '{}': {stderr}", path.display())
        });
    }
    read_wav_mono(out_wav)
}

#[cfg(not(target_arch = "wasm32"))]
fn decode_non_wav_mono(path: &Path, ext: &str) -> Result<(Vec<f32>, u32), String> {
    if !matches!(
        ext,
        "mp3" | "m4a" | "aac" | "aiff" | "aif" | "flac" | "ogg" | "opus"
    ) {
        return Err(format!(
            "Unsupported audio format '.{ext}'. Use WAV, AIFF, MP3, M4A, AAC, FLAC, OGG, or OPUS."
        ));
    }
    if matches!(ext, "aiff" | "aif") {
        match read_aiff_mono(path) {
            Ok(decoded) => return Ok(decoded),
            Err(err) if err.contains("AIFF-C") => {}
            Err(err) => return Err(err),
        }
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
    #[cfg(target_os = "macos")]
    {
        if let Ok(output) = std::process::Command::new("/usr/bin/afconvert")
            .args(["-f", "WAVE", "-d", "LEI16@44100"])
            .arg(path)
            .arg(&temp.0)
            .output()
        {
            if output.status.success() {
                return read_wav_mono(&temp.0);
            }
        }
    }
    run_ffmpeg(path, &temp.0, ext)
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

    let max_win = *wins.iter().max().unwrap_or(&hop);
    let center_offset = (max_win / 2).min(samples.len() / 2);
    let num_frames = samples.len().saturating_sub(center_offset) / hop + 1;
    let mut db_frames: Vec<[f64; NUM_KEYS]> = Vec::with_capacity(num_frames);
    let mut global_peak = -120.0f64;

    for frame_idx in 0..num_frames {
        let mid = frame_idx * hop + center_offset;
        let mut frame = [-120.0f64; NUM_KEYS];
        for k in 0..NUM_KEYS {
            let win = wins[k];
            let Some(start) = mid.checked_sub(win / 2) else {
                continue;
            };
            if start + win > samples.len() {
                continue;
            }
            let omega = 2.0 * std::f64::consts::PI * freqs[k] / sr;
            let cos_w = omega.cos();
            let sin_w = omega.sin();
            let (mut re, mut im) = (0.0f64, 0.0f64);
            let (mut c, mut s) = (1.0f64, 0.0f64);
            let w = &hann[k];
            let slice = &samples[start..start + win];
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
    let frame_time = |f: usize| {
        if f == 0 {
            0.0
        } else {
            (f * hop + center_offset) as f64 / sr
        }
    };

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
                        start_sec: frame_time(start_f),
                        end_sec: frame_time(f.max(start_f + 1)),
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
            // Overtone suppression across +-2 frames for harmonics [12, 19, 24, 28, 31, 36].
            let lo = f.saturating_sub(2);
            let hi = (f + 2).min(db_frames.len() - 1);
            let is_overtone = [12usize, 19, 24, 28, 31, 36].iter().any(|&interval| {
                k >= interval && {
                    let fk = k - interval;
                    let max_fk = (lo..=hi)
                        .map(|idx| db_frames[idx][fk])
                        .fold(-120.0f64, f64::max);
                    let fk_has_onset = last_onset[fk].is_some_and(|of| (lo..=hi).contains(&of))
                        || (lo..=hi).any(|idx| {
                            let p = if idx > 0 {
                                db_frames[idx - 1][fk]
                            } else {
                                min_db
                            };
                            db_frames[idx][fk] >= min_db && db_frames[idx][fk] - p >= ONSET_JUMP_DB
                        });
                    let threshold = if interval <= 19 {
                        max_fk + 1.5
                    } else {
                        max_fk - 1.0
                    };
                    (fk_has_onset && max_fk >= min_db && db <= threshold)
                        || (active[fk].is_some() && db <= raw[fk] - 1.0)
                }
            });
            if is_overtone {
                continue;
            }

            // Re-articulate if already active.
            if let Some((start_f, _)) = active[k].take() {
                notes.push(DetectedNote {
                    midi: MIDI_MIN + k as u8,
                    start_sec: frame_time(start_f),
                    end_sec: frame_time(f.max(start_f + 1)),
                });
            }
            active[k] = Some((f, db));
            last_onset[k] = Some(f);
        }
    }

    let end_sec = samples.len() as f64 / sr;
    for (k, slot) in active.into_iter().enumerate() {
        if let Some((start_f, _)) = slot {
            let start_sec = frame_time(start_f);
            notes.push(DetectedNote {
                midi: MIDI_MIN + k as u8,
                start_sec,
                end_sec: end_sec.max(start_sec + hop as f64 / sr),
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

#[cfg(test)]
mod tests {
    use super::*;

    fn encode_aiff_16(samples: &[i16], sample_rate_hz: u32) -> Vec<u8> {
        let num_frames = samples.len() as u32;
        let ssnd_size = 8 + num_frames * 2;
        let form_size = 4 + (8 + 18) + (8 + ssnd_size);
        let mut out = Vec::with_capacity(8 + form_size as usize);
        out.extend_from_slice(b"FORM");
        out.extend_from_slice(&form_size.to_be_bytes());
        out.extend_from_slice(b"AIFF");
        // COMM chunk
        out.extend_from_slice(b"COMM");
        out.extend_from_slice(&18u32.to_be_bytes());
        out.extend_from_slice(&1u16.to_be_bytes()); // mono
        out.extend_from_slice(&num_frames.to_be_bytes());
        out.extend_from_slice(&16u16.to_be_bytes());
        // 80-bit extended float for sample_rate_hz
        let exp_bias = 16383i32;
        let shift = 63 - sample_rate_hz.leading_zeros() as i32 - 32;
        let exp = (exp_bias + (31 - sample_rate_hz.leading_zeros() as i32)) as u16;
        let mantissa = (u64::from(sample_rate_hz)) << (32 + sample_rate_hz.leading_zeros());
        let _ = shift;
        out.extend_from_slice(&exp.to_be_bytes());
        out.extend_from_slice(&mantissa.to_be_bytes());
        // SSND chunk
        out.extend_from_slice(b"SSND");
        out.extend_from_slice(&ssnd_size.to_be_bytes());
        out.extend_from_slice(&0u32.to_be_bytes());
        out.extend_from_slice(&0u32.to_be_bytes());
        for &s in samples {
            out.extend_from_slice(&s.to_be_bytes());
        }
        out
    }

    #[test]
    fn pure_rust_aiff_reader_decodes_pcm_and_imports() {
        let sr = 22050u32;
        let freq = 440.0f64;
        let pcm: Vec<i16> = (0..(sr as usize / 2))
            .map(|i| {
                let t = i as f64 / f64::from(sr);
                ((2.0 * std::f64::consts::PI * freq * t).sin() * 16000.0) as i16
            })
            .collect();
        let bytes = encode_aiff_16(&pcm, sr);
        let (mono, parsed_sr) = read_aiff_bytes(&bytes).unwrap();
        assert_eq!(parsed_sr, sr);
        assert_eq!(mono.len(), pcm.len());
        let imported =
            import_audio_samples(&mono, parsed_sr, "A4 AIFF", Some(16), Some(120.0)).unwrap();
        assert!(imported.source.contains("a4"), "{}", imported.source);
    }

    #[test]
    fn cqt_suppresses_extended_harmonics_on_aligned_windows() {
        let sr = 22050u32;
        let f0 = 130.81278f64; // C3 (MIDI 48)
        let samples: Vec<f32> = (0..(sr as usize))
            .map(|i| {
                let t = i as f64 / f64::from(sr);
                let env = if t < 0.02 { t / 0.02 } else { 1.0 };
                // Include harmonics 1..=8 (covering +12, +19, +24, +28, +31, +36)
                let wave = 0.55 * (2.0 * std::f64::consts::PI * f0 * t).sin()
                    + 0.45 * (2.0 * std::f64::consts::PI * 2.0 * f0 * t).sin()
                    + 0.35 * (2.0 * std::f64::consts::PI * 3.0 * f0 * t).sin()
                    + 0.28 * (2.0 * std::f64::consts::PI * 4.0 * f0 * t).sin()
                    + 0.22 * (2.0 * std::f64::consts::PI * 5.0 * f0 * t).sin()
                    + 0.18 * (2.0 * std::f64::consts::PI * 6.0 * f0 * t).sin()
                    + 0.12 * (2.0 * std::f64::consts::PI * 8.0 * f0 * t).sin();
                (env * wave) as f32
            })
            .collect();
        let imported =
            import_audio_samples(&samples, sr, "Harmonic C3", Some(16), Some(120.0)).unwrap();
        assert!(imported.source.contains("c3"), "{}", imported.source);
        for overtone in ["c4", "g4", "c5", "e5", "g5", "c6"] {
            assert!(
                !imported.source.contains(overtone),
                "Unexpected overtone {overtone} in:\n{}",
                imported.source
            );
        }
    }
}
