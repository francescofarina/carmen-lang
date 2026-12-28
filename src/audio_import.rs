//! Polyphonic audio-to-Carmen drafting using an 88-key Constant-Q onset detector.

use crate::EvaluationCancellation;
use std::collections::BTreeMap;
#[cfg(not(target_arch = "wasm32"))]
use std::{
    io::{self, Read},
    path::Path,
    process::{Child, Command, Output, Stdio},
};

#[derive(Debug, Clone, PartialEq)]
pub struct AudioImport {
    pub source: String,
    pub warnings: Vec<String>,
}

#[derive(Debug, Clone, Copy, PartialEq)]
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
const CANCELLED: &str = "Audio import cancelled";

fn check_cancelled(signal: Option<&EvaluationCancellation>) -> Result<(), String> {
    if signal.is_some_and(EvaluationCancellation::is_cancelled) {
        return Err(CANCELLED.into());
    }
    Ok(())
}

#[cfg(not(target_arch = "wasm32"))]
pub fn import_audio_file(
    path: &Path,
    grid: Option<u16>,
    tempo_bpm: Option<f64>,
) -> Result<AudioImport, String> {
    import_audio_file_cancellable(path, grid, tempo_bpm, None)
}

/// Like [`import_audio_file`], but a signal can stop decoding, transcription and validation.
#[cfg(not(target_arch = "wasm32"))]
pub fn import_audio_file_cancellable(
    path: &Path,
    grid: Option<u16>,
    tempo_bpm: Option<f64>,
    signal: Option<&EvaluationCancellation>,
) -> Result<AudioImport, String> {
    check_cancelled(signal)?;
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

    let decoded = if ext == "wav" {
        read_wav_mono(path, signal)
    } else {
        decode_non_wav_mono(path, &ext, signal)
    };
    check_cancelled(signal)?;
    let (samples, sample_rate) = decoded?;
    import_audio_samples_cancellable(&samples, sample_rate, title, grid, tempo_bpm, signal)
}

#[cfg(not(target_arch = "wasm32"))]
struct AudioReader<'a>(std::fs::File, Option<&'a EvaluationCancellation>);

#[cfg(not(target_arch = "wasm32"))]
impl Read for AudioReader<'_> {
    fn read(&mut self, buf: &mut [u8]) -> io::Result<usize> {
        check_cancelled(self.1).map_err(io::Error::other)?;
        let len = buf.len().min(64 * 1024);
        self.0.read(&mut buf[..len])
    }
}

#[cfg(not(target_arch = "wasm32"))]
fn read_wav_mono(
    path: &Path,
    signal: Option<&EvaluationCancellation>,
) -> Result<(Vec<f32>, u32), String> {
    let file = std::fs::File::open(path).map_err(|e| format!("Could not open WAV: {e}"))?;
    let reader = hound::WavReader::new(io::BufReader::new(AudioReader(file, signal)))
        .map_err(|e| format!("Could not open WAV: {e}"))?;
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
fn read_aiff_bytes(
    bytes: &[u8],
    signal: Option<&EvaluationCancellation>,
) -> Result<(Vec<f32>, u32), String> {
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
        check_cancelled(signal)?;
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
            if cursor.is_multiple_of(16_384) {
                check_cancelled(signal)?;
            }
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
fn read_aiff_mono(
    path: &Path,
    signal: Option<&EvaluationCancellation>,
) -> Result<(Vec<f32>, u32), String> {
    const MAX_AIFF_BYTES: u64 = 512 * 1024 * 1024;
    let file = std::fs::File::open(path).map_err(|e| format!("Could not open AIFF: {e}"))?;
    let mut bytes = Vec::new();
    AudioReader(file, signal)
        .take(MAX_AIFF_BYTES + 1)
        .read_to_end(&mut bytes)
        .map_err(|e| format!("Could not read AIFF: {e}"))?;
    if bytes.len() as u64 > MAX_AIFF_BYTES {
        return Err("AIFF file exceeds the 512 MiB import limit".into());
    }
    read_aiff_bytes(&bytes, signal)
}

#[cfg(not(target_arch = "wasm32"))]
fn run_decoder(
    command: &mut Command,
    signal: Option<&EvaluationCancellation>,
) -> io::Result<Output> {
    let Some(signal) = signal else {
        return command.output();
    };
    if signal.is_cancelled() {
        return Err(io::Error::other(CANCELLED));
    }
    let mut child = command
        .stdin(Stdio::null())
        .stdout(Stdio::null())
        .stderr(Stdio::piped())
        .spawn()?;
    wait_for_decoder(&mut child, signal)
}

#[cfg(not(target_arch = "wasm32"))]
fn wait_for_decoder(child: &mut Child, signal: &EvaluationCancellation) -> io::Result<Output> {
    let mut pipe = child.stderr.take().expect("piped decoder stderr");
    let mut stderr = Vec::new();
    let status = std::thread::scope(|scope| {
        // Drain diagnostics while polling so a full pipe cannot stall the decoder.
        let reader = scope.spawn(|| pipe.read_to_end(&mut stderr));
        let error = loop {
            if signal.is_cancelled() {
                break io::Error::other(CANCELLED);
            }
            match child.try_wait() {
                Ok(Some(status)) => {
                    reader.join().unwrap()?;
                    return Ok(status);
                }
                Ok(None) => std::thread::sleep(std::time::Duration::from_millis(10)),
                Err(err) => break err,
            }
        };
        let _ = child.kill();
        let _ = child.wait();
        Err(error)
    })?;
    Ok(Output {
        status,
        stdout: Vec::new(),
        stderr,
    })
}

#[cfg(not(target_arch = "wasm32"))]
fn run_ffmpeg(
    path: &Path,
    out_wav: &Path,
    ext: &str,
    signal: Option<&EvaluationCancellation>,
) -> Result<(Vec<f32>, u32), String> {
    let mut command = Command::new("ffmpeg");
    command
        .args(["-nostdin", "-y", "-v", "error", "-i"])
        .arg(path)
        .args(["-ac", "1", "-ar", "44100", "-f", "wav"])
        .arg(out_wav);
    let output = run_decoder(&mut command, signal).map_err(|e| {
        if e.kind() == std::io::ErrorKind::NotFound {
            format!("Decoding '.{ext}' requires ffmpeg on PATH (or convert the file to WAV first).")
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
    read_wav_mono(out_wav, signal)
}

#[cfg(not(target_arch = "wasm32"))]
fn decode_non_wav_mono(
    path: &Path,
    ext: &str,
    signal: Option<&EvaluationCancellation>,
) -> Result<(Vec<f32>, u32), String> {
    if !matches!(
        ext,
        "mp3" | "m4a" | "aac" | "aiff" | "aif" | "flac" | "ogg" | "opus"
    ) {
        return Err(format!(
            "Unsupported audio format '.{ext}'. Use WAV, AIFF, MP3, M4A, AAC, FLAC, OGG, or OPUS."
        ));
    }
    if matches!(ext, "aiff" | "aif") {
        match read_aiff_mono(path, signal) {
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
        let mut command = Command::new("/usr/bin/afconvert");
        command
            .args(["-f", "WAVE", "-d", "LEI16@44100"])
            .arg(path)
            .arg(&temp.0);
        if let Ok(output) = run_decoder(&mut command, signal) {
            if output.status.success() {
                return read_wav_mono(&temp.0, signal);
            }
        }
    }
    run_ffmpeg(path, &temp.0, ext, signal)
}

pub fn import_audio_samples(
    samples: &[f32],
    sample_rate: u32,
    title: &str,
    grid: Option<u16>,
    tempo_bpm: Option<f64>,
) -> Result<AudioImport, String> {
    import_audio_samples_cancellable(samples, sample_rate, title, grid, tempo_bpm, None)
}

/// Like [`import_audio_samples`], returning `"Audio import cancelled"` on cancellation.
pub fn import_audio_samples_cancellable(
    samples: &[f32],
    sample_rate: u32,
    title: &str,
    grid: Option<u16>,
    tempo_bpm: Option<f64>,
    signal: Option<&EvaluationCancellation>,
) -> Result<AudioImport, String> {
    check_cancelled(signal)?;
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
    let notes = if factor == 1 {
        detect_notes(samples, sr, signal)?
    } else {
        let mut mono = Vec::with_capacity(samples.len().div_ceil(factor));
        for block in samples.chunks(4096 * factor) {
            check_cancelled(signal)?;
            mono.extend(
                block
                    .chunks(factor)
                    .map(|chunk| chunk.iter().sum::<f32>() / chunk.len() as f32),
            );
        }
        detect_notes(&mono, sr, signal)?
    };

    let mut warnings = vec![
        "Draft transcription from audio onset detection; review pitches, pedal, and voicing."
            .into(),
    ];
    if notes.is_empty() {
        warnings.push("No clear pitched onsets were detected above the noise floor.".into());
    }
    let source = render_carmen_source(title, bpm, grid, &notes, signal)?;
    check_cancelled(signal)?;
    #[cfg(not(target_arch = "wasm32"))]
    {
        let validation = match signal {
            Some(signal) => crate::run_cancellable(&source, signal),
            None => crate::run(&source),
        };
        check_cancelled(signal)?;
        match validation {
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

fn constant_q(
    samples: &[f32],
    sr: f64,
    hop: usize,
    signal: Option<&EvaluationCancellation>,
) -> Result<(Vec<[f64; NUM_KEYS]>, usize), String> {
    let freqs: [f64; NUM_KEYS] = std::array::from_fn(|k| {
        let midi = MIDI_MIN as f64 + k as f64;
        440.0 * 2.0f64.powf((midi - 69.0) / 12.0)
    });
    let wins: [usize; NUM_KEYS] = std::array::from_fn(|k| {
        let raw = (CQT_Q * sr / freqs[k]).round();
        raw.clamp(MIN_WIN_SEC * sr, MAX_WIN_SEC * sr) as usize
    });
    let max_win = *wins.iter().max().unwrap_or(&hop);
    let center_offset = (max_win / 2).min(samples.len() / 2);
    let num_frames = samples.len().saturating_sub(center_offset) / hop + 1;
    let mut db_frames = vec![[-120.0; NUM_KEYS]; num_frames];

    // Reuse one key's oscillator across all hops. Keep the Hann factor separate
    // so both products and sums round in the same order as the direct detector.
    let mut taps = Vec::with_capacity(max_win);
    for (k, win) in wins.into_iter().enumerate() {
        if win == 0 || win > samples.len() {
            continue;
        }
        let omega = std::f64::consts::TAU * freqs[k] / sr;
        let (cos_w, sin_w) = (omega.cos(), omega.sin());
        let (mut c, mut s) = (1.0, 0.0);
        let mut weight_sum = 0.0f64;
        taps.clear();
        for i in 0..win {
            let hw = 0.5 * (1.0 - (std::f64::consts::TAU * i as f64 / win as f64).cos());
            taps.push((hw, c, s));
            (c, s) = (c * cos_w - s * sin_w, s * cos_w + c * sin_w);
            weight_sum += hw;
        }

        let start = center_offset - win / 2;
        let mut windows = samples[start..].windows(win).step_by(hop);
        // Independent windows let the CPU overlap the serial sums. Only store
        // valid lanes from the final, possibly partial, batch.
        const LANES: usize = 4;
        for batch in db_frames[..windows.len()].chunks_mut(LANES) {
            check_cancelled(signal)?;
            let slices: [_; LANES] =
                std::array::from_fn(|_| windows.next().unwrap_or(&samples[..win]));
            let mut re = [0.0f64; LANES];
            let mut im = [0.0f64; LANES];
            for (i, &(hw, c, s)) in taps.iter().enumerate() {
                for lane in 0..LANES {
                    let wx = f64::from(slices[lane][i]) * hw;
                    re[lane] += wx * c;
                    im[lane] -= wx * s;
                }
            }
            for (lane, frame) in batch.iter_mut().enumerate() {
                let mag = (re[lane].hypot(im[lane]) * 2.0 / weight_sum.max(1.0)).max(1e-6);
                frame[k] = 20.0 * mag.log10();
            }
        }
    }
    Ok((db_frames, center_offset))
}

fn detect_notes(
    samples: &[f32],
    sr: f64,
    signal: Option<&EvaluationCancellation>,
) -> Result<Vec<DetectedNote>, String> {
    check_cancelled(signal)?;
    let hop = (HOP_SEC * sr).round().max(1.0) as usize;
    if samples.len() < hop {
        return Ok(Vec::new());
    }
    let (db_frames, center_offset) = constant_q(samples, sr, hop, signal)?;
    let end_sec = samples.len() as f64 / sr;
    notes_from_frames(&db_frames, sr, hop, center_offset, end_sec, signal)
}

fn notes_from_frames(
    db_frames: &[[f64; NUM_KEYS]],
    sr: f64,
    hop: usize,
    center_offset: usize,
    end_sec: f64,
    signal: Option<&EvaluationCancellation>,
) -> Result<Vec<DetectedNote>, String> {
    let mut global_peak = -120.0;
    for block in db_frames.chunks(256) {
        check_cancelled(signal)?;
        global_peak = block.iter().flatten().copied().fold(global_peak, f64::max);
    }
    if global_peak < -80.0 {
        return Ok(Vec::new());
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
        check_cancelled(signal)?;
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
    // Staff rendering orders both the onset steps and their pitches.
    Ok(notes)
}

fn midi_to_carmen(midi: u8) -> String {
    const NAMES: [&str; 12] = [
        "c", "cs", "d", "ds", "e", "f", "fs", "g", "gs", "a", "as", "b",
    ];
    let octave = (midi as i32 / 12) - 1;
    format!("{}{}", NAMES[(midi % 12) as usize], octave)
}

fn render_staff_events(
    notes: &[DetectedNote],
    bpm: f64,
    grid: u16,
    total_steps: u64,
    signal: Option<&EvaluationCancellation>,
) -> Result<String, String> {
    let mut out = String::new();
    let mut cursor = 0u64;
    if !notes.is_empty() {
        let steps_per_sec = bpm / 60.0 / 4.0 * f64::from(grid);
        let mut by_step: BTreeMap<u64, Vec<u8>> = BTreeMap::new();
        let mut last_end = 0u64;
        for n in notes {
            check_cancelled(signal)?;
            let step = (n.start_sec * steps_per_sec).round().max(0.0) as u64;
            let end = ((n.end_sec * steps_per_sec).round() as u64).max(step + 1);
            last_end = last_end.max(end);
            let group = by_step.entry(step).or_default();
            if !group.contains(&n.midi) {
                group.push(n.midi);
            }
        }
        let mut steps = by_step.into_iter().peekable();
        while let Some((step, mut pitches)) = steps.next() {
            check_cancelled(signal)?;
            if step > cursor {
                push_event_steps(&mut out, step - cursor, grid, "~");
            }
            let next_step = steps.peek().map_or(last_end, |(s, _)| *s);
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
    Ok(out)
}

fn render_carmen_source(
    title: &str,
    bpm: f64,
    grid: u16,
    notes: &[DetectedNote],
    signal: Option<&EvaluationCancellation>,
) -> Result<String, String> {
    let escaped = title.replace('\\', "\\\\").replace('"', "\\\"");
    let mut rh = Vec::new();
    let mut lh = Vec::new();
    let steps_per_sec = bpm / 60.0 / 4.0 * f64::from(grid);
    let mut total_steps = if notes.is_empty() { u64::from(grid) } else { 0 };
    for &n in notes {
        check_cancelled(signal)?;
        if n.midi >= 60 {
            rh.push(n);
        } else {
            lh.push(n);
        }
        let start = (n.start_sec * steps_per_sec).round().max(0.0) as u64;
        total_steps = total_steps
            .max((n.end_sec * steps_per_sec).round() as u64)
            .max(start + 1);
    }
    let bpm_str = if bpm.fract() == 0.0 {
        format!("{}", bpm as i64)
    } else {
        format!("{bpm:.1}")
    };
    Ok(format!(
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
        render_staff_events(&rh, bpm, grid, total_steps, signal)?,
        render_staff_events(&lh, bpm, grid, total_steps, signal)?,
    ))
}

#[cfg(all(test, target_os = "macos"))]
#[path = "../tests/perf/metal_cqt.rs"]
mod metal_cqt;

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn projection_checks_for_cancellation_between_window_batches() {
        let signal = EvaluationCancellation::default();
        let samples = vec![0.2; 11_025];
        signal.clone().cancel();
        let error = constant_q(&samples, 11_025.0, 386, Some(&signal)).unwrap_err();
        assert_eq!(error, "Audio import cancelled");
    }

    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn cancellation_reaps_a_started_decoder_before_temp_file_cleanup() {
        let signal = EvaluationCancellation::default();
        let mut child = Command::new(std::env::current_exe().unwrap())
            .arg("--list")
            .stdout(Stdio::null())
            .stderr(Stdio::piped())
            .spawn()
            .unwrap();
        signal.cancel();
        let error = wait_for_decoder(&mut child, &signal).unwrap_err();
        assert_eq!(error.to_string(), "Audio import cancelled");
        assert!(child.try_wait().unwrap().is_some());
    }

    #[test]
    fn batched_cqt_matches_direct_projection_for_every_key_and_window() {
        // Include zero-length windows, clips shorter than bass windows, a
        // fractional downsample rate, incomplete batches, and the final hop.
        for (sr, len) in [(1.0, 3), (11025.0, 441), (12000.25, 1381), (11025.0, 8032)] {
            let hop = (HOP_SEC * sr).round().max(1.0) as usize;
            let samples: Vec<f32> = (0..len)
                .map(|i| ((i * 7919 % 101) as f32 - 50.0) / 64.0)
                .collect();
            let (frames, center) = constant_q(&samples, sr, hop, None).unwrap();
            assert_eq!(center, (len / 2).min((MAX_WIN_SEC * sr) as usize / 2));
            assert_eq!(frames.len(), (len - center) / hop + 1);
            for (f, frame) in frames.iter().enumerate() {
                for (k, &db) in frame.iter().enumerate() {
                    let midi = f64::from(MIDI_MIN) + k as f64;
                    let hz = 440.0 * 2.0f64.powf((midi - 69.0) / 12.0);
                    let win = (CQT_Q * sr / hz)
                        .round()
                        .clamp(MIN_WIN_SEC * sr, MAX_WIN_SEC * sr)
                        as usize;
                    let slice = (f * hop + center)
                        .checked_sub(win / 2)
                        .and_then(|start| samples.get(start..start + win))
                        .unwrap_or_default();
                    if slice.is_empty() {
                        assert_eq!(db, -120.0);
                        continue;
                    }
                    let step = std::f64::consts::TAU * hz / sr;
                    let (dc, ds) = (step.cos(), step.sin());
                    let (mut c, mut s) = (1.0, 0.0);
                    let (mut re, mut im, mut sum) = (0.0f64, 0.0f64, 0.0f64);
                    for (i, &x) in slice.iter().enumerate() {
                        let hw =
                            0.5 * (1.0 - (std::f64::consts::TAU * i as f64 / win as f64).cos());
                        re += f64::from(x) * hw * c;
                        im -= f64::from(x) * hw * s;
                        (c, s) = (c * dc - s * ds, s * dc + c * ds);
                        sum += hw;
                    }
                    let magnitude = (re.hypot(im) * 2.0 / sum.max(1.0)).max(1e-6);
                    assert_eq!(db, 20.0 * magnitude.log10(), "sr={sr}, f={f}, k={k}");
                }
            }
        }
    }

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
        let (mono, parsed_sr) = read_aiff_bytes(&bytes, None).unwrap();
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
