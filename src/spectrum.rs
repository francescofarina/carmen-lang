//! Analyze a recording as editable pitches or a playable two-spectrum instrument.

use crate::core::{Dynamic, Pitch};
use hound::{SampleFormat, WavReader};
use rustfft::{num_complex::Complex, FftPlanner};
use std::fs::File;
use std::io::BufReader;
use std::path::Path;

mod capture;
pub use capture::{capture_mono, capture_wav, InstrumentCapture};

#[derive(Debug, Clone, Copy)]
pub struct Partial {
    pub hz: f64,
    pub dbfs: f64,
}

pub fn analyze_wav(
    path: &Path,
    start: f64,
    seconds: f64,
    peaks: usize,
) -> Result<Vec<Partial>, String> {
    let mut reader = open_wav(path)?;
    let mut fft = FftPlanner::new();
    let retained = analyze_frame(&mut reader, &mut fft, start, seconds, peaks)?;
    if retained.is_empty() {
        return Err("The selected window has no clear peaks in the playable register".into());
    }
    Ok(retained)
}

fn open_wav(path: &Path) -> Result<WavReader<BufReader<File>>, String> {
    let reader = WavReader::open(path).map_err(|error| error.to_string())?;
    let spec = reader.spec();
    if !(1..=2).contains(&spec.channels) || !(8000..=192000).contains(&spec.sample_rate) {
        return Err("Choose a mono or stereo WAV with a sample rate from 8 to 192 kHz".into());
    }
    Ok(reader)
}

fn analyze_frame(
    reader: &mut WavReader<BufReader<File>>,
    planner: &mut FftPlanner<f64>,
    start: f64,
    seconds: f64,
    peaks: usize,
) -> Result<Vec<Partial>, String> {
    let spec = reader.spec();
    if !start.is_finite()
        || start < 0.0
        || !(0.1..=4.0).contains(&seconds)
        || !(1..=12).contains(&peaks)
    {
        return Err(
            "Choose a nonnegative start, a window from 0.1 to 4 seconds and 1 to 12 peaks".into(),
        );
    }
    let data = read_window(reader, start, seconds)?;
    let (partials, _) = fft_peaks(
        planner,
        &data,
        usize::from(spec.channels),
        f64::from(spec.sample_rate),
        peaks,
        440.0 * 2.0_f64.powf((127.0 - 69.0) / 12.0),
    );
    Ok(partials)
}

fn read_window(
    reader: &mut WavReader<BufReader<File>>,
    start: f64,
    seconds: f64,
) -> Result<Vec<f64>, String> {
    let spec = reader.spec();
    let channels = usize::from(spec.channels);
    let rate = f64::from(spec.sample_rate);
    let start = (start * rate).round();
    let frames = (seconds * rate).round() as usize;
    if start + frames as f64 > f64::from(reader.duration()) {
        return Err("The analysis window extends beyond the audio file".into());
    }
    reader
        .seek(start as u32)
        .map_err(|error| error.to_string())?;
    let samples = frames * channels;
    let data: Vec<f64> = match spec.sample_format {
        SampleFormat::Float => reader
            .samples::<f32>()
            .take(samples)
            .map(|sample| sample.map(f64::from))
            .collect::<Result<Vec<_>, _>>(),
        SampleFormat::Int => {
            let scale = 2.0_f64.powi(i32::from(spec.bits_per_sample) - 1);
            reader
                .samples::<i32>()
                .take(samples)
                .map(|sample| sample.map(|sample| f64::from(sample) / scale))
                .collect::<Result<Vec<_>, _>>()
        }
    }
    .map_err(|error: hound::Error| error.to_string())?;
    if data.len() != samples || data.iter().any(|sample| !sample.is_finite()) {
        return Err("The audio window has missing or invalid samples".into());
    }
    Ok(data)
}

// The second result is total window power in the same amplitude-squared units as the peaks.
fn fft_peaks(
    planner: &mut FftPlanner<f64>,
    data: &[f64],
    channels: usize,
    rate: f64,
    peaks: usize,
    max_hz: f64,
) -> (Vec<Partial>, f64) {
    let frames = data.len() / channels;
    let size = frames.next_power_of_two();
    let fft = planner.plan_fft_forward(size);
    let mut power = vec![0.0; size / 2 + 1];
    let window: Vec<_> = (0..frames)
        .map(|i| 0.5 - 0.5 * (std::f64::consts::TAU * i as f64 / frames as f64).cos())
        .collect();
    let mut buffer = vec![Complex::default(); size];
    for channel in 0..channels {
        buffer.fill(Complex::default());
        let channel_samples = data.iter().skip(channel).step_by(channels);
        let mean = channel_samples.clone().sum::<f64>() / frames as f64;
        for (index, sample) in channel_samples.enumerate() {
            buffer[index].re = (sample - mean) * window[index];
        }
        fft.process(&mut buffer);
        for (power, bin) in power.iter_mut().zip(&buffer) {
            *power += bin.norm_sqr();
        }
    }
    let reference = (frames as f64 / 4.0).powi(2) * channels as f64;
    let strongest = power.iter().copied().fold(0.0, f64::max);
    let threshold = (strongest * 10.0_f64.powf(-4.5)).max(reference * 1e-9);
    let mut partials: Vec<_> = power
        .windows(3)
        .enumerate()
        .filter_map(|(index, triplet)| {
            let [left, middle, right] = [triplet[0], triplet[1], triplet[2]];
            if middle <= threshold || middle <= left || middle <= right {
                return None;
            }
            // Parabolic interpolation in log power reduces offsets between FFT bins.
            let [left, center, right] = [
                left.max(f64::MIN_POSITIVE).ln(),
                middle.ln(),
                right.max(f64::MIN_POSITIVE).ln(),
            ];
            let shift = 0.5 * (left - right) / (left - 2.0 * center + right);
            let hz = (index as f64 + 1.0 + shift) * rate / size as f64;
            if hz < 20.0 || hz > max_hz {
                return None;
            }
            let peak = center - 0.25 * (left - right) * shift;
            Some(Partial {
                hz,
                dbfs: 10.0 * (peak - reference.ln()) / std::f64::consts::LN_10,
            })
        })
        .collect();
    partials.sort_by(|a, b| b.dbfs.total_cmp(&a.dbfs).then(a.hz.total_cmp(&b.hz)));
    // Separate peaks by the Hann window's main-lobe width on the original sample grid.
    let separation = 4.0 * rate / frames as f64;
    let mut retained: Vec<Partial> = Vec::with_capacity(peaks);
    for part in partials {
        if retained
            .iter()
            .all(|first| (part.hz - first.hz).abs() >= separation)
        {
            retained.push(part);
            if retained.len() == peaks {
                break;
            }
        }
    }
    // The Hann window's equivalent noise bandwidth is 1.5 bins before zero-padding.
    let total = power.iter().sum::<f64>() / (reference * 1.5 * size as f64 / frames as f64);
    (retained, total)
}

#[derive(Clone, Copy)]
pub struct SequenceSettings {
    pub start: f64,
    pub window: f64,
    pub hop: f64,
    pub frames: usize,
    pub peaks: usize,
    pub quarter_tones: bool,
}

#[derive(Clone, Copy, PartialEq, Eq)]
#[repr(u8)]
pub enum PitchGrid {
    NearestCent = 1,
    EighthTone = 25,
    QuarterTone = 50,
}

impl PitchGrid {
    pub(crate) fn quantize(self, hz: f64) -> Pitch {
        let step = f64::from(self as u8);
        let cents = Pitch::cents_from_hz(hz);
        let cents = ((cents / step).round() * step) as i32;
        Pitch::from_sounding_cents(cents.clamp(0, 12700))
    }
}

pub(crate) fn partial_dynamic(level: f64) -> (Dynamic, &'static str) {
    match level {
        level if level < -36.0 => (Dynamic::Pp, "pp"),
        level if level < -24.0 => (Dynamic::P, "p"),
        level if level < -12.0 => (Dynamic::Mp, "mp"),
        level if level < -6.0 => (Dynamic::Mf, "mf"),
        _ => (Dynamic::F, "f"),
    }
}

impl From<bool> for PitchGrid {
    fn from(quarter_tones: bool) -> Self {
        if quarter_tones {
            Self::QuarterTone
        } else {
            Self::NearestCent
        }
    }
}

pub struct SpectralFrame {
    pub start: f64,
    pub partials: Vec<(usize, Partial)>,
}

/// Track nearby peaks across successive frames. An empty frame retains silence in the generated score.
pub fn analyze_sequence(
    path: &Path,
    settings: SequenceSettings,
) -> Result<Vec<SpectralFrame>, String> {
    if !(1..=128).contains(&settings.frames) || !(0.025..=4.0).contains(&settings.hop) {
        return Err("Choose 1 to 128 frames and a step from 0.025 to 4 seconds".into());
    }
    let mut reader = open_wav(path)?;
    let rate = f64::from(reader.spec().sample_rate);
    if settings.start + settings.hop * (settings.frames - 1) as f64 + settings.window
        > f64::from(reader.duration()) / rate + 0.5 / rate
    {
        return Err("The last frame extends beyond the audio file".into());
    }
    if settings.window * settings.frames as f64 * rate > 8_000_000.0 {
        return Err("Shorten the window or use fewer frames for this recording".into());
    }
    let mut planner = FftPlanner::new();
    let mut next_id = 1;
    let mut frames: Vec<SpectralFrame> = Vec::with_capacity(settings.frames);
    for index in 0..settings.frames {
        let start = settings.start + settings.hop * index as f64;
        let peaks = analyze_frame(
            &mut reader,
            &mut planner,
            start,
            settings.window,
            settings.peaks,
        )?;
        let last = frames
            .last()
            .map_or(&[][..], |frame| frame.partials.as_slice());
        let mut used = vec![false; last.len()];
        let partials = peaks
            .into_iter()
            .map(|peak| {
                let closest = last
                    .iter()
                    .zip(&used)
                    .enumerate()
                    .filter_map(|(index, ((id, before), used))| {
                        let cents = (1200.0 * (peak.hz / before.hz).log2()).abs();
                        (!used && cents <= 80.0).then_some((index, *id, cents))
                    })
                    .min_by(|a, b| a.2.total_cmp(&b.2));
                let id = if let Some((index, id, _)) = closest {
                    used[index] = true;
                    id
                } else {
                    let id = next_id;
                    next_id += 1;
                    id
                };
                (id, peak)
            })
            .collect();
        frames.push(SpectralFrame { start, partials });
    }
    Ok(frames)
}

pub fn sequence_source_json(path: &Path, settings: SequenceSettings) -> Result<String, String> {
    sequence_source_json_with_grid(path, settings, settings.quarter_tones.into())
}

pub fn sequence_source_json_with_grid(
    path: &Path,
    settings: SequenceSettings,
    grid: PitchGrid,
) -> Result<String, String> {
    let frames = analyze_sequence(path, settings)?;
    let source = sequence_source(&frames, grid);
    let partials: Vec<_> = frames.iter().flat_map(|frame| {
        frame.partials.iter().map(|(track, partial)| {
            serde_json::json!({"track":track, "time":frame.start, "hz":partial.hz, "dbfs":partial.dbfs})
        })
    }).collect();
    Ok(serde_json::json!({
        "source": source,
        "dataSource": frame_data_source(&frames),
        "frameStarts": frames.iter().map(|frame| frame.start).collect::<Vec<_>>(),
        "window": settings.window,
        "partials": partials
    })
    .to_string())
}

/// Write measured frame data as an includable Carmen source file.
pub fn frame_data_source(frames: &[SpectralFrame]) -> String {
    use std::fmt::Write;

    let mut data = String::from(
        "// Frames contain start seconds and [track ID, Hz, dBFS] for each partial.\nlet spectral_frames = [\n",
    );
    for frame in frames {
        let items = frame
            .partials
            .iter()
            .map(|(track, partial)| format!("[{track}, {}, {}]", partial.hz, partial.dbfs))
            .collect::<Vec<_>>()
            .join(", ");
        writeln!(data, "    [{}, [{items}]],", frame.start).unwrap();
    }
    data.push_str("];\n");
    data
}

pub fn sequence_source(frames: &[SpectralFrame], grid: impl Into<PitchGrid>) -> String {
    use std::fmt::Write;

    let grid = grid.into();
    let data = frame_data_source(frames);
    let mut notes = String::new();
    let tempo = frames
        .get(1)
        .zip(frames.first())
        .map_or(120, |(second, first)| {
            (30.0 / (second.start - first.start))
                .round()
                .clamp(8.0, 1200.0) as u32
        });
    for frame in frames {
        let dynamic = frame.partials.first().map_or(String::new(), |(_, peak)| {
            format!(" {}", partial_dynamic(peak.dbfs).1)
        });
        let chord = pitch_source(frame.partials.iter().map(|(_, peak)| peak), grid);
        writeln!(notes, "            1/8 {chord}{dynamic};").unwrap();
    }
    format!("{data}\nscore \"Spectral Sequence\" {{\n    @tempo {tempo};\n    timeline {{\n        part \"Partials\" {{\n{notes}        }};\n    }};\n}};\n")
}

/// The data and executable fragment from the same analysis pass.
pub fn analyze_source_json(
    path: &Path,
    start: f64,
    seconds: f64,
    peaks: usize,
    grid: impl Into<PitchGrid>,
) -> Result<String, String> {
    let partials = analyze_wav(path, start, seconds, peaks)?;
    let source = chord_source(&partials, grid);
    let partials: Vec<_> = partials
        .into_iter()
        .map(|part| serde_json::json!({"hz":part.hz,"dbfs":part.dbfs}))
        .collect();
    Ok(serde_json::json!({"source":source,"partials":partials}).to_string())
}

/// Render the analysis as a standalone audition with peak data and an editable chord.
pub fn chord_source(partials: &[Partial], grid: impl Into<PitchGrid>) -> String {
    let chord = pitch_source(partials.iter(), grid.into());
    let frequencies = partials
        .iter()
        .map(|partial| format!("{:.3}", partial.hz))
        .collect::<Vec<_>>()
        .join(", ");
    let levels = partials
        .iter()
        .map(|partial| format!("{:.2}", partial.dbfs))
        .collect::<Vec<_>>()
        .join(", ");
    format!("// Peaks in descending level. Frequencies in Hz, levels in dBFS.\nlet frequencies_hz = [{frequencies}];\nlet levels_dbfs = [{levels}];\nlet spectral_chord = {chord};\n\nscore \"Spectral Study\" {{\n    timeline {{ part \"Partials\" {{ 1/1 spectral_chord mp; }}; }};\n}};\n")
}

fn pitch_source<'a>(partials: impl Iterator<Item = &'a Partial>, grid: PitchGrid) -> String {
    let mut pitches: Vec<_> = partials.map(|partial| grid.quantize(partial.hz)).collect();
    pitches.sort_unstable_by_key(Pitch::sounding_cents);
    pitches.dedup_by_key(|pitch| pitch.sounding_cents());
    let pitches: Vec<_> = pitches.into_iter().map(|pitch| pitch.source()).collect();
    match pitches.as_slice() {
        [] => "~".into(),
        [pitch] => pitch.clone(),
        _ => format!("({})", pitches.join(", ")),
    }
}
