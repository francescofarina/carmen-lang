use super::{fft_peaks, open_wav, read_window, Partial};
use crate::{audio::SAMPLE_RATE, core::SynthSettings, EvaluationCancellation};
use rustfft::FftPlanner;
use std::path::Path;

#[cfg(test)]
mod tests;

/// A note-relative timbre sketch, not a sample, a pitch contour or a transcription.
/// All four spectra are linear amplitudes, strongest = 1, first harmonic first.
/// Times in `synth` are milliseconds, sustain is linear. Use a selection that
/// includes the attack and release: a cropped note cannot reveal their duration.
#[derive(Debug, Clone)]
pub struct InstrumentCapture {
    /// Median observed frequency, or the supplied pitch reference.
    pub fundamental_hz: f64,
    /// Fitted start for `@harmonics`; the fitted end is `synth.target`.
    pub harmonics: Vec<f64>,
    pub synth: SynthSettings,
    /// First and last usable 100 ms windows, before linear fitting.
    pub measured_start: Vec<f64>,
    pub measured_end: Vec<f64>,
    /// Estimated fraction of window power recovered in 16 partials, not pitch confidence.
    pub harmonicity: f64,
    /// 10th to 90th percentile of observed fundamentals, in cents.
    pub pitch_span_cents: f64,
    pub warnings: Vec<String>,
}

/// Fit one isolated note from a 0.2–4 second WAV selection. Stereo channels
/// contribute power independently, so opposite polarity does not cancel.
pub fn capture_wav(
    path: &Path,
    start: f64,
    seconds: f64,
    fundamental_hz: Option<f64>,
    cancel: Option<&EvaluationCancellation>,
) -> Result<InstrumentCapture, String> {
    check_cancelled(cancel)?;
    if !start.is_finite() || start < 0.0 || !(0.2..=4.0).contains(&seconds) {
        return Err("Choose a nonnegative start and 0.2 to 4 seconds of one note".into());
    }
    let mut reader = open_wav(path)?;
    let spec = reader.spec();
    let data = read_window(&mut reader, start, seconds)?;
    fit(
        &data,
        spec.channels as usize,
        spec.sample_rate,
        fundamental_hz,
        cancel,
    )
}

/// Fit an already selected mono window (full-scale ±1, 8–192 kHz, 0.2–4 s).
/// A supplied reference (50–2000 Hz) selects the harmonic series even when
/// the fundamental is missing. Slight tuning fluctuations are still tracked.
///
/// ```
/// use carmen_lang::{spectra::Patch, spectrum::capture_mono};
/// let note: Vec<f32> = (0..16000).map(|i| {
///     let t = i as f32 / 16000.0;
///     let phase = std::f32::consts::TAU * 220.0 * t;
///     0.4 * phase.sin() + 0.3 * (1.0 - t) * (2.0 * phase).sin()
/// }).collect();
/// let fit = capture_mono(&note, 16000, None, None)?;
/// let patch = Patch::new(fit.harmonics, fit.synth)?;
/// let source = format!("let voice = {}; score {{ timeline {{ part {{
///     @synth voice; 1/2 a3; 1/2 e4;
/// }}; }}; }};", patch.source());
/// carmen_lang::run(&source).unwrap();
/// # Ok::<(), String>(())
/// ```
pub fn capture_mono(
    samples: &[f32],
    sample_rate: u32,
    fundamental_hz: Option<f64>,
    cancel: Option<&EvaluationCancellation>,
) -> Result<InstrumentCapture, String> {
    check_cancelled(cancel)?;
    if !(8000..=192000).contains(&sample_rate)
        || !((sample_rate as usize + 2) / 5..=4 * sample_rate as usize).contains(&samples.len())
    {
        return Err("Choose 0.2 to 4 seconds of mono audio at 8 to 192 kHz".into());
    }
    if samples.iter().any(|s| !s.is_finite()) {
        return Err("The audio window contains invalid samples".into());
    }
    let data: Vec<_> = samples.iter().copied().map(f64::from).collect();
    fit(&data, 1, sample_rate, fundamental_hz, cancel)
}

fn check_cancelled(cancel: Option<&EvaluationCancellation>) -> Result<(), String> {
    if cancel.is_some_and(EvaluationCancellation::is_cancelled) {
        return Err("Instrument capture cancelled".into());
    }
    Ok(())
}

type Spectrum = [f64; 16];

struct Frame {
    center: usize,
    hz: f64,
    levels: Spectrum,
}

// Test divisors of the strongest peaks, not just the loudest bin. Prefer low
// orders on octave ties, but allow a missing first partial supported by others.
fn harmonic_series(peaks: &[Partial], reference: Option<f64>) -> (f64, Spectrum) {
    let peaks: Vec<_> = peaks
        .iter()
        .map(|p| (p.hz, 10_f64.powf(p.dbfs / 20.0)))
        .collect();
    let mut best = (0.0, [0.0; 16]);
    let mut best_score = 0.0;
    for &(peak, _) in peaks.iter().take(6) {
        for divisor in 1..=16 {
            let candidate = peak / f64::from(divisor);
            if !(49.75..=2000.25).contains(&candidate)
                || reference.is_some_and(|hz| (candidate / hz - 1.0).abs() > 0.04)
            {
                continue;
            }
            let mut levels = [0.0; 16];
            let mut score = 0.0;
            let mut frequency = 0.0;
            for &(hz, amplitude) in &peaks {
                let n = (hz / candidate).round();
                let tolerance = (hz * 0.012).clamp(2.0, 0.25 * candidate);
                if !(1.0..=16.0).contains(&n) || (hz - n * candidate).abs() > tolerance {
                    continue;
                }
                let level = &mut levels[n as usize - 1];
                if *level == 0.0 {
                    *level = amplitude;
                    let weight = amplitude / (1.0 + 0.05 * (n - 1.0));
                    score += weight;
                    frequency += weight * hz / n;
                }
            }
            if reference.is_none() && levels[0] == 0.0 {
                let strong = peaks[0].1 * 0.1;
                if levels[1].max(levels[2]) < strong
                    || levels.iter().filter(|&&x| x >= strong).count() < 2
                {
                    continue;
                }
            }
            if score > best_score {
                best_score = score;
                best = ((frequency / score).clamp(50.0, 2000.0), levels);
            }
        }
    }
    best
}

fn fit(
    data: &[f64],
    channels: usize,
    rate: u32,
    reference: Option<f64>,
    cancel: Option<&EvaluationCancellation>,
) -> Result<InstrumentCapture, String> {
    if reference.is_some_and(|hz| !(50.0..=2000.0).contains(&hz)) {
        return Err("Choose a fundamental from 50 to 2000 Hz".into());
    }
    let length = data.len() / channels;
    let window = rate as usize / 10;
    let steps = ((length - window) * 2 / window).min(47);
    let mut planner = FftPlanner::new();
    let mut frames = Vec::new();
    let mut total = 0.0;
    let mut explained = 0.0;
    let mut peak_power = 0.0_f64;
    for i in 0..=steps {
        check_cancelled(cancel)?;
        let start = (length - window) * i / steps;
        let (peaks, power) = fft_peaks(
            &mut planner,
            &data[start * channels..(start + window) * channels],
            channels,
            f64::from(rate),
            24,
            f64::from(SAMPLE_RATE) / 2.0,
        );
        let (hz, levels) = harmonic_series(&peaks, reference);
        let matched = levels.iter().map(|x| x * x).sum::<f64>();
        peak_power = peak_power.max(power);
        total += power;
        explained += matched.min(power);
        if matched > 0.5 * power {
            frames.push(Frame {
                center: start + window / 2,
                hz,
                levels,
            });
        }
    }
    check_cancelled(cancel)?;
    if peak_power < 1e-8 {
        return Err("The selection is silent or too weak to fit".into());
    }
    let harmonicity = explained / total;
    frames.retain(|f| f.levels.iter().map(|x| x * x).sum::<f64>() >= peak_power * 0.01);
    if frames.len() < 2 || harmonicity < 0.6 {
        return Err("Select one sustained pitched note (50–2000 Hz). Check the fundamental or try a less noisy or inharmonic selection.".into());
    }
    let mut pitches: Vec<_> = frames.iter().map(|f| f.hz).collect();
    pitches.sort_by(f64::total_cmp);
    let fundamental_hz = reference.unwrap_or(pitches[pitches.len() / 2]);
    let trim = pitches.len() / 10;
    let pitch_span_cents = 1200.0 * (pitches[pitches.len() - 1 - trim] / pitches[trim]).log2();
    let mut warnings = Vec::new();
    if data.iter().any(|x| x.abs() >= 0.9999) {
        warnings.push("The recording reaches full scale and may be clipped.".into());
    }
    if peak_power < 1e-5 {
        warnings.push("Low recording level; noise may affect the fit.".into());
    }
    if harmonicity < 0.85 {
        warnings.push("Noise or non-harmonic energy will be lost.".into());
    }
    if pitch_span_cents > 50.0 {
        warnings.push(
            "Pitch varies; the instrument follows played notes, not the recorded pitch changes."
                .into(),
        );
    }

    let mut rms = level_curve(data, channels, f64::from(rate), fundamental_hz);
    let block = length as f64 / rms.len() as f64;
    let ms = block * 1000.0 / f64::from(rate);
    let gate = rms.iter().copied().fold(0.0, f64::max) * 0.02;
    let first = rms
        .iter()
        .position(|&x| x > gate)
        .ok_or("No audible sustain")?;
    let last = rms.iter().rposition(|&x| x > gate).unwrap();
    let rms = &mut rms[first..=last];
    let window_blocks = (100.0 / ms).ceil() as usize;
    if rms.len() < window_blocks
        || rms
            .windows(window_blocks)
            .any(|w| w.iter().all(|&x| x <= gate))
    {
        return Err("Select one sustained note without silent gaps".into());
    }
    let (from, to, error) = fit_endpoints(&frames, first as f64 * block, rms.len() as f64 * block);
    if error > 0.35 {
        warnings.push("A linear morph misses some timbre changes. Try a shorter selection.".into());
    }
    let mut spectra = [from, to, frames[0].levels, frames.last().unwrap().levels].map(normalize);
    while spectra.iter().all(|s| s.last() == Some(&0.0)) {
        for s in &mut spectra {
            s.pop();
        }
    }
    let [harmonics, target, measured_start, measured_end] = spectra;
    if harmonics[0].max(target[0]) < 0.05 {
        warnings.push(
            "Weak or missing fundamental; check the octave or supply a reference pitch.".into(),
        );
    }
    let synth = fit_envelope(rms, ms, &from, &to, target);
    check_cancelled(cancel)?;
    Ok(InstrumentCapture {
        fundamental_hz,
        harmonics,
        synth,
        measured_start,
        measured_end,
        harmonicity,
        pitch_span_cents,
        warnings,
    })
}

// Use roughly 10 ms of whole cycles, distributing the remainder across
// the note rather than dropping part of the release at the last block.
fn level_curve(data: &[f64], channels: usize, rate: f64, hz: f64) -> Vec<f64> {
    let length = data.len() / channels;
    let block = (rate / hz * (hz / 100.0).round()).round() as usize;
    let count = (length as f64 / block as f64).round() as usize;
    (0..count)
        .map(|i| {
            let start = (length - block) * i / (count - 1);
            let chunk = &data[start * channels..(start + block) * channels];
            let mut energy = 0.0;
            for ch in 0..channels {
                let samples = chunk.iter().skip(ch).step_by(channels);
                let mean = samples.clone().sum::<f64>() / block as f64;
                energy += samples.map(|x| (x - mean).powi(2)).sum::<f64>();
            }
            (energy / chunk.len() as f64).sqrt()
        })
        .collect()
}

fn normalize(levels: Spectrum) -> Vec<f64> {
    let peak = levels.iter().copied().fold(0.0, f64::max);
    levels
        .iter()
        .map(|x| (x / peak * 1000.0).round() / 1000.0)
        .collect()
}

// Carmen interpolates sum-normalized spectra. Regress each partial against
// actual note progress, including the unobserved half-window at either end.
fn fit_endpoints(frames: &[Frame], start: f64, duration: f64) -> (Spectrum, Spectrum, f64) {
    let time = |f: &Frame| (f.center as f64 - start) / duration;
    let mean = frames.iter().map(time).sum::<f64>() / frames.len() as f64;
    let variance = frames.iter().map(|f| (time(f) - mean).powi(2)).sum::<f64>();
    let mut from = [0.0; 16];
    let mut to = [0.0; 16];
    for frame in frames {
        let sum = frame.levels.iter().sum::<f64>();
        for (i, level) in frame.levels.iter().enumerate() {
            let y = level / sum;
            let slope = y * (time(frame) - mean) / variance;
            from[i] += y / frames.len() as f64 - slope * mean;
            to[i] += y / frames.len() as f64 + slope * (1.0 - mean);
        }
    }
    for spectrum in [&mut from, &mut to] {
        let sum = spectrum.iter().map(|x| x.max(0.0)).sum::<f64>();
        for x in spectrum {
            *x = x.max(0.0) / sum;
        }
    }
    let mut error = 0.0;
    for frame in frames {
        let sum = frame.levels.iter().sum::<f64>();
        let t = time(frame).clamp(0.0, 1.0);
        for (i, level) in frame.levels.iter().enumerate() {
            error += (level / sum - (from[i] + (to[i] - from[i]) * t)).abs();
        }
    }
    (from, to, error / frames.len() as f64)
}

fn fit_envelope(
    rms: &mut [f64],
    ms: f64,
    from: &Spectrum,
    to: &Spectrum,
    target: Vec<f64>,
) -> SynthSettings {
    // A changing spectral shape changes RMS even at constant envelope gain.
    let count = rms.len();
    for (i, level) in rms.iter_mut().enumerate() {
        let t = (i as f64 + 0.5) / count as f64;
        let power = from
            .iter()
            .zip(to)
            .map(|(a, b)| (a + (b - a) * t).powi(2))
            .sum::<f64>();
        *level /= power.sqrt();
    }
    let peak = rms.iter().copied().fold(0.0, f64::max);
    for x in rms.iter_mut() {
        *x /= peak;
    }
    let crossing = |samples: &[f64], level: f64| match samples.iter().position(|&x| x >= level) {
        None | Some(0) => 0.0,
        Some(i) => ms * (i as f64 - 0.5 + (level - samples[i - 1]) / (samples[i] - samples[i - 1])),
    };
    let attack = crossing(rms, 0.85) / 0.85;
    // shortcut: assume a held body after one peak; fit more stages for repeated swells.
    let mut body = rms[count * 55 / 100..=count * 75 / 100].to_vec();
    body.sort_by(f64::total_cmp);
    let mut sustain = body[body.len() / 2];
    let decay = if sustain > 0.97 {
        sustain = 1.0;
        0.0
    } else {
        // Measure the first fall after attack, not a later swell or the release.
        let level = (1.0 + sustain) / 2.0;
        rms.windows(2)
            .enumerate()
            .skip((attack / ms) as usize)
            .find(|(_, pair)| pair[0] >= level && pair[1] < level)
            .map_or(0.0, |(i, pair)| {
                let fraction = (pair[0] - level) / (pair[0] - pair[1]);
                2.0 * (ms * (i as f64 + 0.5 + fraction) - attack)
            })
    };
    // Carmen caps gain at remaining_ms / release_ms, not sustain times that ramp.
    rms.reverse();
    let level = (sustain * 0.5).max(0.01);
    let release = crossing(rms, level) / level;
    SynthSettings {
        attack_ms: attack.round().clamp(0.0, 4000.0),
        decay_ms: decay.round().clamp(0.0, 4000.0),
        sustain: (sustain * 1000.0).round() / 1000.0,
        release_ms: release.round().clamp(0.0, 4000.0),
        target,
        lowpass_hz: 0.0, // The measured spectra already include any filtering.
    }
}
