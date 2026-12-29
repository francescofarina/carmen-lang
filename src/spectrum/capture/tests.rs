use super::*;
use crate::{audio::AudioRender, performance::Performance, spectra::Patch, Value};
use std::f64::consts::TAU;

fn note(rate: u32, signal: impl Fn(f64) -> f64) -> Vec<f32> {
    (0..rate)
        .map(|i| signal(f64::from(i) / f64::from(rate)) as f32)
        .collect()
}

fn render(instrument: &str, pitch: &str) -> Vec<f32> {
    let source =
        format!("score {{ @tempo 120; timeline {{ part {{ {instrument} 1/2 {pitch}; }}; }}; }};");
    let Value::Score(score) = crate::run(&source).unwrap() else {
        panic!()
    };
    let performance = Performance::from_score(&score).unwrap();
    let audio = AudioRender::new(&score, &performance, 0.0..0.5, |_| true).unwrap();
    let mut mono = vec![0.0; audio.frame_count()];
    audio.fill(0, &mut mono, &mut vec![0.0; audio.frame_count()]);
    mono
}

#[test]
fn captures_a_vowel_morph_and_replays_it_at_a_new_pitch_without_the_recording() {
    let original = render(
        "@harmonics [0.6, 0.1, 1, 0.5]; @synth (80, 180, 0.62, 160, [1, 0.45, 0.12, 0], 0);",
        "a3",
    );
    let fit = capture_mono(&original, SAMPLE_RATE, None, None).unwrap();
    drop(original);
    assert!(fit.warnings.is_empty(), "{fit:?}");
    assert!((fit.fundamental_hz - 220.0).abs() < 0.1);
    assert!(fit.harmonicity > 0.97);
    assert!(fit.measured_start[0] > fit.harmonics[0]);
    assert!(fit.measured_end[2] > fit.synth.target[2]);
    assert!((fit.synth.attack_ms - 80.0).abs() <= 10.0);
    assert!((fit.synth.decay_ms - 180.0).abs() <= 15.0);
    assert!((fit.synth.sustain - 0.62).abs() < 0.025);
    assert!((fit.synth.release_ms - 160.0).abs() <= 15.0);
    let patch = Patch::new(fit.harmonics.clone(), fit.synth.clone()).unwrap();
    let replay = render(&format!("@synth {};", patch.source()), "a4");
    let again = capture_mono(&replay, SAMPLE_RATE, None, None).unwrap();
    assert!((again.fundamental_hz - 440.0).abs() < 0.1);
    for result in [fit, again] {
        for (levels, expected) in [
            (&result.harmonics, [0.6, 0.1, 1.0, 0.5]),
            (&result.synth.target, [1.0, 0.45, 0.12, 0.0]),
        ] {
            assert!(levels.len() >= expected.len());
            assert!(
                levels
                    .iter()
                    .zip(expected)
                    .all(|(a, b)| (a - b).abs() < 0.02),
                "{result:?}"
            );
        }
    }
}

#[test]
fn fits_physical_time_across_rates_and_ignores_leading_and_trailing_quiet() {
    for (rate, hz) in [(8000, 80.0), (44100, 271.4), (96000, 698.5)] {
        let samples = note(rate, |t| {
            let gain = ((t - 0.1) / 0.12).min((0.9 - t) / 0.16).clamp(0.0, 1.0);
            gain * 0.5 * (TAU * hz * t).sin()
        });
        let fit = capture_mono(&samples, rate, None, None).unwrap();
        assert!((fit.fundamental_hz - hz).abs() < 0.25, "{fit:?}");
        assert!((fit.synth.attack_ms - 120.0).abs() < 15.0, "{fit:?}");
        assert!((fit.synth.release_ms - 160.0).abs() < 20.0, "{fit:?}");
        assert!(fit.synth.sustain > 0.96);
    }
}

#[test]
fn a_late_swell_does_not_extend_the_initial_decay() {
    let samples = note(16000, |t| {
        let gain = if t < 0.1 {
            t / 0.1
        } else if t < 0.3 {
            1.0 - 2.0 * (t - 0.1)
        } else {
            0.6 + 3.0 * (t - 0.9).max(0.0)
        };
        0.5 * gain * (TAU * 300.0 * t).sin()
    });
    let fit = capture_mono(&samples, 16000, None, None).unwrap();
    assert!((fit.synth.decay_ms - 200.0).abs() < 15.0, "{fit:?}");
}

#[test]
fn tracks_pitch_drift_and_reports_that_the_gesture_will_not_be_replayed() {
    let samples = note(16000, |t| {
        let phase = TAU * (190.0 * t + 20.0 * t * t);
        0.3 * phase.sin() + 0.25 * (2.0 * phase).sin()
    });
    let fit = capture_mono(&samples, 16000, None, None).unwrap();
    assert!((fit.fundamental_hz - 210.0).abs() < 1.0, "{fit:?}");
    assert!((220.0..330.0).contains(&fit.pitch_span_cents));
    assert!(fit.warnings.iter().any(|s| s.contains("Pitch")));
}

#[test]
fn high_harmonicity_does_not_hide_a_timbre_that_changes_twice() {
    let samples = note(16000, |t| {
        let phase = TAU * 240.0 * t;
        let middle = if (0.3..0.7).contains(&t) { 0.75 } else { 0.0 };
        (0.9 - middle) * phase.sin() + middle * (3.0 * phase).sin()
    });
    let fit = capture_mono(&samples, 16000, None, None).unwrap();
    assert!(fit.harmonicity > 0.9);
    assert!(fit.warnings.iter().any(|s| s.contains("linear morph")));
    assert_eq!(fit.measured_start[2], 0.0);
    assert!(fit.harmonics[2] > 0.3);
}

#[test]
fn accepts_selection_and_pitch_boundaries_without_aliasing_ultrasonic_partials() {
    for (rate, hz) in [(8000, 50.0), (192000, 2000.0)] {
        let samples = note(rate, |t| {
            let phase = TAU * hz * t;
            0.5 * phase.sin() + 0.2 * (12.0 * phase).sin()
        });
        let fit = capture_mono(&samples[..rate as usize / 5], rate, None, None).unwrap();
        assert!((fit.fundamental_hz - hz).abs() < 0.25);
        if hz == 2000.0 {
            assert_eq!(fit.harmonics, [1.0]);
        } else {
            assert!((fit.harmonics[11] - 0.4).abs() < 0.02);
        }
        let fit = capture_mono(&samples.repeat(4), rate, Some(hz), None).unwrap();
        Patch::new(fit.harmonics, fit.synth).unwrap();
    }
}

#[test]
fn separates_a_missing_fundamental_from_a_user_selected_octave() {
    let samples = note(22050, |t| {
        let phase = TAU * 173.7 * t;
        0.5 * (2.0 * phase).sin() + 0.3 * (3.0 * phase).sin() + 0.12 * (16.0 * phase).sin()
    });
    let fit = capture_mono(&samples, 22050, None, None).unwrap();
    assert!((fit.fundamental_hz - 173.7).abs() < 0.25, "{fit:?}");
    assert_eq!(fit.harmonics.len(), 16);
    assert!((fit.harmonics[15] - 0.24).abs() < 0.015);
    assert!(fit.warnings.iter().any(|s| s.contains("missing")));
    let sine = note(8000, |t| 0.3 * (TAU * 330.5 * t).sin());
    let fit = capture_mono(&sine, 8000, Some(165.25), None).unwrap();
    assert_eq!(fit.fundamental_hz, 165.25);
    assert_eq!(fit.harmonics, [0.0, 1.0]);
    assert!(capture_mono(&sine, 8000, Some(220.0), None).is_err());
}

#[test]
fn reads_only_the_selected_stereo_pcm_including_opposite_polarities() {
    let path = std::env::temp_dir().join(format!("carmen-capture-{}.wav", std::process::id()));
    let mut wav = hound::WavWriter::create(
        &path,
        hound::WavSpec {
            channels: 2,
            sample_rate: 8000,
            bits_per_sample: 16,
            sample_format: hound::SampleFormat::Int,
        },
    )
    .unwrap();
    for i in 0..8000 {
        let hz = if i < 4000 { 440.0 } else { 260.0 };
        let sample =
            (35000.0 * (TAU * hz * f64::from(i) / 8000.0).sin()).clamp(-32767.0, 32767.0) as i16;
        wav.write_sample(sample).unwrap();
        wav.write_sample(-sample).unwrap();
    }
    wav.finalize().unwrap();
    let result = capture_wav(&path, 0.5, 0.5, None, None);
    assert!(capture_wav(&path, 0.5, 0.6, None, None).is_err());
    assert!(capture_wav(&path, f64::NAN, 0.2, None, None).is_err());
    std::fs::remove_file(path).unwrap();
    let fit = result.unwrap();
    assert!((fit.fundamental_hz - 260.0).abs() < 0.25, "{fit:?}");
    assert!(fit.warnings.iter().any(|s| s.contains("clipped")));
}

#[test]
fn rejects_unvoiced_inharmonic_out_of_range_and_invalid_selections() {
    let mut seed = 7_u32;
    let noise: Vec<_> = (0..8000)
        .map(|_| {
            seed = seed.wrapping_mul(1664525).wrapping_add(1013904223);
            seed as f32 / u32::MAX as f32 - 0.5
        })
        .collect();
    for bad in [
        noise,
        vec![0.0; 8000],
        vec![f32::NAN; 8000],
        vec![1.0; 1599],
        vec![1.0; 32001],
        note(8000, |t| 1e-6 * (TAU * 220.0 * t).sin()),
        note(8000, |t| 0.3 * (TAU * 2500.0 * t).sin()),
        note(8000, |t| 0.3 * (TAU * 30.0 * t).sin()),
        note(8000, |t| {
            if (0.11..0.19).contains(&t) {
                0.3 * (TAU * 240.0 * t).sin()
            } else {
                0.0
            }
        }),
        note(8000, |t| {
            if (0.4..0.6).contains(&t) {
                0.0
            } else {
                0.2 * (TAU * 220.0 * t).sin()
            }
        }),
        note(8000, |t| {
            0.3 * ((TAU * 440.0 * t).sin() + (TAU * 635.0 * t).sin())
        }),
    ] {
        assert!(capture_mono(&bad, 8000, None, None).is_err());
    }
    let sine = note(8000, |t| 0.001 * (TAU * 220.0 * t).sin());
    assert!(!capture_mono(&sine, 8000, None, None)
        .unwrap()
        .warnings
        .is_empty());
    for hz in [f64::NAN, f64::INFINITY, 0.0, 30.0, 2100.0] {
        assert!(capture_mono(&sine, 8000, Some(hz), None).is_err());
    }
    let signal = EvaluationCancellation::default();
    signal.cancel();
    assert!(capture_mono(&sine, 8000, None, Some(&signal))
        .unwrap_err()
        .contains("cancelled"));
}
