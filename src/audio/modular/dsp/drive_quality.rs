//! cargo test --release --locked --lib drive_quality -- --include-ignored --nocapture

use super::oversampled::{Drive, LATENCY};
use super::{blend, drive, noise, oscillator, Wave, PI, RATE, TAU};
use rustfft::{num_complex::Complex, FftPlanner};
use std::hint::black_box;
use std::time::Instant;

const N: usize = RATE as usize / 20;
type Frame = [f64; 3];

fn render(input: &[Frame]) -> Vec<f64> {
    let mut state = Drive::default();
    input
        .iter()
        .cycle()
        .take(2 * input.len() + LATENCY)
        .map(|&[x, amount, mix]| state.tick(x, amount, mix))
        .skip(input.len() + LATENCY)
        .collect()
}

// Independent, non-causal implementation: interpolate the periodic signal,
// then explicitly convolve each decimated sample with the full symmetric FIR.
fn offline_wet(input: &[Frame], factor: usize, trim: f64) -> Vec<f64> {
    let n = input.len();
    let mut wet = Vec::with_capacity(n * factor);
    for i in 0..n {
        for j in 0..factor {
            let t = j as f64 / factor as f64;
            let mut x = 0.0;
            for k in -1..=2 {
                let weight = (-1..=2)
                    .filter(|&l| l != k)
                    .map(|l| (t - f64::from(l)) / f64::from(k - l))
                    .product::<f64>();
                let index = (i as i32 + k).rem_euclid(n as i32) as usize;
                x += input[index][0] * weight;
            }
            let amount = input[i][1] * (1.0 - t) + input[(i + 1) % n][1] * t;
            let y = (x * amount).tanh();
            wet.push(y * (1.0 - trim * y * y));
        }
    }
    let radius = 2.5 * factor as f64;
    let end = radius as isize;
    let kernel: Vec<_> = (-end..=end)
        .map(|k| {
            let x = PI * k as f64 / factor as f64;
            let w = PI * k as f64 / radius;
            let sinc = if k == 0 { 1.0 } else { x.sin() / x };
            sinc * (0.42 + 0.5 * w.cos() + 0.08 * (2.0 * w).cos())
        })
        .collect();
    let dc = kernel.iter().sum::<f64>();
    (0..n)
        .map(|i| {
            let base = wet.len() + i * factor - end as usize;
            let out = kernel
                .iter()
                .enumerate()
                .map(|(j, w)| wet[(base + j) % wet.len()] * w)
                .sum::<f64>();
            out / dc
        })
        .collect()
}

#[derive(Clone, Copy, Default)]
struct Adaa {
    scaled: f64,
    integral: f64,
    dry: f64,
}

impl Adaa {
    fn tick(&mut self, [x, amount, mix]: Frame) -> f64 {
        let scaled = x * amount;
        let integral = scaled.abs() + (-2.0 * scaled.abs()).exp().ln_1p() - std::f64::consts::LN_2;
        let delta = scaled - self.scaled;
        let wet = if delta.abs() < 1e-6 {
            (0.5 * (self.scaled + scaled)).tanh()
        } else {
            (integral - self.integral) / delta
        };
        let out = blend(0.5 * (self.dry + x), wet, mix);
        self.dry = x;
        self.scaled = scaled;
        self.integral = integral;
        out
    }
}

// Keep only the positive-frequency bins below the native Nyquist frequency.
// For a periodic 32x input this is an ideal brick-wall low-pass reference.
fn spectrum(samples: &[f64]) -> Vec<Complex<f64>> {
    let len = samples.len();
    let mut bins: Vec<_> = samples
        .iter()
        .map(|&v| Complex::new(v / len as f64, 0.0))
        .collect();
    FftPlanner::new().plan_fft_forward(len).process(&mut bins);
    bins.truncate(N / 2 + 1);
    bins
}

fn power(bins: &[Complex<f64>]) -> f64 {
    bins[0].norm_sqr() + 2.0 * bins[1..].iter().map(Complex::norm_sqr).sum::<f64>()
}

fn error_db(actual: &[Complex<f64>], reference: &[Complex<f64>]) -> f64 {
    assert_eq!(actual.len(), reference.len());
    let difference: Vec<_> = actual.iter().zip(reference).map(|(a, b)| a - b).collect();
    10.0 * (power(&difference) / power(reference)).log10()
}

struct Metrics {
    folds: f64,
    fundamental: f64,
    third: f64,
    error: f64,
    rms: f64,
}

fn measure(name: &str, hz: usize, out: &[f64], reference: &[Complex<f64>], delay: f64) -> Metrics {
    assert_eq!(out.len(), N);
    let mut bins = spectrum(out);
    for (i, bin) in bins.iter_mut().enumerate() {
        *bin *= Complex::from_polar(1.0, TAU * i as f64 * delay / N as f64);
    }
    let k = hz / 20;
    let db = |power: f64| 10.0 * power.log10();
    let gain = |i: usize| db(bins[i].norm_sqr() / reference[i].norm_sqr());
    let total = power(&bins);
    let target = power(reference);
    let residual = bins[1..12_000 / 20]
        .iter()
        .enumerate()
        .filter(|(i, _)| (i + 1) % (2 * k) != k)
        .map(|(_, z)| z.norm_sqr())
        .sum::<f64>();
    let folds = db(2.0 * residual / total);
    let error = error_db(&bins, reference);
    let rms = db(total / target);
    let (fundamental, third) = (gain(k), gain(3 * k));
    let phase = (bins[k] / reference[k]).arg();
    println!(
        "{name} {hz} Hz: folds {folds:.2}, error {error:.2}, RMS Δ {rms:.2}, \
         h1 Δ {fundamental:.2}, h3 Δ {third:.2} dB, phase {phase:.6} rad"
    );
    assert!(phase.abs() < 1e-6);
    Metrics {
        folds,
        fundamental,
        third,
        error,
        rms,
    }
}

#[test]
fn compare_wet_saturation_to_filtered_high_rate_reference() {
    for (hz, amount) in [
        (440, 8.0),
        (1760, 8.0),
        (3520, 8.0),
        (7040, 8.0),
        (3520, 20.0),
    ] {
        let mut phase = 0.0;
        let input: Vec<_> = (0..N)
            .map(|_| {
                let x = oscillator(Wave::Sine, &mut phase, hz as f64, 0, 0);
                [x, amount, 1.0]
            })
            .collect();
        let high: Vec<_> = (0..N * 32)
            .map(|i| {
                let x = (TAU * hz as f64 * i as f64 / (32.0 * RATE)).sin();
                drive(x, amount, 1.0)
            })
            .collect();
        let reference = spectrum(&high);
        let legacy: Vec<_> = input.iter().map(|s| drive(s[0], amount, 1.0)).collect();
        let mut adaa = Adaa::default();
        adaa.tick(input[N - 1]);
        let integral: Vec<_> = input.iter().map(|&frame| adaa.tick(frame)).collect();
        println!("Drive {amount}×, fully wet");
        let baseline = measure("legacy", hz, &legacy, &reference, 0.0);
        measure("ADAA1", hz, &integral, &reference, 0.5);
        for (name, factor, trim) in [("2x", 2, 0.04), ("3x", 3, 0.04), ("4x no trim", 4, 0.0)] {
            let mut samples = offline_wet(&input, factor, trim);
            if factor == 4 {
                measure("4x before clamp", hz, &samples, &reference, 0.0);
            }
            for sample in &mut samples {
                *sample = sample.clamp(-1.0, 1.0);
            }
            measure(name, hz, &samples, &reference, 0.0);
        }
        let result = measure("4x stream", hz, &render(&input), &reference, 0.0);
        if (hz == 1760 || hz == 3520) && amount == 8.0 {
            assert!(result.folds < -60.0 && result.folds < baseline.folds - 20.0);
            assert!(result.fundamental.abs() < 0.5 && result.third.abs() < 1.3);
            assert!(result.error < -20.0 && result.rms.abs() < 0.6);
        } else if hz == 440 {
            assert!(result.folds < -120.0 && result.rms.abs() < 0.4);
        } else {
            assert!(result.folds < baseline.folds - 15.0);
        }
    }
}

#[test]
fn wet_impulse_dry_path_and_reset_have_one_timeline() {
    for mix in [0.0, 0.5, 1.0] {
        let mut state = Drive::default();
        let mut output = [0.0; 32];
        let center = 12 + LATENCY;
        for (i, value) in output.iter_mut().enumerate() {
            let x = if i == 12 { 0.125 } else { 0.0 };
            *value = state.tick(x, 8.0, mix);
        }
        for (i, &sample) in output.iter().enumerate() {
            assert!(sample.abs() <= output[center]);
            if !(12..=20).contains(&i) || (mix == 0.0 && i != center) {
                assert_eq!(sample, 0.0);
            }
        }
        for offset in 1..=LATENCY {
            assert!((output[center - offset] - output[center + offset]).abs() < 1e-14);
        }
        assert!(output[center] >= 0.125);
        for _ in 0..32 {
            state.tick(4.0, 20.0, mix);
        }
        let saturated = state.tick(4.0, 20.0, mix);
        assert!((saturated - blend(4.0, 0.96, mix)).abs() < 1e-12);
        state = Drive::default();
        for _ in 0..32 {
            assert_eq!(state.tick(0.0, 8.0, 1.0), 0.0);
        }
    }
}

#[test]
fn moving_drive_and_mix_track_the_filtered_reference() {
    let frame = |phase: f64| {
        [
            (176.0 * phase).sin(),
            5.5 + 4.5 * phase.cos(),
            0.55 + 0.45 * (3.0 * phase).sin(),
        ]
    };
    let source = |n| {
        (0..n)
            .map(|i| frame(TAU * i as f64 / n as f64))
            .collect::<Vec<_>>()
    };
    let legacy = |input: &[Frame]| {
        input
            .iter()
            .map(|&[x, a, m]| drive(x, a, m))
            .collect::<Vec<_>>()
    };
    let input = source(N);
    let reference = spectrum(&legacy(&source(N * 32)));
    let before = error_db(&spectrum(&legacy(&input)), &reference);
    let after = error_db(&spectrum(&render(&input)), &reference);
    println!("Automated A7, 20 Hz drive and 60 Hz mix, error {before:.2} → {after:.2} dB");
    assert!(after < -20.0 && after < before);
}

#[test]
fn seeded_automation_matches_direct_convolution_across_snapshots() {
    for seed in [19, 37, 513] {
        let input: Vec<_> = (0..2048)
            .map(|i| {
                let x = 4.0 * noise(i, seed);
                let amount = 10.5 + 9.5 * noise(i, seed + 1);
                let mix = match i % 64 {
                    0..=15 => 0.0,
                    16..=31 => 1.0,
                    _ => 0.5 + 0.5 * noise(i, seed + 2),
                };
                [x, amount, mix]
            })
            .collect();
        let wet = offline_wet(&input, 4, 0.04);
        let mut state = Drive::default();
        let mut snapshot = state;
        for i in 0..2 * input.len() + LATENCY {
            let [x, amount, mix] = input[i % input.len()];
            if i % 47 == 0 {
                snapshot = state;
            }
            let out = state.tick(x, amount, mix);
            assert_eq!(out, snapshot.tick(x, amount, mix));
            assert!(out.is_finite() && out.abs() <= 4.0);
            if i >= input.len() + LATENCY {
                let j = i - input.len() - LATENCY;
                let [dry, _, m] = input[j];
                let expected = blend(dry, wet[j].clamp(-1.0, 1.0), m);
                assert!((out - expected).abs() < 1e-12, "{seed} {j}");
                if m == 0.0 {
                    assert_eq!(out.to_bits(), dry.to_bits());
                }
            }
        }
    }
}

#[test]
#[ignore = "optimized offline cost comparison, not an audio deadline"]
fn benchmark_drive() {
    let source: Vec<_> = (0..4096)
        .map(|i| {
            [
                noise(i, 1),
                10.5 + 9.5 * noise(i, 2),
                0.5 + 0.5 * noise(i, 3),
            ]
        })
        .collect();
    let bench = |name: &str, tick: &mut dyn FnMut(usize, Frame) -> f64| {
        let mut times = [0.0; 256];
        for time in &mut times {
            let now = Instant::now();
            for (i, &args) in source.iter().enumerate() {
                black_box(tick(i % 32, black_box(args)));
            }
            *time = now.elapsed().as_secs_f64() * 1e6;
        }
        times.sort_by(f64::total_cmp);
        println!(
            "{name} 32 voices, 128 frames, median {:.1} µs, p99 {:.1} µs, max {:.1} µs",
            times[128], times[253], times[255]
        );
    };
    bench("legacy", &mut |_, [x, a, m]| drive(x, a, m));
    let mut adaa = [Adaa::default(); 32];
    bench("ADAA1", &mut |i, args| adaa[i].tick(args));
    let mut states = [Drive::default(); 32];
    bench("4x", &mut |i, [x, a, m]| states[i].tick(x, a, m));
    println!("{} bytes per drive", std::mem::size_of::<Drive>());
}
