//! Per-note sources and processors. Buffer sizes follow the declared pitch,
//! delay and grain limits. All storage is prepared before playback.

use super::dsp::{blend, noise, Delay};
use super::RATE;
use std::f64::consts::{PI, TAU};
use std::sync::OnceLock;

const SIZE: usize = 1024;
const BANDS: usize = 5;
type Table = [f64; SIZE + 1];

/// Sine, odd harmonics and a bright reed. Adjacent octave bands fade
/// together before the top partial reaches Nyquist.
pub(super) struct Bank(Vec<[Table; 3]>);

impl Bank {
    /// Call once at plan construction, never from the callback.
    pub(super) fn prepare() -> &'static Self {
        static BANK: OnceLock<Bank> = OnceLock::new();
        BANK.get_or_init(|| {
            let mut bands = vec![[[0.0; SIZE + 1]; 3]; BANDS];
            for (band, tables) in bands.iter_mut().enumerate() {
                for i in 0..SIZE {
                    let phase = TAU * i as f64 / SIZE as f64;
                    tables[0][i] = phase.sin();
                    for h in 1..=(1 << band) {
                        let partial = (phase * f64::from(h)).sin() / f64::from(h);
                        if h % 2 == 1 {
                            tables[1][i] += partial * 0.95;
                        }
                        tables[2][i] += partial * 0.56;
                    }
                }
                for table in tables {
                    table[SIZE] = table[0];
                }
            }
            Self(bands)
        })
    }

    fn lookup(&self, phase: f64, frequency: f64, position: f64) -> f64 {
        let x = phase * SIZE as f64;
        let i = (x as usize).min(SIZE - 1);
        let frac = x - i as f64;
        let read = |table: &Table| table[i] + frac * (table[i + 1] - table[i]);
        let morph = |band: usize| {
            let tables = &self.0[band];
            let first = usize::from(position >= 0.5);
            let a = read(&tables[first]);
            a + (position * 2.0 - first as f64) * (read(&tables[first + 1]) - a)
        };
        let harmonics = (RATE * 0.49 / frequency.max(1.0)).max(1.0);
        if harmonics >= 32.0 {
            return morph(BANDS - 1);
        }
        if harmonics < 2.0 {
            return morph(0);
        }
        let upper = (harmonics as u32).ilog2() as usize;
        let t = harmonics / (1 << upper) as f64 - 1.0;
        let lower = morph(upper - 1);
        lower + t * (morph(upper) - lower)
    }

    pub(super) fn tick(&self, phase: &mut f64, frequency: f64, position: f64) -> f64 {
        let frequency = frequency.clamp(0.0, 20_000.0);
        let out = self.lookup(*phase, frequency, position);
        *phase += frequency / RATE;
        if *phase >= 1.0 {
            *phase -= 1.0;
        }
        out
    }
}

#[derive(Clone, Copy, Default)]
struct Grain {
    phase: f64,
    ratio: f64,
    progress: f64,
    step: f64,
}

#[derive(Clone, Copy, Default)]
pub(super) struct Cloud {
    // At most six 100 ms grains at 60 starts/s, plus a rounding guard.
    grains: [Grain; 7],
    cursor: usize,
    until_next: f64,
    serial: u64,
}

impl Cloud {
    pub(super) fn tick(&mut self, bank: &Bank, hz: f64, seed: u32, params: [f64; 4]) -> f64 {
        let [size, density, spread, position] = params;
        if self.until_next <= 0.0 {
            let phase = 0.5 + noise(self.serial, seed) * 0.5;
            let cents = noise(self.serial + 1, seed) * spread;
            self.serial += 2;
            self.grains[self.cursor] = Grain {
                phase,
                ratio: (cents / 1200.0).exp2(),
                progress: 0.0,
                step: 1000.0 / (size * RATE),
            };
            self.cursor = (self.cursor + 1) % self.grains.len();
            self.until_next += 1.0;
        }
        self.until_next -= density / RATE;
        let mut total = 0.0;
        let mut power = 0.0;
        for grain in &mut self.grains {
            if grain.step == 0.0 || grain.progress >= 1.0 {
                continue;
            }
            let weight = (PI * grain.progress).sin().powi(2);
            let wave = bank.tick(&mut grain.phase, hz * grain.ratio, position);
            total += weight * wave;
            power += weight * weight;
            grain.progress += grain.step;
        }
        total / power.max(1.0).sqrt()
    }
}

// One pitch period of excitation followed by a damped feedback delay.
// Compensate for the two-tap loss filter's fractional phase delay.
pub(super) fn pluck(
    line: &mut Delay,
    phase: &mut f64,
    hz: f64,
    decay: f64,
    damping: f64,
    age: u64,
    seed: u32,
) -> f64 {
    let hz = hz.clamp(12.0, 8_000.0);
    let period = RATE / hz;
    let loss = 0.5 * damping;
    let delay = period - loss;
    let a = line.read(delay);
    let filtered = a + loss * (line.read(delay + 1.0) - a);
    let mut sample = filtered * (-std::f64::consts::LN_10 * 3.0 / (hz * decay)).exp();
    if *phase < 1.0 {
        let angle = TAU * *phase;
        let edge = noise(age, seed) - noise(age.wrapping_add(1), seed);
        sample += 0.55 * angle.sin()
            + 0.23 * (2.0 * angle).sin()
            + 0.14 * (3.0 * angle).sin()
            + 0.1 * edge;
        *phase += 1.0 / period;
    }
    line.push(sample);
    sample
}

pub(super) fn chorus(
    line: &mut Delay,
    phase: &mut f64,
    input: f64,
    rate: f64,
    depth: f64,
    mix: f64,
) -> f64 {
    let a = (TAU * *phase).sin();
    let b = (TAU * (*phase + 0.33)).sin();
    let samples = RATE / 1000.0;
    let wet =
        0.5 * (line.read((12.0 + a * depth) * samples) + line.read((19.0 + b * depth) * samples));
    line.push(input);
    *phase += rate / RATE;
    if *phase >= 1.0 {
        *phase -= 1.0;
    }
    blend(input, wet, mix)
}

// Two sparse FIR impulse responses, indexed in samples. The input at t=0
// and twelve reflections model a wooden body and a longer metallic resonator.
const IR: [(usize, f64, f64); 12] = [
    (7, 0.22, -0.11),
    (17, 0.15, 0.0),
    (29, -0.18, 0.16),
    (40, -0.13, 0.0),
    (61, 0.09, 0.14),
    (97, -0.07, -0.19),
    (157, 0.06, 0.16),
    (211, 0.04, -0.14),
    (307, -0.025, 0.1),
    (461, 0.0, -0.08),
    (613, 0.0, 0.07),
    (947, 0.0, 0.045),
];

pub(super) fn convolve(line: &mut Delay, input: f64, color: f64, mix: f64) -> f64 {
    let mut wet = input * (0.62 - 0.18 * color);
    for (offset, wood, metal) in IR {
        wet += line.tap(offset) * (wood + color * (metal - wood));
    }
    line.push(input);
    blend(input, wet, mix)
}

pub(super) const ROOM_TAPS: [usize; 4] = [1097, 1327, 1559, 1789];

/// Four mutually coupled lines. The normalized Hadamard matrix preserves
/// energy and the feedback gain stays strictly below one.
pub(super) fn reverb(
    lines: &mut [Delay],
    memory: &mut [f64; 4],
    input: f64,
    room: f64,
    damping: f64,
    mix: f64,
) -> f64 {
    for i in 0..4 {
        let tap = lines[i].tap(ROOM_TAPS[i]);
        memory[i] += (1.0 - 0.92 * damping) * (tap - memory[i]);
    }
    let [a, b, c, d] = *memory;
    let feedback = (0.35 + 0.62 * room) * 0.5;
    for (line, sum) in
        lines
            .iter_mut()
            .zip([a + b + c + d, a - b + c - d, a + b - c - d, a - b - c + d])
    {
        let next = 0.35 * input + feedback * sum;
        line.push(if next.abs() < 1e-24 { 0.0 } else { next });
    }
    blend(input, 0.5 * (a + b - c + d), mix)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn wavetable_interpolates_in_phase_position_and_band() {
        let bank = Bank::prepare();
        let mut phase = 0.0;
        for frame in 0..44100 {
            let out = bank.tick(&mut phase, 440.0, 0.0);
            let sine = (TAU * 440.0 * f64::from(frame) / RATE).sin();
            assert!((out - sine).abs() < 0.000005);
        }
        let mag = |hz: f64, position: f64, n: f64| {
            let mut phase = 0.0;
            (0..4410)
                .map(|frame| {
                    bank.tick(&mut phase, hz, position)
                        * (TAU * n * hz * f64::from(frame) / RATE).sin()
                })
                .sum::<f64>()
                / 2205.0
        };
        assert!(mag(440.0, 0.5, 2.0).abs() < 1e-6);
        assert!(mag(440.0, 0.5, 3.0) > 0.3);
        assert!((mag(440.0, 0.75, 2.0) - 0.14).abs() < 0.001);
        assert!(mag(440.0, 1.0, 2.0) > 0.27);
        assert!(mag(12000.0, 1.0, 2.0).abs() < 0.00001);
        for hz in [0.0, 220.0, 1250.0, 8100.0, 20000.0] {
            let a = bank.lookup(0.123, hz, 0.5);
            let b = bank.lookup(0.123, hz, 1.0);
            assert!((bank.lookup(0.123, hz, 0.75) - (a + b) * 0.5).abs() < 1e-12);
        }
    }

    #[test]
    fn pluck_holds_fractional_pitch_and_loses_energy() {
        for hz in [55.0, 220.0, 440.0, 659.255, 880.0] {
            let mut line = Delay::with_capacity(3677);
            let mut phase = 0.0;
            let wave: Vec<_> = (0..22050)
                .map(|age| pluck(&mut line, &mut phase, hz, 3.0, 0.35, age, 7))
                .collect();
            // Compare the phase of the fundamental in two tapered windows.
            let measure = |start: usize| {
                let (mut sin, mut cos) = (0.0, 0.0);
                for (i, &sample) in wave[start..start + 8192].iter().enumerate() {
                    let angle = TAU * hz * (i + start) as f64 / RATE;
                    let weighted = sample * (PI * i as f64 / 8192.0).sin().powi(2);
                    sin += weighted * angle.sin();
                    cos += weighted * angle.cos();
                }
                (cos.atan2(sin), sin.hypot(cos))
            };
            let (a, early) = measure(2048);
            let (b, late) = measure(12288);
            assert!(
                late > 50.0 && late < early * 0.75,
                "{hz} Hz: {early} → {late}"
            );
            let drift = (b - a) * RATE / (10240.0 * TAU);
            let cents = 1200.0 * ((hz + drift) / hz).log2();
            println!("pluck {hz} Hz: {cents:.4} cents");
            assert!(cents.abs() < 1.0);
        }
    }

    #[test]
    fn grains_are_windowed_and_repeatable_without_reusing_old_slots() {
        let bank = Bank::prepare();
        let mut cloud = Cloud::default();
        let mut other = Cloud::default();
        for frame in 0..44100 {
            let params = if frame < 4410 {
                [10.0, 2.0, 0.0, 0.5]
            } else {
                [100.0, 60.0, 100.0, 0.9]
            };
            let sample = cloud.tick(bank, 440.0, 19, params);
            assert_eq!(sample, other.tick(bank, 440.0, 19, params));
            if (442..4410).contains(&frame) {
                assert_eq!(sample, 0.0);
            }
            assert!(sample.abs() < 3.0);
        }
        assert!(cloud.serial > 90);
    }

    #[test]
    fn convolution_is_linear_and_bounded_to_the_declared_ir() {
        for color in [0.0, 0.35, 1.0] {
            let mut line = Delay::with_capacity(947);
            let impulse = |age| {
                if age == 0 {
                    return 0.62 - 0.18 * color;
                }
                IR.iter()
                    .find(|(at, _, _)| *at == age)
                    .map_or(0.0, |(_, a, b)| a + (b - a) * color)
            };
            for frame in 0..2000 {
                let input = match frame {
                    0 => 1.0,
                    40 => -0.5,
                    _ => 0.0,
                };
                let wet = convolve(&mut line, input, color, 1.0);
                let expected = impulse(frame)
                    - if frame >= 40 {
                        0.5 * impulse(frame - 40)
                    } else {
                        0.0
                    };
                assert!((wet - expected).abs() < 1e-12, "sample {frame}");
            }
        }
    }

    #[test]
    fn reverb_diffuses_then_decays_and_extreme_modulation_stays_finite() {
        let mut lines = ROOM_TAPS.map(Delay::with_capacity);
        let mut memory = [0.0; 4];
        let mut bins = [0.0; 8];
        for frame in 0..80000 {
            let out = reverb(
                &mut lines,
                &mut memory,
                if frame == 0 { 1.0 } else { 0.0 },
                0.6,
                0.35,
                1.0,
            );
            if frame < ROOM_TAPS[0] {
                assert_eq!(out, 0.0);
            }
            bins[frame / 10000] += out * out;
        }
        assert!(
            bins[0] > 0.01 && bins[1] > 0.0 && bins[7] < bins[0] * 1e-5,
            "{bins:?}"
        );
        let mut phase = 0.0;
        let mut chorus_line = Delay::with_capacity(1280);
        let mut string = Delay::with_capacity(3677);
        let mut excitation = 0.0;
        for i in 0..100000 {
            let x = if i % 7 == 0 { 1.0 } else { 0.0 };
            let wet = reverb(&mut lines, &mut memory, noise(i, 17) * 4.0, 1.0, x, 1.0);
            let shifted = chorus(&mut chorus_line, &mut phase, wet, 5.0, 10.0 * x, 1.0);
            let pulse = pluck(
                &mut string,
                &mut excitation,
                12.0 + x * 8000.0,
                8.0,
                x,
                i,
                5,
            );
            assert!(shifted.abs() <= 4.0 && pulse.abs() <= 4.0);
        }
    }
}
