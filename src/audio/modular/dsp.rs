use std::f64::consts::{PI, SQRT_2, TAU};

use super::RATE;
pub(super) const DELAY_SAMPLES: usize = RATE as usize / 2;

fn control(value: f64, min: f64, max: f64) -> f64 {
    // Unlike clamp, max also replaces a NaN before it can poison persistent state.
    value.max(min).min(max)
}

#[derive(Clone, Copy, Debug)]
pub(super) enum Wave {
    Sine,
    Saw,
    Square,
    Triangle,
    Noise,
}

pub(super) fn oscillator(
    wave: Wave,
    phase: &mut f64,
    frequency: f64,
    frame: u64,
    seed: u32,
) -> f64 {
    let step = control(frequency, 0.0, 20_000.0) / RATE;
    let t = if *phase == 1.0 { 0.0 } else { *phase };
    let next = t + step;
    *phase = if next >= 1.0 { next - 1.0 } else { next };

    // Quadratic polyBLEP at jumps; its cubic integral rounds the triangle's corners.
    let edge = |distance: f64| {
        if distance < step {
            1.0 - distance / step
        } else {
            0.0
        }
    };
    let sign = if t < 0.5 { 1.0 } else { -1.0 };
    match wave {
        Wave::Sine => (TAU * t).sin(),
        Wave::Saw => 2.0 * t - 1.0 + sign * edge(t.min(1.0 - t)).powi(2),
        Wave::Square => sign * (1.0 - edge(t.min(1.0 - t)).powi(2) - edge((t - 0.5).abs()).powi(2)),
        Wave::Triangle => {
            let center = (t - 0.5).abs();
            let correction = edge(t.min(1.0 - t)).powi(3) - edge(center).powi(3);
            1.0 - 4.0 * center + (4.0 / 3.0) * step * correction
        }
        Wave::Noise => noise(frame, seed),
    }
}

pub(super) fn noise(frame: u64, seed: u32) -> f64 {
    // SplitMix64 finalizer on a note-local counter, independent of render order.
    let mut x = frame.wrapping_add((u64::from(seed) + 1).wrapping_mul(0x9e37_79b9_7f4a_7c15));
    x = (x ^ (x >> 30)).wrapping_mul(0xbf58_476d_1ce4_e5b9);
    x = (x ^ (x >> 27)).wrapping_mul(0x94d0_49bb_1331_11eb);
    f64::from((x ^ (x >> 31)) as i32) / 2_147_483_648.0
}

#[derive(Clone, Copy, Debug, Default)]
pub(super) struct Filter {
    band: f64,
    low: f64,
}

impl Filter {
    pub(super) fn tick(&mut self, input: f64, cutoff: f64, resonance: f64) -> f64 {
        // Trapezoidal state-variable filter: both integrators retain their state across modulation.
        let g = ((PI / RATE) * control(cutoff, 20.0, 20_000.0)).tan();
        let damping = SQRT_2 + (0.1 - SQRT_2) * control(resonance, 0.0, 1.0);
        let band = (self.band + g * (input - self.low)) / (1.0 + g * (g + damping));
        let low = self.low + g * band;
        self.band = 2.0 * band - self.band;
        self.low = 2.0 * low - self.low;
        if self.band.abs() + self.low.abs() < 1e-24 {
            *self = Self::default();
        }
        low
    }
}

#[derive(Clone)]
pub(super) struct Delay {
    buffer: Box<[f64]>,
    next: usize,
    filled: usize,
}

impl Delay {
    #[cfg(test)]
    pub(super) fn new() -> Self {
        Self::with_capacity(DELAY_SAMPLES)
    }

    pub(super) fn with_capacity(samples: usize) -> Self {
        Self {
            buffer: vec![0.0; samples].into_boxed_slice(),
            next: 0,
            filled: 0,
        }
    }

    pub(super) fn reset(&mut self) {
        self.next = 0;
        self.filled = 0;
    }

    pub(super) fn copy_from(&mut self, other: &Self) {
        // Until the first wrap, only the prefix has been written since reset.
        self.buffer[..other.filled].copy_from_slice(&other.buffer[..other.filled]);
        self.next = other.next;
        self.filled = other.filled;
    }

    pub(super) fn tap(&self, age: usize) -> f64 {
        if age > self.filled {
            0.0
        } else if age <= self.next {
            self.buffer[self.next - age]
        } else {
            self.buffer[self.next + self.buffer.len() - age]
        }
    }

    pub(super) fn read(&self, samples: f64) -> f64 {
        let age = samples as usize;
        let near = self.tap(age);
        near + (samples - age as f64) * (self.tap(age + 1) - near)
    }

    pub(super) fn push(&mut self, value: f64) {
        self.buffer[self.next] = value.clamp(-4.0, 4.0);
        self.next += 1;
        if self.next == self.buffer.len() {
            self.next = 0;
        }
        self.filled = (self.filled + 1).min(self.buffer.len());
    }

    pub(super) fn tick(&mut self, input: f64, time_ms: f64, feedback: f64, mix: f64) -> f64 {
        let wet = self.read(control(time_ms, 1.0, 500.0) * (RATE / 1000.0));
        self.push(input + control(feedback, 0.0, 0.9) * wet);
        blend(input, wet, mix).clamp(-4.0, 4.0)
    }
}

pub(super) fn blend(dry: f64, wet: f64, mix: f64) -> f64 {
    let mix = control(mix, 0.0, 1.0);
    dry * (1.0 - mix) + wet * mix
}

pub(super) fn drive(input: f64, amount: f64, mix: f64) -> f64 {
    blend(input, (input * control(amount, 1.0, 20.0)).tanh(), mix)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn oscillator_wraps_clamps_and_smooths_edges() {
        let mut phase = 0.75;
        assert_eq!(oscillator(Wave::Sine, &mut phase, RATE / 4.0, 0, 0), -1.0);
        assert_eq!(phase, 0.0);
        assert_eq!(oscillator(Wave::Saw, &mut phase, RATE, 0, 0), 0.0);
        assert_eq!(phase, 20_000.0 / RATE);
        assert_eq!(oscillator(Wave::Square, &mut 0.5, 440.0, 0, 0), 0.0);
        let peak = oscillator(Wave::Triangle, &mut 0.5, 440.0, 0, 0);
        assert!((0.98..1.0).contains(&peak));
        assert_eq!(oscillator(Wave::Triangle, &mut 0.5, -1.0, 0, 0), 1.0);
    }

    #[test]
    fn noise_depends_only_on_seed_and_full_frame() {
        let noise = |age, seed| oscillator(Wave::Noise, &mut 0.0, 0.0, age, seed);
        let sample = noise(5, 17);
        assert_ne!(sample, noise(5, 18));
        assert_ne!(sample, noise(5 + (1 << 32), 17));
        assert_eq!(sample, oscillator(Wave::Noise, &mut 0.25, 880.0, 5, 17));
    }

    #[test]
    fn lowpass_passes_dc_and_rejects_nyquist() {
        let mut filter = Filter::default();
        for i in 0..2000 {
            let input = if i % 2 == 0 { 2.0 } else { 0.0 };
            let out = filter.tick(input, 1000.0, 0.0);
            if i >= 1000 {
                assert!((out - 1.0).abs() < 1e-10);
            }
        }
    }

    #[test]
    fn lowpass_stays_stable_under_audio_rate_modulation() {
        let mut filter = Filter::default();
        for i in 0..100_000 {
            let cutoff = if i % 2 == 0 { 20.0 } else { 20_000.0 };
            let resonance = if i % 7 == 0 { 0.0 } else { 1.0 };
            let input = if i % 5 < 2 { 4.0 } else { -4.0 };
            assert!(filter.tick(input, cutoff, resonance).abs() < 64.0);
        }
    }

    #[test]
    fn fractional_delay_splits_impulse_and_repeats_it() {
        let mut delay = Delay::new();
        for i in 0..91 {
            let expected = match i {
                44 => 0.9,
                45 => 0.1,
                88 => 0.405,
                89 => 0.09,
                90 => 0.005,
                _ => 0.0,
            };
            let out = delay.tick(if i == 0 { 1.0 } else { 0.0 }, 1.0, 0.5, 1.0);
            assert!((out - expected).abs() < 1e-12);
        }
    }

    #[test]
    fn delay_reads_full_capacity_before_overwrite_and_reset_hides_old_taps() {
        let mut delay = Delay::new();
        for _ in 0..DELAY_SAMPLES {
            assert_eq!(delay.tick(4.0, 500.0, 0.9, 1.0), 0.0);
        }
        assert_eq!(delay.tick(4.0, 500.0, 0.9, 1.0), 4.0);
        delay.reset();
        for _ in 0..DELAY_SAMPLES {
            assert_eq!(delay.tick(0.0, 1.0, 0.9, 1.0), 0.0);
        }
    }

    #[test]
    fn delay_snapshot_restores_both_partial_and_wrapped_history() {
        let mut source = Delay::new();
        let mut restored = Delay::new();
        let storage = restored.buffer.as_ptr();
        for count in [100, DELAY_SAMPLES] {
            for i in 0..count {
                source.tick((i % 7) as f64 - 3.0, 1.5, 0.8, 0.0);
            }
            restored.copy_from(&source);
            assert_eq!(storage, restored.buffer.as_ptr());
            let mut expected = source.clone();
            for _ in 0..DELAY_SAMPLES {
                let out = restored.tick(0.0, 500.0, 0.9, 1.0);
                assert_eq!(out, expected.tick(0.0, 500.0, 0.9, 1.0));
                assert!(out.abs() <= 4.0);
            }
        }
    }

    #[test]
    fn drive_blends_dry_with_bounded_symmetric_saturation() {
        assert_eq!(drive(0.25, 20.0, 0.0), 0.25);
        let wet = drive(0.25, 20.0, 1.0);
        assert!((0.99..=1.0).contains(&wet));
        assert_eq!(drive(-0.25, 40.0, 1.0), -wet);
        assert_eq!(drive(0.25, 20.0, 0.5), 0.5 * (0.25 + wet));
    }
}
