use super::{blend, control};

pub(in super::super) const LATENCY: usize = 4;

// Positive half (including the center) of a DC-normalized, 21-tap
// Blackman-windowed sinc at 4x. The two endpoints are zero.
const FIR: [f64; 10] = [
    0.2504956793754366,
    0.2165606284957515,
    0.13542711189261247,
    0.05180852974221126,
    0.0,
    -0.0153357236142624,
    -0.01067230520319776,
    -0.003266445154861839,
    0.0,
    0.00023036415402840843,
];

#[derive(Clone, Copy, Debug)]
pub(in super::super) struct Drive {
    input: [f64; LATENCY],
    mix: [f64; LATENCY],
    amount: [f64; 2],
    pending: [f64; 5],
}

impl Default for Drive {
    fn default() -> Self {
        Self {
            input: [0.0; LATENCY],
            mix: [0.0; LATENCY],
            amount: [1.0; 2],
            pending: [0.0; 5],
        }
    }
}

fn saturate(x: f64) -> f64 {
    let y = x.tanh();
    // Leave 0.35 dB at full saturation for FIR overshoot without changing
    // the small-signal slope. The graph's output otherwise clips again.
    y * (1.0 - 0.04 * y * y)
}

impl Drive {
    pub(in super::super) fn tick(&mut self, input: f64, amount: f64, mix: f64) -> f64 {
        debug_assert!(input.is_finite() && input.abs() <= 4.0);
        let [dry, a, b, c] = self.input;
        let [m, m1, m2, m3] = self.mix;
        let [lo, hi] = self.amount;
        debug_assert!((1.0..=20.0).contains(&lo) && (1.0..=20.0).contains(&hi));
        debug_assert!((0.0..=1.0).contains(&m));
        self.input = [a, b, c, input];
        self.mix = [m1, m2, m3, control(mix, 0.0, 1.0)];
        self.amount = [hi, control(amount, 1.0, 20.0)];

        // Cubic Lagrange interpolation between b and c. Interpolate the
        // drive independently to keep automated values inside their bounds.
        let d = input;
        let p = saturate((105.0 * b + 35.0 * c - 7.0 * a - 5.0 * d) * (3.0 * lo + hi) / 512.0);
        let q = saturate((9.0 * (b + c) - a - d) * (lo + hi) / 32.0);
        let r = saturate((35.0 * b + 105.0 * c - 5.0 * a - 7.0 * d) * (lo + 3.0 * hi) / 512.0);
        let s = saturate(c * hi);

        // Transposed polyphase decimation. Only native-rate sums persist.
        let [w0, w1, w2, w3, w4] = self.pending;
        let wet = w0 + FIR[9] * p;
        self.pending = [
            w1 + FIR[5] * p + FIR[6] * q + FIR[7] * r,
            w2 + FIR[1] * p + FIR[2] * q + FIR[3] * r,
            w3 + FIR[3] * p + FIR[2] * q + FIR[1] * r + FIR[0] * s,
            w4 + FIR[7] * p + FIR[6] * q + FIR[5] * r,
            FIR[9] * r,
        ];
        debug_assert!(wet.is_finite() && wet.abs() <= 1.08);
        if m == 0.0 {
            dry
        } else {
            blend(dry, wet.clamp(-1.0, 1.0), m)
        }
    }
}
