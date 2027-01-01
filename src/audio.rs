//! Shared stereo score renderer for Studio and WAV export.

mod modular;
pub use modular::{KeyboardRender, LiveControls, LiveRender};

use crate::core::{MetadataValue, MidiEvent, Part, Score, SynthSettings};
use crate::errors::Result;
use crate::exporter::Exporter;
use crate::performance::{invalid, Performance};
use crate::soundfont::{
    expression_release, project_bank, read_bank, SampleControl, SampleControlKind,
    SampleExpression, SampleNote, SampleTrack, SoundFontChoice,
};
use crate::spectra::{Modulator, Parameter, Patch, Route};
use std::collections::HashMap;
use std::io::Write;
use std::ops::Range;
use std::path::Path;
use std::sync::{Arc, Mutex};

pub const SAMPLE_RATE: u32 = 44_100;
const BLOCK: usize = 8192;
const MODULAR_BUDGET: usize = 4096;
const HISTORY_BUDGET: usize = 8_000_000;
const ROOM_HISTORY: usize = 2 * SAMPLE_RATE as usize;
pub(crate) const SAMPLE_RELEASE: i64 = 2 * SAMPLE_RATE as i64;
pub(crate) const MAX_CONTROLLER_HISTORY: usize = 65_536;

/// Maximum deliberate ring-out, matching the modular delay and room lifetime.
pub const MAX_RING_OUT_FRAMES: usize = 3 * SAMPLE_RATE as usize / 2;

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum RenderEnd {
    #[default]
    Exact,
    /// Release held keys at the end of the selection. Do not start later notes.
    RingOut { frames: usize },
}

/// Stereo sample peak and number of over-range channel samples before mix protection.
#[derive(Clone, Copy, Debug, Default, PartialEq)]
pub struct MixMeter {
    pub peak: f32,
    pub overloads: usize,
}

/// One constant gain for a complete stereo WAV, before final mix protection.
#[derive(Clone, Copy, Debug, Default, PartialEq)]
pub enum WavGain {
    #[default]
    Unity,
    /// Fixed attenuation in the range -96..=0 dB.
    AttenuateDb(f32),
    /// Measure first, then attenuate only if the sample peak exceeds -1 dBFS.
    SafePeak,
}

/// Sample peaks are linear amplitudes, not inter-sample true peaks.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct WavReport {
    pub input: MixMeter,
    pub linear_gain: f32,
    pub output_peak: f32,
}

pub(crate) fn charge_history(remaining: &mut usize, frames: usize) -> Result<()> {
    *remaining = remaining.checked_sub(frames).ok_or_else(|| {
        invalid("Too much audio history to reconstruct. Start earlier or select fewer players.")
    })?;
    Ok(())
}

pub(crate) fn charge_preview(remaining: &mut usize, frames: usize) -> Result<()> {
    *remaining = remaining.checked_sub(frames).ok_or_else(|| {
        invalid("The preview is too dense. Audition a shorter musical expression")
    })?;
    Ok(())
}

#[derive(Debug, Clone, Default)]
pub struct AudioRenderOptions<'a> {
    pub default_soundfont: Option<&'a Path>,
    pub stereo_width: f32,
    pub reverb_wet: f32,
    pub reverb_room: f32,
    pub enable_sf_effects: bool,
}

pub(crate) struct WavExporter<'a> {
    pub project: Option<&'a Path>,
}

impl WavExporter<'_> {
    pub(crate) fn render(&self, score: &Score, end: RenderEnd) -> Result<AudioRender> {
        let performance = Performance::for_delivery(score)?;
        AudioRender::with_end(
            score,
            &performance,
            0.0..performance.length.to_f64(),
            |_| true,
            self.project,
            &AudioRenderOptions::default(),
            end,
        )
    }
}

impl Exporter for WavExporter<'_> {
    fn export(&self, score: &Score, output: &mut dyn Write) -> Result<()> {
        self.render(score, RenderEnd::Exact)?.write_wav(output)
    }

    fn file_extension(&self) -> &'static str {
        "wav"
    }

    fn format_name(&self) -> &'static str {
        "WAV"
    }
}

pub(crate) struct Clock(Vec<(f64, f64, f64)>);

impl Clock {
    pub(crate) fn new(performance: &Performance) -> Self {
        let mut times = vec![(0.0, 0.0, 2.0)];
        for (at, micros) in &performance.tempos {
            let at = at.to_f64();
            let (from, elapsed, rate) = *times.last().unwrap();
            times.push((
                at,
                elapsed + (at - from) * rate,
                4.0 * f64::from(*micros) / 1_000_000.0,
            ));
        }
        Self(times)
    }

    pub(crate) fn seconds(&self, time: f64) -> f64 {
        let index = self
            .0
            .partition_point(|&(at, _, _)| at <= time)
            .saturating_sub(1);
        let (from, elapsed, rate) = self.0[index];
        elapsed + (time - from) * rate
    }

    /// Inverse of `seconds` on the supplied performance, before lane remapping.
    pub(crate) fn score_time(&self, seconds: f64) -> f64 {
        let index = self
            .0
            .partition_point(|&(_, elapsed, _)| elapsed <= seconds)
            .saturating_sub(1);
        let (from, elapsed, rate) = self.0[index];
        from + (seconds - elapsed) / rate
    }
}

#[derive(Clone)]
enum LaneClock {
    Written(Arc<Clock>),
    Delivery(Arc<Clock>, Arc<[Jump]>),
}

struct Jump {
    frame: i64,
    performed: f64,
    written: f64,
}

impl LaneClock {
    fn prepare(score: &Score, performance: &Performance, clock: &Arc<Clock>) -> Result<Self> {
        use crate::common::fraction::Fraction;
        use crate::core::context::{
            repeat_ranges, timeline_pickup, timeline_settings, volta_ranges,
        };
        use crate::core::{ContextChange, MetadataKey, Movement, Timeline};
        use crate::errors::{Position, Span};

        const MAX_JUMPS: usize = 80_000;

        fn context<'a>(
            score: &'a Score,
            (timeline, movement): (&'a Timeline, Option<&'a Movement>),
        ) -> impl Iterator<Item = &'a ContextChange> {
            score
                .context_changes
                .iter()
                .chain(movement.into_iter().flat_map(|m| &m.context_changes))
                .chain(&timeline.context_changes)
        }
        let repeats = score.timelines().any(|pair| {
            context(score, pair).any(|change| matches!(change.value, MetadataValue::Repeat(..)))
        });
        // Normal navigation retains the written length. A validated repeat
        // always adds a positive duration, including the common part of a volta.
        if !repeats || performance.length == score.total_duration() {
            return Ok(Self::Written(Arc::clone(clock)));
        }
        let span = Span::single(Position::start());
        let zero = Fraction::new(0, 1);
        let mut written = zero;
        let mut performed = zero;
        let mut jumps = Vec::new();
        let mut record = |at: Fraction, target: Fraction| -> Result<()> {
            if jumps.len() >= MAX_JUMPS {
                return Err(invalid("Too many repeat jumps for audio automation"));
            }
            let performed = at.to_f64();
            jumps.push(Jump {
                frame: (clock.seconds(performed) * f64::from(SAMPLE_RATE)).round() as i64,
                performed,
                written: target.checked(span)?.to_f64(),
            });
            Ok(())
        };
        for (timeline, movement) in score.timelines() {
            let duration = timeline.total_duration().checked(span)?;
            let mut cursor = zero;
            let changes: Vec<_> = context(score, (timeline, movement)).cloned().collect();
            if changes.iter().any(|c| c.key == MetadataKey::Repeat) {
                let mut meters =
                    timeline_settings(timeline, &changes, "time signatures", |c| {
                        match (&c.key, &c.value) {
                            (MetadataKey::TimeSignature, MetadataValue::TimeSignature(n, d)) => {
                                Some((*n, *d))
                            }
                            _ => None,
                        }
                    })?;
                meters.entry(zero).or_insert((4, 4));
                let pickup = timeline_pickup(timeline, &changes, &meters)?;
                let repeats = repeat_ranges(&changes, duration, &meters, pickup)?;
                let voltas = volta_ranges(&changes, &repeats, duration, &meters, pickup)?;
                for (range, plays) in repeats {
                    performed = (performed + (range.end - cursor)).checked(span)?;
                    cursor = range.end;
                    let turn = voltas.get(&range.end).map_or(range.end, |v| v.0);
                    for _ in 1..plays {
                        record(performed, written + range.start)?;
                        performed = (performed + (turn - range.start)).checked(span)?;
                    }
                    if turn != range.end {
                        record(performed, written + range.end)?;
                    }
                }
            }
            performed = (performed + (duration - cursor)).checked(span)?;
            written = (written + duration).checked(span)?;
        }
        if performed != performance.length {
            return Err(invalid(
                "The repeat map does not match the audio performance",
            ));
        }
        debug_assert!(!jumps.is_empty() && jumps.len() <= MAX_JUMPS);
        debug_assert!(jumps.windows(2).all(|w| w[0].frame <= w[1].frame));
        Ok(Self::Delivery(Arc::clone(clock), jumps.into()))
    }

    fn at(&self, frame: i64) -> f64 {
        let seconds = frame as f64 / f64::from(SAMPLE_RATE);
        match self {
            Self::Written(clock) => clock.score_time(seconds),
            Self::Delivery(clock, jumps) => {
                let time = clock.score_time(seconds);
                let next = jumps.partition_point(|jump| jump.frame <= frame);
                if next == 0 {
                    time
                } else {
                    let jump = &jumps[next - 1];
                    jump.written + (time - jump.performed).max(0.0)
                }
            }
        }
    }
}

#[derive(Clone, Copy)]
struct Envelope {
    attack: f64,
    decay: f64,
    sustain: f64,
    release: f64,
}

impl Envelope {
    fn gain(&self, elapsed: f64, remaining: f64) -> f64 {
        let climb = if self.attack > 0.0 {
            (elapsed / self.attack).min(1.0)
        } else {
            1.0
        };
        let decay = if elapsed < self.attack {
            1.0
        } else if self.decay > 0.0 {
            let progress = ((elapsed - self.attack) / self.decay).min(1.0);
            1.0 + (self.sustain - 1.0) * progress
        } else {
            self.sustain
        };
        let release = if self.release > 0.0 {
            (remaining / self.release).max(0.0)
        } else if remaining < 0.0 {
            0.0
        } else {
            1.0
        };
        (climb * decay).min(release)
    }
}

struct Curve {
    parameter: Parameter,
    points: Vec<(f64, f64)>,
}

fn interpolate(points: &[(f64, f64)], time: f64) -> f64 {
    let next = points.partition_point(|&(t, _)| t <= time);
    let (start, from) = points[next.saturating_sub(1)];
    match points.get(next) {
        Some(&(end, to)) if end > start => from + (to - from) * ((time - start) / (end - start)),
        _ => from,
    }
}

/// Immutable controls shared by all notes of a part. No frame history: the
/// clock and note age are sufficient even in the middle of a tempo ramp.
struct Motion {
    clock: LaneClock,
    origin: i64,
    routes: Vec<Route>,
    curves: Vec<Curve>,
    cutoff: f64,
}

impl Motion {
    fn new(patch: &Patch, clock: &Arc<Clock>, origin: i64) -> Option<Arc<Self>> {
        Self::for_score(patch, &LaneClock::Written(Arc::clone(clock)), origin)
    }

    fn for_score(patch: &Patch, clock: &LaneClock, origin: i64) -> Option<Arc<Self>> {
        if patch.lanes.is_empty() && patch.routes.is_empty() {
            return None;
        }
        let curves = patch
            .lanes
            .iter()
            .filter_map(|lane| {
                Some(Curve {
                    parameter: Parameter::parse(&lane.parameter).ok()?,
                    points: lane
                        .points
                        .iter()
                        .map(|(at, v)| (at.to_f64(), *v))
                        .collect(),
                })
            })
            .collect();
        Some(Arc::new(Self {
            clock: clock.clone(),
            origin,
            routes: patch.routes.clone(),
            curves,
            cutoff: if patch.modulates(Parameter::Cutoff) {
                patch.settings.lowpass_hz
            } else {
                0.0
            },
        }))
    }

    fn apply_lanes(&self, frame: i64, written_offset: f64, shape: &mut Shape) {
        shape.cutoff = self.cutoff;
        if !self.curves.is_empty() {
            let time = self.clock.at(self.origin + frame) + written_offset;
            for curve in &self.curves {
                let value = interpolate(&curve.points, time);
                match curve.parameter {
                    Parameter::Gain => shape.gain = value,
                    Parameter::Morph => shape.morph = value,
                    Parameter::Cutoff => shape.cutoff = value,
                }
            }
        }
    }

    fn modulate(&self, velocity: f64, envelope: f64, shape: &mut Shape) {
        let mut octaves = 0.0;
        for route in &self.routes {
            let signal = match route.source {
                Modulator::Lfo => (std::f64::consts::TAU * route.rate_hz * shape.age
                    / f64::from(SAMPLE_RATE))
                .sin(),
                Modulator::Velocity => velocity,
                Modulator::Envelope => envelope,
            };
            let amount = signal * route.depth;
            match route.destination {
                Parameter::Morph => shape.morph += amount,
                Parameter::Cutoff => octaves += 4.0 * amount,
                // Positive unipolar gain cables open the VCA toward unity.
                Parameter::Gain if route.source != Modulator::Lfo && route.depth > 0.0 => {
                    shape.gain += amount - route.depth;
                }
                Parameter::Gain => shape.gain += amount,
            }
        }
        if octaves != 0.0 && shape.cutoff > 0.0 {
            shape.cutoff = (shape.cutoff * octaves.exp2()).clamp(20.0, 22050.0);
        }
        shape.morph = shape.morph.clamp(0.0, 1.0);
        shape.gain = shape.gain.clamp(0.0, 1.0);
    }
}

#[derive(Clone, Copy)]
enum Span {
    Score(i64),
    Keyboard { released: Option<i64> },
}

impl Span {
    fn envelope(self, envelope: Envelope, tone: &Tone, frame: i64) -> f64 {
        if frame >= tone.end {
            return 0.0;
        }
        let age = (frame - tone.start) as f64;
        match self {
            Self::Score(_) => envelope.gain(age, (tone.end - frame - 1) as f64),
            Self::Keyboard { released: None } => envelope.gain(age, f64::INFINITY),
            Self::Keyboard { released: Some(at) } => {
                // Key-up is not known in advance. Release from the attack/decay
                // level reached at that instant, including for modular ADSRs.
                let held = envelope.gain((at - tone.start) as f64, f64::INFINITY);
                let elapsed = (frame - at) as f64;
                if elapsed >= envelope.release {
                    0.0
                } else {
                    held * (1.0 - elapsed / envelope.release)
                }
            }
        }
    }
}

#[derive(Clone)]
struct Tone {
    start: i64,
    end: i64,
    morph_frames: i64,
    alternate: bool,
    step: f64,
    velocity: f64,
    motion: Option<Arc<Motion>>,
    written_offset: f64,
    expression: Vec<(i64, f64)>,
    left: bool,
    pan: Option<f32>,
    envelope: Envelope,
    partials: Vec<(f64, f64)>,
}

struct Shape {
    age: f64,
    level: f64,
    tail_level: f64,
    envelope: f64,
    morph: f64,
    gain: f64,
    cutoff: f64,
}

impl Tone {
    fn pan_gains(&self) -> (f32, f32) {
        match self.pan {
            None if self.left => (1.0, 0.64),
            None => (0.64, 1.0),
            Some(pan) => {
                let angle = (pan.clamp(-1.0, 1.0) + 1.0) * 0.5 * std::f32::consts::FRAC_PI_2;
                (angle.cos() * 1.16, angle.sin() * 1.16)
            }
        }
    }

    fn shape(&self, frame: i64, span: Span, apply_live: impl FnOnce(&mut Shape)) -> Shape {
        let age = (frame - self.start) as f64;
        let envelope = span.envelope(self.envelope, self, frame);
        let (edge, morph_frames) = match span {
            Span::Score(frames) => (
                ((frame + 1) as f64 / 160.0)
                    .min((frames - frame - 1) as f64 / 160.0)
                    .clamp(0.0, 1.0),
                self.morph_frames as f64,
            ),
            // A held key has no written duration. Match the one-second test
            // note's morph and never retime it when the key is released.
            Span::Keyboard { .. } => (1.0, f64::from(SAMPLE_RATE)),
        };
        let faded = envelope.min(edge);
        // GM2/SF2 velocity curve; preserve expression after the note envelope.
        let level = self.velocity * self.velocity * 0.25;
        let expression = self.gain_at(frame);
        let mut shape = Shape {
            age,
            level: level * expression * faded,
            tail_level: level * expression * edge,
            envelope,
            morph: (age / morph_frames).min(1.0),
            gain: 1.0,
            cutoff: 0.0,
        };
        if let Some(motion) = &self.motion {
            motion.apply_lanes(frame, self.written_offset, &mut shape);
        }
        // A gesture replaces the current lane value, never the note's cables.
        apply_live(&mut shape);
        if let Some(motion) = &self.motion {
            motion.modulate(self.velocity, envelope, &mut shape);
        }
        shape
    }

    fn sample(&self, frame: i64, frames: i64) -> f32 {
        let shape = self.shape(frame, Span::Score(frames), |_| {});
        (shape.level * shape.gain * self.wave_at(shape.age, shape.morph, shape.cutoff)) as f32
    }

    fn wave_at(&self, age: f64, fraction: f64, cutoff: f64) -> f64 {
        let phase = self.step * age;
        if cutoff == 0.0 && self.partials.len() == 1 {
            let (from, target) = self.partials[0];
            return (from + (target - from) * fraction) * phase.sin();
        }
        // Recur over harmonics, not frames: sin((n+1)x) = 2 cos(x) sin(nx) -
        // sin((n-1)x). Absolute note age keeps every seek and chunk identical.
        let (mut current, cos) = phase.sin_cos();
        let mut previous = 0.0;
        let mut wave = 0.0;
        let ratio = if cutoff > 0.0 {
            self.step * f64::from(SAMPLE_RATE) / (std::f64::consts::TAU * cutoff)
        } else {
            0.0
        };
        for (index, &(from, target)) in self.partials.iter().enumerate() {
            let mut level = from + (target - from) * fraction;
            if cutoff > 0.0 {
                let x = (index + 1) as f64 * ratio;
                level /= (1.0 + x * x).sqrt();
            }
            wave += level * current;
            (previous, current) = (current, 2.0 * cos * current - previous);
        }
        wave
    }

    fn gain_at(&self, frame: i64) -> f64 {
        if self.expression.is_empty() {
            return 1.0;
        }
        let next = self.expression.partition_point(|(at, _)| *at <= frame);
        let ratio = match (
            next.checked_sub(1).and_then(|i| self.expression.get(i)),
            self.expression.get(next),
        ) {
            (Some(&(start, from)), Some(&(end, to))) => {
                from + (to - from) * ((frame - start) as f64 / (end - start) as f64)
            }
            (Some(&(_, gain)), None) => gain,
            _ => 1.0,
        };
        let clamped = ratio.max(0.0);
        clamped * clamped
    }
}

struct CombFilter {
    buffer: Vec<f32>,
    index: usize,
    filter_store: f32,
}

impl CombFilter {
    fn new(size: usize) -> Self {
        Self {
            buffer: vec![0.0; size.max(1)],
            index: 0,
            filter_store: 0.0,
        }
    }

    fn reset(&mut self) {
        self.buffer.fill(0.0);
        self.index = 0;
        self.filter_store = 0.0;
    }

    fn process(&mut self, input: f32, feedback: f32, damp1: f32, damp2: f32) -> f32 {
        let output = self.buffer[self.index];
        self.filter_store = output * damp2 + self.filter_store * damp1;
        self.buffer[self.index] = input + self.filter_store * feedback;
        self.index += 1;
        if self.index >= self.buffer.len() {
            self.index = 0;
        }
        output
    }
}

struct AllpassFilter {
    buffer: Vec<f32>,
    index: usize,
}

impl AllpassFilter {
    fn new(size: usize) -> Self {
        Self {
            buffer: vec![0.0; size.max(1)],
            index: 0,
        }
    }

    fn reset(&mut self) {
        self.buffer.fill(0.0);
        self.index = 0;
    }

    fn process(&mut self, input: f32) -> f32 {
        let buf_out = self.buffer[self.index];
        let output = -input + buf_out;
        self.buffer[self.index] = input + buf_out * 0.5;
        self.index += 1;
        if self.index >= self.buffer.len() {
            self.index = 0;
        }
        output
    }
}

/// Zero-dependency Jezar Freeverb stereo room processor.
struct StereoReverb {
    combs_l: [CombFilter; 8],
    combs_r: [CombFilter; 8],
    allpasses_l: [AllpassFilter; 4],
    allpasses_r: [AllpassFilter; 4],
    feedback: f32,
    damp1: f32,
    damp2: f32,
    wet: f32,
}

impl StereoReverb {
    const COMB_TUNING: [usize; 8] = [1116, 1188, 1277, 1356, 1422, 1491, 1557, 1617];
    const ALLPASS_TUNING: [usize; 4] = [556, 441, 341, 225];
    const STEREO_SPREAD: usize = 23;
    const FIXED_GAIN: f32 = 0.015;
    const WET_MAKEUP: f32 = 2.0;

    fn new(sample_rate: u32, room: f32, wet: f32) -> Self {
        let scale = sample_rate as f64 / 44_100.0;
        let scaled = |len: usize| ((len as f64 * scale).round() as usize).max(1);
        let spread = scaled(Self::STEREO_SPREAD);
        let room = if room.is_finite() { room } else { 0.55 };
        let wet = if wet.is_finite() { wet } else { 0.0 };
        let clamped_room = room.clamp(0.3, 0.88);
        let feedback = 0.70 + 0.28 * clamped_room;
        let damp1 = 0.25;
        Self {
            combs_l: Self::COMB_TUNING.map(|n| CombFilter::new(scaled(n))),
            combs_r: Self::COMB_TUNING.map(|n| CombFilter::new(scaled(n) + spread)),
            allpasses_l: Self::ALLPASS_TUNING.map(|n| AllpassFilter::new(scaled(n))),
            allpasses_r: Self::ALLPASS_TUNING.map(|n| AllpassFilter::new(scaled(n) + spread)),
            feedback,
            damp1,
            damp2: 1.0 - damp1,
            wet: wet.clamp(0.0, 1.0),
        }
    }

    fn reset(&mut self) {
        for comb in &mut self.combs_l {
            comb.reset();
        }
        for comb in &mut self.combs_r {
            comb.reset();
        }
        for ap in &mut self.allpasses_l {
            ap.reset();
        }
        for ap in &mut self.allpasses_r {
            ap.reset();
        }
    }

    fn process(&mut self, left: &mut [f32], right: &mut [f32]) {
        let dry_gain = 1.0 - self.wet * 0.35;
        let wet_gain = self.wet * Self::WET_MAKEUP;
        let feedback = self.feedback;
        let damp1 = self.damp1;
        let damp2 = self.damp2;
        for (l, r) in left.iter_mut().zip(right.iter_mut()) {
            let in_l = *l;
            let in_r = *r;
            let input = (in_l + in_r) * Self::FIXED_GAIN;
            let mut out_l = 0.0;
            let mut out_r = 0.0;
            for comb in &mut self.combs_l {
                out_l += comb.process(input, feedback, damp1, damp2);
            }
            for comb in &mut self.combs_r {
                out_r += comb.process(input, feedback, damp1, damp2);
            }
            for ap in &mut self.allpasses_l {
                out_l = ap.process(out_l);
            }
            for ap in &mut self.allpasses_r {
                out_r = ap.process(out_r);
            }
            *l = in_l * dry_gain + out_l * wet_gain;
            *r = in_r * dry_gain + out_r * wet_gain;
        }
    }
}

struct StereoReverbState {
    position: usize,
    verb: StereoReverb,
}

fn soft_limit(x: f32) -> f32 {
    const KNEE: f32 = 0.85;
    let abs = x.abs();
    if abs <= KNEE {
        x
    } else {
        let excess = abs - KNEE;
        let head = 1.0 - KNEE;
        x.signum() * (KNEE + head * (excess / head).tanh())
    }
}

fn seat_pan(label: &str) -> Option<f32> {
    let label = label.to_ascii_lowercase();
    Some(
        if label.contains("violin ii") || label.contains("violin 2") {
            -0.22
        } else if label.contains("violin") {
            -0.48
        } else if label.contains("viola") {
            0.16
        } else if label.contains("cello") || label.contains("violoncello") {
            0.42
        } else if label.contains("double bass") || label.contains("contrabass") {
            0.56
        } else if label.contains("flute") || label.contains("piccolo") {
            -0.24
        } else if label.contains("oboe")
            || label.contains("english horn")
            || label.contains("cor anglais")
        {
            0.18
        } else if label.contains("clarinet") {
            -0.14
        } else if label.contains("bassoon") {
            0.26
        } else if label.contains("horn") {
            -0.34
        } else if label.contains("trumpet") {
            0.28
        } else if label.contains("trombone") || label.contains("tuba") {
            0.40
        } else if label.contains("harp") {
            -0.45
        } else if label.contains("timpani") || label.contains("perc") || label.contains("drum") {
            0.08
        } else if label.contains("piano")
            || label.contains("organ")
            || label.contains("harpsichord")
        {
            0.0
        } else {
            return None;
        },
    )
}

fn orchestral_pan(part: &Part, index: usize, total: usize) -> f32 {
    let pan = part
        .name
        .as_deref()
        .and_then(seat_pan)
        .or_else(|| part.instrument.as_deref().and_then(seat_pan))
        .unwrap_or_else(|| {
            if total > 1 {
                -0.45 + 0.90 * (index as f32 / (total - 1) as f32)
            } else {
                0.0
            }
        });
    pan.clamp(-0.65, 0.65)
}

/// A prepared audition region. Sampled releases and room tails each have two
/// seconds of history. Continuous playback does not truncate their state.
pub struct AudioRender {
    frames: usize,
    lead: usize,
    tones: Vec<Tone>,
    latest_ends: Vec<i64>,
    sampled: Vec<Mutex<SampleTrack>>,
    modular: Vec<Mutex<LiveRender>>,
    reverb: Option<Mutex<StereoReverbState>>,
    use_limiter: bool,
}

pub(crate) enum Mode<'a> {
    Offline(RenderEnd),
    Preview(usize),
    Live(&'a Patch),
}

impl AudioRender {
    /// Use whole-note offsets and a predicate over the evaluated performance tracks.
    pub fn new(
        score: &Score,
        performance: &Performance,
        range: Range<f64>,
        audible: impl Fn(usize) -> bool,
    ) -> Result<Self> {
        Self::in_project(score, performance, range, audible, None)
    }

    /// Resolve any sampled instruments relative to the canonical directory of the score entry.
    pub fn in_project(
        score: &Score,
        performance: &Performance,
        range: Range<f64>,
        audible: impl Fn(usize) -> bool,
        project: Option<&Path>,
    ) -> Result<Self> {
        Self::with_options(
            score,
            performance,
            range,
            audible,
            project,
            &AudioRenderOptions::default(),
        )
    }

    /// Render with optional default SoundFont, orchestral panning, and stereo room reverb.
    pub fn with_options(
        score: &Score,
        performance: &Performance,
        range: Range<f64>,
        audible: impl Fn(usize) -> bool,
        project: Option<&Path>,
        options: &AudioRenderOptions<'_>,
    ) -> Result<Self> {
        Self::with_end(
            score,
            performance,
            range,
            audible,
            project,
            options,
            RenderEnd::Exact,
        )
    }

    /// Choose an exact selection or an extra, bounded release window, in sample frames.
    pub fn with_end(
        score: &Score,
        performance: &Performance,
        range: Range<f64>,
        audible: impl Fn(usize) -> bool,
        project: Option<&Path>,
        options: &AudioRenderOptions<'_>,
        end: RenderEnd,
    ) -> Result<Self> {
        Self::prepare(
            score,
            performance,
            range,
            audible,
            project,
            options,
            Mode::Offline(end),
        )
    }

    pub(crate) fn prepare(
        score: &Score,
        performance: &Performance,
        range: Range<f64>,
        audible: impl Fn(usize) -> bool,
        project: Option<&Path>,
        options: &AudioRenderOptions<'_>,
        mode: Mode<'_>,
    ) -> Result<Self> {
        let mut voice_budget = if let Mode::Preview(remaining) = mode {
            Some(remaining)
        } else {
            None
        };
        if !range.start.is_finite()
            || !range.end.is_finite()
            || range.start < 0.0
            || range.end > performance.length.to_f64() + 1e-8
            || range.end <= range.start
        {
            return Err(invalid("The audition range is outside the score"));
        }
        let rate = f64::from(SAMPLE_RATE);
        let clock = Arc::new(Clock::new(performance));
        let origin = clock.seconds(range.start);
        let score_frames = clock.seconds(performance.length.to_f64()) * rate;
        if !(0.0..(1u64 << 53) as f64).contains(&score_frames) {
            return Err(invalid("The score exceeds sample-accurate audio timing"));
        }
        let first_frame = (origin * rate).round() as i64;
        let frames = ((clock.seconds(range.end) - origin) * rate).ceil();
        if !(1.0..i64::MAX as f64).contains(&frames) || frames >= usize::MAX as f64 {
            return Err(invalid("The audition range has no playable duration"));
        }
        let ring = match mode {
            Mode::Offline(RenderEnd::RingOut { frames }) => {
                if !(1..=MAX_RING_OUT_FRAMES).contains(&frames) {
                    return Err(invalid(
                        "Choose a ring-out between one frame and 1.5 seconds",
                    ));
                }
                frames
            }
            _ => 0,
        };
        let width = if options.stereo_width.is_finite() {
            options.stereo_width.clamp(0.0, 1.0)
        } else {
            0.0
        };
        let reverb_wet = if options.reverb_wet.is_finite() {
            options.reverb_wet.clamp(0.0, 1.0)
        } else {
            0.0
        };
        let reverb_room = if options.reverb_room.is_finite() {
            options.reverb_room.clamp(0.3, 0.88)
        } else {
            0.55
        };
        let lead = if reverb_wet > 0.0 {
            first_frame.min(ROOM_HISTORY as i64) as usize
        } else {
            0
        };
        let origin_frame = first_frame - lead as i64;
        let gate_end = (frames as usize)
            .checked_add(lead)
            .ok_or_else(|| invalid("The audition range is too long"))?;
        let frames = gate_end
            .checked_add(ring)
            .filter(|&n| n < i64::MAX as usize)
            .ok_or_else(|| invalid("The audition range is too long"))?;
        debug_assert!(lead <= ROOM_HISTORY && origin_frame >= 0);
        debug_assert!(lead < gate_end && gate_end <= frames);
        let mut history_budget = HISTORY_BUDGET;
        let mut controller_budget = MAX_CONTROLLER_HISTORY;
        let mut expression_budget = SampleExpression::MAX_STEPS;
        let linear = LaneClock::Written(Arc::clone(&clock));
        let mut automation_clock = None;
        let mut tones = Vec::new();
        let mut sampled = Vec::new();
        let mut modular = Vec::new();
        let mut modular_budget = MODULAR_BUDGET;
        let mut banks = HashMap::new();
        let mut default_bank = None;
        let parts: Vec<_> = score
            .timelines()
            .flat_map(|(timeline, _)| {
                let count = timeline.parts.len();
                timeline
                    .parts
                    .iter()
                    .enumerate()
                    .map(move |(local_index, part)| (part, local_index, count))
            })
            .collect();
        for (index, ((part, local_index, timeline_parts), track)) in
            parts.into_iter().zip(&performance.tracks).enumerate()
        {
            if !audible(index) {
                continue;
            }
            let original = Patch::for_part(part);
            let explicit_choice = part.soundfont();
            let patch = match mode {
                Mode::Live(_) if explicit_choice.is_some() => {
                    return Err(invalid(
                        "Remove the explicit SoundFont before playing this track live",
                    ))
                }
                Mode::Live(patch) => Some(patch),
                _ => original,
            };
            let graph = patch.filter(|p| {
                explicit_choice.is_none() && (matches!(mode, Mode::Live(_)) || p.graph.is_some())
            });
            let first_tone = tones.len();
            let spectra = patch.is_some() && explicit_choice.is_none();
            let placement = original.filter(|_| spectra).and_then(|p| p.placement);
            let (track_index, player, players) = placement
                .map_or((index, local_index, timeline_parts), |p| {
                    (p.track, p.player, p.players)
                });
            let written_offset = placement.map_or(0.0, |p| p.written_offset.to_f64());
            if !written_offset.is_finite() {
                return Err(invalid(
                    "The selected movement has an invalid written offset",
                ));
            }
            if automation_clock.is_none() && spectra && patch.is_some_and(|p| !p.lanes.is_empty()) {
                automation_clock = Some(LaneClock::prepare(score, performance, &clock)?);
            }
            let lane_clock = automation_clock.as_ref().unwrap_or(&linear);
            let motion = patch.and_then(|patch| Motion::for_score(patch, lane_clock, origin_frame));
            let dynamic_cutoff =
                graph.is_some() || patch.is_some_and(|p| p.modulates(Parameter::Cutoff));
            let (harmonics, settings) = match patch {
                Some(p) => (Some(p.harmonics.as_slice()), Some(&p.settings)),
                None => part_synth(part),
            };
            let frame = |time: crate::common::fraction::Fraction| {
                let seconds = clock.seconds(time.to_f64());
                (seconds * rate).round() as i64 - origin_frame
            };
            let stage_pan = orchestral_pan(part, player, players) * width;
            let default_program = part_program(part);
            let has_custom_synth = harmonics.is_some() || settings.is_some();
            let default_sf_path = if explicit_choice.is_none() && !has_custom_synth {
                options.default_soundfont
            } else {
                None
            };
            let use_sampled = explicit_choice.is_some() || default_sf_path.is_some();
            let base_program = part
                .midi_program()
                .map(|p| p.saturating_sub(1))
                .or(default_program)
                .unwrap_or(0);
            let mut sample_notes = Vec::new();
            let mut sample_controls = Vec::new();
            let mut pedal_spans: Vec<(i64, i64)> = Vec::new();
            let mut down_at = None;
            let mut authored_expression = false;
            for &(time, event) in &track.midi_events {
                let at = frame(time);
                match event {
                    MidiEvent::Control(64, 64..) => {
                        down_at.get_or_insert(at);
                    }
                    MidiEvent::Control(64 | 121, _) => {
                        authored_expression |= matches!(event, MidiEvent::Control(121, _));
                        if let Some(start) = down_at.take() {
                            if at > start {
                                pedal_spans.push((start, at));
                            }
                        }
                    }
                    MidiEvent::Control(11 | 43, _) => authored_expression = true,
                    _ => {}
                }
                if use_sampled && time.to_f64() <= range.end {
                    if at < lead as i64 {
                        charge_history(&mut controller_budget, 1)?;
                    }
                    let kind = match event {
                        MidiEvent::Control(cc, val) => SampleControlKind::Control(cc, val),
                        MidiEvent::Bend(val) => SampleControlKind::Bend(val),
                        MidiEvent::Program(prog) => SampleControlKind::Program(prog),
                    };
                    sample_controls.push(SampleControl { at, kind });
                }
            }
            if let Some(start) = down_at {
                pedal_spans.push((start, i64::MAX));
            }
            let mut starts_by_pitch = HashMap::<(u8, i16), Vec<i64>>::new();
            if !use_sampled && !pedal_spans.is_empty() {
                for note in &track.notes {
                    starts_by_pitch
                        .entry((note.midi, note.pitch.cents()))
                        .or_default()
                        .push(frame(note.start));
                }
            }
            let mut current_pizz = false;
            let mut pizz_switches: Vec<(i64, bool, u8)> = Vec::new();
            let expression_tail = if use_sampled
                && track
                    .notes
                    .iter()
                    .any(|n| n.start.to_f64() < range.end && !n.expression.is_empty())
            {
                let bank = if let Some(choice) = explicit_choice {
                    project_bank(project, choice, &mut banks)?
                } else {
                    let path = default_sf_path.expect("sampled track has a bank");
                    Arc::clone(match &default_bank {
                        Some(bank) => bank,
                        None => default_bank.insert(read_bank(path)?),
                    })
                };
                expression_release(&bank, explicit_choice, base_program, track)?
            } else {
                0
            };
            let mut attacks = modular::Alternator::new();
            let effects = modular::Effects::new(graph, matches!(mode, Mode::Live(_)));
            let tail = effects.frames();
            let plan = graph.map(|patch| {
                modular::Plan::compile(patch, lane_clock.clone(), origin_frame, effects)
            });
            for note in &track.notes {
                // Performance notes are sorted and ties are already coalesced.
                // Count exact starts *before* rounding to samples or clipping
                // the audition range, even if the prior notes have gone quiet.
                let alternate = graph.is_some() && attacks.attack(Some(note.start));
                if note.start.to_f64() >= range.end {
                    break;
                }
                let start = frame(note.start);
                let mut end = frame(note.sounding_end);
                if end <= start || start >= gate_end as i64 {
                    continue;
                }
                let span = pedal_spans.partition_point(|&(_, up)| up <= end);
                let held_until = pedal_spans
                    .get(span)
                    .filter(|&&(down, _)| down <= end)
                    .map_or(end, |&(_, up)| up);
                let mut retire_at = held_until;
                if use_sampled {
                    if !note.expression.is_empty() {
                        retire_at = held_until.saturating_add(expression_tail);
                    }
                    if retire_at <= -SAMPLE_RELEASE {
                        continue;
                    }
                } else {
                    if held_until > end {
                        let starts = &starts_by_pitch[&(note.midi, note.pitch.cents())];
                        let next = starts.partition_point(|&at| at <= start);
                        let next_same = starts.get(next).copied().unwrap_or(i64::MAX);
                        let cap = start.saturating_add((4.5 * rate) as i64);
                        end = end.max(held_until.min(next_same).min(cap));
                    }
                    if end <= -tail {
                        continue;
                    }
                }
                let morph_frames = end - start;
                if ring != 0 {
                    end = end.min(gate_end as i64);
                }
                debug_assert!(end > start && end - start <= morph_frames);
                let history = if use_sampled {
                    // The sampler is charged per stream, not once per note in the chord.
                    0
                } else if let Some(plan) = &plan {
                    plan.history_frames(start, end, lead as i64)
                } else {
                    (end.min(lead as i64) - start.max(0)).max(0)
                };
                let history = usize::try_from(history)
                    .map_err(|_| invalid("Too much audio history to reconstruct"))?;
                charge_history(&mut history_budget, history)?;
                // Charge audible frames, including effect tails, after pedal,
                // reattack and seek clipping, before allocating the voice.
                if let Some(remaining) = &mut voice_budget {
                    charge_preview(remaining, history)?;
                    let audible_end = end.saturating_add(tail).min(frames as i64);
                    let length = (audible_end - start.max(lead as i64)).max(0);
                    charge_preview(remaining, length as usize)?;
                }
                if use_sampled {
                    if start < lead as i64 {
                        charge_history(&mut controller_budget, 2)?;
                    }
                    let expression = if note.expression.is_empty() {
                        None
                    } else {
                        let points: Vec<_> = note
                            .expression
                            .iter()
                            .map(|&(time, gain)| (frame(time), gain))
                            .collect();
                        let window = start..=end.min(frames as i64 - 1);
                        Some(SampleExpression::prepare(
                            &points,
                            window,
                            lead as i64,
                            authored_expression,
                            &mut controller_budget,
                            &mut expression_budget,
                        )?)
                    };
                    sample_notes.push(SampleNote {
                        start,
                        end,
                        retire_at,
                        expression,
                        key: note.midi,
                        cents: note.pitch.cents(),
                        velocity: note.velocity,
                    });
                    if default_sf_path.is_some() {
                        let note_program = track
                            .programs
                            .range(..=note.start)
                            .next_back()
                            .map(|(_, &p)| p)
                            .unwrap_or(base_program);
                        if note.pizzicato != current_pizz {
                            pizz_switches.push((start, note.pizzicato, note_program));
                            current_pizz = note.pizzicato;
                        }
                    }
                    if note.articulation == crate::performance::PerformanceArticulation::Muted {
                        sample_controls.push(SampleControl {
                            at: start,
                            kind: SampleControlKind::Control(74, 28),
                        });
                        sample_controls.push(SampleControl {
                            at: end,
                            kind: SampleControlKind::Control(74, 64),
                        });
                    }
                    continue;
                }
                let program = track
                    .programs
                    .range(..=note.start)
                    .next_back()
                    .map(|(_, &program)| program)
                    .or(default_program);
                let pitch = f64::from(note.midi) + f64::from(note.pitch.cents()) / 100.0;
                let hz = 440.0 * 2.0_f64.powf((pitch - 69.0) / 12.0);
                let left = track_index.is_multiple_of(2);
                let (envelope, partials) =
                    if note.articulation == crate::performance::PerformanceArticulation::Muted {
                        let frames = |ms: f64| ms * f64::from(SAMPLE_RATE) / 1000.0;
                        let amps = [1.0, 0.35, 0.45, 0.12, 0.05];
                        let norm = amps.iter().map(|v| v * v).sum::<f64>().sqrt();
                        let partials = amps
                            .iter()
                            .enumerate()
                            .map(|(i, &amp)| {
                                let freq = (i + 1) as f64 * hz;
                                let gain = if freq >= f64::from(SAMPLE_RATE) / 2.0 {
                                    0.0
                                } else {
                                    1.0 / (freq / 950.0).hypot(1.0)
                                };
                                let level = amp / norm * gain;
                                (level, level)
                            })
                            .collect();
                        (
                            Envelope {
                                attack: frames(2.0),
                                decay: frames(65.0),
                                sustain: 0.04,
                                release: frames(25.0),
                            },
                            partials,
                        )
                    } else {
                        instrument(
                            harmonics,
                            settings,
                            dynamic_cutoff,
                            if note.pizzicato { Some(45) } else { program },
                            hz,
                            left,
                        )
                    };
                tones.push(Tone {
                    start,
                    end,
                    morph_frames,
                    alternate,
                    step: std::f64::consts::TAU * hz / rate,
                    velocity: f64::from(note.velocity) / 127.0,
                    motion: motion.clone(),
                    written_offset,
                    expression: note
                        .expression
                        .iter()
                        .map(|&(time, gain)| (frame(time), gain))
                        .collect(),
                    left,
                    pan: (width > 0.0).then_some(stage_pan),
                    envelope,
                    partials,
                });
            }
            if let Some(plan) = plan {
                let stream = LiveRender::prepare(plan, frames, tones.split_off(first_tone))
                    .map_err(invalid)?;
                modular_budget = modular_budget.checked_sub(stream.cost()).ok_or_else(|| {
                    invalid("Too many simultaneous modular voices and effects. Render a smaller section.")
                })?;
                modular.push(Mutex::new(stream));
            }
            if !sample_notes.is_empty() {
                if ring != 0 {
                    sample_controls.push(SampleControl {
                        at: gate_end as i64,
                        kind: SampleControlKind::Control(64, 0),
                    });
                }
                let track = if let Some(choice) = explicit_choice {
                    let bank = project_bank(project, choice, &mut banks)?;
                    SampleTrack::new_with_options(
                        &bank,
                        choice.clone(),
                        sample_notes,
                        sample_controls,
                        options.enable_sf_effects,
                        stage_pan,
                        false,
                    )?
                } else if let Some(sf_path) = default_sf_path {
                    let bank = if let Some(cached) = &default_bank {
                        cached
                    } else {
                        default_bank.insert(read_bank(sf_path)?)
                    };
                    let has_bank0_preset = |prog: u8| {
                        bank.get_presets().iter().any(|p| {
                            p.get_bank_number() == 0 && p.get_patch_number() == i32::from(prog)
                        })
                    };
                    let fallback_program = if has_bank0_preset(base_program) {
                        base_program
                    } else if has_bank0_preset(0) {
                        0
                    } else {
                        bank.get_presets()
                            .iter()
                            .find(|p| {
                                (0..=255).contains(&p.get_bank_number())
                                    && (0..128).contains(&p.get_patch_number())
                            })
                            .map_or(0, |p| p.get_patch_number() as u8)
                    };
                    let resolve_program = |prog: u8| {
                        if has_bank0_preset(prog) {
                            prog
                        } else {
                            fallback_program
                        }
                    };
                    for (time, &prog) in &track.programs {
                        if time.to_f64() > range.end {
                            break;
                        }
                        if frame(*time) < lead as i64 {
                            charge_history(&mut controller_budget, 1)?;
                        }
                        sample_controls.push(SampleControl {
                            at: frame(*time),
                            kind: SampleControlKind::Program(resolve_program(prog)),
                        });
                    }
                    let has_pizz = has_bank0_preset(45);
                    if has_pizz {
                        for (at, to_pizz, arco_program) in pizz_switches {
                            let target = if to_pizz {
                                45
                            } else {
                                resolve_program(arco_program)
                            };
                            sample_controls.push(SampleControl {
                                at,
                                kind: SampleControlKind::Program(target),
                            });
                        }
                    }
                    let choice = SoundFontChoice {
                        file: sf_path.to_path_buf(),
                        bank: 0,
                        program: base_program.saturating_add(1).clamp(1, 128),
                    };
                    SampleTrack::new_with_options(
                        bank,
                        choice,
                        sample_notes,
                        sample_controls,
                        options.enable_sf_effects,
                        stage_pan,
                        true,
                    )?
                } else {
                    unreachable!("sample notes require a selected bank")
                };
                let track = track.with_history(origin_frame, lead, &mut history_budget)?;
                sampled.push(Mutex::new(track));
            }
        }
        tones.sort_by_key(|tone| tone.start);
        let mut latest = i64::MIN;
        let latest_ends = tones
            .iter()
            .map(|tone| {
                latest = latest.max(tone.end);
                latest
            })
            .collect();
        let reverb = (reverb_wet > 0.0).then(|| {
            Mutex::new(StereoReverbState {
                position: 0,
                verb: StereoReverb::new(SAMPLE_RATE, reverb_room, reverb_wet),
            })
        });
        let use_limiter = reverb_wet > 0.0 || options.default_soundfont.is_some();
        Ok(Self {
            frames: frames - lead,
            lead,
            tones,
            latest_ends,
            sampled,
            modular,
            reverb,
            use_limiter,
        })
    }

    pub fn frame_count(&self) -> usize {
        self.frames
    }

    /// Write the requested frames to the leading portion of two equally sized channel buffers.
    /// An over-budget jump clears the buffers and returns zero. Use `try_fill` for diagnostics.
    pub fn fill(&self, start: usize, left: &mut [f32], right: &mut [f32]) -> usize {
        self.try_fill(start, left, right).unwrap_or(0)
    }

    /// As `fill`, but report a discontinuous seek beyond the history budget.
    pub fn try_fill(&self, start: usize, left: &mut [f32], right: &mut [f32]) -> Result<usize> {
        self.fill_inner(start, left, right, None, 1.0)
    }

    /// Render the same protected samples as `fill`, additionally measuring the raw mix.
    pub fn fill_metered(
        &self,
        start: usize,
        left: &mut [f32],
        right: &mut [f32],
    ) -> (usize, MixMeter) {
        let mut meter = MixMeter::default();
        let length = self
            .fill_inner(start, left, right, Some(&mut meter), 1.0)
            .unwrap_or(0);
        (length, meter)
    }

    fn mix(
        &self,
        start: usize,
        left: &mut [f32],
        right: &mut [f32],
        budget: &mut usize,
    ) -> Result<()> {
        let length = left.len();
        let frames = self.frames + self.lead;
        debug_assert_eq!(length, right.len());
        debug_assert!(start <= frames && length <= frames - start);
        left.fill(0.0);
        right.fill(0.0);
        let first = start as i64;
        let last = (start + length) as i64;
        let begin = self.latest_ends.partition_point(|&end| end <= first);
        for tone in &self.tones[begin..] {
            if tone.start >= last {
                break;
            }
            let (l_gain, r_gain) = tone.pan_gains();
            for frame in first.max(tone.start)..last.min(tone.end) {
                let sample = tone.sample(frame, frames as i64);
                let index = (frame - first) as usize;
                left[index] += sample * l_gain;
                right[index] += sample * r_gain;
            }
        }
        // Only the random-access, shared offline renderer synchronizes. The
        // real-time stream is extracted by value before the callback starts.
        for stream in &self.modular {
            stream
                .lock()
                .unwrap_or_else(|p| p.into_inner())
                .mix_offline(start, left, right, budget)
                .map_err(invalid)?;
        }
        for track in &self.sampled {
            let mut track = track
                .lock()
                .unwrap_or_else(|poisoned| poisoned.into_inner());
            track.seek(start, budget)?;
            track.mix(start, left, right, frames);
        }
        Ok(())
    }

    fn fill_inner(
        &self,
        start: usize,
        left: &mut [f32],
        right: &mut [f32],
        meter: Option<&mut MixMeter>,
        linear_gain: f32,
    ) -> Result<usize> {
        debug_assert!(linear_gain > 0.0 && linear_gain <= 1.0);
        let length = left
            .len()
            .min(right.len())
            .min(self.frames.saturating_sub(start));
        if length == 0 {
            return Ok(0);
        }
        let left = &mut left[..length];
        let right = &mut right[..length];
        if let Err(error) = self.mix_room(start, left, right) {
            left.fill(0.0);
            right.fill(0.0);
            return Err(error);
        }
        if let Some(meter) = meter {
            for sample in left.iter().chain(right.iter()) {
                let peak = sample.abs();
                if !peak.is_finite() {
                    return Err(invalid("Non-finite sample in the audio mix"));
                }
                meter.peak = meter.peak.max(peak);
                meter.overloads += usize::from(peak > 1.0);
            }
        }
        for sample in left.iter_mut().chain(right.iter_mut()) {
            let value = *sample * linear_gain;
            *sample = if self.use_limiter {
                soft_limit(value)
            } else {
                value.clamp(-1.0, 1.0)
            };
        }
        Ok(length)
    }

    fn mix_room(&self, start: usize, left: &mut [f32], right: &mut [f32]) -> Result<()> {
        let length = left.len();
        let mut budget = HISTORY_BUDGET;
        if let Some(reverb) = &self.reverb {
            let mut state = reverb
                .lock()
                .unwrap_or_else(|poisoned| poisoned.into_inner());
            let target = start + self.lead;
            if target != state.position {
                state.verb.reset();
                state.position = 0;
                let (mut l, mut r) = ([0.0; 1024], [0.0; 1024]);
                let mut at = target.saturating_sub(ROOM_HISTORY);
                while at < target {
                    let n = (target - at).min(l.len());
                    debug_assert!(n > 0 && n <= r.len());
                    self.mix(at, &mut l[..n], &mut r[..n], &mut budget)?;
                    state.verb.process(&mut l[..n], &mut r[..n]);
                    at += n;
                    state.position = at;
                }
            }
            self.mix(target, left, right, &mut budget)?;
            state.verb.process(left, right);
            state.position = target + length;
            if self.lead > 0 {
                for i in 0..length.min(160usize.saturating_sub(start)) {
                    let edge = (start + i + 1) as f32 / 160.0;
                    left[i] *= edge;
                    right[i] *= edge;
                }
            }
            let tail_start = self.frames.saturating_sub(160);
            let end = start + length;
            if end > tail_start {
                for frame in tail_start.max(start)..end {
                    let edge = (self.frames - frame - 1) as f32 / 160.0;
                    let idx = frame - start;
                    left[idx] *= edge;
                    right[idx] *= edge;
                }
            }
        } else {
            self.mix(start, left, right, &mut budget)?;
        }
        Ok(())
    }

    /// Stream a stereo Float32 RIFF/WAVE file without buffering the complete piece.
    pub fn write_wav(&self, output: &mut dyn Write) -> Result<()> {
        self.stream_wav(output, None).map(|_| ())
    }

    /// Stream a metered WAV. `SafePeak` makes two bounded-memory passes over
    /// the same prepared render, including its ring-out, without boosting quiet music.
    pub fn write_wav_with_gain(&self, output: &mut dyn Write, gain: WavGain) -> Result<WavReport> {
        self.stream_wav(output, Some(gain))
    }

    fn stream_wav(&self, output: &mut dyn Write, gain: Option<WavGain>) -> Result<WavReport> {
        let size = u32::try_from(self.frames.saturating_mul(8))
            .ok()
            .filter(|size| *size <= u32::MAX - 48)
            .ok_or_else(|| {
                invalid("The render is too large for WAV. Export a movement or player.")
            })?;
        let mut left = vec![0.0; BLOCK];
        let mut right = vec![0.0; BLOCK];
        let linear_gain = match gain.unwrap_or_default() {
            WavGain::Unity => 1.0,
            WavGain::AttenuateDb(db) => {
                if !(-96.0..=0.0).contains(&db) {
                    return Err(invalid("Choose a WAV gain between -96 and 0 dB"));
                }
                10.0_f32.powf(db / 20.0)
            }
            WavGain::SafePeak => {
                let mut meter = MixMeter::default();
                for at in (0..self.frames).step_by(BLOCK) {
                    let n = self.fill_inner(at, &mut left, &mut right, Some(&mut meter), 1.0)?;
                    debug_assert_eq!(n, BLOCK.min(self.frames - at));
                }
                let ceiling = 10.0_f32.powf(-1.0 / 20.0);
                ceiling / meter.peak.max(ceiling)
            }
        };
        debug_assert!(linear_gain > 0.0 && linear_gain <= 1.0);
        let mut report = WavReport {
            input: MixMeter::default(),
            linear_gain,
            output_peak: 0.0,
        };
        let failure = |error| invalid(format!("Could not write audio: {error}"));
        let mut header = b"RIFF".to_vec();
        header.extend((size + 48).to_le_bytes());
        header.extend(b"WAVEfmt ");
        header.extend(16_u32.to_le_bytes());
        header.extend(3_u16.to_le_bytes());
        header.extend(2_u16.to_le_bytes());
        header.extend(SAMPLE_RATE.to_le_bytes());
        header.extend((SAMPLE_RATE * 8).to_le_bytes());
        header.extend(8_u16.to_le_bytes());
        header.extend(32_u16.to_le_bytes());
        header.extend(b"fact");
        header.extend(4_u32.to_le_bytes());
        header.extend((self.frames as u32).to_le_bytes());
        header.extend(b"data");
        header.extend(size.to_le_bytes());
        output.write_all(&header).map_err(failure)?;
        let mut bytes = Vec::with_capacity(BLOCK * 8);
        for position in (0..self.frames).step_by(BLOCK) {
            let count = self.fill_inner(
                position,
                &mut left,
                &mut right,
                gain.map(|_| &mut report.input),
                linear_gain,
            )?;
            debug_assert_eq!(count, BLOCK.min(self.frames - position));
            if gain == Some(WavGain::SafePeak) && report.input.peak * linear_gain > 1.0 {
                return Err(invalid("The mix changed during WAV peak measurement"));
            }
            bytes.clear();
            for (&left, &right) in left[..count].iter().zip(&right[..count]) {
                if gain.is_some() {
                    report.output_peak = report.output_peak.max(left.abs()).max(right.abs());
                }
                bytes.extend(left.to_le_bytes());
                bytes.extend(right.to_le_bytes());
            }
            debug_assert_eq!(bytes.len(), count * 8);
            output.write_all(&bytes).map_err(failure)?;
        }
        Ok(report)
    }
}

fn part_synth(part: &Part) -> (Option<&[f64]>, Option<&SynthSettings>) {
    if let Some(patch) = Patch::for_part(part) {
        return (Some(&patch.harmonics), Some(&patch.settings));
    }
    let harmonics = part
        .context_changes
        .iter()
        .rev()
        .find_map(|change| match &change.value {
            MetadataValue::Harmonics(values) => Some(values.as_slice()),
            _ => None,
        });
    let settings = part
        .context_changes
        .iter()
        .rev()
        .find_map(|change| match &change.value {
            MetadataValue::Synth(settings) => Some(settings),
            _ => None,
        });
    (harmonics, settings)
}

fn part_program(part: &Part) -> Option<u8> {
    part.instrument
        .as_deref()
        .or(part.name.as_deref())
        .and_then(named_program)
}

fn preset(program: Option<u8>, hz: f64, left: bool) -> (f64, f64, f64, f64, &'static [f64]) {
    let piano_decay = (480.0 * (440.0 / hz).powf(0.35)).clamp(260.0, 950.0);
    match program {
        // Program bytes are zero-based. The shape is attack, decay, sustain, release and partial amplitudes.
        Some(0..=3) => (
            2.0,
            piano_decay,
            0.14,
            65.0,
            &[1.0, 0.58, 0.30, 0.16, 0.08, 0.04][..],
        ),
        Some(4..=7) => (2.0, 310.0, 0.26, 24.0, &[1.0, 0.14, 0.46, 0.07, 0.20][..]),
        Some(8..=15) => (
            1.5,
            210.0,
            0.09,
            50.0,
            &[1.0, 0.03, 0.10, 0.52, 0.04, 0.09][..],
        ),
        Some(16..=23) => (8.0, 0.0, 1.0, 16.0, &[1.0, 0.52, 0.06, 0.21][..]),
        Some(24..=31 | 45) => (2.5, 180.0, 0.17, 26.0, &[1.0, 0.44, 0.54, 0.22, 0.18][..]),
        Some(32..=39) => (4.0, 290.0, 0.40, 30.0, &[1.0, 0.72, 0.09, 0.09][..]),
        Some(40..=41 | 44 | 48..=51) => (
            63.0,
            75.0,
            0.90,
            56.0,
            &[1.0, 0.73, 0.56, 0.28, 0.25, 0.14][..],
        ),
        Some(42..=43) => (
            78.0,
            90.0,
            0.90,
            64.0,
            &[1.0, 0.36, 0.62, 0.11, 0.22, 0.09][..],
        ),
        Some(46..=47) => (3.0, 475.0, 0.16, 49.0, &[1.0, 0.29, 0.16, 0.09][..]),
        Some(52..=55) => (53.0, 0.0, 1.0, 54.0, &[1.0, 0.33, 0.53, 0.06][..]),
        Some(56..=63) => (
            19.0,
            80.0,
            0.82,
            24.0,
            &[1.0, 0.95, 0.62, 0.46, 0.32, 0.14][..],
        ),
        Some(71) => (
            27.0,
            65.0,
            0.94,
            36.0,
            &[1.0, 0.045, 0.57, 0.034, 0.21, 0.06][..],
        ),
        Some(64..=70) => (
            24.0,
            90.0,
            0.88,
            34.0,
            &[1.0, 0.22, 0.71, 0.14, 0.24, 0.11][..],
        ),
        Some(72..=79) => (34.0, 0.0, 1.0, 40.0, &[1.0, 0.12, 0.025, 0.014][..]),
        Some(80..=103) => (14.0, 0.0, 1.0, 37.0, &[1.0, 0.44, 0.33, 0.25, 0.19][..]),
        Some(104..=119) => (3.0, 245.0, 0.22, 35.0, &[1.0, 0.36, 0.21, 0.40][..]),
        _ => (
            290.0 / 44.1,
            0.0,
            1.0,
            1500.0 / 44.1,
            if left { &[1.0, 0.25] } else { &[1.0, 0.4] },
        ),
    }
}

/// A program's implicit spectrum has different normalization. Its envelope
/// can also depend on the pitch or change between attacks.
pub(crate) fn needs_legacy_replacement(part: &Part) -> bool {
    use crate::core::{Attribute, EventContent, MusicalEvent};
    fn switches_program(event: &MusicalEvent) -> bool {
        event.attributes.contains(&Attribute::Pizzicato)
            || matches!(&event.content, EventContent::Sequence(events) if events.iter().any(switches_program))
    }

    match part_synth(part) {
        (None, Some(_)) => true,
        (Some(_), None) => {
            let program = part
                .midi_program()
                .map(|p| p - 1)
                .or_else(|| part_program(part));
            matches!(program, Some(0..=3))
                || part
                    .context_changes
                    .iter()
                    .any(|c| matches!(c.value, MetadataValue::MidiEvent(_, MidiEvent::Program(_))))
                || part.all_events().into_iter().any(switches_program)
        }
        _ => false,
    }
}

/// Fill a missing half for audition only. See `needs_legacy_replacement`.
pub(crate) fn legacy_patch(
    part: &Part,
    track: usize,
) -> std::result::Result<Option<Patch>, String> {
    let (harmonics, settings) = part_synth(part);
    if harmonics.is_none() && settings.is_none() {
        return Ok(None);
    }
    let program = part
        .midi_program()
        .map(|p| p - 1)
        .or_else(|| part_program(part));
    let (attack_ms, decay_ms, sustain, release_ms, default) =
        preset(program, 440.0, track.is_multiple_of(2));
    Patch::new(
        harmonics.unwrap_or(default).to_vec(),
        settings.cloned().unwrap_or(SynthSettings {
            attack_ms,
            decay_ms,
            sustain,
            release_ms,
            target: vec![],
            lowpass_hz: 0.0,
        }),
    )
    .map(Some)
}

fn instrument(
    harmonics: Option<&[f64]>,
    settings: Option<&SynthSettings>,
    dynamic_cutoff: bool,
    program: Option<u8>,
    hz: f64,
    left: bool,
) -> (Envelope, Vec<(f64, f64)>) {
    let is_default_piano =
        matches!(program, Some(0..=3)) && harmonics.is_none() && settings.is_none();
    let (attack, decay, sustain, release, default) = preset(program, hz, left);
    let frames = |ms| ms * f64::from(SAMPLE_RATE) / 1000.0;
    let envelope = settings.map_or(
        Envelope {
            attack: frames(attack),
            decay: frames(decay),
            sustain,
            release: frames(release),
        },
        |settings: &SynthSettings| Envelope {
            attack: frames(settings.attack_ms),
            decay: frames(settings.decay_ms),
            sustain: settings.sustain,
            release: frames(settings.release_ms),
        },
    );
    let from = harmonics.unwrap_or(default);
    const PIANO_END: [f64; 6] = [0.95, 0.22, 0.05, 0.01, 0.0, 0.0];
    let target = settings
        .filter(|settings| !settings.target.is_empty())
        .map(|settings| settings.target.as_slice())
        .or_else(|| is_default_piano.then_some(&PIANO_END[..]));
    let normal = if harmonics.is_some() {
        from.iter().sum::<f64>().max(1.0)
    } else if program.is_some() {
        // Match the useful listening level of single-part tones without flattening their dynamics.
        from.iter()
            .map(|level| level * level)
            .sum::<f64>()
            .sqrt()
            .max(1.0)
    } else {
        1.0
    };
    let target_normal = if is_default_piano {
        normal
    } else {
        target.map_or(normal, |target| target.iter().sum::<f64>().max(1.0))
    };
    let cutoff = settings.map_or(if is_default_piano { 3200.0 } else { 0.0 }, |settings| {
        settings.lowpass_hz
    });
    let partials = (0..from.len().max(target.map_or(0, <[f64]>::len)))
        .map(|index| {
            let frequency = (index + 1) as f64 * hz;
            let gain = if frequency >= f64::from(SAMPLE_RATE) / 2.0 {
                0.0
            } else if cutoff > 0.0 && !dynamic_cutoff {
                1.0 / (frequency / cutoff).hypot(1.0)
            } else {
                1.0
            };
            let start = from.get(index).copied().unwrap_or(0.0) / normal;
            let end = target.map_or(start, |values| {
                values.get(index).copied().unwrap_or(0.0) / target_normal
            });
            (start * gain, end * gain)
        })
        .collect();
    (envelope, partials)
}

fn preview_tone(
    patch: &Patch,
    motion: Option<Arc<Motion>>,
    midi: u8,
    velocity: u8,
    frames: i64,
    dynamic_cutoff: bool,
) -> Tone {
    let hz = 440.0 * 2.0_f64.powf((f64::from(midi) - 69.0) / 12.0);
    let (envelope, partials) = instrument(
        Some(&patch.harmonics),
        Some(&patch.settings),
        dynamic_cutoff,
        None,
        hz,
        true,
    );
    Tone {
        start: 0,
        end: frames,
        morph_frames: frames,
        alternate: false,
        step: std::f64::consts::TAU * hz / f64::from(SAMPLE_RATE),
        velocity: f64::from(velocity) / 127.0,
        motion,
        written_offset: 0.0,
        expression: vec![],
        left: true,
        pan: None,
        envelope,
        partials,
    }
}

pub(crate) fn preview_patch(patch: &Patch, midi: u8, velocity: u8, seconds: f64) -> Vec<f32> {
    let frames = (seconds * f64::from(SAMPLE_RATE)).round() as i64;
    let clock = Arc::new(Clock(vec![(0.0, 0.0, 2.0)]));
    let tone = preview_tone(
        patch,
        Motion::new(patch, &clock, 0),
        midi,
        velocity,
        frames,
        patch.graph.is_some() || patch.modulates(Parameter::Cutoff),
    );
    if patch.graph.is_some() {
        let plan = modular::Plan::compile(
            patch,
            LaneClock::Written(clock),
            0,
            modular::Effects::new(Some(patch), false),
        );
        let mut stream = LiveRender::prepare(plan, frames as usize, vec![tone])
            .expect("one validated note at the beginning of the range");
        stream.mono_preview();
        let mut left = vec![0.0; frames as usize];
        let mut right = vec![0.0; frames as usize];
        stream.fill(0, &mut left, &mut right);
        return left;
    }
    (0..frames)
        .map(|frame| tone.sample(frame, frames))
        .collect()
}

fn named_program(instrument: &str) -> Option<u8> {
    Some(match instrument.trim().to_ascii_lowercase().as_str() {
        "piano" | "grand piano" | "acoustic grand piano" => 0,
        "electric piano" => 4,
        "harpsichord" => 6,
        "celesta" => 8,
        "glockenspiel" => 9,
        "vibraphone" => 11,
        "marimba" => 12,
        "xylophone" => 13,
        "organ" => 19,
        "guitar" | "acoustic guitar" => 24,
        "bass" | "acoustic bass" => 32,
        "violin" | "violins" => 40,
        "viola" | "violas" => 41,
        "cello" | "cellos" | "violoncello" => 42,
        "double bass" | "contrabass" => 43,
        "pizzicato strings" => 45,
        "harp" => 46,
        "timpani" => 47,
        "strings" | "string ensemble" => 48,
        "choir" => 52,
        "trumpet" => 56,
        "trombone" => 57,
        "tuba" => 58,
        "horn" | "french horn" => 60,
        "brass" => 61,
        "saxophone" | "alto sax" => 65,
        "oboe" => 68,
        "english horn" | "cor anglais" => 69,
        "bassoon" => 70,
        "clarinet" => 71,
        "piccolo" => 72,
        "flute" => 73,
        "recorder" => 74,
        _ => return None,
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::common::fraction::Fraction;
    use crate::core::{ContextChange, Duration, MetadataKey, MusicalEvent, Pitch, Timeline};

    #[test]
    fn harmonic_recurrence_tracks_direct_sines_even_late_in_a_sustained_note() {
        let mut part = Part::default();
        part.add_context_change(ContextChange {
            key: MetadataKey::Harmonics,
            value: MetadataValue::Harmonics(vec![1.0; 16]),
            time_offset: Fraction::new(0, 1),
        });
        let rate = f64::from(SAMPLE_RATE);
        let end = 30 * 60 * i64::from(SAMPLE_RATE);
        for hz in [27.5, 440.0, 1301.25, 4186.01] {
            let (harmonics, settings) = part_synth(&part);
            let (envelope, partials) = instrument(harmonics, settings, false, None, hz, true);
            let tone = Tone {
                start: 0,
                end,
                morph_frames: end,
                alternate: false,
                step: std::f64::consts::TAU * hz / rate,
                velocity: 1.0,
                motion: None,
                written_offset: 0.0,
                left: true,
                pan: None,
                expression: Vec::new(),
                envelope,
                partials,
            };
            for frame in (0..2048).chain(end - 2048..end) {
                let age = frame as f64;
                let phase = tone.step * age;
                let direct: f64 = (1..=16)
                    .map(f64::from)
                    .filter(|n| n * hz < rate / 2.0)
                    .map(|n| (n * phase).sin() / 16.0)
                    .sum();
                let tolerance = if frame < 2048 { 1e-11 } else { 3e-8 };
                assert!(
                    (tone.wave_at(age, age / end as f64, 0.0) - direct).abs() < tolerance,
                    "{hz} Hz at {frame}"
                );
            }
        }
    }

    #[test]
    fn dry_morph_and_expression_match_across_seeks_and_uneven_chunks() {
        let source = r#"score { @tempo 120; timeline { part {
            @harmonics [0, 1, 0, 0.2];
            @synth (8, 120, 0.65, 40, [1, 0, 0.3], 3200);
            1/1 (a3, c5, c8) fp;
        }; }; };"#;
        let crate::Value::Score(score) = crate::run(source).unwrap() else {
            panic!("expected a score");
        };
        let perf = Performance::from_score(&score).unwrap();
        let render = AudioRender::new(&score, &perf, 0.125..1.0, |_| true).unwrap();
        assert!(render.tones[0].start < 0 && !render.tones[0].expression.is_empty());
        let mut left = vec![0.0; render.frame_count()];
        let mut right = vec![0.0; render.frame_count()];
        render.fill(0, &mut left, &mut right);
        assert!(left.iter().any(|&x| x.abs() > 0.01));
        for pos in (0..render.frame_count()).step_by(257).rev() {
            let (mut l, mut r) = ([0.0; 257], [0.0; 257]);
            let n = render.fill(pos, &mut l, &mut r);
            assert_eq!(n, 257.min(render.frame_count() - pos));
            assert_eq!(l[..n], left[pos..pos + n]);
            assert_eq!(r[..n], right[pos..pos + n]);
        }
    }

    #[test]
    fn stereo_reverb_creates_stereo_tail_and_resets() {
        let mut verb = StereoReverb::new(SAMPLE_RATE, 0.55, 0.4);
        let mut left = vec![0.0_f32; 4096];
        let mut right = vec![0.0_f32; 4096];
        left[0] = 1.0;
        right[0] = 1.0;
        verb.process(&mut left, &mut right);
        let tail_l: f32 = left[1000..].iter().map(|s| s * s).sum();
        let tail_r: f32 = right[1000..].iter().map(|s| s * s).sum();
        assert!(
            tail_l > 1e-4,
            "expected non-silent left reverb tail, got {tail_l}"
        );
        assert!(
            tail_r > 1e-4,
            "expected non-silent right reverb tail, got {tail_r}"
        );
        let diff: f32 = left[1000..]
            .iter()
            .zip(&right[1000..])
            .map(|(l, r)| (l - r).abs())
            .sum();
        assert!(diff > 1e-3, "expected stereo spread between L and R tails");

        let mut left2 = vec![0.0_f32; 4096];
        let mut right2 = vec![0.0_f32; 4096];
        left2[0] = 1.0;
        right2[0] = 1.0;
        verb.reset();
        verb.process(&mut left2, &mut right2);
        assert_eq!(left, left2);
        assert_eq!(right, right2);
    }

    #[test]
    fn with_options_routes_default_sf2_keeps_custom_synth_and_preserves_dry_new() {
        let sf_path = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("tests/fixtures/workspace/audition-test.sf2");
        assert!(sf_path.is_file());

        let mut ordinary = Part::new(Some("Violin".into()));
        ordinary.add_event(
            MusicalEvent::note(Pitch::from_midi(69), Duration::half())
                .with_offset(Fraction::new(0, 1)),
        );
        let mut synth_part = Part::new(Some("Custom".into()));
        synth_part.add_context_change(ContextChange {
            key: MetadataKey::Harmonics,
            value: MetadataValue::Harmonics(vec![0.0, 1.0]),
            time_offset: Fraction::new(0, 1),
        });
        synth_part.add_event(
            MusicalEvent::note(Pitch::from_midi(69), Duration::half())
                .with_offset(Fraction::new(0, 1)),
        );

        let ordinary_score =
            Score::default().with_timeline(Timeline::default().with_part(ordinary));
        let ordinary_perf = Performance::from_score(&ordinary_score).unwrap();

        let synth_score = Score::default().with_timeline(Timeline::default().with_part(synth_part));
        let synth_perf = Performance::from_score(&synth_score).unwrap();

        let dry_a = AudioRender::new(&ordinary_score, &ordinary_perf, 0.0..0.5, |_| true).unwrap();
        let dry_b = AudioRender::new(&ordinary_score, &ordinary_perf, 0.0..0.5, |_| true).unwrap();
        let mut l1 = vec![0.0; 4410];
        let mut r1 = vec![0.0; 4410];
        let mut l2 = vec![0.0; 4410];
        let mut r2 = vec![0.0; 4410];
        dry_a.fill(4410, &mut l1, &mut r1);
        dry_b.fill(4410, &mut l2, &mut r2);
        assert_eq!(l1, l2);
        assert_eq!(r1, r2);
        assert!(dry_a.reverb.is_none());
        assert!(!dry_a.use_limiter);

        let sf_opts = AudioRenderOptions {
            default_soundfont: Some(&sf_path),
            stereo_width: 0.7,
            reverb_wet: 0.0,
            reverb_room: 0.55,
            enable_sf_effects: false,
        };
        let sf_render = AudioRender::with_options(
            &ordinary_score,
            &ordinary_perf,
            0.0..0.5,
            |_| true,
            None,
            &sf_opts,
        )
        .unwrap();
        let mut sf_l = vec![0.0; 4410];
        let mut sf_r = vec![0.0; 4410];
        sf_render.fill(4410, &mut sf_l, &mut sf_r);
        let sf_energy: f32 = sf_l.iter().map(|s| s * s).sum();
        assert!(sf_energy > 1e-4, "expected default SF2 audio output");
        assert_ne!(
            sf_l, l1,
            "default SF2 render should differ from built-in synth"
        );

        let reverb_opts = AudioRenderOptions {
            default_soundfont: Some(&sf_path),
            stereo_width: 0.7,
            reverb_wet: 0.2,
            reverb_room: 0.6,
            enable_sf_effects: false,
        };
        let rev_render = AudioRender::with_options(
            &ordinary_score,
            &ordinary_perf,
            0.0..0.5,
            |_| true,
            None,
            &reverb_opts,
        )
        .unwrap();
        let mut rev_l = vec![0.0; 4410];
        let mut rev_r = vec![0.0; 4410];
        rev_render.fill(4410, &mut rev_l, &mut rev_r);
        assert_ne!(rev_l, sf_l, "reverb should alter rendered signal");

        // Seeking back to 0 should reset reverb cleanly and produce identical output.
        let mut rev_l_repeat = vec![0.0; 4410];
        let mut rev_r_repeat = vec![0.0; 4410];
        rev_render.fill(0, &mut rev_l, &mut rev_r);
        rev_render.fill(0, &mut rev_l_repeat, &mut rev_r_repeat);
        assert_eq!(rev_l, rev_l_repeat);
        assert_eq!(rev_r, rev_r_repeat);

        // Part with @harmonics [0, 1] must stay on the built-in synth (880 Hz dominant).
        let synth_render = AudioRender::with_options(
            &synth_score,
            &synth_perf,
            0.0..0.5,
            |_| true,
            None,
            &sf_opts,
        )
        .unwrap();
        assert!(synth_render.sampled.is_empty());
        let mut s_l = vec![0.0; 4410];
        let mut s_r = vec![0.0; 4410];
        synth_render.fill(4410, &mut s_l, &mut s_r);
        let mag = |freq: f64| {
            let step = freq * std::f64::consts::TAU / f64::from(SAMPLE_RATE);
            s_l.iter()
                .enumerate()
                .map(|(i, &s)| f64::from(s) * ((4410 + i) as f64 * step).sin())
                .sum::<f64>()
                .abs()
        };
        assert!(
            mag(880.0) > mag(440.0) * 10.0,
            "expected @harmonics [0, 1] to dominate at 880 Hz"
        );
    }

    #[test]
    fn squared_velocity_curve_separates_adjacent_dynamics() {
        let render_peak = |dynamic: crate::core::Dynamic| {
            let mut part = Part::new(Some("Flute".into()));
            part.add_event(
                MusicalEvent::note(Pitch::from_midi(69), Duration::half())
                    .with_dynamic(dynamic)
                    .with_offset(Fraction::new(0, 1)),
            );
            let score = Score::default().with_timeline(Timeline::default().with_part(part));
            let perf = Performance::from_score(&score).unwrap();
            let render = AudioRender::new(&score, &perf, 0.0..0.5, |_| true).unwrap();
            let mut left = vec![0.0_f32; 8820];
            let mut right = vec![0.0_f32; 8820];
            render.fill(4410, &mut left, &mut right);
            left.iter().map(|s| s.abs()).fold(0.0_f32, f32::max)
        };
        let p = render_peak(crate::core::Dynamic::P);
        let mp = render_peak(crate::core::Dynamic::Mp);
        let mf = render_peak(crate::core::Dynamic::Mf);
        let f = render_peak(crate::core::Dynamic::F);
        assert!(f > p * 3.5, "expected f/p > 3.5, got {}", f / p);
        assert!(mf > mp * 1.5, "expected mf/mp > 1.5, got {}", mf / mp);
    }
}
