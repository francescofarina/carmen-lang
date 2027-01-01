//! Per-track modular renderer. Planning, allocation, chasing and destruction
//! belong to the worker. The stream has a single mutable owner; UI controls
//! publish only numbers, never pointers to a replacement graph.

mod dsp;
mod keyboard;
mod palette;

pub use keyboard::KeyboardRender;

use super::{
    AudioRender, AudioRenderOptions, Clock, Envelope, LaneClock, Patch, Performance, Score, Span,
    Tone, SAMPLE_RATE,
};
use crate::spectra::graph::{Graph, MAX_MODULES};
use dsp::{Delay, Drive, Filter, Wave, DRIVE_LATENCY};
use palette::{Bank, Cloud};
use std::ops::Range;
use std::sync::{
    atomic::{AtomicU32, Ordering},
    Arc,
};

const RATE: f64 = SAMPLE_RATE as f64;
const MAX_VOICES: usize = 32;
const MAX_RENDER_SLOTS: usize = MAX_VOICES * 2;
const RAMP: u16 = 221;
const UNSET: u32 = f32::NAN.to_bits();
const MASTER: usize = 3;

/// Group exact score times or nonzero MIDI timestamps. An unstamped
/// attack always starts a new group, independent of callback boundaries.
pub(super) struct Alternator<T> {
    last: Option<T>,
    positive: bool,
}

impl<T: Eq> Alternator<T> {
    pub(super) fn new() -> Self {
        Self {
            last: None,
            positive: true,
        }
    }

    pub(super) fn attack(&mut self, at: Option<T>) -> bool {
        if at.is_none() || self.last != at {
            self.positive = !self.positive;
            self.last = at;
        }
        self.positive
    }
}

#[derive(Default)]
pub(super) struct Effects {
    bypass: [bool; MAX_MODULES],
    frames: i64,
}

impl Effects {
    pub(super) fn new(patch: Option<&Patch>, live: bool) -> Self {
        let mut effects = Self::default();
        let Some(patch) = patch else {
            return effects;
        };
        let Some(graph) = &patch.graph else {
            return effects;
        };
        for &i in graph.order.iter().rev() {
            let module = &graph.modules[i];
            let tail = match module.spec.kind {
                "delay" | "reverb" => super::MAX_RING_OUT_FRAMES as i64,
                "chorus" | "convolution" => 2205,
                "drive4x" => 0,
                _ => continue,
            };
            let mix = module.first
                + module
                    .spec
                    .params
                    .iter()
                    .position(|param| param.id == "mix")
                    .expect("effect has a mix parameter");
            let knob = &graph.knobs[mix];
            debug_assert_eq!(knob.param.id, "mix");
            // Preserve envelope placement. Only remove a terminal chain with no
            // downstream state and no way for a control to open the wet path.
            effects.bypass[i] = !live
                && knob.value == 0.0
                && !patch.lanes.iter().any(|lane| lane.parameter == knob.id)
                && !graph
                    .macros
                    .iter()
                    .any(|m| m.targets.iter().any(|&(j, _)| j == mix))
                && graph.connections.iter().all(|c| {
                    (c.to != i || c.port != "mix")
                        && (c.from != i
                            || graph.modules[c.to].spec.kind == "output"
                            || effects.bypass[c.to])
                });
            if !effects.bypass[i] {
                effects.frames = effects.frames.max(tail);
            }
        }
        effects
    }

    pub(super) fn frames(&self) -> i64 {
        self.frames
    }
}

struct Control {
    id: String,
    min: f64,
    max: f64,
    target: AtomicU32,
}

/// Obtain this handle before lending the render stream to the audio thread.
#[derive(Clone)]
pub struct LiveControls(Arc<[Control]>);

impl LiveControls {
    fn find(&self, id: &str) -> Result<&Control, String> {
        self.0
            .iter()
            .find(|control| control.id == id)
            .ok_or_else(|| format!("Unknown live parameter '{id}'"))
    }

    /// Temporarily override a lane or scalar, in the catalog's native units.
    pub fn set(&self, parameter: &str, value: f64) -> Result<(), String> {
        let control = self.find(parameter)?;
        if !(control.min..=control.max).contains(&value) && !(parameter == "cutoff" && value == 0.0)
        {
            return Err(format!(
                "Set {parameter} between {} and {}",
                control.min, control.max
            ));
        }
        control
            .target
            .store((value as f32).to_bits(), Ordering::Relaxed);
        Ok(())
    }

    /// Release a live override smoothly back to the current score value.
    pub fn clear(&self, parameter: &str) -> Result<(), String> {
        self.find(parameter)?.target.store(UNSET, Ordering::Relaxed);
        Ok(())
    }
}

// Crossfade an affine override, including when the underlying lane is moving.
#[derive(Clone, Copy)]
struct Ramp {
    target: u32,
    base: f64,
    offset: f64,
    enabled: f64,
    left: u16,
}

impl Ramp {
    const INITIAL: Self = Self {
        target: UNSET,
        base: 1.0,
        offset: 0.0,
        enabled: 0.0,
        left: 0,
    };

    fn advance(&mut self) {
        if self.left == 0 {
            return;
        }
        let (base, offset) = if self.target == UNSET {
            (1.0, 0.0)
        } else {
            (0.0, f64::from(f32::from_bits(self.target)))
        };
        self.base += (base - self.base) / f64::from(self.left);
        self.offset += (offset - self.offset) / f64::from(self.left);
        self.enabled += (f64::from(offset > 0.0) - self.enabled) / f64::from(self.left);
        self.left -= 1;
    }

    fn apply(&self, value: f64) -> f64 {
        self.base * value + self.offset
    }
}

#[derive(Clone, Copy)]
enum Op {
    Spectra,
    Oscillator(Wave),
    Wavetable(&'static Bank),
    Granular(&'static Bank, usize, u32),
    Pluck(usize, u32),
    Noise(u32),
    Lfo,
    Alternate,
    Adsr,
    Mix,
    Gain,
    Bypass,
    Filter,
    Delay(usize),
    Drive,
    Drive4x,
    Chorus(usize),
    Convolution(usize),
    Reverb(usize, usize),
    Output,
}

#[derive(Clone, Copy)]
struct Wire {
    source: usize,
    amount: f64,
    gate: bool,
}

struct Modulation {
    slot: usize,
    wire: Wire,
    envelope_level: bool,
}

struct Node {
    index: usize,
    op: Op,
    first: usize,
    inputs: [Wire; 2],
    modulation: Vec<Modulation>,
}

#[derive(Default)]
struct Storage {
    lines: Vec<usize>,
    clouds: usize,
    rooms: usize,
    drive4x: bool,
}

impl Storage {
    fn line(&mut self, size: usize) -> usize {
        self.lines.push(size);
        self.lines.len() - 1
    }
}

pub(super) struct Plan {
    nodes: Vec<Node>,
    storage: Storage,
    default_values: Vec<f64>,
    lanes: Vec<(usize, Vec<(f64, f64)>)>,
    macros: Vec<(usize, usize, f64)>,
    controls: LiveControls,
    clock: LaneClock,
    origin: i64,
    cutoff: f64,
    has_spectra: bool,
    tail_frames: i64,
    gate_before_effects: bool,
}

impl Plan {
    fn latency(&self) -> i64 {
        if self.storage.drive4x {
            DRIVE_LATENCY as i64
        } else {
            0
        }
    }

    fn voice_cost(&self) -> usize {
        // Account for both history buffers and the CPU cost of denser nodes.
        // 690 samples/unit keeps the original 32-unit half-second delay cost.
        let history = self.storage.lines.iter().sum::<usize>().div_ceil(690);
        let work = self
            .nodes
            .iter()
            .map(|node| match node.op {
                Op::Granular(..) => 12,
                Op::Drive4x => 8,
                Op::Reverb(..) | Op::Convolution(_) => 5,
                Op::Wavetable(_) | Op::Chorus(_) | Op::Pluck(..) => 3,
                _ => 1,
            })
            .sum::<usize>();
        history + work
    }

    fn needs_history(&self) -> bool {
        self.storage.drive4x
            || !self.storage.lines.is_empty()
            || self.nodes.iter().any(|node| {
                matches!(
                    node.op,
                    Op::Oscillator(_) | Op::Filter | Op::Lfo | Op::Wavetable(_) | Op::Granular(..)
                )
            })
    }

    fn new(patch: &Patch, clock: Arc<Clock>, origin: i64) -> Self {
        Self::compile(
            patch,
            LaneClock::Written(clock),
            origin,
            Effects::new(Some(patch), true),
        )
    }

    pub(super) fn history_frames(&self, start: i64, end: i64, lead: i64) -> i64 {
        debug_assert!(end > start && lead >= 0);
        let room = (lead.min(end + self.tail_frames) - start.max(0)).max(0);
        let input_at = self.latency();
        let chase = if start < input_at && self.needs_history() {
            input_at - start
        } else {
            0
        };
        debug_assert!(room <= lead && chase >= 0);
        room + chase
    }

    pub(super) fn compile(patch: &Patch, clock: LaneClock, origin: i64, effects: Effects) -> Self {
        let control = |id: &str, min, max| Control {
            id: id.to_owned(),
            min,
            max,
            target: AtomicU32::new(UNSET),
        };
        let mut controls = vec![
            control("gain", 0.0, 1.0),
            control("morph", 0.0, 1.0),
            control("cutoff", 20.0, 22050.0),
        ];
        let mut default_values = Vec::new();
        let mut macros = vec![];
        let mut lanes = vec![];
        let mut nodes = vec![];
        let mut storage = Storage::default();
        let tail_frames = effects.frames();
        let mut gate_before_effects = false;
        if let Some(graph) = &patch.graph {
            for (i, k) in graph.knobs.iter().enumerate() {
                controls.push(control(&k.id, k.param.min, k.param.max));
                default_values.push(k.value);
                if let Some(lane) = patch.lanes.iter().find(|l| l.parameter == k.id) {
                    lanes.push((
                        i,
                        lane.points.iter().map(|(t, v)| (t.to_f64(), *v)).collect(),
                    ));
                }
            }
            for m in &graph.macros {
                for &(index, depth) in &m.targets {
                    let p = graph.knobs[index].param;
                    macros.push((m.index, index, depth * (p.max - p.min)));
                }
            }
            let mut post_tail = [false; MAX_MODULES];
            for &index in &graph.order {
                let m = &graph.modules[index];
                let is_tail_fx =
                    matches!(m.spec.kind, "delay" | "reverb" | "chorus" | "convolution");
                gate_before_effects |= is_tail_fx;
                let from_tail = graph.connections.iter().any(|c| {
                    c.to == index && m.spec.audio.contains(&c.port.as_str()) && post_tail[c.from]
                });
                post_tail[index] = is_tail_fx || from_tail;
            }
            for &index in &graph.order {
                nodes.push(Node::compile(
                    graph,
                    index,
                    &mut storage,
                    &post_tail,
                    effects.bypass[index],
                ));
            }
        }
        let has_spectra = nodes.is_empty() || nodes.iter().any(|n| matches!(n.op, Op::Spectra));
        debug_assert!(nodes.len() <= MAX_MODULES);
        debug_assert_eq!(
            nodes.iter().filter(|n| matches!(n.op, Op::Drive4x)).count(),
            usize::from(storage.drive4x)
        );
        debug_assert!(tail_frames >= 0);
        Self {
            nodes,
            storage,
            default_values,
            lanes,
            macros,
            controls: LiveControls(controls.into()),
            clock,
            origin,
            cutoff: patch.settings.lowpass_hz,
            has_spectra,
            tail_frames,
            gate_before_effects,
        }
    }

    fn poll(&self, ramps: &mut [Ramp], snap: bool) -> u16 {
        let mut moving = 0;
        for (ramp, control) in ramps.iter_mut().zip(self.controls.0.iter()) {
            let target = control.target.load(Ordering::Relaxed);
            if target != ramp.target {
                ramp.target = target;
                ramp.left = RAMP;
            }
            if snap {
                ramp.left = 1;
                ramp.advance();
            }
            moving = moving.max(ramp.left);
        }
        moving
    }

    fn tick(
        &self,
        state: &mut Voice,
        tone: &Tone,
        frame: i64,
        span: Span,
        ramps: &[Ramp],
        params: &mut [f64],
    ) -> f32 {
        debug_assert_eq!(params.len(), self.default_values.len());
        debug_assert_eq!(ramps.len(), self.controls.0.len());
        let mut wet = 0.0;
        let shape = tone.shape(frame, span, |base| {
            base.gain = ramps[0].apply(base.gain);
            base.morph = ramps[1].apply(base.morph);
            let cutoff = if base.cutoff > 0.0 {
                base.cutoff
            } else {
                self.cutoff
            };
            // Zero bypasses the filter. Crossfade its contribution instead
            // of sweeping through silence while enabling or disabling it.
            let filter = &ramps[2];
            wet = filter.enabled + if cutoff > 0.0 { filter.base } else { 0.0 };
            base.cutoff = if wet > 0.0 {
                filter.apply(cutoff) / wet
            } else {
                0.0
            };
        });
        let gain = shape.gain;
        let partials = if self.has_spectra {
            let wave = tone.wave_at(shape.age, shape.morph, shape.cutoff);
            if wet > 0.0 && wet < 1.0 {
                wave * wet + tone.wave_at(shape.age, shape.morph, 0.0) * (1.0 - wet)
            } else {
                wave
            }
        } else {
            0.0
        };
        if self.nodes.is_empty() {
            return (shape.level * gain * partials) as f32;
        }
        params.copy_from_slice(&self.default_values);
        if !self.lanes.is_empty() {
            let time = self.clock.at(self.origin + frame) + tone.written_offset;
            for (i, points) in &self.lanes {
                params[*i] = super::interpolate(points, time);
            }
        }
        for (value, ramp) in params.iter_mut().zip(&ramps[MASTER..]) {
            *value = ramp.apply(*value);
        }
        for &(source, dest, depth) in &self.macros {
            params[dest] += (params[source] * 2.0 - 1.0) * depth;
        }
        let hz = tone.step * RATE / std::f64::consts::TAU;
        // Index MAX_MODULES is the permanently silent, disconnected input.
        let mut signals = [0.0; MAX_MODULES + 1];
        for node in &self.nodes {
            let i = node.index;
            for &Modulation {
                slot,
                wire,
                envelope_level,
            } in &node.modulation
            {
                let signal = signals[wire.source];
                if envelope_level {
                    let depth = wire.amount;
                    params[slot] *= 1.0 - depth.max(0.0) + signal * depth;
                } else {
                    let parameter = &self.controls.0[MASTER + slot];
                    params[slot] += signal * wire.amount * (parameter.max - parameter.min);
                }
            }
            let p = |n: usize| {
                let slot = node.first + n;
                let bounds = &self.controls.0[MASTER + slot];
                params[slot].clamp(bounds.min, bounds.max)
            };
            let input = |n: usize| {
                let wire = node.inputs[n];
                let signal = signals[wire.source] * wire.amount;
                if wire.gate {
                    signal * shape.envelope
                } else {
                    signal
                }
            };
            let phase = &mut state.phases[i];
            // Linear FM in multiples of the played fundamental.
            let frequency = || hz * ((p(0) / 12.0 + p(1) / 1200.0).exp2() + 4.0 * input(0));
            let seed = |id| id ^ (hz * 100.0) as u32;
            let value = match node.op {
                Op::Spectra => partials * p(0),
                Op::Oscillator(wave) => {
                    dsp::oscillator(wave, phase, frequency(), shape.age as u64, 0) * p(2)
                }
                Op::Wavetable(bank) => bank.tick(phase, frequency(), p(3)) * p(2),
                Op::Granular(bank, slot, id) => {
                    state.clouds[slot].tick(bank, frequency(), seed(id), [p(3), p(4), p(5), p(6)])
                        * p(2)
                }
                Op::Pluck(slot, id) => {
                    palette::pluck(
                        &mut state.delays[slot],
                        phase,
                        frequency(),
                        p(3),
                        p(4),
                        shape.age as u64,
                        seed(id),
                    ) * p(2)
                }
                Op::Noise(id) => {
                    dsp::oscillator(Wave::Noise, phase, 0.0, shape.age as u64, seed(id)) * p(0)
                }
                Op::Lfo => dsp::oscillator(Wave::Sine, phase, p(0), 0, 0),
                Op::Alternate => {
                    if tone.alternate {
                        p(0)
                    } else {
                        -p(0)
                    }
                }
                Op::Adsr => span.envelope(
                    Envelope {
                        attack: p(0) * RATE / 1000.0,
                        decay: p(1) * RATE / 1000.0,
                        sustain: p(2),
                        release: p(3) * RATE / 1000.0,
                    },
                    tone,
                    frame,
                ),
                Op::Mix => input(0) * (1.0 - p(0)) + input(1) * p(0),
                Op::Gain => input(0) * p(0),
                Op::Bypass => input(0),
                Op::Filter => state.filters[i].tick(input(0), p(0), p(1)),
                Op::Drive => dsp::drive(input(0), p(0), p(1)),
                Op::Drive4x => {
                    let insert = state.insert.as_mut().expect("prepared final insert");
                    let x = if frame < tone.end + self.tail_frames {
                        input(0)
                    } else {
                        0.0
                    };
                    insert.drive.tick(x, p(0), p(1))
                }
                Op::Delay(slot) => state.delays[slot].tick(input(0), p(0), p(1), p(2)),
                Op::Chorus(slot) => {
                    palette::chorus(&mut state.delays[slot], phase, input(0), p(0), p(1), p(2))
                }
                Op::Reverb(first, slot) => palette::reverb(
                    &mut state.delays[first..first + 4],
                    &mut state.rooms[slot],
                    input(0),
                    p(0),
                    p(1),
                    p(2),
                ),
                Op::Convolution(slot) => {
                    palette::convolve(&mut state.delays[slot], input(0), p(0), p(1))
                }
                Op::Output => {
                    let gain = if self.gate_before_effects {
                        let tail_fade = if self.tail_frames == 0 {
                            1.0
                        } else {
                            ((tone.end + self.tail_frames - frame) as f64 / 220.0).clamp(0.0, 1.0)
                        };
                        shape.tail_level * tail_fade * gain
                    } else {
                        shape.level * gain
                    };
                    let mut output = Output {
                        gain,
                        level: p(0),
                        pan: p(1) as f32,
                    };
                    if let Some(insert) = &mut state.insert {
                        output = insert.align(output);
                    }
                    state.pan = output.pan;
                    let sample = output.gain * (input(0) * output.level).clamp(-1.0, 1.0);
                    let out = sample as f32;
                    debug_assert!(out.is_finite());
                    return out;
                }
            };
            signals[i] = value.clamp(-4.0, 4.0);
        }
        0.0
    }
}

impl Node {
    fn compile(
        graph: &Graph,
        index: usize,
        storage: &mut Storage,
        post_tail: &[bool; MAX_MODULES],
        bypass: bool,
    ) -> Self {
        let m = &graph.modules[index];
        let seed = || {
            m.id.bytes()
                .fold(0u32, |s, b| s.wrapping_mul(16777619) ^ u32::from(b))
        };
        let op = match m.spec.kind {
            _ if bypass => Op::Bypass,
            "spectra" => Op::Spectra,
            "sine" => Op::Oscillator(Wave::Sine),
            "saw" => Op::Oscillator(Wave::Saw),
            "square" => Op::Oscillator(Wave::Square),
            "triangle" => Op::Oscillator(Wave::Triangle),
            "noise" => Op::Noise(seed()),
            "wavetable" => Op::Wavetable(Bank::prepare()),
            "granular" => {
                storage.clouds += 1;
                Op::Granular(Bank::prepare(), storage.clouds - 1, seed())
            }
            "pluck" => Op::Pluck(storage.line(3677), seed()),
            "lfo" => Op::Lfo,
            "alternate" => Op::Alternate,
            "adsr" => Op::Adsr,
            "mix" => Op::Mix,
            "gain" => Op::Gain,
            "filter" => Op::Filter,
            "drive" => Op::Drive,
            "drive4x" => {
                debug_assert!(!storage.drive4x);
                storage.drive4x = true;
                Op::Drive4x
            }
            "delay" => Op::Delay(storage.line(dsp::DELAY_SAMPLES)),
            "chorus" => Op::Chorus(storage.line(1280)),
            "convolution" => Op::Convolution(storage.line(947)),
            "reverb" => {
                let first = storage.lines.len();
                storage.lines.extend(palette::ROOM_TAPS);
                storage.rooms += 1;
                Op::Reverb(first, storage.rooms - 1)
            }
            "output" => Op::Output,
            _ => unreachable!("validated module"),
        };
        let mut inputs = [Wire {
            source: MAX_MODULES,
            amount: 0.0,
            gate: false,
        }; 2];
        let mut modulation = vec![];
        for connection in graph.connections.iter().filter(|c| c.to == index) {
            let mut wire = Wire {
                source: connection.from,
                amount: connection.amount,
                gate: false,
            };
            if let Some(i) = m.spec.audio.iter().position(|&id| id == connection.port) {
                wire.gate =
                    post_tail[index] && wire.source < MAX_MODULES && !post_tail[wire.source];
                inputs[i] = wire;
            } else {
                let parameter = m
                    .spec
                    .params
                    .iter()
                    .position(|p| p.id == connection.port)
                    .expect("validated input");
                modulation.push(Modulation {
                    slot: m.first + parameter,
                    wire,
                    envelope_level: connection.port == "level"
                        && graph.modules[connection.from].spec.kind == "adsr",
                });
            }
        }
        Self {
            index,
            op,
            first: m.first,
            inputs,
            modulation,
        }
    }
}

#[derive(Clone, Copy, Default)]
struct Output {
    gain: f64,
    level: f64,
    pan: f32,
}

#[derive(Clone, Copy, Default)]
struct DriveInsert {
    drive: Drive,
    output: [Output; DRIVE_LATENCY],
}

impl DriveInsert {
    fn align(&mut self, current: Output) -> Output {
        debug_assert!(current.gain.is_finite() && (0.0..=1.0).contains(&current.level));
        debug_assert!((-1.0..=1.0).contains(&current.pan));
        let delayed = self.output[0];
        self.output.copy_within(1.., 0);
        self.output[DRIVE_LATENCY - 1] = current;
        delayed
    }
}

#[derive(Clone)]
struct Voice {
    note: Option<usize>,
    phases: [f64; MAX_MODULES],
    filters: [Filter; MAX_MODULES],
    delays: Vec<Delay>,
    clouds: Vec<Cloud>,
    rooms: Vec<[f64; 4]>,
    insert: Option<Box<DriveInsert>>,
    pan: f32,
}

impl Voice {
    fn new(storage: &Storage) -> Self {
        Self {
            note: None,
            phases: [0.0; MAX_MODULES],
            filters: [Filter::default(); MAX_MODULES],
            delays: storage
                .lines
                .iter()
                .map(|&size| Delay::with_capacity(size))
                .collect(),
            clouds: vec![Cloud::default(); storage.clouds],
            rooms: vec![[0.0; 4]; storage.rooms],
            insert: storage.drive4x.then(Box::default),
            pan: 0.0,
        }
    }

    fn begin(&mut self, index: usize) {
        self.note = Some(index);
        self.reset();
    }

    fn reset(&mut self) {
        self.pan = 0.0;
        self.phases.fill(0.0);
        self.filters.fill(Filter::default());
        self.clouds.fill(Cloud::default());
        self.rooms.fill([0.0; 4]);
        if let Some(insert) = &mut self.insert {
            **insert = DriveInsert::default();
        }
        for delay in &mut self.delays {
            delay.reset();
        }
    }

    fn restore(&mut self, source: &Self) {
        self.note = source.note;
        if self.note.is_some() {
            self.phases = source.phases;
            self.filters = source.filters;
            self.clouds.copy_from_slice(&source.clouds);
            self.rooms.copy_from_slice(&source.rooms);
            debug_assert_eq!(self.insert.is_some(), source.insert.is_some());
            if let (Some(dst), Some(src)) = (&mut self.insert, &source.insert) {
                **dst = **src;
            }
            for (dst, src) in self.delays.iter_mut().zip(&source.delays) {
                dst.copy_from(src);
            }
        }
    }

    fn gains(&self, (l, r): (f32, f32)) -> (f32, f32) {
        // Redistribute the current seating's power, preserving pan=0 exactly.
        if self.pan > 0.0 {
            (
                l * (1.0 - self.pan).sqrt(),
                (r * r + l * l * self.pan).sqrt(),
            )
        } else if self.pan < 0.0 {
            (
                (l * l - r * r * self.pan).sqrt(),
                r * (1.0 + self.pan).sqrt(),
            )
        } else {
            (l, r)
        }
    }
}

/// Prepared, single-owner stereo stream for a live score track. A final
/// `drive4x` insert reads four frames ahead to preserve score timing.
pub struct LiveRender {
    frames: usize,
    position: usize,
    plan: Plan,
    notes: Vec<Tone>,
    next: usize,
    slots: Vec<usize>,
    voices: Vec<Voice>,
    initial: Vec<(usize, Voice)>,
    params: Vec<f64>,
    ramps: Vec<Ramp>,
    pan: (f32, f32),
    mono: bool,
}

impl LiveRender {
    /// Prepare off the audio thread. `range` is in absolute whole notes.
    /// The preset contains only shared lanes; rebind gestures from this score track.
    pub fn new(
        score: &Score,
        performance: &Performance,
        range: Range<f64>,
        track: usize,
        patch_json: &str,
        stereo_width: f32,
    ) -> Result<Self, String> {
        let patch = Patch::from_json_for_track(patch_json, score, track)?;
        let options = AudioRenderOptions {
            stereo_width,
            ..Default::default()
        };
        let mut audio = AudioRender::prepare(
            score,
            performance,
            range,
            |i| i == track,
            None,
            &options,
            super::Mode::Live(&patch),
        )
        .map_err(|e| e.source.to_string())?;
        audio
            .modular
            .pop()
            .map(|stream| stream.into_inner().unwrap_or_else(|p| p.into_inner()))
            .ok_or_else(|| "Select an existing score track".into())
    }

    pub(super) fn prepare(plan: Plan, frames: usize, mut notes: Vec<Tone>) -> Result<Self, String> {
        notes.sort_by_key(|n| n.start);
        let latency = plan.latency();
        let mut ends = Vec::<i64>::with_capacity(MAX_RENDER_SLOTS);
        let mut slots = Vec::with_capacity(notes.len());
        for note in &notes {
            let held = ends.iter().filter(|&&end| end > note.start).count();
            if held >= MAX_VOICES {
                return Err(format!(
                    "Modular voices exceed {MAX_VOICES} simultaneous notes on a track"
                ));
            }
            let slot = ends
                .iter()
                .position(|end| *end + plan.tail_frames <= note.start - latency)
                .unwrap_or(ends.len());
            if slot == ends.len() {
                if slot == MAX_RENDER_SLOTS {
                    return Err(format!(
                        "Modular notes and ringing effects exceed {MAX_RENDER_SLOTS} slots on a track"
                    ));
                }
                ends.push(note.end);
            } else {
                ends[slot] = note.end;
            }
            slots.push(slot);
        }
        if plan.voice_cost() * ends.len() > super::MODULAR_BUDGET {
            return Err("Reduce the number of simultaneous notes or modular effects".into());
        }
        let voices: Vec<_> = (0..ends.len()).map(|_| Voice::new(&plan.storage)).collect();
        debug_assert!(frames > 0);
        debug_assert!(voices.len() <= MAX_RENDER_SLOTS);
        debug_assert_eq!(slots.len(), notes.len());
        debug_assert!(slots.iter().all(|&s| s < voices.len()));
        let pan = notes.first().map_or((1.0, 1.0), Tone::pan_gains);
        let mut render = Self {
            frames,
            position: 0,
            notes,
            next: 0,
            slots,
            voices,
            initial: vec![],
            pan,
            mono: false,
            params: plan.default_values.clone(),
            ramps: vec![Ramp::INITIAL; plan.controls.0.len()],
            plan,
        };
        render.seek(0)?;
        render.initial = render
            .voices
            .iter()
            .enumerate()
            .filter(|(_, v)| v.note.is_some())
            .map(|(i, v)| (i, v.clone()))
            .collect();
        Ok(render)
    }

    pub fn frame_count(&self) -> usize {
        self.frames
    }

    /// Whether a voice overlaps the prepared range after pedal extension
    /// and reattacks. This is independent of patch gain or oscillator levels.
    pub fn has_sounding_notes(&self) -> bool {
        self.notes
            .iter()
            .any(|note| note.end + self.plan.tail_frames > 0 && note.start < self.frames as i64)
    }

    pub(super) fn cost(&self) -> usize {
        // Bound the whole mix, including dormant tracks in later movements.
        // One delay may need both a 22,050-sample ring and its loop snapshot.
        self.voices.len() * self.plan.voice_cost()
    }

    pub(super) fn mono_preview(&mut self) {
        self.mono = true;
    }

    pub fn controls(&self) -> LiveControls {
        self.plan.controls.clone()
    }

    /// Seek off thread, reconstructing only voices overlapping the new cursor.
    pub fn seek(&mut self, start: usize) -> Result<(), String> {
        let mut budget = super::HISTORY_BUDGET;
        self.seek_bounded(start, &mut budget)
    }

    fn seek_bounded(&mut self, start: usize, budget: &mut usize) -> Result<(), String> {
        if start > self.frames {
            return Err("Seek lies outside the prepared range".into());
        }
        if self.plan.needs_history() {
            let at = start as i64;
            let input_at = at + self.plan.latency();
            for tone in self
                .notes
                .iter()
                .take_while(|n| n.start < input_at)
                .filter(|n| n.end + self.plan.tail_frames > at)
            {
                if tone.start < input_at - *budget as i64 {
                    return Err(
                        "Too much modular voice history to chase. Use a shorter held note.".into(),
                    );
                }
                *budget -= (input_at - tone.start) as usize;
            }
        }
        self.chase(start);
        Ok(())
    }

    fn chase(&mut self, start: usize) {
        self.plan.poll(&mut self.ramps, true);
        self.position = start;
        let at = start as i64;
        let input_at = at + self.plan.latency();
        self.next = self.notes.partition_point(|n| n.start < input_at);
        for voice in &mut self.voices {
            voice.note = None;
        }
        for (i, note) in self.notes[..self.next]
            .iter()
            .enumerate()
            .filter(|(_, n)| n.end + self.plan.tail_frames > at)
        {
            let state = &mut self.voices[self.slots[i]];
            state.begin(i);
            if !self.plan.needs_history() {
                continue;
            }
            for frame in note.start..input_at {
                self.plan.tick(
                    state,
                    note,
                    frame,
                    Span::Score(self.frames as i64),
                    &self.ramps,
                    &mut self.params,
                );
            }
        }
    }

    /// Sequential callback. A jump to zero loops the prepared range; any
    /// other discontinuity needs `seek` on the worker first.
    pub fn fill(&mut self, start: usize, left: &mut [f32], right: &mut [f32]) -> usize {
        if start != self.position && start != 0 {
            return 0;
        }
        let n = left
            .len()
            .min(right.len())
            .min(self.frames.saturating_sub(start));
        debug_assert!(n <= left.len() && n <= right.len());
        left[..n].fill(0.0);
        right[..n].fill(0.0);
        self.mix(start, &mut left[..n], &mut right[..n]);
        for out in left[..n].iter_mut().chain(&mut right[..n]) {
            *out = out.clamp(-1.0, 1.0);
        }
        debug_assert!(left[..n]
            .iter()
            .chain(&right[..n])
            .all(|s| s.is_finite() && s.abs() <= 1.0));
        n
    }

    pub(super) fn mix_offline(
        &mut self,
        start: usize,
        left: &mut [f32],
        right: &mut [f32],
        budget: &mut usize,
    ) -> Result<(), String> {
        if start != 0 && start != self.position {
            self.seek_bounded(start, budget)?;
        }
        self.mix(start, left, right);
        Ok(())
    }

    fn mix(&mut self, start: usize, left: &mut [f32], right: &mut [f32]) {
        debug_assert_eq!(left.len(), right.len());
        debug_assert!(start == 0 || self.position == start);
        // Only the final insert delays audio. Feed it ahead of the score
        // cursor while retiring each voice on its original output timeline.
        let latency = self.plan.latency();
        if start == 0 && self.position != 0 {
            self.position = 0;
            self.next = self.notes.partition_point(|n| n.start < latency);
            for voice in &mut self.voices {
                voice.note = None;
            }
            for (slot, seed) in &self.initial {
                self.voices[*slot].restore(seed);
            }
        }
        debug_assert_eq!(self.position, start);
        let mut moving = self.plan.poll(&mut self.ramps, false);
        for (left, right) in left.iter_mut().zip(right) {
            if moving > 0 {
                for ramp in &mut self.ramps {
                    ramp.advance();
                }
                moving -= 1;
            }
            let frame = self.position as i64;
            let input_frame = frame + latency;
            while self.next < self.notes.len() && self.notes[self.next].start == input_frame {
                self.voices[self.slots[self.next]].begin(self.next);
                self.next += 1;
            }
            for voice in &mut self.voices {
                let Some(index) = voice.note else { continue };
                let note = &self.notes[index];
                if note.end + self.plan.tail_frames <= frame {
                    voice.note = None;
                    continue;
                }
                let sample = self.plan.tick(
                    voice,
                    note,
                    input_frame,
                    Span::Score(self.frames as i64),
                    &self.ramps,
                    &mut self.params,
                );
                let (l, r) = if self.mono {
                    (1.0, 1.0)
                } else {
                    voice.gains(self.pan)
                };
                *left += sample * l;
                *right += sample * r;
            }
            self.position += 1;
        }
    }
}
