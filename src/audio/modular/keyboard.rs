//! A MIDI gate scheduler for the same prepared plan and voices as score playback.

use super::super::{preview_tone, Motion, MODULAR_BUDGET};
use super::{
    Alternator, Arc, Clock, LiveControls, Patch, Plan, Ramp, Span, Tone, Voice, MAX_VOICES,
};

const KEYS: usize = 128;
const CHANNELS: usize = 16;
// Leave headroom for the plan's effect tail in the output fade calculation.
const HELD: i64 = i64::MAX / 2;
const RETIRE_FRAMES: usize = 64;

// Fade the last post-pan contribution, not a second copy of the DSP graph.
// Overlapping steals add in place and remain cancellable by channel.
struct Retirements {
    samples: [[(f32, f32); CHANNELS]; RETIRE_FRAMES],
    until: i64,
}

impl Retirements {
    const EMPTY: Self = Self {
        samples: [[(0.0, 0.0); CHANNELS]; RETIRE_FRAMES],
        until: 0,
    };

    fn add(&mut self, frame: i64, channel: usize, (l, r): (f32, f32)) {
        debug_assert!(frame >= 0 && channel < CHANNELS);
        debug_assert!(l.is_finite() && r.is_finite());
        let start = frame as usize % RETIRE_FRAMES;
        for i in 0..RETIRE_FRAMES {
            let x = (RETIRE_FRAMES - i) as f32 / RETIRE_FRAMES as f32;
            let gain = x * x * (3.0 - 2.0 * x);
            let sample = &mut self.samples[(start + i) % RETIRE_FRAMES][channel];
            sample.0 += l * gain;
            sample.1 += r * gain;
        }
        self.until = frame + RETIRE_FRAMES as i64;
    }

    fn tick(&mut self, frame: i64) -> (f32, f32) {
        if frame >= self.until {
            return (0.0, 0.0);
        }
        debug_assert!((1..=RETIRE_FRAMES as i64).contains(&(self.until - frame)));
        let row = &mut self.samples[frame as usize % RETIRE_FRAMES];
        let mut stereo = (0.0, 0.0);
        for sample in row {
            stereo.0 += sample.0;
            stereo.1 += sample.1;
            *sample = (0.0, 0.0);
        }
        stereo
    }
}

#[derive(Clone, Copy, PartialEq)]
enum Gate {
    Idle,
    Down,
    Pedal,
    Release(i64),
}

struct Slot {
    voice: Voice,
    tone: Tone,
    last: (f32, f32),
    key: usize,
    order: u64,
    gate: Gate,
}

impl Slot {
    fn release(&mut self, frame: i64, pedal: bool) {
        if pedal {
            self.gate = Gate::Pedal;
        } else {
            self.gate = Gate::Release(frame);
            self.tone.end = frame + self.tone.envelope.release.ceil() as i64;
        }
    }

    fn priority(&self) -> (u8, u64) {
        let priority = match self.gate {
            Gate::Idle => 0,
            Gate::Release(_) => 1,
            Gate::Pedal => 2,
            Gate::Down => 3,
        };
        (priority, self.order)
    }
}

/// A single-owner, polyphonic Spectra audition. Prepare and drop off the
/// audio thread. `midi`, `reset` and `fill` never allocate or free memory.
/// A final `drive4x` insert delays dry and wet audio by four frames.
pub struct KeyboardRender {
    plan: Plan,
    params: Vec<f64>,
    ramps: Vec<Ramp>,
    keys: Vec<Tone>,
    slots: Vec<Slot>,
    retirements: Retirements,
    pedal: [bool; CHANNELS],
    // A stolen key-down still owes a FIFO note-off. Do not let it release
    // a newer instance of the same key on that channel.
    stolen: [[u32; KEYS]; CHANNELS],
    attacks: Alternator<u64>,
    order: u64,
    frame: i64,
}

impl KeyboardRender {
    pub fn new(patch_json: &str) -> Result<Self, String> {
        let mut patch = Patch::from_json(patch_json)?;
        // No score cursor: audition the editor's knobs, not its time lanes.
        patch.lanes.clear();
        let clock = Arc::new(Clock(vec![(0.0, 0.0, 2.0)]));
        let motion = Motion::new(&patch, &clock, 0);
        let plan = Plan::new(&patch, clock, 0);
        let limit = MAX_VOICES.min(MODULAR_BUDGET / plan.voice_cost().max(1));
        if limit == 0 {
            return Err("Reduce the number of modular effects to play this patch".into());
        }
        let keys: Vec<_> = (0..KEYS)
            .map(|midi| preview_tone(&patch, motion.clone(), midi as u8, 1, HELD, true))
            .collect();
        let slots = (0..limit)
            .map(|_| Slot {
                voice: Voice::new(&plan.storage),
                tone: keys[0].clone(),
                last: (0.0, 0.0),
                key: 0,
                order: 0,
                gate: Gate::Idle,
            })
            .collect();
        Ok(Self {
            params: plan.default_values.clone(),
            ramps: vec![Ramp::INITIAL; plan.controls.0.len()],
            plan,
            keys,
            slots,
            retirements: Retirements::EMPTY,
            pedal: [false; CHANNELS],
            stolen: [[0; KEYS]; CHANNELS],
            attacks: Alternator::new(),
            order: 0,
            frame: 0,
        })
    }

    pub fn controls(&self) -> LiveControls {
        self.plan.controls.clone()
    }

    /// Silence all channels, including tails. Keep the editor's control values.
    pub fn reset(&mut self) {
        for slot in &mut self.slots {
            slot.gate = Gate::Idle;
        }
        self.pedal.fill(false);
        self.stolen.fill([0; KEYS]);
        self.retirements = Retirements::EMPTY;
        self.attacks = Alternator::new();
        self.order = 0;
        self.frame = 0;
    }

    /// MIDI 1.0 channel voice message. Equal adjacent nonzero attack timestamps
    /// form a chord; a zero timestamp denotes a separate attack per note-on.
    pub fn midi(&mut self, status: u8, data1: u8, data2: u8, timestamp: u64) -> bool {
        if data1 >= 128 || data2 >= 128 {
            return false;
        }
        let channel = usize::from(status & 15);
        let note = usize::from(data1);
        let key = channel * KEYS + note;
        match status & 0xf0 {
            0x90 if data2 > 0 => {
                let slot = self.slots.iter_mut().min_by_key(|s| s.priority()).unwrap();
                if slot.gate != Gate::Idle && slot.tone.start < self.frame {
                    self.retirements.add(self.frame, slot.key / KEYS, slot.last);
                }
                if slot.gate == Gate::Down {
                    let lost = &mut self.stolen[slot.key / KEYS][slot.key % KEYS];
                    *lost = lost.saturating_add(1);
                }
                slot.voice.reset();
                slot.key = key;
                slot.order = self.order;
                self.order = self.order.wrapping_add(1);
                slot.gate = Gate::Down;
                let tone = &mut slot.tone;
                tone.start = self.frame;
                tone.end = HELD;
                tone.alternate = self.attacks.attack((timestamp != 0).then_some(timestamp));
                tone.velocity = f64::from(data2) / 127.0;
                tone.step = self.keys[note].step;
                tone.partials.copy_from_slice(&self.keys[note].partials);
            }
            0x80 | 0x90 => {
                let lost = &mut self.stolen[channel][note];
                if *lost != 0 {
                    *lost -= 1;
                } else if let Some(slot) = self
                    .slots
                    .iter_mut()
                    .filter(|s| s.key == key && s.gate == Gate::Down)
                    .min_by_key(|s| s.order)
                {
                    slot.release(self.frame, self.pedal[channel]);
                }
            }
            0xb0 => match data1 {
                64 | 121 => {
                    self.pedal[channel] = data1 == 64 && data2 >= 64;
                    if !self.pedal[channel] {
                        for slot in &mut self.slots {
                            if slot.key / KEYS == channel && slot.gate == Gate::Pedal {
                                slot.release(self.frame, false);
                            }
                        }
                    }
                }
                120 | 123 => {
                    self.stolen[channel].fill(0);
                    if data1 == 120 {
                        for row in &mut self.retirements.samples {
                            row[channel] = (0.0, 0.0);
                        }
                    }
                    for slot in &mut self.slots {
                        if slot.key / KEYS == channel {
                            if data1 == 120 {
                                slot.gate = Gate::Idle;
                            } else if slot.gate == Gate::Down {
                                slot.release(self.frame, self.pedal[channel]);
                            }
                        }
                    }
                }
                _ => return false,
            },
            _ => return false,
        }
        true
    }

    pub fn fill(&mut self, left: &mut [f32], right: &mut [f32]) -> usize {
        let n = left.len().min(right.len());
        debug_assert!(n <= left.len() && n <= right.len());
        // MIDI cannot look ahead. Drain the final insert after the last input.
        let drain = self.plan.tail_frames + self.plan.latency();
        let mut moving = self.plan.poll(&mut self.ramps, false);
        for (left, right) in left.iter_mut().zip(right) {
            if moving > 0 {
                for ramp in &mut self.ramps {
                    ramp.advance();
                }
                moving -= 1;
            }
            let (mut l, mut r) = self.retirements.tick(self.frame);
            for slot in &mut self.slots {
                let released = match slot.gate {
                    Gate::Idle => continue,
                    Gate::Release(at) => {
                        if self.frame >= slot.tone.end + drain {
                            slot.gate = Gate::Idle;
                            continue;
                        }
                        Some(at)
                    }
                    Gate::Down | Gate::Pedal => None,
                };
                let sample = self.plan.tick(
                    &mut slot.voice,
                    &slot.tone,
                    self.frame,
                    Span::Keyboard { released },
                    &self.ramps,
                    &mut self.params,
                );
                let (a, b) = slot.voice.gains((1.0, 1.0));
                slot.last = (sample * a, sample * b);
                l += slot.last.0;
                r += slot.last.1;
            }
            *left = l.clamp(-1.0, 1.0);
            *right = r.clamp(-1.0, 1.0);
            debug_assert!(
                left.is_finite() && right.is_finite() && left.abs() <= 1.0 && right.abs() <= 1.0
            );
            self.frame += 1;
        }
        n
    }
}
