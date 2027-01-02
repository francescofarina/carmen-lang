//! Separate test executable so the allocator probe never wraps other suites.

use carmen_lang::audio::{KeyboardRender, LiveRender, SAMPLE_RATE};
use carmen_lang::interpreter::Value;
use carmen_lang::performance::Performance;
use carmen_lang::spectra::inspect_json;
use std::alloc::{GlobalAlloc, Layout, System};
use std::cell::Cell;
use std::time::Instant;

struct Probe;

thread_local! {
    static COUNTS: Cell<Option<(usize, usize)>> = const { Cell::new(None) };
}

// SAFETY: allocation and deallocation pass the original pointer and layout
// straight to System; the thread-local counter is plain, non-allocating data.
unsafe impl GlobalAlloc for Probe {
    unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
        let _ = COUNTS.try_with(|c| {
            if let Some((a, d)) = c.get() {
                c.set(Some((a + 1, d)));
            }
        });
        unsafe { System.alloc(layout) }
    }

    unsafe fn dealloc(&self, pointer: *mut u8, layout: Layout) {
        let _ = COUNTS.try_with(|c| {
            if let Some((a, d)) = c.get() {
                c.set(Some((a, d + 1)));
            }
        });
        unsafe { System.dealloc(pointer, layout) }
    }
}

#[global_allocator]
static ALLOCATOR: Probe = Probe;

#[path = "realtime/live_gestures.rs"]
mod live_gestures;

const LANTERNS: &str = include_str!("../examples/spectra-modular.carmen");
const PRISM: &str = include_str!("../examples/spectra-prism.carmen");
const ALTERNATE: &str = include_str!("../examples/spectra-alternate.carmen");

fn driven_prism() -> String {
    PRISM
        .replace(
            r#"("main", "output""#,
            r#"("heat", "drive4x", [("mix", 0.75)]), ("main", "output""#,
        )
        .replace(
            r#""room.out", "main.in""#,
            r#""room.out", "heat.in", 1), ("final", "heat.out", "main.in""#,
        )
        .replace(
            "@synth prism;",
            r#"@synth prism; @automation ("heat.drive", [(0, 2), (1/2, 8), (1, 4)]);"#,
        )
}

fn chord(example: &str, start: f64) -> LiveRender {
    let source = example.replace("(d3, a3, e4, f4)", "(d2, a2, d3, a3, e4, f4, c5, e5)");
    let Value::Score(score) = carmen_lang::run_with_source_trace(&source).unwrap() else {
        panic!("expected a score")
    };
    let perf = Performance::from_score(&score).unwrap();
    let attacks = perf.tracks[0]
        .notes
        .iter()
        .filter(|n| n.start.to_f64() == 0.0)
        .count();
    assert_eq!(attacks, 8);
    let patch: serde_json::Value =
        serde_json::from_str(&inspect_json(&source, &score, 0).unwrap()).unwrap();
    LiveRender::new(
        &score,
        &perf,
        start..1.0,
        0,
        &patch["patch"].to_string(),
        0.4,
    )
    .unwrap()
}

#[test]
fn first_attack_held_modulation_and_rewind_do_not_allocate_or_free() {
    let driven = driven_prism();
    for (example, start) in [
        (LANTERNS, 0.0),
        (LANTERNS, 0.1),
        (PRISM, 0.0),
        (PRISM, 0.1),
        (driven.as_str(), 0.0),
        (driven.as_str(), 0.1),
    ] {
        let mut live = chord(example, start);
        let control = live.controls();
        let (mut l, mut r) = ([0.0; 128], [0.0; 128]);
        let mut frames = 0;
        for i in [0, 1, 2, 3, 4, 0, 1, 2] {
            if i == 1 {
                control.set("air.detune", -12.0).unwrap();
                control.set("cutoff", 500.0).unwrap();
                control.set("gain", 0.75).unwrap();
                control.set("morph", 0.25).unwrap();
            }
            if i == 3 {
                control.clear("air.detune").unwrap();
                control.clear("cutoff").unwrap();
                control.clear("gain").unwrap();
                control.clear("morph").unwrap();
            }
            COUNTS.set(Some((0, 0)));
            frames += live.fill(i * 128, &mut l, &mut r);
            let counts = COUNTS.replace(None);
            assert_eq!(counts, Some((0, 0)));
        }
        assert_eq!(frames, 1024);
        assert!(l.iter().any(|v| v.abs() > 1e-6));
    }
}

#[test]
fn keyboard_seeded_midi_replay_is_bounded_heap_free_and_block_independent() {
    let driven = driven_prism();
    for (seed, source) in [(19_u64, ALTERNATE), (97, PRISM), (131, driven.as_str())] {
        let Value::Score(score) = carmen_lang::run_with_source_trace(source).unwrap() else {
            panic!("expected a score")
        };
        let json: serde_json::Value =
            serde_json::from_str(&inspect_json(source, &score, 0).unwrap()).unwrap();
        let patch = json["patch"].to_string();
        let mut keys = KeyboardRender::new(&patch).unwrap();
        let mut replay = KeyboardRender::new(&patch).unwrap();
        let mut rng = seed;
        let mut draw = || {
            rng = rng.wrapping_mul(6364136223846793005).wrapping_add(1);
            (rng >> 32) as u32
        };
        for step in 0..384 {
            let channel = (draw() % 4) as u8;
            let key = (48 + draw() % 12) as u8;
            let host = if draw() % 3 == 0 { 0 } else { step / 3 + 1 };
            let (status, a, b) = match draw() % 20 {
                0 => (0xb0, 120, 0),
                1 => (0xb0, 121, 0),
                2 => (0xb0, 123, 0),
                3 | 4 => (0xb0, 64, (draw() % 128) as u8),
                5..=9 => (0x80, key, 0),
                10 => (0x90, key, 0),
                _ => (0x90, key, (1 + draw() % 127) as u8),
            };
            if step % 43 == 0 {
                let value = f64::from(draw() % 101) / 100.0;
                for keyboard in [&keys, &replay] {
                    keyboard.controls().set("gain", value).unwrap();
                }
            }
            let n = (1 + draw() % 127) as usize;
            let (mut l, mut r) = ([0.0; 127], [0.0; 128]);
            let (mut a2, mut b2) = (l, r);
            COUNTS.set(Some((0, 0)));
            if step % 127 == 0 {
                keys.reset();
                replay.reset();
            }
            let ok = keys.midi(status | channel, a, b, host);
            replay.midi(status | channel, a, b, host);
            let frames = keys.fill(&mut l[..n], &mut r);
            for i in (0..n).step_by(17) {
                let end = (i + 17).min(n);
                replay.fill(&mut a2[i..end], &mut b2[i..end]);
            }
            let counts = COUNTS.replace(None);
            assert_eq!(counts, Some((0, 0)), "seed {seed} step {step}");
            assert!(ok && frames == n, "seed {seed} step {step}");
            assert_eq!((l, r), (a2, b2), "seed {seed} step {step}");
            assert!(
                l.iter().chain(&r).all(|s| s.is_finite() && s.abs() <= 1.0),
                "seed {seed} step {step}"
            );
        }
    }
}

// cargo test --locked --release --test realtime -- --ignored --nocapture --test-threads=1
#[test]
#[ignore = "release-mode timing, not a hardware or CI assertion"]
fn measure_live_chord_blocks() {
    let driven = driven_prism();
    for block in [64, 128, 256] {
        measure("Lanterns", LANTERNS, None, block);
        measure("Prism", PRISM, None, block);
        measure("Prism + drive4x", &driven, None, block);
        measure("Prism crossfade", PRISM, Some(&driven), block);
    }
}

fn measure(name: &str, example: &str, replacement: Option<&str>, block: usize) {
    const BLOCKS: usize = 2000;
    let mut live = chord(example, 0.0);
    let mut other = replacement.map(|source| chord(source, 0.0));
    let mut controls = vec![live.controls()];
    if let Some(other) = &other {
        assert_eq!(live.frame_count(), other.frame_count());
        controls.push(other.controls());
    }
    let (mut left, mut right) = (vec![0.0; block], vec![0.0; block]);
    let (mut a, mut b) = (left.clone(), right.clone());
    let deadline = block as f64 / f64::from(SAMPLE_RATE) * 1000.0;
    let mut times = [0.0; BLOCKS];
    let mut start = 0;
    for (i, time) in times.iter_mut().enumerate() {
        if start + block > live.frame_count() {
            start = 0;
        }
        for control in &controls {
            control.set("air.detune", (i % 100) as f64 - 50.0).unwrap();
            control
                .set("tone.cutoff", 800.0 + (i % 500) as f64 * 8.0)
                .unwrap();
        }
        let now = Instant::now();
        let n = live.fill(start, &mut left, &mut right);
        // Stress every block with both prepared graphs and a one-block fade.
        if let Some(other) = &mut other {
            assert_eq!(other.fill(start, &mut a, &mut b), block);
            for j in 0..block {
                let t = (j + 1) as f32 / block as f32;
                let mix = if i % 2 == 0 { t } else { 1.0 - t };
                left[j] += mix * (a[j] - left[j]);
                right[j] += mix * (b[j] - right[j]);
            }
        }
        *time = now.elapsed().as_secs_f64() * 1000.0;
        assert_eq!(n, block);
        std::hint::black_box((&left, &right));
        start += n;
    }
    times.sort_by(f64::total_cmp);
    println!(
        "{name}: {} × 8 voices, {block} frames, {BLOCKS} blocks: median {:.3} ms, \
         p99 {:.3} ms, max {:.3} ms; {} over {deadline:.3} ms",
        controls.len(),
        times[BLOCKS / 2],
        times[BLOCKS * 99 / 100 - 1],
        times[BLOCKS - 1],
        times.iter().filter(|&&t| t > deadline).count(),
    );
}
