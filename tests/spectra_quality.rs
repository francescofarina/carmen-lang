//! Offline only: cargo test --locked --test spectra_quality -- --nocapture
//! For timings, add --release before --test and --ignored after --.

use carmen_lang::audio::{AudioRender, KeyboardRender, LiveRender, SAMPLE_RATE};
use carmen_lang::core::Score;
use carmen_lang::interpreter::Value;
use carmen_lang::performance::Performance;
use carmen_lang::spectra::{inspect_json, module_catalog_json, Patch};
use rustfft::{num_complex::Complex, FftPlanner};
use serde_json::{json, Value as Json};
use std::hint::black_box;
use std::time::Instant;

const RATE: usize = SAMPLE_RATE as usize;
const EMBER: &str = include_str!("../examples/spectra-drive4x.carmen");

fn source(kind: &str, octave: usize) -> String {
    let (source, wires) = match kind {
        "drive" | "drive4x" => (
            format!(r#"("src", "sine"), ("sat", "{kind}", [("drive", 8), ("mix", 1)])"#),
            r#"("a", "src.out", "sat.in", 1), ("b", "sat.out", "main.in", 1)"#,
        ),
        _ => (
            format!(r#"("src", "{kind}")"#),
            r#"("a", "src.out", "main.in", 1)"#,
        ),
    };
    format!(
        r#"let patch = spectra(harmonics = [1], attack = 5, decay = 100, sustain = 1, release = 5,
            modules = [{source}, ("main", "output")], connections = [{wires}]);
        score {{ @tempo 120; timeline {{ part {{ @synth patch; 1/1 a{octave} mf; }}; }}; }};"#
    )
}

fn compile(text: &str) -> (Score, Performance, String) {
    let Value::Score(score) = carmen_lang::run_with_source_trace(text).unwrap() else {
        panic!("not a score");
    };
    let performance = Performance::from_score(&score).unwrap();
    let info: Json = serde_json::from_str(&inspect_json(text, &score, 0).unwrap()).unwrap();
    (score, performance, info["patch"].to_string())
}

fn fixture(kind: &str, octave: usize) -> (LiveRender, String) {
    let (score, performance, patch) = compile(&source(kind, octave));
    let live = LiveRender::new(&score, &performance, 0.0..1.0, 0, &patch, 0.0).unwrap();
    (live, patch)
}

struct Spectrum {
    alias_db: f64,
    fundamental: f64,
    phase: f64,
    rms: f64,
}

fn measure(kind: &str, octave: usize) -> Spectrum {
    let (mut live, _) = fixture(kind, octave);
    let mut left = vec![0.0; RATE * 3 / 2];
    let mut right = left.clone();
    assert_eq!(live.fill(0, &mut left, &mut right), left.len());
    if matches!(kind, "drive" | "drive4x") {
        let (l, r) = render(&source(kind, octave));
        assert!(l[..left.len()] == left && r[..right.len()] == right);
    }
    // One coherent second, so each partial occupies exactly one FFT bin.
    let hz = 440 << (octave - 4);
    let mut bins: Vec<_> = left[RATE / 2..]
        .iter()
        .map(|&x| Complex::new(f64::from(x), 0.0))
        .collect();
    FftPlanner::new().plan_fft_forward(RATE).process(&mut bins);
    let total = bins.iter().map(Complex::norm_sqr).sum::<f64>();
    let residual = bins[1..12_000]
        .iter()
        .enumerate()
        .filter(|(i, _)| {
            let bin = i + 1;
            match kind {
                "sine" => bin != hz,
                "saw" => bin % hz != 0,
                _ => bin % (2 * hz) != hz,
            }
        })
        .map(|(_, bin)| bin.norm_sqr())
        .sum::<f64>();
    let alias_db = 10.0 * (2.0 * residual / total).log10();
    let fundamental = bins[hz].norm() * 2.0 / RATE as f64;
    let rms = total.sqrt() / RATE as f64;
    println!("{kind} A{octave}: {alias_db:.2} dB, fundamental {fundamental:.6}, RMS {rms:.6}");
    Spectrum {
        alias_db,
        fundamental,
        phase: bins[hz].arg(),
        rms,
    }
}

#[test]
fn final_drive_suppresses_folds_on_the_score_timeline() {
    for (octave, ceiling) in [(4, -115.0), (6, -60.0), (7, -60.0), (8, -35.0)] {
        let result = measure("drive4x", octave);
        assert!(result.alias_db < ceiling, "A{octave}");
        assert!((result.phase + std::f64::consts::FRAC_PI_2).abs() < 1e-6);
        assert!((0.115..0.125).contains(&result.fundamental));
        assert!((0.08..0.095).contains(&result.rms));
    }
}

#[test]
fn drive4x_is_discoverable_and_rejects_nonterminal_routing_at_source() {
    let catalog: Json = serde_json::from_str(&module_catalog_json()).unwrap();
    let find = |kind| {
        catalog["modules"]
            .as_array()
            .unwrap()
            .iter()
            .find(|m| m["kind"] == kind)
            .unwrap()
    };
    assert_eq!(find("drive4x")["parameters"], find("drive")["parameters"]);
    let (_, _, patch) = compile(EMBER);
    let round_trip = Patch::from_json(&patch).unwrap().source();
    let (_, body) = EMBER.split_once("score ").unwrap();
    let emitted = format!("let ember = {round_trip};\nscore {body}");
    assert_eq!(compile(&emitted).2, patch);

    let invalid = r#"let patch = spectra(harmonics = [1],
        modules = [("src", "sine"), ("hot", "drive4x"), ("pair", "mix"), ("main", "output")],
        connections = [("a", "src.out", "hot.in", 1), ("b", "hot.out", "pair.a", 1),
            ("c", "src.out", "pair.b", 1), ("d", "pair.out", "main.in", 1)]);
        score { timeline { part { @synth patch; 1/1 a4; }; }; };"#;
    let err = carmen_lang::run_with_source_trace(invalid).unwrap_err();
    assert!(
        err.source.to_string().contains("hot.out directly"),
        "{err:?}"
    );
    compile(&invalid.replace("drive4x", "drive"));
}

fn render(text: &str) -> (Vec<f32>, Vec<f32>) {
    let (score, perf, _) = compile(text);
    let offline = AudioRender::new(&score, &perf, 0.0..perf.length.to_f64(), |_| true).unwrap();
    let n = offline.frame_count();
    let (mut l, mut r) = (vec![0.0; n], vec![0.0; n]);
    assert_eq!(offline.try_fill(0, &mut l, &mut r).unwrap(), n);
    (l, r)
}

#[test]
fn seeded_final_insert_replays_automation_through_seeks_and_loop_boundaries() {
    let (score, perf, patch) = compile(EMBER);
    let (l, r) = render(EMBER);
    let end = perf.length.to_f64();
    for (seed, start) in [(439_u64, 0.0), (907, 0.0625)] {
        let mut live = LiveRender::new(&score, &perf, start..end, 0, &patch, 0.0).unwrap();
        let offset = (2.0 * RATE as f64 * start).round() as usize;
        let n = live.frame_count();
        let (mut left, mut right) = (vec![0.0; n], vec![0.0; n]);
        let mut rng = seed;
        let mut draw = || {
            rng = rng.wrapping_mul(6364136223846793005).wrapping_add(1);
            (rng >> 32) as usize
        };
        let mut at = 0;
        while at < n {
            let next = (at + 1 + draw() % 257).min(n);
            assert_eq!(
                live.fill(at, &mut left[at..next], &mut right[at..next]),
                next - at
            );
            at = next;
        }
        let edge = if offset == 0 { 0 } else { 160 };
        for i in edge..n - edge {
            assert_eq!(
                (left[i], right[i]),
                (l[offset + i], r[offset + i]),
                "seed {seed}, frame {i}"
            );
        }
        let (mut x, mut y) = ([0.0; 256], [0.0; 256]);
        for at in [0, 11025 - offset - 3, 11025 - offset, draw() % (n - 256), 0] {
            if at != 0 {
                live.seek(at).unwrap();
            }
            assert_eq!(live.fill(at, &mut x, &mut y), 256);
            assert_eq!(x, left[at..at + 256], "seed {seed}, frame {at}");
            assert_eq!(y, right[at..at + 256], "seed {seed}, frame {at}");
        }
    }
}

#[test]
fn dry_final_insert_preserves_envelopes_pan_tails_and_reopening() {
    let text = source("drive4x", 6)
        .replace(r#"("mix", 1)"#, r#"("mix", 0)"#)
        .replace("1/1 a6 mf;", "1/4 a6 mf; 1/4 [d5, f]; 1/4 ~;")
        .replace(
            "modules =",
            r#"lanes = [("main.pan", [(0, -1), (1/2, 1)]),
                        ("main.level", [(0, 0.5), (1/2, 1)])], modules ="#,
        );
    for fx in [None, Some(0.0), Some(0.5)] {
        let text = if let Some(mix) = fx {
            text.replace(
                r#"("src", "sine")"#,
                &format!(r#"("src", "sine"), ("room", "delay", [("mix", {mix})])"#),
            )
            .replace(
                r#""src.out", "sat.in""#,
                r#""src.out", "room.in", 1), ("tap", "room.out", "sat.in""#,
            )
        } else {
            text.clone()
        };
        let (l, r) = render(&text);
        let (dry_l, dry_r) = render(&text.replace("drive4x", "drive"));
        assert!(l == dry_l && r == dry_r, "offline dry mismatch {fx:?}");
        if fx == Some(0.5) {
            let wet = text.replace(r#"("mix", 0)"#, r#"("mix", 1)"#);
            let (wet_l, wet_r) = render(&wet);
            let (score, perf, patch) = compile(&wet);
            let mut live = LiveRender::new(&score, &perf, 0.0..1.0, 0, &patch, 0.0).unwrap();
            let start = 3 * RATE / 2 + 256;
            let (mut x, mut y) = ([0.0; 512], [0.0; 512]);
            live.seek(start).unwrap();
            assert_eq!(live.fill(start, &mut x, &mut y), x.len());
            assert_eq!(x, wet_l[start..start + x.len()]);
            assert_eq!(y, wet_r[start..start + y.len()]);
            assert!(y.iter().any(|s| s.abs() > 0.001));
            assert!(y != r[start..start + y.len()]);
        }
        let (score, perf, patch) = compile(&text);
        let mut live = LiveRender::new(&score, &perf, 0.0..1.0, 0, &patch, 0.0).unwrap();
        let (mut a, mut b) = (vec![0.0; l.len()], vec![0.0; r.len()]);
        assert_eq!(live.fill(0, &mut a, &mut b), l.len());
        assert!(a == l && b == r, "live dry mismatch {fx:?}");
        live.controls().set("sat.mix", 1.0).unwrap();
        live.controls().set("sat.drive", 12.0).unwrap();
        live.fill(0, &mut a[..2048], &mut b[..2048]);
        assert!(a[512..2048] != l[512..2048]);
        live.controls().clear("sat.mix").unwrap();
        live.fill(2048, &mut a[2048..4096], &mut b[2048..4096]);
        assert_eq!(a[2304..4096], l[2304..4096]);
    }
}

#[test]
fn keyboard_drains_the_four_frame_dry_path_then_resets() {
    let (_, patch) = fixture("drive4x", 6);
    let mut patch: Json = serde_json::from_str(&patch).unwrap();
    patch["graph"]["modules"][1]["params"]["mix"] = json!(0);
    let play = |patch: &Json| {
        let mut keys = KeyboardRender::new(&patch.to_string()).unwrap();
        let (mut l, mut r) = ([0.0; 1024], [0.0; 1024]);
        keys.midi(0x90, 93, 96, 0);
        keys.fill(&mut l[..512], &mut r[..512]);
        keys.midi(0x80, 93, 0, 0);
        keys.fill(&mut l[512..], &mut r[512..]);
        keys.midi(0x90, 93, 96, 0);
        keys.fill(&mut r[..32], &mut [0.0; 32]);
        keys.reset();
        keys.midi(0x90, 93, 96, 0);
        keys.fill(&mut r, &mut [0.0; 1024]);
        assert_eq!(r[..512], l[..512]);
        l
    };
    let delayed = play(&patch);
    patch["graph"]["modules"][1]["kind"] = json!("drive");
    let dry = play(&patch);
    assert_eq!(delayed[..4], [0.0; 4]);
    assert_eq!(delayed[4..], dry[..1020]);
    assert!(delayed[733..737].iter().any(|x| x.abs() > 0.0));
}

#[test]
fn coherent_steady_note_spectra() {
    // Quadratic-BLEP baseline fundamental and RMS, ordered A4, A6, A7, A8.
    for (kind, fundamental, rms) in [
        ("sine", [0.099200; 4], [0.070145; 4]),
        (
            "wavetable",
            [0.094240; 4],
            [0.073072, 0.070786, 0.067688, 0.066638],
        ),
        (
            "saw",
            [0.063132, 0.062823, 0.061840, 0.058033],
            [0.056473, 0.054075, 0.050881, 0.044511],
        ),
        (
            "square",
            [0.126264, 0.125645, 0.123680, 0.116065],
            [0.098272, 0.095434, 0.091512, 0.083116],
        ),
        (
            "triangle",
            [0.080382, 0.079988, 0.078737, 0.073889],
            [0.057251, 0.056925, 0.055936, 0.052322],
        ),
        ("drive", [0.125482; 4], [0.095144; 4]),
    ] {
        for (i, octave) in [4, 6, 7, 8].into_iter().enumerate() {
            let result = measure(kind, octave);
            let ceiling = match kind {
                "sine" => -135.0,
                "wavetable" => -85.0,
                "drive" => [-100.0, -37.0, -24.0, -13.0][i],
                _ => -60.0,
            };
            assert!(result.alias_db < ceiling, "{kind} A{octave} alias");
            let floor = match (kind, octave) {
                ("square", 8) => 0.88,
                ("square", 7) => 0.97,
                _ => 0.99,
            };
            assert!(
                (floor..1.01).contains(&(result.fundamental / fundamental[i])),
                "{kind} A{octave} fundamental"
            );
            assert!(
                ([0.98, 0.97, 0.95, 0.88][i]..1.02).contains(&(result.rms / rms[i])),
                "{kind} A{octave} RMS"
            );
        }
    }
}

fn peak_step(samples: &[f32]) -> f32 {
    samples
        .windows(2)
        .map(|w| (w[1] - w[0]).abs())
        .fold(0.0, f32::max)
}

#[test]
fn stealing_a_loud_key_at_its_peak() {
    let (_, patch) = fixture("sine", 4);
    let mut keys = KeyboardRender::new(&patch).unwrap();
    keys.midi(0x90, 69, 127, 0);
    for note in 24..55 {
        keys.midi(0x91, note, 1, 0);
    }
    let mut left = [0.0; 4436 + 512];
    let mut right = left;
    keys.fill(&mut left[..4436], &mut right[..4436]);
    keys.midi(0x91, 55, 1, 0);
    keys.fill(&mut left[4436..], &mut right[4436..]);
    let before = peak_step(&left[4096..4436]);
    let at = (left[4436] - left[4435]).abs();
    let after = peak_step(&left[4435..]);
    println!("Steal: prior {before:.6}, at {at:.6}, peak {after:.6}");
    assert!(before > 0.015 && left[4435].abs() > 0.24);
    assert!(at < 0.0001 && after < before);
    assert!(left[4500..].iter().all(|x| x.abs() < 0.001));
    assert_eq!(left, right);
}

#[test]
fn stolen_voice_follows_its_original_channel_until_reset_or_all_sound_off() {
    let (_, patch) = fixture("sine", 4);
    let mut keys = KeyboardRender::new(&patch).unwrap();
    for reset in [false, true] {
        keys.midi(0x90, 69, 127, 0);
        for note in 24..55 {
            keys.midi(0x91, note, 1, 0);
        }
        let (mut l, mut r) = ([0.0; 226], [0.0; 226]);
        keys.fill(&mut l, &mut r);
        keys.midi(0x91, 55, 1, 0);
        keys.midi(0xb1, 120, 0, 0);
        keys.fill(&mut l[..12], &mut r[..12]);
        assert!(l[..12].iter().all(|x| x.abs() > 0.2));
        if reset {
            keys.reset();
        } else {
            keys.midi(0xb0, 120, 0, 0);
        }
        keys.fill(&mut l, &mut r);
        assert_eq!((l, r), ([0.0; 226], [0.0; 226]));
    }
}

#[test]
fn seeded_steal_bursts_are_block_independent() {
    for (kind, seed) in [("saw", 0xa412_u64), ("square", 0x5649), ("drive4x", 0x4444)] {
        let (_, patch) = fixture(kind, 4);
        let mut keys = KeyboardRender::new(&patch).unwrap();
        let mut replay = KeyboardRender::new(&patch).unwrap();
        let mut rng = seed;
        let mut draw = || {
            rng = rng.wrapping_mul(6364136223846793005).wrapping_add(1);
            (rng >> 32) as u32
        };
        for burst in 0..128 {
            if kind == "drive4x" && burst % 7 == 0 {
                let amount = f64::from(1 + draw() % 20);
                let mix = f64::from(draw() % 101) / 100.0;
                for keyboard in [&keys, &replay] {
                    keyboard.controls().set("sat.drive", amount).unwrap();
                    keyboard.controls().set("sat.mix", mix).unwrap();
                }
            }
            let count = if burst % 19 == 0 { 65 } else { 1 + draw() % 5 };
            for _ in 0..count {
                let channel = (draw() % 16) as u8;
                let note = (draw() % 128) as u8;
                let velocity = (1 + draw() % 76) as u8;
                for render in [&mut keys, &mut replay] {
                    assert!(render.midi(0x90 | channel, note, velocity, 0));
                }
            }
            let n = 1 + (draw() % 89) as usize;
            let (mut l, mut r) = ([0.0; 89], [0.0; 89]);
            let (mut a, mut b) = (l, r);
            assert_eq!(keys.fill(&mut l[..n], &mut r[..n]), n);
            for (x, y) in a[..n].chunks_mut(7).zip(b[..n].chunks_mut(7)) {
                assert_eq!(replay.fill(x, y), x.len());
            }
            assert_eq!((l, r), (a, b), "seed {seed} burst {burst}");
            assert!(l.iter().chain(&r).all(|x| x.abs() <= 1.0));
        }
    }
}

#[test]
#[ignore = "machine-dependent render timings, not a deadline assertion"]
fn measure_keyboard_render_cost() {
    for kind in ["sine", "saw", "square", "wavetable", "drive", "drive4x"] {
        let (_, patch) = fixture(kind, 4);
        let mut keys = KeyboardRender::new(&patch).unwrap();
        for note in 60..92 {
            keys.midi(0x90, note, 40, 0);
        }
        let (mut l, mut r) = ([0.0; 128], [0.0; 128]);
        let mut times = [0.0; 512];
        for (i, time) in times.iter_mut().enumerate() {
            let start = Instant::now();
            keys.midi(0x90, 60 + (i % 32) as u8, 40, 0);
            keys.fill(&mut l, &mut r);
            black_box((&l, &r));
            *time = start.elapsed().as_secs_f64() * 1e6;
        }
        times.sort_by(f64::total_cmp);
        println!(
            "{kind} 32 voices, 128 frames, one steal/block: median {:.1} µs, p99 {:.1} µs",
            times[256], times[506]
        );
    }
}
