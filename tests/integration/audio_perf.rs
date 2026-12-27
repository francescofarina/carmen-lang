//! Manual release benchmark. Keep machine-dependent timings out of CI assertions.
use carmen_lang::audio::{AudioRender, SAMPLE_RATE};
use carmen_lang::audio_import::import_audio_samples;
use carmen_lang::interpreter::Value;
use carmen_lang::performance::Performance;
use std::hash::{DefaultHasher, Hash, Hasher};
use std::hint::black_box;
use std::time::Instant;

fn measure(label: &str, mut run: impl FnMut()) {
    run();
    let mut times = [0.0; 5];
    for ms in &mut times {
        let start = Instant::now();
        run();
        *ms = start.elapsed().as_secs_f64() * 1000.0;
    }
    times.sort_by(f64::total_cmp);
    println!("{label}: median {:.3} ms (min {:.3})", times[2], times[0]);
}

#[test]
#[ignore = "run in release mode with --ignored --nocapture"]
fn benchmark_native_audio() {
    let rate = SAMPLE_RATE as usize;
    let samples: Vec<f32> = (0..60 * rate)
        .map(|i| {
            let t = (i % rate) as f64 / rate as f64;
            let phase = std::f64::consts::TAU * t;
            let wave = (phase * 130.813).sin() + (phase * 329.628).sin() + (phase * 392.0).sin();
            (0.25 * wave * (80.0 * t).min(1.0) * (-3.0 * t).exp()) as f32
        })
        .collect();
    for len in [rate / 2, 10 * rate, 60 * rate] {
        let mut draft = None;
        measure(&format!("import {len} mono samples"), || {
            draft = Some(
                import_audio_samples(black_box(&samples[..len]), SAMPLE_RATE, "Take", None, None)
                    .unwrap(),
            );
        });
        let mut hash = DefaultHasher::new();
        let draft = draft.unwrap();
        draft.source.hash(&mut hash);
        draft.warnings.hash(&mut hash);
        println!("  draft + warnings: {:016x}", hash.finish());
    }

    for (label, part) in [
        ("sine", "@harmonics [1]; 4/1 a4;"),
        ("piano", "4/1 (c3, g3, c4, e4, g4, c5);"),
        (
            "morph + expression",
            "@harmonics [1, 0.9, 0.8, 0.7, 0.6, 0.5, 0.4, 0.3, 0.2, 0.1];
             @synth (12, 100, 0.85, 140, [0.2, 1, 0.3], 0);
             4/1 (c3, g3, c4, e4, g4, c5) fp;",
        ),
    ] {
        let source =
            format!("score {{ @tempo 120; timeline {{ part \"Piano\" {{ {part} }}; }}; }};");
        let Value::Score(score) = carmen_lang::run(&source).unwrap() else {
            panic!("expected a score");
        };
        let perf = Performance::from_score(&score).unwrap();
        let render = AudioRender::new(&score, &perf, 0.0..4.0, |_| true).unwrap();
        assert_eq!(render.frame_count(), 8 * rate);
        let mut left = [0.0; 8192];
        let mut right = [0.0; 8192];
        measure(&format!("additive {label}, 8 s"), || {
            for pos in (0..render.frame_count()).step_by(left.len()) {
                render.fill(pos, &mut left, &mut right);
                black_box((&left, &right));
            }
        });
    }
}
