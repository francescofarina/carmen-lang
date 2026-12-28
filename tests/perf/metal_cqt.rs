//! Manual comparison of equivalent CQT frames, excluding process I/O on both sides.
use super::*;
use std::io::Write;
use std::process::{Command, Stdio};
use std::time::Instant;

#[test]
#[ignore = "compile tests/perf/metal_cqt.swift first; requires an Apple GPU"]
fn benchmark_metal_cqt() {
    let sr = 11_025.0;
    let hop = (HOP_SEC * sr).round() as usize;
    for seconds in [0.5, 10.0, 60.0] {
        let audio: Vec<f32> = (0..(sr * seconds) as usize)
            .map(|i| {
                let t = (i as f64 / sr).fract();
                let phase = std::f64::consts::TAU * t;
                let wave =
                    (phase * 130.813).sin() + (phase * 329.628).sin() + (phase * 392.0).sin();
                (0.25 * wave * (80.0 * t).min(1.0) * (-3.0 * t).exp()) as f32
            })
            .collect();
        let (cpu, center) = constant_q(&audio, sr, hop, None).unwrap();
        let mut times = [0.0; 5];
        for ms in &mut times {
            let start = Instant::now();
            std::hint::black_box(constant_q(&audio, sr, hop, None).unwrap());
            *ms = start.elapsed().as_secs_f64() * 1000.0;
        }
        times.sort_by(f64::total_cmp);
        eprintln!("{seconds} s: CPU median {:.3} ms", times[2]);

        let mut child = Command::new("target/audio-perf/metal_cqt")
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .spawn()
            .unwrap();
        let bytes: Vec<u8> = audio.iter().flat_map(|x| x.to_ne_bytes()).collect();
        child.stdin.take().unwrap().write_all(&bytes).unwrap();
        let output = child.wait_with_output().unwrap();
        assert!(output.status.success());
        assert_eq!(output.stdout.len(), cpu.len() * NUM_KEYS * 8);
        let (bins, _) = output.stdout.as_chunks::<8>();
        let (frames, _) = bins.as_chunks::<NUM_KEYS>();
        let gpu: Vec<_> = frames
            .iter()
            .map(|row| row.map(f64::from_ne_bytes))
            .collect();
        let mut max_db = 0.0f64;
        let mut max_audible = 0.0f64;
        for (&a, &b) in cpu.iter().flatten().zip(gpu.iter().flatten()) {
            assert!(b.is_finite());
            max_db = max_db.max((a - b).abs());
            if a >= -56.0 {
                max_audible = max_audible.max((a - b).abs());
            }
        }
        let notes = |frames: &[_]| {
            notes_from_frames(frames, sr, hop, center, audio.len() as f64 / sr, None).unwrap()
        };
        let expected = notes(&cpu);
        eprintln!(
            "maximum error {max_db:.6} dB ({max_audible:.6} at or above -56 dB); {} notes",
            expected.len()
        );
        assert_eq!(notes(&gpu), expected);
    }
}
