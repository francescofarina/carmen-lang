use carmen_lang::audio::{AudioRender, AudioRenderOptions, LiveRender, RenderEnd, SAMPLE_RATE};
use carmen_lang::audition::{render_source_window, SourceRender};
use carmen_lang::core::Score;
use carmen_lang::interpreter::Value;
use carmen_lang::performance::Performance;
use std::ops::Range;

const RATE: usize = SAMPLE_RATE as usize;
const DELAY: &str = r#"let voice = spectra(harmonics=[1], attack=5, decay=0, sustain=1, release=5,
    modules=[("body","spectra"),("echo","delay",[("time",500),("feedback",0),("mix",1)]),("main","output")],
    connections=[("a","body.out","echo.in",1), ("b","echo.out","main.in",1)]);"#;

fn score(source: &str) -> Score {
    let Value::Score(score) = carmen_lang::run_with_source_trace(source).unwrap() else {
        panic!("expected a score")
    };
    score
}

fn pull(render: &AudioRender, at: usize, frames: usize) -> Vec<f32> {
    let (mut left, mut right) = (vec![0.0; frames], vec![0.0; frames]);
    assert_eq!(render.try_fill(at, &mut left, &mut right).unwrap(), frames);
    left
}

fn peak(samples: &[f32]) -> f32 {
    samples.iter().fold(0.0f32, |peak, s| peak.max(s.abs()))
}

fn delivery(source: &str, range: Range<f64>) -> AudioRender {
    let score = score(source);
    let perf = Performance::for_delivery(&score).unwrap();
    AudioRender::new(&score, &perf, range, |_| true).unwrap()
}

fn echo(parameter: &str, level: usize) -> String {
    format!(
        r#"{DELAY}
        score {{ @tempo 120; timeline {{ @repeat (0, 1, 2); part "Echo" {{
            @synth voice;
            3/4 ~; 1/4 a4 f;
            (1/1 ~) |> automate("{parameter}", [(0, {level})]);
        }}; }}; }};"#
    )
}

#[test]
fn following_phrase_cannot_mute_the_earlier_pass_echo() {
    for parameter in ["gain", "main.level"] {
        let dry = delivery(&echo(parameter, 1), 0.0..3.0);
        let muted = delivery(&echo(parameter, 0), 0.0..3.0);
        let expected = pull(&dry, RATE * 2, RATE / 2);
        let first = pull(&muted, RATE * 2, RATE / 2);
        let second = pull(&muted, RATE * 4, RATE / 2);
        let changed = first.iter().zip(&expected).filter(|(x, y)| x != y).count();
        eprintln!(
            "{parameter}: {changed} first-pass samples changed; peak {:.6} -> {:.6}",
            peak(&expected),
            peak(&first)
        );
        assert!(peak(&expected) > 0.10);
        assert_eq!(changed, 0);
        assert_eq!(peak(&second), 0.0);
        let excerpt = delivery(&echo(parameter, 0), 1.0..1.5);
        assert_eq!(pull(&excerpt, 160, 2048), expected[160..2208]);
    }
}

#[test]
fn audible_tail_follows_the_delivery_clock_during_ring_out_and_live_seeks() {
    let source = echo("main.level", 0);
    let sc = score(&source);
    let perf = Performance::for_delivery(&sc).unwrap();
    let render = AudioRender::with_end(
        &sc,
        &perf,
        0.0..1.0,
        |_| true,
        None,
        &AudioRenderOptions::default(),
        RenderEnd::RingOut { frames: RATE / 2 },
    )
    .unwrap();
    let expected = pull(&render, RATE * 2, RATE / 2);
    assert!(peak(&expected) > 0.10);
    let data: serde_json::Value =
        serde_json::from_str(&carmen_lang::spectra::inspect_json(&source, &sc, 0).unwrap())
            .unwrap();
    let patch = data["patch"].to_string();
    let mut live = LiveRender::new(&sc, &perf, 0.0..3.0, 0, &patch, 0.0).unwrap();
    for at in [RATE * 2 + 525, RATE * 4 + 525, RATE * 2 + 525] {
        live.seek(at).unwrap();
        let (mut left, mut right) = ([0.0; 512], [0.0; 512]);
        assert_eq!(live.fill(at, &mut left, &mut right), left.len());
        if at < RATE * 3 {
            assert_eq!(left, expected[525..1037]);
        } else {
            assert_eq!(peak(&left), 0.0);
        }
    }
    let written = Performance::from_score(&sc).unwrap();
    let reading = AudioRender::new(&sc, &written, 0.0..2.0, |_| true).unwrap();
    assert_eq!(peak(&pull(&reading, RATE * 2, RATE / 2)), 0.0);
}

#[test]
fn alternate_ending_skips_the_muted_first_ending_after_a_tempo_change() {
    let source = format!(
        r#"{DELAY}
        score {{ @tempo 120; timeline {{
            @repeat (0, 2, 2); @volta (1, 2, 3);
            @tempo (60, 1/1); @tempo (120, 2/1);
            part "Echo" {{
                @synth voice;
                3/4 ~; 1/4 a4 f;
                (1/1 ~) |> automate("gain", [(0, 0)]);
                1/1 ~;
            }};
        }}; }};"#
    );
    let full = delivery(&source, 0.0..4.0);
    assert_eq!(full.frame_count(), RATE * 10);
    assert_eq!(peak(&pull(&full, RATE * 2, RATE / 2)), 0.0);
    let ending = pull(&full, RATE * 8, RATE / 2);
    assert!(peak(&ending) > 0.10);
    let selected = delivery(&source, 3.0..3.5);
    assert_eq!(pull(&selected, 160, 2048), ending[160..2208]);
}

#[test]
fn silent_repeats_before_an_extracted_player_do_not_shift_its_phrase_lane() {
    let source = format!(
        r#"{DELAY} score {{ @tempo 120;
            movement "Prelude" {{ timeline {{ @repeat (0, 1, 3);
                part "Rest" {{ 1/1 ~; }};
            }}; }};
            movement "Answer" {{ timeline {{ @repeat (0, 1, 2);
                part "Echo" {{
                    @synth voice; 3/4 ~; 1/4 a4 f;
                    (1/1 ~) |> automate("main.level", [(0, 0)]);
                }};
            }}; }};
        }};"#
    );
    let whole = delivery(&source, 0.0..6.0);
    let player = score(&source).player_part(2, 1).unwrap();
    let perf = Performance::for_delivery(&player).unwrap();
    let stem = AudioRender::new(&player, &perf, 0.0..3.0, |_| true).unwrap();
    let early = pull(&whole, 8 * RATE, RATE / 2);
    assert!(peak(&early) > 0.07);
    assert_eq!(early, pull(&stem, 2 * RATE, RATE / 2));
    assert_eq!(peak(&pull(&whole, 10 * RATE, RATE / 2)), 0.0);
    assert_eq!(peak(&pull(&stem, 4 * RATE, RATE / 2)), 0.0);
}

#[test]
fn seeded_echo_windows_match_explicitly_written_passes() {
    let mut seed = 0x73f2_b511_f64b_8c41u64;
    let mut draw = || {
        seed = seed.wrapping_mul(6364136223846793005).wrapping_add(1);
        (seed >> 32) as usize
    };
    for trial in 0..8 {
        let plays = 2 + draw() % 7;
        let tempo = [80, 120, 160, 240][draw() % 4];
        let control = ["gain", "main.level"][draw() % 2];
        let bar = 240 * RATE / tempo;
        let phrase = format!(r#"[3/4 ~, 1/4 a4 f] |> automate("{control}", [(0, 0.35), (1, 1)]);"#);
        let make = |signs: &str, count: usize| {
            let music = phrase.repeat(count);
            format!(
                r#"{DELAY} score {{ @tempo {tempo}; timeline {{ {signs} part {{
                    @synth voice; 1/1 ~; {music}
                    (1/1 ~) |> automate("{control}", [(0, 0)]);
                }}; }}; }};"#
            )
        };
        let source = make(&format!("@repeat (1, 2, {plays});"), 1);
        let end = (plays + 2) as f64;
        let repeated = delivery(&source, 0.0..end);
        let explicit = delivery(&make("", plays), 0.0..end);
        for pass in [plays - 1, 1, 1 + draw() % (plays - 1)] {
            let start = (pass + 1) * bar + RATE / 2 - bar.min(RATE) / 8;
            let at = start + draw() % 512;
            let a = pull(&repeated, at, 2048);
            let b = pull(&explicit, at, 2048);
            assert!(peak(&b) > 0.01);
            let delta = a
                .iter()
                .zip(&b)
                .map(|(x, y)| (x - y).abs())
                .fold(0.0, f32::max);
            assert!(delta < 1e-7, "trial {trial}, pass {pass}, delta {delta}");
        }
    }
}

fn chord(module: &str) -> String {
    format!(
        r#"let voice = spectra(harmonics=[1], attack=5, sustain=1, decay=0, release=5,
            modules=[("body","{module}"),("main","output")],
            connections=[("a","body.out","main.in",1)]);
        score {{ @tempo 120; timeline {{ part {{
            @synth voice; repeat(1/1 (c4, e, g, b) tie, 24); 1/1 (c4, e, g, b);
        }}; }}; }};"#
    )
}

#[test]
fn stateless_chord_at_48_seconds_does_not_pay_for_skipped_frames() {
    let source = chord("spectra");
    let sc = score(&source);
    let perf = Performance::from_score(&sc).unwrap();
    assert_eq!(perf.tracks[0].notes.len(), 4);
    let full = AudioRender::new(&sc, &perf, 0.0..25.0, |_| true).unwrap();
    let expected = pull(&full, 48 * RATE + 160, 2048);
    assert!(peak(&expected) > 0.01);
    let fresh = AudioRender::new(&sc, &perf, 24.0..25.0, |_| true).unwrap();
    assert_eq!(pull(&fresh, 160, 2048), expected);
    let bypassed = source
        .replace(
            r#"("main","output")"#,
            r#"("echo","delay",[("mix",0)]), ("main","output")"#,
        )
        .replace(
            r#""body.out","main.in",1)"#,
            r#""body.out","echo.in",1),("b","echo.out","main.in",1)"#,
        );
    let bypassed = delivery(&bypassed, 24.0..25.0);
    assert_eq!(pull(&bypassed, 160, 2048), expected);
    let SourceRender::Audio { wav, .. } = render_source_window(&source, 48.0, 2.0).unwrap() else {
        panic!("expected an audio window")
    };
    let browser: Vec<f32> = hound::WavReader::new(wav.as_slice())
        .unwrap()
        .into_samples::<f32>()
        .step_by(2)
        .skip(160)
        .take(2048)
        .collect::<Result<_, _>>()
        .unwrap();
    assert_eq!(browser, expected);
    let wet = AudioRenderOptions {
        reverb_wet: 0.16,
        reverb_room: 0.54,
        ..Default::default()
    };
    let room = AudioRender::with_options(&sc, &perf, 24.0..25.0, |_| true, None, &wet).unwrap();
    assert_ne!(pull(&room, 160, 2048), expected);
}

#[test]
fn a_real_chase_and_the_total_room_preroll_still_have_work_limits() {
    let source = chord("sine");
    let sc = score(&source);
    let perf = Performance::from_score(&sc).unwrap();
    let full = AudioRender::new(&sc, &perf, 0.0..25.0, |_| true).unwrap();
    let (mut left, mut right) = ([0.0; 256], [0.0; 256]);
    assert!(full.try_fill(48 * RATE, &mut left, &mut right).is_err());
    let error = AudioRender::new(&sc, &perf, 24.0..25.0, |_| true)
        .err()
        .unwrap();
    assert!(error.to_string().contains("history"));
    assert!(render_source_window(&source, 48.0, 2.0).is_err());

    let source = chord("spectra");
    let mut sc = score(&source);
    let parts = &mut sc.timeline.as_mut().unwrap().parts;
    parts.resize(23, parts[0].clone());
    let perf = Performance::from_score(&sc).unwrap();
    let wet = AudioRenderOptions {
        reverb_wet: 0.16,
        ..Default::default()
    };
    let prepare =
        |count| AudioRender::with_options(&sc, &perf, 24.0..25.0, |i| i < count, None, &wet);
    assert!(prepare(22).is_ok());
    assert!(prepare(23).err().unwrap().to_string().contains("history"));
    assert!(AudioRender::new(&sc, &perf, 24.0..25.0, |_| true).is_ok());
}
