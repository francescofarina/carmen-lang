use carmen_lang::audio::{
    AudioRender, AudioRenderOptions, LiveRender, RenderEnd, MAX_RING_OUT_FRAMES, SAMPLE_RATE,
};
use carmen_lang::core::Score;
use carmen_lang::interpreter::Value;
use carmen_lang::performance::Performance;
use std::ops::Range;
use std::path::Path;

const RATE: usize = SAMPLE_RATE as usize;
const BANK: &str = concat!(
    env!("CARGO_MANIFEST_DIR"),
    "/tests/fixtures/workspace/audition-test.sf2"
);
const PURE: &str = "spectra(harmonics=[1], attack=5, decay=100, sustain=1, release=5)";

fn score(source: &str) -> (Score, Performance) {
    let Value::Score(score) = carmen_lang::run_with_source_trace(source).unwrap() else {
        panic!("Expected score")
    };
    let performance = Performance::from_score(&score).unwrap();
    (score, performance)
}

fn solo(body: &str) -> String {
    format!(r#"score {{ @tempo 120; timeline {{ part "Piano" {{ {body} }}; }}; }};"#)
}

fn patch(effect: &str) -> String {
    format!(
        r#"spectra(harmonics=[1], attack=5, decay=100, sustain=1, release=5,
        modules=[("osc","sine"), ("fx",{effect}), ("main","output")],
        connections=[("a","osc.out","fx.in",1), ("b","fx.out","main.in",1)])"#
    )
}

fn render(source: &str, range: Range<f64>, options: &AudioRenderOptions) -> AudioRender {
    let (score, perf) = score(source);
    AudioRender::with_options(&score, &perf, range, |_| true, None, options).unwrap()
}

fn block(render: &AudioRender, start: usize, frames: usize) -> [Vec<f32>; 2] {
    let (mut l, mut r) = (vec![0.; frames], vec![0.; frames]);
    assert_eq!(render.fill(start, &mut l, &mut r), frames);
    [l, r]
}

fn assert_passage(source: &str, options: &AudioRenderOptions, range: Range<f64>) {
    let (score, perf) = score(source);
    let full = AudioRender::with_options(
        &score,
        &perf,
        0.0..perf.length.to_f64(),
        |_| true,
        None,
        options,
    )
    .unwrap();
    let first = (range.start * (2 * RATE) as f64).round() as usize;
    let clip = AudioRender::with_options(&score, &perf, range, |_| true, None, options).unwrap();
    let all = block(&full, 0, full.frame_count());
    let excerpt = block(&clip, 0, clip.frame_count());
    let inside = 160..clip.frame_count() - 160;
    for (channel, long) in excerpt.iter().zip(&all) {
        let expected = &long[first + inside.start..first + inside.end];
        let actual = &channel[inside.clone()];
        assert!(expected.iter().any(|x| x.abs() > 1e-5), "silent reference");
        let mismatch = actual.iter().zip(expected).position(|(a, b)| a != b);
        assert_eq!(mismatch, None, "passage at frame {first}: {source}");
    }
    for at in [257, 0, 1073, 51] {
        let chunk = block(&clip, at, 211);
        for (a, b) in chunk.iter().zip(&excerpt) {
            assert_eq!(*a, b[at..at + 211]);
        }
    }
}

#[test]
fn pedal_is_sampled_at_key_release_and_ends_on_reattack_or_reset() {
    let dry = AudioRenderOptions::default();
    for instrument in [String::new(), format!("@synth {PURE};")] {
        let music = "1/4 a4 mf; 1/4 ~; 1/8 a4 p; 3/8 ~;";
        let reference = solo(&format!("{instrument} 1/2 a4 mf; 1/4 a4 p; 1/4 ~;"));
        let expected = block(&render(&reference, 0.0..1.0, &dry), 0, 2 * RATE);
        for down in ["0", "1/8", "1/4"] {
            for up in [64, 121] {
                let src = solo(&format!(
                    r#"{instrument} @midi_event ({down},"cc",64,127);
                    @midi_event (3/4,"cc",{up},0); {music}"#
                ));
                let actual = block(&render(&src, 0.0..1.0, &dry), 0, 2 * RATE);
                assert!(actual == expected, "down={down} up={up} {instrument}");
                assert_passage(&src, &dry, 0.375..0.875);
            }
        }
        let lifted = solo(&format!(
            r#"{instrument} @midi_event (0,"cc",64,127);
            @midi_event (1/4,"cc",64,0); {music}"#
        ));
        let actual = block(&render(&lifted, 0.0..1.0, &dry), RATE / 2, RATE / 2);
        assert!(actual.iter().flatten().all(|&x| x == 0.));
    }
}

#[test]
fn sampled_passages_replay_pedal_program_bend_and_earlier_controllers_in_order() {
    let bank = AudioRenderOptions {
        default_soundfont: Some(Path::new(BANK)),
        ..Default::default()
    };
    let source = solo(
        r#"@midi_program 1;
        @midi_event (0,"cc",7,87); @midi_event (1/16,"cc",10,40);
        @midi_event (1/8,"cc",64,127); @midi_event (3/4,"cc",64,0);
        @midi_event (1/3,"program",2); @midi_event (3/8,"bend",1200);
        @midi_event (1/2,"cc",11,93); @midi_event (2,"cc",64,127);
        @midi_event (11/4,"cc",64,0); 1/4 a4 mf; 3/4 ~; 3/4 ~; 1/4 d4; 1/1 ~;"#,
    );
    assert_passage(&source, &bank, 0.435..0.70);
    assert_passage(&source, &bank, 2.25..2.625);
    let wet = AudioRenderOptions {
        reverb_wet: 0.16,
        reverb_room: 0.54,
        enable_sf_effects: true,
        ..bank
    };
    assert_passage(&source, &wet, 0.5..0.875);
    let late = solo(
        r#"@midi_event (0,"cc",93,110); @midi_event (1,"cc",64,127);
        @midi_event (7/4,"cc",64,0); 1/1 ~; 1/4 a4 mf; 1/4 a4 p; 1/2 ~;"#,
    );
    assert_passage(&late, &wet, 1.375..1.625);
}

#[test]
fn wet_passage_reconstructs_room_even_if_all_gates_have_ended() {
    let wet = AudioRenderOptions {
        reverb_wet: 0.4,
        reverb_room: 0.6,
        ..Default::default()
    };
    let source = solo(&format!("@synth {PURE}; 1/4 a4 mf; 3/4 ~;"));
    assert_passage(&source, &wet, 0.375..0.75);
}

#[test]
fn distant_seeks_skip_silence_but_never_fake_an_over_budget_held_note() {
    let bank = AudioRenderOptions {
        default_soundfont: Some(Path::new(BANK)),
        ..Default::default()
    };
    let start = RATE * 200;
    let sparse = solo(
        r#"@midi_event (0,"cc",7,41); @midi_event (1,"program",2);
        1/4 a4; 3/4 ~; repeat(1/1 ~, 99); 1/1 d4 mf;"#,
    );
    let full = render(&sparse, 0.0..101.0, &bank);
    let clip = render(&sparse, 100.0..101.0, &bank);
    let reference = block(&clip, 512, 2048);
    assert!(reference[0].iter().any(|v| v.abs() > 0.0001));
    assert_eq!(block(&full, start + 512, 2048), reference);

    let modular = format!("@synth {};", patch(r#""delay""#));
    for (instrument, options) in [
        ("", bank),
        (modular.as_str(), AudioRenderOptions::default()),
    ] {
        let source = solo(&format!("{instrument} repeat(1/1 a4 tie, 100); 1/1 a4;"));
        let (score, perf) = score(&source);
        let prepare =
            |at| AudioRender::with_options(&score, &perf, at..101.0, |_| true, None, &options);
        assert!(prepare(100.0)
            .err()
            .unwrap()
            .to_string()
            .contains("history"));
        let whole = prepare(0.0).unwrap();
        let (mut left, mut right) = ([1.0; 128], [1.0; 128]);
        let error = whole.try_fill(start, &mut left, &mut right).unwrap_err();
        assert!(error.to_string().contains("history"));
        assert!(left.iter().chain(&right).all(|&s| s == 0.0));
        assert_eq!(whole.try_fill(0, &mut left, &mut right).unwrap(), 128);
    }
}

#[test]
fn bounded_ring_out_renders_the_last_echo_without_admitting_a_later_attack() {
    let delay = patch(r#""delay",[("time",500),("feedback",0.9),("mix",1)]"#);
    let source = solo(&format!("@synth {delay}; 1/4 a4 mf; 1/4 g5 ff;"));
    let (score, perf) = score(&source);
    let exact = AudioRender::new(&score, &perf, 0.0..0.25, |_| true).unwrap();
    assert_eq!(exact.frame_count(), RATE / 2);
    assert!(block(&exact, 0, RATE / 2)
        .iter()
        .flatten()
        .all(|x| *x == 0.));
    let with_end = |end| {
        AudioRender::with_end(
            &score,
            &perf,
            0.0..0.25,
            |_| true,
            None,
            &AudioRenderOptions::default(),
            end,
        )
    };
    for frames in [0, MAX_RING_OUT_FRAMES + 1, usize::MAX] {
        assert!(with_end(RenderEnd::RingOut { frames }).is_err());
    }
    let extra = with_end(RenderEnd::RingOut {
        frames: MAX_RING_OUT_FRAMES,
    })
    .unwrap();
    assert_eq!(extra.frame_count(), 2 * RATE);
    let expected = render(
        &source.replace("1/4 g5 ff", "3/4 ~"),
        0.0..1.0,
        &Default::default(),
    );
    let samples = block(&extra, 0, 2 * RATE);
    assert!(samples[0][RATE..].iter().any(|x| x.abs() > 0.01));
    assert!(samples == block(&expected, 0, 2 * RATE));
    let mut wav = Vec::new();
    extra.write_wav(&mut wav).unwrap();
    assert_eq!(wav.len(), 56 + extra.frame_count() * 8);

    let morph = solo("@synth spectra(harmonics=[1], target=[0,1], release=5); 1/1 a4;");
    let (sc, perf) = self::score(&morph);
    let excerpt = AudioRender::with_end(
        &sc,
        &perf,
        0.0..0.25,
        |_| true,
        None,
        &Default::default(),
        RenderEnd::RingOut { frames: RATE },
    )
    .unwrap();
    let full = AudioRender::new(&sc, &perf, 0.0..1.0, |_| true).unwrap();
    assert!(block(&excerpt, 0, RATE / 3) == block(&full, 0, RATE / 3));
    assert!(block(&excerpt, RATE / 2, RATE)
        .iter()
        .flatten()
        .all(|x| *x == 0.));
}

#[test]
fn ringing_chords_have_a_separate_bounded_pool_and_live_mix_stays_editable() {
    let music = "repeat(1/16 (c4, e, g) mf, 16);";
    let make = |effect| solo(&format!("@synth {}; {music}", patch(effect)));
    for effect in [r#""delay""#, r#""reverb""#] {
        let src = make(effect);
        let audio = render(&src, 0.0..1.0, &Default::default());
        assert!(block(&audio, 0, RATE * 2)[0].iter().any(|v| v.abs() > 0.01));
    }
    let zero = make(r#""delay",[("mix",0)]"#);
    let lane = zero.replace("modules=", r#"lanes=[("fx.mix",[(0,0),(1,0)])], modules="#);
    let dry = block(&render(&zero, 0.0..1.0, &Default::default()), 0, RATE * 2);
    assert!(dry == block(&render(&lane, 0.0..1.0, &Default::default()), 0, RATE * 2));
    let opening = lane.replace("(1,0)", "(1,1)");
    assert!(
        dry != block(
            &render(&opening, 0.0..1.0, &Default::default()),
            0,
            RATE * 2
        )
    );
    let (sc, perf) = score(&zero);
    let json: serde_json::Value =
        serde_json::from_str(&carmen_lang::spectra::inspect_json(&zero, &sc, 0).unwrap()).unwrap();
    let mut live =
        LiveRender::new(&sc, &perf, 0.0..1.0, 0, &json["patch"].to_string(), 0.0).unwrap();
    let (mut l, mut r) = (vec![0.; 2 * RATE], vec![0.; 2 * RATE]);
    assert_eq!(live.fill(0, &mut l, &mut r), RATE * 2);
    assert!(l == dry[0] && r == dry[1]);
    live.controls().set("fx.mix", 1.0).unwrap();
    assert_eq!(live.fill(0, &mut l, &mut r), RATE * 2);
    assert!(l != dry[0]);
    let dense = zero.replace("1/16", "1/64").replace("mf, 16", "mf, 32");
    assert_eq!(
        render(&dense, 0.0..0.5, &Default::default()).frame_count(),
        RATE
    );
    let wet = dense.replace(r#"("mix",0)"#, r#"("mix",1)"#);
    let (score, perf) = score(&wet);
    let error = AudioRender::new(&score, &perf, 0.0..0.5, |_| true)
        .err()
        .unwrap();
    assert!(error.to_string().contains("ringing effects"));
}

#[test]
fn metering_exposes_hidden_overloads_without_changing_protected_samples() {
    let source = solo(&format!(
        "@synth {PURE}; 1/1 (c3, e, g, b, d4, f, a, c5, e, g) ff;"
    ));
    let audio = render(&source, 0.0..1.0, &Default::default());
    let [mut l, mut r] = block(&audio, 0, 2 * RATE);
    let before = (l.clone(), r.clone());
    let (n, meter) = audio.fill_metered(0, &mut l, &mut r);
    assert_eq!(n, 2 * RATE);
    assert!(meter.peak > 1. && meter.overloads > 0);
    assert_eq!(
        meter.overloads,
        l.iter().chain(&r).filter(|x| x.abs() == 1.).count()
    );
    assert!(before == (l, r));
    println!(
        "pre-clamp peak {:.4}; {} channel overloads",
        meter.peak, meter.overloads
    );
}

#[test]
fn seeded_pedal_replay_preserves_pitch_timing_and_passage_samples() {
    let mut rng = 0x41c6_4e6d_b0ad_5979u64;
    let mut draw = || {
        rng = rng.wrapping_mul(6364136223846793005).wrapping_add(1);
        (rng >> 32) as usize
    };
    for _ in 0..12 {
        let down = draw() % 5;
        let reattack = 6 + draw() % 4;
        let up = 12 + draw() % 4;
        let cents = (draw() % 81) as i32 - 40;
        let src = solo(&format!(
            r#"@synth {PURE}; @midi_event ({down}/16,"cc",64,127);
            @midi_event ({up}/16,"cc",64,0);
            1/4 tune(a4,{cents}) mf; {}/16 ~; 1/8 tune(a4,{cents}) p; {}/16 ~;"#,
            reattack - 4,
            14 - reattack
        ));
        let expected = solo(&format!(
            "@synth {PURE}; {reattack}/16 tune(a4,{cents}) mf; {}/16 tune(a4,{cents}) p; {}/16 ~;",
            up - reattack,
            16 - up
        ));
        let dry = AudioRenderOptions::default();
        let x = block(&render(&src, 0.0..1.0, &dry), 0, 2 * RATE);
        let y = block(&render(&expected, 0.0..1.0, &dry), 0, 2 * RATE);
        assert!(x == y, "{src}");
        let seek = (250 + draw() % 250) as f64 / 1000.;
        assert_passage(&src, &dry, seek..0.95);
    }
}
