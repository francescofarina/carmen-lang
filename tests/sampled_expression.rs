use carmen_lang::audio::{AudioRender, AudioRenderOptions, WavGain, SAMPLE_RATE};
use carmen_lang::interpreter::Value;
use carmen_lang::performance::Performance;
use std::ops::Range;
use std::path::Path;

const RATE: usize = SAMPLE_RATE as usize;
const BANK: &str = concat!(
    env!("CARGO_MANIFEST_DIR"),
    "/tests/fixtures/workspace/audition-test.sf2"
);

fn source(upper: &str, lower: &str, music: &str, cc: &str) -> String {
    format!(
        r#"let upper = {upper}; let lower = {lower};
        score {{ @tempo 120; timeline {{
            part "Keys" {{ @midi_program 1; {cc} staff 1 {{ {music}; }}; }};
        }}; }};"#
    )
}

fn renderer(source: &str, range: Range<f64>) -> AudioRender {
    render_with(
        source,
        range,
        &AudioRenderOptions {
            default_soundfont: Some(Path::new(BANK)),
            ..Default::default()
        },
    )
}

fn render_with(source: &str, range: Range<f64>, options: &AudioRenderOptions) -> AudioRender {
    let Value::Score(score) = carmen_lang::run_with_source_trace(source).unwrap() else {
        panic!("expected score")
    };
    let performance = Performance::from_score(&score).unwrap();
    AudioRender::with_options(&score, &performance, range, |_| true, None, options).unwrap()
}

fn pcm(render: &AudioRender, start: usize, count: usize) -> [Vec<f32>; 2] {
    let (mut left, mut right) = (vec![0.0; count], vec![0.0; count]);
    assert_eq!(
        render.try_fill(start, &mut left, &mut right).unwrap(),
        count
    );
    [left, right]
}

fn whole(source: &str) -> [Vec<f32>; 2] {
    pcm(&renderer(source, 0.0..1.0), 0, RATE * 2)
}

fn peak(samples: &[f32]) -> f32 {
    samples.iter().fold(0.0f32, |peak, s| peak.max(s.abs()))
}

fn sum_error(mix: &[Vec<f32>; 2], a: &[Vec<f32>; 2], b: &[Vec<f32>; 2]) -> f32 {
    let mut error = 0.0f32;
    for i in 0..2 {
        assert_eq!(mix[i].len(), a[i].len());
        assert_eq!(mix[i].len(), b[i].len());
        for j in 0..mix[i].len() {
            error = error.max((mix[i][j] - (a[i][j] + b[i][j])).abs());
        }
    }
    error
}

#[test]
fn a_voice_hairpin_must_not_change_the_other_sampled_line() {
    let render = |music| whole(&source("1/1 a5 mf", "1/1 d4 mf", music, ""));
    let mix = render(r#"(upper |> hairpin("diminuendo"), lower)"#);
    let upper = render(r#"upper |> hairpin("diminuendo")"#);
    let lower = render("lower");
    let plain = render("upper");
    let error = sum_error(&mix, &upper, &lower);
    eprintln!(
        "other voice peak {:.7}, maximum contamination {error:.7}",
        peak(&lower[0])
    );
    assert!(peak(&lower[0]) > 0.01);
    assert!(peak(&upper[0][RATE..]) < peak(&plain[0][RATE..]) * 0.8);
    assert!(error < 2e-7, "unrelated sampled line changed by {error}");
}

#[test]
fn authored_cc11_mute_survives_generated_expression_and_note_off() {
    let src = source(
        "1/2 a5 mf",
        "1/1 d4 mf",
        r#"([upper |> hairpin("diminuendo"), 1/2 ~], lower)"#,
        r#"@midi_event (1/8, "cc", 11, 0);"#,
    );
    let samples = whole(&src);
    assert!(peak(&samples[0][..RATE / 8]) > 0.01);
    assert_eq!(peak(&samples[0][RATE / 3..]), 0.0);
}

#[test]
fn a_reused_lane_retunes_without_losing_an_authored_controller_or_program() {
    let render = |opening: &str| {
        let cc = r#"@midi_event (0,"cc",11,88); @midi_event (3/8,"program",2);"#;
        let music = format!("[{opening}, 3/8 ~, 1/4 tune(a4,35) fp, 1/4 d4 mf]");
        whole(&source("1/1 a4", "1/1 d4", &music, cc))
    };
    let expected = render("1/8 ~");
    let reused = render("1/8 tune(a4,-21) fp");
    assert!(peak(&reused[0][..RATE / 4]) > 0.001);
    assert!(peak(&reused[0][RATE..]) > 0.001);
    for i in 0..2 {
        assert!(reused[i][RATE..] == expected[i][RATE..]);
    }
}

#[test]
fn sampled_room_replays_scoped_controls_and_chorus() {
    let bank = std::env::var_os("CARMEN_SAMPLED_EXPRESSION_BANK").unwrap_or_else(|| BANK.into());
    let dry = AudioRenderOptions {
        default_soundfont: Some(Path::new(&bank)),
        stereo_width: 0.70,
        ..Default::default()
    };
    let src = |music| {
        source(
            "1/1 a4 mp",
            "1/1 d4 mf",
            music,
            r#"@midi_event (0,"cc",93,85); @midi_event (1/4,"cc",11,88);"#,
        )
    };
    let play = |music| pcm(&render_with(&src(music), 0.0..1.0, &dry), 0, 2 * RATE);
    let both = r#"(upper |> hairpin("crescendo"), lower)"#;
    let mix = play(both);
    let a = play(r#"upper |> hairpin("crescendo")"#);
    let b = play("lower");
    let delta = sum_error(&mix, &a, &b);
    assert!(delta < 2e-7 && peak(&b[0]) > 0.0001);
    let wet = AudioRenderOptions {
        reverb_wet: 0.16,
        reverb_room: 0.54,
        enable_sf_effects: true,
        ..dry
    };
    let full = render_with(&src(both), 0.0..1.0, &wet);
    let clip = render_with(&src(both), 0.5..0.875, &wet);
    let all = pcm(&full, 0, 2 * RATE);
    let passage = pcm(&clip, 0, clip.frame_count());
    assert!(passage == pcm(&clip, 0, clip.frame_count()));
    for i in 0..2 {
        let inside = 160..clip.frame_count() - 160;
        assert!(all[i][RATE + inside.start..RATE + inside.end] == passage[i][inside]);
    }
    eprintln!("sampled room: dry isolation error {delta:.9}; wet passage exact");
}

#[test]
fn a_shared_crescendo_matches_the_sum_and_can_exceed_the_old_cc11_ceiling() {
    let render = |music, cc| whole(&source("1/1 a5 p", "1/1 d4 p", music, cc));
    let cc = r#"@midi_event (0, "cc", 11, 120);"#;
    let together = render(r#"(upper, lower) |> hairpin("crescendo")"#, cc);
    let upper = render(r#"upper |> hairpin("crescendo")"#, cc);
    let lower = render(r#"lower |> hairpin("crescendo")"#, cc);
    let plain = render("lower", cc);
    assert!(sum_error(&together, &upper, &lower) < 2e-7);
    assert!(peak(&lower[0][RATE * 3 / 2..]) > peak(&plain[0][RATE * 3 / 2..]) * 1.85);
    let half = render(
        r#"(upper, lower) |> hairpin("crescendo")"#,
        r#"@midi_event (0, "cc", 11, 60);"#,
    );
    let ratio = peak(&half[0]) / peak(&together[0]);
    assert!((ratio - 0.25).abs() < 0.001, "squared expression: {ratio}");
}

#[test]
fn pedal_holds_the_last_level_while_another_attack_takes_its_own_contour() {
    let cc = r#"@midi_event (1/8,"cc",64,127); @midi_event (7/8,"cc",64,0);
        @midi_event (1/4,"cc",11,86); @midi_event (3/8,"program",2);
        @midi_event (5/8,"bend",1100); @midi_event (3/4,"cc",43,80);"#;
    let render = |music| {
        whole(&source(
            "[1/4 a4 fp, 3/4 ~]",
            "[1/2 ~, 1/4 a4 fp, 1/4 ~]",
            music,
            cc,
        ))
    };
    let first = render("upper");
    let second = render("lower");
    let both = render("(upper, lower)");
    assert!(sum_error(&both, &first, &second) < 2e-7);
    let held = peak(&first[0][RATE / 2..RATE]);
    let attack = peak(&first[0][..RATE / 8]);
    assert!(held > 0.001 && held < attack * 0.25, "{held}/{attack}");
    let src = source(
        "[1/4 a4 fp, 3/4 ~]",
        "[1/2 ~, 1/4 a4 fp, 1/4 ~]",
        "(upper, lower)",
        cc,
    );
    assert_range(&src, &both, 30_771, 38_113);
}

fn assert_range(source: &str, reference: &[Vec<f32>; 2], start: usize, count: usize) {
    let whole = (RATE * 2) as f64;
    let clip = renderer(source, start as f64 / whole..(start + count) as f64 / whole);
    for at in [160, count / 2, 359, count - 700] {
        let samples = pcm(&clip, at, 500);
        for channel in 0..2 {
            let expected = &reference[channel][start + at..start + at + 500];
            let delta = samples[channel]
                .iter()
                .zip(expected)
                .map(|(a, b)| (a - b).abs())
                .fold(0f32, f32::max);
            assert!(
                delta < 2e-7,
                "channel {channel}, {start}+{at}, error {delta}"
            );
        }
    }
}

#[test]
fn seeded_controller_changes_seek_and_reuse_after_many_independent_attacks() {
    let mut rng = 0xfab4_136c_32ad_beefu64;
    let mut draw = || {
        rng = rng.wrapping_mul(6364136223846793005).wrapping_add(1);
        (rng >> 32) as usize
    };
    for seed in 0..4 {
        let mut cc = String::new();
        for beat in 0..12 {
            let at = beat * 8 + 1;
            let level = 50 + draw() % 78;
            let bend = draw() as i32 % 1600;
            let program = 1 + draw() % 2;
            cc.push_str(&format!(
                r#" @midi_event ({at}/32,"cc",11,{level});
                @midi_event ({at}/32,"bend",{bend});
                @midi_event ({at}/32,"program",{program});
                @midi_event ({}/32,"cc",64,127);
                @midi_event ({}/32,"cc",64,0);"#,
                at + 1,
                at + 5
            ));
        }
        cc.push_str(r#" @midi_event (5/4,"cc",121,0);"#);
        let src = source(
            "repeat(1/32 [a4, c5, d, a4] fp, 24)",
            "repeat(1/4 [d3, f, a, f] mp, 3)",
            "(upper, lower)",
            &cc,
        );
        let full = renderer(&src, 0.0..3.0);
        let audio = pcm(&full, 0, 6 * RATE);
        assert!(peak(&audio[0]) > 0.001, "seed {seed}");
        let start = 3 * RATE + draw() % RATE;
        assert_range(&src, &audio, start, RATE);
        let mut first = Vec::new();
        let mut again = Vec::new();
        full.write_wav_with_gain(&mut first, WavGain::SafePeak)
            .unwrap();
        full.write_wav_with_gain(&mut again, WavGain::SafePeak)
            .unwrap();
        assert!(first == again, "seed {seed}");
    }
}
