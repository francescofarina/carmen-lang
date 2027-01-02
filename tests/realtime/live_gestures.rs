use super::COUNTS;
use carmen_lang::audio::{AudioRender, KeyboardRender, LiveRender, SAMPLE_RATE};
use carmen_lang::core::Score;
use carmen_lang::interpreter::Value;
use carmen_lang::performance::Performance;
use carmen_lang::spectra::{inspect_json, preview};
use serde_json::{json, Value as Json};

const GLASS: &str = include_str!("../../examples/independent-gestures.carmen");
const RATE: usize = SAMPLE_RATE as usize;

fn score(source: &str) -> Score {
    let Value::Score(score) = carmen_lang::run_with_source_trace(source).unwrap() else {
        panic!("expected score");
    };
    score
}

fn patch(source: &str, score: &Score, track: usize) -> Json {
    let mut info: Json =
        serde_json::from_str(&inspect_json(source, score, track).unwrap()).unwrap();
    assert_eq!(info["patch"]["lanes"], json!([]));
    info["patch"].take()
}

fn prepare(score: &Score, track: usize, start: f64, patch: &Json) -> Result<LiveRender, String> {
    let perf = Performance::for_delivery(score).unwrap();
    LiveRender::new(
        score,
        &perf,
        start..perf.length.to_f64(),
        track,
        &patch.to_string(),
        0.0,
    )
}

fn fill(live: &mut LiveRender, start: usize, l: &mut [f32], r: &mut [f32]) {
    COUNTS.set(Some((0, 0)));
    let n = live.fill(start, l, r);
    let counts = COUNTS.replace(None);
    assert_eq!(counts, Some((0, 0)), "heap operation at {start}");
    assert_eq!(n, l.len());
}

// The reference is the authored score. The live player may still have a
// previous graph in its score and receive the new instrument only as JSON.
fn compare(live: &mut LiveRender, reference: &Score, track: usize, start: f64) -> Vec<f32> {
    let perf = Performance::for_delivery(reference).unwrap();
    let stem = AudioRender::new(reference, &perf, start..perf.length.to_f64(), |i| {
        i == track
    })
    .unwrap();
    let n = stem.frame_count();
    assert_eq!(n, live.frame_count());
    let (mut l, mut r) = (vec![0.0; n], vec![0.0; n]);
    assert_eq!(stem.try_fill(0, &mut l, &mut r).unwrap(), n);
    let (mut a, mut b) = ([0.0; 256], [0.0; 256]);
    let mut seed = 0x51a7_u32;
    let mut at = 0;
    while at < n {
        seed = seed.wrapping_mul(1664525).wrapping_add(1013904223);
        let size = (1 + (seed >> 24) as usize).min(n - at);
        fill(live, at, &mut a[..size], &mut b[..size]);
        assert!(
            a[..size] == l[at..at + size] && b[..size] == r[at..at + size],
            "player {track}, range {start}, block {at}"
        );
        at += size;
    }
    for at in [0, n / 8, n / 2, 7 * n / 8, n / 3, 0] {
        if at != 0 {
            live.seek(at).unwrap();
        }
        fill(live, at, &mut a, &mut b);
        assert_eq!(a, l[at..at + 256], "player {track}, seek {at}");
        assert_eq!(b, r[at..at + 256], "player {track}, seek {at}");
    }
    l
}

#[test]
fn live_players_restore_only_their_own_gestures_and_repeated_answers() {
    let original = score(GLASS);
    let shared = patch(GLASS, &original, 0);
    assert_eq!(shared, patch(GLASS, &original, 1));
    let changed = score(&GLASS.replace("(3/4, 0.9)", "(3/4, 0.25)"));
    for track in 0..2 {
        let mut live = prepare(&original, track, 0.0, &shared).unwrap();
        let before = compare(&mut live, &original, track, 0.0);
        let mut edited = prepare(&changed, track, 0.0, &shared).unwrap();
        let after = compare(&mut edited, &changed, track, 0.0);
        if track == 0 {
            assert!(before == after, "Echo changed Beam");
        } else {
            assert!(before[..RATE * 15 / 4] == after[..RATE * 15 / 4]);
            assert!(before[RATE * 4..RATE * 5] != after[RATE * 4..RATE * 5]);
            assert!(before[RATE * 6..RATE * 8] == after[RATE * 6..RATE * 8]);
            assert!(before[RATE * 9..] != after[RATE * 9..]);
        }
    }
}

#[test]
fn replacement_final_insert_rebinds_the_macro_and_restores_its_new_base() {
    let original = score(GLASS);
    let replacement = GLASS
        .replace(r#""Light", 0.5"#, r#""Light", 0.35"#)
        .replace(
            r#"("main", "output")"#,
            r#"("heat", "drive4x", [("drive", 8), ("mix", 0.85)]), ("main", "output")"#,
        )
        .replace(
            r#""tone.out", "main.in""#,
            r#""tone.out", "heat.in", 1), ("finish", "heat.out", "main.in""#,
        );
    let expected = score(&replacement);
    let edited = patch(&replacement, &expected, 1);
    let mut live = prepare(&original, 1, 1.75, &edited).unwrap();
    let actual = compare(&mut live, &expected, 1, 1.75);
    let plain = score(&replacement.replace("bloom;", "answer;"));
    let mut dry = prepare(&plain, 1, 1.75, &edited).unwrap();
    let baseline = compare(&mut dry, &plain, 1, 1.75);
    assert!(actual[160..RATE] != baseline[160..RATE]);
    assert!(actual[2 * RATE..3 * RATE] == baseline[2 * RATE..3 * RATE]);
    live.seek(RATE / 4).unwrap();
    let controls = live.controls();
    controls.set("macro.light", 0.1).unwrap();
    let (mut l, mut r) = ([0.0; 1024], [0.0; 1024]);
    fill(&mut live, RATE / 4, &mut l, &mut r);
    assert!(l[256..] != actual[RATE / 4 + 256..RATE / 4 + 1024]);
    controls.clear("macro.light").unwrap();
    fill(&mut live, RATE / 4 + 1024, &mut l, &mut r);
    assert_eq!(l[768..], actual[RATE / 4 + 1792..RATE / 4 + 2048]);
}

#[test]
fn live_repeats_and_extracted_parts_use_written_time() {
    let source = r#"let glass = spectra(harmonics = [1, 0.5],
        modules = [("body", "spectra"), ("heat", "drive4x"), ("main", "output")],
        connections = [("a", "body.out", "heat.in", 1), ("b", "heat.out", "main.in", 1)]);
        let rise = [1/4 ~, 3/4 d4] |> automate("heat.mix", [(0, 0), (1, 1)]);
        score { @tempo 120; @time_signature 4/4;
            movement "Intro" { timeline { part "Tacet" { 1/1 ~; }; }; };
            movement "Answer" { timeline { @repeat (0, 1, 2);
                part "Echo" { @synth glass; rise; };
            }; };
        };"#;
    let written = score(source);
    let payload = patch(source, &written, 1);
    let mut full = prepare(&written, 1, 0.0, &payload).unwrap();
    let full = compare(&mut full, &written, 1, 0.0);
    let part = written.player_part(2, 1).unwrap();
    let mut extracted = prepare(&part, 0, 0.0, &payload).unwrap();
    let extracted = compare(&mut extracted, &part, 0, 0.0);
    assert_eq!(extracted.len(), 4 * RATE);
    assert!(extracted == full[2 * RATE..]);
    let half = 2 * RATE;
    assert!(extracted[..half - 160] == extracted[half..2 * half - 160]);
}

#[test]
fn invalid_replacements_fail_before_playback_without_changing_the_preset() {
    let written = score(GLASS);
    let shared = patch(GLASS, &written, 1);
    let mut stale = shared.clone();
    stale["graph"]["macros"][0]["id"] = json!("other");
    let error = prepare(&written, 0, 0.0, &stale).err().unwrap();
    assert!(
        error.contains("Unknown notation parameter 'macro.light'"),
        "{error}"
    );
    let cue = stale["notation"]["lanes"]
        .as_array_mut()
        .unwrap()
        .iter_mut()
        .find(|cue| cue["parameter"] == "macro.light")
        .unwrap();
    cue["parameter"] = json!("macro.other");
    let mut disconnected = shared.clone();
    disconnected["graph"]["macros"][0]["targets"] = json!([]);
    for candidate in [stale, disconnected] {
        let err = prepare(&written, 1, 0.0, &candidate).err().unwrap();
        assert!(err.contains("macro.light"), "{err}");
        prepare(&written, 0, 0.0, &candidate).unwrap();
    }
    for (track, id, value) in [(0, "cutoff", 1000.0), (1, "macro.light", 0.4)] {
        let mut conflict = shared.clone();
        conflict["lanes"] = json!([{"parameter":id,"points":[{"time":"0/1","value":value}]}]);
        let err = prepare(&written, track, 0.0, &conflict).err().unwrap();
        assert!(
            err.contains("already automates") && err.contains(id),
            "{err}"
        );
        prepare(&written, 1 - track, 0.0, &conflict).unwrap();
        let payload = conflict.to_string();
        KeyboardRender::new(&payload).unwrap();
        assert!(preview(&payload, 69, 96, 0.25).is_ok());
    }
    assert!(prepare(&written, 2, 0.0, &shared).is_err());
}
