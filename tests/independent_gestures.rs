use carmen_lang::audio::{AudioRender, SAMPLE_RATE};
use carmen_lang::common::fraction::Fraction;
use carmen_lang::core::{MetadataValue, Score};
use carmen_lang::interpreter::Value;
use carmen_lang::performance::Performance;
use carmen_lang::spectra::{edit_json, inspect_json, AutomationScope, Patch};
use carmen_lang::{run, run_with_source_trace};
use serde_json::{json, Value as Json};

const EXAMPLE: &str = include_str!("../examples/independent-gestures.carmen");

fn score(source: &str) -> Score {
    let Value::Score(score) = run_with_source_trace(source).unwrap() else {
        panic!("expected a score");
    };
    score
}

fn stem(score: &Score, player: usize, start: f64) -> Vec<[f32; 2]> {
    let perf = Performance::for_delivery(score).unwrap();
    let audio =
        AudioRender::new(score, &perf, start..perf.length.to_f64(), |i| i == player).unwrap();
    let mut left = vec![0.0; audio.frame_count()];
    let mut right = left.clone();
    assert_eq!(audio.fill(0, &mut left, &mut right), left.len());
    left.into_iter().zip(right).map(|(l, r)| [l, r]).collect()
}

fn same(a: &[[f32; 2]], b: &[[f32; 2]]) {
    assert_eq!(a.len(), b.len());
    if let Some(index) = a.iter().zip(b).position(|(a, b)| a != b) {
        panic!("different frame {index}: {:?} != {:?}", a[index], b[index]);
    }
}

fn differs(a: &[[f32; 2]], b: &[[f32; 2]]) {
    assert_eq!(a.len(), b.len());
    assert!(a.iter().zip(b).any(|(a, b)| (a[0] - b[0]).abs() > 0.001));
}

#[test]
fn an_echo_edit_is_local_and_a_patch_edit_remains_shared() {
    let original = score(EXAMPLE);
    let parts = &original.timeline.as_ref().unwrap().parts;
    let beam = parts[0].automation().next().unwrap();
    assert_eq!(beam.1.scope, AutomationScope::Part);
    let uses: Vec<_> = parts[1].automation().collect();
    assert_eq!(uses.len(), 2);
    assert_eq!(uses[0].0, Fraction::new(1, 1));
    assert_eq!(uses[1].0, Fraction::new(11, 4));
    assert_eq!(uses[0].1.source, uses[1].1.source);
    assert_ne!(uses[0].1.occurrence, uses[1].1.occurrence);
    assert_eq!(uses[0].1.parameter, "macro.light");
    assert_eq!(parts[1].offset, Fraction::new(1, 4));
    let before = [stem(&original, 0, 0.0), stem(&original, 1, 0.0)];
    let seek = stem(&original, 1, 1.75);
    let start = (1.75 * 2.5 * f64::from(SAMPLE_RATE)).round() as usize;
    let stop = before[1].len() - 160;
    same(&seek[160..stop - start], &before[1][start + 160..stop]);
    let changed = score(&EXAMPLE.replace("(3/4, 0.9)", "(3/4, 0.25)"));
    same(&before[0], &stem(&changed, 0, 0.0));
    let echo = stem(&changed, 1, 0.0);
    let rate = SAMPLE_RATE as usize;
    let opening = rate * 15 / 4;
    same(&before[1][..opening], &echo[..opening]);
    differs(&before[1][opening..rate * 5], &echo[opening..rate * 5]);
    let gap = rate * 23 / 4..rate * 8;
    same(&before[1][gap.clone()], &echo[gap]);
    differs(&before[1][rate * 9..], &echo[rate * 9..]);
    let mut inspected: Json =
        serde_json::from_str(&inspect_json(EXAMPLE, &original, 1).unwrap()).unwrap();
    assert_eq!(inspected["patch"]["lanes"], json!([]));
    assert_eq!(inspected["name"], "glass");
    inspected["patch"]["harmonics"] = json!([1, 0.1]);
    let shared = edit_json(
        EXAMPLE,
        1,
        inspected["revision"].as_str().unwrap(),
        &inspected["patch"].to_string(),
    )
    .unwrap();
    assert!(shared.contains("@automation (\"cutoff\""));
    assert!(shared.contains("automate(\"macro.light\""));
    let revised = score(&shared);
    for (index, reference) in before.iter().enumerate() {
        differs(reference, &stem(&revised, index, 0.0));
    }
}

#[test]
fn a_live_instrument_rebinds_the_track_without_inheriting_its_gestures_in_the_preset() {
    let source = r#"let glass = spectra(harmonics = [1, 0.4]);
        score { @tempo 120;
            movement "A" { timeline { part { @synth glass; 1/1 d4; }; }; };
            movement "B" { timeline { part { @synth glass; @offset 1/4;
                1/2 d4 p |> automate("gain", [(0, 0), (1/2, 1)]);
            }; }; };
        };"#;
    let written = score(source);
    let inspected: Json =
        serde_json::from_str(&inspect_json(source, &written, 1).unwrap()).unwrap();
    let payload = inspected["patch"].to_string();
    for (mut candidate, track) in [
        (written.clone(), 1),
        (written.player_part(2, 1).unwrap(), 0),
    ] {
        let expected = stem(&candidate, track, 0.0);
        let patch = Patch::from_json_for_track(&payload, &candidate, track).unwrap();
        assert_eq!(patch.json(), inspected["patch"]);
        assert!(!patch.source().contains("lanes"));
        let part = &mut candidate.movements[track].timeline.parts[0];
        let instrument = part
            .context_changes
            .iter_mut()
            .find_map(|c| match &mut c.value {
                MetadataValue::Spectra(p) => Some(p),
                _ => None,
            })
            .unwrap();
        **instrument = patch;
        same(&expected, &stem(&candidate, track, 0.0));
    }
    let mut conflict = inspected["patch"].clone();
    conflict["lanes"] = json!([{"parameter":"gain","points":[{"time":"0/1","value":1}]}]);
    let payload = conflict.to_string();
    assert!(Patch::from_json_for_track(&payload, &written, 0).is_ok());
    assert!(Patch::from_json_for_track(&payload, &written, 1).is_err());
    assert!(Patch::from_json_for_track(&payload, &written, 2).is_err());
}

#[test]
fn part_automation_matches_the_same_score_time_lane_after_a_delay() {
    let local = r#"let glass = spectra(harmonics = [1, 0.5], target = [0.1, 1]);
        score { @tempo 120; timeline { @tempo (60, 1/2);
            part { @synth glass; @offset 1/4;
                @automation ("gain", [(0, 0.1), (1/2, 1)]);
                @automation ("morph", [(0, 1), (3/4, 0)]);
                @automation ("cutoff", [(0, 80), (3/4, 3200)]);
                3/4 (d4, a);
            };
        }; };"#;
    let global = r#"let glass = spectra(harmonics = [1, 0.5], target = [0.1, 1], lanes = [
            ("gain", [(1/4, 0.1), (3/4, 1)]),
            ("morph", [(1/4, 1), (1, 0)]), ("cutoff", [(1/4, 80), (1, 3200)])
        ]);
        score { @tempo 120; timeline { @tempo (60, 1/2);
            part { @synth glass; @offset 1/4; 3/4 (d4, a); };
        }; };"#;
    let full = stem(&score(local), 0, 0.0);
    same(&full, &stem(&score(global), 0, 0.0));
    assert_eq!(full.len(), SAMPLE_RATE as usize * 3);
    let seek = stem(&score(local), 0, 0.625);
    same(&seek[160..], &full[full.len() - seek.len() + 160..]);
}

#[test]
fn adjacent_phrase_lanes_reset_at_the_boundary_and_hold_only_inside_the_phrase() {
    let source = r#"let cell = 1/4 (d4, f, a) p;
        let muted_cell = cell |> automate("gain", [(1/8, 0)]);
        score { @tempo 120; timeline { part {
            @synth spectra(harmonics = [1, 0.4]);
            cell; muted_cell; cell |> automate("gain", [(0, 0.5), (1/4, 0.5)]); cell;
        }; }; };"#;
    let rendered = stem(&score(source), 0, 0.0);
    let n = SAMPLE_RATE as usize / 2;
    assert_eq!(rendered.len(), 4 * n);
    assert!(rendered[..n].iter().any(|x| x[0].abs() > 0.001));
    assert!(rendered[n..2 * n].iter().all(|x| *x == [0.0; 2]));
    same(&rendered[160..n - 160], &rendered[3 * n + 160..4 * n - 160]);
    for frame in 160..n - 160 {
        assert_eq!(rendered[2 * n + frame][0], rendered[frame][0] * 0.5);
    }
}

#[test]
fn moving_repeating_and_extracting_a_gesture_keeps_its_local_clock() {
    let source = r#"let bell = spectra(harmonics = [1, 0.5], lanes = [("cutoff", [(0, 2000)])]);
        let rise = [1/4 ~, 3/4 d4] |> automate("gain", [(0, 0), (1, 1)]);
        let form = score { @tempo 120; @time_signature 4/4;
            movement "Intro" { timeline { part "Tacet" { 1/1 ~; }; }; };
            movement "Answer" { timeline { @repeat (0, 1, 2);
                part "Bell" { @synth bell; rise; };
            }; };
        };
        arrange_movements(form, [2, 1, 2]);"#;
    let assembled = score(source);
    let full = stem(&assembled, 2, 0.0);
    let extracted = stem(&assembled.player_part(3, 1).unwrap(), 0, 0.0);
    let start = SAMPLE_RATE as usize * 6;
    same(&extracted, &full[start..]);
    let half = extracted.len() / 2;
    same(&extracted[..half - 160], &extracted[half..2 * half - 160]);
    let before = stem(&assembled, 0, 0.0);
    same(&before[..half - 160], &extracted[..half - 160]);
    let dry = stem(
        &score(&source.replace("[(0, 0), (1, 1)]", "[(0, 1)]")),
        2,
        0.0,
    );
    for frame in (half / 4..half).step_by(97) {
        let expected = dry[start + frame][0] * (frame as f32 / half as f32);
        assert!((extracted[frame][0] - expected).abs() < 1e-7);
    }
}

#[test]
fn invalid_or_ambiguous_gestures_fail_at_source() {
    for (body, diagnostic) in [
        (
            r#"@automation ("gain", []); 1/1 a4;"#,
            "strictly increasing",
        ),
        (
            r#"@automation ("gain", [(0, 1), (0, 0)]); 1/1 a4;"#,
            "strictly increasing",
        ),
        (r#"@automation ("gain", [(0, 2)]); 1/1 a4;"#, "between"),
        (r#"@automation ("cutoff", [(0, 0)]); 1/1 a4;"#, "between"),
        (
            r#"@automation ("macro.ghost", [(0, 1)]); 1/1 a4;"#,
            "Unknown",
        ),
        (r#"@automation ("morph", [(0, 1)]); 1/1 a4;"#, "target"),
        (r#"@automation ("gain", [(2, 1)]); 1/1 a4;"#, "length"),
        (r#"1/4 a4; @automation ("gain", [(0, 1)]);"#, "start"),
        (r#"cell |> automate("gain", [(1, 0)]);"#, "fit"),
        (
            r#"cell |> automate("gain", [(0, 0)]) |> automate("gain", [(0, 1)]);"#,
            "Overlapping",
        ),
        (
            r#"@automation ("gain", [(0, 0)]); cell |> automate("gain", [(0, 1)]);"#,
            "Overlapping",
        ),
        (r#"(cell |> automate("gain", [(0, 0)]), cell);"#, "voice"),
        (
            r#"staff 1 { cell |> automate("gain", [(0, 0)]); }; staff 2 { cell; };"#,
            "another staff",
        ),
        (r#"repeat(cell |> automate("gain", [(0, 1)]), 257);"#, "256"),
        (
            r#"@automation ("gain", repeat((0, 1), 1025)); cell;"#,
            "1024",
        ),
        (r#"@automation ("gain", [("1/0", 1)]); cell;"#, "zero"),
        (r#"@automation ("gain", [(-1, 1)]); cell;"#, "increasing"),
    ] {
        let source =
            format!("let cell = 1/4 d4;\npart {{ @synth spectra(harmonics = [1]);\n{body}\n}};");
        let err = run(&source).unwrap_err();
        assert_eq!(err.span.start.line, 3, "{body}: {err}");
        assert!(err.to_string().contains(diagnostic), "{body}: {err}");
    }
    for (source, message) in [
        (
            r#"part { @automation ("gain", [(0, 1)]); 1/4 d4; };"#,
            "Spectra",
        ),
        (r#"score { @automation ("gain", [(0, 1)]); };"#, "part"),
        (r#"@automation ("gain", [(0, 1)]); 1/4 d4;"#, "part"),
        (
            r#"part { @synth spectra(harmonics = [1], target = [0.1, 1]);
                1/4 d4; 1/4 f4 p |> automate("morph", [(0, 1)]); };"#,
            "each note's age",
        ),
        (
            r#"part { @synth spectra(harmonics = [1], lanes = [("gain", [(0, 0.1)])]);
            @automation ("gain", [(0, 1)]); 1/4 d4; };"#,
            "already automates",
        ),
    ] {
        let err = run(source).unwrap_err();
        assert!(err.to_string().contains(message), "{err}");
    }
}

#[test]
fn module_controls_and_precise_times_remain_local_across_reload() {
    let source = EXAMPLE.replace(
        r#"automate("macro.light", [(0, 0.2), (3/4, 0.9), (1, 0.5)])"#,
        r#"automate("tone.cutoff", [(0, 300), ("1/960", 400), (1, 500)])"#,
    );
    let before = score(&source);
    let part = &before.timeline.as_ref().unwrap().parts[1];
    let (_, lane) = part.automation().next().unwrap();
    assert_eq!(lane.parameter, "tone.cutoff");
    assert_eq!(lane.points[1].0, Fraction::new(1, 960));
    let Value::Score(reloaded) = run(&source).unwrap() else {
        panic!("expected a score");
    };
    assert_eq!(before, reloaded);
    let rendered = stem(&before, 1, 0.0);
    same(&rendered, &stem(&reloaded, 1, 0.0));
    differs(&rendered, &stem(&score(EXAMPLE), 1, 0.0));
    let invalid = source.replace("(1, 500)", "(1, 22050)");
    assert!(run(&invalid).unwrap_err().to_string().contains("20000"));
}

#[test]
fn seeded_moves_repetitions_and_gaps_follow_only_owned_attacks() {
    for seed in 1u32..=16 {
        let mut state = seed;
        let mut next = || {
            state = state.wrapping_mul(1664525).wrapping_add(1013904223);
            state >> 16
        };
        let mut slots = [0usize; 8];
        for slot in &mut slots {
            *slot = next() as usize % 3;
        }
        slots[0] = 0;
        slots[1] = 1;
        slots[2] = 2;
        slots.rotate_left(next() as usize % 8);
        let source = format!(
            r#"let cell = 1/4 [d4, f] p;
            let gestures = [cell,
                cell |> automate("gain", [(0, 0), (1/2, 1)]),
                cell |> automate("gain", [(0, 1), (1/2, 0)])];
            score {{ @tempo 120; timeline {{ @tempo (60, 1/2);
                part {{ @synth spectra(harmonics = [1]); @offset 1/8;
                    for (i in {slots:?}) {{ gestures[i] |> with_rhythm([1/16, 1/16]); }};
                }};
            }}; }};"#
        );
        let written = score(&source);
        let gestures: Vec<_> = written.timeline.as_ref().unwrap().parts[0]
            .automation()
            .collect();
        assert_eq!(
            gestures.len(),
            slots.iter().filter(|&&slot| slot != 0).count()
        );
        for (start, gesture) in gestures {
            assert_eq!(gesture.points[1].0, Fraction::new(1, 8));
            assert!(start <= Fraction::new(7, 8));
        }
        let wet = stem(&written, 0, 0.0);
        let dry = stem(&score(&source.replace("gestures[i]", "cell")), 0, 0.0);
        assert_eq!(wet.len(), dry.len());
        let mut frame = SAMPLE_RATE as usize / 4;
        for (index, slot) in slots.iter().enumerate() {
            let count = SAMPLE_RATE as usize / if index < 3 { 4 } else { 2 };
            let end = frame + count;
            assert!(end <= wet.len());
            if *slot == 0 {
                same(&wet[frame..end], &dry[frame..end]);
            }
            for i in (frame..end).step_by(59) {
                let phase = (i - frame) as f32 / count as f32;
                let expected = [1.0, phase, 1.0 - phase][*slot] * dry[i][0];
                assert!((wet[i][0] - expected).abs() < 1e-6, "seed {seed} frame {i}");
            }
            frame = end;
        }
        assert_eq!(frame, wet.len());
    }
}
