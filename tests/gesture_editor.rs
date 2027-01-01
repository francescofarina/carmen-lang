use carmen_lang::interpreter::Value;
use carmen_lang::spectra::{edit_json, inspect_json};
use serde_json::{json, Value as Json};

const DEMO: &str = include_str!("../examples/independent-gestures.carmen");

fn inspect(source: &str, track: usize) -> Json {
    let Value::Score(score) = carmen_lang::run_with_source_trace(source).unwrap() else {
        panic!("expected score")
    };
    serde_json::from_str(&inspect_json(source, &score, track).unwrap()).unwrap()
}

fn edit(
    source: &str,
    track: usize,
    lane: &Json,
    parameter: &str,
    points: Json,
) -> Result<String, String> {
    edit_json(
        source,
        track,
        lane["revision"].as_str().unwrap(),
        &json!({"local":{"parameter":parameter,"points":points}}).to_string(),
    )
}

#[test]
fn a_reused_phrase_can_detach_only_the_selected_use() {
    let source = format!("// 🎹 e\u{301}\n{DEMO}");
    let view = inspect(&source, 1);
    let lanes = &view["local"]["lanes"];
    assert_eq!(view["local"]["shared_tracks"], json!([0, 1]));
    assert_eq!(lanes[0]["origin"], "5/4");
    assert_eq!(lanes[1]["origin"], "3/1");
    assert_eq!(lanes[0]["source"], lanes[1]["source"]);
    assert_ne!(lanes[0]["occurrence"], lanes[1]["occurrence"]);
    for selected in 0..2 {
        let lane = &lanes[selected];
        assert_eq!(lane["detaches"], true, "{lane}");
        let mut points = lane["points"].clone();
        points[1]["value"] = json!(0.25);
        let next = edit(&source, 1, lane, "macro.light", points.clone()).unwrap();
        let changed = inspect(&next, 1);
        assert_eq!(changed["patch"], view["patch"]);
        assert_eq!(changed["local"]["lanes"][selected]["points"], points);
        assert_eq!(
            changed["local"]["lanes"][1 - selected]["points"],
            lanes[1 - selected]["points"]
        );
        assert_eq!(changed["local"]["lanes"][selected]["detaches"], false);
        assert!(next.contains("let bloom = answer |> automate("));
        assert!(next.contains(" |> transpose(5);"));
        assert!(edit(&next, 1, lane, "macro.light", points.clone()).is_err());
        assert!(edit(&source, 0, lane, "macro.light", points.clone()).is_err());
        assert!(edit(&source, 1, lane, "gain", points.clone()).is_err());
        let direct = &changed["local"]["lanes"][selected];
        let further = edit(
            &next,
            1,
            direct,
            "macro.light",
            json!([{"time":"1/960","value":0.4}]),
        )
        .unwrap();
        assert_eq!(
            inspect(&further, 1)["local"]["lanes"][selected]["points"][0]["time"],
            "1/960"
        );
    }
}

#[test]
fn player_lane_creation_edit_deletion_and_exact_bounds() {
    let view = inspect(DEMO, 1);
    let player = &view["local"]["player"];
    assert_eq!(player["origin"], "1/4");
    assert_eq!(player["duration"], "15/4");
    let point = json!([{"time":"15/4","value":0.3}]);
    let new = edit(DEMO, 1, player, "gain", point.clone()).unwrap();
    let inserted = inspect(&new, 1);
    let lane = &inserted["local"]["lanes"][0];
    assert_eq!(lane["scope"], "player");
    assert_eq!(lane["points"], point);
    let updated = edit(&new, 1, lane, "gain", json!([{"time":"0/1","value":0.5}])).unwrap();
    assert!(updated.contains("@automation (\"gain\", [(0, 0.5)]);"));
    let deleted = edit(
        &updated,
        1,
        &inspect(&updated, 1)["local"]["lanes"][0],
        "gain",
        json!([]),
    )
    .unwrap();
    assert!(!deleted.contains("@automation (\"gain\""));
    assert_eq!(inspect(&deleted, 0)["patch"], view["patch"]);
    assert!(edit(DEMO, 1, player, "macro.light", point).is_err());
    assert!(edit(DEMO, 1, player, "gain", json!([{"time":"4","value":0.2}])).is_err());
    assert!(edit(DEMO, 1, player, "gain", json!([{"time":"0","value":2}])).is_err());
    assert!(edit(DEMO, 1, player, "gain", json!([{"time":"0/0","value":0.2}])).is_err());
    assert!(edit(
        DEMO,
        1,
        player,
        "gain",
        json!([{"time":"0","value":0.2},{"time":"0","value":0.5}])
    )
    .is_err());
}

#[test]
fn computed_commented_and_ambiguous_gestures_are_not_rewritten() {
    let source = |body: &str| {
        format!("let line = 1/4 d4; let knots = [(0, 0.1)]; score {{ timeline {{ part {{ @synth spectra(harmonics=[1]); {body} }}; }}; }};")
    };
    for music in [
        "line |> automate(\"gain\", knots);",
        "repeat(line |> automate(\"gain\", [(0, 0.2)]), 2);",
        "line |> automate(\"gain\", [(0, 0.2) // keep\n]);",
        "@automation (\"gain\", knots); line;",
        "line |> automate(\"gain\", [(0, 0.2)]) |> with_rhythm([1/2]);",
    ] {
        let text = source(music);
        let lane = &inspect(&text, 0)["local"]["lanes"][0];
        assert!(lane["locked_reason"].is_string(), "{music}: {lane}");
        assert!(edit(&text, 0, lane, "gain", json!([{"time":"0","value":0.2}])).is_err());
    }
    let shadowed = DEMO.replace("bloom;", "let answer = [1/4 ~, 3/4 (a3, d4) mp]; bloom;");
    assert!(inspect(&shadowed, 1)["local"]["lanes"][0]["locked_reason"].is_string());
}

#[test]
fn retimed_gesture_exposes_both_point_and_authored_word_clocks() {
    let source = r#"let line = 1/4 [d4, f];
        let arc = line |> automate("gain", [(0, 0.2), (1/4, 0.9), (1/2, 0.4)]);
        score { timeline { part "Echo" {
            @synth spectra(harmonics=[1], notation="performance");
            arc; arc |> with_rhythm([1/8, 1/8]);
        }; }; };"#;
    let view = inspect(source, 0);
    let lanes = &view["local"]["lanes"];
    assert!(lanes[0]["authored_offsets"].is_null());
    let retimed = &lanes[1];
    assert_eq!(retimed["origin"], "1/2");
    assert_eq!(retimed["points"][1]["time"], "1/8");
    assert_eq!(retimed["authored_offsets"], json!(["0/1", "1/4", "1/2"]));
    assert!(retimed["locked_reason"].is_string());
    assert!(edit(source, 0, retimed, "gain", retimed["points"].clone()).is_err());
}

#[test]
fn direct_gesture_uses_movement_player_and_local_time() {
    let source = r#"score {
        movement "Prelude" { timeline { part { 1/1 c4; }; }; };
        movement "Echo" { timeline { part { @synth spectra(harmonics=[1]); @offset 1/4;
            1/8 ~; automate(1/2 d4, "gain", [(0, 1)]); }; }; };
    };"#;
    let view = inspect(source, 1);
    let lane = &view["local"]["lanes"][0];
    assert_eq!(lane["origin"], "11/8");
    assert_eq!(lane["duration"], "1/2");
    let changed = edit(source, 1, lane, "gain", json!([{"time":"1/2","value":0.2}])).unwrap();
    assert_eq!(changed, source.replace("[(0, 1)]", "[(1/2, 0.2)]"));
}

#[test]
fn grouped_gesture_navigation_selects_the_pipe_but_edits_only_its_points() {
    for input in ["line", "(1/1 d3)", "((1/1 d3))"] {
        let gesture = format!(r#"{input} |> automate("gain", [(0, 0.3)])"#);
        for tail in ["", " |> transpose(2)"] {
            let occurrence = format!("{gesture}{tail}");
            let source = format!(
                r#"let line = 1/1 d3;
                score {{ timeline {{ part "Écho 🎹" {{
                    @synth spectra(harmonics=[1]);
                    {occurrence};
                }}; }}; }};"#
            );
            let lane = &inspect(&source, 0)["local"]["lanes"][0];
            let utf16: Vec<_> = source.encode_utf16().collect();
            let selected = |range: &Json| {
                let start = range["start"].as_u64().unwrap() as usize;
                let length = range["length"].as_u64().unwrap() as usize;
                String::from_utf16(&utf16[start..start + length]).unwrap()
            };
            assert_eq!(selected(&lane["source"]), gesture);
            assert_eq!(selected(&lane["occurrence"]), occurrence);
            let points = json!([{"time":"0/1","value":0.7}]);
            let edited = edit(&source, 0, lane, "gain", points).unwrap();
            assert_eq!(edited, source.replace("[(0, 0.3)]", "[(0, 0.7)]"));
        }
    }
}

#[test]
fn tuple_gesture_survives_player_lane_edit_and_reload() {
    let source = r#"let upper = 1/4 [d4, f, a, g];
        let lower = 1/2 [d3, a];
        score { timeline { part "Keys" {
            @synth spectra(harmonics=[1]);
            @automation ("cutoff", [(0, 1200)]);
            (upper, lower) |> automate("gain", [(0, 0.3), (1, 1)]);
        }; }; };"#;
    let original = inspect(source, 0);
    let player = &original["local"]["lanes"][0];
    let phrase = &original["local"]["lanes"][1];
    assert_eq!(player["scope"], "player");
    assert_eq!(phrase["scope"], "phrase");
    assert!(phrase["locked_reason"].is_null());
    let points = json!([{"time":"0/1","value":0.8},{"time":"1/1","value":1.0}]);
    let changed = edit(source, 0, phrase, "gain", points.clone()).unwrap();
    assert_eq!(changed, source.replace("(0, 0.3)", "(0, 0.8)"));
    let reloaded = inspect(&changed, 0);
    assert_eq!(reloaded["local"]["lanes"][1]["points"], points);
    assert_eq!(reloaded["local"]["lanes"][0]["points"], player["points"]);
    let next = edit(
        &changed,
        0,
        &reloaded["local"]["lanes"][0],
        "cutoff",
        json!([{"time":"0/1","value":2400}]),
    )
    .unwrap();
    assert_eq!(inspect(&next, 0)["local"]["lanes"][1]["points"], points);
}

#[test]
fn identical_patches_do_not_share_ownership_and_repeated_players_are_read_only() {
    let source = r#"let glass = spectra(harmonics=[1]);
        let other = spectra(harmonics=[1]);
        score { timeline {
            part "Solo" { @synth glass; 1/4 c4; };
            part "Counter" { @synth other; @automation ("gain", [(0, 0.2)]); 1/4 a4; };
        }; };"#;
    let solo = inspect(source, 0);
    assert_eq!(solo["local"]["shared_tracks"], json!([0]));
    assert_eq!(solo["local"]["other_local_parameters"], json!([]));
    let repeated = r#"let glass = spectra(harmonics=[1]);
        let line = part { @synth glass; @automation ("gain", [(0, 0.1)]); 1/4 a4; };
        score { timeline { line; line; }; };"#;
    let view = inspect(repeated, 0);
    assert_eq!(view["local"]["shared_tracks"], json!([0, 1]));
    for target in [&view["local"]["player"], &view["local"]["lanes"][0]] {
        assert!(target["locked_reason"].is_string());
        assert!(edit(
            repeated,
            0,
            target,
            "gain",
            json!([{"time":"0","value":0.3}])
        )
        .is_err());
    }
}
