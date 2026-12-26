use carmen_lang::{
    editor::function_studies_json,
    exporter::{
        lilypond::LilyPondExporter, midi::MidiExporter, musicxml::MusicXmlExporter, Exporter,
    },
    interpreter::Value,
    performance::{audition_score, Performance},
    run, run_with_controls,
};
use std::collections::BTreeMap;

#[test]
fn quartet_rules_check_and_revise_only_unlocked_inner_parts() {
    let source = include_str!("../../tests/fixtures/workspace/quartet-revision.carmen");
    let play = |revision| {
        let Value::Score(score) =
            run_with_controls(source, &BTreeMap::from([("revision".into(), revision)])).unwrap()
        else {
            panic!("Expected score")
        };
        Performance::from_score(&score).unwrap()
    };
    let original = play(0);
    let mut took = Vec::new();
    for revision in 1..=4 {
        let performance = play(revision);
        assert_eq!(
            performance.length,
            carmen_lang::common::fraction::Fraction::new(16, 1)
        );
        let mut realized = Vec::new();
        for (voice, (before, after)) in original.tracks.iter().zip(&performance.tracks).enumerate()
        {
            assert_eq!(before.notes.len(), 32);
            assert_eq!(before.notes.len(), after.notes.len());
            for (index, (old, new)) in before.notes.iter().zip(&after.notes).enumerate() {
                assert_eq!(
                    (old.start, old.end, old.velocity),
                    (new.start, new.end, new.velocity)
                );
                if voice == 0 || voice == 3 || !(8..24).contains(&index) {
                    assert_eq!(old.pitch, new.pitch);
                }
                if voice == 1 && (8..24).contains(&index) && index % 2 == 0 {
                    let bass = performance.tracks[3].notes[index].midi;
                    assert!(matches!((new.midi - bass) % 12, 3 | 4 | 8 | 9));
                }
                realized.push(new.midi);
            }
        }
        assert!(!took.contains(&realized));
        took.push(realized);
    }
    let checked = run(&format!("{source}\noriginal_issues;")).unwrap();
    assert!(matches!(checked, Value::List(issues) if issues.len() == 8));
    let impossible = source.replace(
        "interval == 3 or interval == 4 or interval == 8 or interval == 9",
        "interval == 1",
    );
    let result = run(&impossible).unwrap_err().source.to_string();
    assert!(
        result.contains("Step 9") && result.contains("thirds_and_sixths_on_downbeats"),
        "{result}"
    );
}

#[test]
fn grid_preferences_rank_complete_paths_and_check_reports_each_failed_rule() {
    let functions = "def link(step, previous, current) { if (step == 1) { return true; }; at(previous, 0) != at(current, 0); };
        def target(step, previous, current) { at(current, 0); };";
    for (rank, expected) in [(1, "[[1], [0]];"), (2, "[[0], [2]];"), (3, "[[1], [2]];")] {
        assert_eq!(run(&format!("{functions} solve_grid([[[0, 1]], [[0, 2]]], [link], prefer=[target], alternative={rank});")).unwrap(), run(expected).unwrap());
    }
    assert_eq!(
        run(&format!("{functions} check_grid([[1], [1]], [link]);")).unwrap(),
        run("[[2, \"link\"]];").unwrap()
    );
    assert!(
        run("def wrong(step, previous, current) { 1; }; solve_grid([[c4]], [wrong]);")
            .unwrap_err()
            .source
            .to_string()
            .contains("must return true or false")
    );
}

#[test]
fn scoped_grid_keeps_older_choices_until_their_last_use_and_ranks_across_costs() {
    let definitions = "def same(rows) { at(at(rows, 0), 0) == at(at(rows, 1), 0); };
        def favour_one(rows) { 1 - at(at(rows, 0), 0); };
        let grid = [[[0, 1]], [[0, 1]], [[0, 1]]];
        let return_rule = [[[1, 3], same]];
        let preference = [[[1, 3], favour_one]];";
    let realization = |rank| {
        run(&format!("{definitions} solve_grid(grid, [], across=return_rule, prefer_across=preference, alternative={rank});")).unwrap()
    };
    let mut found = Vec::new();
    for rank in 1..=4 {
        let answer = realization(rank);
        let Value::List(rows) = &answer else {
            panic!("Expected a grid")
        };
        assert_eq!(rows[0], rows[2]);
        assert_eq!(
            rows[0],
            run(if rank < 3 { "[1];" } else { "[0];" }).unwrap()
        );
        assert!(!found.contains(&answer));
        found.push(answer);
    }
    assert!(run(&format!(
        "{definitions} solve_grid([[[0, 1]], [0], [1]], [], across=return_rule);"
    ))
    .is_ok());
    let failure = run(&format!(
        "{definitions} solve_grid([[0], [0], [1]], [], across=return_rule);"
    ))
    .unwrap_err();
    assert!(
        failure.source.to_string().contains("Step 3")
            && failure.source.to_string().contains("same at steps [1, 3]")
    );
    assert_eq!(
        run(&format!(
            "{definitions} check_grid([[0], [0], [1]], [], across=return_rule);"
        ))
        .unwrap(),
        run("[[3, \"same\", [1, 3]]];").unwrap()
    );
    for bad_scope in ["[]", "[0, 2]", "[2, 2]", "[3, 1]", "[1, 4]"] {
        assert!(
            run(&format!(
                "{definitions} solve_grid(grid, [], across=[[{bad_scope}, same]]);"
            ))
            .is_err(),
            "{bad_scope}"
        );
    }
    let limited = run("def any(rows) { true; }; let choices = [range(0, 16)];
        solve_grid([choices, choices, choices, [0]], [], across=[[[1, 2, 3, 4], any]]);")
    .unwrap_err()
    .source
    .to_string();
    assert!(
        limited.contains("Step 3") && limited.contains("reachable histories"),
        "{limited}"
    );
}

#[test]
fn imitation_study_preserves_the_answer_and_return_while_changing_the_rhythms() {
    use carmen_lang::common::fraction::Fraction;
    let source = carmen_lang::editor::function_study("imitation").unwrap();
    let mut rhythms = Vec::new();
    for realization in 1..=4 {
        let Value::Score(score) = run_with_controls(
            source,
            &BTreeMap::from([("realization".into(), realization)]),
        )
        .unwrap() else {
            panic!("Expected the study score");
        };
        let performance = Performance::from_score(&score).unwrap();
        assert_eq!(performance.length, Fraction::new(4, 1));
        let [flute, clarinet] = performance.tracks.as_slice() else {
            panic!("Expected two parts");
        };
        let pitch = |track: &carmen_lang::performance::PerformanceTrack, step: u32| {
            track
                .notes
                .iter()
                .find(|note| note.start == Fraction::new(step - 1, 8))
                .map(|note| note.midi)
        };
        for step in [1_u32, 3, 4, 6] {
            assert_eq!(
                pitch(flute, step + 8),
                pitch(clarinet, step).map(|midi| midi + 7)
            );
        }
        let opening = if realization < 3 { 60 } else { 64 };
        assert_eq!(
            [1, 25, 32].map(|step| pitch(clarinet, step)),
            [Some(opening); 3]
        );
        let upbeats = [13, 15, 29, 31].map(|step| pitch(flute, step).is_some());
        assert_ne!(upbeats[0], upbeats[1]);
        assert_eq!(upbeats[..2], [upbeats[3], upbeats[2]]);
        rhythms.push(upbeats);
    }
    assert_ne!(rhythms[0], rhythms[1]);
    assert_eq!(
        run(&format!("{source}\nrule_issues;")).unwrap(),
        Value::List(Vec::new())
    );
}

#[test]
fn reusable_tunings_and_composition_material_have_stable_values() {
    for (expression, expected) in [
        (
            "scale_pitch(c4, -1, [0, ratio_cents(3, 2)]);",
            "tune(g3, 2);",
        ),
        (
            "[c#4 == db4, tune(c4, 25) != c4, 2/8 == 1/4, ~ == ~, c4 != ~];",
            "[true, true, true, true, true];",
        ),
        ("scale_pitch(c4, 2, [0, 300], period=900);", "a4;"),
        (
            "euclidean(3, 8, rotation=1);",
            "[false, true, false, false, true, false, false, true];",
        ),
        ("random_walk(0, 0, 1, [1, -1], 4, 27);", "[0, 1, 0, 1];"),
        (
            "at(tone_row_matrix(range(0, 12)), 1);",
            "[11, 0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10];",
        ),
        (
            "motif_matches([c4, d4, e4, f#4], [g3, a3, b3]);",
            "[[1, 5], [2, 7]];",
        ),
        (
            "interval_histogram([c4, tune(d4, 50), c4]);",
            "[[-2.5, 1], [2.5, 1]];",
        ),
        (
            "harmonic_changes(score { timeline { part { 1/4 [c4, c5, ~, e4]; }; }; });",
            "[[\"0/1\", [0]], [\"1/2\", []], [\"3/4\", [4]]];",
        ),
    ] {
        assert_eq!(
            run(expression).unwrap(),
            run(expected).unwrap(),
            "{expression}"
        );
    }
}

#[test]
fn texture_and_form_study_preserves_attacks_and_realizes_the_return() {
    use carmen_lang::{common::fraction::Fraction, run_with_source_trace};

    let source = include_str!("../../tests/fixtures/workspace/texture-and-form.carmen");
    let Value::Score(score) = run_with_source_trace(source).unwrap() else {
        panic!("Expected score");
    };
    let (performance, movements) = Performance::from_score_with_movements(&score).unwrap();
    assert_eq!(
        movements
            .iter()
            .map(|movement| movement.name.as_str())
            .collect::<Vec<_>>(),
        ["Exchange", "Overlap", "Exchange"]
    );
    let f = Fraction::new;
    let notes = |movement: usize, part: usize| {
        let track = &performance.tracks[movements[movement].tracks.start + part];
        track
            .notes
            .iter()
            .map(|note| (note.start, note.end, note.midi))
            .collect::<Vec<_>>()
    };
    assert_eq!(
        notes(0, 0),
        [(f(0, 1), f(1, 4), 72), (f(1, 2), f(1, 1), 74)]
    );
    assert_eq!(
        notes(0, 1),
        [(f(3, 8), f(1, 2), 76), (f(3, 8), f(1, 2), 79)]
    );
    assert_eq!(
        notes(2, 1),
        [(f(19, 8), f(5, 2), 76), (f(19, 8), f(5, 2), 79)]
    );
    let marimba = &performance.tracks[movements[0].tracks.start + 1].notes[0];
    let vibraphone = &performance.tracks[movements[0].tracks.start].notes;
    assert_eq!(marimba.velocity, vibraphone[0].velocity);
    assert!(vibraphone[1].velocity < marimba.velocity);
    assert!(marimba.source.is_some());

    let source = source.strip_suffix("arranged;\n").unwrap();
    for (binding, expected) in [
        ("returns", "[[1, 3, 0]];"),
        (
            "sections",
            r#"[[1, "Exchange", "Interlock", "0/1", "1/1"], [2, "Overlap", "Sustain", "1/1", "2/1"], [3, "Exchange", "Interlock", "2/1", "3/1"]];"#,
        ),
        (
            "density",
            r#"[["0/1", "1/4", 1], ["1/4", "3/8", 0], ["3/8", "3/2", 1], ["3/2", "2/1", 2], ["2/1", "9/4", 1], ["9/4", "19/8", 0], ["19/8", "3/1", 1]];"#,
        ),
        (
            "at(texture, 1)",
            r#"[2, "Overlap", "Sustain", "1/1", "2/1", 2, [[1, "Vibraphone", 72, 76, 1], [2, "Marimba", 67, 67, 1]]];"#,
        ),
    ] {
        assert_eq!(
            run(&format!("{source}{binding};")).unwrap(),
            run(expected).unwrap(),
            "{binding}"
        );
    }
    for invalid in [
        "hocket(gesture, [1, 2], 2);",
        "hocket(gesture, [1, 3, 1], 2);",
        "hocket(gesture, [1, 2, 1, 2], 2);",
        "arrange_movements(movements, [0]);",
        "arrange_movements(movements, []);",
    ] {
        assert!(run(&format!("{source}{invalid}")).is_err(), "{invalid}");
    }
}

#[test]
fn written_analysis_keeps_tuning_rhythm_and_pitch_distinct() {
    let source = r#"
        let piece = score "Three phrases" {
            timeline {
                part "Clarinet" {
                    @transpose_instrument (-1, -2);
                    @rehearsal "Theme";
                    1/8 (tune(c4, 25), g4); 1/8 ~; 1/4 e4;
                    @rehearsal "Transposed";
                    1/8 (tune(c4, 50), tune(g4, 25)); 1/8 ~; 1/4 tune(e4, 25);
                    @rehearsal "Altered rhythm";
                    1/4 (tune(c4, 50), tune(g4, 25)); 1/8 ~; 1/8 tune(e4, 25);
                };
            };
        };
    "#;
    for (expression, expected) in [
        ("section_recurrence(piece);", "[];"),
        (
            "section_recurrence(piece, transposed=true);",
            "[[1, 2, 25]];",
        ),
        (
            "pitch_histogram(piece);",
            "[[58.25, 1], [58.5, 2], [62, 1], [62.25, 2], [65, 1], [65.25, 2]];",
        ),
        (
            "rhythm_histogram(piece);",
            r#"[["1/8", 3, 3], ["1/4", 3, 0]];"#,
        ),
    ] {
        assert_eq!(
            run(&format!("{source}{expression}")).unwrap(),
            run(expected).unwrap(),
            "{expression}"
        );
    }
}

#[test]
fn texture_routes_can_double_and_drop_attacks() {
    let source = r#"
        let phrase = 1/4 [c4, d4, ~, e4] mf;
        let layers = distribute_texture(phrase, [[1, 2], [], [2]], 2);
        let piece = score { timeline {
            part "First" { at(layers, 0); };
            part "Second" { at(layers, 1); };
        }; };
    "#;
    let expected = r#"[["0/1", "1/4", 2], ["1/4", "3/4", 0], ["3/4", "1/1", 1]];"#;
    assert_eq!(
        run(&format!("{source}voice_density(piece);")).unwrap(),
        run(expected).unwrap()
    );
    for routes in ["[[1, 1], [], [2]]", "[[1, 3], [], [2]]", "[1, [], [2]]"] {
        assert!(run(&format!("{source}distribute_texture(phrase, {routes}, 2);")).is_err());
    }
}

#[test]
fn form_can_reorder_cues_but_cannot_duplicate_a_picture_anchor() {
    let source = include_str!("../fixtures/workspace/cue-sheet.carmen");
    let source = format!("let original = {source}");
    let Value::Score(score) =
        run(&format!("{source}arrange_movements(original, [2, 1, 1]);")).unwrap()
    else {
        panic!("Expected score");
    };
    let (_, movements) = Performance::from_score_with_movements(&score).unwrap();
    assert_eq!(movements[0].cue.as_ref().unwrap().id, "M01");
    assert_eq!(movements[1].name, "Prelude");
    assert_eq!(movements.len(), 3);
    assert!(run(&format!("{source}arrange_movements(original, [2, 1, 2]);")).is_err());
}

#[test]
fn phrase_and_cadence_study_detects_boundaries_and_resolutions() {
    let source = include_str!("../../tests/fixtures/workspace/phrases-and-cadences.carmen")
        .strip_suffix("piece;\n")
        .unwrap();
    let expected = r#"[[1, "0/1", "1/4", "1/2", "perfect authentic"],
        [1, "1/2", "3/4", "1/1", "plagal"], [1, "1/1", "5/4", "3/2", "deceptive"],
        [1, "2/1", "5/2", "3/1", "half"]];"#;
    assert_eq!(
        run(&format!("{source}cadences;")).unwrap(),
        run(expected).unwrap()
    );
    let expected = r#"[[1, 1, 0, 1, "0/1", "1/2", "fermata"],
        [1, 1, 0, 1, "1/2", "3/2", "rest"], [1, 1, 0, 1, "2/1", "3/1", "end"]];"#;
    let Value::List(phrases) = run(&format!("{source}phrases;")).unwrap() else {
        panic!("Expected phrases");
    };
    assert_eq!(Value::List(phrases[..3].to_vec()), run(expected).unwrap());
    assert_eq!(
        run(&format!(
            "{}cadences;",
            source.replace(r#"@key_signature "C";"#, "")
        ))
        .unwrap(),
        Value::List(vec![])
    );
}

#[test]
fn analysis_uses_exact_gaps_and_declared_concert_keys() {
    let source = r#"let piece = score { timeline { part {
        1/8 e4; 1/4 g4; 1/8 c5; 1/16 ~; 1/8 d5; 1/8 ~; 1/4 e5;
    }; }; };"#;
    for (argument, expected) in [
        (
            "",
            r#"[[1, 1, 0, 1, "0/1", "3/8", "lengthening"], [1, 1, 0, 1, "3/8", "11/16", "rest"], [1, 1, 0, 1, "13/16", "17/16", "end"]];"#,
        ),
        (
            ", minimum_gap=1/4",
            r#"[[1, 1, 0, 1, "0/1", "3/8", "lengthening"], [1, 1, 0, 1, "3/8", "17/16", "end"]];"#,
        ),
    ] {
        assert_eq!(
            run(&format!("{source}phrase_spans(piece{argument});")).unwrap(),
            run(expected).unwrap()
        );
    }
    let cadences = r#"cadence_candidates(score { @key_signature "D minor";
        movement "First" { timeline { part { 1/4 a3; 1/4 d3; };
            part { @transpose_instrument (-1, -2); 1/4 (b3, ds4, fs4); 1/4 (e4, g4, b4, e5); }; }; };
        movement "Second" { timeline { part {
            1/4 (a3, cs4, e4); 1/8 ~; 1/4 (d3, f4, a4, d5);
            1/16 (a3, cs4, e4); 1/4 (d3, f4, a4, d5);
            1/4 (a3, tune(cs4, 20), e4); 1/4 (d3, f4, a4, d5);
        }; }; };
    });"#;
    assert_eq!(
        run(cadences).unwrap(),
        run(r#"[[1, "0/1", "1/4", "1/2", "perfect authentic"]];"#).unwrap()
    );
}

#[test]
fn orchestration_balances_eligible_players_and_reports_an_unplayable_attack() {
    let source = r#"
        let phrase = 1/4 [c4, g4, ~, (d4, f4), tune(g4, 25)] mp;
        let registers = [[c4, g4], [d4, c5]];
        let lanes = orchestrate(phrase, registers, [1, 1, 2, 1]);
        let piece = score { timeline {
            part "First" { at(lanes, 0); };
            part "Second" { at(lanes, 1); };
        }; };
    "#;
    let Value::Score(score) = run(&format!("{source}piece;")).unwrap() else {
        panic!("Expected score");
    };
    let performance = Performance::from_score(&score).unwrap();
    let pitches = |part: usize| {
        performance.tracks[part]
            .notes
            .iter()
            .map(|note| note.pitch.sounding_cents())
            .collect::<Vec<_>>()
    };
    assert_eq!(pitches(0), [6000, 6200, 6500]);
    assert_eq!(pitches(1), [6700, 6200, 6500, 6725]);
    let error = run(&format!(
        "{source}orchestrate(phrase, registers, [1, 1, 2, 2]);"
    ))
    .unwrap_err();
    assert!(error
        .to_string()
        .contains("Attack 4 needs 2 voices, and only 1 registers fit"));
}

#[test]
fn independent_orchestration_reassigns_held_notes_and_preserves_all_timing() {
    use carmen_lang::common::fraction::Fraction;
    let source = include_str!("../../tests/fixtures/workspace/overlapping-lines.carmen");
    let Value::Score(score) = run(source).unwrap() else {
        panic!("Expected score");
    };
    let (performance, movements) = Performance::from_score_with_movements(&score).unwrap();
    let f = Fraction::new;
    assert_eq!(movements[1].range, f(3, 1)..f(15, 4));
    let events = |part: usize| {
        let track = &performance.tracks[movements[1].tracks.start + part];
        track
            .notes
            .iter()
            .map(|note| (note.start, note.end, note.midi))
            .collect::<Vec<_>>()
    };
    assert_eq!(
        events(0),
        [(f(13, 4), f(7, 2), 57), (f(29, 8), f(15, 4), 59)]
    );
    assert_eq!(events(1), [(f(3, 1), f(7, 2), 60), (f(7, 2), f(15, 4), 64)]);
    let prefix = source.strip_suffix("piece;\n").unwrap();
    let peak = run(&format!(
        "{prefix}orchestrate_layers([[held, [1, 1]], [lower, [1, 1]]], [[g3, d4], [b3, g4]], 1);"
    ))
    .unwrap_err();
    assert!(peak.to_string().contains("At 1/4, 2 simultaneous players"));
    let blocked = run(&format!(
        "{prefix}orchestrate_layers([[held, [1, 1]], [lower, [1, 1]]], [[g3, d4], [d4, g4]], 2);"
    ))
    .unwrap_err();
    assert!(blocked
        .to_string()
        .contains("No assignment fits the holds and registers at 1/4"));
}

#[test]
fn tonal_analysis_distinguishes_declared_keys_local_evidence_and_key_changes() {
    let source = include_str!("../../tests/fixtures/workspace/overlapping-lines.carmen")
        .strip_suffix("piece;\n")
        .unwrap();
    let expected = r#"[[1, "0/1", "1/4", "1/2", "perfect authentic", "C major", "declared"],
        [1, "3/4", "1/1", "3/2", "perfect authentic", "G major", "local"],
        [1, "7/4", "2/1", "5/2", "perfect authentic", "D major", "key change"]];"#;
    assert_eq!(
        run(&format!("{source}tonality;")).unwrap(),
        run(expected).unwrap()
    );
    let without_approach = source.replace("(a3, c4, e4)", "(eb3, f4, c5)");
    let Value::List(candidates) = run(&format!("{without_approach}tonality;")).unwrap() else {
        panic!("Expected candidates");
    };
    assert_eq!(candidates.len(), 2);
}

#[test]
fn tonal_cadence_waits_for_a_held_dissonance_to_resolve() {
    let input = r#"let piece = score { @key_signature "C"; timeline {
        part "Keyboard" { 1/4 (g3, b3, d4); 1/2 (c3, e4, g4); };
        part "Upper" { 5/16 f4; 7/16 c5; };
    }; };"#;
    let expected = r#"[[1, "0/1", "5/16", "3/4", "perfect authentic", "C major", "declared"]];"#;
    assert_eq!(
        run(&format!("{input}tonal_cadences(piece);")).unwrap(),
        run(expected).unwrap()
    );
    assert_eq!(
        run(&format!("{input}cadence_candidates(piece);")).unwrap(),
        Value::List(vec![])
    );
}

#[test]
fn ensemble_boundaries_count_nearby_voice_endings_against_voices_still_holding() {
    let source = r#"let score_value = score { timeline {
        part "Upper" { 1/4 c4; 1/8 ~; 1/8 e4; 1/2 ~; };
        part "Lower" { 1/8 ~; 1/4 f4; 1/4 ~; 1/8 c4; };
        part "Held" { 1/1 g3; };
    }; };"#;
    let rows = |suffix| run(&format!("{source}{suffix}")).unwrap();
    assert_eq!(
        rows("ensemble_boundaries(score_value);"),
        run(r#"[[1, "0/1", "1/4", "3/8", 2, 3]];"#).unwrap()
    );
    assert_eq!(
        rows("ensemble_boundaries(score_value, tolerance=1/16);"),
        Value::List(vec![])
    );
    let four_voices = source.replace(
        "part \"Held\" { 1/1 g3; };",
        "part \"Held\" { 1/1 g3; }; part \"Also held\" { 7/8 d3; };",
    );
    let Value::List(boundaries) =
        run(&format!("{four_voices}ensemble_boundaries(score_value);")).unwrap()
    else {
        panic!("Expected boundaries");
    };
    assert!(boundaries.iter().all(|row| match row {
        Value::List(fields) => fields[2] != Value::String("1/4".into()),
        _ => false,
    }));
}

#[test]
fn compressed_musicxml_uses_the_declared_partwise_score() {
    use std::io::Write;
    use zip::write::SimpleFileOptions;

    let path = std::env::temp_dir().join(format!(
        "carmen-compressed-score-{}.mxl",
        std::process::id()
    ));
    let Value::Score(score) = run(include_str!(
        "../../tests/fixtures/workspace/quartet-revision.carmen"
    ))
    .unwrap() else {
        panic!("Expected quartet")
    };
    let mut xml = Vec::new();
    MusicXmlExporter {}.export(&score, &mut xml).unwrap();
    let create = |root: &str| {
        let mut zip = zip::ZipWriter::new(std::fs::File::create(&path).unwrap());
        let deflated =
            SimpleFileOptions::default().compression_method(zip::CompressionMethod::Deflated);
        zip.start_file("META-INF/container.xml", deflated).unwrap();
        write!(
            zip,
            "<container><rootfiles><rootfile full-path=\"{root}\"/></rootfiles></container>"
        )
        .unwrap();
        zip.start_file("Score/quartet.musicxml", deflated).unwrap();
        zip.write_all(&xml).unwrap();
        zip.finish().unwrap();
    };
    create("Score/quartet.musicxml");
    let file = carmen_lang::musicxml_import::import_musicxml_file(&path).unwrap();
    let plain =
        carmen_lang::musicxml_import::import_musicxml(std::str::from_utf8(&xml).unwrap()).unwrap();
    assert_eq!(file.source, plain.source);
    assert_eq!(file.warnings, plain.warnings);
    create("../quartet.musicxml");
    let error = carmen_lang::musicxml_import::import_musicxml_file(&path)
        .err()
        .unwrap();
    std::fs::remove_file(path).unwrap();
    assert!(error.contains("primary score path"), "{error}");
}

#[test]
fn project_experiments_keep_comments_and_work_with_include_bindings() {
    let entry = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures/controls-study/Study.carmen");
    let project = carmen_lang::project::ProjectSource::load(&entry).unwrap();
    let source = carmen_lang::editor::experiment_source(
        &project.source,
        "answer_interval + 1 // preserve the comment",
    )
    .unwrap();
    let full =
        carmen_lang::editor::experiment_source(&project.source, "answer_interval; // default")
            .unwrap();
    let (Value::Number(trial), Value::Number(initial)) =
        (run(&source).unwrap(), run(&full).unwrap())
    else {
        panic!("Expected two control values")
    };
    assert_eq!(trial, initial + 1.0);
    assert!(carmen_lang::editor::experiment_source(&project.source, "// only a comment").is_err());
}

#[test]
fn counterpoint_honors_fixed_notes_and_rejects_parallel_fifths() {
    let Value::List(notes) = run("counterpoint([c4, d4], [g4, [a4, b4]], 5);").unwrap() else {
        panic!("Expected a line");
    };
    assert_eq!(notes, [run("g4;").unwrap(), run("b4;").unwrap()]);
    let error = run("counterpoint([c4, d4], [g4, a4], 5);").unwrap_err();
    assert!(error.source.to_string().contains("note 2"));
    assert_eq!(
        run("counterpoint([c4], [d4], 5, intervals=[2]);").unwrap(),
        Value::List(vec![run("d4;").unwrap()])
    );
}

#[test]
fn harmonize_ranks_complete_alternatives_while_preserving_the_bass_and_cadence() {
    let source = include_str!("../../tests/fixtures/workspace/harmony-study.carmen");
    let mut solutions = Vec::new();
    let mut costs = Vec::new();
    for alternative in 1..=4 {
        let controls = BTreeMap::from([("solution".to_owned(), alternative)]);
        let Value::Score(score) = run_with_controls(source, &controls).unwrap() else {
            panic!("Expected a four-part score");
        };
        let performance = Performance::from_score(&score).unwrap();
        let [soprano, alto, tenor, bass] = performance.tracks.as_slice() else {
            panic!("Expected four voices");
        };
        for track in &performance.tracks {
            assert_eq!(track.notes.len(), 8, "{}", track.name);
            for (bar, note) in track.notes.iter().enumerate() {
                assert_eq!(
                    note.start,
                    carmen_lang::common::fraction::Fraction::new(bar as u32, 1)
                );
            }
        }
        assert_eq!(
            bass.notes.iter().map(|note| note.midi).collect::<Vec<_>>(),
            [48, 45, 53, 55, 45, 53, 55, 48]
        );
        assert_eq!(
            [
                soprano.notes[0].midi,
                soprano.notes[6].midi,
                soprano.notes[7].midi
            ],
            [67, 74, 72]
        );
        let notes: Vec<_> = (0..8)
            .map(|bar| [bass, tenor, alto, soprano].map(|track| i32::from(track.notes[bar].midi)))
            .collect();
        for &[bass, tenor, alto, soprano] in &notes {
            assert!((1..=19).contains(&(tenor - bass)));
            assert!((1..=12).contains(&(alto - tenor)));
            assert!((1..=12).contains(&(soprano - alto)));
        }
        let mut cost = 0;
        for pair in notes.windows(2) {
            let (from, to) = (pair[0], pair[1]);
            for lower in 0..4 {
                let step = to[lower] - from[lower];
                assert!(step.abs() <= 12);
                cost += step.abs();
                for upper in lower + 1..4 {
                    let old = (from[upper] - from[lower]) % 12;
                    let new = (to[upper] - to[lower]) % 12;
                    assert!(
                        !matches!(old, 0 | 7)
                            || old != new
                            || step == 0
                            || step.signum() != (to[upper] - from[upper]).signum()
                    );
                }
            }
        }
        assert!(!solutions.contains(&notes));
        solutions.push(notes);
        costs.push(cost);
    }
    assert!(costs.is_sorted());
}

#[test]
fn harmonize_explains_which_rule_blocks_a_locked_progression() {
    let inputs = "let ranges = [(c2, c4), (c3, g4), (c4, a4), (c4, e5)];
        let chords = [(c4, e4, g4), (d4, f4, a4)];
        let locks = [[c3, g3, e4, c5], [d3, a3, f4, d5]];";
    for (call, expected) in [
        (
            "harmonize(chords, ranges, fixed=locks);",
            "Bar 2: all reachable connections within the leap limit contain parallel",
        ),
        (
            "harmonize(chords, ranges, fixed=locks, max_leap=1);",
            "Bar 2: no reachable voicing fits the maximum leap",
        ),
        (
            "harmonize(chords, ranges, fixed=locks, spacing=[6, 12, 12]);",
            "Bar 1: a complete ordered voicing exceeds the spacing limits",
        ),
        (
            "harmonize([(c4, e4, g4)], ranges, fixed=[[d3, ~, ~, ~]]);",
            "Bar 1: fixed bass d3 is outside the chord",
        ),
        (
            "harmonize([(c4, e4, g4)], ranges, fixed=[[c3, g3, e4, c5]], alternative=2);",
            "Only 1 distinct harmonization",
        ),
    ] {
        let error = run(&format!("{inputs} {call}"))
            .unwrap_err()
            .source
            .to_string();
        assert!(error.contains(expected), "{error}");
    }
}

#[test]
fn tuning_reaches_notation_xml_round_trip_and_independent_midi_bends() {
    let Value::Score(score) =
        run("score { timeline { part { 1/2 (c4, tune(c4, 50)); }; }; };").unwrap()
    else {
        panic!("Expected score");
    };
    assert_eq!(run("pi(c4, tune(c4, 50));").unwrap(), Value::Number(0.5));
    assert_eq!(
        run("edo(c4, 1, 24);").unwrap(),
        run("tune(c4, 50);").unwrap()
    );
    assert_eq!(
        run("tune(c4, 50) |> transpose(2);").unwrap(),
        run("tune(d4, 50);").unwrap()
    );
    let mut xml = Vec::new();
    MusicXmlExporter {}.export(&score, &mut xml).unwrap();
    let xml = String::from_utf8(xml).unwrap();
    assert!(
        xml.contains("<alter>0.5</alter>")
            && xml.contains("<accidental>quarter-sharp</accidental>")
    );
    let imported = carmen_lang::musicxml_import::import_musicxml(&xml).unwrap();
    let Value::Score(imported) = run(&imported.source).unwrap() else {
        panic!("Expected imported score")
    };
    let performance = Performance::from_score(&imported).unwrap();
    assert_eq!(
        performance.tracks[0]
            .notes
            .iter()
            .map(|note| note.pitch.sounding_cents())
            .collect::<Vec<_>>(),
        [6000, 6050]
    );
    let mut lilypond = Vec::new();
    LilyPondExporter {}.export(&score, &mut lilypond).unwrap();
    let lilypond = String::from_utf8(lilypond).unwrap();
    assert!(lilypond.contains("cih'") && !lilypond.contains("carmen-cent-accidental"));
    let mut midi = Vec::new();
    MidiExporter.export(&score, &mut midi).unwrap();
    assert!(midi.windows(3).any(|bytes| bytes == [0xe1, 0, 80]));
    assert!(midi.windows(3).any(|bytes| bytes == [0x90, 60, 64]));
    assert!(midi.windows(3).any(|bytes| bytes == [0x91, 60, 64]));
}

#[test]
fn eighth_tone_chords_keep_spelling_and_independent_bends() {
    let Value::Score(score) = run(
        "score { timeline { part { 1/4 (tune(c4, -25), tune(e4, 25)); 1/4 tune(css4, -25); }; }; };",
    ).unwrap() else { panic!("Expected score") };
    let mut xml = Vec::new();
    MusicXmlExporter {}.export(&score, &mut xml).unwrap();
    let xml = String::from_utf8(xml).unwrap();
    assert!(xml.contains("<alter>-0.25</alter>") && xml.contains("<alter>1.75</alter>"));
    let imported = carmen_lang::musicxml_import::import_musicxml(&xml).unwrap();
    let Value::Score(imported) = run(&imported.source).unwrap() else {
        panic!("Expected score")
    };
    let imported = Performance::from_score(&imported).unwrap();
    let notes = &imported.tracks[0].notes;
    assert_eq!(
        notes
            .iter()
            .map(|note| (note.pitch.written().0, note.pitch.sounding_cents()))
            .collect::<Vec<_>>(),
        [('c', 5975), ('e', 6425), ('c', 6175)]
    );

    let mut midi = Vec::new();
    MidiExporter.export(&score, &mut midi).unwrap();
    assert!(midi.windows(3).any(|event| event == [0xe0, 0, 56]));
    assert!(midi.windows(3).any(|event| event == [0xe1, 0, 72]));
    assert!(midi.windows(3).any(|event| event == [0x90, 60, 64]));
    assert!(midi.windows(3).any(|event| event == [0x91, 64, 64]));

    let Value::Score(off_grid) =
        run("score { timeline { part { 1/4 tune(c4, 24); }; }; };").unwrap()
    else {
        panic!("Expected score")
    };
    let mut lilypond = Vec::new();
    LilyPondExporter {}
        .export(&off_grid, &mut lilypond)
        .unwrap();
    let lilypond = String::from_utf8(lilypond).unwrap();
    assert!(lilypond.contains("carmen-cent-accidental"));
    assert!(lilypond.contains("$(ly:make-pitch 0 0 24/200)"));
    assert!(!lilypond.contains("\\midi"));
}

#[test]
fn all_function_lab_studies_produce_auditionable_music() {
    let studies: Vec<serde_json::Value> = serde_json::from_str(&function_studies_json()).unwrap();
    for study in studies {
        let source = study["source"].as_str().unwrap();
        let value = run(source).unwrap_or_else(|error| panic!("{}: {:?}", study["name"], error));
        let score = audition_score(&value).unwrap_or_else(|| panic!("{} is silent", study["name"]));
        assert!(
            !Performance::from_score(&score).unwrap().tracks[0]
                .notes
                .is_empty(),
            "{study}"
        );
    }
}

#[test]
fn spectral_analysis_finds_off_grid_peaks_in_a_stereo_selection() {
    use std::f32::consts::TAU;
    let file = std::env::temp_dir().join(format!("carmen-spectrum-{}.wav", std::process::id()));
    let mut wav = hound::WavWriter::create(
        &file,
        hound::WavSpec {
            channels: 2,
            sample_rate: 8000,
            bits_per_sample: 32,
            sample_format: hound::SampleFormat::Float,
        },
    )
    .unwrap();
    for frame in 0..6400 {
        let time = frame as f32 / 8000.0;
        let signal = if time < 0.2 {
            0.0
        } else {
            0.55 * (TAU * 460.1 * time).sin() + 0.24 * (TAU * 713.4 * time).sin()
        };
        wav.write_sample(signal).unwrap();
        wav.write_sample(-signal).unwrap();
    }
    wav.finalize().unwrap();
    assert!(carmen_lang::spectrum::analyze_wav(&file, 0.0, 0.18, 2).is_err());
    assert!(carmen_lang::spectrum::analyze_wav(&file, 0.7, 0.2, 2).is_err());
    let partials = carmen_lang::spectrum::analyze_wav(&file, 0.2, 0.5, 6).unwrap();
    let settings = carmen_lang::spectrum::SequenceSettings {
        start: 0.0,
        window: 0.2,
        hop: 0.2,
        frames: 4,
        peaks: 2,
        quarter_tones: true,
    };
    let frames = carmen_lang::spectrum::analyze_sequence(&file, settings).unwrap();
    let data = std::process::Command::new(env!("CARGO_BIN_EXE_carmen"))
        .arg("--spectrum-sequence")
        .arg(&file)
        .args(["0", "0.2", "0.2", "4", "2", "data"])
        .output()
        .unwrap();
    std::fs::remove_file(&file).unwrap();
    assert!(data.status.success(), "{:?}", data.stderr);
    let data = String::from_utf8(data.stdout).unwrap();
    assert_eq!(data, carmen_lang::spectrum::frame_data_source(&frames));
    assert!(!data.contains("score "));
    let track = run(&format!(
        "{data}\nspectral_voice(spectral_frames, 1, 1/4, cents=25);"
    ))
    .unwrap();
    let track = Performance::from_score(&audition_score(&track).unwrap()).unwrap();
    assert_eq!(
        track.length,
        carmen_lang::common::fraction::Fraction::new(1, 1)
    );
    let notes = &track.tracks[0].notes;
    assert_eq!(notes.len(), 3);
    assert_eq!(
        notes[0].start,
        carmen_lang::common::fraction::Fraction::new(1, 4)
    );
    assert_eq!(notes[0].pitch.sounding_cents(), 6975);
    assert!(run(&format!(
        "{data}\nspectral_voice(spectral_frames, 99, 1/4);"
    ))
    .is_err());
    assert_eq!(partials.len(), 2, "{partials:?}");
    assert!((partials[0].hz - 460.1).abs() < 0.25, "{partials:?}");
    assert!((partials[1].hz - 713.4).abs() < 0.25, "{partials:?}");
    assert!((partials[0].dbfs + 5.2).abs() < 0.25, "{partials:?}");
    assert!(frames[0].partials.is_empty());
    assert_eq!(frames[1].partials[0].0, frames[3].partials[0].0);
    let source = carmen_lang::spectrum::sequence_source(&frames, true);
    let Value::Score(score) = run(&source).unwrap() else {
        panic!("Expected spectral sequence")
    };
    assert_eq!(
        Performance::from_score(&score).unwrap().tracks[0].notes[0].start,
        carmen_lang::common::fraction::Fraction::new(1, 8)
    );
    use carmen_lang::spectrum::PitchGrid;
    for grid in [
        PitchGrid::NearestCent,
        PitchGrid::QuarterTone,
        PitchGrid::EighthTone,
    ] {
        let source = carmen_lang::spectrum::chord_source(&partials, grid);
        let Value::Score(score) = run(&source).unwrap() else {
            panic!("Expected spectral score")
        };
        let performance = Performance::from_score(&score).unwrap();
        assert_eq!(performance.tracks[0].notes.len(), 2);
        assert!(performance.tracks[0]
            .notes
            .iter()
            .all(|note| note.pitch.cents() % i16::from(grid as u8) == 0));
        if grid == PitchGrid::EighthTone {
            assert_eq!(performance.tracks[0].notes[0].pitch.sounding_cents(), 6975);
            let mut lilypond = Vec::new();
            LilyPondExporter {}.export(&score, &mut lilypond).unwrap();
            assert!(String::from_utf8(lilypond)
                .unwrap()
                .contains("$(ly:make-pitch"));
        }
    }
}

#[test]
fn spectral_trio_remaps_one_rhythm_and_reopens_identically() {
    use carmen_lang::{common::fraction::Fraction, project::ProjectSource};
    use std::path::Path;

    let file = Path::new(env!("CARGO_MANIFEST_DIR")).join("examples/spectral-trio/Trio.carmen");
    let take = |setting| {
        let source = ProjectSource::load(&file).unwrap();
        let Value::Score(score) = run_with_controls(
            &source.source,
            &BTreeMap::from([("staggered".into(), setting)]),
        )
        .unwrap() else {
            panic!("Expected the spectral trio");
        };
        let mut midi = Vec::new();
        MidiExporter {}.export(&score, &mut midi).unwrap();
        (Performance::from_score(&score).unwrap(), midi)
    };
    let (even, midi) = take(0);
    let (staggered, different_midi) = take(1);
    assert_ne!(midi, different_midi);
    assert_eq!(take(0).1, midi);
    assert_eq!(take(1).1, different_midi);
    assert_eq!(even.length, Fraction::new(8, 1));
    assert_eq!(staggered.length, even.length);
    assert_eq!(even.tracks.len(), 3);
    for (before, after) in even.tracks.iter().zip(&staggered.tracks) {
        assert_eq!(before.name, after.name);
        assert_eq!(before.notes.len(), 16);
        assert_eq!(after.notes.len(), before.notes.len());
        for (original, revised) in before.notes.iter().zip(&after.notes) {
            assert_eq!(original.pitch, revised.pitch);
            assert_eq!(original.velocity, revised.velocity);
            if before.name != "Clarinet" {
                assert_eq!(original.start, revised.start);
                assert_eq!(original.end, revised.end);
            }
        }
        if before.name == "Clarinet" {
            assert_eq!(before.notes[1].start, Fraction::new(1, 2));
            assert_eq!(after.notes[1].start, Fraction::new(1, 4));
        }
    }
}

#[test]
fn scala_duet_keeps_independent_references_and_exact_cent_spelling() {
    use carmen_lang::project::ProjectSource;
    use std::path::Path;

    let directory = Path::new(env!("CARGO_MANIFEST_DIR")).join("examples/scala-duet");
    let data = std::process::Command::new(env!("CARGO_BIN_EXE_carmen"))
        .arg("--import-scala")
        .arg(directory.join("19-edo.scl"))
        .output()
        .unwrap();
    assert!(data.status.success(), "{:?}", data.stderr);
    assert_eq!(
        data.stdout,
        std::fs::read(directory.join("Tuning.carmen")).unwrap()
    );

    let source = ProjectSource::load(&directory.join("Duet.carmen")).unwrap();
    let Value::Score(score) = run(&source.source).unwrap() else {
        panic!("Expected the tuning duet")
    };
    let cents = |score| {
        let playback = Performance::from_score(score).unwrap();
        playback
            .tracks
            .iter()
            .map(|part| {
                part.notes
                    .iter()
                    .map(|note| note.pitch.sounding_cents())
                    .collect::<Vec<_>>()
            })
            .collect::<Vec<_>>()
    };
    let written = cents(&score);
    assert_eq!(written[0], [6868, 7058, 7247, 7563, 7437, 7247, 7058, 6868]);
    assert_eq!(written[1], [5700, 6100, 6400, 6900]);
    let hz = 440.0 * 2.0_f64.powf((f64::from(written[0][0]) - 6900.0) / 1200.0);
    assert!((hz - 432.0).abs() < 0.13);
    let mut xml = Vec::new();
    MusicXmlExporter {}.export(&score, &mut xml).unwrap();
    let imported =
        carmen_lang::musicxml_import::import_musicxml(&String::from_utf8(xml).unwrap()).unwrap();
    let Value::Score(reopened) = run(&imported.source).unwrap() else {
        panic!("Expected an editable tuning duet")
    };
    assert_eq!(cents(&reopened), written);
}

#[test]
fn constrain_an_imported_quartet_without_rewriting_unselected_notes() {
    let Value::Score(original) = run(&format!(
        "{}\noriginal;",
        include_str!("../../tests/fixtures/scoped-quartet/Original.carmen")
    ))
    .unwrap() else {
        panic!("Expected the quartet")
    };
    let mut xml = Vec::new();
    MusicXmlExporter {}.export(&original, &mut xml).unwrap();
    let editable =
        carmen_lang::musicxml_import::import_musicxml(&String::from_utf8(xml).unwrap()).unwrap();
    let (_, revision) = include_str!("../../tests/fixtures/scoped-quartet/Revise.carmen")
        .split_once('\n')
        .unwrap();
    let project = format!("let original = {}\n{revision}", editable.source);
    let take = |setting| {
        let Value::Score(score) =
            run_with_controls(&project, &BTreeMap::from([("realization".into(), setting)]))
                .unwrap()
        else {
            panic!("Expected a complete realization of the quartet")
        };
        Performance::from_score(&score).unwrap()
    };
    let before = take(0);
    let mut alternatives = Vec::new();
    for rank in 1..=4 {
        let after = take(rank);
        assert_eq!(before.length, after.length);
        assert_eq!(before.tempos, after.tempos);
        assert_eq!(before.meters, after.meters);
        let mut changed = Vec::new();
        for (voice, (a, b)) in before.tracks.iter().zip(&after.tracks).enumerate() {
            assert_eq!(a.name, b.name);
            assert_eq!(a.notes.len(), b.notes.len());
            for (step, (a, b)) in a.notes.iter().zip(&b.notes).enumerate() {
                assert_eq!(
                    (a.start, a.end, a.sounding_end, a.velocity),
                    (b.start, b.end, b.sounding_end, b.velocity)
                );
                if (voice, step) == (1, 2) || (voice, step) == (2, 3) {
                    assert_ne!(a.pitch, b.pitch);
                    changed.push(b.pitch.sounding_cents());
                } else {
                    assert_eq!(a.pitch.source(), b.pitch.source());
                }
            }
        }
        assert!(!alternatives.contains(&changed));
        alternatives.push(changed);
    }
    assert_eq!(
        run(&format!("{project}\noriginal_issues;"))
            .unwrap()
            .to_string(),
        r#"[[1, "avoid_bass_octave"]]"#
    );
    let error = run(&format!(
        "{project}\ndef keep_unison(step, before, row) {{ at(row, 0) == at(row, 1); }};\nsolve_grid(choices, [keep_unison]);"
    )).unwrap_err();
    assert!(error.to_string().contains("keep_unison"));
}

#[test]
fn pitch_grid_selects_one_staff_voice_in_the_requested_movement() {
    let source = r#"
        let original = score {
            movement "Opening" { timeline { part "Piano" { 1/1 c4; }; }; };
            movement "Answer" { timeline { part "Piano" {
                staff 0 { 1/2 [d4, e4]; };
                staff 1 { 1/2 [g3, a3]; };
            }; }; };
        };
        let lower = [["Piano", 1, 1]];
    "#;
    let excerpt = run(&format!(
        "{source}score_pitch_grid(original, lower, 1, 1, movement_number=2);"
    ))
    .unwrap();
    assert_eq!(excerpt.to_string(), "[[g3], [a3]]");
    let revised = run(&format!(
        "{source}
        let result = with_score_pitch_grid(original, lower, 1, 1, [[fs3], [bb3]], movement_number=2);
        [score_pitch_grid(result, lower, 1, 1, movement_number=2),
         score_pitch_grid(result, [[\"Piano\", 0, 1]], 1, 1, movement_number=2),
         score_pitch_grid(result, [\"Piano\"], 1, 1)];"
    ))
    .unwrap();
    assert_eq!(
        revised.to_string(),
        "[[[f#3], [bb3]], [[d4], [e4]], [[c4]]]"
    );
}

#[test]
fn rank_realizations_without_changing_independent_rhythms_or_ties() {
    let source = include_str!("../../examples/suspension-study.carmen");
    let take = |setting| {
        let Value::Score(score) =
            run_with_controls(source, &BTreeMap::from([("realization".into(), setting)])).unwrap()
        else {
            panic!("Expected the complete suspension study")
        };
        score
    };
    let before = Performance::from_score(&take(0)).unwrap();
    let states = run(&format!("{source}\npositions;")).unwrap().to_string();
    assert!(states.contains(r#"[2, 1.5, [f2, a3, a3, a4], ["hold", "attack", "hold", "hold"]]"#));
    assert!(states.contains(r#"[3, 2, [g2, ~, b3, d5], ["hold", "release", "attack", "hold"]]"#));
    let mut realized = Vec::new();
    for rank in 1..=3 {
        let score = take(rank);
        let after = Performance::from_score(&score).unwrap();
        assert_eq!(before.length, after.length);
        assert_eq!(before.tempos, after.tempos);
        assert_eq!(before.meters, after.meters);
        let mut changed = Vec::new();
        for (track, (a, b)) in before.tracks.iter().zip(&after.tracks).enumerate() {
            assert_eq!(a.notes.len(), b.notes.len());
            for (original, revised) in a.notes.iter().zip(&b.notes) {
                assert_eq!(
                    (
                        original.start,
                        original.end,
                        original.sounding_end,
                        original.velocity
                    ),
                    (
                        revised.start,
                        revised.end,
                        revised.sounding_end,
                        revised.velocity
                    ),
                );
                if original.pitch.source() != revised.pitch.source() {
                    assert!([1, 2].contains(&track));
                    assert!((1.0..4.0).contains(&original.start.to_f64()));
                    changed.push((track, original.start, revised.pitch.source()));
                }
            }
        }
        assert!(!changed.is_empty());
        assert!(!realized.contains(&changed));
        realized.push(changed);
        let alto = &after.tracks[1].notes;
        assert_eq!((alto[2].start.to_f64(), alto[2].end.to_f64()), (1.5, 2.25));
        assert_eq!(
            alto[2..5]
                .iter()
                .map(|note| note.pitch.source())
                .collect::<Vec<_>>(),
            ["c4", "b3", "c4"]
        );
        let mut xml = Vec::new();
        MusicXmlExporter {}.export(&score, &mut xml).unwrap();
        let xml = String::from_utf8(xml).unwrap();
        assert!(xml.contains(r#"<tie type="start""#));
        assert!(xml.contains(r#"<tie type="stop""#));
        let imported = carmen_lang::musicxml_import::import_musicxml(&xml).unwrap();
        let Value::Score(reopened) = run(&imported.source).unwrap() else {
            panic!("Expected the engraved realization to remain editable")
        };
        let held = &Performance::from_score(&reopened).unwrap().tracks[1].notes[2];
        assert_eq!(
            (held.start, held.end, held.pitch),
            (alto[2].start, alto[2].end, alto[2].pitch)
        );
    }
}

#[test]
fn passage_rules_cannot_change_pitch_during_a_hold() {
    let source = r#"
        let written = score {
            @time_signature 3/8;
            timeline {
                part "Lower" { 1/16 c3; 5/16 d3; };
                part "Upper" { 3/8 e4; };
            };
        };
        def impossible_hold(step, previous, current) {
            if (step == 1) { at(current, 1) == e4; } else { at(current, 1) == f4; };
        };
        solve_passage(written, ["Lower", "Upper"], 1, 1, [~, [e4, f4]], [impossible_hold]);
    "#;
    let error = run(source).unwrap_err().source.to_string();
    assert!(error.contains("Bar 1, beat 3/2"), "{error}");
    assert!(error.contains("impossible_hold"), "{error}");
}

#[test]
fn passage_keeps_notes_that_cross_either_selection_boundary() {
    let source = r#"
        let written = score {
            @time_signature 4/4;
            movement "Prelude" { timeline { part "Alto" { 1/1 g4; }; }; };
            movement "Answer" { timeline {
                part "Alto" { 3/2 db4; 1/4 e4; 3/4 fs4; 1/2 a4; };
            }; };
        };
        let voices = ["Alto"];
        let inside = score_passage(written, voices, 2, 2, movement_number=2);
        let revised = solve_passage(written, voices, 2, 2, [(ab4, bb4)], [], movement_number=2);
        [inside, score_passage(revised, voices, 1, 3, movement_number=2),
         score_passage(revised, voices, 1, 1)];
    "#;
    let result = run(source).unwrap().to_string();
    assert!(result.contains(r#"[2, 1, [db4], ["hold"]]"#), "{result}");
    assert!(result.contains(r#"[2, 3, [ab4], ["attack"]]"#), "{result}");
    assert!(result.contains(r#"[3, 1, [f#4], ["hold"]]"#), "{result}");
    assert!(
        result.ends_with(r#"[[1, 1, [g4], ["attack"]]]]"#),
        "{result}"
    );
}

#[test]
fn combine_weighted_choices_sieves_and_symbolic_rewrites() {
    assert_eq!(
        run("sieve([[3, 0], [2, 1]], 6);").unwrap().to_string(),
        "[true, true, false, true, false, true]"
    );
    assert_eq!(
        run("sieve([[3, 0], [2, -1]], 6, intersect=true);")
            .unwrap()
            .to_string(),
        "[false, false, false, true, false, false]"
    );
    assert_eq!(
        run(r#"rewrite_symbols(["A"], [["A", ["A", "B"]], ["B", ["A"]]], 4);"#)
            .unwrap()
            .to_string(),
        r#"["A", "B", "A", "A", "B", "A", "B", "A"]"#
    );
    let draw = |seed| {
        run(&format!(
            "weighted_choices([c4, d4, e4], [0, 3, 2], 24, {seed});"
        ))
        .unwrap()
    };
    assert_eq!(draw(71), draw(71));
    assert_ne!(draw(71), draw(72));
    assert!(!draw(71).to_string().contains("c4"));
    assert!(run("weighted_choices([c4], [0], 1, 2);").is_err());
    assert!(run(r#"rewrite_symbols(["A"], [["A", ["A", "A"]]], 20);"#).is_err());
    let draft = include_str!("../../tests/fixtures/workspace/recurrence-study.carmen");
    let take = |seed| {
        let Value::Score(score) =
            run_with_controls(draft, &BTreeMap::from([("seed".into(), seed)])).unwrap()
        else {
            panic!("Expected a scored recurrence study")
        };
        Performance::from_score(&score).unwrap()
    };
    let a = take(17);
    let b = take(19);
    let projection = |p: &Performance| {
        p.tracks[0]
            .notes
            .iter()
            .map(|note| (note.start, note.pitch))
            .collect::<Vec<_>>()
    };
    assert_eq!(projection(&a), projection(&take(17)));
    assert_ne!(projection(&a), projection(&b));
    assert_eq!(
        a.tracks[0]
            .notes
            .iter()
            .map(|note| note.start)
            .collect::<Vec<_>>(),
        b.tracks[0]
            .notes
            .iter()
            .map(|note| note.start)
            .collect::<Vec<_>>()
    );
}

#[test]
fn soundfont_presets_follow_the_selected_player_and_keep_tuned_audio_seekable() {
    use carmen_lang::audio::AudioRender;
    use std::path::PathBuf;

    // Original test bank. Its first preset is a sine and the second has a strong third harmonic.
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/workspace");
    assert_eq!(
        carmen_lang::soundfont::presets(&root.join("audition-test.sf2")).unwrap(),
        [(0, 1, "Warm Sine".into()), (0, 2, "Bright Reed".into())]
    );
    let source = r#"
        return score { timeline {
            part "Keyboard" { @player "Keys 1"; 1/1 tune(a4, 25); };
            part "Keyboard" { @player "Keys 2"; 1/1 tune(a4, 25); };
        }; };
        @soundfont (1, "Keys 1", "audition-test.sf2", 0, 1);
        @soundfont (1, "Keys 2", "audition-test.sf2", 0, 2);
    "#;
    let Value::Score(score) = run(source).unwrap() else {
        panic!("Expected a playable score")
    };
    let performance = Performance::from_score(&score).unwrap();
    let render = |index| {
        AudioRender::in_project(
            &score,
            &performance,
            0.0..1.0,
            |part| part == index,
            Some(&root),
        )
        .unwrap()
    };
    let a = render(0);
    let b = render(1);
    let samples = |render: &AudioRender, start, count| {
        let (mut left, mut right) = (vec![0.0; count], vec![0.0; count]);
        assert_eq!(render.fill(start, &mut left, &mut right), count);
        left
    };
    let first = samples(&a, 4400, 22_050);
    let second = samples(&b, 4400, 22_050);
    let energy = |signal: &[f32], hz: f64| {
        let step = hz * std::f64::consts::TAU / 44100.0;
        let (real, imag) =
            signal
                .iter()
                .enumerate()
                .fold((0.0, 0.0), |(real, imag), (n, &sample)| {
                    let (sin, cos) = (n as f64 * step).sin_cos();
                    (
                        real + f64::from(sample) * cos,
                        imag + f64::from(sample) * sin,
                    )
                });
        real.hypot(imag)
    };
    let tuned = 440.0 * 2.0_f64.powf(0.25 / 12.0);
    assert!(energy(&first, tuned) > 10.0 * energy(&first, 440.0));
    assert!(energy(&second, 3.0 * tuned) > 20.0 * energy(&first, 3.0 * tuned));
    assert_eq!(samples(&a, 4500, 212), first[100..312]);
    assert_eq!(samples(&a, 4777, 37), first[377..414]);
    assert_eq!(samples(&a, 4400, 22_050), first);

    let part = score.player_part(1, 2).unwrap();
    let part_performance = Performance::from_score(&part).unwrap();
    let export =
        AudioRender::in_project(&part, &part_performance, 0.0..1.0, |_| true, Some(&root)).unwrap();
    assert_eq!(samples(&export, 4400, 22_050), second);

    let Value::Score(invalid) = run(&source.replace("0, 1);", "0, 3);")).unwrap() else {
        panic!("Expected a score")
    };
    assert!(
        AudioRender::in_project(&invalid, &performance, 0.0..1.0, |_| true, Some(&root))
            .err()
            .unwrap()
            .source
            .to_string()
            .contains("no bank 0, program 3")
    );
    assert!(run(r#"score { timeline { part "Keys" { 1/4 a4; }; }; }; @soundfont (1, "Keys", "../private.sf2", 0, 1);"#).is_err());
}

#[test]
fn ensemble_studies_keep_distinct_players_and_a_shared_ending() {
    for (source, programs, length) in [
        (
            include_str!("../../examples/mallet-trio.carmen"),
            &[9, 11, 12][..],
            7.0,
        ),
        (
            include_str!("../../examples/string-quartet.carmen"),
            &[40, 40, 41, 42],
            6.0,
        ),
        (
            include_str!("../../examples/wind-quintet.carmen"),
            &[73, 68, 71, 60, 70],
            6.0,
        ),
    ] {
        let Value::Score(score) = run(source).unwrap() else {
            panic!("Expected a score")
        };
        let performance = Performance::from_score(&score).unwrap();
        assert_eq!(performance.tracks.len(), programs.len());
        assert_eq!(performance.length.to_f64(), length);
        for (track, program) in performance.tracks.iter().zip(programs) {
            assert_eq!(track.programs.values().next(), Some(program));
            assert_eq!(
                track.notes.last().unwrap().end,
                performance.length,
                "{}",
                track.name
            );
        }
    }
}

#[test]
fn repertoire_preserves_the_written_lengths_and_crab_canon_reversal() {
    let play = |source| {
        let Value::Score(score) = run(source).unwrap() else {
            panic!("Expected a score")
        };
        Performance::from_score(&score).unwrap()
    };
    // Count in whole notes, including Chopin's pickup and Bach's final half bar.
    for (source, length) in [
        (include_str!("../../examples/bach-invention-1.carmen"), 21.5),
        (
            include_str!("../../examples/chopin-prelude-op28-no4.carmen"),
            25.25,
        ),
        (
            include_str!("../../examples/satie-gymnopedie-1.carmen"),
            29.25,
        ),
    ] {
        assert_eq!(play(source).length.to_f64(), length);
    }
    let canon = play(include_str!("../../examples/bach-crab-canon.carmen"));
    assert_eq!(canon.length.to_f64(), 18.0);
    let first = &canon.tracks[0].notes;
    let second = &canon.tracks[1].notes;
    assert_eq!(first.len(), second.len());
    for (a, b) in first.iter().zip(second.iter().rev()) {
        assert_eq!(a.pitch, b.pitch);
        assert_eq!(a.start + b.end, canon.length);
        assert_eq!(a.end + b.start, canon.length);
    }
}

#[test]
fn bach_chorale_keeps_the_pickup_repeat_voices_and_fermatas() {
    let Value::Score(score) = run(include_str!("../../examples/bach-bwv-269.carmen")).unwrap()
    else {
        panic!("Expected the chorale");
    };
    let performance = Performance::from_score(&score).unwrap();
    assert_eq!(performance.length.to_f64(), 21.0);
    assert_eq!(
        performance
            .tracks
            .iter()
            .map(|track| track.name.as_str())
            .collect::<Vec<_>>(),
        ["Soprano", "Alto", "Tenor", "Bass"]
    );
    assert_eq!(
        performance
            .tracks
            .iter()
            .map(|track| track.notes.len())
            .sum::<usize>(),
        300
    );
    let notes = |performance: &Performance| {
        performance
            .tracks
            .iter()
            .map(|track| {
                track
                    .notes
                    .iter()
                    .map(|note| (note.start, note.end, note.pitch))
                    .collect::<Vec<_>>()
            })
            .collect::<Vec<_>>()
    };
    let mut engraving = Vec::new();
    LilyPondExporter {}.export(&score, &mut engraving).unwrap();
    let engraving = String::from_utf8(engraving).unwrap();
    assert!(engraving.contains("short-indent = 15\\mm"));
    assert_eq!(engraving.matches("\\fermata").count(), 32);
    let mut exchanged = Vec::new();
    MusicXmlExporter.export(&score, &mut exchanged).unwrap();
    let xml = String::from_utf8(exchanged).unwrap();
    assert!(xml.contains("number=\"0\" implicit=\"yes\""));
    assert_eq!(xml.matches("<fermata/>").count(), 32);
    let imported = carmen_lang::musicxml_import::import_musicxml(&xml).unwrap();
    assert_eq!(imported.source.matches("fermata").count(), 32);
    let Value::Score(round_trip) = run(&imported.source).unwrap() else {
        panic!("Expected the imported chorale")
    };
    assert_eq!(
        notes(&Performance::from_score(&round_trip).unwrap()),
        notes(&performance)
    );
}

#[test]
fn audition_uses_instrument_names_and_programs_at_each_attack() {
    use carmen_lang::audio::{AudioRender, SAMPLE_RATE};

    let render = |source: &str| {
        let Value::Score(score) = run(source).unwrap() else {
            panic!("Expected a score")
        };
        let performance = Performance::from_score(&score).unwrap();
        AudioRender::new(
            &score,
            &performance,
            0.0..performance.length.to_f64(),
            |_| true,
        )
        .unwrap()
    };
    let instrument = |name, metadata| {
        render(&format!(
            "score {{ timeline {{ part \"{name}\" {{ {metadata} 1/2 a4; }}; }}; }};"
        ))
    };
    let window = |render: &AudioRender, from| {
        let mut left = vec![0.0; 4_410];
        let mut right = vec![0.0; left.len()];
        render.fill(from, &mut left, &mut right);
        left
    };
    let rate = SAMPLE_RATE as usize;
    let late = rate / 2;
    let piano = instrument("Piano", "");
    let cello = instrument("Cello", "");
    let flute = instrument("Flute", "");
    assert_eq!(
        window(&flute, late),
        window(&instrument("Voice", "@instrument \" Flute \";"), late)
    );
    assert_eq!(
        window(&cello, late),
        window(&instrument("Flute", "@midi_program 43;"), late)
    );
    let energy = |signal: &[f32]| signal.iter().map(|sample| sample * sample).sum::<f32>();
    assert!(energy(&window(&piano, late)) < energy(&window(&piano, rate / 20)) * 0.20);
    assert!(energy(&window(&cello, rate / 2)) > energy(&window(&cello, 0)) * 1.5);
    let third = |signal: &[f32]| {
        let step = 1320.0 * std::f64::consts::TAU / f64::from(SAMPLE_RATE);
        signal
            .iter()
            .enumerate()
            .map(|(index, &sample)| f64::from(sample) * (index as f64 * step).sin())
            .sum::<f64>()
            .abs()
    };
    assert!(third(&window(&cello, late)) > third(&window(&flute, late)) * 10.0);

    let changing = render("score { timeline { part \"Flute\" { @midi_event (1/2, \"program\", 43); 1/2 a4; 1/2 a4; }; }; };");
    assert_eq!(window(&changing, late), window(&flute, late));
    assert_eq!(window(&changing, rate + late), window(&cello, late));
    let assigned = r#"
        score { timeline { part "Lead" { @player "Solo"; @midi_program 1;
            @midi_event (0/1, "program", 5);
            @midi_event (1/2, "program", 43); 1/2 a4; 1/2 a4;
        }; }; };
        @soundfont (1, "Solo", "audition-test.sf2", 0, 2);
        @midi_program (1, "Solo", 74);
    "#;
    let selected = render(assigned);
    assert_eq!(window(&selected, late), window(&flute, late));
    assert_eq!(window(&selected, rate + late), window(&cello, late));
    assert!(run(&assigned.replace("\"Solo\", 74", "\"Unmatched\", 74")).is_err());
    assert!(run(&assigned.replace("\"Solo\", 74", "\"Solo\", 129")).is_err());
    assert_eq!(
        render(include_str!(
            "../../tests/fixtures/workspace/instrument-study.carmen"
        ))
        .frame_count(),
        rate * 5
    );
}

#[test]
fn synth_changes_partial_strength_and_preserves_audio_alignment() {
    use carmen_lang::audio::{AudioRender, SAMPLE_RATE};
    let source = include_str!("../../tests/fixtures/workspace/harmonic-envelope.carmen");
    let render = |filtered| {
        let Value::Score(score) =
            run_with_controls(source, &BTreeMap::from([("filtered".into(), filtered)])).unwrap()
        else {
            panic!("Expected the instrument study")
        };
        let performance = Performance::from_score(&score).unwrap();
        let length = performance.length.to_f64();
        let render = AudioRender::new(&score, &performance, 0.0..length, |_| true).unwrap();
        (performance, render)
    };
    let (dry_score, dry) = render(0);
    let (wet_score, wet) = render(1);
    assert_eq!(dry.frame_count(), wet.frame_count());
    assert_eq!(dry.frame_count(), SAMPLE_RATE as usize * 4);
    assert_eq!(
        dry_score.tracks[0].notes[0].start,
        wet_score.tracks[0].notes[0].start
    );
    assert_eq!(
        dry_score.tracks[0].notes[0].pitch,
        wet_score.tracks[0].notes[0].pitch
    );
    let second_partial = |render: &AudioRender, start| {
        let mut left = vec![0.0; 4410];
        let mut right = vec![0.0; left.len()];
        assert_eq!(render.fill(start, &mut left, &mut right), left.len());
        let phase_step = 880.0 * std::f64::consts::TAU / f64::from(SAMPLE_RATE);
        left.iter()
            .enumerate()
            .map(|(index, sample)| f64::from(*sample) * ((start + index) as f64 * phase_step).sin())
            .sum::<f64>()
            .abs()
    };
    let early = second_partial(&dry, 6_615);
    let late = second_partial(&dry, 66_150);
    assert!(
        late > early * 2.0,
        "The drafted harmonic target did not increase the second partial"
    );
    assert!(
        second_partial(&wet, 66_150) < late * 0.5,
        "The cutoff did not attenuate the late second partial"
    );

    assert!(run("score { timeline { part { @synth (0, 2, 2, 0, [], 0); 1/4 a4; }; }; };").is_err());
    assert!(run("score { @synth (0, 2, 1, 0, [], 0); };").is_err());
}
