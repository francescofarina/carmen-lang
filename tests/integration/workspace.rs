use super::midi::Midi;
use carmen_lang::{
    analysis::{compare_movement_bars, ChangeKind, RhythmScope, ScoreAnalysis, ScoreChanges},
    ast::Statement,
    common::fraction::Fraction,
    cue_sheet::{
        compare_cue_timing, cue_points, cue_sheet_csv, cue_timing_csv, CuePointKind,
        CueTimingStatus,
    },
    exporter::{
        lilypond::LilyPondExporter, midi::MidiExporter, musicxml::MusicXmlExporter, Exporter,
    },
    interpreter::Value,
    performance::Performance,
    project::ProjectSource,
    run, run_cancellable, run_with_source_trace, EvaluationCancellation,
};

#[test]
fn voice_leading_minimizes_motion_with_bounds_doubling_and_spelling() {
    fn pitches(source: &str) -> Vec<String> {
        let Value::Chord(chord) = run(source).unwrap() else {
            panic!("Expected chord")
        };
        chord
            .pitches
            .iter()
            .map(|pitch| pitch.to_note_name())
            .collect()
    }
    assert_eq!(
        pitches("voice_lead((g4, c4, e4, c5), (f3, a3, c4, f4), c4, f5);"),
        ["c4", "f4", "a4", "f5"]
    );
    assert_eq!(
        pitches("voice_lead((c4, e4, g4), (db5, fb5, ab5), c4, c5);"),
        ["db4", "fb4", "ab4"]
    );
    assert_eq!(
        pitches("voice_lead((b3, e4), (cb5, f4), b3, f4);"),
        ["cb4", "f4"]
    );
    for args in [
        "(c4, e4, g4), (d4, f4), c4, c5",
        "(c4, g4), (d4, a4), c5, c4",
        "(c4, g4), (d4, a4), c4, c4",
        "(c4, g4), (d4, a4), c4, c11",
    ] {
        assert!(run(&format!("voice_lead({args});")).is_err(), "{args}");
    }
}

#[test]
fn articulation_variation_changes_playback_without_retiming_the_score() {
    let source = r#"let phrase = [1/8 [c4, d4] p accent slur_start, 1/4 ~,
        1/4 (db4, f4) mf staccato slur_end];
        score { timeline { part {
            phrase |> with_articulations([[], ["staccato", "accent", "accent"], "tenuto"]);
        }; }; };"#;
    let Value::Score(score) = run(source).unwrap() else {
        panic!("Expected score")
    };
    let performance = Performance::from_score(&score).unwrap();
    let notes = &performance.tracks[0].notes;
    assert_eq!(notes.len(), 4);
    assert_eq!(notes[0].velocity, 48);
    assert_eq!(notes[0].end, Fraction::new(1, 8));
    assert_eq!(notes[1].start, Fraction::new(1, 8));
    assert_eq!(notes[1].end, Fraction::new(1, 4));
    assert_eq!(notes[1].sounding_end, Fraction::new(3, 16));
    assert_eq!(notes[1].velocity, 60);
    assert_eq!(notes[2].start, Fraction::new(1, 2));
    assert_eq!(notes[2].sounding_end, notes[2].end);
    let mut xml = Vec::new();
    MusicXmlExporter {}.export(&score, &mut xml).unwrap();
    let xml = String::from_utf8(xml).unwrap();
    for mark in [
        "<accent/>",
        "<staccato/>",
        "<tenuto/>",
        "<slur type=\"start\"/>",
        "<slur type=\"stop\"/>",
    ] {
        assert_eq!(xml.matches(mark).count(), 1, "{mark}");
    }
    let mut midi = Vec::new();
    MidiExporter {}.export(&score, &mut midi).unwrap();
    let original = source.replace(
        "phrase |> with_articulations([[], [\"staccato\", \"accent\", \"accent\"], \"tenuto\"])",
        "phrase",
    );
    let Value::Score(original) = run(&original).unwrap() else {
        panic!("Expected score")
    };
    let mut original_midi = Vec::new();
    MidiExporter {}
        .export(&original, &mut original_midi)
        .unwrap();
    assert_ne!(midi, original_midi);
    assert!(run("with_articulations(1/4 c4, [\"slur_start\"]);").is_err());
    assert!(run("with_articulations(1/4 c4, []);").is_err());
}

#[test]
fn texture_resolves_sounding_register_held_chords_and_simultaneous_voices() {
    let Value::Score(score) = run(r#"score { timeline {
        part "Reeds" { @transpose_instrument (-1, -2); @rehearsal "Opening";
          1/2 d4; @rehearsal "Answer"; 1/2 e4; };
        part "Strings" { staff 1 { (1 (c4, e4), [1/2 ~, 1/2 g4]); }; };
    }; };"#)
    .unwrap() else {
        panic!("Expected score")
    };
    let analysis = ScoreAnalysis::from_score(&score).unwrap();
    let sections = analysis.texture_sections();
    assert_eq!(sections[0].rehearsal.as_deref(), Some("Opening"));
    assert_eq!(sections[0].parts[0].sounding_range, 60..=60);
    assert_eq!(sections[0].parts[1].sounding_range, 60..=64);
    assert_eq!(sections[0].peak_voices, 2);
    assert_eq!(sections[1].parts[0].sounding_range, 62..=62);
    assert_eq!(sections[1].parts[1].sounding_range, 60..=67);
    assert_eq!(sections[1].parts[1].peak_voices, 2);
    assert_eq!(sections[1].peak_voices, 3);
    assert_eq!(
        analysis.coincident_attacks(&[0, 1, 2]).unwrap(),
        [Fraction::new(0, 1), Fraction::new(1, 2)]
    );
    assert!(analysis.coincident_attacks(&[0, 0]).unwrap().is_empty());
    let csv = analysis
        .rhythm_lanes_csv(&[2, 1, 0], 0.0..1.0, Some("Revised"))
        .unwrap();
    assert!(csv.contains(",3,0/1,0/1,true,0,1"));
}

#[test]
fn computed_pitches_trace_the_expressions_that_produced_them() {
    let input = r#"
        // 🎼
        let tuning = 1/8 (for (step in [1, 2]) { edo(d4, step, 48); });
        score { timeline { part {
            1/8 [c4, tune(d4, -25)];
            tuning;
            1/8 (e4, tune(g4, 25));
        }; }; };
    "#;
    let Value::Score(score) = run_with_source_trace(input).unwrap() else {
        panic!("Expected score")
    };
    let performance = Performance::from_score(&score).unwrap();
    let authored = performance.tracks[0]
        .notes
        .iter()
        .map(|note| {
            let span = note.source.as_ref().unwrap().authored;
            input
                .chars()
                .skip(span.start.offset)
                .take(span.end.offset - span.start.offset)
                .collect::<String>()
        })
        .collect::<Vec<_>>();
    assert_eq!(
        authored,
        [
            "c4",
            "tune(d4, -25)",
            "for (step in [1, 2]) { edo(d4, step, 48); }",
            "for (step in [1, 2]) { edo(d4, step, 48); }",
            "(e4, tune(g4, 25))",
            "(e4, tune(g4, 25))",
        ]
    );
}

#[test]
fn source_uses_follow_transformed_notes_but_ignore_an_unrelated_equal_pitch() {
    let input = "// 🎼\nlet motif = 1/4 c4; score { timeline { part { motif; motif |> transpose(7); 1/4 c4; }; }; };";
    let Value::Score(score) = run_with_source_trace(input).unwrap() else {
        panic!("Expected score")
    };
    let authored = input[..input.find("c4").unwrap()].chars().count();
    let performance = Performance::from_score(&score).unwrap();
    assert_eq!(
        performance
            .source_uses(|span| span.start.offset == authored)
            .collect::<Vec<_>>(),
        [0, 1]
    );
    assert_ne!(
        performance.tracks[0].notes[0]
            .source
            .as_ref()
            .unwrap()
            .occurrence,
        performance.tracks[0].notes[1]
            .source
            .as_ref()
            .unwrap()
            .occurrence
    );
}

#[test]
fn lists_functions_by_purpose_and_completes_in_incomplete_source() {
    use carmen_lang::interpreter::builtins::function_completions;

    let output = std::process::Command::new(env!("CARGO_BIN_EXE_carmen"))
        .args(["--functions", "EXPRESSION"])
        .output()
        .unwrap();
    assert!(output.status.success());
    let results = String::from_utf8(output.stdout).unwrap();
    assert!(results.contains("with_pitches(phrase, pitches)"));
    assert!(!results.contains("transpose("));

    let source =
        "// 🎵 def lift_hidden(pitch)\ndef lift_theme(pitches) { pitches; };\nlift_th_old(";
    let cursor = source.find("lift_th_old").unwrap() + "lift_th".len();
    let (range, names) = function_completions(source, cursor).unwrap();
    assert_eq!(&source[range], "lift_th_old");
    assert_eq!(names, ["lift_theme"]);

    let (range, names) = function_completions("theme |> with_pi", 16).unwrap();
    assert_eq!(range, 9..16);
    assert_eq!(names, ["with_pitches"]);
    for source in ["// with_pi", "score \"with_pi", "@with_pi"] {
        assert!(function_completions(source, source.len()).is_none());
    }
}

#[test]
fn completes_project_bindings_and_variables_in_the_enclosing_scope() {
    use carmen_lang::interpreter::builtins::source_completions;
    let names = |source: &str, prefix: &str| {
        let cursor = source.rfind(prefix).unwrap() + prefix.len();
        source_completions(source, cursor, ["included_theme".to_owned()])
            .unwrap()
            .1
    };
    let source = "let global_theme = 1/4 c4; def shape(root_pitch) { let local_theme = 1/4 d4; local_th; root_pi; }; included_th";
    assert_eq!(names(source, "local_th"), ["local_theme"]);
    assert_eq!(names(source, "root_pi"), ["root_pitch"]);
    assert_eq!(names(source, "included_th"), ["included_theme"]);
    assert!(names(&format!("{source}; local_th"), "local_th").is_empty());
}

#[test]
fn rhythm_study_changes_timing_while_preserving_pitches_and_expression() {
    let source = include_str!("../../tests/fixtures/workspace/rhythm-study.carmen");
    let Value::Score(score) = run(source).unwrap() else {
        panic!("Expected a score")
    };
    let performance = Performance::from_score(&score).unwrap();
    let notes = &performance.tracks[0].notes;
    let pitch_and_expression = |notes: &[carmen_lang::performance::PerformanceNote]| {
        notes
            .iter()
            .map(|note| (note.pitch.to_note_name(), note.velocity))
            .collect::<Vec<_>>()
    };
    assert_eq!(
        pitch_and_expression(&notes[..4]),
        pitch_and_expression(&notes[4..8])
    );
    assert_eq!(
        notes[4..8]
            .iter()
            .map(|note| note.start)
            .collect::<Vec<_>>(),
        [8, 9, 9, 13].map(|n| Fraction::new(n, 8))
    );
    assert_eq!(performance.tracks[1].notes.len(), 12);
    assert_eq!(performance.length, Fraction::new(3, 1));

    let nested = "let theme = 1/4 [c4, ~, (eb4, g4)];
        score { timeline { part { theme |> with_rhythm([1/10, 1/20, 1/5]); }; }; };";
    let Value::Score(score) = run(nested).unwrap() else {
        panic!("Expected a score")
    };
    let performance = Performance::from_score(&score).unwrap();
    assert_eq!(performance.length, Fraction::new(7, 20));
    assert_eq!(performance.tracks[0].notes[1].start, Fraction::new(3, 20));
    for invalid in ["[]", "[1/8, 1/8, 1/8, 1/8]", "[1/10, \"bad\", 1/5]"] {
        assert!(run(&nested.replace("[1/10, 1/20, 1/5]", invalid)).is_err());
    }
}

#[test]
fn dynamics_study_keeps_written_notes_timing_and_articulation() {
    use carmen_lang::exporter::lilypond::LilyPondExporter;
    use carmen_lang::interpreter::builtins::function_completions;

    let source = include_str!("../../tests/fixtures/workspace/dynamics-study.carmen");
    let Value::Score(score) = run_with_source_trace(source).unwrap() else {
        panic!("Expected a score")
    };
    let performance = Performance::from_score(&score).unwrap();
    let theme = &performance.tracks[0].notes;
    let pulse = &performance.tracks[1].notes;
    let part = |section: usize| &theme[section * 4..(section + 1) * 4];
    let velocities = |section| {
        part(section)
            .iter()
            .map(|note| note.velocity)
            .collect::<Vec<_>>()
    };
    assert_eq!(velocities(0), [64, 64, 64, 64]);
    assert_eq!(velocities(1), [48, 80, 80, 96]);
    assert_eq!(velocities(2), velocities(0));
    assert!(pulse.iter().all(|note| note.velocity == 32));
    for (original, answer) in part(0).iter().zip(part(1)) {
        assert_eq!(original.pitch, answer.pitch);
        assert_eq!(original.start + Fraction::new(1, 1), answer.start);
        assert_eq!(original.end + Fraction::new(1, 1), answer.end);
        assert_eq!(
            original.source.as_ref().unwrap().authored,
            answer.source.as_ref().unwrap().authored
        );
        assert_eq!(
            answer
                .source
                .as_ref()
                .unwrap()
                .transformation
                .unwrap()
                .start
                .line,
            2
        );
    }
    assert_eq!(part(1)[3].start, Fraction::new(7, 4));
    let mut notation = Vec::new();
    LilyPondExporter {}.export(&score, &mut notation).unwrap();
    let notation = String::from_utf8(notation).unwrap();
    let symbols: Vec<_> = notation.split_whitespace().collect();
    assert!(symbols.windows(2).any(|tokens| tokens == ["-.", r"\p"]));
    assert!(symbols.contains(&r"\mf") && symbols.contains(&r"\f"));
    let partial = "theme |> with_dyn";
    assert_eq!(
        function_completions(partial, partial.len()).unwrap().1,
        ["with_dynamics"]
    );

    for invalid in [
        r#"["p"]"#,
        r#"["p", "pp", "mf", "ff"]"#,
        r#"["p", "bad", "f"]"#,
        "[p, 0, mf]",
        "[p, 128, mf]",
        "[p, 80.5, mf]",
    ] {
        let variant = source.replace(r#"["p", "mf", "f"]"#, invalid);
        assert!(run(&variant).is_err(), "{invalid}");
    }
}

#[test]
fn cli_distinguishes_help_from_invalid_usage() {
    use std::process::Command;

    let cli = env!("CARGO_BIN_EXE_carmen");
    for flag in ["--help", "-h"] {
        let output = Command::new(cli).arg(flag).output().unwrap();
        assert!(output.status.success(), "{output:?}");
        assert!(String::from_utf8_lossy(&output.stdout).contains("Usage:"));
    }
    for flag in ["--version", "-V"] {
        let output = Command::new(cli).arg(flag).output().unwrap();
        assert!(output.status.success(), "{output:?}");
        assert_eq!(
            String::from_utf8(output.stdout).unwrap(),
            concat!("carmen ", env!("CARGO_PKG_VERSION"), "\n")
        );
    }
    for args in [
        &["--export"][..],
        &["--unknown", "score.carmen"],
        &["--export", "midi", "score.carmen", "score.mid", "extra"],
    ] {
        let output = Command::new(cli).args(args).output().unwrap();
        assert_eq!(output.status.code(), Some(1), "{output:?}");
        assert!(String::from_utf8_lossy(&output.stderr).contains("Usage:"));
    }
}

#[test]
fn named_controls_validate_bounds_and_keep_existing_control_functions() {
    assert_eq!(
        run("control shift(-7, -12, 12); shift + 8;").unwrap(),
        Value::Number(1.0)
    );
    assert_eq!(
        run("def control(n) { return n + 1; }; control(4);").unwrap(),
        Value::Number(5.0)
    );
    for (source, message) in [
        ("control shift(13, -12, 12);", "between -12 and 12"),
        ("control shift(0, 12, -12);", "minimum above its maximum"),
        ("control shift(2.5, 0, 12);", "signed 32-bit integer"),
        ("control shift(2147483648, 0, 12);", "signed 32-bit integer"),
        (
            "control shift(1, 0, 12); let shift = 3;",
            "unique top-level name",
        ),
        (
            "let shift = 3; control shift(1, 0, 12);",
            "unique top-level name",
        ),
        (
            "control shift(1, 0, 12); control shift(2, 0, 12);",
            "unique top-level name",
        ),
    ] {
        assert!(
            run(source)
                .unwrap_err()
                .source
                .to_string()
                .contains(message),
            "{source}"
        );
    }
}

#[test]
fn included_controls_change_only_the_recipe_that_uses_them() {
    let entry = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures/controls-study/Study.carmen");
    let settings = entry
        .with_file_name("Material")
        .join("Settings.carmen")
        .canonicalize()
        .unwrap();
    let original = std::fs::read_to_string(&settings).unwrap();
    let project = ProjectSource::load(&entry).unwrap();
    let program = carmen_lang::parse(&project.source).unwrap();
    let controls: Vec<_> = program
        .statements
        .iter()
        .filter_map(|statement| match &statement.node {
            Statement::ControlDeclaration { name, value, .. } => Some((name.as_str(), value)),
            _ => None,
        })
        .collect();
    assert_eq!((controls[0].0, controls[0].1.node), ("answer_interval", 7));
    let (file, offset, in_entry) = project
        .utf16_line_origin(controls[0].1.span.start.line)
        .unwrap();
    assert_eq!(file, settings);
    assert_eq!(
        offset,
        original
            .split_inclusive('\n')
            .next()
            .unwrap()
            .encode_utf16()
            .count()
    );
    assert!(!in_entry);
    let notes = |source: &str| {
        let Value::Score(score) = run(source).unwrap() else {
            panic!("Expected a score")
        };
        Performance::from_score(&score)
            .unwrap()
            .tracks
            .into_iter()
            .map(|track| {
                track
                    .notes
                    .into_iter()
                    .map(|note| (note.start, note.end, note.midi))
                    .collect::<Vec<_>>()
            })
            .collect::<Vec<_>>()
    };
    let variant = |edits: String| {
        let drafts = std::collections::HashMap::from([(settings.clone(), edits)]);
        ProjectSource::expand_with_drafts(&entry, std::fs::read_to_string(&entry).unwrap(), &drafts)
            .unwrap()
    };
    let baseline = notes(&project.source);
    let pitch = notes(&variant(original.replace("(7,", "(3,")).source);
    assert_eq!(baseline[1], pitch[1]);
    assert_eq!(&baseline[0][..3], &pitch[0][..3]);
    assert_eq!(pitch[0][3].2, 63);
    let rhythm = notes(&variant(original.replace("(2,", "(3,")).source);
    assert_eq!(baseline[0], rhythm[0]);
    assert_ne!(baseline[1], rhythm[1]);
    let bad = variant(original.replace("(7,", "(13,"));
    let diagnostic = bad.diagnose(run(&bad.source).unwrap_err());
    assert_eq!(diagnostic.path, settings);
    assert_eq!(diagnostic.error.span.start.line, 2);
}

#[test]
fn cli_trials_use_the_included_control_without_writing_source() {
    let entry = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures/controls-study/Study.carmen");
    let settings = entry.with_file_name("Material").join("Settings.carmen");
    let original = std::fs::read(&settings).unwrap();
    let project = ProjectSource::load(&entry).unwrap();
    let Value::Score(trial) = run(&project
        .source
        .replace("answer_interval(7,", "answer_interval(3,"))
    .unwrap() else {
        panic!("Expected score")
    };
    let mut expected = Vec::new();
    MidiExporter.export(&trial, &mut expected).unwrap();
    let export = |value: &str| {
        std::process::Command::new(env!("CARGO_BIN_EXE_carmen"))
            .args(["--set", value, "--export", "midi"])
            .arg(&entry)
            .output()
            .unwrap()
    };
    let result = export("answer_interval=3");
    assert!(result.status.success());
    assert_eq!(result.stdout, expected);
    assert!(String::from_utf8_lossy(&result.stderr).contains("answer_interval=3"));
    for (value, reason) in [
        ("answer_interval=13", "received 13"),
        ("unknown=1", "Unknown score control"),
    ] {
        let result = export(value);
        assert!(!result.status.success());
        assert!(result.stdout.is_empty());
        assert!(String::from_utf8_lossy(&result.stderr).contains(reason));
        if value == "answer_interval=13" {
            assert!(String::from_utf8_lossy(&result.stderr).contains("Settings.carmen"));
        }
    }
    assert_eq!(std::fs::read(settings).unwrap(), original);
}

#[test]
fn cue_sheet_retains_opening_frame_and_recalculates_late_hits() {
    let source = include_str!("../fixtures/workspace/cue-sheet.carmen");
    let evaluate = |source: &str, movement| {
        let Value::Score(score) = run(source).unwrap() else {
            panic!("Expected a score")
        };
        let (performance, movements) = Performance::from_score_with_movements(&score).unwrap();
        cue_points(&performance, &movements, movement).unwrap()
    };
    let a = evaluate(source, None);
    let b = evaluate(
        &source.replace("@tempo 120; @time_signature", "@tempo 80; @time_signature"),
        None,
    );
    assert_eq!(a.len(), 5);
    assert!(a[0].picture.is_none());
    assert_eq!(a[1].kind, CuePointKind::CueStart);
    assert_eq!(a[1].picture.as_ref().unwrap().timecode(), "01:00:00:12");
    assert_eq!(
        a[1].picture.as_ref().unwrap().frame,
        b[1].picture.as_ref().unwrap().frame
    );
    let hit = &a[3];
    assert_eq!(hit.label, "Cut, camera β");
    assert_eq!(hit.movement_offset, Fraction::new(3, 8));
    assert_eq!(hit.score_offset, Fraction::new(5, 8));
    assert_eq!((hit.bar, hit.beat), (2, Fraction::new(3, 1)));
    assert_eq!(hit.movement_seconds, 0.75);
    assert_eq!(hit.score_seconds, 1.25);
    assert_eq!(hit.picture.as_ref().unwrap().timecode(), "01:00:01:06");
    assert_eq!(
        b[3].picture.as_ref().unwrap().frame - hit.picture.as_ref().unwrap().frame,
        6
    );
    assert_eq!(a[4].score_offset, hit.score_offset);
    let csv = cue_sheet_csv(
        &evaluate(source, Some(2)),
        "Cue Sheet Example",
        Some("Approved"),
    );
    assert!(csv.contains("\"Approved\",2,\"Opening\",rehearsal,\"Cut, camera β\",2,3/1,3/8,5/8"));
    assert!(!csv.contains("Count-in"));
    assert_eq!(csv.lines().count(), 5);
    let labels = evaluate(&source.replace("Cut, camera β", "=REVIEW"), None);
    assert!(cue_sheet_csv(&labels, "Cue", None).contains("\"'=REVIEW\""));
    let fractional = evaluate(&source.replace("1/4 a4;", "1/20 a4;"), None);
    assert_eq!(fractional[3].beat, Fraction::new(7, 5));
}

#[test]
fn cue_comparison_matches_mark_identity_and_explains_incomparable_clocks() {
    let source = include_str!("../fixtures/workspace/cue-sheet.carmen");
    let evaluate = |source| {
        let Value::Score(score) = run(source).unwrap() else {
            panic!("Expected score")
        };
        let (performance, movements) = Performance::from_score_with_movements(&score).unwrap();
        cue_points(&performance, &movements, None).unwrap()
    };
    let before = evaluate(source);
    let changed = source
        .replace("@tempo 120; @time_signature", "@tempo 80; @time_signature")
        .replace("Lighting change", "New lighting");
    let after = evaluate(&changed);
    let rows = compare_cue_timing(&before, &after);
    let mark = |name| rows.iter().find(|row| row.mark == name).unwrap();
    assert_eq!(mark("Cue start").frame_delta(), Some(0));
    assert_eq!(mark("Cut, camera β").frame_delta(), Some(6));
    assert_eq!(mark("Lighting change").status, CueTimingStatus::Removed);
    assert_eq!(mark("New lighting").status, CueTimingStatus::Added);
    assert_eq!(rows.len(), 5);
    assert_eq!(rows[0].mark, "Cue start");
    assert_eq!(rows[1].mark, "Picture starts");
    assert!(cue_timing_csv(&rows, Some(["Approved", "Revised"]))
        .contains("\"Approved\",\"Revised\",\"M01\",rehearsal,\"Cut, camera β\",shifted,24,86430,01:00:01:06,24,86436,01:00:01:12,6"));
    let rate_revision = source.replace(", 24,", ", 25,");
    let different_rate = evaluate(&rate_revision);
    assert!(compare_cue_timing(&before, &different_rate)
        .iter()
        .all(|row| row.status == CueTimingStatus::FrameRateChanged && row.frame_delta().is_none()));
    let repeated = evaluate(source)
        .into_iter()
        .chain(evaluate(source))
        .collect::<Vec<_>>();
    assert!(compare_cue_timing(&before, &repeated)
        .iter()
        .all(|row| row.status == CueTimingStatus::Ambiguous && row.frame_delta().is_none()));
}

#[test]
fn cli_exports_a_cue_sheet_for_one_movement() {
    let source = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures/workspace/cue-sheet.carmen");
    let output = std::process::Command::new(env!("CARGO_BIN_EXE_carmen"))
        .args(["--export", "cue-sheet", "--movement", "2"])
        .arg(source)
        .output()
        .unwrap();
    assert!(output.status.success());
    let csv = String::from_utf8(output.stdout).unwrap();
    assert!(csv.starts_with("score,take,movement_number,"));
    assert!(csv.contains("86430,01:00:01:06\r\n"));
    assert!(!csv.contains("Prelude"));
}

#[test]
fn seed_reproduces_pitch_groups_with_exact_slots_and_source_origins() {
    let original = include_str!("../fixtures/workspace/pitch-shuffle.carmen");
    let render = |source| {
        let Value::Score(score) = run_with_source_trace(source).unwrap() else {
            panic!("Expected a scored pitch shuffle");
        };
        let mut midi = Vec::new();
        MidiExporter.export(&score, &mut midi).unwrap();
        (Performance::from_score(&score).unwrap(), midi)
    };
    let (a, midi_a) = render(original);
    assert_eq!(midi_a, render(original).1);
    let revised = original.replace("shuffle_pitches(7)", "shuffle_pitches(11)");
    let (b, midi_b) = render(&revised);
    assert_ne!(midi_a, midi_b);

    let attacks = |performance: &Performance| {
        let mut slots = std::collections::BTreeMap::new();
        for note in &performance.tracks[0].notes {
            slots.insert(note.start, (note.end, note.velocity));
        }
        slots
    };
    assert_eq!(attacks(&a), attacks(&b));
    assert!(!attacks(&a).contains_key(&Fraction::new(9, 8)));
    let pulse = |performance: &Performance| {
        performance.tracks[1]
            .notes
            .iter()
            .map(|note| (note.start, note.end, note.midi, note.velocity))
            .collect::<Vec<_>>()
    };
    assert_eq!(pulse(&a), pulse(&b));
    let answer: Vec<_> = a.tracks[0]
        .notes
        .iter()
        .filter(|note| note.start >= Fraction::new(1, 1))
        .collect();
    assert_eq!(
        answer.iter().map(|note| note.midi).collect::<Vec<_>>(),
        [72, 79, 63, 69, 60, 66]
    );
    let authored = answer[0].source.as_ref().unwrap().authored;
    assert_eq!(
        authored,
        a.tracks[0].notes[4].source.as_ref().unwrap().authored
    );
    let trace = answer[0].source.as_ref().unwrap();
    assert_eq!(trace.transformation.unwrap().start.line, 3);
    assert_eq!(trace.occurrence.unwrap().start.line, 9);

    for invalid in ["1.5", "2147483648", "\"7\""] {
        let invalid =
            original.replace("shuffle_pitches(7)", &format!("shuffle_pitches({invalid})"));
        let error = run(&invalid).unwrap_err();
        assert_eq!(error.span.start.line, 3);
        assert!(error.source.to_string().contains("signed 32-bit integer"));
    }
    let tuplet = r#"
        let theme = 1/20 [c4, eb4, ~, fs4, a4];
        score "Exact" { timeline { part "Line" { theme |> shuffle_pitches(-7); }; }; };
    "#;
    let (exact, _) = render(tuplet);
    assert_eq!(
        exact.tracks[0]
            .notes
            .iter()
            .map(|note| note.start)
            .collect::<Vec<_>>(),
        [0, 1, 3, 4].map(|beat| Fraction::new(beat, 20))
    );
}

#[test]
fn pitch_study_changes_pitch_groups_with_rhythm_mix_and_source_intact() {
    use carmen_lang::run_with_controls;
    use std::collections::BTreeMap;

    let source = include_str!("../../tests/fixtures/workspace/pitch-study.carmen");
    let render = |colour| {
        let Value::Score(score) =
            run_with_controls(source, &BTreeMap::from([("colour".into(), colour)])).unwrap()
        else {
            panic!("Expected a score")
        };
        Performance::from_score(&score).unwrap()
    };
    let before = render(0);
    let after = render(1);
    let slots = |performance: &Performance| {
        performance.tracks[0]
            .notes
            .iter()
            .map(|note| (note.start, note.end, note.velocity))
            .collect::<Vec<_>>()
    };
    assert_eq!(slots(&before), slots(&after));
    assert_eq!(
        after.tracks[0]
            .notes
            .iter()
            .map(|note| note.pitch.to_note_name())
            .collect::<Vec<_>>(),
        ["d4", "f4", "ab4", "db5"]
    );
    let pulse = |performance: &Performance| {
        performance.tracks[1]
            .notes
            .iter()
            .map(|note| (note.midi, note.start, note.end, note.velocity))
            .collect::<Vec<_>>()
    };
    assert_eq!(pulse(&before), pulse(&after));

    let revised = source.replace("colour(0,", "colour(1,");
    let Value::Score(score) = run_with_source_trace(&revised).unwrap() else {
        panic!("Expected a score")
    };
    let opened = Performance::from_score(&score).unwrap();
    assert_eq!(slots(&opened), slots(&after));
    let trace = opened.tracks[0].notes[0].source.as_ref().unwrap();
    assert_eq!(trace.authored.start.line, 3);
    assert_eq!(trace.transformation.unwrap().start.line, 5);

    for (argument, message) in [
        ("[]", "needs 2 pitch groups"),
        ("[c4, ~]", "group 2 must be a pitch"),
    ] {
        let source = format!("let phrase = 1/20 [c4, ~, d4]; phrase |> with_pitches({argument});");
        let error = run(&source).unwrap_err();
        assert!(error.source.to_string().contains(message), "{error}");
    }

    let Value::Score(uneven) = run("let phrase = 1/20 [c4, ~, d4]; score { timeline { part {
            phrase |> with_pitches([(d4, ab4), f4]);
        }; }; };")
    .unwrap() else {
        panic!("Expected a score")
    };
    let uneven = Performance::from_score(&uneven).unwrap();
    assert_eq!(
        uneven.tracks[0]
            .notes
            .iter()
            .map(|note| (note.start, note.end))
            .collect::<Vec<_>>(),
        [(0, 1), (0, 1), (2, 3)]
            .map(|(start, end)| (Fraction::new(start, 20), Fraction::new(end, 20)))
    );
}

#[test]
fn return_project_resolves_nested_sources_and_keeps_its_150_bars() {
    let entry = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures/return-project/Return.carmen");
    let project = ProjectSource::load(&entry).unwrap();
    let Value::Score(score) = run(&project.source).unwrap() else {
        panic!("Expected the Return score");
    };
    let (performance, movements) = Performance::from_score_with_movements(&score).unwrap();
    assert_eq!(performance.tracks.len(), 12);
    assert_eq!(
        performance
            .tracks
            .iter()
            .map(|track| track.notes.len())
            .sum::<usize>(),
        6_552
    );
    assert_eq!(movements.len(), 1);
    assert_eq!(movements[0].name, "Return");
    assert_eq!(
        movements[0].bar_range(150..=150).unwrap(),
        Fraction::new(543, 4)..Fraction::new(273, 2)
    );
    assert!(movements[0].bar_range(151..=151).is_err());
    assert_eq!(performance.meters[&Fraction::new(96, 1)], (3, 4));
}

#[test]
fn rehearsal_marks_follow_local_position_and_named_players_share_full_score_midi_tracks() {
    let Value::Score(score) = run(r#"
        score "Suite" {
            movement "Opening" { timeline { part "Flute" { @player "Wind 1"; @channel 3; 1/1 c4; }; }; };
            movement "Return" { timeline { part "Piccolo" {
                @player "Wind 1"; 1/1 e4; @rehearsal "New & old"; 1/1 g4;
            }; }; };
        };
    "#).unwrap() else { panic!("Expected score") };
    let (_, movements) = Performance::from_score_with_movements(&score).unwrap();
    assert_eq!(
        movements[1].rehearsal_marks[&Fraction::new(1, 1)],
        ["New & old"]
    );
    let mut midi = Vec::new();
    MidiExporter.export(&score, &mut midi).unwrap();
    let midi = Midi::parse(&midi);
    assert_eq!(midi.track_names, ["Wind 1"]);
    assert_eq!(
        midi.notes.iter().map(|note| note.1).collect::<Vec<_>>(),
        [
            Fraction::new(0, 1),
            Fraction::new(1, 1),
            Fraction::new(2, 1)
        ]
    );
    let mut xml = Vec::new();
    MusicXmlExporter
        .export(&score.movement_score(2).unwrap(), &mut xml)
        .unwrap();
    assert!(String::from_utf8(xml)
        .unwrap()
        .contains("<rehearsal>New &amp; old</rehearsal>"));
}

#[test]
fn musicxml_import_round_trips_written_and_sounding_transposing_parts() {
    use carmen_lang::exporter::lilypond::LilyPondExporter;
    use carmen_lang::musicxml_import::import_musicxml;

    let Value::Score(original) = run(r#"
        score "Clarinet study" { timeline {
            part "Clarinet" { @transpose_instrument (-1, -2); @clef "treble"; 1/4 b#4 slur_start; 1/4 ~; 1/2 (d5, g5) slur_end; };
            part "Cello" { @clef "bass"; 1/1 c3; };
        }; };
    "#).unwrap() else { panic!("Expected score") };
    let mut xml = Vec::new();
    MusicXmlExporter.export(&original, &mut xml).unwrap();
    let xml = String::from_utf8(xml).unwrap();
    assert!(xml.contains("<transpose><diatonic>-1</diatonic><chromatic>-2</chromatic></transpose>"));
    assert!(xml.contains("<slur type=\"start\"/>") && xml.contains("<slur type=\"stop\"/>"));
    let imported = import_musicxml(&xml).unwrap();
    assert!(imported.warnings.is_empty());
    assert!(imported.source.contains("1/4 b#4"));
    assert!(imported.source.contains("slur_start") && imported.source.contains("slur_end"));
    let Value::Score(round_trip) = run(&imported.source).unwrap() else {
        panic!("Expected score")
    };
    let performance = Performance::from_score(&round_trip).unwrap();
    let clarinet = &performance.tracks[0];
    assert_eq!(clarinet.notes[0].pitch.written(), ('b', 1, 4));
    assert_eq!(clarinet.notes[0].midi, 70);
    assert_eq!(clarinet.notes[1].start, Fraction::new(1, 2));
    let mut engraving = Vec::new();
    LilyPondExporter {}
        .export(&round_trip, &mut engraving)
        .unwrap();
    assert!(String::from_utf8(engraving)
        .unwrap()
        .contains("\\transposition bes"));
}

#[test]
fn musicxml_import_round_trips_each_staffs_key_signature() {
    use carmen_lang::musicxml_import::import_musicxml;

    let Value::Score(original) = run(r#"
        score "Piano" { timeline { part "Piano" {
            staff 1 { @key_signature "G major"; 1/1 g4; };
            staff 2 { @key_signature "F major"; 1/1 f3; };
        }; }; };
    "#)
    .unwrap() else {
        panic!("Expected score")
    };
    let mut xml = Vec::new();
    MusicXmlExporter.export(&original, &mut xml).unwrap();
    let imported = import_musicxml(&String::from_utf8(xml).unwrap()).unwrap();
    assert!(imported.warnings.is_empty(), "{:?}", imported.warnings);
    let Value::Score(restored) = run(&imported.source).unwrap() else {
        panic!("Expected score")
    };
    let mut xml = Vec::new();
    MusicXmlExporter.export(&restored, &mut xml).unwrap();
    let xml = String::from_utf8(xml).unwrap();
    assert!(xml.contains("<key number=\"1\"><fifths>1</fifths><mode>major</mode></key>"));
    assert!(xml.contains("<key number=\"2\"><fifths>-1</fifths><mode>major</mode></key>"));
}

#[test]
fn musicxml_import_places_shared_tempo_without_breaking_a_tied_note() {
    use carmen_lang::musicxml_import::import_musicxml;

    let Value::Score(score) = run(r#"
        score { @tempo 100; timeline {
            part "Cello" { 1/1 c3; };
            part "Flute" { 1/2 g4; @tempo 60; 1/2 a4; };
        }; };
    "#)
    .unwrap() else {
        panic!("Expected a score")
    };
    let mut xml = Vec::new();
    MusicXmlExporter.export(&score, &mut xml).unwrap();
    let xml = String::from_utf8(xml).unwrap();
    assert!(xml.contains("<tie type=\"start\"/>"));
    let imported = import_musicxml(&xml).unwrap();
    assert!(imported.warnings.is_empty(), "{:?}", imported.warnings);
    let Value::Score(restored) = run(&imported.source).unwrap() else {
        panic!("Expected a score")
    };
    let original = Performance::from_score(&score).unwrap();
    let restored = Performance::from_score(&restored).unwrap();
    assert_eq!(restored.tempos, original.tempos);
    for (restored, original) in restored.tracks.iter().zip(original.tracks) {
        let notes = |notes: &[carmen_lang::performance::PerformanceNote]| {
            notes
                .iter()
                .map(|note| (note.midi, note.start, note.end))
                .collect::<Vec<_>>()
        };
        assert_eq!(notes(&restored.notes), notes(&original.notes));
    }
}

#[test]
fn musicxml_import_preserves_sustained_chords_across_a_barline() {
    use carmen_lang::musicxml_import::import_musicxml;
    let Value::Score(original) = run(r#"
        score "Sustain" { @time_signature 4/4; timeline {
            part "Strings" { 1/2 ~; 1/1 (b#4, g5); 1/2 ~; };
        }; };
    "#)
    .unwrap() else {
        panic!("Expected score")
    };
    let mut xml = Vec::new();
    MusicXmlExporter.export(&original, &mut xml).unwrap();
    let xml = String::from_utf8(xml).unwrap();
    assert!(xml.contains("<tie type=\"start\"/>") && xml.contains("<tie type=\"stop\"/>"));
    let imported = import_musicxml(&xml).unwrap();
    assert!(imported.warnings.is_empty(), "{:?}", imported.warnings);
    let Value::Score(restored) = run(&imported.source).unwrap() else {
        panic!("Expected score")
    };
    let original = Performance::from_score(&original).unwrap();
    let restored = Performance::from_score(&restored).unwrap();
    let triples = |performance: &Performance| {
        performance.tracks[0]
            .notes
            .iter()
            .map(|note| (note.pitch.written(), note.start, note.end))
            .collect::<Vec<_>>()
    };
    assert_eq!(triples(&original), triples(&restored));
    assert_eq!(restored.length, Fraction::new(2, 1));
}

#[test]
fn form_comparison_matches_sections_after_earlier_insertions_and_reordering() {
    use carmen_lang::analysis::FormChangeKind;
    let original = r#"score "Sketch" {
        movement "I" { timeline { part "Winds" { 1/1 c4; }; }; };
        movement "II" { timeline { part "Winds" { 1/1 f4; @rehearsal "Return"; 1/1 g4; }; }; };
    };"#;
    let shifted = r#"score "Sketch" {
        movement "II" { timeline { part "Winds" { 1/1 d4; 1/1 f4; @rehearsal "Return"; 1/1 g4; }; }; };
        movement "I" { timeline { part "Winds" { 1/1 e4; }; }; };
    };"#;
    let compare = |source| {
        let Value::Score(score) = run(source).unwrap() else {
            panic!("Expected score")
        };
        ScoreAnalysis::from_score(&score).unwrap()
    };
    let changes = compare(original).changed_form(&compare(shifted));
    let section = changes
        .iter()
        .find(|change| change.section.as_deref() == Some("Return"))
        .unwrap();
    assert_eq!(
        section.kind,
        FormChangeKind::Edited {
            position: true,
            music: false
        }
    );
    let first = changes
        .iter()
        .find(|change| change.movement == "I")
        .unwrap();
    assert_eq!(
        first.kind,
        FormChangeKind::Edited {
            position: true,
            music: true
        }
    );
}

#[test]
fn cue_midi_carries_the_smpte_origin_and_program_changes_follow_the_player() {
    let Value::Score(score) = run(r#"
        score "Picture" {
            movement "First" { @cue ("M01", "v02", "01:02:03:04", 25, "Reel.mov");
                timeline { part "Flute" { @channel 3; @midi_program 74; 1/1 c4; }; }; };
            movement "Second" { timeline { part "Flute" { @channel 3; @midi_program 73; 1/1 d4; }; }; };
        };
    "#).unwrap() else { panic!("Expected score") };
    let mut midi = Vec::new();
    MidiExporter.export(&score, &mut midi).unwrap();
    let whole = Midi::parse(&midi);
    assert_eq!(
        whole.programs,
        [(Fraction::new(0, 1), 2, 73), (Fraction::new(1, 1), 2, 72)]
    );
    assert!(whole.smpte.is_none());
    let mut midi = Vec::new();
    MidiExporter
        .export(&score.movement_score(1).unwrap(), &mut midi)
        .unwrap();
    assert_eq!(Midi::parse(&midi).smpte, Some([0x21, 2, 3, 4, 0]));
}

#[test]
fn pitch_override_follows_rehearsal_label_and_reports_a_missing_target() {
    let original = r#"
        let ending = 1/4 g4;
        score "Rehearsal" { timeline {
            @replace_pitch ("Lead", "Coda", 0, g4, eb4);
            part "Clarinet" { @player "Lead"; 1/1 c4; @rehearsal "Coda"; ending; };
        }; };
    "#;
    let performance = |source: &str| {
        let Value::Score(score) = run(source).unwrap() else {
            panic!("Expected score")
        };
        Performance::from_score(&score).unwrap()
    };
    let written =
        |performance: &Performance| performance.tracks[0].notes.last().unwrap().pitch.written();
    assert_eq!(written(&performance(original)), ('e', -1, 4));
    let inserted = original.replace("1/1 c4;", "1/1 c4; 1/1 b4;");
    assert_eq!(written(&performance(&inserted)), ('e', -1, 4));
    assert!(
        run(&inserted.replace("let ending = 1/4 g4", "let ending = 1/4 a4"))
            .unwrap_err()
            .to_string()
            .contains("missing its written pitch")
    );
}

#[test]
fn anchored_pitch_override_keeps_its_note_after_a_same_pitch_insertion() {
    let legacy = r#"
        let ending = 1/4 g4;
        score "Rehearsal" { timeline {
            @replace_pitch ("Lead", "Coda", 1/2, g4, eb4);
            part "Clarinet" { @player "Lead"; @rehearsal "Coda"; 1/4 c4; 1/4 d4; 1/4 g4; ending; };
        }; };
    "#;
    assert!(run(legacy)
        .unwrap_err()
        .to_string()
        .contains("written pitch repeats"));
    let anchored = legacy
        .replace("1/2, g4", "\"ending\", g4")
        .replace("ending; };", "ending |> anchor(\"ending\"); };");
    let Value::Score(score) = run(&anchored).unwrap() else {
        panic!("Expected a score")
    };
    let performance = Performance::from_score(&score).unwrap();
    let notes: Vec<_> = performance.tracks[0]
        .notes
        .iter()
        .map(|note| note.midi)
        .collect();
    assert_eq!(notes, [60, 62, 67, 63]);
    let unlinked = anchored.replace("ending |> anchor(\"ending\")", "ending");
    assert!(run(&unlinked)
        .unwrap_err()
        .to_string()
        .contains("missing its named anchor"));
    let duplicate = anchored.replace("1/4 g4; ending", "ending |> anchor(\"ending\"); ending");
    assert!(run(&duplicate)
        .unwrap_err()
        .to_string()
        .contains("anchor is used more than once"));
}

#[test]
fn musicxml_preserves_pickup_and_refuses_unsupported_composite_meter() {
    use carmen_lang::{exporter::lilypond::LilyPondExporter, musicxml_import::import_musicxml};
    let xml = r#"<score-partwise version="4.0">
      <part-list><score-part id="P1"><part-name>Flute</part-name></score-part></part-list>
      <part id="P1">
        <measure number="0" implicit="yes"><attributes><divisions>1</divisions><time><beats>4</beats><beat-type>4</beat-type></time></attributes>
        <note><pitch><step>C</step><octave>4</octave></pitch><duration>1</duration></note></measure>
        <measure number="1"><note><pitch><step>D</step><octave>4</octave></pitch><duration>4</duration></note></measure>
      </part></score-partwise>"#;
    let composite = xml.replace(
        "<beats>4</beats><beat-type>4</beat-type>",
        "<beats>3</beats><beat-type>8</beat-type><beats>2</beats><beat-type>4</beat-type>",
    );
    let composite = import_musicxml(&composite).unwrap();
    assert!(composite.source.contains("@time_signature 7/8;"));
    assert!(composite.warnings.iter().any(|warning| {
        warning.contains("Composite time signature summed to single meter")
            && warning.contains("Flute, measure 0")
    }));
    let invalid_meter = xml.replace("<beats>4</beats>", "<beats>0</beats>");
    let error = import_musicxml(&invalid_meter).err().unwrap();
    assert!(error.contains("Flute, measure 0"));
    let irregular = xml
        .replace("number=\"1\"", "number=\"2\"")
        .replace("number=\"0\" implicit=\"yes\"", "number=\"1\"");
    let irregular = import_musicxml(&irregular).unwrap();
    assert!(irregular.warnings.iter().any(|warning| warning.contains(
        "Irregular measure boundaries will change in Carmen (1, first in Flute, measure at position 1)"
    )));
    let imported = import_musicxml(xml).unwrap();
    assert!(imported.warnings.is_empty(), "{:?}", imported.warnings);
    let Value::Score(score) = run(&imported.source).unwrap() else {
        panic!("Expected a score")
    };
    let (_, movements) = Performance::from_score_with_movements(&score).unwrap();
    assert_eq!(
        movements[0].bar_range(2..=2).unwrap(),
        Fraction::new(1, 4)..Fraction::new(5, 4)
    );
    let mut lilypond = Vec::new();
    LilyPondExporter {}.export(&score, &mut lilypond).unwrap();
    assert!(String::from_utf8(lilypond)
        .unwrap()
        .contains("\\partial 1*1/4"));
    let mut written = Vec::new();
    MusicXmlExporter.export(&score, &mut written).unwrap();
    let written = String::from_utf8(written).unwrap();
    assert!(written.contains("<measure number=\"0\" implicit=\"yes\">"));
    assert!(written.contains("<measure number=\"1\">"));
    assert!(!written.contains("<tie"));
}

#[test]
fn musicxml_import_preserves_metronome_and_standalone_sound_tempos() {
    use carmen_lang::musicxml_import::import_musicxml;
    let xml = r#"<score-partwise>
      <part-list><score-part id="P1"><part-name>Cello</part-name></score-part></part-list>
      <part id="P1"><measure number="1">
        <attributes><divisions>1</divisions></attributes>
        <direction><direction-type><metronome><beat-unit>quarter</beat-unit><beat-unit-dot/>
          <per-minute>60</per-minute></metronome></direction-type></direction>
        <note><pitch><step>C</step><octave>3</octave></pitch><duration>1</duration></note>
        <sound tempo="75"/>
        <note><pitch><step>G</step><octave>3</octave></pitch><duration>1</duration></note>
        <direction><direction-type><metronome><beat-unit>half</beat-unit><per-minute>60</per-minute>
          </metronome></direction-type><sound tempo="100"/></direction>
        <note><pitch><step>C</step><octave>3</octave></pitch><duration>2</duration></note>
      </measure></part></score-partwise>"#;
    let imported = import_musicxml(xml).unwrap();
    assert!(imported.warnings.is_empty(), "{:?}", imported.warnings);
    let Value::Score(score) = run(&imported.source).unwrap() else {
        panic!("Expected a score")
    };
    assert_eq!(
        Performance::from_score(&score).unwrap().tempos,
        [
            (Fraction::new(0, 1), 666_667),
            (Fraction::new(1, 4), 800_000),
            (Fraction::new(1, 2), 600_000),
        ]
        .into()
    );
}

#[test]
fn musicxml_round_trip_preserves_the_part_program() {
    use carmen_lang::musicxml_import::import_musicxml;
    let Value::Score(original) = run(r#"score { timeline { part "Choir & strings" {
        @midi_program 53; 1 c4;
    }; }; };"#)
    .unwrap() else {
        panic!("Expected a score")
    };
    let mut xml = Vec::new();
    MusicXmlExporter.export(&original, &mut xml).unwrap();
    let xml = String::from_utf8(xml).unwrap();
    assert!(xml.contains("<instrument-name>Choir &amp; strings</instrument-name>"));
    let imported = import_musicxml(&xml).unwrap();
    assert!(imported.warnings.is_empty(), "{:?}", imported.warnings);
    let Value::Score(restored) = run(&imported.source).unwrap() else {
        panic!("Expected a score")
    };
    let midi = |score: &_| {
        let mut output = Vec::new();
        MidiExporter.export(score, &mut output).unwrap();
        output
    };
    assert_eq!(midi(&original), midi(&restored));

    let invalid = import_musicxml(&xml.replace("<midi-program>53", "<midi-program>129")).unwrap();
    assert!(invalid.warnings[0]
        .contains("Unsupported or ambiguous MIDI program (1, first in Choir & strings)"));
    assert!(!invalid.source.contains("@midi_program"));
}

#[test]
fn musicxml_round_trip_preserves_named_dynamics_on_their_voices() {
    use carmen_lang::musicxml_import::import_musicxml;
    let source = include_str!("../../tests/fixtures/workspace/dynamics-study.carmen");
    let evaluate = |source| match run(source).unwrap() {
        Value::Score(score) => score,
        _ => panic!("Expected a score"),
    };
    let score = evaluate(source);
    let mut xml = Vec::new();
    MusicXmlExporter.export(&score, &mut xml).unwrap();
    let xml = String::from_utf8(xml).unwrap();
    assert_eq!(xml.matches("<dynamics>").count(), 6);
    let imported = import_musicxml(&xml).unwrap();
    assert!(imported.warnings.is_empty(), "{:?}", imported.warnings);
    let notes = |source: &_| {
        Performance::from_score(source)
            .unwrap()
            .tracks
            .into_iter()
            .map(|track| {
                track
                    .notes
                    .iter()
                    .map(|note| (note.start, note.end, note.midi, note.velocity))
                    .collect::<Vec<_>>()
            })
            .collect::<Vec<_>>()
    };
    assert_eq!(notes(&score), notes(&evaluate(&imported.source)));
}

#[test]
fn musicxml_deduplicates_repeated_dynamics_and_keeps_attacks_and_hairpin_resets() {
    let export = |source: &str| {
        let Value::Score(score) = run(source).unwrap() else {
            panic!("Expected a score");
        };
        let mut xml = Vec::new();
        MusicXmlExporter.export(&score, &mut xml).unwrap();
        String::from_utf8(xml).unwrap()
    };

    let repeated = export(
        r#"score "Rep" { timeline { part "Flute" { make_phrase(repeat(1/8, 4), [c4, d4, e4, f4], ["p", "p", "f", "f"]); }; }; };"#,
    );
    assert_eq!(repeated.matches("<dynamics>").count(), 2);
    assert_eq!(repeated.matches("<p/>").count(), 1);
    assert_eq!(repeated.matches("<f/>").count(), 1);

    let attacks =
        export(r#"score "Atk" { timeline { part "Flute" { 1/4 c4 sfz; 1/4 d4 sfz; }; }; };"#);
    assert_eq!(attacks.matches("<sfz/>").count(), 2);

    let hairpin_reset = export(
        r#"score "Hp" { timeline { part "Flute" { @hairpin (0, 1/2, "crescendo"); 1/4 c4 p; 1/4 d4; 1/4 e4 p; }; }; };"#,
    );
    assert_eq!(hairpin_reset.matches("<p/>").count(), 2);
}

#[test]
fn changed_bars_reports_key_and_staff_clef_changes() {
    let evaluate = |key, clef| {
        match run(&format!(
        "score {{ @key_signature \"{key}\"; timeline {{ part \"Lead\" {{ staff 1 {{ 1 c4; @clef \"{clef}\"; 1 d4; }}; }}; }}; }};"
    )).unwrap() {
        Value::Score(score) => ScoreAnalysis::from_score(&score).unwrap(),
        _ => panic!("Expected a score"),
    }
    };
    let ScoreChanges::Bars(changes) = evaluate("C major", "treble")
        .changed_bars(&evaluate("G major", "bass"))
        .unwrap()
    else {
        panic!("Expected changed bars")
    };
    assert_eq!(
        changes
            .iter()
            .map(|change| (change.bar, change.kinds.as_slice()))
            .collect::<Vec<_>>(),
        [
            (1, &[ChangeKind::KeySignature][..]),
            (2, &[ChangeKind::Clef][..])
        ]
    );
}

#[test]
fn selected_explicit_midi_channel_is_independent_of_full_score_player_budget() {
    let others = (0..16)
        .map(|index| {
            format!("movement \"M{index}\" {{ timeline {{ part \"P{index}\" {{ 1 c4; }}; }}; }};")
        })
        .collect::<String>();
    let Value::Score(score) = run(&format!(
        "score {{ movement \"Cue\" {{ @tempo 96; @time_signature 3/4; timeline {{ part \"Reeds\" {{ @player \"reeds\"; @channel 6; @midi_program 72; 1/2 g4; 1/4 ~; }}; }}; }}; {others} }};"
    )).unwrap() else { panic!("Expected a score") };
    assert!(MidiExporter.export(&score, &mut Vec::new()).is_err());
    let clip = MidiExporter::clip_player(&score, 0.25, 0.75, "reeds").unwrap();
    assert_eq!(&clip[8..12], &[0, 0, 0, 1]);
    let midi = Midi::parse(&clip);
    assert_eq!(midi.programs, [(Fraction::new(0, 1), 5, 71)]);
    assert_eq!(midi.notes, [(67, Fraction::new(0, 1), Fraction::new(1, 4))]);
    assert_eq!(midi.track_ends, [Fraction::new(1, 2)]);
    assert_eq!(midi.tempos, [(Fraction::new(0, 1), 625_000)]);
    assert_eq!(midi.meters, [(Fraction::new(0, 1), 3, 4)]);
}

#[test]
fn printable_player_part_keeps_the_conductor_clock_and_tacet_bars() {
    let Value::Score(score) = run(r#"
        score "Parts" { timeline {
            part "Piano" { 1/1 c4; @tempo 72; @rehearsal "Coda"; @time_signature 3/4; 3/4 g4; };
            part "Violin" { 1/4 e4; };
        }; };
    "#)
    .unwrap() else {
        panic!("Expected score")
    };
    let player = score.player_part(1, 2).unwrap();
    let (performance, movements) = Performance::from_score_with_movements(&player).unwrap();
    assert_eq!(performance.length, Fraction::new(7, 4));
    assert_eq!(performance.tracks.len(), 1);
    assert_eq!(performance.tracks[0].name, "Violin");
    assert_eq!(performance.tracks[0].notes.len(), 1);
    let coda = Fraction::new(1, 1);
    assert_eq!(performance.tempos[&coda], 833_333);
    assert_eq!(performance.meters[&coda], (3, 4));
    assert_eq!(movements[0].rehearsal_marks[&coda], ["Coda"]);
}

#[test]
fn print_layouts_override_only_the_selected_player_and_preserve_exchange() {
    let file = concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/tests/fixtures/workspace/print-layout.carmen"
    );
    let source = include_str!("../../tests/fixtures/workspace/print-layout.carmen");
    let Value::Score(score) = run(source).unwrap() else {
        panic!("Expected a score");
    };
    let plain_source = source
        .lines()
        .filter(|line| !line.contains("@page"))
        .collect::<Vec<_>>()
        .join("\n");
    let Value::Score(plain) = run(&plain_source).unwrap() else {
        panic!("Expected a score");
    };
    for exporter in [&MidiExporter as &dyn Exporter, &MusicXmlExporter] {
        let mut with_layout = Vec::new();
        let mut without_layout = Vec::new();
        exporter.export(&score, &mut with_layout).unwrap();
        exporter.export(&plain, &mut without_layout).unwrap();
        assert_eq!(with_layout, without_layout);
    }

    for (options, paper, staff_size) in [
        (&[][..], "a3landscape", "16"),
        (&["--part", "1"][..], "a4", "20"),
        (&["--movement", "1", "--part", "2"][..], "letter", "19.5"),
    ] {
        let output = std::process::Command::new(env!("CARGO_BIN_EXE_carmen"))
            .args(["--export", "lilypond"])
            .args(options)
            .arg(file)
            .output()
            .unwrap();
        assert!(
            output.status.success(),
            "{}",
            String::from_utf8_lossy(&output.stderr)
        );
        let notation = String::from_utf8(output.stdout).unwrap();
        assert!(notation.contains(&format!("set-default-paper-size \"{paper}\"")));
        assert!(notation.contains(&format!("set-global-staff-size {staff_size}")));
        assert_eq!(notation.matches("set-default-paper-size").count(), 1);
    }
    let inherited = source.replace("@page (\"a4\", \"portrait\", 20);", "");
    let Value::Score(inherited) = run(&inherited).unwrap() else {
        panic!("Expected inherited layout");
    };
    let mut notation = Vec::new();
    LilyPondExporter {}
        .export(&inherited.player_part(1, 1).unwrap(), &mut notation)
        .unwrap();
    assert!(String::from_utf8(notation)
        .unwrap()
        .contains("set-default-paper-size \"a3landscape\""));

    for malformed in [
        "score { @page (\"other\", \"portrait\", 20); };",
        "score { @page (\"a4\", \"sideways\", 20); };",
        "score { @page (\"a4\", \"portrait\", 41); };",
        "score { timeline { @page (\"a4\", \"portrait\", 20); }; };",
        "part { 1/4 c4; @page (\"a4\", \"portrait\", 20); };",
    ] {
        assert!(run(malformed).is_err(), "{malformed}");
    }
}

#[test]
fn print_headings_use_the_score_font_and_player_overrides() {
    let source = r#"
        score "Fractures & returns" {
            @composer "Carmen";
            @heading_font "Space Grotesk";
            @page ("a4", "portrait", 16);
            movement "Étude II" { timeline {
                part "Flute" { 1/1 tune(d4, 25); };
                part "Viola" { @heading_font "Times New Roman"; 1/1 a3; };
                part "Cello" { @heading_font "default"; 1/1 a2; };
            }; };
        };
    "#;
    let Value::Score(score) = run(source).unwrap() else {
        panic!("Expected a score");
    };
    let engrave = |score: &carmen_lang::core::Score, fallback: Option<&str>| {
        let mut output = Vec::new();
        LilyPondExporter {}
            .export_with_heading_font(score, &mut output, fallback)
            .unwrap();
        String::from_utf8(output).unwrap()
    };
    let full = engrave(&score, Some("Another font"));
    assert!(full.contains(
        r#"title = \markup \override #'(font-name . "Space Grotesk, Bold") "Fractures & returns""#
    ));
    assert!(
        full.contains(r#"piece = \markup \override #'(font-name . "Space Grotesk,") "Étude II""#)
    );
    assert!(full.contains(r#"composer = "Carmen""#));
    assert!(full.contains("set-global-staff-size 16"));
    assert!(full.contains("independent microtonal pitch bends"));
    assert!(!full.contains("Another font") && !full.contains("Times New Roman"));
    let inherited = engrave(&score.player_part(1, 1).unwrap(), None);
    assert!(inherited.contains("Space Grotesk, Bold"));
    let override_notation = engrave(&score.player_part(1, 2).unwrap(), None);
    assert!(override_notation.contains("Times New Roman, Bold"));
    let default = engrave(&score.player_part(1, 3).unwrap(), Some("Another font"));
    assert!(default.contains(r#"title = "Fractures & returns""#));
    assert!(!default.contains("font-name ."));

    let plain = source
        .lines()
        .map(|line| {
            line.split_once("@heading_font")
                .map_or(line.to_owned(), |(before, rest)| {
                    format!("{before}{}", rest.split_once(';').unwrap().1)
                })
        })
        .collect::<Vec<_>>()
        .join("\n");
    let Value::Score(plain) = run(&plain).unwrap() else {
        panic!("Expected a score");
    };
    assert!(engrave(&plain, Some("Space Grotesk")).contains("Space Grotesk, Bold"));
    for exporter in [&MidiExporter as &dyn Exporter, &MusicXmlExporter] {
        let mut before = Vec::new();
        let mut after = Vec::new();
        exporter.export(&plain, &mut before).unwrap();
        exporter.export(&score, &mut after).unwrap();
        assert_eq!(before, after);
    }

    for invalid in [
        r#"score { @heading_font " "; };"#,
        r#"score { @heading_font "One, Two"; };"#,
        r#"score { @heading_font 12; };"#,
        r#"score { timeline { @heading_font "Space Grotesk"; }; };"#,
        r#"score { movement { @heading_font "Space Grotesk"; }; };"#,
        r#"score { timeline { part { 1/4 c4; @heading_font "Space Grotesk"; }; }; };"#,
    ] {
        assert!(run(invalid).is_err(), "{invalid}");
    }
}

#[test]
fn movement_navigation_uses_local_measures_and_preserves_the_selected_context() {
    let Value::Score(score) = run(r#"
        score "Long form" { @composer "Ensemble"; @tempo 96;
            movement "Opening" { timeline { part "Piano" { 1/1 c4; }; }; };
            movement "Answer" { @time_signature 3/4; @tempo 72; timeline { part "Piano" {
                1/2 ~; 1/4 b#4; @time_signature 2/4; 1/2 g4;
            }; }; };
        };
    "#)
    .unwrap() else {
        panic!("Expected score")
    };
    let (_, movements) = Performance::from_score_with_movements(&score).unwrap();
    assert_eq!(movements[1].name, "Answer");
    assert_eq!(movements[1].tracks, 1..2);
    assert_eq!(
        movements[1].bar_range(2..=2).unwrap(),
        Fraction::new(7, 4)..Fraction::new(9, 4)
    );
    assert!(movements[1].bar_range(3..=3).is_err());
    assert!(movements[1].bar_range(0..=1).is_err());

    let answer = score.movement_score(2).unwrap();
    let mut xml = Vec::new();
    MusicXmlExporter.export(&answer, &mut xml).unwrap();
    let xml = String::from_utf8(xml).unwrap();
    assert!(xml.contains("<movement-title>Answer</movement-title>"));
    assert!(xml.contains("<creator type=\"composer\">Ensemble</creator>"));
    assert!(xml.contains("<beats>3</beats><beat-type>4</beat-type>"));
    assert!(xml.contains("<beats>2</beats><beat-type>4</beat-type>"));
    assert!(xml.contains("<step>B</step><alter>1</alter><octave>4</octave>"));
    let mut output = Vec::new();
    MidiExporter.export(&answer, &mut output).unwrap();
    let midi = Midi::parse(&output);
    assert_eq!(midi.track_names, ["Piano"]);
    assert_eq!(midi.tempos, [(Fraction::new(0, 1), 833_333)]);
    assert_eq!(
        midi.notes[0],
        (72, Fraction::new(1, 2), Fraction::new(1, 4))
    );
    assert!(score.movement_score(0).is_none() && score.movement_score(3).is_none());
}

#[test]
fn cancellation_rejects_a_request_and_a_fresh_request_can_evaluate() {
    let cancelled = EvaluationCancellation::default();
    cancelled.clone().cancel();
    let error = run_cancellable("1/4 c4;", &cancelled).unwrap_err();
    assert!(error.source.to_string().contains("Evaluation cancelled"));
    assert_eq!(
        run_cancellable("1/4 c4;", &EvaluationCancellation::default())
            .unwrap()
            .to_string(),
        "1/4 c4"
    );
}

fn written_analysis(source: &str) -> ScoreAnalysis {
    let Value::Score(score) = run(source).unwrap() else {
        panic!("Expected a score")
    };
    ScoreAnalysis::from_score(&score).unwrap()
}

#[test]
fn written_harmony_keeps_ornamented_notes_whole_without_changing_playback() {
    let Value::Score(score) = run(r#"score { @tempo 120; timeline {
        part "Clarinet" {
            @transpose_instrument (-1, -2);
            1/4 tune(c4, -25) f trill;
            @tempo 60; 1/4 tune(c4, -25) tremolo;
            with_grace(1/4 g4 staccato, 1/16 d5); 1/4 ~;
        };
        part "Bass" { 1/8 tune(c3, -25); 1/8 ~; 1/2 e3; 1/4 ~; };
    }; };"#)
    .unwrap() else {
        panic!("Expected score")
    };
    let zero = Fraction::new(0, 1);
    let quarter = Fraction::new(1, 4);
    let half = Fraction::new(1, 2);
    let release = Fraction::new(3, 4);
    let analysis = ScoreAnalysis::from_score(&score).unwrap();
    let harmony = analysis.written_harmony();
    assert_eq!(
        harmony.changes,
        [
            (zero, vec![1175]),
            (quarter, vec![400, 1175]),
            (half, vec![400, 700]),
            (release, vec![]),
        ]
    );
    let notes: Vec<_> = harmony
        .notes
        .iter()
        .filter(|note| note.voice.part == 0)
        .map(|note| (note.time.clone(), note.written, note.cents, note.velocity))
        .collect();
    assert_eq!(
        notes,
        [
            (zero..quarter, "tune(c4, -25)", 5975, 96),
            (quarter..half, "tune(c4, -25)", 5975, 96),
            (half..release, "g4", 6700, 96),
        ]
    );

    let performance = Performance::from_score(&score).unwrap();
    let played = &performance.tracks[0].notes;
    assert!(played.iter().any(|n| n.start < quarter && n.midi == 60));
    assert!(played.iter().any(|n| quarter < n.start && n.start < half));
    assert!(carmen_lang::analysis::harmonic_changes(&performance)
        .iter()
        .any(|(at, classes)| *at < quarter && classes.contains(&175)));
}

#[test]
fn written_harmony_joins_only_tied_pitches_and_keeps_reattacks_across_movements() {
    let analysis = written_analysis(
        r#"score {
            movement "Opening" { timeline { part {
                1/4 (c4, e4) tie; 1/4 (bs3, g4); 1/4 (c4, g4);
            }; }; };
            movement "Answer" { timeline { part { 1/4 (c5, g5); }; }; };
        };"#,
    );
    let harmony = analysis.written_harmony();
    let zero = Fraction::new(0, 1);
    let quarter = Fraction::new(1, 4);
    assert_eq!(
        harmony.changes,
        [(zero, vec![0, 400]), (quarter, vec![0, 700])]
    );
    let roots: Vec<_> = harmony
        .notes
        .iter()
        .filter(|note| note.cents % 1200 == 0)
        .map(|note| (note.voice.movement, note.time.clone(), note.written))
        .collect();
    assert_eq!(
        roots,
        [
            (0, zero..Fraction::new(1, 2), "c4"),
            (0, Fraction::new(1, 2)..Fraction::new(3, 4), "c4"),
            (1, Fraction::new(3, 4)..Fraction::new(1, 1), "c5"),
        ]
    );
}

#[test]
fn rhythm_alignment_preserves_exact_voice_attacks_and_ignores_sustains_and_rests() {
    let source = include_str!("../fixtures/workspace/interference.carmen");
    let a = written_analysis(source);
    let b = written_analysis(&source.replace("1/20", "1/24"));
    let zero = Fraction::new(0, 1);
    let quarter = Fraction::new(1, 4);
    let first_beat = |times: Vec<Fraction>| {
        times
            .into_iter()
            .filter(|&time| time < quarter)
            .collect::<Vec<_>>()
    };
    assert_eq!(a.voices[0].address.staff, Some(0));
    assert_eq!(a.voices[1].address.voice, 1);
    assert_eq!(a.voices[1].attacks, b.voices[1].attacks);
    assert_eq!(a.voices[2].attacks, b.voices[2].attacks);
    assert_eq!(
        first_beat(a.voices[0].attacks.iter().copied().collect()),
        (0..5).map(|i| Fraction::new(i, 20)).collect::<Vec<_>>()
    );
    assert_eq!(
        first_beat(b.voices[0].attacks.iter().copied().collect()),
        (0..5).map(|i| Fraction::new(i, 24)).collect::<Vec<_>>()
    );
    assert_eq!(first_beat(a.shared_attacks(0, 1).unwrap()), [zero]);
    assert_eq!(
        first_beat(b.shared_attacks(0, 1).unwrap()),
        [zero, Fraction::new(1, 8)]
    );

    let sustain = written_analysis(
        r#"score "Sustain" { @time_signature 1/4; timeline {
        part "Chord" { 1/2 (c4, e4); }; part "Entry" { 1/4 ~; 1/4 g4; };
    }; };"#,
    );
    assert_eq!(
        sustain.voices[0]
            .attacks
            .iter()
            .copied()
            .collect::<Vec<_>>(),
        [zero]
    );
    assert_eq!(
        sustain.voices[1]
            .attacks
            .iter()
            .copied()
            .collect::<Vec<_>>(),
        [quarter]
    );
    assert!(sustain.shared_attacks(0, 1).unwrap().is_empty());
}

#[test]
fn attack_map_groups_exact_starts_and_ignores_rests_and_tie_continuations() {
    let Value::Score(score) = run(r#"score "A & B" { timeline {
        part "Keys <left>" {
            1/8 (c4, e4) tie; 1/8 (c4, e4) tie; 1/8 (c4, g4); 1/8 ~; 1/2 c4;
        };
        part "Wind" { 1/8 ~; 1/8 d4; 1/4 f4; 1/2 ~; };
    }; };"#)
    .unwrap() else {
        panic!("Expected score")
    };
    let analysis = ScoreAnalysis::from_score(&score).unwrap();
    assert_eq!(
        analysis.shared_attacks(0, 1).unwrap(),
        [Fraction::new(1, 4)]
    );
    let svg = carmen_lang::analysis::attack_map_svg(&score, None).unwrap();
    let xml = roxmltree::Document::parse(&svg).unwrap();
    assert!(svg.contains("A &amp; B"));
    assert!(svg.contains("Keys &lt;left&gt;"));
    let attacks: Vec<_> = xml
        .descendants()
        .filter_map(|group| {
            let at = group.attribute("data-position")?;
            let dots = group
                .children()
                .filter(|node| node.has_tag_name("circle"))
                .count();
            let joined = group.children().any(|node| node.has_tag_name("path"));
            Some((at, dots, joined))
        })
        .collect();
    assert_eq!(
        attacks,
        [
            ("0/1", 1, false),
            ("1/8", 1, false),
            ("1/4", 2, true),
            ("1/2", 1, false)
        ]
    );
}

#[test]
fn cli_attack_map_marks_the_mallet_trios_last_downbeat() {
    let output = std::process::Command::new(env!("CARGO_BIN_EXE_carmen"))
        .args(["--export", "attack-map", "examples/mallet-trio.carmen"])
        .output()
        .unwrap();
    assert!(output.status.success(), "{:?}", output.stderr);
    let svg = String::from_utf8(output.stdout).unwrap();
    let xml = roxmltree::Document::parse(&svg).unwrap();
    let downbeat = xml
        .descendants()
        .find(|node| node.attribute("data-position") == Some("49/8"))
        .unwrap();
    assert_eq!(
        downbeat
            .children()
            .filter(|node| node.has_tag_name("circle"))
            .count(),
        3
    );
    assert!(downbeat.children().any(|node| node.has_tag_name("path")));
}

#[test]
fn rhythm_csv_exports_exact_attacks_and_the_selected_passage() {
    let source = include_str!("../fixtures/workspace/interference.carmen");
    let take = |name: &str, source: &str| {
        written_analysis(source)
            .rhythm_csv(
                RhythmScope::Passage {
                    voices: [0, 1],
                    whole_notes: 0.0..0.25,
                },
                Some(name),
            )
            .unwrap()
    };
    let before = take("Original", source);
    let after = take("=Revised", &source.replace("1/20", "1/24"));
    assert_eq!(before.lines().count(), 10);
    assert_eq!(after.lines().count(), 10);
    assert!(before.contains(",upper,1/20,1/5,false,0,0.25"));
    assert!(before.contains(",lower,1/8,1/2,false,0,0.25"));
    assert!(after.contains(",upper,1/8,1/2,true,0,0.25"));
    assert!(after.contains(",lower,1/8,1/2,true,0,0.25"));
    assert!(after
        .lines()
        .skip(1)
        .all(|line| line.starts_with("\"'=Revised\",")));
    assert!(!after.contains("\"Reeds\""));

    let fixture = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures/workspace/cue-sheet.carmen");
    let output = std::process::Command::new(env!("CARGO_BIN_EXE_carmen"))
        .args(["--export", "rhythm-analysis", "--movement", "2"])
        .arg(fixture)
        .output()
        .unwrap();
    assert!(output.status.success(), "{:?}", output.stderr);
    let csv = String::from_utf8(output.stdout).unwrap();
    assert!(csv.lines().count() > 1);
    assert!(csv.lines().skip(1).all(|line| line.starts_with("\"\",2,")));
}

#[test]
fn compares_written_bars_by_movement_name_after_an_earlier_insertion_and_reordering() {
    let opening = r#"movement "I" { timeline { part "Pulse" { 1/1 g4; }; }; };"#;
    let middle = r#"movement "II" { timeline { part "Pulse" { 1/1 e4; }; }; };"#;
    let target = r#"movement "III" { timeline { part "Clarinet" { staff 1 { 1/1 c4; 1/1 b#4; }; };
        part "Pulse" { 1/1 g3; 1/1 g3; }; }; };"#;
    let a = format!("score \"Reading\" {{ {opening} {middle} {target} }};");
    let revised_opening = opening.replace("1/1 g4;", "1/1 g4; 1/1 ~;");
    let revised_target = target.replace("b#4", "c5");
    let b = format!("score \"Reading\" {{ {revised_target} {revised_opening} {middle} }};");
    let score = |source: &str| match run(source).unwrap() {
        Value::Score(score) => score,
        _ => panic!("Expected a score"),
    };
    let ScoreChanges::Bars(changes) = compare_movement_bars(&score(&a), &score(&b), "III").unwrap()
    else {
        panic!("Expected aligned bars within Movement III");
    };
    assert_eq!(changes.len(), 1);
    assert_eq!(changes[0].bar, 2);
    assert_eq!(changes[0].range.start, Fraction::new(1, 1));
    assert_eq!(changes[0].voice.name, "Clarinet");
    assert_eq!(changes[0].kinds, [ChangeKind::Spelling]);
    let duplicate = format!("score \"Other\" {{ {target} {revised_target} }};");
    let error = compare_movement_bars(&score(&a), &score(&duplicate), "III").unwrap_err();
    assert!(error
        .source
        .to_string()
        .contains("repeated in the second take"));
    assert!(compare_movement_bars(&score(&a), &score(&b), "Missing").is_err());

    let folder =
        std::env::temp_dir().join(format!("carmen-written-changes-{}", std::process::id()));
    std::fs::create_dir(&folder).unwrap();
    let before = folder.join("before.carmen");
    let after = folder.join("after.carmen");
    std::fs::write(&before, a).unwrap();
    std::fs::write(&after, b).unwrap();
    let output = std::process::Command::new(env!("CARGO_BIN_EXE_carmen"))
        .args(["--compare-bars", "--movement", "III"])
        .args([before, after])
        .output()
        .unwrap();
    std::fs::remove_dir_all(folder).unwrap();
    assert!(output.status.success(), "{:?}", output.stderr);
    let result = String::from_utf8(output.stdout).unwrap();
    assert_eq!(result.lines().count(), 2);
    assert!(result.ends_with("\"III\",2,1,\"Clarinet\",1,1,1/1,2/1,spelling\r\n"));
}

#[test]
fn changed_bars_respects_written_spelling_rational_time_and_meter_structure() {
    let source = include_str!("../fixtures/workspace/chamber-exchange.carmen");
    let a = written_analysis(source);
    let b = written_analysis(&source.replace("b#4", "c5"));
    let ScoreChanges::Bars(changes) = a.changed_bars(&b).unwrap() else {
        panic!("Expected aligned bars")
    };
    assert_eq!(changes.len(), 1);
    let change = &changes[0];
    assert_eq!(
        (change.voice.name.as_str(), change.voice.staff, change.bar),
        ("Piano", Some(1), 3)
    );
    assert_eq!(change.kinds, [ChangeKind::Spelling]);
    assert_eq!(change.range.start, Fraction::new(5, 4));
    assert_eq!(
        a.changed_bars(&written_analysis(&source.replacen("4/4", "2/4", 1)))
            .unwrap(),
        ScoreChanges::MeterMismatch(Fraction::new(0, 1))
    );
    assert_eq!(
        a.changed_bars(&written_analysis(
            &source.replace("3/4 fs4;", "3/4 fs4; 1/1 ~;")
        ))
        .unwrap(),
        ScoreChanges::StructureMismatch
    );

    let source = include_str!("../fixtures/workspace/interference.carmen");
    let ScoreChanges::Bars(changes) = written_analysis(source)
        .changed_bars(&written_analysis(&source.replace("1/20", "1/24")))
        .unwrap()
    else {
        panic!("Expected aligned bars")
    };
    assert_eq!(changes.len(), 1);
    assert_eq!(
        (changes[0].voice.name.as_str(), changes[0].voice.voice),
        ("Glass", 0)
    );
    assert_eq!(changes[0].kinds, [ChangeKind::Rhythm]);
}

#[test]
fn audition_and_midi_preserve_polyrhythms_and_shared_tempo() {
    let source = include_str!("../fixtures/workspace/interference.carmen");
    let Value::Score(score) = run(source).unwrap() else {
        panic!("Expected a score")
    };
    let performance = Performance::from_score(&score).unwrap();
    assert_eq!(performance.tracks[0].name, "Glass");
    assert_eq!(performance.tracks[1].notes[0].start, Fraction::new(1, 4));
    assert!(performance.tracks[0]
        .notes
        .iter()
        .any(|note| note.start == Fraction::new(1, 20)));
    assert!(performance.tracks[0]
        .notes
        .iter()
        .any(|note| note.start == Fraction::new(1, 16)));
    assert!(performance.tracks[0]
        .notes
        .iter()
        .any(|note| note.start == Fraction::new(2, 7)));

    let mut output = Vec::new();
    MidiExporter.export(&score, &mut output).unwrap();
    let midi = Midi::parse(&output);
    assert_eq!(midi.track_names, ["Glass", "Reeds"]);
    assert_eq!(
        midi.tempos,
        [
            (Fraction::new(0, 1), 555_556),
            (Fraction::new(1, 2), 714_286),
        ]
    );
    let mut events: Vec<_> = performance
        .tracks
        .iter()
        .flat_map(|track| &track.notes)
        .map(|note| (note.midi, note.start, note.end - note.start))
        .collect();
    events.sort_by_key(|&(pitch, time, _)| (time, pitch));
    assert_eq!(midi.notes, events);
}

#[test]
fn selected_atonal_expression_uses_the_existing_analysis_functions() {
    let value = run(include_str!("../fixtures/workspace/tetrachord.carmen")).unwrap();
    assert_eq!(value.to_string(), "[1, 1, 1, 1, 1, 1]");
}

#[test]
fn traces_two_uses_of_the_same_transposed_note_after_a_pickup_edit() {
    let original = include_str!("../fixtures/workspace/motif-trace.carmen");
    let revised = original.replace("[c4, g4]", "[~, c4, g4]");
    for (source, pickup) in [(original, 0), (&revised, 1)] {
        let traced = run_with_source_trace(source).unwrap();
        assert_eq!(traced, run(source).unwrap());
        let Value::Score(score) = traced else {
            panic!("Expected a score")
        };
        let performance = Performance::from_score(&score).unwrap();
        let notes = &performance.tracks[0].notes;
        let first = notes[0].source.as_deref().unwrap();
        let later = notes[2].source.as_deref().unwrap();
        let snippet = |span: carmen_lang::errors::Span| -> String {
            source
                .chars()
                .skip(span.start.offset)
                .take(span.end.offset - span.start.offset)
                .collect()
        };
        assert_eq!(first.authored, later.authored);
        assert_eq!(snippet(first.authored), "c4");
        assert_eq!(first.transformation, later.transformation);
        assert_eq!(
            snippet(first.transformation.unwrap()),
            "motif |> transpose(7)"
        );
        assert_ne!(first.occurrence, later.occurrence);
        assert_eq!(snippet(first.occurrence.unwrap()), "answer");
        assert_eq!(snippet(later.occurrence.unwrap()), "answer");
        assert_eq!(notes[0].start, Fraction::new(pickup, 8));
        assert_eq!(notes[2].start, Fraction::new(8 + pickup * 2, 8));
        assert_eq!(
            performance.tracks[1]
                .notes
                .iter()
                .map(|note| note.start)
                .collect::<Vec<_>>(),
            (0..4)
                .map(|beat| Fraction::new(beat, 4))
                .collect::<Vec<_>>()
        );
    }
}

#[test]
fn midi_clip_clips_boundary_notes_and_keeps_tempo_pickup_and_trailing_silence() {
    let Value::Score(score) = run(r#"
        score "Clip" { @tempo 120; timeline { part "Piano" {
            1/8 ~; 1/4 c4; @tempo 90; 1/8 ~; 1/8 eb4; 1/1 ~;
        }; }; };
    "#)
    .unwrap() else {
        panic!("Expected score")
    };
    let performance = Performance::from_score(&score).unwrap();
    let zero = Fraction::new(0, 1);
    let midi = Midi::parse(&MidiExporter::clip(&performance, 0.25, 0.75).unwrap());
    assert_eq!(midi.track_names, ["Piano"]);
    assert_eq!(midi.track_ends, [Fraction::new(1, 2); 2]);
    assert_eq!(
        midi.tempos,
        [(zero, 500_000), (Fraction::new(1, 8), 666_667)]
    );
    assert_eq!(
        midi.notes,
        [
            (60, zero, Fraction::new(1, 8)),
            (63, Fraction::new(1, 4), Fraction::new(1, 8))
        ]
    );
    let leading = Midi::parse(&MidiExporter::clip(&performance, 0.0, 0.5625).unwrap());
    assert_eq!(leading.notes[0].1, Fraction::new(1, 8));
    assert_eq!(leading.notes[1].2, Fraction::new(1, 16));
    let late = Midi::parse(&MidiExporter::clip(&performance, 0.5, 0.625).unwrap());
    assert_eq!(late.tempos, [(zero, 666_667)]);
    assert!(MidiExporter::clip(&performance, f64::NAN, 1.0).is_err());
    assert!(MidiExporter::clip(&performance, 2.0, 3.0).is_err());
}

#[test]
fn player_midi_clip_keeps_routing_shared_clock_and_passage_tail() {
    let source = r#"score "Replacing a lane" { @tempo 120; timeline {
        part "Other" { 3/8 ~; @tempo 90; @time_signature 3/4; 1/1 g5; };
        part "Written name" { @player "Stable lead"; @midi_program 74;
            1/8 ~; 1/4 c4; 1/8 ~; 1/8 eb4; 1/1 ~;
        };
    }; };"#;
    let Value::Score(score) = run(source).unwrap() else {
        panic!("Expected score")
    };
    let all = Midi::parse(&MidiExporter::clip_score(&score, 0.25, 0.75).unwrap());
    let bytes = MidiExporter::clip_player(&score, 0.25, 0.75, "Stable lead").unwrap();
    assert_eq!(&bytes[8..12], &[0, 0, 0, 1]);
    let lead = Midi::parse(&bytes);
    assert_eq!(
        MidiExporter::clip_player_names(&score).unwrap(),
        ["Other", "Stable lead"]
    );
    assert_eq!(lead.track_names, ["Stable lead"]);
    assert_eq!(lead.tempos, all.tempos);
    assert_eq!(lead.meters, all.meters);
    assert_eq!(lead.track_ends, [Fraction::new(1, 2)]);
    assert_eq!(lead.programs, [(Fraction::new(0, 1), 1, 73)]);
    assert_eq!(
        lead.notes,
        [
            (60, Fraction::new(0, 1), Fraction::new(1, 8)),
            (63, Fraction::new(1, 4), Fraction::new(1, 8))
        ]
    );
    assert!(MidiExporter::clip_player(&score, 0.25, 0.75, "Written name").is_err());

    let path =
        std::env::temp_dir().join(format!("carmen-clip-player-{}.carmen", std::process::id()));
    std::fs::write(&path, source).unwrap();
    let output = std::process::Command::new(env!("CARGO_BIN_EXE_carmen"))
        .args(["--midi-clip", "--player", "Stable lead", "1/4", "3/4"])
        .arg(&path)
        .output()
        .unwrap();
    std::fs::remove_file(path).unwrap();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    assert_eq!(output.stdout, bytes);
}

#[test]
fn musicxml_engraves_separate_voices_and_preserves_written_pitch_and_barline_ties() {
    let export = |source| {
        let Value::Score(score) = run(source).unwrap() else {
            panic!("Expected score")
        };
        let mut data = Vec::new();
        MusicXmlExporter.export(&score, &mut data).unwrap();
        String::from_utf8(data).unwrap()
    };
    let rhythms = export(include_str!("../fixtures/workspace/interference.carmen"));
    assert!(rhythms.contains("<divisions>140</divisions>"));
    assert!(rhythms.contains("<voice>2</voice>"));
    assert!(rhythms.contains("<actual-notes>5</actual-notes><normal-notes>4</normal-notes>"));
    assert!(rhythms.contains("<actual-notes>7</actual-notes><normal-notes>4</normal-notes>"));
    assert!(rhythms.contains("<sound tempo=\"84\"/>"));
    let chamber = export(include_str!(
        "../fixtures/workspace/chamber-exchange.carmen"
    ));
    assert!(chamber.contains("<work-title>Chamber &amp; Exchange</work-title>"));
    assert!(chamber.contains("<staves>2</staves>"));
    assert!(chamber.contains("<clef number=\"2\"><sign>F</sign><line>4</line>"));
    assert!(chamber.contains("<beats>3</beats><beat-type>4</beat-type>"));
    assert!(chamber.contains("<step>B</step><alter>1</alter><octave>4</octave>"));
    assert!(chamber.contains("<step>E</step><alter>-1</alter><octave>4</octave></pitch><duration>1</duration><tie type=\"start\"/>"));
    assert!(chamber.contains("<step>E</step><alter>-1</alter><octave>4</octave></pitch><duration>1</duration><tie type=\"stop\"/>"));
    let Value::Score(multi) = run(include_str!(
        "../fixtures/score_fidelity/two_movements.carmen"
    ))
    .unwrap() else {
        panic!("Expected score")
    };
    let mut data = Vec::new();
    assert!(MusicXmlExporter.export(&multi, &mut data).is_err());
    assert!(data.is_empty());
}

#[test]
fn musicxml_graces_hairpin_and_repeat_round_trip_and_play() {
    use carmen_lang::musicxml_import::import_musicxml;

    let source = include_str!("../../tests/fixtures/workspace/gesture-study.carmen");
    let Value::Score(score) = run(source).unwrap() else {
        panic!("Expected score")
    };
    let mut xml = Vec::new();
    MusicXmlExporter.export(&score, &mut xml).unwrap();
    let xml = String::from_utf8(xml).unwrap();
    for token in [
        "<grace slash=\"yes\"/>",
        "<wedge type=\"crescendo\"",
        "<wedge type=\"stop\"",
        "direction=\"forward\"",
        "direction=\"backward\" times=\"3\"",
    ] {
        assert!(xml.contains(token), "Missing {token}");
    }
    let imported = import_musicxml(&xml).unwrap();
    assert!(imported.warnings.is_empty(), "{:?}", imported.warnings);
    let Value::Score(round_trip) = run(&imported.source).unwrap() else {
        panic!("Expected score")
    };
    let written = Performance::from_score(&round_trip).unwrap();
    let play = Performance::for_delivery(&round_trip).unwrap();
    let notes = &play.tracks[0].notes;
    assert_eq!(written.length, Fraction::new(2, 1));
    assert_eq!(play.length, Fraction::new(4, 1));
    assert_eq!((notes[0].midi, notes[0].start), (62, Fraction::new(0, 1)));
    assert_eq!((notes[1].midi, notes[1].start), (60, Fraction::new(1, 32)));
    assert!(notes[2].velocity < notes[3].velocity && notes[3].velocity < notes[4].velocity);
    assert_eq!(notes[5].start, Fraction::new(1, 1));
    assert_eq!(notes[10].start, Fraction::new(2, 1));
    assert_eq!(notes[15].start, Fraction::new(3, 1));
    let mut midi = Vec::new();
    MidiExporter.export(&round_trip, &mut midi).unwrap();
    assert_eq!(Midi::parse(&midi).notes.len(), notes.len());
    assert_eq!(
        Midi::parse(&MidiExporter::written_score(&round_trip).unwrap())
            .notes
            .len(),
        written.tracks[0].notes.len()
    );

    let mut lilypond = Vec::new();
    LilyPondExporter {}
        .export(&round_trip, &mut lilypond)
        .unwrap();
    let lilypond = String::from_utf8(lilypond).unwrap();
    for token in [
        r"\slashedGrace",
        r"\<",
        r"\!",
        r#"\bar ".|:""#,
        r#"\bar ":|.""#,
        r#"\bar "|.""#,
    ] {
        assert!(lilypond.contains(token), "Missing {token}");
    }
    let dotted = xml.replacen("<type>eighth</type>", "<type>128th</type><dot/>", 1);
    let dotted = import_musicxml(&dotted).unwrap();
    assert!(dotted.warnings.is_empty());
    assert!(dotted.source.contains("1/128. d4"));
    assert!(matches!(run(&dotted.source).unwrap(), Value::Score(_)));

    let complex = xml.replace(
        "<repeat direction=\"backward\"",
        "<ending number=\"1\" type=\"stop\"/><repeat direction=\"backward\"",
    );
    let imported = import_musicxml(&complex).unwrap();
    assert!(imported
        .warnings
        .iter()
        .any(|warning| warning.contains("Complex repeat")));
    assert!(!imported.source.contains("@repeat"));
}

#[test]
fn graph_preserves_unicode_ranges_dependencies_and_local_names() {
    use carmen_lang::editor::source_graph;
    let source = "include \"Motif-🎼.carmen\";\n// 🎹\nlet theme = 1/4 c4;\nlet answer = theme |> transpose(7);\ndef shadow(theme) { theme; };\nscore { timeline { part { answer; }; }; };";
    let graph = source_graph(source).unwrap();
    let nodes = graph.as_array().unwrap();
    assert_eq!(nodes.len(), 4);
    assert_eq!(nodes[1]["inputs"][0]["node"], 0);
    assert_eq!(nodes[3]["inputs"][0]["node"], 1);
    assert_eq!(nodes[2]["inputs"].as_array().unwrap().len(), 0);
    assert_eq!(nodes[1]["ports"][1]["text"], "7");
    let input = &nodes[1]["inputs"][0]["range"];
    let text: Vec<_> = source.encode_utf16().collect();
    let start = input[0].as_u64().unwrap() as usize;
    let end = input[1].as_u64().unwrap() as usize;
    assert_eq!(String::from_utf16(&text[start..end]).unwrap(), "theme");
}

#[test]
fn graph_cli_can_render_and_revise_an_entry() {
    use std::process::Command;

    let entry = concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/examples/countercurrent.carmen"
    );
    let cli = env!("CARGO_BIN_EXE_carmen");
    let dot = Command::new(cli)
        .args(["--graph", entry, "dot"])
        .output()
        .unwrap();
    assert!(dot.status.success());
    let dot = String::from_utf8(dot.stdout).unwrap();
    assert!(dot.starts_with("digraph Carmen {\n"));
    for edge in ["n0 -> n1;", "n1 -> n3;", "n2 -> n3;"] {
        assert_eq!(dot.matches(edge).count(), 1, "{dot}");
    }
    let revised = Command::new(cli)
        .args([
            "--graph-edit",
            entry,
            "answer",
            "theme |> with_rhythm([3/8, 1/8, 3/8, 1/8]);",
        ])
        .output()
        .unwrap();
    assert!(revised.status.success());
    let original = std::fs::read_to_string(entry).unwrap();
    assert_eq!(
        String::from_utf8(revised.stdout).unwrap(),
        original.replacen("[1/8, 3/8, 1/8, 3/8]", "[3/8, 1/8, 3/8, 1/8]", 1)
    );
    let edit = carmen_lang::editor::edit_graph_binding;
    let unicode = "include \"🎼.carmen\";\n// 🎹\nlet theme = 1/4 c4;\ntheme;\n";
    assert_eq!(
        edit(unicode, "theme", "1/8 e4").unwrap(),
        unicode.replace("1/4 c4", "1/8 e4")
    );
    assert!(edit(unicode, "theme", "1/4 c4; 1/4 d4;").is_err());
    assert!(edit("let theme = 1; let theme = 2;", "theme", "3").is_err());
}

#[test]
fn source_trial_changes_only_the_selected_bars_and_voice() {
    let original = include_str!("../../examples/countercurrent.carmen");
    let source = carmen_lang::editor::passage_trial_source(
        original,
        "Flute",
        1,
        5,
        6,
        "phrase |> transpose(7)",
    )
    .unwrap();
    assert!(
        carmen_lang::editor::passage_trial_source(original, "Flute", 1, 5, 6, "1; 2;").is_err()
    );
    let Value::Score(before) = run(original).unwrap() else {
        panic!("Expected written score")
    };
    let Value::Score(after) = run(&source).unwrap() else {
        panic!("Expected edited score")
    };
    let (before, movements) = Performance::from_score_with_movements(&before).unwrap();
    let after = Performance::from_score(&after).unwrap();
    let bars = movements[0].bar_range(5..=6).unwrap();
    assert_eq!(before.length, after.length);
    for (track, (before, after)) in before.tracks.iter().zip(&after.tracks).enumerate() {
        assert_eq!(before.notes.len(), after.notes.len());
        for (before, after) in before.notes.iter().zip(&after.notes) {
            assert_eq!((before.start, before.end), (after.start, after.end));
            let difference = if track == 0 && bars.contains(&before.start) {
                7
            } else {
                0
            };
            assert_eq!(before.midi + difference, after.midi);
        }
    }
}

#[test]
fn alternate_endings_and_string_technique_survive_delivery() {
    use carmen_lang::musicxml_import::import_musicxml;
    let source = include_str!("../../tests/fixtures/workspace/ensemble-expression.carmen");
    let Value::Score(score) = run(source).unwrap() else {
        panic!("Expected score")
    };
    let mut xml = Vec::new();
    MusicXmlExporter.export(&score, &mut xml).unwrap();
    let xml = String::from_utf8(xml).unwrap();
    assert!(xml.contains("<ending number=\"1\" type=\"start\"/>"));
    assert!(xml.contains("<ending number=\"2\" type=\"stop\"/>"));
    assert!(xml.contains("<note pizzicato=\"yes\">"));
    let imported = import_musicxml(&xml).unwrap();
    assert!(imported.warnings.is_empty(), "{:?}", imported.warnings);
    let Value::Score(score) = run(&imported.source).unwrap() else {
        panic!("Expected imported score")
    };
    let delivered = Performance::for_delivery(&score).unwrap();
    let notes = &delivered.tracks[0].notes;
    assert_eq!(
        notes.iter().map(|note| note.midi).collect::<Vec<_>>(),
        [48, 55, 57, 59, 52, 48, 53]
    );
    assert!(notes[1..5].iter().all(|note| note.pizzicato));
    assert!(!notes[5].pizzicato && !notes[6].pizzicato);
    let mut midi = Vec::new();
    MidiExporter.export(&score, &mut midi).unwrap();
    let midi = Midi::parse(&midi);
    assert!(midi
        .programs
        .iter()
        .any(|&(at, _, program)| at == Fraction::new(1, 1) && program == 45));
    assert!(midi
        .programs
        .iter()
        .any(|&(at, _, program)| at == Fraction::new(2, 1) && program == 42));

    let baseline = source.replace("@hairpin (0, 1, \"crescendo\");", "");
    let Value::Score(dry) = run(&baseline).unwrap() else {
        panic!("Expected dry score")
    };
    let ballistics = |score: &carmen_lang::core::Score, at| {
        let performance = Performance::from_score(score).unwrap();
        let audio =
            carmen_lang::audio::AudioRender::new(score, &performance, 0.0..1.0, |_| true).unwrap();
        let mut left = vec![0.0_f32; 4096];
        let mut right = left.clone();
        audio.fill(at, &mut left, &mut right);
        left.into_iter().map(|value| value * value).sum::<f32>()
    };
    let early = ballistics(&score, 18_000) / ballistics(&dry, 18_000);
    let late = ballistics(&score, 88_000) / ballistics(&dry, 88_000);
    assert!(
        late > early * 1.35,
        "A held note should swell above its dry reference"
    );
}

#[test]
fn spectral_assignment_fits_tuning_range_and_score_length() {
    let source = r#"
        let reading = score { timeline {
            part "Viola" { 1/1 c4; };
            part "Cello" { 1/1 c3; };
        }; };
        let frames = [[0, [[1, 440, -10]]], [1, [[1, 480, -18]]]];
        arrange_spectrum(reading, frames, 1, 1, [["Viola", 1, (g4, c5), [tune(a4, 17), b4]]]);
    "#;
    let Value::Score(score) = run(source).unwrap() else {
        panic!("Expected spectral score")
    };
    let performance = Performance::from_score(&score).unwrap();
    assert_eq!(performance.length, Fraction::new(1, 1));
    let viola = &performance.tracks[0].notes;
    assert_eq!(viola[0].pitch.cents(), 17);
    assert_eq!(viola[1].start, Fraction::new(1, 2));
    assert_eq!(performance.tracks[1].notes[0].midi, 48);
    let Value::Chord(voicing) =
        run("voice_lead((a3, c4), (tune(a4, 17), tune(c5, -31)), c3, c5);").unwrap()
    else {
        panic!("Expected tuned voicing")
    };
    assert_eq!(
        voicing
            .pitches
            .iter()
            .map(|pitch| pitch.cents())
            .collect::<Vec<_>>(),
        [17, -31]
    );
}

#[test]
fn rhythm_constraints_rank_different_playable_phrases() {
    let source = include_str!("../../tests/fixtures/workspace/rhythm-constraints.carmen");
    let read = |rank| {
        let source = source.replacen("realization(1,", &format!("realization({rank},"), 1);
        let Value::Score(score) = run(&source).unwrap() else {
            panic!("Expected solved rhythm")
        };
        Performance::from_score(&score).unwrap()
    };
    let one = read(1);
    let two = read(2);
    let attacks = |performance: &Performance| {
        performance.tracks[1]
            .notes
            .iter()
            .map(|note| note.start)
            .collect::<Vec<_>>()
    };
    assert_eq!(one.length, two.length);
    assert_eq!(attacks(&one).len(), 3);
    assert_ne!(attacks(&one), attacks(&two));
    assert!(run("rhythm_phrase([c4], [2, 1], 1/8);").is_err());
}

#[test]
fn passage_trial_source_preserves_trailing_instrument_overrides() {
    let source = r#"
score {
    timeline {
        part "Lead" { 1/4 c4; 1/4 d4; 1/4 e4; 1/4 f4; };
    };
};
@midi_program (1, "Lead", 40);
"#;
    let trial = carmen_lang::editor::passage_trial_source(
        source,
        "Lead",
        1,
        1,
        1,
        "phrase |> transpose(7)",
    )
    .unwrap();
    assert!(trial.contains("transform_passage("));
    assert!(trial
        .trim_end()
        .ends_with(r#"@midi_program (1, "Lead", 40);"#));
    let Value::Score(score) = run(&trial).unwrap() else {
        panic!("Expected score from passage trial");
    };
    let performance = Performance::from_score(&score).unwrap();
    assert_eq!(performance.tracks[0].notes[0].midi, 67);
    assert_eq!(
        performance.tracks[0].programs.get(&Fraction::new(0, 1)),
        Some(&39)
    );
}

#[test]
fn parser_depth_limit_and_interpreter_clone_work_limits_fail_cleanly() {
    let deeply_nested = format!("{}1{};", "(".repeat(200), ")".repeat(200));
    let parse_err = carmen_lang::parse(&deeply_nested).unwrap_err();
    assert!(matches!(
        parse_err.source,
        carmen_lang::errors::ErrorSource::Parsing(_)
    ));

    let mut blowup = String::from("let x0 = [1];\n");
    for i in 1..=25 {
        blowup.push_str(&format!("let x{i} = [x{}, x{}];\n", i - 1, i - 1));
    }
    blowup.push_str("x25;");
    let run_err = run(&blowup).unwrap_err();
    assert!(
        run_err.to_string().contains("work limit"),
        "unexpected error: {run_err}"
    );
}

#[test]
fn microtonal_diff_reports_pitch_change_not_spelling() {
    let before = run(r#"score { timeline { part "Lead" { 1/4 c4; }; }; };"#).unwrap();
    let after = run(r#"score { timeline { part "Lead" { 1/4 tune(c4, 50); }; }; };"#).unwrap();
    let (Value::Score(before), Value::Score(after)) = (before, after) else {
        panic!("Expected scores");
    };
    let changes = ScoreAnalysis::from_score(&before)
        .unwrap()
        .changed_bars(&ScoreAnalysis::from_score(&after).unwrap())
        .unwrap();
    let ScoreChanges::Bars(bars) = changes else {
        panic!("Expected comparable bars");
    };
    assert_eq!(bars.len(), 1);
    assert_eq!(
        bars[0].kinds,
        vec![carmen_lang::analysis::ChangeKind::Pitch]
    );
}

#[test]
fn part_merge_shifts_midi_event_delay_by_base_offset() {
    let source = r#"
let first_part = part "Lead" { 1/2 c4; };
let second_part = part "Lead" { @midi_event (1/4, "cc", 64, 127); 1/2 d4; };
score { timeline { first_part + second_part; }; };
"#;
    let Value::Score(score) = run(source).unwrap() else {
        panic!("Expected score");
    };
    let performance = Performance::from_score(&score).unwrap();
    assert_eq!(
        performance.tracks[0].midi_events,
        vec![(
            Fraction::new(3, 4),
            carmen_lang::core::MidiEvent::Control(64, 127)
        )]
    );
}

#[test]
fn unsupported_attribute_names_are_valid_identifiers_and_staff_and_number_validate() {
    assert_eq!(
        run("let legato = 1; let martellato = 2; let sforzando = 3; legato + martellato + sforzando;")
            .unwrap(),
        Value::Number(6.0)
    );
    assert!(run("part \"Piano\" { staff 0 { 1/4 c4; }; };").is_ok());
    assert!(run("part \"Piano\" { staff -1 { 1/4 c4; }; };").is_err());
    assert!(run("part \"Piano\" { staff 1.5 { 1/4 c4; }; };").is_err());
    let overflow = format!("1{};", "0".repeat(400));
    assert!(carmen_lang::tokenize(&overflow).is_err());
}

#[test]
fn project_utf16_line_origin_works_for_single_file_fast_path() {
    let entry = std::path::Path::new("single.carmen");
    let source = "let title = \"🎹\";\nlet note = c4;\n".to_string();
    let project = carmen_lang::project::ProjectSource::expand(entry, source).unwrap();
    assert_eq!(project.utf16_line_origin(1), Some((entry, 0, true)));
    // Line 1: `let title = "🎹";\n` -> 13 ASCII + 2 UTF-16 units for 🎹 + 3 ASCII (`";\n`) = 18
    assert_eq!(project.utf16_line_origin(2), Some((entry, 18, true)));
    assert_eq!(project.utf16_line_origin(3), None);
}

fn export_musicxml(source: &str) -> String {
    let Value::Score(score) = run(source).unwrap() else {
        panic!("Expected score");
    };
    let mut xml = Vec::new();
    MusicXmlExporter.export(&score, &mut xml).unwrap();
    String::from_utf8(xml).unwrap()
}

fn note_beams(xml: &str) -> Vec<Vec<String>> {
    let mut beams_per_note = Vec::new();
    let mut rest = xml;
    while let Some(start) = rest.find("<note") {
        let after_start = &rest[start..];
        let end = after_start.find("</note>").expect("unclosed note element");
        let note_xml = &after_start[..end];
        let mut note_beams = Vec::new();
        let mut scan = note_xml;
        while let Some(b_start) = scan.find("<beam ") {
            let after_b = &scan[b_start..];
            let close = after_b.find("</beam>").expect("unclosed beam element");
            note_beams.push(after_b[..close + "</beam>".len()].to_string());
            scan = &after_b[close + "</beam>".len()..];
        }
        beams_per_note.push(note_beams);
        rest = &after_start[end + "</note>".len()..];
    }
    beams_per_note
}

#[test]
fn musicxml_exports_meter_aware_beams_and_round_trips() {
    use carmen_lang::musicxml_import::import_musicxml;

    // 3/4 groups eighths per quarter beat.
    let xml_3_4 = export_musicxml(
        r#"
score {
    @time_signature 3/4;
    timeline {
        part "Piano" { 1/8 e4; 1/8 d4; 1/8 e4; 1/8 fs4; 1/4 g4; };
    };
};
"#,
    );
    assert_eq!(
        note_beams(&xml_3_4),
        vec![
            vec!["<beam number=\"1\">begin</beam>".to_string()],
            vec!["<beam number=\"1\">end</beam>".to_string()],
            vec!["<beam number=\"1\">begin</beam>".to_string()],
            vec!["<beam number=\"1\">end</beam>".to_string()],
            vec![],
        ]
    );

    // 4/4: 4 pure eighths connect across beats 1-2, mixed 16ths break at beat 2, dotted-8th + 16th uses backward hook.
    let xml_4_4 = export_musicxml(
        r#"
score {
    @time_signature 4/4;
    timeline {
        part "Piano" {
            1/8 c4; 1/8 d4; 1/8 e4; 1/8 f4; 1/2 g4;
            1/8 c4; 1/8 d4; 1/16 e4; 1/16 f4; 1/8 g4; 1/2 a4;
            3/16 c4; 1/16 d4; 1/4 e4; 1/2 f4;
        };
    };
};
"#,
    );
    assert_eq!(
        note_beams(&xml_4_4),
        vec![
            // Bar 1: four pure eighths
            vec!["<beam number=\"1\">begin</beam>".to_string()],
            vec!["<beam number=\"1\">continue</beam>".to_string()],
            vec!["<beam number=\"1\">continue</beam>".to_string()],
            vec!["<beam number=\"1\">end</beam>".to_string()],
            vec![],
            // Bar 2: [8 8] + [16 16 8]
            vec!["<beam number=\"1\">begin</beam>".to_string()],
            vec!["<beam number=\"1\">end</beam>".to_string()],
            vec![
                "<beam number=\"1\">begin</beam>".to_string(),
                "<beam number=\"2\">begin</beam>".to_string(),
            ],
            vec![
                "<beam number=\"1\">continue</beam>".to_string(),
                "<beam number=\"2\">end</beam>".to_string(),
            ],
            vec!["<beam number=\"1\">end</beam>".to_string()],
            vec![],
            // Bar 3: 3/16 + 1/16
            vec!["<beam number=\"1\">begin</beam>".to_string()],
            vec![
                "<beam number=\"1\">end</beam>".to_string(),
                "<beam number=\"2\">backward hook</beam>".to_string(),
            ],
            vec![],
            vec![],
        ]
    );

    // 6/8: eighths beam in 3s; 6 sixteenths share level 1 across 3/8 and pair at level 2.
    let xml_6_8 = export_musicxml(
        r#"
score {
    @time_signature 6/8;
    timeline {
        part "Flute" {
            1/8 c5; 1/8 d5; 1/8 e5; 1/8 f5; 1/8 g5; 1/8 a5;
            1/16 c5; 1/16 d5; 1/16 e5; 1/16 f5; 1/16 g5; 1/16 a5; 3/8 b5;
        };
    };
};
"#,
    );
    assert_eq!(
        note_beams(&xml_6_8),
        vec![
            vec!["<beam number=\"1\">begin</beam>".to_string()],
            vec!["<beam number=\"1\">continue</beam>".to_string()],
            vec!["<beam number=\"1\">end</beam>".to_string()],
            vec!["<beam number=\"1\">begin</beam>".to_string()],
            vec!["<beam number=\"1\">continue</beam>".to_string()],
            vec!["<beam number=\"1\">end</beam>".to_string()],
            vec![
                "<beam number=\"1\">begin</beam>".to_string(),
                "<beam number=\"2\">begin</beam>".to_string(),
            ],
            vec![
                "<beam number=\"1\">continue</beam>".to_string(),
                "<beam number=\"2\">end</beam>".to_string(),
            ],
            vec![
                "<beam number=\"1\">continue</beam>".to_string(),
                "<beam number=\"2\">begin</beam>".to_string(),
            ],
            vec![
                "<beam number=\"1\">continue</beam>".to_string(),
                "<beam number=\"2\">end</beam>".to_string(),
            ],
            vec![
                "<beam number=\"1\">continue</beam>".to_string(),
                "<beam number=\"2\">begin</beam>".to_string(),
            ],
            vec![
                "<beam number=\"1\">end</beam>".to_string(),
                "<beam number=\"2\">end</beam>".to_string(),
            ],
            vec![],
        ]
    );

    // Rests break beams, and chords emit beams only on the primary note (not <chord/>).
    let xml_rest_chord = export_musicxml(
        r#"
score {
    @time_signature 4/4;
    timeline {
        part "Piano" {
            1/8 c4; 1/8 ~; 1/8 d4; 1/8 e4; 1/2 f4;
            1/8 (c4, e4); 1/8 (d4, f4); 3/4 g4;
        };
    };
};
"#,
    );
    assert_eq!(
        note_beams(&xml_rest_chord),
        vec![
            vec![],
            vec![],
            vec!["<beam number=\"1\">begin</beam>".to_string()],
            vec!["<beam number=\"1\">end</beam>".to_string()],
            vec![],
            vec!["<beam number=\"1\">begin</beam>".to_string()],
            vec![], // <chord/> secondary note
            vec!["<beam number=\"1\">end</beam>".to_string()],
            vec![], // <chord/> secondary note
            vec![],
        ]
    );

    // Real chorale score emits beams and round-trips through import_musicxml cleanly.
    let bach_xml = export_musicxml(include_str!("../../examples/bach-bwv-269.carmen"));
    assert!(bach_xml.contains("<beam number=\"1\">begin</beam>"));
    assert!(bach_xml.contains("<beam number=\"1\">end</beam>"));
    let imported = import_musicxml(&bach_xml).unwrap();
    assert!(imported.warnings.is_empty(), "{:?}", imported.warnings);
}

#[test]
fn musicxml_consolidates_and_splits_rests_by_meter() {
    let rest_xml = export_musicxml(
        r#"
score {
    @time_signature 4/4;
    timeline {
        part "P" {
            // Bar 1: full-bar eighth rests -> single whole rest
            1/8 [~, ~, ~, ~, ~, ~, ~, ~];
            // Bar 2: beat-aligned quarter + half consolidation
            1/8 [~, ~, ~, ~, c4, d4]; 1/8 [~, ~];
            // Bar 3: half-bar split at beat 3 ([1/4, 3/4) -> two quarter rests, never a half rest)
            1/4 c4; 1/8 [~, ~, ~, ~]; 1/4 d4;
            // Bar 4: offbeat beat-crossing [5/8, 7/8) -> two eighth rests (never crossing beat 4)
            1/2 c4; 1/8 d4; 1/8 [~, ~]; 1/8 e4;
        };
    };
};
"#,
    );

    let bar_types = |bar: &str| -> Vec<String> {
        let marker = format!("<measure number=\"{bar}\">");
        let start = rest_xml.find(&marker).unwrap();
        let end = rest_xml[start..].find("</measure>").unwrap() + start;
        rest_xml[start..end]
            .split("<note>")
            .skip(1)
            .filter(|note| note.contains("<rest/>"))
            .map(|note| {
                let t_start = note.find("<type>").unwrap() + 6;
                let t_end = note[t_start..].find("</type>").unwrap() + t_start;
                note[t_start..t_end].to_string()
            })
            .collect()
    };

    assert_eq!(bar_types("1"), vec!["whole"]);
    assert_eq!(bar_types("2"), vec!["half", "quarter"]);
    assert_eq!(bar_types("3"), vec!["quarter", "quarter"]);
    assert_eq!(bar_types("4"), vec!["eighth", "eighth"]);

    let imitation_xml = export_musicxml(include_str!("../../examples/imitation-and-return.carmen"));
    let m1_start = imitation_xml.find("<measure number=\"1\">").unwrap();
    let m1_end = imitation_xml[m1_start..].find("</measure>").unwrap() + m1_start;
    let m1 = &imitation_xml[m1_start..m1_end];
    assert_eq!(m1.matches("<rest/>").count(), 1);
    assert!(m1.contains("<type>whole</type>"));
    assert!(m1.contains("<mp/>"));
}

#[test]
fn musicxml_emits_key_and_bar_aware_accidentals() {
    use carmen_lang::musicxml_import::import_musicxml;
    let xml = export_musicxml(
        r#"
score {
    @time_signature 4/4;
    timeline {
        part "Test" {
            // Bar 1: grace bb4, fs4 (sharp), fs4 repeat (None), f4 (natural), bb4 (None, already active!), bb5 (flat), f##4 (double-sharp), ebb4 (flat-flat)
            with_grace(1/4 fs4, 1/16 bb4, slashed = true); 1/8 fs4; 1/8 f4; 1/8 bb4; 1/8 bb5; 1/8 f##4; 1/8 ebb4;
            // Bar 2: barline resets accidental state (F#4 must re-emit sharp)
            1/2 fs4; 1/2 fs4;
            // Bar 3 in G major: F# suppressed by key signature, F4 emits natural, F#4 re-emits sharp in same bar
            @key_signature "G";
            1/4 fs4; 1/4 f4; 1/4 fs4; 1/4 c5;
            // Bar 4 -> 5: tie across barline (F4 held into bar 5 does NOT repeat natural; following untied F4 DOES emit natural)
            3/4 fs4; 1/2 f4; 1/4 f4; 1/2 ~;
        };
    };
};
"#,
    );

    let note_acc = |bar: &str| -> Vec<Option<String>> {
        let marker = format!("<measure number=\"{bar}\">");
        let start = xml.find(&marker).unwrap();
        let end = xml[start..].find("</measure>").unwrap() + start;
        xml[start..end]
            .split("<note>")
            .skip(1)
            .filter(|note| !note.contains("<rest/>"))
            .map(|note| {
                note.find("<accidental>").map(|idx| {
                    let s = idx + "<accidental>".len();
                    let e = note[s..].find("</accidental>").unwrap() + s;
                    note[s..e].to_string()
                })
            })
            .collect()
    };

    // Bar 1 includes grace bb4 (flat) -> fs4 (sharp) -> fs4 (None) -> f4 (natural) -> bb4 (None) -> bb5 (flat) -> fss4 (double-sharp) -> ebb4 (flat-flat)
    assert_eq!(
        note_acc("1"),
        vec![
            Some("flat".into()),
            Some("sharp".into()),
            None,
            Some("natural".into()),
            None,
            Some("flat".into()),
            Some("double-sharp".into()),
            Some("flat-flat".into()),
        ]
    );
    // Bar 2 resets fs4 -> sharp, second fs4 -> None
    assert_eq!(note_acc("2"), vec![Some("sharp".into()), None]);
    // Bar 3 (G major): fs4 -> None, f4 -> natural, fs4 -> sharp, c5 -> None
    assert_eq!(
        note_acc("3"),
        vec![None, Some("natural".into()), Some("sharp".into()), None]
    );
    // Bar 4: fs4 -> None, f4 -> natural (ties over barline)
    assert_eq!(note_acc("4"), vec![None, Some("natural".into())]);
    // Bar 5 (still G major): tied F4 -> None, next untied F4 -> natural
    assert_eq!(note_acc("5"), vec![None, Some("natural".into())]);

    // Microtonal arrows and quarter-tones
    let micro_xml = export_musicxml(
        r#"
score {
    @time_signature 4/4;
    timeline {
        part "Micro" {
            1/4 tune(e4, -25); 1/4 tune(e4, -50); 1/4 tune(e4, -75); 1/4 tune(fs5, -14);
            1/2 tune(bb4, -31); 1/2 tune(d5, 16);
        };
    };
};
"#,
    );
    for expected in [
        "<accidental>natural-down</accidental>",
        "<accidental>quarter-flat</accidental>",
        "<accidental>flat-up</accidental>",
        "<accidental>sharp-down</accidental>",
        "<accidental>flat-down</accidental>",
        "<accidental>natural-up</accidental>",
    ] {
        assert!(
            micro_xml.contains(expected),
            "missing {expected} in micro_xml"
        );
    }

    let imported = import_musicxml(&xml).unwrap();
    assert!(imported.warnings.is_empty(), "{:?}", imported.warnings);
}
