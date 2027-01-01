use carmen_lang::analysis::{
    changed_bars_csv, compare_movement_bars, BarChange, ChangeKind, ExpressionImpact,
    ExpressionKind, ScoreAnalysis, ScoreChanges,
};
use carmen_lang::common::fraction::Fraction;
use carmen_lang::core::Score;
use carmen_lang::interpreter::Value;
use carmen_lang::performance::Performance;
use carmen_lang::{run, run_with_source_trace};

const DUET: &str = include_str!("../examples/countercurrent.carmen");
const GLASS: &str = include_str!("../examples/independent-gestures.carmen");

fn score(source: &str) -> Score {
    let Value::Score(score) = run(source).unwrap() else {
        panic!("expected score");
    };
    score
}

fn changes(before: &str, after: &str) -> Vec<BarChange> {
    let a = ScoreAnalysis::from_score(&score(before)).unwrap();
    let b = ScoreAnalysis::from_score(&score(after)).unwrap();
    let ScoreChanges::Bars(rows) = a.changed_bars(&b).unwrap() else {
        panic!("expected comparable grids");
    };
    rows
}

#[test]
fn countercurrent_reports_the_misaligned_entrance_before_export() {
    let pulse = "pulse; pulse; pulse; pulse;";
    let at = DUET.rfind(pulse).unwrap();
    let mut source = DUET.to_owned();
    source.insert_str(at, "@rehearsal \"Return\";\n            ");
    let checked = score(&source);
    let (_, movements) = Performance::from_score_with_movements(&checked).unwrap();
    assert_eq!(movements[0].rehearsal_marks.len(), 3);
    assert_eq!(checked.total_duration(), Fraction::new(12, 1));
    for (duration, beat, direction) in [
        ("3/4", "bar 8, beat 4", "early"),
        ("5/4", "bar 9, beat 2", "late"),
    ] {
        let revised = source.replace(
            "answer; answer; answer; answer;",
            &format!("answer; answer; answer; {duration} d5;"),
        );
        for error in [
            run(&revised).unwrap_err(),
            run_with_source_trace(&revised).unwrap_err(),
        ] {
            assert_eq!(error.span.start.line, 14);
            assert_eq!(error.span.start.column, 13);
            let message = error.to_string();
            for expected in [
                "Rehearsal mark 'Return' occurs at more than one location",
                "Expected Cello at 21:13, bar 9, beat 1",
                "actual Flute at 14:13",
                beat,
                &format!("{direction} by 1/4"),
            ] {
                assert!(message.contains(expected), "{message}");
            }
        }
    }
    let unequal = DUET.replacen("theme; theme; theme; theme;", "theme; theme;", 1);
    assert_eq!(score(&unequal).total_duration(), Fraction::new(12, 1));
}

#[test]
fn pickup_free_meter_offsets_and_exact_subdivisions_use_local_coordinates() {
    let source = r#"score { @time_signature 6/8; timeline {
        @pickup 1/8;
        part "Wind" { @offset 1/8; 3/4 d4; @rehearsal "Cut"; 1/4 d4; };
        part "Strings" { @player "Desk A";
            staff 2 { 13/16 d3; @rehearsal "Cut"; 1/4 d3; };
        };
    }; };"#;
    let message = run(source).unwrap_err().to_string();
    for expected in [
        "bar 3, beat 1",
        "Strings (Desk A), staff 2",
        "bar 2, beat 13/2",
        "early by 1/16",
    ] {
        assert!(message.contains(expected), "{message}");
    }
    assert!(run(&source.replace("13/16", "7/8")).is_ok());
    let free = source
        .replace("6/8", "\"free\"")
        .replace("@pickup 1/8;", "");
    let error = run(&free).unwrap_err().to_string();
    assert!(error.contains("free meter (13/16 whole notes)"), "{error}");
    assert!(!error.contains("beat"), "{error}");
    assert!(run(&free.replace("13/16", "7/8")).is_ok());
}

#[test]
fn a_held_wedge_changes_only_the_targeted_voice_and_intersected_bars() {
    let source = r#"let held = 2/1 d3 p;
        score { timeline { part "Piano" { staff 2 {
            (2/1 a4, held |> hairpin("crescendo")); 1/1 d5;
        }; }; }; };"#;
    let rows = changes(source, &source.replace("crescendo", "diminuendo"));
    assert_eq!(rows.len(), 2);
    assert_eq!(rows[0].labels(), ["hairpin"]);
    assert_eq!(rows[1].labels(), ["hairpin playback"]);
    for (i, row) in rows.iter().enumerate() {
        assert_eq!((row.voice.staff, row.voice.voice), (Some(2), 1));
        assert_eq!(row.bar, i + 1);
        assert_eq!(row.kinds, [ChangeKind::Markings]);
        assert!(row.expression.iter().any(|d| {
            d.kind == ExpressionKind::Hairpin
                && d.impact == ExpressionImpact::Playback(row.range.clone())
        }));
    }
    assert!(changed_bars_csv(&rows, None).contains("1,\"Piano\",2,2,1/1,2/1,hairpin playback"));
}

#[test]
fn delayed_cc11_stops_at_the_next_event_and_dynamics_stop_at_a_new_mark() {
    let source = r#"score { timeline {
        part "Reed" { @offset 1/4;
            @midi_event (1/4, "cc", 11, 85);
            @midi_event (2, "cc", 11, 100);
            3/4 d4 p; 1/1 f4; 1/1 a4 mf; 1/1 g4;
        };
        part "Cello" { repeat(1/1 d3, 4); };
    }; };"#;
    let cc = changes(source, &source.replace("85", "71"));
    assert_eq!(cc.len(), 3);
    assert!(cc.iter().all(|r| r.voice.name == "Reed"));
    assert_eq!(cc[0].labels(), ["CC11"]);
    assert_eq!(cc[1].labels(), ["CC11 playback"]);
    assert_eq!(
        cc[2].expression[0].impact,
        ExpressionImpact::Playback(Fraction::new(2, 1)..Fraction::new(9, 4))
    );
    let levels = changes(source, &source.replace("d4 p;", "d4 f;"));
    assert_eq!(levels.len(), 2);
    assert_eq!(levels[0].labels(), ["markings"]);
    assert_eq!(levels[1].labels(), ["inherited dynamic playback"]);
    assert_eq!(levels[1].bar, 2);
}

#[test]
fn a_tie_carries_the_attack_but_controller_reset_and_sfz_stop_carrying() {
    let source = r#"score { timeline { part "Keys" {
        @midi_event (0, "cc", 11, 85);
        @midi_event (1, "cc", 121, 0);
        1/1 d4 p tie; 1/1 d4; 1/1 a4 mp; 1/1 d4 sfz; 1/1 e4;
    }; }; };"#;
    let reset = changes(source, &source.replace("85", "100"));
    assert_eq!(reset.len(), 1);
    assert_eq!(reset[0].labels(), ["CC11"]);
    let tie = changes(source, &source.replace("p tie", "f tie"));
    assert_eq!(tie.len(), 2);
    assert_eq!(tie[1].labels(), ["inherited dynamic playback"]);
    let transient = changes(source, &source.replace("sfz", "sffz"));
    assert_eq!(transient.len(), 1);
    assert_eq!(transient[0].bar, 4);
    assert_eq!(transient[0].labels(), ["markings"]);
}

#[test]
fn an_added_collinear_point_changes_writing_without_claiming_playback_changes() {
    let source = r#"score { timeline { part "Light" {
        @synth spectra(harmonics = [1]);
        @automation ("gain", [(0, 0), (2, 1)]);
        2/1 d4;
    }; }; };"#;
    let rows = changes(source, &source.replace("(2, 1)", "(1, 0.5), (2, 1)"));
    assert_eq!(rows.len(), 1);
    assert_eq!(rows[0].bar, 2);
    assert_eq!(rows[0].expression.len(), 1);
    assert_eq!(
        rows[0].expression[0].impact,
        ExpressionImpact::Written(Fraction::new(1, 1))
    );
}

#[test]
fn shared_and_local_spectra_edits_keep_their_own_time_and_targets() {
    let local = changes(GLASS, &GLASS.replace("(3/4, 0.9)", "(3/4, 0.7)"));
    assert_eq!(local.iter().map(|r| r.bar).collect::<Vec<_>>(), [2, 3, 4]);
    assert_eq!(local[0].labels(), ["phrase automation playback"]);
    assert_eq!(local[1].labels(), ["phrase automation"]);
    assert!(local.iter().all(|r| r.voice.name == "Echo"));
    assert!(local.iter().flat_map(|r| &r.expression).all(|entry| {
        entry.parameter.as_deref() == Some("macro.light")
            && entry.kind == ExpressionKind::PhraseAutomation
    }));
    assert_eq!(
        local[0].expression[0].impact,
        ExpressionImpact::Playback(Fraction::new(5, 4)..Fraction::new(2, 1))
    );
    let part = changes(GLASS, &GLASS.replace("5500", "5000"));
    assert_eq!(part.len(), 4);
    assert!(part.iter().all(|r| r.voice.name == "Beam"));
    assert_eq!(part[2].labels(), ["part automation"]);
    let shared = r#"let glass = spectra(harmonics = [1], lanes = [
        ("cutoff", [(0, 500), (1, 3000), (2, 800), (3, 400)])
    ]);
    score { timeline {
        part "A" { @synth glass; 3/1 d4; };
        part "B" { @synth glass; 3/1 d3; };
        part "Bass" { 3/1 a2; };
    }; };"#;
    let rows = changes(shared, &shared.replace("3000", "2500"));
    assert_eq!(rows.len(), 4);
    assert!(rows.iter().all(|r| r.bar <= 2 && r.voice.name != "Bass"));
    assert_eq!(rows[0].labels(), ["patch automation playback"]);
    assert_eq!(rows[3].labels(), ["patch automation"]);
    assert!(changes(GLASS, &format!("\n\n{GLASS}")).is_empty());
}

#[test]
fn a_moved_score_time_sweep_is_playback_only_in_the_extracted_movement() {
    let source = r#"let glass = spectra(harmonics = [1], lanes = [("gain", [(0, 0), (4, 1)])]);
        score {
            movement "A" { timeline { part "Bass" { 1/1 d3; }; }; };
            movement "B" { timeline { part "Echo" { @synth glass; 1/1 d4; }; }; };
        };"#;
    let revised = source.replace("1/1 d3", "2/1 d3");
    let ScoreChanges::Bars(rows) =
        compare_movement_bars(&score(source), &score(&revised), "B").unwrap()
    else {
        panic!("expected aligned movement B");
    };
    assert_eq!(rows.len(), 1);
    assert_eq!(rows[0].labels(), ["patch automation playback"]);
}

#[test]
fn seeded_second_edits_preserve_a_long_sibling_and_exact_phrase_windows() {
    for seed in 1u32..=16 {
        let draw = seed.wrapping_mul(1664525).wrapping_add(1013904223);
        let first = 1 + (draw >> 8) % 500;
        let source = format!(
            r#"let cell = 1/1 d4;
            let answer = cell |> automate("gain", [(0, 0.1), (1, 0.8)]);
            score {{ timeline {{
                part "Glass" {{ @synth spectra(harmonics = [1]);
                    repeat(cell, {first}); answer; cell; answer; repeat(cell, {rest});
                }};
                part "Bass" {{ repeat(1/1 d3, 512); }};
            }}; }};"#,
            rest = 509 - first,
        );
        let next = source.replace("0.8", "0.5");
        let last = next.replace("0.5", "0.25");
        for rows in [changes(&source, &next), changes(&next, &last)] {
            assert_eq!(rows.len(), 2, "seed {seed}");
            for (index, row) in rows.iter().enumerate() {
                assert_eq!(row.voice.name, "Glass");
                assert_eq!(row.bar, first as usize + 1 + 2 * index);
                assert_eq!(row.labels(), ["phrase automation"]);
                assert!(row
                    .expression
                    .iter()
                    .any(|change| { change.impact == ExpressionImpact::Written(row.range.end) }));
            }
        }
    }
}
