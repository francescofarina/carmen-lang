use carmen_lang::{
    analysis::{ScoreAnalysis, ScoreChanges},
    common::fraction::Fraction,
    core::{Attribute, Dynamic, EventContent},
    exporter::{musicxml::MusicXmlExporter, Exporter},
    interpreter::{Interpreter, Value},
    performance::{audition_score, Performance},
    run, run_with_interpreter,
};

#[test]
fn test_multivoice_staff() {
    let source = r#"
let x = 1/4 [c4, d, e, f];
let y = x |> transpose(4);
let z = (x, y);

score "Voices" {
    timeline {
        part "Violin" {
            @clef "treble";
            z;
        };
    };
};
"#;

    let result = run(source).unwrap();
    match result {
        Value::Score(score) => {
            assert_eq!(score.timeline.as_ref().unwrap().parts.len(), 1);
            let part = &score.timeline.as_ref().unwrap().parts[0];
            assert_eq!(part.staves.len(), 1);
            let staff = &part.staves[0];
            assert_eq!(staff.voices.len(), 2);
            for voice in &staff.voices {
                assert_eq!(
                    voice
                        .events
                        .iter()
                        .map(|event| event.atomic_event_count())
                        .sum::<usize>(),
                    4
                );
            }
        }
        _ => panic!("Expected a score"),
    }
}

#[test]
fn test_part_concatenation() {
    let source = r#"
let part1 = part "Violin" {
    1/4 c4;
    1/4 d4;
};

let part2 = part "Violin" {
    1/4 e4;
    1/4 f4;
};

part1 + part2;
"#;

    let result = run(source).unwrap();
    match result {
        Value::Part(part) => {
            assert_eq!(part.events.len(), 4);
            // Check offsets to ensure they are sequential
            let offsets: Vec<_> = part.events.iter().map(|e| e.offset.to_f64()).collect();
            assert_eq!(offsets, vec![0.0, 0.25, 0.5, 0.75]);
        }
        _ => panic!("Expected a Part value, got {result:?}"),
    }
}

#[test]
fn a_failed_part_restores_the_session_scope_and_time() {
    let mut session = Interpreter::new();
    let mut eval = |source| run_with_interpreter(&mut session, source);
    eval("let theme = 1;").unwrap();
    assert!(eval("part { let theme = 2; 1/4 c4; missing; };").is_err());
    assert_eq!(eval("theme;").unwrap(), Value::Number(1.0));
    let Value::ContextChange(change) = eval("@tempo 120;").unwrap() else {
        panic!("Expected a tempo change");
    };
    assert_eq!(change.time_offset, Fraction::new(0, 1));
}

#[test]
fn nested_return_reaches_the_function_boundary() {
    let source = "def pick() { for (flag in [false, true]) { if (flag) { return 42; }; }; return 7; }; pick();";
    assert_eq!(run(source).unwrap(), Value::Number(42.0));
}

#[test]
fn evaluation_limits_report_errors_and_allow_the_next_command() {
    let mut session = Interpreter::new();
    let mut eval = |source| run_with_interpreter(&mut session, source);
    let source =
        "def countdown(n) { if (n > 0) { countdown(n - 1); } else { 0; }; }; countdown(1024);";
    let error = eval(source).unwrap_err();
    assert!(error.to_string().contains("Function call depth"), "{error}");
    assert_eq!(eval("countdown(4);").unwrap(), Value::Number(0.0));
    let error = eval("[1] * 1000001;").unwrap_err();
    assert!(error.to_string().contains("work limit"), "{error}");
    let error = eval("let cell = [1] * 500; [cell] * 2000;").unwrap_err();
    assert!(error.to_string().contains("work limit"), "{error}");
}

#[test]
fn permutations_check_nested_music_before_returning_to_the_interpreter() {
    use carmen_lang::{
        errors::{ErrorSource, Position, Span},
        interpreter::builtins::BuiltinRegistry,
    };

    // Calling the builtin directly excludes the interpreter's post-return budget check.
    let phrase = run("[1/8 c4, 1/8 d4, 1/8 e4, 1/8 f4] * 4;").unwrap();
    let input = Value::List(vec![phrase; 7]);
    let span = Span::single(Position::start());
    let error = BuiltinRegistry::new()
        .call("permutations", &[input], &[], &span)
        .unwrap_err();
    assert_eq!(
        error.source,
        ErrorSource::Runtime("Evaluation exceeded its work limit".into())
    );
    assert_eq!(error.span, span);
}

#[test]
fn permutations_keep_heap_order_and_include_the_empty_arrangement() {
    assert_eq!(run("permutations([]);").unwrap(), run("[[]];").unwrap());
    assert_eq!(
        run("permutations([c4, d4, e4]);").unwrap(),
        run("[[c4,d4,e4], [d4,c4,e4], [e4,c4,d4], [c4,e4,d4], [d4,e4,c4], [e4,d4,c4]];").unwrap()
    );
}

#[test]
fn rhythmic_arithmetic_reduces_before_checking_storage_range() {
    let sum = Fraction::new(1, 65536) + Fraction::new(1, 65536);
    assert_eq!(sum, Fraction::new(1, 32768));
    for source in [
        "1/61 + 1/59 + 1/53 + 1/47 + 1/43 + 1/41;",
        "part { 1/61 c4; 1/59 c4; 1/53 c4; 1/47 c4; 1/43 c4; 1/41 c4; };",
    ] {
        let error = run(source).unwrap_err();
        assert!(error.to_string().contains("out of range"), "{error}");
    }
}

#[test]
fn strings_handle_quotes_and_unfinished_escapes() {
    assert_eq!(
        run(r#""Theme \"A\"";"#).unwrap(),
        Value::String("Theme \"A\"".into()),
    );
    assert!(run("\"unfinished\\")
        .unwrap_err()
        .to_string()
        .contains("Unterminated string"));
}

#[test]
fn evaluation_counts_string_bytes_before_copying_them() {
    let text = "a".repeat(10_000);
    let list = format!(r#"["{text}"] * 100;"#);
    let sum = format!(
        r#"let phrase = "{text}"; {};"#,
        vec!["phrase"; 16].join(" + ")
    );
    for source in [list, sum] {
        let error = run(&source).unwrap_err();
        assert!(error.to_string().contains("work limit"), "{error}");
    }
}

#[test]
fn durations_accept_multi_digit_numerators() {
    let Value::MusicalEvent(event) = run("12/16 c4;").unwrap() else {
        panic!("Expected a musical event");
    };
    assert_eq!(event.duration.fraction, Fraction::new(3, 4));
    assert_eq!(run("12 / 16;").unwrap(), Value::Number(0.75));
}

#[test]
fn generated_phrases_play_in_order_in_parts_and_staves() {
    let phrase = "for (root in [c4, g4]) { [1/4 root, 1/8 (root + 4)]; };";
    let audition = audition_score(&run(phrase).unwrap()).expect("Expected a playable selection");
    let scores = [phrase.to_string(), format!("staff 1 {{ {phrase} }};")].map(|body| {
        let source = format!("score {{ timeline {{ part {{ {body} }}; }}; }};");
        let Value::Score(score) = run(&source).unwrap() else {
            panic!("Expected a score");
        };
        score
    });
    for score in scores.into_iter().chain([audition]) {
        let performance = Performance::from_score(&score).unwrap();
        let notes = &performance.tracks[0].notes;
        assert_eq!(
            notes.iter().map(|note| note.midi).collect::<Vec<_>>(),
            [60, 64, 67, 71],
        );
        assert_eq!(
            notes.iter().map(|note| note.start).collect::<Vec<_>>(),
            [0, 2, 3, 5].map(|start| Fraction::new(start, 8)),
        );
    }
}

#[test]
fn a_grouped_voice_keeps_its_expression() {
    let Value::Score(score) =
        run("score { timeline { part { (1/8 [c5, d] p staccato, 1/8 [g4, a] f); }; }; };").unwrap()
    else {
        panic!("Expected a score");
    };
    let performance = Performance::from_score(&score).unwrap();
    let notes = &performance.tracks[0].notes;
    assert_eq!(notes.len(), 4);
    for note in notes {
        let dynamic = if note.midi >= 72 {
            Dynamic::P
        } else {
            Dynamic::F
        };
        assert_eq!(note.velocity, dynamic.to_velocity());
    }
    let mut notation = Vec::new();
    MusicXmlExporter.export(&score, &mut notation).unwrap();
    let notation = String::from_utf8(notation).unwrap();
    for marking in ["<p/>", "<f/>", "<staccato/>"] {
        assert!(notation.contains(marking), "Missing {marking} in MusicXML");
    }
}

#[test]
fn an_explicit_note_dynamic_overrides_its_phrase_dynamic_in_playback_and_notation() {
    let evaluate = |marking| {
        let source =
            format!("score {{ timeline {{ part {{ 1/4 [1/4 e4 pp, g4] {marking}; }}; }}; }};");
        let Value::Score(score) = run(&source).unwrap() else {
            panic!("Expected a score");
        };
        score
    };
    let score = evaluate("f");
    let performance = Performance::from_score(&score).unwrap();
    for note in &performance.tracks[0].notes {
        assert_eq!(note.velocity, Dynamic::Pp.to_velocity());
    }
    let mut notation = Vec::new();
    MusicXmlExporter.export(&score, &mut notation).unwrap();
    let notation = String::from_utf8(notation).unwrap();
    assert!(notation.contains("<pp/>"));
    assert!(!notation.contains("<f/>"));
    let written = ScoreAnalysis::from_score(&score).unwrap();
    let without_parent = ScoreAnalysis::from_score(&evaluate("")).unwrap();
    assert_eq!(
        written.changed_bars(&without_parent).unwrap(),
        ScoreChanges::Bars(vec![])
    );
}

#[test]
fn rests_and_chords_keep_the_last_written_octave_in_sequences() {
    let Value::MusicalEvent(phrase) = run("1/4 [1/8 [c5, ~], 1/8 ~, eb, (g6, a), b];").unwrap()
    else {
        panic!("Expected a phrase");
    };
    let EventContent::Sequence(events) = phrase.content else {
        panic!("Expected a sequence");
    };
    for (index, name) in [(2, "eb5"), (4, "b6")] {
        let EventContent::Note(note) = events[index].content else {
            panic!("Expected a note");
        };
        assert_eq!(note.to_note_name(), name);
    }
}

#[test]
fn logical_operators_skip_unneeded_expressions() {
    for (source, expected) in [("false and missing;", false), ("true or missing;", true)] {
        assert_eq!(run(source).unwrap(), Value::Boolean(expected));
    }
    for source in ["true and missing;", "false or missing;"] {
        assert!(run(source).unwrap_err().to_string().contains("missing"));
    }
}

#[test]
fn invalid_arithmetic_returns_diagnostics() {
    for (source, message) in [
        ("17 % 0;", "zero"),
        ("[1] * 1.5;", "non-negative integer"),
        ("[1] * -1;", "non-negative integer"),
        ("transpose(c4, 1.5);", "signed 32-bit integer"),
        ("c + 1.5;", "signed 32-bit integer"),
        ("{0, 4, 7} - -2147483648;", "signed 32-bit integer"),
    ] {
        let error = run(source).unwrap_err();
        assert!(
            error.to_string().contains(message),
            "{source} produced {error}"
        );
    }
}

#[test]
fn pitch_intervals_measure_written_register_beyond_midi() {
    assert_eq!(run("pi(c10, d10);").unwrap(), Value::Number(2.0));
}

#[test]
fn calls_report_mistyped_or_unsupported_arguments() {
    for source in [
        "pi(e4, c4, ordered=\"false\");",
        "pci(0, 8, ordred=true);",
        "pi(e4, c4, ordered=true, ordered=false);",
        "pi(c4, e4, g4);",
        "(0, 4, 7) |> ic();",
        "transpose(c4, 2, 3);",
        "transpose(c4, 2, extra=3);",
        "invert(c4, 0, 1);",
        "invert(c4, 0, axis=4);",
        "normal_form({0, 4, 7}, extra=true);",
        "def shape() { c4; }; shape(root=e4);",
    ] {
        assert!(run(source).is_err(), "{source} accepted invalid arguments");
    }
    assert_eq!(
        run("(e4, c4) |> pi(ordered=true);").unwrap(),
        Value::Number(-4.0)
    );
}

#[test]
fn set_analysis_uses_every_pitch_class_and_rejects_invalid_members() {
    for function in [
        "normal_form",
        "prime_form",
        "set_class",
        "ic_vector",
        "interval_class_content",
    ] {
        let evaluate = |set| run(&format!("{function}({set});"));
        assert_eq!(
            evaluate("{c, 4, g}").unwrap(),
            evaluate("{0, 4, 7}").unwrap(),
            "{function}"
        );
        for invalid in ["{0, 4, 12}", "{c, \"g\"}"] {
            assert!(evaluate(invalid).is_err(), "{function} accepted {invalid}");
        }
    }
}

#[test]
fn seeded_shuffle_preserves_written_pitch_groups_for_many_seeds() {
    let groups = |value: Value| {
        let Value::List(events) = value else {
            panic!("Expected a list of musical events");
        };
        events
            .into_iter()
            .map(|value| {
                let Value::MusicalEvent(event) = value else {
                    panic!("Expected a musical event");
                };
                match event.content {
                    EventContent::Note(pitch) => vec![pitch.to_note_name()],
                    EventContent::Chord(chord) => chord
                        .pitches
                        .iter()
                        .map(|pitch| pitch.to_note_name())
                        .collect(),
                    EventContent::Rest => vec![],
                    EventContent::Sequence(_) => {
                        panic!("Expected an individual note, chord, or rest")
                    }
                }
            })
            .collect::<Vec<Vec<String>>>()
    };
    let source = "let motif = [1/8 db4, 1/16 ~, 1/4 (cs4, g4), 1/16 db4, 1/2 eb5];";
    let mut expected = groups(run(&format!("{source} motif;")).unwrap());
    expected.sort();
    let mut permutations = std::collections::BTreeSet::new();
    for seed in (-32..32).chain([i32::MIN, i32::MAX]) {
        let shuffled = groups(run(&format!("{source} shuffle_pitches(motif, {seed});")).unwrap());
        let after_another_shuffle = groups(
            run(&format!(
                "{source} motif |> shuffle_pitches(7); motif |> shuffle_pitches({seed});"
            ))
            .unwrap(),
        );
        assert_eq!(shuffled, after_another_shuffle, "seed {seed}");
        assert!(shuffled[1].is_empty(), "seed {seed} moved the rest");
        permutations.insert(shuffled.clone());
        let mut sorted = shuffled;
        sorted.sort();
        assert_eq!(sorted, expected, "seed {seed} changed the pitch groups");
    }
    assert_eq!(permutations.len(), 12);
    for phrase in ["[]", "1/4 ~", "1/8 (db4, g4)"] {
        assert_eq!(
            run(&format!(
                "let motif = {phrase}; motif |> shuffle_pitches(0);"
            ))
            .unwrap(),
            run(&format!("{phrase};")).unwrap(),
        );
    }
}

#[test]
fn sequence_builtins_support_pipelines_and_checked_indices() {
    assert_eq!(
        run("range(-2, 3) |> length();").unwrap(),
        Value::Number(5.0)
    );
    assert_eq!(run("range(-2, 3) |> at(2);").unwrap(), Value::Number(0.0));
    assert_eq!(run("range(4, 2);").unwrap(), Value::List(vec![]));
    for invalid in [
        "length(c4);",
        "at([], 0);",
        "at([1], -1);",
        "at([1], 0.5);",
        "range(0, 1500000);",
    ] {
        assert!(run(invalid).is_err(), "{invalid}");
    }
}

#[test]
fn seeded_draws_are_stable_at_the_full_integer_bounds() {
    assert_eq!(run("random_int(1, 6, 17);").unwrap(), Value::Number(4.0));
    assert_eq!(
        run("random_int(-2147483648, 2147483647, 17);").unwrap(),
        Value::Number(-1360825501.0)
    );
    assert_eq!(
        run("random_int(-3, -3, -2147483648);").unwrap(),
        Value::Number(-3.0)
    );
    assert_eq!(
        run("random_int(-10, 10, 42); [db4, e4, g4] |> choose(17);").unwrap(),
        run("db4;").unwrap(),
    );
    for invalid in [
        "random_int(4, 2, 0);",
        "random_int(1, 6, 0.5);",
        "choose([], 7);",
        "choose([c4], 2147483648);",
    ] {
        assert!(run(invalid).is_err(), "{invalid}");
    }
}

#[test]
fn phrase_inversion_and_retrograde_keep_timing_expression_and_provenance() {
    let source = "
        let theme = 1/8 [1/4 c4 p slur_start, 1/8 ~, 3/8 (e4, g4) f slur_end];
        score { timeline { part { theme |> invert(c4) |> retrograde(); }; }; };
    ";
    let Value::Score(score) = carmen_lang::run_with_source_trace(source).unwrap() else {
        panic!("Expected a score");
    };
    let events = &score.timeline.as_ref().unwrap().parts[0].events;
    let EventContent::Sequence(notes) = &events[0].content else {
        panic!("Expected a sequence");
    };
    assert_eq!(notes[0].attributes, [Attribute::SlurStart]);
    assert_eq!(notes[2].attributes, [Attribute::SlurEnd]);
    assert!(matches!(notes[1].content, EventContent::Rest));

    let performance = Performance::from_score(&score).unwrap();
    let notes = &performance.tracks[0].notes;
    assert_eq!(
        notes.iter().map(|note| note.midi).collect::<Vec<_>>(),
        [56, 53, 60]
    );
    assert_eq!(notes[0].end, Fraction::new(3, 8));
    assert_eq!(notes[2].start, Fraction::new(1, 2));
    assert_eq!(notes[2].end, Fraction::new(3, 4));
    assert_eq!(notes[0].velocity, Dynamic::F.to_velocity());
    assert_eq!(notes[2].velocity, Dynamic::P.to_velocity());
    assert!(notes.iter().all(|note| {
        let trace = note.source.as_ref().unwrap();
        trace.transformation.is_some() && trace.occurrence.is_some()
    }));
    assert!(run("retrograde([1/4 c4, 1]);").is_err());
    let phrase = "let material = 1/8 [1/4 c4 p slur_start, 1/8 ~, 3/8 (e4, g4) f slur_end];";
    assert_eq!(
        run(&format!(
            "{phrase} material |> retrograde() |> retrograde();"
        ))
        .unwrap(),
        run(&format!("{phrase} material;")).unwrap(),
    );
}
