use carmen_lang::{
    common::fraction::Fraction,
    core::{MetadataValue, Score},
    exporter::{musicxml::MusicXmlExporter, Exporter},
    interpreter::{Interpreter, Value},
    performance::Performance,
    run, run_with_interpreter, run_with_source_trace,
};

#[test]
fn lambdas_closures_and_indexing_work_across_values() {
    let source = r#"
        def make_transposer(semitones) {
            return fn(note) => note + semitones;
        };
        let up3 = make_transposer(3);
        let mapped = map([c4, d4, e4], up3);
        let total = reduce([1, 2, 3, 4], 0, fn(acc, x) { return acc + x; });
        let triad = (c4, e4, g4);
        let text = "carmen";
        [mapped[0], mapped[-1], total, triad[1], triad[-1], text[0], text[-1], [10, 20, 30][1]];
    "#;
    let out = format!("{}", run(source).unwrap());
    assert_eq!(out, "[d#4, g4, 10, e4, g4, \"c\", \"n\", 20]");
}

#[test]
fn duration_arithmetic_and_set_algebra_are_exact() {
    let source = r#"
        let dur1 = 1/2 - 1/8;
        let dur2 = 1/4 * 1.5;
        let dur3 = 3/4 / 3;
        let ratio = (3/4) / (1/4);
        let pcs_u = {0, 4} + {4, 7};
        let pcs_i = {0, 4, 7} & {4, 7, 11};
        let pcs_d = {0, 4, 7} - {7};
        let set_i = {1, 2, 2, 3} & {2, 3, 4};
        let set_eq = {1, 2, 2} == {2, 1};
        [dur1 == 3/8, dur2 == 3/8, dur3 == 1/4, ratio == 3, pcs_u == {0, 4, 7}, pcs_i == {4, 7}, pcs_d == {0, 4}, set_i == {2, 3}, set_eq];
    "#;
    let out = format!("{}", run(source).unwrap());
    assert_eq!(
        out,
        "[true, true, true, true, true, true, true, true, true]"
    );
}

#[test]
fn functional_math_and_string_builtins_work() {
    let source = r#"
        let xs = [3, 1, 4, 1, 5];
        let uniq = unique(xs);
        let sorted = sort(uniq);
        let chunks = partition([1, 2, 3, 4, 5], 2);
        let rotated = rotate([1, 2, 3, 4], 1);
        let flat = flatten([[1, 2], [3, [4]]]);
        let evens = filter(range(1, 7), fn(x) => x % 2 == 0);
        let words = join(split("carmen-music-lang", "-"), "_");
        [sorted, chunks, rotated, flat, evens, words, abs(-5), clamp(12, 0, 10), mod_wrap(-1, 12)];
    "#;
    let out = format!("{}", run(source).unwrap());
    assert_eq!(
        out,
        "[[1, 3, 4, 5], [[1, 2], [3, 4], [5]], [2, 3, 4, 1], [1, 2, 3, [4]], [2, 4, 6], \"carmen_music_lang\", 5, 10, 11]"
    );
}

#[test]
fn phrase_disassembly_reassembly_and_rhythm_transforms_round_trip() {
    let source = r#"
        let phrase = [1/4 c4 mp staccato, 1/4 e4 mf, 1/4 ~, 1/4 g4 f accent];
        let durs = extract_rhythms(phrase);
        let pitches = extract_pitches(phrase, include_rests=true);
        let dyns = extract_dynamics(phrase);
        let arts = extract_articulations(phrase);
        let rebuilt = make_phrase(durs, pitches, dyns, arts);
        let tied = filter_tie([1/4 c4, 1/4 c4, 1/2 d4]);
        let rep = filter_repeat([1/4 c4, 1/4 c4, 1/4 d4]);
        let aug = augment([1/4 c4, 1/8 d4], 2);
        let dim = diminish(aug, 2);
        let poly = polyrhythm([[1, 1, 1], [1, 1, 1, 1]], 1/1);
        let v_merged = merge_voices([[1/2 c4, 1/2 d4], [1/4 e4, 1/4 f4, 1/2 g4]]);
        let demixed = demix_chords(v_merged, 0);
        [
            length(rebuilt) == 4,
            extract_rhythms(tied) == [1/2, 1/2],
            extract_pitches(rep, include_rests=true) == [c4, ~, d4],
            extract_rhythms(dim) == [1/4, 1/8],
            poly[0][0] == 1/3 and poly[1][0] == 1/4,
            length(v_merged) == 3,
            length(demixed) == 3
        ];
    "#;
    let out = format!("{}", run(source).unwrap());
    assert_eq!(out, "[true, true, true, true, true, true, true]");
}

#[test]
fn lambdas_work_inside_constraint_solvers() {
    let source = r#"
        let grid = [[[c4, e4]], [[d4, f4, a4]], [[e4, g4]]];
        let solved = solve_grid(grid, [fn(step, prev, curr) => step == 1 or curr[0] != prev[0]]);
        length(solved) == 3 and solved[0][0] != solved[1][0];
    "#;
    assert_eq!(format!("{}", run(source).unwrap()), "true");
}

fn traced_score(source: &str) -> Score {
    let Value::Score(score) = run_with_source_trace(source).unwrap() else {
        panic!("expected a score");
    };
    score
}

#[test]
fn scoped_tuple_keeps_parallel_voices_and_the_longest_voice_cursor() {
    let source = r#"
        let upper = 1/4 [d5, f, a, g] p;
        let lower = 1/4 [d3, f] mp;
        let pair = (upper, lower) |> hairpin("crescendo") |> ottava("8va");
        score { timeline {
            part "Direct" { pair; };
            part "Staff" { staff 1 { 1/8 ~; pair; 1/4 e5; }; };
        }; };
    "#;
    let score = traced_score(source);
    let parts = &score.timeline.as_ref().unwrap().parts;
    assert_eq!(parts[0].total_duration(), Fraction::new(1, 1));
    assert_eq!(parts[1].total_duration(), Fraction::new(11, 8));
    for (part, start) in parts.iter().zip([0, 1]) {
        let staff = &part.staves[0];
        assert_eq!(staff.voices.len(), 2);
        assert_eq!(staff.context_changes.len(), 2);
        for change in &staff.context_changes {
            let (from, to) = match change.value {
                MetadataValue::Hairpin(from, to, true) | MetadataValue::Ottava(from, to, 1) => {
                    (from, to)
                }
                _ => panic!("unexpected scope: {change:?}"),
            };
            assert_eq!(from, Fraction::new(start, 8));
            assert_eq!(to, Fraction::new(start + 8, 8));
        }
    }
    let performance = Performance::from_score(&score).unwrap();
    let notes = &performance.tracks[0].notes;
    assert_eq!(notes.len(), 6);
    assert_eq!(
        notes.iter().map(|n| n.velocity).collect::<Vec<_>>(),
        [48, 64, 54, 70, 60, 66]
    );
    assert!(notes.iter().all(|n| n.source.is_some()));
    let following = performance.tracks[1].notes.last().unwrap();
    assert_eq!(following.start, Fraction::new(9, 8));
    assert!(following.expression_points().is_empty());
}

#[test]
fn scoped_voice_hairpins_leave_the_other_line_unchanged() {
    let score = traced_score(
        r#"
        let upper = 1/4 [d5, f, a, g] p;
        let lower = 1/4 [d3, f, a, g] mp;
        score { timeline {
            part { staff 1 {
                (upper |> hairpin("crescendo"), lower);
                (upper, lower |> hairpin("diminuendo"));
            }; };
        }; };
        "#,
    );
    let performance = Performance::from_score(&score).unwrap();
    let notes = &performance.tracks[0].notes;
    assert_eq!(notes.len(), 16);
    let (pairs, remainder) = notes.as_chunks::<2>();
    assert!(remainder.is_empty());
    for (index, [upper, lower]) in pairs.iter().enumerate() {
        let step = (index % 4) as u8 * 6;
        assert_eq!(upper.velocity, if index < 4 { 48 + step } else { 48 });
        assert_eq!(lower.velocity, if index < 4 { 64 } else { 64 - step });
        assert_eq!(upper.expression_points().is_empty(), index >= 4);
        assert_eq!(lower.expression_points().is_empty(), index < 4);
    }
    let mut xml = Vec::new();
    MusicXmlExporter.export(&score, &mut xml).unwrap();
    let xml = String::from_utf8(xml).unwrap();
    assert_eq!(xml.matches("<wedge type=\"crescendo\"").count(), 1);
    assert_eq!(xml.matches("<wedge type=\"diminuendo\"").count(), 1);
}

#[test]
fn ambiguous_scopes_are_rejected_instead_of_changing_other_voices() {
    let source = "let upper = 1/4 d5; let lower = 1/4 d3;\npart { staff 1 {\n";
    for body in [
        r#"(upper |> ottava("8va"), lower);"#,
        r#"(upper, [1/4 ~, lower |> ottava("8va")]);"#,
    ] {
        let error = run(&format!("{source}{body}\n}}; }};")).unwrap_err();
        assert_eq!(error.span.start.line, 3);
        assert!(error.to_string().contains("voice"), "{error}");
        assert!(error.to_string().contains("staff"), "{error}");
    }
    for body in [
        r#"(upper |> hairpin("crescendo"), lower |> hairpin("diminuendo"));"#,
        r#"upper |> hairpin("crescendo") |> hairpin("diminuendo");"#,
        r#"(upper, lower) |> ottava("8va") |> ottava("8vb");"#,
    ] {
        let error = run(&format!("{source}{body}\n}}; }};")).unwrap_err();
        assert_eq!(error.span.start.line, 3);
        assert!(error.to_string().contains("overlap"), "{error}");
    }
    let error =
        run("part {\n(1/4 d4) |> hairpin(\"crescendo\");\nstaff 1 { 1/4 d3; }; };").unwrap_err();
    assert_eq!(error.span.start.line, 2);
    assert!(error.to_string().contains("staff"), "{error}");
}

#[test]
fn misplaced_music_and_duplicate_timelines_point_to_the_offending_statement() {
    for statement in ["f4;", "g;", "(d4, f, a);", "~;", "[1/4 d4, f4];", "[[g4]];"] {
        for scope in ["part", "staff 2"] {
            let error = run(&format!("{scope} {{ 1/4 d4;\n{statement}\n}};")).unwrap_err();
            assert_eq!(error.span.start.line, 2);
            assert!(error.to_string().contains("duration"), "{error}");
        }
    }
    let error = run("part { 1/4 d4;\n[(1/4 d4, 1/4 a3)]; };").unwrap_err();
    assert!(error.to_string().contains("tuple"), "{error}");
    assert_eq!(error.span.start.line, 2);
    for scope in ["score", "movement \"One\""] {
        let error = run(&format!(
            "{scope} {{\ntimeline {{ part {{ 1/4 d4; }}; }};\ntimeline {{ part {{ 1/4 c5; }}; }}; }};"
        ))
        .unwrap_err();
        assert_eq!(error.span.start.line, 3);
        assert!(error.to_string().contains("timeline"), "{error}");
        assert!(error.to_string().contains("2:1"), "{error}");
    }
    let score = traced_score(
        r#"score {
            timeline { part { let note = d4; def pitch() { note; }; 1/4 pitch(); }; };
            movement "Two" { timeline { part { 1/4 c5; }; }; };
        };"#,
    );
    assert_eq!(score.timelines().count(), 2);
}

#[test]
fn fortepiano_and_hairpins_form_one_ordered_curve_even_on_delivery() {
    for marking in ["fp", "sfp"] {
        for (kind, direction) in [("crescendo", 1.0), ("diminuendo", -1.0)] {
            let score = traced_score(&format!(
                r#"score {{ @time_signature 4/4; timeline {{
                    @repeat (0, 1, 2);
                    part "Horn" {{
                        @hairpin (1/4, 1, "{kind}");
                        1/1 c4 {marking}; 1/1 d4;
                    }};
                }}; }};"#
            ));
            let performed = Performance::for_delivery(&score).unwrap();
            let notes = &performed.tracks[0].notes;
            assert_eq!(notes.len(), 3);
            for note in &notes[..2] {
                let points = note.expression_points();
                assert!(points.windows(2).all(|p| p[0].0 < p[1].0));
                assert_eq!(points[0], (note.start, 1.0));
                assert_eq!(points[1], (note.start + Fraction::new(1, 4), 0.45));
                assert_eq!(points.last().unwrap().0, note.sounding_end);
                assert!((points.last().unwrap().1 - 0.45) * direction > 0.0);
            }
            assert_eq!(notes[2].velocity, 48);
            assert!(notes[2].expression_points().is_empty());
        }
    }
}

#[test]
fn exact_offsets_marked_pipes_and_sparse_dynamics_agree_with_literal_music() {
    let source = r#"
        let line = 1/4 [d4, f, a, g] p staccato;
        let copy = make_phrase(extract_rhythms(line), extract_pitches(line),
            extract_dynamics(line), extract_articulations(line));
        score { timeline {
            part { @offset 1/3; line |> with_dynamics(extract_dynamics(line)); };
            part { @offset duration(1, 3); copy; };
            part { @offset 1/3; 1/4 [d4, f, a, g] p staccato |> transpose(0); };
        }; };
    "#;
    let performance = Performance::from_score(&traced_score(source)).unwrap();
    for track in &performance.tracks {
        assert_eq!(track.notes.len(), 4);
        assert_eq!(track.notes[0].start, Fraction::new(1, 3));
        assert_eq!(track.notes[0].sounding_end, Fraction::new(11, 24));
        assert!(track.notes.iter().all(|n| n.velocity == 48));
    }
    for marking in ["p", "f", "mp"] {
        let line = format!("1/4 [d4, f, a, g] {marking}");
        assert_eq!(
            run(&format!("{line} |> transpose(5);")).unwrap(),
            run(&format!("({line}) |> transpose(5);")).unwrap()
        );
    }
    assert!(run("1/4 [d4, f, a, g] |> transpose(3) mp;").is_ok());
}

#[test]
fn retiming_a_scoped_phrase_keeps_its_marks_on_the_same_occurrence() {
    let score = traced_score(
        r#"
        let cell = 1/4 [d4, f] p;
        let scoped = cell |> hairpin("crescendo") |> ottava("8va");
        let answer = scoped |> transpose(7) |> with_dynamics(["mp", "mf"])
            |> with_articulations([[], "tenuto"]);
        score { timeline { part {
            [1/4 ~, answer, 1/4 c5] |> with_rhythm([1/8, 3/8, 3/8, 1/8]);
        }; }; };
        "#,
    );
    let part = &score.timeline.as_ref().unwrap().parts[0];
    assert_eq!(part.context_changes.len(), 2);
    for change in &part.context_changes {
        let (from, to) = match change.value {
            MetadataValue::Hairpin(from, to, true) | MetadataValue::Ottava(from, to, 1) => {
                (from, to)
            }
            _ => panic!("unexpected scope: {change:?}"),
        };
        assert_eq!((from, to), (Fraction::new(1, 8), Fraction::new(7, 8)));
    }
    let performance = Performance::from_score(&score).unwrap();
    let notes = &performance.tracks[0].notes;
    assert_eq!(notes.len(), 3);
    assert_eq!((notes[0].midi, notes[0].velocity), (69, 64));
    assert_eq!((notes[1].midi, notes[1].velocity), (72, 92));
    assert_eq!(notes[2].velocity, 80);
    assert!(notes[2].expression_points().is_empty());
    let source = notes[0].source.as_ref().unwrap();
    assert_eq!(source.authored.start.line, 2);
    assert_eq!(source.transformation.unwrap().start.line, 7);
    assert_eq!(source.occurrence.unwrap().start.line, 7);
}

#[test]
fn seeded_voice_edits_recover_and_match_explicit_staff_gestures() {
    for seed in 1u32..=24 {
        let mut state = seed;
        let mut draw = || {
            state = state.wrapping_mul(1664525).wrapping_add(1013904223);
            state >> 16
        };
        let lead = draw() % 3 + 1;
        let kind = if draw() % 2 == 0 {
            "crescendo"
        } else {
            "diminuendo"
        };
        let marking = if draw() % 2 == 0 { "fp" } else { "sfp" };
        let plays = 2 + draw() % 3;
        let mut session = Interpreter::new();
        run_with_interpreter(
            &mut session,
            &format!("let upper = 1/8 [d5, f, a, g] p; let lower = 1/2 (d3, f) {marking};"),
        )
        .unwrap();
        let build = |passage: &str| {
            format!(
                r#"score {{ @time_signature 4/4; timeline {{
                    @repeat (0, 1, {plays});
                    part "Keys" {{ @offset {lead}/8; staff 1 {{
                        {passage}
                        {rest}/8 e5;
                    }}; }};
                    part "Pulse" {{ 1/4 [d2, a, f, a] pp; }};
                }}; }};"#,
                rest = 4 - lead
            )
        };
        let explicit = build(&format!(r#"@hairpin (0, 1/2, "{kind}"); (upper, lower);"#));
        let scoped = build(&format!(r#"(upper, lower) |> hairpin("{kind}");"#));
        let accepted = run_with_interpreter(&mut session, &explicit).unwrap();
        for _ in 0..4 {
            let invalid = match draw() % 3 {
                0 => build(r#"(upper |> ottava("8va"), lower);"#),
                1 => build("upper; f4;"),
                _ => build("[(upper, lower)];"),
            };
            assert!(
                run_with_interpreter(&mut session, &invalid).is_err(),
                "seed {seed}"
            );
            let recovered = run_with_interpreter(&mut session, &scoped).unwrap();
            assert_eq!(accepted, recovered, "seed {seed}");
        }
        let Value::Score(score) = accepted else {
            panic!("seed {seed}")
        };
        let delivery = Performance::for_delivery(&score).unwrap();
        assert_eq!(delivery.length, Fraction::new(plays, 1));
        let keys = &delivery.tracks[0].notes;
        assert_eq!(keys.len(), plays as usize * 7);
        for note in keys {
            let points = note.expression_points();
            assert!(points.windows(2).all(|p| p[0].0 < p[1].0), "seed {seed}");
            assert!(
                points.iter().all(|&(t, gain)| {
                    note.start <= t && t <= note.sounding_end && gain.is_finite() && gain > 0.0
                }),
                "seed {seed}"
            );
        }
        let pulse = &delivery.tracks[1].notes;
        assert_eq!(pulse.len(), plays as usize * 4);
        for (index, note) in pulse.iter().enumerate() {
            assert_eq!(note.start, Fraction::new(index as u32, 4));
            assert_eq!(note.velocity, 32);
            assert!(note.expression_points().is_empty());
        }
    }
}
