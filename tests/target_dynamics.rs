use carmen_lang::analysis::{ScoreAnalysis, ScoreChanges};
use carmen_lang::audio::{AudioRender, SAMPLE_RATE};
use carmen_lang::common::fraction::Fraction;
use carmen_lang::core::{Dynamic, MetadataValue, Score};
use carmen_lang::editor::passage_trial_source;
use carmen_lang::exporter::{lilypond::LilyPondExporter, musicxml::MusicXmlExporter, Exporter};
use carmen_lang::interpreter::Value;
use carmen_lang::performance::{audition_score, Performance, PerformanceNote};
use carmen_lang::{run, run_with_source_trace};

const EXERCISE: &str = include_str!("../examples/tide-lines.carmen");

fn score(source: &str) -> Score {
    let Value::Score(score) = run_with_source_trace(source).unwrap() else {
        panic!("expected a score");
    };
    score
}

fn render(score: &Score, track: usize) -> Vec<f32> {
    let perf = Performance::for_delivery(score).unwrap();
    let audio = AudioRender::new(score, &perf, 0.0..perf.length.to_f64(), |i| i == track).unwrap();
    let mut left = vec![0.0; audio.frame_count()];
    let mut right = left.clone();
    assert_eq!(audio.fill(0, &mut left, &mut right), left.len());
    assert!(left.iter().all(|x| x.is_finite()));
    left
}

fn velocities(notes: &[PerformanceNote]) -> Vec<u8> {
    notes.iter().map(|n| n.velocity).collect()
}

fn endpoint(note: &PerformanceNote) -> f64 {
    let &(time, gain) = note.expression_points().last().unwrap();
    assert_eq!(time, note.sounding_end);
    f64::from(note.velocity) * gain
}

#[test]
fn named_endpoints_do_not_reinterpret_relative_hairpins() {
    let scene = score(
        r#"let cell = 1/4 [d4, f, a, g] p;
        score { timeline {
            part "Relative" { cell |> hairpin("crescendo"); 1/4 e5; };
            part "Target" { cell |> crescendo("p", "mf"); 1/4 e5; };
            part "Reset" { cell |> crescendo("p", "mf"); 1/4 e5 pp; 1/4 g5; };
        }; };"#,
    );
    let perf = Performance::from_score(&scene).unwrap();
    assert_eq!(velocities(&perf.tracks[0].notes), [48, 54, 60, 66, 48]);
    assert_eq!(velocities(&perf.tracks[1].notes), [48, 56, 64, 72, 80]);
    assert_eq!(velocities(&perf.tracks[2].notes), [48, 56, 64, 72, 32, 32]);
    assert_eq!(endpoint(&perf.tracks[1].notes[3]), 80.0);
    assert!(perf.tracks.iter().all(|t| t.midi_events.is_empty()));
    let voice = run(r#"diminuendo(1/1 (d4, f, a), "mf", "pp");"#).unwrap();
    let selected = Performance::from_score(&audition_score(&voice).unwrap()).unwrap();
    assert_eq!(selected.tracks[0].notes.len(), 3);
    assert!(selected.tracks[0].notes.iter().all(|n| endpoint(n) == 32.0));
}

#[test]
fn adjacent_gestures_restart_and_carry_past_rests_and_transient_marks() {
    let written = score(
        r#"let wave = (1/4 d4) |> crescendo("p", "mf");
        score { timeline { part "Wind" {
            [wave, wave, (1/4 a4) |> diminuendo("mf", "pp")];
            1/4 ~; 1/4 e4 sfz; 1/4 [d4, f, a];
        }; }; };"#,
    );
    let perf = Performance::from_score(&written).unwrap();
    let notes = &perf.tracks[0].notes;
    assert_eq!(velocities(notes), [48, 48, 80, 112, 32, 32, 32]);
    assert_eq!(endpoint(&notes[0]), 80.0);
    assert_eq!(endpoint(&notes[1]), 80.0);
    assert_eq!(endpoint(&notes[2]), 32.0);
    for count in [4096, 4097] {
        let source = format!(
            r#"let wave = (1/4 d4) |> crescendo("p", "mf"); part {{ repeat(wave, {count}); }};"#
        );
        if count == 4096 {
            assert!(run(&source).is_ok());
        } else {
            let error = run(&source).unwrap_err();
            assert!(error.to_string().contains("4096"), "{error}");
        }
    }
}

#[test]
fn held_audio_follows_written_time_through_the_tempo_change() {
    let source = r#"score { @tempo 120; timeline { @tempo (60, 1/2);
        part "Bell" {
            @synth spectra(harmonics = [1]);
            (1/1 d4) |> crescendo("p", "mf"); 1/4 g4;
        };
    }; };"#;
    let target = score(source);
    let reference = score(&source.replace(
        r#"(1/1 d4) |> crescendo("p", "mf"); 1/4 g4;"#,
        "1/1 d4 p; 1/4 g4 mf;",
    ));
    let perf = Performance::from_score(&target).unwrap();
    let points = perf.tracks[0].notes[0].expression_points();
    assert_eq!(points.len(), 3);
    assert_eq!(points[1], (Fraction::new(1, 2), 64.0 / 48.0));
    let wet = render(&target, 0);
    let dry = render(&reference, 0);
    let rate = SAMPLE_RATE as usize;
    assert_eq!(wet.len(), rate * 4);
    assert_eq!(dry.len(), wet.len());
    assert!(dry.iter().any(|sample| sample.abs() > 0.01));
    for frame in 160..3 * rate {
        let seconds = frame as f64 / rate as f64;
        let phase = if seconds < 1.0 {
            seconds / 2.0
        } else {
            0.5 + (seconds - 1.0) / 4.0
        };
        let expected = f64::from(dry[frame]) * ((48.0 + 32.0 * phase) / 48.0).powi(2);
        assert!(
            (expected - f64::from(wet[frame])).abs() < 1e-7,
            "frame {frame}"
        );
    }
    assert_eq!(wet[3 * rate..], dry[3 * rate..]);
}

#[test]
fn tide_lines_keeps_its_tie_prints_both_marks_and_leaves_the_pulse_alone() {
    let original = score(EXERCISE);
    let revised = score(&EXERCISE.replace("stronger(0,", "stronger(1,"));
    let perf = Performance::from_score(&original).unwrap();
    let notes = &perf.tracks[0].notes;
    assert_eq!(velocities(notes), [48, 56, 64, 64, 80, 80, 80, 32]);
    for note in &notes[5..7] {
        assert_eq!(note.start, Fraction::new(2, 1));
        assert_eq!(note.end, Fraction::new(3, 1));
        assert_eq!(endpoint(note), 32.0);
        assert_eq!(note.expression_points()[1], (Fraction::new(5, 2), 0.7));
    }
    let a = ScoreAnalysis::from_score(&original).unwrap();
    let b = ScoreAnalysis::from_score(&revised).unwrap();
    assert_eq!(a.voices[0].attacks.len(), 6);
    assert_eq!(a.voices[1].attacks.len(), 16);
    for (left, right) in a.voices.iter().zip(&b.voices) {
        assert_eq!(left.attacks, right.attacks);
    }
    let ScoreChanges::Bars(rows) = a.changed_bars(&b).unwrap() else {
        panic!("same form");
    };
    assert!(rows.iter().all(|row| row.voice.name == "Glass"));
    assert!(rows[0].labels().contains(&"hairpin"));
    assert!(render(&original, 1) == render(&revised, 1));
    assert!(render(&original, 0) != render(&revised, 0));
    let part = original.player_part(1, 1).unwrap();
    let mut out = Vec::new();
    MusicXmlExporter.export(&part, &mut out).unwrap();
    let xml = String::from_utf8(out).unwrap();
    for mark in [
        "<p/>",
        "<mf/>",
        "<pp/>",
        "type=\"crescendo\"",
        "type=\"diminuendo\"",
    ] {
        assert!(xml.contains(mark), "{mark}");
    }
    assert_eq!(xml.matches("<wedge type=\"stop\"").count(), 2);
    let mut out = Vec::new();
    LilyPondExporter {}.export(&part, &mut out).unwrap();
    let ly = String::from_utf8(out).unwrap();
    for mark in [r"\p ", r"\mf", r"\pp", r"\<", r"\>"] {
        assert!(ly.contains(mark), "{mark}");
    }
}

#[test]
fn rests_and_reused_voices_resolve_to_distinct_occurrences() {
    let source = r#"let cell = [1/4 ~, 1/2 d5, 1/4 f5];
        let rise = cell |> crescendo("p", "mf");
        let bass = 1/4 [d3, f, a, g] pp;
        score { timeline { part "Piano" { @offset 1/4; staff 1 {
            (rise, bass);
            (1/4 [g5, a, f, e], bass);
            (rise |> transpose(2), bass);
            (1/1 e5 p, bass);
        }; }; }; };"#;
    let written = score(source);
    let staff = &written.timeline.as_ref().unwrap().parts[0].staves[0];
    let gestures = staff
        .context_changes
        .iter()
        .filter_map(|change| match &change.value {
            MetadataValue::TargetHairpin(target) => Some(target),
            _ => None,
        })
        .collect::<Vec<_>>();
    assert_eq!(gestures.len(), 2);
    assert_eq!(gestures[0].source, gestures[1].source);
    assert_eq!(gestures[0].source.start.line, 2);
    assert_eq!(gestures[0].occurrence.unwrap().start.line, 5);
    assert_eq!(gestures[1].occurrence.unwrap().start.line, 7);
    assert_eq!(gestures[0].voice, Some(0));
    let perf = Performance::from_score(&written).unwrap();
    let notes = &perf.tracks[0].notes;
    let top: Vec<_> = notes
        .iter()
        .filter(|n| n.midi > 65)
        .map(|n| n.velocity)
        .collect();
    assert_eq!(top, [56, 72, 80, 80, 80, 80, 56, 72, 48]);
    let lower: Vec<_> = notes.iter().filter(|n| n.midi < 65).collect();
    assert_eq!(lower.len(), 16);
    assert!(lower
        .iter()
        .all(|n| n.velocity == 32 && n.expression_points().is_empty()));
    assert_eq!(
        notes.iter().find(|n| n.midi == 74).unwrap().start,
        Fraction::new(1, 2)
    );
}

#[test]
fn a_one_bar_countercurrent_trial_never_touches_the_other_player() {
    let original = include_str!("../examples/countercurrent.carmen");
    let trial = passage_trial_source(
        original,
        "Flute",
        1,
        5,
        5,
        r#"phrase |> crescendo("p", "mf")"#,
    )
    .unwrap();
    let before = Performance::from_score(&score(original)).unwrap();
    let after = Performance::from_score(&score(&trial)).unwrap();
    assert_eq!(after.length, Fraction::new(12, 1));
    assert_eq!(after.tracks[1].notes.len(), 48);
    for (i, (a, b)) in before.tracks.iter().zip(&after.tracks).enumerate() {
        assert_eq!(a.notes.len(), b.notes.len());
        for (n, changed) in a.notes.iter().zip(&b.notes) {
            assert_eq!(
                (n.start, n.end, n.midi),
                (changed.start, changed.end, changed.midi)
            );
            if i == 1 || !(4.0..5.0).contains(&n.start.to_f64()) {
                assert_eq!(n.velocity, changed.velocity);
                assert_eq!(n.expression_points(), changed.expression_points());
            }
        }
    }
    assert_eq!(
        velocities(&after.tracks[0].notes[16..21]),
        [48, 52, 64, 68, 48]
    );
    assert_eq!(endpoint(&after.tracks[0].notes[19]), 80.0);
}

#[test]
fn ambiguous_and_contradictory_gestures_fail_at_the_source() {
    for (body, expected) in [
        (r#"crescendo(cell, "f", "p")"#, "louder"),
        (r#"diminuendo(cell, "mp", "mp")"#, "softer"),
        (r#"crescendo(cell, "fp", "mf")"#, "sustained"),
        (r#"crescendo(cell, "p", "loud")"#, "sustained"),
        (r#"crescendo(1/4 ~, "p", "mf")"#, "sounding"),
        (r#"crescendo((cell, cell), "p", "mf")"#, "one voice"),
        (r#"crescendo(1/4 d4 f, "p", "mf")"#, "Conflicting"),
        (
            r#"[1/4 d4, 1/4 f4 sfp] |> crescendo("p", "mf")"#,
            "Conflicting",
        ),
        (r#"crescendo(1/4 d4 accent, "p", "mf")"#, "articulation"),
        (r#"crescendo(1/4 d4 tie, "p", "mf")"#, "tie"),
        (
            r#"cell |> hairpin("crescendo") |> crescendo("p", "mf")"#,
            "overlap",
        ),
        (
            r#"cell |> crescendo("p", "mf") |> with_dynamics(["mp", "fp"])"#,
            "Conflicting",
        ),
    ] {
        let source = format!("let cell = 1/4 [d4, f];\npart {{\n {body};\n}};");
        let error = run(&source).unwrap_err();
        assert_eq!(error.span.start.line, 3, "{body}: {error}");
        assert!(error.to_string().contains(expected), "{body}: {error}");
    }
    let error = run("part { 1/4 d4 tie; (1/2 d4) |> crescendo(\"p\", \"mf\"); };").unwrap_err();
    assert!(error.to_string().contains("tie enters"), "{error}");
}

#[test]
fn seeded_phrase_moves_retime_the_target_and_repeat_the_same_written_contour() {
    for seed in 1u32..=24 {
        let draw = seed.wrapping_mul(1664525).wrapping_add(1013904223);
        let first = 1 + (draw >> 8) % 5;
        let gap = 1 + (draw >> 16) % 5;
        let final_len = 16 - first - gap;
        let plays = 2 + draw % 3;
        let (kind, from, to) = if draw % 2 == 0 {
            ("crescendo", Dynamic::P, Dynamic::F)
        } else {
            ("diminuendo", Dynamic::Mf, Dynamic::Pp)
        };
        let source = format!(
            r#"let cell = [1/4 d4, 1/4 ~, 1/4 (f4, a)];
            let line = cell |> {kind}("{from_text}", "{to_text}")
                |> with_rhythm([{first}/16, {gap}/16, {final_len}/16]);
            score {{ @time_signature 4/4; timeline {{
                @repeat (0, 2, {plays});
                part "Lead" {{ 1/4 ~; line; 3/4 e4; }};
                part "Bass" {{ repeat(1/4 d3 pp, 8); }};
            }}; }};"#,
            from_text = format!("{from:?}").to_lowercase(),
            to_text = format!("{to:?}").to_lowercase(),
        );
        let perf = Performance::for_delivery(&score(&source)).unwrap();
        let a = f64::from(from.to_velocity());
        let b = f64::from(to.to_velocity());
        let middle = a + (b - a) * f64::from(first + gap) / 16.0;
        let notes = &perf.tracks[0].notes;
        assert_eq!(notes.len(), plays as usize * 4);
        let (lines, remainder) = notes.as_chunks::<4>();
        assert!(remainder.is_empty());
        for (pass, line) in lines.iter().enumerate() {
            assert_eq!(line[0].start, Fraction::new(8 * pass as u32 + 1, 4));
            assert_eq!(line[0].velocity, from.to_velocity());
            for chord_note in &line[1..3] {
                assert_eq!(chord_note.velocity, middle.round() as u8);
                assert!((endpoint(chord_note) - b).abs() < 1e-8, "seed {seed}");
            }
            assert_eq!(line[3].velocity, to.to_velocity());
        }
        assert!(perf.tracks[1].notes.iter().all(|n| n.velocity == 32));
    }
}
