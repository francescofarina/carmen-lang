use carmen_lang::common::fraction::Fraction;
use carmen_lang::core::{
    ContextChange, EventContent, KeySignature, MetadataKey, MetadataValue, MusicalEvent, Score,
};
use carmen_lang::exporter::{lilypond::LilyPondExporter, text::TextExporter, Exporter};
use carmen_lang::{interpreter::Value, run};

const TWO_MOVEMENTS: &str = include_str!("../fixtures/score_fidelity/two_movements.carmen");
const STAFF_STATEMENTS: &str = include_str!("../fixtures/score_fidelity/staff_statements.carmen");
const STAFF_VOICES: &str = include_str!("../fixtures/score_fidelity/staff_voices.carmen");
const MIXED_STAVES: &str = include_str!("../fixtures/score_fidelity/mixed_staves.carmen");
const TIMED_CONTEXT: &str = include_str!("../fixtures/score_fidelity/timed_context.carmen");
const SCOPED_CONTEXT: &str = include_str!("../fixtures/score_fidelity/scoped_context.carmen");
const WRITTEN_PITCH: &str = include_str!("../fixtures/score_fidelity/written_pitch.carmen");

fn interpret_score(source: &str) -> Score {
    match run(source).unwrap() {
        Value::Score(score) => score,
        other => panic!("Expected a score, got {other:?}"),
    }
}

fn lilypond(score: &Score) -> String {
    let mut output = Vec::new();
    LilyPondExporter {}.export(score, &mut output).unwrap();
    String::from_utf8(output).unwrap()
}

fn assert_export_error(score: &Score, diagnostic: &str) {
    let mut output = Vec::new();
    let error = LilyPondExporter {}.export(score, &mut output).unwrap_err();
    assert!(error.to_string().contains(diagnostic), "{error:?}");
    assert!(output.is_empty());
}

fn notes(events: &[MusicalEvent]) -> Vec<(Fraction, u8)> {
    events
        .iter()
        .map(|event| match event.content {
            EventContent::Note(pitch) => (event.offset, pitch.to_midi()),
            ref other => panic!("Expected a note, got {other:?}"),
        })
        .collect()
}

#[test]
fn exports_opening_and_aligned_appended_staves_with_timed_settings() {
    let score = interpret_score(include_str!(
        "../fixtures/score_fidelity/export_regressions.carmen"
    ));
    let part = &score.timeline.as_ref().unwrap().parts[0];
    assert_eq!(part.total_event_count(), 2);
    assert_eq!(part.channel, Some(2));
    assert_eq!(part.offset, Fraction::new(1, 4));
    assert_eq!(score.total_duration(), Fraction::new(37, 8));

    let output = lilypond(&score);
    assert!(output.contains(r#"title = "Theme \"A\"""#), "{output}");
    assert!(
        output.contains(r#"instrumentName = #"Viola \"solo\"""#),
        "{output}"
    );
    assert!(output.contains(r"\clef bass"), "{output}");
    assert!(output.contains(r"\time 4/4"), "{output}");
    assert!(
        output.contains(r"s1*1/1 \clef treble \time 3/4 \tempo 4 = 90"),
        "{output}"
    );

    let mut text = Vec::new();
    TextExporter::new().export(&score, &mut text).unwrap();
    let text = String::from_utf8(text).unwrap();
    assert!(text.contains("Total Duration: 37/8"), "{text}");
    assert!(text.contains("[T: 1/4] Note: g4"), "{text}");
    assert!(
        text.find("Part 1: \"Opening\"").unwrap() < text.find("Movement 1: \"Answer\"").unwrap()
    );
}

#[test]
fn exports_all_movements_in_score_order() {
    let score = interpret_score(TWO_MOVEMENTS);
    assert_eq!(score.movements.len(), 2);
    for (movement, name, pitches) in [
        (&score.movements[0], "Opening", [60, 62]),
        (&score.movements[1], "Answer", [64, 65]),
    ] {
        assert_eq!(movement.name.as_deref(), Some(name));
        assert_eq!(
            notes(&movement.timeline.parts[0].events),
            [
                (Fraction::new(0, 1), pitches[0]),
                (Fraction::new(1, 4), pitches[1])
            ]
        );
    }

    let output = lilypond(&score);
    let movements: Vec<_> = output.split("\\score {").skip(1).collect();
    assert_eq!(movements.len(), 2, "{output}");
    for (movement, heading, tempo, music) in [
        (movements[0], "Opening", "120", "c'4 d'4"),
        (movements[1], "Answer", "90", "e'4 f'4"),
    ] {
        assert!(
            movement.contains(&format!("piece = \"{heading}\"")),
            "{movement}"
        );
        assert!(
            movement.contains(&format!("\\tempo 4 = {tempo}")),
            "{movement}"
        );
        assert!(movement.contains(music), "{movement}");
    }
}

#[test]
fn collects_each_staff_statement_in_one_voice() {
    let score = interpret_score(STAFF_STATEMENTS);
    let part = &score.timeline.as_ref().unwrap().parts[0];
    assert_eq!(part.total_event_count(), 3);
    let staff = &part.staves[0];
    assert_eq!(staff.voices.len(), 1);
    assert_eq!(
        notes(&staff.voices[0].events),
        [
            (Fraction::new(0, 1), 48),
            (Fraction::new(1, 4), 50),
            (Fraction::new(3, 8), 52)
        ]
    );

    let output = lilypond(&score);
    assert!(output.contains("\\clef bass"), "{output}");
    assert!(output.contains("c4 d8 e8"), "{output}");
}

#[test]
fn aligns_successive_staff_passages_with_multiple_voices() {
    let score = interpret_score(STAFF_VOICES);
    let staff = &score.timeline.as_ref().unwrap().parts[0].staves[0];
    assert_eq!(staff.voices.len(), 2);
    assert_eq!(staff.context_changes.len(), 2);
    assert_eq!(staff.context_changes[0].key, MetadataKey::Clef);
    assert_eq!(staff.context_changes[0].time_offset, Fraction::new(0, 1));
    assert_eq!(staff.context_changes[1].key, MetadataKey::KeySignature);
    assert_eq!(staff.context_changes[1].time_offset, Fraction::new(1, 4));
    assert_eq!(
        notes(&staff.voices[0].events),
        [
            (Fraction::new(0, 1), 60),
            (Fraction::new(1, 4), 62),
            (Fraction::new(1, 2), 64),
            (Fraction::new(3, 4), 65)
        ]
    );
    assert_eq!(
        notes(&staff.voices[1].events),
        [(Fraction::new(1, 4), 55), (Fraction::new(3, 4), 57)]
    );

    let output = lilypond(&score);
    assert!(output.contains("{ c'4 d'8 s1*1/8 e'4 f'4 }"), "{output}");
    assert!(output.contains("{ s1*1/4 g4 s1*1/4 a4 }"), "{output}");
}

#[test]
fn exports_direct_part_notes_and_explicit_staves_together() {
    let score = interpret_score(MIXED_STAVES);
    let part = &score.timeline.as_ref().unwrap().parts[0];
    assert_eq!(part.total_event_count(), 4);
    assert_eq!(
        notes(&part.events),
        [(Fraction::new(0, 1), 72), (Fraction::new(1, 4), 74)]
    );
    assert_eq!(part.staves.len(), 1);
    assert_eq!(part.staves[0].number, 2);
    assert_eq!(
        notes(&part.staves[0].voices[0].events),
        [(Fraction::new(0, 1), 52), (Fraction::new(1, 2), 53)]
    );

    let output = lilypond(&score);
    let staves: Vec<_> = output.split("\\new Staff").skip(1).collect();
    assert!(output.contains("\\new GrandStaff"), "{output}");
    assert_eq!(staves.len(), 2, "{output}");
    assert!(staves[0].contains("c''4 d''4"), "{output}");
    assert!(staves[1].contains("e2 f4"), "{output}");
}

#[test]
fn interpreter_preserves_tempo_and_key_change_offsets() {
    let score = interpret_score(TIMED_CONTEXT);
    let part = &score.timeline.as_ref().unwrap().parts[0];
    assert_eq!(
        part.context_changes,
        [
            ContextChange {
                key: MetadataKey::Tempo,
                value: MetadataValue::Number(120.0),
                time_offset: Fraction::new(0, 1)
            },
            ContextChange {
                key: MetadataKey::KeySignature,
                value: MetadataValue::KeySignature(KeySignature::Major(2)),
                time_offset: Fraction::new(0, 1)
            },
            ContextChange {
                key: MetadataKey::Tempo,
                value: MetadataValue::Number(90.0),
                time_offset: Fraction::new(1, 1)
            },
            ContextChange {
                key: MetadataKey::KeySignature,
                value: MetadataValue::KeySignature(KeySignature::Major(1)),
                time_offset: Fraction::new(1, 1)
            },
        ]
    );
    assert_eq!(
        notes(&part.events),
        [(Fraction::new(0, 1), 62), (Fraction::new(1, 1), 67)]
    );
}

#[test]
fn exports_both_tempos_and_keys() {
    let output = lilypond(&interpret_score(TIMED_CONTEXT));
    assert!(output.contains("\\tempo 4 = 120\n"), "{output}");
    assert!(output.contains("\\key d \\major\n"), "{output}");
    assert!(
        output.contains("{ s1*1/1 \\tempo 4 = 90 \\key g \\major }"),
        "{output}"
    );
}

#[test]
fn shares_tempo_and_keeps_key_changes_local_to_the_staff() {
    let output = lilypond(&interpret_score(SCOPED_CONTEXT));
    assert!(output.contains(r#"\note {4} #1 " = 115.5""#), "{output}");
    assert!(
        output.contains(r"\set Score.tempoWholesPerMinute = #(let ((rate (/ #e115.5 4)))"),
        "{output}"
    );
    assert!(output.contains("(ly:make-moment rate)"), "{output}");
    assert!(output.contains("{ s1*1/2 \\tempo 4 = 90 }"), "{output}");
    assert_eq!(output.matches("\\tempo").count(), 2, "{output}");
    assert_eq!(output.matches("\\key d \\major").count(), 2, "{output}");
    assert!(output.contains("{ s1*1/2 \\key bes \\minor }"), "{output}");
}

#[test]
fn rejects_conflicting_parallel_tempos() {
    let score = interpret_score(
        r#"
        score {
            timeline {
                part "Piano" { @tempo 80; 1/4 c4; };
                part "Cello" { @tempo 120; 1/4 c3; };
            };
        };
    "#,
    );
    assert_export_error(&score, "Conflicting tempos");
}

#[test]
fn unsupported_tempo_and_spelling_return_export_diagnostics() {
    for (music, diagnostic) in [
        ("@tempo 0; 1/4 c4;", "Tempo must be positive and finite"),
        ("1/4 csss4;", "Written notes support up to two accidentals"),
    ] {
        let score = interpret_score(&format!("score {{ timeline {{ part {{ {music} }}; }}; }};"));
        assert_export_error(&score, diagnostic);
    }
}

#[test]
fn b_sharp_four_sounds_as_c_five() {
    let score = interpret_score(WRITTEN_PITCH);
    let part = &score.timeline.as_ref().unwrap().parts[0];
    assert_eq!(
        notes(&part.events),
        [
            (Fraction::new(0, 1), 63),
            (Fraction::new(1, 4), 72),
            (Fraction::new(1, 2), 62),
            (Fraction::new(3, 4), 67),
        ]
    );
}

#[test]
fn exports_authored_pitch_spelling_and_written_octave() {
    let output = lilypond(&interpret_score(WRITTEN_PITCH));
    assert!(output.contains("ees'4 bis'4 cisis'4 aeses'4"), "{output}");
}

#[test]
fn malformed_written_pitches_and_empty_keys_return_diagnostics() {
    for (source, diagnostic) in [
        ("c#bad;", "Invalid pitch"),
        ("c128;", "Written octave out of range"),
        (r#"score { @key_signature ""; };"#, "Expected a tonic"),
    ] {
        let error = run(source).unwrap_err();
        assert!(error.to_string().contains(diagnostic), "{error:?}");
    }
}

#[test]
fn octave_inheritance_keeps_accidentals_in_notes_and_chords() {
    let score = interpret_score(
        r#"
        let flat = eb;
        score {
            timeline {
                part "Piano" {
                    1/4 [bs4, flat, cb, (cb4, fs, e#)];
                };
            };
        };
    "#,
    );
    let part = &score.timeline.as_ref().unwrap().parts[0];
    let EventContent::Sequence(events) = &part.events[0].content else {
        panic!("Expected a sequence");
    };
    assert_eq!(
        notes(&events[..3]),
        [
            (Fraction::new(0, 1), 72),
            (Fraction::new(1, 4), 63),
            (Fraction::new(1, 2), 59),
        ]
    );
    let output = lilypond(&score);
    assert!(
        output.contains("bis'4 ees'4 ces'4 <ces' fis' eis'>4"),
        "{output}"
    );
}
