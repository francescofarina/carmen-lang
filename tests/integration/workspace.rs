use super::midi::Midi;
use carmen_lang::{
    common::fraction::Fraction,
    exporter::{midi::MidiExporter, Exporter},
    interpreter::Value,
    performance::Performance,
    run,
};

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
