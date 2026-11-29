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
