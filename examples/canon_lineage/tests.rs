use super::*;
use carmen_lang::common::fraction::Fraction;
use carmen_lang::core::{EventContent, MusicalEvent, Pitch, Score};
use std::path::PathBuf;
use std::time::{SystemTime, UNIX_EPOCH};

const THEME: &str = include_str!("theme.carmen");

#[allow(dead_code)]
#[path = "../../tests/integration/midi.rs"]
mod decoded_midi;

#[test]
fn direct_midi_preserves_the_named_tracks_after_a_rhythm_edit() {
    let revised = THEME.replace("10, 1/2 c4", "10, 1/4 c4");
    let correction = Correction::from_arguments("30", "eb3").unwrap();
    let (score, _) = realize(read_theme(&revised).unwrap(), Some(correction));
    let output = decoded_midi::Midi::parse(&midi::export(&score).unwrap());
    assert_eq!(output.track_names, ["Piano", "Cello"]);
    assert_eq!(output.notes.len(), 16);
    assert_eq!(output.meters, [(Fraction::new(0, 1), 4, 4)]);
    assert_eq!(output.tempos, [(Fraction::new(0, 1), 500_000)]);
    assert!(output
        .notes
        .contains(&(48, Fraction::new(1, 1), Fraction::new(1, 4))));
    assert!(output
        .notes
        .contains(&(51, Fraction::new(7, 4), Fraction::new(1, 1))));
}

fn correction_path() -> PathBuf {
    let now = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .unwrap()
        .as_nanos();
    env::temp_dir().join(format!("carmen-canon-{}-{now}.carmen", std::process::id()))
}

fn answer(score: &Score) -> &[MusicalEvent] {
    &score.timeline.as_ref().unwrap().parts[1].events
}

fn assert_corrected(
    score: &Score,
    status: Option<CorrectionStatus>,
    correction: Correction,
    onset: Fraction,
    duration: Fraction,
) {
    assert_eq!(
        status,
        Some(CorrectionStatus::Applied {
            source_id: correction.source_id,
            generated: Pitch::from_midi(52), // E3
            corrected: correction.pitch,
            onset,
        })
    );
    let note = answer(score)
        .iter()
        .find(|event| event.offset == onset)
        .unwrap();
    let EventContent::Note(pitch) = note.content else {
        panic!("Expected the corrected note")
    };
    assert_eq!(pitch.written(), correction.pitch.written());
    assert_eq!(note.duration.fraction, duration);
}

#[test]
fn saved_correction_survives_insert_and_rhythm_edit_then_becomes_unresolved() {
    let original_correction = Correction::from_arguments("30", "eb3").unwrap();
    let path = correction_path();
    original_correction.save(&path).unwrap();
    let correction = Correction::open(&path).unwrap();
    fs::remove_file(&path).unwrap();
    assert_eq!(correction.source_id, original_correction.source_id);
    assert_eq!(
        correction.pitch.written(),
        original_correction.pitch.written()
    );

    let (original, status) = realize(read_theme(THEME).unwrap(), Some(correction));
    assert_eq!(original.total_duration(), Fraction::new(8, 1));
    assert_corrected(
        &original,
        status,
        correction,
        Fraction::new(2, 1),
        Fraction::new(1, 1),
    );

    let inserted = THEME.replace("(30, 1/1 e4)", "(25, 1/2 g4), (30, 1/2 e4)");
    let (revised, status) = realize(read_theme(&inserted).unwrap(), Some(correction));
    assert_eq!(revised.total_duration(), original.total_duration());
    assert_corrected(
        &revised,
        status,
        correction,
        Fraction::new(5, 2),
        Fraction::new(1, 2),
    );

    let deleted = inserted.replace("(30, 1/2 e4),", "");
    let (revised, status) = realize(read_theme(&deleted).unwrap(), Some(correction));
    assert_eq!(status, Some(CorrectionStatus::Unresolved(30)));
    assert!(!answer(&revised)
        .iter()
        .any(|event| event.content == EventContent::Note(correction.pitch)));
}

#[test]
fn repeated_pitches_keep_distinct_source_ids_after_reordering() {
    let correction = Correction::from_arguments("60", "eb3").unwrap();
    let mut notes = read_theme(THEME).unwrap();
    notes.swap(0, 5);
    let (score, status) = realize(notes, Some(correction));
    assert!(
        matches!(status, Some(CorrectionStatus::Applied { source_id: 60, onset, .. }) if onset == Fraction::new(1, 1))
    );
    assert!(answer(&score)
        .iter()
        .any(|event| event.content == EventContent::Note(Pitch::from_midi(55))));
    assert_eq!(
        answer(&score)
            .iter()
            .filter(|event| event.content == EventContent::Note(correction.pitch))
            .count(),
        1
    );
}

#[test]
fn duplicate_theme_ids_are_rejected() {
    match read_theme("[(20, 1/4 c4), (20, 1/4 d4)];") {
        Err(error) => assert!(error.to_string().contains("Duplicate source note ID 20")),
        Ok(_) => panic!("Duplicate IDs would make a correction ambiguous"),
    }
}

#[test]
fn correction_files_reject_unknown_versions() {
    let path = correction_path();
    fs::write(&path, "[2, 30, eb3];\n").unwrap();
    let error = Correction::open(&path).unwrap_err();
    fs::remove_file(&path).unwrap();
    assert!(error
        .to_string()
        .contains("Unsupported correction version 2"));
}
