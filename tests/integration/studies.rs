use carmen_lang::{
    editor::function_studies_json,
    exporter::{
        lilypond::LilyPondExporter, midi::MidiExporter, musicxml::MusicXmlExporter, Exporter,
    },
    interpreter::Value,
    performance::{audition_score, Performance},
    run,
};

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
    assert!(String::from_utf8(lilypond).unwrap().contains("cih'"));
    let mut midi = Vec::new();
    MidiExporter.export(&score, &mut midi).unwrap();
    assert!(midi.windows(3).any(|bytes| bytes == [0xe1, 0, 80]));
    assert!(midi.windows(3).any(|bytes| bytes == [0x90, 60, 64]));
    assert!(midi.windows(3).any(|bytes| bytes == [0x91, 60, 64]));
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
    std::fs::remove_file(&file).unwrap();
    assert_eq!(partials.len(), 2, "{partials:?}");
    assert!((partials[0].hz - 460.1).abs() < 0.25, "{partials:?}");
    assert!((partials[1].hz - 713.4).abs() < 0.25, "{partials:?}");
    assert!((partials[0].dbfs + 5.2).abs() < 0.25, "{partials:?}");
    for quarter_tones in [false, true] {
        let source = carmen_lang::spectrum::chord_source(&partials, quarter_tones);
        let Value::Score(score) = run(&source).unwrap() else {
            panic!("Expected spectral score")
        };
        let performance = Performance::from_score(&score).unwrap();
        assert_eq!(performance.tracks[0].notes.len(), 2);
        assert!(performance.tracks[0]
            .notes
            .iter()
            .all(|note| !quarter_tones || note.pitch.cents() % 50 == 0));
    }
}
