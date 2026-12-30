use carmen_lang::audio::AudioRender;
use carmen_lang::core::Score;
use carmen_lang::exporter::{
    lilypond::LilyPondExporter, midi::MidiExporter, musicxml::MusicXmlExporter, Exporter,
};
use carmen_lang::interpreter::Value;
use carmen_lang::performance::Performance;
use carmen_lang::spectra::{edit_json, inspect_json};
use carmen_lang::{run, run_with_source_trace};
use serde_json::{json, Value as Json};

const LANTERNS: &str = include_str!("../../examples/spectra-lanterns.carmen");

fn score(source: &str) -> Score {
    let Value::Score(score) = run_with_source_trace(source).unwrap() else {
        panic!("Expected a score")
    };
    score
}

fn export(score: &Score, exporter: &dyn Exporter) -> Vec<u8> {
    let mut data = Vec::new();
    exporter.export(score, &mut data).unwrap();
    data
}

fn xml(score: &Score) -> String {
    String::from_utf8(export(score, &MusicXmlExporter)).unwrap()
}

fn readings(xml: &str) -> Vec<Json> {
    roxmltree::Document::parse(xml)
        .unwrap()
        .descendants()
        .filter(|n| n.has_tag_name("other-direction"))
        .filter_map(|n| n.text()?.strip_prefix("carmen:timbre "))
        .map(|s| serde_json::from_str(s).unwrap())
        .collect()
}

fn render(score: &Score) -> (Vec<f32>, Vec<f32>) {
    let performance = Performance::from_score(score).unwrap();
    let audio = AudioRender::new(
        score,
        &performance,
        0.0..performance.length.to_f64(),
        |_| true,
    )
    .unwrap();
    let mut left = vec![0.0; audio.frame_count()];
    let mut right = left.clone();
    assert_eq!(audio.fill(0, &mut left, &mut right), left.len());
    (left, right)
}

#[test]
fn two_independent_lanes_share_the_written_clock_without_new_attacks() {
    let score = score(LANTERNS);
    let output = xml(&score);
    let bars = readings(&output);
    assert_eq!(bars.len(), 2);
    assert_eq!(bars[0]["lanes"].as_array().unwrap().len(), 2);
    let light = &bars[0]["lanes"][0];
    let echo = &bars[0]["lanes"][1];
    assert_eq!(light["parameter"], "macro.light");
    assert_eq!(echo["parameter"], "echo.mix");
    assert_eq!(light["points"][1]["x"], 0.75);
    assert_eq!(light["points"][1]["label"], "aglow");
    assert_eq!(echo["points"][1]["x"], 0.5);
    assert_eq!(echo["points"][1]["label"], "near");
    assert_eq!(bars[1]["courtesy"], "(S1 · Light falling, Echo rising)");
    assert_eq!(bars[1]["restart"], true);
    assert_eq!(bars[1]["lanes"][0]["points"][0]["actual"], false);
    assert_eq!(bars[1]["lanes"][1]["points"][0]["actual"], false);
    assert_eq!(bars[1]["lanes"][1]["points"][3]["level"], 0.0);
    assert_eq!(output.matches("<note>").count(), 12);
    assert_eq!(output.matches("<metronome>").count(), 2);
    let document = roxmltree::Document::parse(&output).unwrap();
    let direction = document
        .descendants()
        .find(|n| n.has_tag_name("words") && n.text().is_some_and(|s| s.contains("aglow")))
        .unwrap()
        .parent()
        .unwrap()
        .parent()
        .unwrap();
    assert!(direction
        .children()
        .any(|c| c.has_tag_name("offset") && c.text() == Some("3")));
    assert!(!direction.descendants().any(|c| c.has_tag_name("sound")));
    assert!(!output.contains("60%"));
}

#[test]
fn technical_and_performance_are_sample_identical_to_off() {
    let off = score(&LANTERNS.replace("\"performance\"", "\"off\""));
    let technical = score(&LANTERNS.replace("\"performance\"", "\"technical\""));
    let marks = readings(&xml(&technical));
    assert_eq!(
        marks[1]["courtesy"],
        "(S1 · Light 60% falling, Echo 58% rising)"
    );
    assert_eq!(
        marks[0]["lanes"][0]["key"],
        "depths: tone.cutoff +0.20 · blend.balance +0.35"
    );
    assert_eq!(
        marks[0]["lanes"][1]["key"],
        "echo.mix · 190 ms · 42% feedback"
    );
    assert_eq!(marks[1]["lanes"][1]["points"][1]["label"], "84%");
    assert!(!xml(&technical).contains("aglow"));
    assert!(!xml(&off).contains("carmen:timbre"));
    let samples = render(&off);
    for annotated in [technical, score(LANTERNS)] {
        assert_eq!(
            export(&annotated, &MidiExporter),
            export(&off, &MidiExporter)
        );
        assert!(render(&annotated) == samples);
    }
}

#[test]
fn free_meter_preserves_lane_order_units_and_exact_offsets_on_a_sustain() {
    let source = r#"score { timeline {
        @time_signature "free"; @barline ("||", 1/2);
        part "Glass" {
            @synth spectra(harmonics = [1], lanes = [
                ("gain", [(0, 0.125), (1, 0.4)]),
                ("cutoff", [(0, 200), ("1/7", 640.5), (1, 2400)])
            ], notation = ("technical", [("cutoff", "Air & light", "wheel", []), "gain"]));
            1/1 d4;
        };
    }; };"#;
    let data = xml(&score(source));
    let bars = readings(&data);
    let first = &bars[0]["lanes"][0];
    assert_eq!(first["role"], "WHEEL");
    assert_eq!(first["label"], "Air & light");
    assert_eq!(first["points"][1]["label"], "640.5 Hz");
    assert_eq!(first["points"][1]["at"], "1/7");
    assert_eq!(first["points"][1]["x"], 2.0 / 7.0);
    assert_eq!(bars[0]["lanes"][1]["points"][0]["label"], "12.5%");
    assert!(data.contains("<divisions>7</divisions>") && data.contains("<offset>4</offset>"));
    assert!(data.contains("<senza-misura") && data.contains("<bar-style>light-light"));
    assert_eq!(bars[1]["restart"], true);
    assert_eq!(data.matches("<note>").count(), 2);
    let hidden = source.replace(", \"gain\"])", "])");
    assert_eq!(
        readings(&xml(&score(&hidden)))[0]["lanes"]
            .as_array()
            .unwrap()
            .len(),
        1
    );
}

#[test]
fn movement_and_part_extraction_keep_score_time_and_isolate_registration() {
    let source = r#"let patch = spectra(harmonics = [1], lanes = [("gain", [(0, 0.2), (2, 1)])],
            notation = ("technical", ("S2", "Bells", "struck glass"), [("gain", "Ring", "pedal", [])]));
        score {
            movement "I" { timeline { part "Opening" { 1/1 c4; }; }; };
            movement "II" { timeline { @tempo 97;
                part "Flute" { @rehearsal "Return"; 1/1 e4; };
                part "Bells" { @synth patch; 1/1 d4; };
            }; };
        };"#;
    let piece = score(source);
    let selected = piece.player_part(2, 2).unwrap();
    let whole = xml(&piece.movement_score(2).unwrap());
    let part = xml(&selected);
    assert_eq!(readings(&whole), readings(&part));
    assert!(part.contains("(S2 · Ring 60% rising)"));
    assert!(part.contains("<rehearsal>Return") && part.contains("<per-minute>97"));
    assert!(part.contains("PEDAL") && !part.contains("Flute"));
    let other = piece.player_part(2, 1).unwrap();
    assert!(!xml(&other).contains("carmen:timbre"));
    assert!(!String::from_utf8(export(&other, &LilyPondExporter {}))
        .unwrap()
        .contains("S2"));
    let ly = String::from_utf8(export(&piece, &LilyPondExporter {})).unwrap();
    assert!(ly.contains("S2 · Ring 60% rising"));
}

#[test]
fn edits_preserve_word_positions_and_reject_stale_or_computed_source() {
    let inspection: Json =
        serde_json::from_str(&inspect_json(LANTERNS, &score(LANTERNS), 0).unwrap()).unwrap();
    let mut patch = inspection["patch"].clone();
    let revision = inspection["revision"].as_str().unwrap();
    patch["notation"]["lanes"][0]["hidden"] = json!(true);
    let hidden = edit_json(LANTERNS, 0, revision, &patch.to_string()).unwrap();
    let visible = xml(&score(&hidden));
    assert!(hidden.contains("aglow") && !visible.contains("aglow") && visible.contains("near"));
    let reloaded: Json =
        serde_json::from_str(&inspect_json(&hidden, &score(&hidden), 0).unwrap()).unwrap();
    assert_eq!(reloaded["patch"]["notation"], patch["notation"]);
    assert_eq!(reloaded["patch"]["lanes"], inspection["patch"]["lanes"]);

    patch["notation"]["lanes"][0]["hidden"] = json!(false);
    patch["lanes"][0]["points"][1]["time"] = json!("5/8");
    let edited = edit_json(LANTERNS, 0, revision, &patch.to_string()).unwrap();
    assert!(!xml(&score(&edited)).contains("aglow"));
    assert!(xml(&score(&edited)).contains("radiant"));
    assert!(edited.contains("aglow"));
    assert!(edit_json(&edited, 0, revision, &patch.to_string()).is_err());
    let formula = LANTERNS.replace("0.68", "0.34 * 2");
    let locked: Json =
        serde_json::from_str(&inspect_json(&formula, &score(&formula), 0).unwrap()).unwrap();
    assert_eq!(locked["editable"], false);
    assert!(xml(&score(&formula)).contains("aglow"));
    assert!(edit_json(
        &formula,
        0,
        locked["revision"].as_str().unwrap(),
        &patch.to_string()
    )
    .is_err());
}

#[test]
fn dense_recording_is_thinned_only_on_the_page() {
    let points = (0..1024)
        .map(|i| format!("(\"{}/1000003\", {})", i * 900, i % 2))
        .collect::<Vec<_>>()
        .join(", ");
    let source = format!(
        r#"score {{ timeline {{ part {{
        @synth spectra(harmonics = [1], lanes = [("gain", [{points}])],
            notation = ("performance", [("gain", "Level", "manual", [("90000/1000003", "flare")])]));
        1/1 c4;
    }}; }}; }};"#
    );
    let piece = score(&source);
    let data = xml(&piece);
    assert!(data.contains("flare") && data.contains("MANUAL"));
    assert!(
        readings(&data)[0]["lanes"][0]["points"]
            .as_array()
            .unwrap()
            .len()
            <= 8
    );
    assert_eq!(data.matches("<note>").count(), 1);
    let inspect: Json = serde_json::from_str(&inspect_json(&source, &piece, 0).unwrap()).unwrap();
    assert_eq!(
        inspect["patch"]["lanes"][0]["points"]
            .as_array()
            .unwrap()
            .len(),
        1024
    );
    assert_eq!(
        inspect["patch"]["lanes"][0]["points"][100]["time"],
        "90000/1000003"
    );
}

#[test]
fn invalid_editorial_fields_are_not_interpreted_as_sound_or_code() {
    for invalid in [
        LANTERNS.replace("\"performance\"", "\"live\""),
        LANTERNS.replace("\"auto\"", "\"cc1\""),
        LANTERNS.replace("\"Echo\", \"auto\"", "\"Echo\", \"automatic\""),
        LANTERNS.replace("3/4, \"aglow\"", "0, \"aglow\""),
        LANTERNS.replace("\"echo.mix\", \"Echo\"", "\"macro.light\", \"Echo\""),
    ] {
        assert!(run(&invalid).is_err());
    }
    let empty = score("score { timeline { part { @synth spectra(harmonics = [1], notation = \"technical\"); 1/4 e4; }; }; };");
    assert!(!xml(&empty).contains("carmen:timbre"));
}
