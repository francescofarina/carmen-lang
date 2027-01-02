use carmen_lang::audio::AudioRender;
use carmen_lang::common::fraction::Fraction;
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

fn lily(score: &Score) -> String {
    String::from_utf8(export(score, &LilyPondExporter {})).unwrap()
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
        LANTERNS.replace("\"echo.mix\", \"Echo\"", "\"ghost.mix\", \"Echo\""),
    ] {
        assert!(run(&invalid).is_err());
    }
    let empty = score("score { timeline { part { @synth spectra(harmonics = [1], notation = \"technical\"); 1/4 e4; }; }; };");
    assert!(!xml(&empty).contains("carmen:timbre"));
}

const LOCAL: &str = r#"
    let patch = spectra(harmonics = [1, 0.35], notation = ("performance", [
        ("gain", "Arc", "pedal", [(0, "hush"), (1/4, "bloom"), (1/2, "away")]),
        ("cutoff", "Arc", "wheel", [(0, "dark"), (1, "clear")])]));
    let call = 1/4 [d4, f];
    let answer = call |> automate("gain", [(0, 0.1), (1/4, 0.9), (1/2, 0.4)]);
    score {
        movement "Before" { timeline { part "Solo" { 3/4 a4; }; }; };
        movement "After" { timeline {
            @time_signature 3/4;
            @pickup 1/4;
            @time_signature ((2, 4), 1/1);
            @tempo (80, 1/2);
            part "Solo" { 1/1 [e4, f]; };
            part "Echo" {
                @synth patch;
                @offset 1/4;
                @automation ("cutoff", [(0, 300), (1, 1500)]);
                answer; answer |> with_rhythm([1/8, 1/8]); 1/4 ~;
            };
        }; };
    };
"#;

#[test]
fn local_cues_use_editor_occurrences_and_follow_rhythm_entrance_and_extraction() {
    let full = score(LOCAL);
    let part = full.player_part(2, 2).unwrap();
    let data = xml(&part);
    let bars = readings(&data);
    assert_eq!(bars, readings(&xml(&full.movement_score(2).unwrap())));
    assert_eq!(bars.len(), 4);
    assert_eq!(bars[0]["lanes"], json!([]));
    assert_eq!(bars[3]["lanes"], json!([]));
    assert_eq!(bars[3]["courtesy"], "");
    let rows = bars[1]["lanes"].as_array().unwrap();
    assert_eq!(rows.len(), 3);
    let inspected: Json = serde_json::from_str(&inspect_json(LOCAL, &full, 2).unwrap()).unwrap();
    let editor = &inspected["local"]["lanes"];
    for (lane, ordinal) in rows.iter().zip([1, 2, 0]) {
        assert_eq!(lane["gesture"], ordinal);
        for key in ["scope", "origin", "duration", "parameter"] {
            assert_eq!(lane[key], editor[ordinal][key], "{ordinal} {key}");
        }
        assert_eq!(lane["label"], "Arc");
        for (point, original) in lane["points"]
            .as_array()
            .unwrap()
            .iter()
            .filter(|p| p["actual"] == true)
            .zip(editor[ordinal]["points"].as_array().unwrap())
        {
            assert_eq!(point["offset"], original["time"]);
        }
    }
    assert_eq!(rows[0]["scope"], "phrase");
    assert_eq!(rows[0]["role"], "PEDAL");
    assert_eq!(rows[0]["origin"], "1/1");
    assert_eq!(rows[0]["start"], "1/4");
    assert_eq!(rows[0]["end"], "3/4");
    assert_eq!(rows[0]["points"][2]["at"], rows[1]["points"][0]["at"]);
    assert_eq!(rows[0]["points"][2]["label"], "away");
    assert_eq!(rows[1]["points"][0]["label"], "hush");
    assert_eq!(rows[1]["points"][1]["at"], "7/8");
    assert_eq!(rows[1]["points"][1]["wordOffset"], "1/4");
    assert_eq!(rows[1]["points"][1]["label"], "bloom");
    assert_eq!(rows[1]["points"][2]["label"], "away");
    assert_eq!(rows[2]["scope"], "player");
    assert_eq!(rows[2]["role"], "WHEEL");
    assert_eq!(rows[2]["points"][0]["label"], "dark");
    assert_eq!(bars[2]["courtesy"], "(Arc rising)");
    assert_eq!(bars[2]["lanes"][0]["end"], "5/4");
    assert_eq!(bars[2]["lanes"][0]["points"][1]["label"], "clear");
    let ly = lily(&part);
    assert!(ly.contains(r#"(3/4 0.4 "away")) ( (3/4 0.1 "hush")"#));
    assert!(ly.contains(r#"(7/8 0.9 "bloom")"#));
    assert_eq!(ly.matches("\"bloom\"").count(), 2);
    assert!(lily(&full).contains(r#"(7/8 0.9 "bloom")"#));
    assert!(data.contains("Arc away") && data.contains("Arc [PEDAL] hush"));
    assert_eq!(data.matches("Arc away · restore").count(), 1);
    let technical = score(&LOCAL.replace("\"performance\"", "\"technical\""))
        .player_part(2, 2)
        .unwrap();
    let midbar = &readings(&xml(&technical))[1]["cues"][0];
    assert_eq!(midbar["at"], "1/2");
    assert_eq!(midbar["x"], 1.0 / 3.0);
    assert_eq!(midbar["text"], "(Arc 600 Hz rising)");
    assert!(lily(&technical).contains(r#"(1/2 #t "(Arc 600 Hz rising)")"#));
    assert!(xml(&technical).contains("(Arc 1200 Hz rising)"));
    assert!(lily(&technical).contains("(Arc 1200 Hz rising)"));
    assert!(!xml(&technical).contains("bloom"));
}

#[test]
fn player_control_over_multiple_voices_is_unique_and_silent_in_the_exporters() {
    let source = r#"score { timeline { part "Keys" {
        @synth spectra(harmonics = [1], notation = "technical");
        @automation ("cutoff", [(0, 300), ("1/7", 1200), (1/2, 500)]);
        staff 1 { (1/2 d4, 1/2 f4); };
        staff 2 { @clef "bass"; 1/2 d3; };
    }; }; };"#;
    let enabled = score(source);
    let off = score(&source.replace("\"technical\"", "\"off\""));
    let output = xml(&enabled);
    assert_eq!(readings(&output).len(), 1);
    assert_eq!(readings(&output)[0]["lanes"][0]["points"][1]["at"], "1/7");
    assert_eq!(
        output.matches("<note>").count(),
        xml(&off).matches("<note>").count()
    );
    assert_eq!(
        output.matches("<voice>").count(),
        xml(&off).matches("<voice>").count()
    );
    assert_eq!(
        lily(&enabled)
            .matches(r"\consists #(carmen-contours")
            .count(),
        1
    );
    assert_eq!(export(&enabled, &MidiExporter), export(&off, &MidiExporter));
    assert!(render(&enabled) == render(&off));
    let sampled = score(&format!(
        r#"{source} @soundfont (1, "Keys", "audition-test.sf2", 0, 1);"#
    ));
    assert!(!xml(&sampled).contains("carmen:timbre"));
    assert!(!lily(&sampled).contains("carmen-contours"));
}

#[test]
fn single_points_hold_inside_the_phrase_only_and_never_draw_the_audio_reset() {
    let source = r#"let cell = 1/1 d4;
        let quiet = cell |> automate("gain", [(1/2, 0.25)]);
        score { timeline { @time_signature 2/4;
            part { @synth spectra(harmonics = [1], notation = "technical");
                1/2 ~; quiet; 1/2 f4; quiet; };
        }; };"#;
    let piece = score(source);
    let data = xml(&piece);
    let bars = readings(&data);
    assert_eq!(bars.len(), 6);
    for i in [0, 3] {
        assert_eq!(bars[i]["lanes"], json!([]));
        assert_eq!(bars[i]["courtesy"], "");
        let start = &bars[i + 1]["lanes"][0];
        let end = &bars[i + 2]["lanes"][0];
        assert_eq!(start["gesture"], end["gesture"]);
        assert_eq!(start["points"][1]["actual"], false);
        assert_eq!(end["points"][0]["actual"], true);
        assert_eq!(end["points"][0]["label"], "25%");
        for row in [start, end] {
            assert!(row["points"]
                .as_array()
                .unwrap()
                .iter()
                .all(|p| p["level"] == 0.25));
        }
    }
    assert_eq!(lily(&piece).matches("\"25%\"").count(), 2);
    assert_eq!(data.matches("Gain · restore").count(), 1);
    assert!(!data.contains("100%"));
}

#[test]
fn a_plain_patch_accepts_local_cues_without_copying_curves_into_the_instrument() {
    let source = r#"let bell = spectra(harmonics = [1, 0.4]);
        score { timeline { part {
            @synth bell;
            @automation ("cutoff", [(0, 300), (1/2, 1200)]);
            (1/2 d4) |> automate("gain", [(0, 0.25), (1/2, 0.5)]);
        }; }; };"#;
    let original = score(source);
    assert!(readings(&xml(&original)).is_empty());
    let info: Json = serde_json::from_str(&inspect_json(source, &original, 0).unwrap()).unwrap();
    let revision = info["revision"].as_str().unwrap();
    let mut patch = info["patch"].clone();
    patch["notation"] = json!({"mode":"performance","registration":[], "lanes":[
        {"parameter":"gain","label":"Breath","role":"manual","hidden":false,
         "words":[{"time":"1/2","text":"alive"}]},
        {"parameter":"cutoff","label":"Light","role":"wheel","hidden":true,"words":[]}
    ]});
    let edited = edit_json(source, 0, revision, &patch.to_string()).unwrap();
    let revised = score(&edited);
    let info: Json = serde_json::from_str(&inspect_json(&edited, &revised, 0).unwrap()).unwrap();
    assert_eq!(info["patch"], patch);
    assert_eq!(info["patch"]["lanes"], json!([]));
    assert_eq!(info["local"]["lanes"].as_array().unwrap().len(), 2);
    let bars = readings(&xml(&revised));
    let lanes = bars[0]["lanes"].as_array().unwrap();
    assert_eq!(lanes.len(), 1);
    assert_eq!(lanes[0]["gesture"], 1);
    assert_eq!(lanes[0]["points"][1]["label"], "alive");
    assert!(lily(&revised).contains(r#"(1/2 0.5 "alive")"#));
    assert!(!lily(&revised).contains("Light"));
    assert!(render(&original) == render(&revised));
    patch["notation"]["lanes"][0]["parameter"] = json!("macro.missing");
    assert!(edit_json(source, 0, revision, &patch.to_string()).is_err());
}

#[test]
fn dense_local_curves_keep_words_and_both_holds_without_changing_editable_data() {
    let points = (1..=1024)
        .map(|i| format!("(\"{}/1000003\", {})", i * 900, i % 2))
        .collect::<Vec<_>>()
        .join(", ");
    let source = format!(
        r#"score {{ timeline {{ part {{
        @synth spectra(harmonics = [1], notation = ("performance", [
            ("gain", "Level", "manual", [("90000/1000003", "flare")])]));
        1/4 ~; (1/1 d4) |> automate("gain", [{points}]); 1/4 ~;
    }}; }}; }};"#
    );
    let piece = score(&source);
    let data = xml(&piece);
    let bars = readings(&data);
    let mut all = Vec::new();
    for bar in &bars {
        let points = bar["lanes"][0]["points"].as_array().unwrap();
        assert!((2..=8).contains(&points.len()));
        all.extend(points);
    }
    let actual: Vec<&Json> = all.into_iter().filter(|p| p["actual"] == true).collect();
    assert_eq!(actual[0]["offset"], "900/1000003");
    assert_eq!(actual.last().unwrap()["offset"], "921600/1000003");
    let flare = actual.iter().find(|p| p["label"] == "flare").unwrap();
    assert_eq!(flare["offset"], "90000/1000003");
    assert_eq!(flare["at"], "1360003/4000012");
    assert!(lily(&piece).contains(r#"(1360003/4000012 0 "flare")"#));
    let (_, gesture) = piece.timeline.as_ref().unwrap().parts[0]
        .automation()
        .next()
        .unwrap();
    assert_eq!(gesture.points.len(), 1024);
}

pub(super) const RIPPLES: &str = r#"
    let glass = spectra(harmonics = [1, 0.3], notation = "technical");
    let crest = 1/8 [d4, a] mp |> automate("cutoff", [
        (0, 320), (1/32, 3200), (1/16, 1500), (3/32, 9000), (1/8, 500),
        (5/32, 4800), (3/16, 1700), (7/32, 6600), (1/4, 1200)]);
    let swell = 1/8 [d4, f] p |> automate("cutoff", [(0, 280), (1/8, 8800), (1/4, 1080)]);
    let plain = 1/4 e4 p;
    score "Ripples" { @tempo 96; @time_signature 4/4;
        timeline { part "Keys" {
            @synth glass;
            @automation ("gain", [(0, 0.5), (1, 0.9), (4, 0.4)]);
            @rehearsal "Call";
            plain; crest; plain; swell; plain; swell; swell; plain;
            @rehearsal "Echo";
            crest; plain; crest; plain; plain; swell; plain; swell;
        }; };
    };
"#;

#[test]
fn dense_fallback_summarizes_bends_without_rewriting_the_overlay_or_the_final_offset() {
    for mode in ["technical", "performance"] {
        let piece = score(&RIPPLES.replace("technical", mode));
        let output = xml(&piece);
        let bars = readings(&output);
        let doc = roxmltree::Document::parse(&output).unwrap();
        let words: Vec<_> = doc
            .descendants()
            .filter(|n| n.has_tag_name("words"))
            .collect();
        assert!(words.len() <= 12, "{mode}: {}", words.len());
        let curves: Vec<_> = bars
            .iter()
            .flat_map(|b| b["lanes"].as_array().unwrap())
            .filter(|l| l["parameter"] == "cutoff")
            .collect();
        assert_eq!(curves.len(), 8);
        assert_eq!(curves[0]["points"].as_array().unwrap().len(), 8);
        for (i, curve) in curves.iter().enumerate() {
            assert_eq!(curve["gesture"], i + 1);
            let points = curve["points"].as_array().unwrap();
            assert_eq!(points[0]["at"], curve["start"]);
            assert_eq!(points.last().unwrap()["at"], curve["end"]);
        }
        if mode == "technical" {
            assert_eq!(
                words
                    .iter()
                    .filter(|n| n.text() == Some("Cutoff 320→9000→1200 Hz · restore"))
                    .count(),
                3
            );
            assert!(curves[0]["points"]
                .as_array()
                .unwrap()
                .iter()
                .any(|p| p["at"] == "11/32" && p["label"] == "9000 Hz"));
            let release = words
                .iter()
                .find(|n| n.text() == Some("Gain 40%"))
                .unwrap()
                .parent()
                .unwrap()
                .parent()
                .unwrap();
            let divisions = doc
                .descendants()
                .find(|n| n.has_tag_name("divisions"))
                .unwrap()
                .text()
                .unwrap()
                .parse::<u32>()
                .unwrap();
            let offset = release
                .children()
                .find(|n| n.has_tag_name("offset"))
                .unwrap()
                .text()
                .unwrap()
                .parse::<u32>()
                .unwrap();
            assert_eq!(offset, divisions * 4);
        } else {
            assert!(words.iter().any(|n| n.text() == Some("Cutoff ↑↓")));
        }
        assert_eq!(
            words
                .iter()
                .filter(|n| n.text().unwrap().ends_with(" · restore"))
                .count(),
            6
        );
    }
    let named = RIPPLES.replace(
        "\"technical\"",
        r#"("performance", [("cutoff", "Light", "wheel", [(3/32, "burst"), (7/32, "fade")])])"#,
    );
    let xml = xml(&score(&named));
    let doc = roxmltree::Document::parse(&xml).unwrap();
    for word in ["burst", "fade"] {
        assert_eq!(
            doc.descendants()
                .filter(
                    |n| n.has_tag_name("words") && n.text().is_some_and(|text| text.contains(word))
                )
                .count(),
            3
        );
    }
}

#[test]
fn seeded_gaps_repetitions_and_retimings_keep_distinct_exact_points_in_both_editions() {
    for seed in 1..=24u32 {
        let mut state = seed;
        let mut next = || {
            state = state.wrapping_mul(1664525).wrapping_add(1013904223);
            state >> 16
        };
        let mut slots = [0; 12];
        for slot in &mut slots {
            *slot = next() % 3;
        }
        slots[..4].copy_from_slice(&[0, 1, 2, 1]);
        slots.rotate_left(next() as usize % 12);
        let meter = [2, 3, 4][next() as usize % 3];
        let source = format!(
            r#"
            let cell = 1/4 [d4, f];
            let bank = [cell, cell |> automate("gain", [(0, 0.1), (1/2, 0.9)]),
                cell |> automate("gain", [(0, 0.4), (1/2, 0.2)])];
            score {{ timeline {{ @time_signature {meter}/4;
                part {{ @synth spectra(harmonics = [1], notation = "technical"); @offset 1/8;
                    for (i in {slots:?}) {{ bank[i] |> with_rhythm([1/16, 1/16]); }};
                }};
            }}; }};"#
        );
        let piece = score(&source);
        let data = xml(&piece);
        let bars = readings(&data);
        let rows = bars
            .iter()
            .flat_map(|bar| bar["lanes"].as_array().unwrap())
            .collect::<Vec<_>>();
        let ly = lily(&piece);
        let mut index = 0;
        for (slot, kind) in slots.iter().enumerate() {
            let (lo, hi) = match kind {
                0 => continue,
                1 => (10, 90),
                _ => (40, 20),
            };
            let row = rows[index];
            assert_eq!(row["gesture"], index, "seed {seed}");
            let points = row["points"].as_array().unwrap();
            assert_eq!(points.len(), 2);
            for (p, percent) in [lo, hi].into_iter().enumerate() {
                let time = Fraction::new((slot + p + 1) as u32, 8);
                let level = f64::from(percent) / 100.0;
                assert_eq!(points[p]["at"], time.to_string(), "seed {seed}");
                assert_eq!(points[p]["level"], level);
                assert_eq!(points[p]["label"], format!("{percent}%"));
                assert!(
                    ly.contains(&format!("({time} {level} \"{percent}%\")")),
                    "seed {seed}"
                );
            }
            index += 1;
        }
        assert_eq!(rows.len(), index);
        assert_eq!(ly.matches(" ( (").count(), index);
        assert_eq!(xml(&score(&source)), data);
    }
}

fn first_bar_words(data: &str) -> Vec<(Fraction, String)> {
    let doc = roxmltree::Document::parse(data).unwrap();
    let bar = doc
        .descendants()
        .find(|n| n.has_tag_name("measure"))
        .unwrap();
    let grid = bar
        .descendants()
        .find(|n| n.has_tag_name("divisions"))
        .unwrap()
        .text()
        .unwrap()
        .parse::<u32>()
        .unwrap()
        * 4;
    bar.children()
        .filter(|n| {
            n.attribute("id")
                .is_some_and(|id| id.starts_with("carmen-timbre-"))
        })
        .filter_map(|direction| {
            let text = direction
                .descendants()
                .find(|n| n.has_tag_name("words"))?
                .text()?;
            let ticks = direction
                .children()
                .find(|n| n.has_tag_name("offset"))
                .unwrap()
                .text()
                .unwrap()
                .parse()
                .unwrap();
            Some((Fraction::new(ticks, grid), text.to_owned()))
        })
        .collect()
}

#[test]
fn a_thinned_restart_knot_still_has_an_exact_courtesy_in_both_editions() {
    let source = r#"score { timeline {
        @tempo (88, 1/2);
        part { @synth spectra(harmonics = [1], notation = "technical");
            @automation ("gain", [(0, 0.1), (1/8, 0.2), (1/4, 0.3), (3/8, 0.4),
                (1/2, 0.5), (5/8, 0.6), (3/4, 0.7), (7/8, 0.8), (1, 0.9)]);
            1/2 d4; @rehearsal "Turn"; 1/2 g4;
        };
    }; };"#;
    for source in [
        source.to_owned(),
        source.replace("(1/2, 0.5)", "(9/16, 0.55)"),
    ] {
        let piece = score(&source);
        let output = xml(&piece);
        let bars = readings(&output);
        let cue = "(Gain 50% rising)";
        assert_eq!(bars[0]["cues"], json!([{"at":"1/2", "x":0.5, "text":cue}]));
        assert!(first_bar_words(&output).contains(&(Fraction::new(1, 2), cue.into())));
        assert!(lily(&piece).contains(r#"(1/2 #t "(Gain 50% rising)")"#));
        assert_eq!(bars[0]["lanes"][0]["points"].as_array().unwrap().len(), 2);
    }
    let named = source.replace(
        "\"technical\"",
        r#"("technical", [("gain", "", "auto", [(1/2, "half")])])"#,
    );
    let piece = score(&named);
    let bars = readings(&xml(&piece));
    assert!(bars[0]["cues"].is_null());
    assert_eq!(bars[0]["lanes"][0]["points"][1]["label"], "50%");
    assert!(!lily(&piece).contains("(Gain 50% rising)"));
    let five = source
        .replace("(1/8, 0.2), ", "")
        .replace("(3/8, 0.4),", "")
        .replace("(5/8, 0.6), ", "")
        .replace("(7/8, 0.8), ", "");
    let output = xml(&score(&five));
    assert!(readings(&output)[0]["cues"].is_null());
    assert!(first_bar_words(&output).contains(&(Fraction::new(1, 2), "Gain 50%".into())));
}

#[test]
fn written_words_outrank_unlabelled_bends_on_patch_and_retimed_phrase_clocks() {
    let points = "[(0, 0.1), (1/4, 0.2), (1/2, 0.8), (3/4, 0.4), (1, 0.1)]";
    let cues = r#"("performance", [("gain", "Arc", "wheel", [(0, "hush"), (1/2, "bloom"), (1, "away")])])"#;
    for (patch, body, start, step) in [
        (
            format!(r#", lanes = [("gain", {points})]"#),
            "1/1 d4;".to_owned(),
            0,
            2,
        ),
        (
            String::new(),
            format!(
                r#"1/4 ~; cell |> automate("gain", {points}) |> with_rhythm([1/8, 1/8, 1/8, 1/8]); 1/4 ~;"#
            ),
            1,
            1,
        ),
    ] {
        let piece = score(&format!(
            r#"let cell = 1/4 [d4, f, a, g];
            score {{ timeline {{ part {{
                @synth spectra(harmonics = [1], notation = {cues}{patch});
                {body}
            }}; }}; }};"#
        ));
        let output = xml(&piece);
        let printed = first_bar_words(&output);
        assert!(printed.len() <= 4);
        for (i, word) in ["hush", "bloom", "away"].into_iter().enumerate() {
            let at = Fraction::new(start + i as u32 * step, 4);
            assert!(
                printed.iter().any(|(t, s)| *t == at && s.contains(word)),
                "{word}: {printed:?}"
            );
        }
        let bars = readings(&output);
        let lane = &bars[0]["lanes"][0];
        assert_eq!(lane["points"].as_array().unwrap().len(), 5);
        assert_eq!(lane["points"][2]["label"], "bloom");
        if start != 0 {
            assert_eq!(lane["points"][2]["offset"], "1/4");
            assert_eq!(lane["points"][2]["wordOffset"], "1/2");
        }
    }
}

#[test]
fn dense_motifs_restore_only_into_gaps() {
    for (body, expected) in [
        (
            "sweep; plain; sweep; plain; sweep; plain;",
            [true, true, true],
        ),
        ("sweep; sweep; plain; sweep; plain;", [false, true, true]),
        ("sweep; plain; sweep; sweep;", [true, false, false]),
    ] {
        let source = format!(
            r#"let plain = 1/8 e4;
            let sweep = plain |> automate("gain", [(0, 0.1), (1/8, 0.8)]);
            score {{ timeline {{ part {{
                @synth spectra(harmonics = [1], notation = "technical"); {body}
            }}; }}; }};"#
        );
        let piece = score(&source);
        let output = xml(&piece);
        let printed = first_bar_words(&output);
        let bars = readings(&output);
        assert_eq!(printed.len(), 3);
        for (i, (at, text)) in printed.iter().enumerate() {
            let lane = &bars[0]["lanes"][i];
            assert_eq!(lane["start"], at.to_string());
            assert_eq!(lane["duration"], "1/8");
            assert_eq!(lane["gesture"], i);
            assert_eq!(
                text,
                if expected[i] {
                    "Gain 10→80% · restore"
                } else {
                    "Gain 10→80%"
                }
            );
        }
    }
}

#[test]
fn held_values_use_the_score_clock_for_patches_and_entrance_clock_for_players() {
    let source = r#"score { timeline { part {
        @synth spectra(harmonics = [1], notation = "technical", lanes = [("gain", [(1/2, 0.25)])]);
        @offset 1/4;
        @automation ("cutoff", [(1/2, 1500)]);
        3/4 f4;
    }; }; };"#;
    let data = xml(&score(source));
    let words = first_bar_words(&data);
    assert!(words.contains(&(Fraction::new(0, 1), "Gain [AUTO] (25%)".into())));
    assert!(words.contains(&(Fraction::new(1, 4), "Cutoff [AUTO] (1500 Hz)".into())));
    assert_eq!(words.len(), 4);
    let bars = readings(&data);
    assert_eq!(bars[0]["courtesy"], "(Gain 25% steady)");
    let lanes = &bars[0]["lanes"];
    assert_eq!(lanes[0]["scope"], "patch");
    assert_eq!(lanes[1]["scope"], "player");
    assert_eq!(lanes[0]["points"][1]["at"], "1/2");
    assert_eq!(lanes[1]["points"][1]["at"], "3/4");
    for i in 0..=1 {
        assert_eq!(lanes[i]["points"][0]["actual"], false);
        assert_eq!(lanes[i]["points"][1]["offset"], "1/2");
    }
}

#[test]
fn implicit_holds_print_at_the_opening_but_only_authored_releases_are_editable() {
    let source = r#"score { timeline { part {
        @synth spectra(harmonics = [1], notation = "technical");
        (1/4 d4) |> automate("gain", [(1/4, 0.25)]);
        (1/4 f4) |> automate("gain", [(1/4, 0.95)]);
    }; }; };"#;
    let piece = score(source);
    let data = xml(&piece);
    let words = first_bar_words(&data);
    assert_eq!(words[0], (Fraction::new(0, 1), "Gain [AUTO] (25%)".into()));
    assert_eq!(words[1], (Fraction::new(1, 4), "Gain [AUTO] (95%)".into()));
    assert_eq!(words[2], (Fraction::new(1, 2), "Gain 95%".into()));
    assert_eq!(words.len(), 3);
    let bars = readings(&data);
    for (i, value) in ["25%", "95%"].into_iter().enumerate() {
        let lane = &bars[0]["lanes"][i];
        assert_eq!(lane["gesture"], i);
        assert_eq!(lane["points"][0]["actual"], false);
        assert_eq!(lane["points"][0]["label"], "");
        assert_eq!(lane["points"][1]["actual"], true);
        assert_eq!(lane["points"][1]["offset"], "1/4");
        assert_eq!(lane["points"][1]["label"], value);
    }
    #[cfg(not(target_arch = "wasm32"))]
    {
        let preview: Json =
            serde_json::from_str(&LilyPondExporter {}.preview_json(&piece, None).unwrap()).unwrap();
        let targets = preview["points"].as_array().unwrap();
        assert_eq!(targets.len(), 2);
        for (i, target) in targets.iter().enumerate() {
            assert_eq!(target["offset"], "1/4");
            assert_eq!(target["gesture"], i);
        }
    }
}

#[test]
fn seeded_short_occurrences_keep_the_only_named_retimed_point_and_signal_abridgement() {
    let mut state = 0x5e02_71c4u32;
    for trial in 0..32 {
        state = state.wrapping_mul(1664525).wrapping_add(1013904223);
        let count = 5 + (state >> 16) as usize % 4;
        let named = state as usize % count;
        let mut slots = vec![0; count];
        slots[named] = 1;
        let source = format!(
            r#"let cell = 1/4 d4;
            let bank = [cell |> automate("gain", [(0, 0.1), (1/4, 0.6)]),
                cell |> automate("gain", [(0, 0.1), (1/8, 0.8), (1/4, 0.6)])];
            score {{ timeline {{ part {{
                @synth spectra(harmonics = [1], notation = ("performance", [
                    ("gain", "Arc", "auto", [(1/8, "bloom")])]));
                for (slot in {slots:?}) {{ bank[slot] |> with_rhythm([1/8]); }};
            }}; }}; }};"#
        );
        let piece = score(&source);
        let data = xml(&piece);
        let words = first_bar_words(&data);
        assert_eq!(words.len(), 4);
        assert_eq!(
            words.iter().filter(|(_, word)| word.contains('…')).count(),
            1
        );
        let at = Fraction::new(2 * named as u32 + 1, 16);
        assert!(
            words
                .iter()
                .any(|(t, word)| *t == at && word.contains("bloom")),
            "trial {trial}: {words:?}"
        );
        let bars = readings(&data);
        let lanes = bars[0]["lanes"].as_array().unwrap();
        assert_eq!(lanes.len(), count);
        assert_eq!(lanes[named]["gesture"], named);
        let point = &lanes[named]["points"][1];
        assert_eq!(point["offset"], "1/16");
        assert_eq!(point["wordOffset"], "1/8");
        assert_eq!(point["at"], at.to_string());
        assert!(lily(&piece).contains(&format!("({at} 0.8 \"bloom\")")));
    }
}
