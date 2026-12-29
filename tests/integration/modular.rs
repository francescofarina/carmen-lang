use carmen_lang::audio::{AudioRender, LiveRender, SAMPLE_RATE};
use carmen_lang::core::Score;
use carmen_lang::exporter::{
    lilypond::LilyPondExporter, midi::MidiExporter, musicxml::MusicXmlExporter, Exporter,
};
use carmen_lang::interpreter::Value;
use carmen_lang::performance::Performance;
use carmen_lang::run_with_source_trace;
use carmen_lang::spectra::{edit_json, inspect_json, module_catalog_json, preview, Patch};
use serde_json::{json, Value as Json};

const EXAMPLE: &str = include_str!("../../examples/spectra-modular.carmen");
const PRISM: &str = include_str!("../../examples/spectra-prism.carmen");
const CHORD: &str = "score { timeline { part { 1/1 (a3, e4, a4); }; }; };";

fn score(source: &str) -> Score {
    let Value::Score(score) = run_with_source_trace(source).unwrap() else {
        panic!("not a score")
    };
    score
}

fn inspection(source: &str) -> Json {
    serde_json::from_str(&inspect_json(source, &score(source), 0).unwrap()).unwrap()
}

fn starter() -> Json {
    let mut patch = inspection(CHORD)["patch"].take();
    patch["graph"] =
        serde_json::from_str::<Json>(&module_catalog_json()).unwrap()["starter"].take();
    patch
}

fn write(source: &str, patch: &Json) -> String {
    edit_json(
        source,
        0,
        inspection(source)["revision"].as_str().unwrap(),
        &patch.to_string(),
    )
    .unwrap()
}

fn live(score: &Score, perf: &Performance, patch: &Json) -> LiveRender {
    LiveRender::new(
        score,
        perf,
        0.0..perf.length.to_f64(),
        0,
        &patch.to_string(),
        0.0,
    )
    .unwrap()
}

fn audio(patch: &Json) -> Vec<f32> {
    preview(&patch.to_string(), 69, 96, 0.45).unwrap()
}

fn differs(a: &[f32], b: &[f32]) -> bool {
    a.iter().zip(b).any(|(x, y)| (x - y).abs() > 0.0005)
}

fn peak_error(a: &[f32], b: &[f32]) -> f32 {
    assert_eq!(a.len(), b.len());
    a.iter()
        .zip(b)
        .map(|(a, b)| (a - b).abs())
        .fold(0.0, f32::max)
}

fn pull(live: &mut LiveRender, at: usize, count: usize) -> Vec<f32> {
    let mut l = vec![0.0; count];
    let mut r = l.clone();
    for offset in (0..count).step_by(128) {
        let end = (offset + 128).min(count);
        assert_eq!(
            live.fill(at + offset, &mut l[offset..end], &mut r[offset..end]),
            end - offset
        );
    }
    l
}

#[test]
fn held_cutoff_keeps_envelope_matches_cli_then_returns_to_moving_lane() {
    const SOURCE: &str = include_str!("../fixtures/workspace/spectra-live-cutoff.carmen");
    let output = std::process::Command::new(env!("CARGO_BIN_EXE_carmen"))
        .args([
            "--export",
            "wav",
            "tests/fixtures/workspace/spectra-live-cutoff.carmen",
        ])
        .output()
        .unwrap();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    let cli: Vec<_> = hound::WavReader::new(&output.stdout[..])
        .unwrap()
        .into_samples::<f32>()
        .step_by(2)
        .map(Result::unwrap)
        .collect();
    let score = score(SOURCE);
    let perf = Performance::from_score(&score).unwrap();
    let mut patch = inspection(SOURCE)["patch"].take();
    let mut muted = patch.clone();
    muted["routes"] = json!([]);
    let dry = pull(&mut live(&score, &perf, &muted), 0, 24576);
    patch["lowpass_hz"] = json!(3500);
    patch["lanes"] = json!([{"parameter":"cutoff","points":[
        {"time":"0/1","value":2300},{"time":"1/4","value":130},{"time":"1/2","value":4500}
    ]}]);
    let lane = pull(&mut live(&score, &perf, &patch), 0, 24576);
    let mut stream = live(&score, &perf, &patch);
    let controls = stream.controls();
    assert!(pull(&mut stream, 0, 4096) == lane[..4096]);
    controls.set("cutoff", 500.0).unwrap();
    let held = pull(&mut stream, 4096, 12288);
    let settled = &held[221..];
    let expected = &cli[4096 + 221..16384];
    let error = peak_error(settled, expected);
    let removed = peak_error(settled, &dry[4096 + 221..16384]);
    println!("500 Hz live: peak error vs CLI {error:.9}, vs route removed {removed:.9}");
    assert!(error < 1e-7 && removed > 0.001);
    assert!((held[0] - lane[4096]).abs() < 0.001);
    controls.clear("cutoff").unwrap();
    let released = pull(&mut stream, 16384, 8192);
    assert!((released[0] - cli[16384]).abs() < 0.001);
    assert!(peak_error(&released[221..], &lane[16384 + 221..]) < 1e-7);
    assert!(differs(&released[221..], &cli[16384 + 221..24576]));

    // A zero override disconnects the filter without a sweep through 20 Hz.
    muted["lowpass_hz"] = json!(0);
    let bypassed = pull(&mut live(&score, &perf, &muted), 0, 28672);
    controls.set("cutoff", 0.0).unwrap();
    let disabled = pull(&mut stream, 24576, 4096);
    assert!(peak_error(&disabled[221..], &bypassed[24576 + 221..]) < 1e-7);
    let mut baseline = live(&score, &perf, &patch);
    baseline.seek(24576).unwrap();
    let filtered = pull(&mut baseline, 24576, 4096);
    for i in 0..221 {
        let mix = (i + 1) as f32 / 221.0;
        let expected = filtered[i] * (1.0 - mix) + bypassed[24576 + i] * mix;
        assert!((disabled[i] - expected).abs() < 1e-7);
    }
}

#[test]
fn panel_and_graph_gestures_replace_lane_bases_not_modulators() {
    let score = score(CHORD);
    let perf = Performance::from_score(&score).unwrap();
    for (id, value) in [
        ("gain", 0.5),
        ("morph", 0.25),
        ("main.level", 0.5),
        ("macro.bright", 0.625),
    ] {
        let mut patch = starter();
        patch["graph"]["macros"][0]["targets"] = json!([{"parameter":"main.level","amount":0.25}]);
        patch["graph"]["connections"][3]["to"] = json!("main.level");
        patch["graph"]["connections"][3]["amount"] = json!(0.15);
        // Bypass filter memory to compare exact samples immediately after the ramp.
        patch["graph"]["connections"][4]["from"] = json!("blend.out");
        patch["routes"] = json!([
            {"source":"velocity","destination":"gain","depth":-0.25,"rate_hz":0},
            {"source":"lfo","destination":"morph","depth":0.2,"rate_hz":3}
        ]);
        patch["lanes"] = json!([{"parameter":id,"points":[{"time":"0/1","value":0.85},{"time":"1/4","value":0.15}]}]);
        let mut stream = live(&score, &perf, &patch);
        let controls = stream.controls();
        let lane = pull(&mut live(&score, &perf, &patch), 0, 16384);
        let mut latched = patch.clone();
        latched["lanes"][0]["points"] = json!([{"time":"0/1","value":value}]);
        let equivalent = pull(&mut live(&score, &perf, &latched), 0, 16384);
        pull(&mut stream, 0, 4096);
        controls.set(id, value).unwrap();
        let held = pull(&mut stream, 4096, 8192);
        let error = peak_error(&held[221..], &equivalent[4317..12288]);
        assert!(error < 1e-7, "{id} peak hold error {error}");
        assert!(differs(&held[221..], &lane[4317..12288]), "{id}");
        controls.clear(id).unwrap();
        let released = pull(&mut stream, 12288, 4096);
        assert!(peak_error(&released[221..], &lane[12509..]) < 1e-7, "{id}");
    }
}

#[test]
fn live_range_distinguishes_sustained_notes_from_written_rests_and_pedal_release() {
    let source = r#"score { timeline { part {
        @midi_event (0, "cc", 64, 127); @midi_event (1, "cc", 64, 0);
        1/8 a4; 3/1 ~;
    }; }; };"#;
    let check = |source: &str, start: f64, end: f64, expected: bool| {
        let score = score(source);
        let perf = Performance::from_score(&score).unwrap();
        let mut stream =
            LiveRender::new(&score, &perf, start..end, 0, &starter().to_string(), 0.0).unwrap();
        assert_eq!(stream.has_sounding_notes(), expected);
        assert_eq!(
            pull(&mut stream, 0, 2048).iter().any(|s| s.abs() > 0.0001),
            expected
        );
    };
    check(source, 0.25, 0.75, true);
    check(source, 1.0, 1.5, false);
    check(&source.replace("64, 127", "64, 0"), 0.25, 0.75, false);
    check(
        &source.replace("(1, \"cc\"", "(3, \"cc\""),
        2.25,
        2.75,
        false,
    );
}

#[test]
fn catalog_starter_and_editor_round_trip_preserve_named_controls_and_notation() {
    let catalog: Json = serde_json::from_str(&module_catalog_json()).unwrap();
    for module in catalog["modules"].as_array().unwrap() {
        let mut patch = starter();
        if module["kind"] != "output" {
            patch["graph"]["modules"]
                .as_array_mut()
                .unwrap()
                .push(json!({"id":"extra","kind":module["kind"],"x":20,"y":400,"params":{}}));
            let checked = Patch::from_json(&patch.to_string()).unwrap().json();
            let defaults = &checked["graph"]["modules"][6]["params"];
            for p in module["parameters"].as_array().unwrap() {
                assert_eq!(defaults[p["id"].as_str().unwrap()], p["value"]);
            }
        }
    }
    let mut patch = starter();
    patch["lanes"] = json!([
        {"parameter":"macro.bright","points":[{"time":"0/1","value":0.2},{"time":"1/2","value":0.7}]},
        {"parameter":"air.detune","points":[{"time":"1/960","value":-4.5}]}
    ]);
    let canonical = Patch::from_json(&patch.to_string()).unwrap();
    let written = write(CHORD, &patch);
    assert!(written.contains("\"sweep.out\", \"tone.cutoff\""));
    assert_eq!(inspection(&written)["patch"], canonical.json());
    assert_eq!(write(&written, &canonical.json()), written);
    let named = inspection(EXAMPLE);
    assert_eq!(named["name"], "lantern");
    assert_eq!(named["editable"], true);
    let mut changed = named["patch"].clone();
    changed["graph"]["modules"][2]["params"]["detune"] = json!(-8.5);
    let edited = write(EXAMPLE, &changed);
    assert_eq!(inspection(&edited)["patch"], changed);
    assert!(edit_json(
        &edited,
        0,
        named["revision"].as_str().unwrap(),
        &changed.to_string()
    )
    .is_err());
    let formula = format!(
        "let drift = 7;\n{}",
        EXAMPLE.replace("\"detune\", 7", "\"detune\", drift")
    );
    assert_eq!(inspection(&formula)["editable"], false);
    for exporter in [
        &MidiExporter {} as &dyn Exporter,
        &MusicXmlExporter {},
        &LilyPondExporter {},
    ] {
        let (mut a, mut b) = (vec![], vec![]);
        exporter.export(&score(CHORD), &mut a).unwrap();
        exporter.export(&score(&written), &mut b).unwrap();
        assert_eq!(a, b);
    }
}

#[test]
fn rejects_invalid_ports_loops_orphans_unsafe_values_and_oversized_patches() {
    let good = starter();
    let invalid = |data: &Json| assert!(Patch::from_json(&data.to_string()).is_err(), "{data}");
    for (from, to) in [
        ("missing.out", "blend.a"),
        ("sweep.out", "blend.a"),
        ("body.out", "tone.cutoff"),
        ("body.out", "air.wrong"),
        ("main.out", "blend.a"),
        ("air.out", "blend.b"),
        ("tone.out", "blend.a"),
        ("air.out", "air.fm"),
        ("body.in", "blend.a"),
    ] {
        let mut bad = good.clone();
        bad["graph"]["connections"][0]["from"] = json!(from);
        bad["graph"]["connections"][0]["to"] = json!(to);
        invalid(&bad);
    }
    let mut bad = good.clone();
    bad["graph"]["connections"].as_array_mut().unwrap().pop();
    invalid(&bad);
    let crowded = format!(
        "score {{ timeline {{ part {{ 1/4 ({}); }}; }}; }};",
        (30..63)
            .map(|m| carmen_lang::core::Pitch::from_midi(m).source())
            .collect::<Vec<_>>()
            .join(", ")
    );
    assert!(edit_json(
        &crowded,
        0,
        inspection(&crowded)["revision"].as_str().unwrap(),
        &good.to_string()
    )
    .unwrap_err()
    .contains("32 simultaneous"));
    let mut bad = good.clone();
    bad["graph"]["modules"][1]["id"] = json!("body");
    invalid(&bad);
    let mut bad = good.clone();
    bad["graph"]["modules"][4]["params"]["resonance"] = json!(1.5);
    invalid(&bad);
    let mut bad = good.clone();
    bad["graph"]["macros"][0]["targets"][0]["parameter"] = json!("missing.level");
    invalid(&bad);
    let mut bad = good.clone();
    bad["graph"]["macros"][0]["label"] = json!("foo\"); 1/4 c4;");
    invalid(&bad);
    for parameter in ["air.detune", "macro.bright", "gone.foo"] {
        let mut bad = good.clone();
        bad["lanes"] = json!([{"parameter":parameter,"points":[{"time":"0/1","value":999}]}]);
        invalid(&bad);
    }
    for (kind, count) in [("output", 1), ("delay", 3), ("sine", 19)] {
        let mut bad = good.clone();
        for i in 0..count {
            bad["graph"]["modules"]
                .as_array_mut()
                .unwrap()
                .push(json!({"id":format!("spare{i}"),"kind":kind,"params":{},"x":0,"y":0}));
        }
        invalid(&bad);
    }
    let mut too_many = score(CHORD);
    let mut perf = Performance::from_score(&too_many).unwrap();
    perf.tracks[0].notes = vec![perf.tracks[0].notes[0].clone(); 33];
    assert!(LiveRender::new(&too_many, &perf, 0.0..1.0, 0, &good.to_string(), 0.0).is_err());
    too_many.timeline.as_mut().unwrap().parts.clear();
    assert!(LiveRender::new(&too_many, &perf, 0.0..1.0, 0, &good.to_string(), 0.0).is_err());
}

#[test]
fn oscillator_fm_effect_order_and_macro_depth_are_audible_and_repeatable() {
    let mut patch = inspection(EXAMPLE)["patch"].take();
    let base = audio(&patch);
    assert_eq!(base, audio(&patch));
    assert!(base.iter().all(|v| v.abs() <= 0.25));
    for i in [0, 1, 2, 4] {
        let mut changed = patch.clone();
        changed["graph"]["connections"][i]["amount"] = json!(0.0);
        assert!(differs(&base, &audio(&changed)), "cable {i}");
    }
    for wave in ["square", "saw", "triangle", "noise"] {
        let mut changed = patch.clone();
        changed["graph"]["modules"][1]["kind"] = json!(wave);
        if wave == "noise" {
            changed["graph"]["modules"][1]["params"] = json!({"level":0.3});
        }
        let result = audio(&changed);
        assert!(differs(&base, &result), "{wave}");
        assert_eq!(result, audio(&changed));
    }
    let mut neutral = patch.clone();
    neutral["graph"]["macros"][0]["targets"] = json!([]);
    assert!(differs(&base, &audio(&neutral)));
    let mut bypassed = patch.clone();
    bypassed["graph"]["modules"][6]["params"]["mix"] = json!(0.0);
    assert!(differs(&base, &audio(&bypassed)));
    let graph = &mut patch["graph"];
    graph["modules"]
        .as_array_mut()
        .unwrap()
        .push(json!({"id":"grit","kind":"drive","x":30,"y":400,"params":{"mix":1.0,"drive":8}}));
    let rewire = |graph: &mut Json, id: &str, to: &str| {
        let wire = graph["connections"]
            .as_array_mut()
            .unwrap()
            .iter_mut()
            .find(|wire| wire["id"] == id)
            .unwrap();
        wire["to"] = json!(to);
    };
    rewire(graph, "send", "grit.in");
    graph["connections"]
        .as_array_mut()
        .unwrap()
        .push(json!({"id":"add","from":"grit.out","to":"main.in","amount":1}));
    let after = audio(&patch);
    let graph = &mut patch["graph"];
    rewire(graph, "space", "grit.in");
    rewire(graph, "send", "main.in");
    rewire(graph, "add", "echo.in");
    assert!(differs(&after, &audio(&patch)));
}

#[test]
fn live_overrides_smooth_on_held_chords_and_release_to_score_values() {
    let source = score(CHORD);
    let perf = Performance::from_score(&source).unwrap();
    let patch = starter();
    for (name, value) in [
        ("air.detune", -90.0),
        ("tone.cutoff", 120.0),
        ("macro.bright", 0.1),
        ("main.level", 0.0),
    ] {
        let mut reference = live(&source, &perf, &patch);
        let mut playing = live(&source, &perf, &patch);
        let controls = playing.controls();
        let mut a = vec![0.0; 4096];
        let mut b = a.clone();
        let mut r = a.clone();
        assert_eq!(playing.fill(0, &mut a, &mut r), 4096);
        reference.fill(0, &mut b, &mut r);
        assert_eq!(a, b);
        assert!(controls.set("air.detune", f64::NAN).is_err());
        assert!(controls.set("missing", 1.0).is_err());
        controls.set(name, value).unwrap();
        playing.fill(4096, &mut a, &mut r);
        reference.fill(4096, &mut b, &mut r);
        assert!((a[0] - b[0]).abs() < 0.002, "step at {name}");
        assert!(differs(&a[221..], &b[221..]), "{name}");
        if name == "main.level" {
            assert!(a[221..].iter().all(|v| *v == 0.0));
        }
        controls.clear(name).unwrap();
        playing.fill(8192, &mut a, &mut r);
        reference.fill(8192, &mut b, &mut r);
        if name == "main.level" {
            assert!(a[221..] == b[221..]);
        }
    }
}

#[test]
fn live_modular_and_offline_streams_match_across_loops_seeks_tempo_and_repeats() {
    let source = EXAMPLE.replace(
        "@time_signature 4/4;",
        "@time_signature 4/4; @repeat (0, 2, 2);",
    );
    let score = score(&source);
    let perf = Performance::for_delivery(&score).unwrap();
    assert_eq!(perf.length.to_f64(), 4.0);
    let patch = inspection(&source)["patch"].take();
    let renderer = AudioRender::new(&score, &perf, 0.0..4.0, |_| true).unwrap();
    let mut playing = live(&score, &perf, &patch);
    assert_eq!(renderer.frame_count(), playing.frame_count());
    let n = playing.frame_count();
    let (mut a, mut b) = (vec![0.0; n], vec![0.0; n]);
    renderer.fill(0, &mut a, &mut b);
    assert!(a.iter().any(|v| v.abs() > 0.005));
    let (mut l, mut r) = ([0.0; 251], [0.0; 251]);
    for i in (0..n).step_by(l.len()) {
        let count = playing.fill(i, &mut l, &mut r);
        assert_eq!(count, l.len().min(n - i));
        assert!(
            l[..count] == a[i..i + count] && r[..count] == b[i..i + count],
            "{i}"
        );
    }
    assert_eq!(playing.fill(17, &mut l, &mut r), 0);
    playing.fill(0, &mut l, &mut r);
    assert_eq!(l, a[..l.len()]);
    for i in [n / 2 + 7311, n / 4 + 3129, 5600] {
        playing.seek(i).unwrap();
        playing.fill(i, &mut l, &mut r);
        assert_eq!(l, a[i..i + l.len()]);
        renderer.fill(i, &mut l, &mut r);
        assert_eq!(l, a[i..i + l.len()]);
    }
}

#[test]
fn direct_graph_respects_captured_spectra_and_legacy_automation() {
    let mut patch = starter();
    patch["graph"] = Json::Null;
    patch["routes"] =
        json!([{"source":"envelope","destination":"cutoff","depth":0.15,"rate_hz":0}]);
    patch["lanes"] = json!([{"parameter":"gain","points":[{"time":"0/1","value":0.75}]}]);
    let before = audio(&patch);
    patch["graph"] = json!({
        "modules":[
            {"id":"body","kind":"spectra","x":0,"y":0,"params":{}},
            {"id":"main","kind":"output","x":200,"y":0,"params":{}}
        ],
        "connections":[{"id":"wire","from":"body.out","to":"main.in","amount":1}],
        "macros":[]
    });
    assert!(before == audio(&patch));
    patch["harmonics"] = json!([0, 1]);
    assert!(differs(&before, &audio(&patch)));
    let assigned = write(CHORD, &patch);
    let sf = format!(r#"{assigned} @soundfont (1, "Part 1", "audition-test.sf2", 0, 1);"#);
    let score = score(&sf);
    let perf = Performance::from_score(&score).unwrap();
    assert!(LiveRender::new(&score, &perf, 0.0..1.0, 0, &patch.to_string(), 0.0).is_err());
}

#[test]
fn module_and_macro_lanes_follow_written_time_across_free_meter_and_tempo_changes() {
    let source = r#"score { timeline { @time_signature "free"; @tempo 120; @tempo (60, 1/2);
        part { 1/2 c4; 1/2 c4; }; }; };"#;
    let score = score(source);
    let perf = Performance::from_score(&score).unwrap();
    let mut patch = starter();
    patch["graph"]["macros"][0]["targets"] = json!([{"parameter":"main.level","amount":0.5}]);
    patch["graph"]["modules"][5]["params"]["level"] = json!(1.0);
    let dry = live(&score, &perf, &patch);
    let samples = |mut stream: LiveRender| {
        let mut left = vec![0.0; stream.frame_count()];
        let mut right = left.clone();
        stream.fill(0, &mut left, &mut right);
        left
    };
    let dry = samples(dry);
    assert_eq!(dry.len(), 3 * SAMPLE_RATE as usize);
    for (name, level) in [("main.level", 1.0), ("macro.bright", 0.5)] {
        patch["graph"]["modules"][5]["params"]["level"] = json!(level);
        patch["lanes"] = json!([{"parameter":name,"points":[{"time":"0/1","value":0},{"time":"1/1","value":1}]}]);
        let wet = samples(live(&score, &perf, &patch));
        for (i, (&a, &b)) in dry.iter().zip(&wet).enumerate() {
            let t = i as f64 / f64::from(SAMPLE_RATE);
            let expected = if t < 1.0 {
                t * 0.5
            } else {
                0.5 + (t - 1.0) * 0.25
            };
            assert!(
                (b - a * expected as f32).abs() < 1e-7,
                "{name} at frame {i}"
            );
        }
    }
}

#[test]
fn envelope_vca_opens_from_silence_and_disconnects_without_renaming_nodes() {
    let mut patch = starter();
    patch["graph"] = json!({
        "modules":[
            {"id":"carrier","kind":"sine","x":0,"y":0,"params":{}},
            {"id":"shape","kind":"adsr","x":0,"y":180,"params":{"attack":200,"sustain":1}},
            {"id":"amp","kind":"gain","x":200,"y":0,"params":{"level":1}},
            {"id":"speaker","kind":"output","x":400,"y":0,"params":{}}
        ],
        "connections":[
            {"id":"send","from":"carrier.out","to":"amp.in","amount":1},
            {"id":"out","from":"amp.out","to":"speaker.in","amount":1},
            {"id":"mod","from":"shape.out","to":"amp.level","amount":1}
        ],"macros":[]
    });
    let gated = audio(&patch);
    patch["graph"]["modules"].as_array_mut().unwrap().reverse();
    assert!(gated == audio(&patch));
    patch["graph"]["connections"].as_array_mut().unwrap().pop();
    let direct = audio(&patch);
    for (i, (&v, &dry)) in gated.iter().zip(&direct).enumerate().take(10000) {
        let attack = (i as f32 / (0.2 * SAMPLE_RATE as f32)).min(1.0);
        assert!((v - dry * attack).abs() < 1e-7, "frame {i}");
    }
}

#[test]
fn mid_chord_loop_preroll_and_worker_replacement_keep_score_phase() {
    check_preroll(EXAMPLE);
    check_preroll(PRISM);
}

fn check_preroll(example: &str) {
    let score = score(example);
    let perf = Performance::from_score(&score).unwrap();
    let patch = inspection(example)["patch"].to_string();
    let mut all = LiveRender::new(&score, &perf, 0.0..1.0, 0, &patch, 0.0).unwrap();
    let mut clip = LiveRender::new(&score, &perf, 0.125..1.0, 0, &patch, 0.0).unwrap();
    let first = (0.5 * f64::from(*perf.tempos.values().next().unwrap()) / 1_000_000.0
        * f64::from(SAMPLE_RATE))
    .round() as usize;
    all.seek(first).unwrap();
    let (mut l, mut r) = ([0.0; 1024], [0.0; 1024]);
    let mut expected = l;
    all.fill(first, &mut expected, &mut r);
    for _ in 0..2 {
        clip.fill(0, &mut l, &mut r);
        assert!(l[160..] == expected[160..]);
    }
    assert!(LiveRender::new(&score, &perf, 0.125..1.0, 0, "{}", 0.0).is_err());
    let mut replacement = LiveRender::new(&score, &perf, 0.125..1.0, 0, &patch, 0.0).unwrap();
    replacement.seek(1024).unwrap();
    assert_eq!(replacement.fill(1024, &mut expected, &mut r), 1024);
    assert_eq!(clip.fill(1024, &mut l, &mut r), 1024);
    assert_eq!(expected, l);
}

#[test]
fn cli_examples_are_the_same_dry_stereo_stream_as_live() {
    compare_wav("examples/spectra-modular.carmen", EXAMPLE);
    compare_wav("examples/spectra-prism.carmen", PRISM);
}

fn compare_wav(path: &str, example: &str) {
    let output = std::process::Command::new(env!("CARGO_BIN_EXE_carmen"))
        .args(["--export", "wav", path])
        .output()
        .unwrap();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    let wav = hound::WavReader::new(&output.stdout[..]).unwrap();
    let score = score(example);
    let perf = Performance::for_delivery(&score).unwrap();
    let mut stream = live(&score, &perf, &inspection(example)["patch"]);
    assert_eq!(wav.duration() as usize, stream.frame_count());
    let mut samples = wav.into_samples::<f32>();
    let (mut l, mut r) = ([0.0; 128], [0.0; 128]);
    for at in (0..stream.frame_count()).step_by(128) {
        let n = stream.fill(at, &mut l, &mut r);
        for i in 0..n {
            assert_eq!(l[i], samples.next().unwrap().unwrap());
            assert_eq!(r[i], samples.next().unwrap().unwrap());
        }
    }
    assert!(samples.next().is_none());
}

#[test]
fn prism_is_editable_and_reordering_or_bypassing_its_processors_changes_audio() {
    let original = inspection(PRISM);
    assert_eq!(original["editable"], true);
    let patch = &original["patch"];
    let base = audio(patch);
    assert_eq!(base, audio(patch));
    assert!(base.iter().any(|v| v.abs() > 0.01));
    assert!(base.iter().all(|v| v.abs() <= 0.25));
    for (module, param, value) in [
        ("string", "decay", 0.1),
        ("air", "position", 1.0),
        ("dust", "spread", 95.0),
        ("wood", "mix", 0.0),
        ("choir", "mix", 0.0),
        ("room", "mix", 0.0),
    ] {
        let mut edited = patch.clone();
        let node = edited["graph"]["modules"]
            .as_array_mut()
            .unwrap()
            .iter_mut()
            .find(|m| m["id"] == module)
            .unwrap();
        node["params"][param] = json!(value);
        assert!(differs(&base, &audio(&edited)), "{module}.{param}");
    }
    let mut swapped = patch.clone();
    let wires = swapped["graph"]["connections"].as_array_mut().unwrap();
    for (id, to) in [
        ("send", "hot.in"),
        ("colour", "choir.in"),
        ("push", "wood.in"),
    ] {
        wires.iter_mut().find(|w| w["id"] == id).unwrap()["to"] = json!(to);
    }
    assert!(differs(&base, &audio(&swapped)));
    let edited = write(PRISM, &swapped);
    assert_eq!(inspection(&edited)["patch"], swapped);
}

#[test]
fn pan_preserves_seating_at_zero_and_stays_audible_in_mono() {
    let score = score(CHORD);
    let perf = Performance::from_score(&score).unwrap();
    let mut patch = starter();
    let mono = audio(&patch);
    let mut stream = live(&score, &perf, &patch);
    let controls = stream.controls();
    let mut reference = live(&score, &perf, &patch);
    let (mut l, mut r) = ([0.0; 1024], [0.0; 1024]);
    for (i, pan) in [0.0, -1.0, 1.0, 0.0].into_iter().enumerate() {
        let mut dry = l;
        let mut right = r;
        reference.fill(i * 1024, &mut dry, &mut right);
        controls.set("main.pan", pan).unwrap();
        stream.fill(i * 1024, &mut l, &mut r);
        for frame in 221..1024 {
            if pan == 0.0 {
                assert_eq!((l[frame], r[frame]), (dry[frame], right[frame]));
            }
            if pan == -1.0 {
                assert_eq!(r[frame], 0.0);
            }
            if pan == 1.0 {
                assert_eq!(l[frame], 0.0);
            }
            let power = |a: f32, b: f32| a * a + b * b;
            assert!((power(l[frame], r[frame]) - power(dry[frame], right[frame])).abs() < 1e-6);
        }
    }
    patch["graph"]["modules"][5]["params"]["pan"] = json!(1);
    assert!(audio(&patch) == mono);
    assert!(controls.set("main.pan", 1.1).is_err());
}

#[test]
fn prism_live_controls_follow_real_sounding_voices_and_respect_resource_limits() {
    let score = score(CHORD);
    let mut perf = Performance::from_score(&score).unwrap();
    let patch = &inspection(PRISM)["patch"];
    let mut dry = live(&score, &perf, patch);
    let mut stream = live(&score, &perf, patch);
    let control = stream.controls();
    let (mut l, mut r) = ([0.0; 256], [0.0; 256]);
    for i in 0..100 {
        if i == 8 {
            for (id, value) in [
                ("air.position", 1.0),
                ("dust.density", 60.0),
                ("dust.size", 100.0),
                ("string.damping", 1.0),
                ("choir.depth", 10.0),
                ("wood.color", 1.0),
                ("room.room", 1.0),
            ] {
                control.set(id, value).unwrap();
            }
        }
        let mut original = l;
        dry.fill(i * 256, &mut original, &mut r);
        stream.fill(i * 256, &mut l, &mut r);
        if i < 8 {
            assert_eq!(original, l);
        }
        if i == 70 {
            assert!(differs(&original, &l));
        }
        assert!(l.iter().chain(&r).all(|s| s.abs() <= 1.0));
    }
    // Small valid topology, but intentionally too expensive at maximum polyphony.
    let mut crowded = patch.clone();
    let graph = &mut crowded["graph"];
    for index in 0..8 {
        let id = format!("room{index}");
        graph["modules"]
            .as_array_mut()
            .unwrap()
            .push(json!({"id":id,"kind":"reverb","x":0,"y":0,"params":{}}));
        graph["connections"]
            .as_array_mut()
            .unwrap()
            .iter_mut()
            .find(|c| c["to"] == "main.in")
            .unwrap()["to"] = json!(format!("{id}.in"));
        graph["connections"].as_array_mut().unwrap().push(json!({"id":format!("cable{index}"),"from":format!("{id}.out"),"to":"main.in","amount":1}));
    }
    let _ok = live(&score, &perf, &crowded);
    perf.tracks[0].notes = vec![perf.tracks[0].notes[0].clone(); 32];
    assert!(LiveRender::new(&score, &perf, 0.0..1.0, 0, &crowded.to_string(), 0.0).is_err());
}
