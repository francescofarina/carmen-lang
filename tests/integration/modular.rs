use carmen_lang::audio::{AudioRender, KeyboardRender, LiveRender, SAMPLE_RATE};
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
const ALTERNATE: &str = include_str!("../../examples/spectra-alternate.carmen");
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
    compare_wav("examples/spectra-alternate.carmen", ALTERNATE);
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

#[test]
fn delay_and_reverb_tails_ring_past_note_off_and_match_seek_and_cli() {
    let short_note =
        "score { @tempo 120; timeline { part { @synth patch; 1/4 c4 mf; 1/1 ~; }; }; };";
    let make = |fx: &str| {
        let patch = if fx == "dry" {
            r#"spectra(harmonics = [1, 0.3], release = 20, modules = [("body", "spectra"), ("main", "output")], connections = [("a", "body.out", "main.in", 1)])"#.to_string()
        } else if fx == "delay" {
            r#"spectra(harmonics = [1, 0.3], release = 20, modules = [("body", "spectra"), ("echo", "delay", [("time", 220), ("feedback", 0.55), ("mix", 0.6)]), ("main", "output")], connections = [("a", "body.out", "echo.in", 1), ("b", "echo.out", "main.in", 1)])"#.to_string()
        } else {
            r#"spectra(harmonics = [1, 0.3], release = 20, modules = [("body", "spectra"), ("room", "reverb", [("room", 0.8), ("mix", 0.6)]), ("main", "output")], connections = [("a", "body.out", "room.in", 1), ("b", "room.out", "main.in", 1)])"#.to_string()
        };
        format!("let patch = {patch};\n{short_note}")
    };
    let note_end = (0.5 * f64::from(SAMPLE_RATE)) as usize;
    let tail_at = note_end + (0.3 * f64::from(SAMPLE_RATE)) as usize;
    for fx in ["dry", "delay", "reverb"] {
        let src = make(fx);
        let sc = score(&src);
        let perf = Performance::from_score(&sc).unwrap();
        let patch = inspection(&src)["patch"].take();
        let mut stream = live(&sc, &perf, &patch);
        let frames = stream.frame_count();
        let full = pull(&mut stream, 0, frames);
        let tail_peak = full[tail_at..tail_at + 4096]
            .iter()
            .map(|v| v.abs())
            .fold(0.0, f32::max);
        if fx == "dry" {
            assert!(
                tail_peak == 0.0,
                "dry tail should be silent, got {tail_peak}"
            );
            let mut spare = patch.clone();
            spare["graph"]["modules"]
                .as_array_mut()
                .unwrap()
                .push(json!({"id":"unused","kind":"delay","x":0,"y":0,"params":{}}));
            let mut unconnected = live(&sc, &perf, &spare);
            assert_eq!(pull(&mut unconnected, 0, frames), full);
        } else {
            assert!(
                tail_peak > 0.001,
                "{fx} tail should ring past note-off, got {tail_peak}"
            );
            let mut seeked = live(&sc, &perf, &patch);
            seeked.seek(tail_at).unwrap();
            let chunk = pull(&mut seeked, tail_at, 1024);
            assert_eq!(
                chunk,
                full[tail_at..tail_at + 1024],
                "{fx} seek mismatch in tail"
            );
            let offline =
                AudioRender::new(&sc, &perf, 0.0..perf.length.to_f64(), |_| true).unwrap();
            let (mut l, mut r) = (vec![0.0; 1024], vec![0.0; 1024]);
            offline.fill(tail_at, &mut l, &mut r);
            assert_eq!(
                l,
                full[tail_at..tail_at + 1024],
                "{fx} offline mismatch in tail"
            );
            let mut keyboard = KeyboardRender::new(&patch.to_string()).unwrap();
            keyboard.midi(0x90, 60, 96, 0);
            play(&mut keyboard, note_end);
            keyboard.midi(0x80, 60, 0, 0);
            play(&mut keyboard, tail_at - note_end);
            assert_eq!(play(&mut keyboard, 4096), (true, true), "{fx} tail");
            keyboard.midi(0xb0, 120, 0, 0);
            assert_eq!(play(&mut keyboard, 512), (false, false), "{fx} panic");
        }
    }
}

#[test]
fn spectra_named_syntax_round_trips_without_layout_and_preserves_optional_layout() {
    let clean = r#"let patch = spectra(
    harmonics = [1, 0.4],
    attack = 10,
    decay = 120,
    sustain = 0.7,
    release = 80,
    modules = [("body", "spectra"), ("tone", "filter", [("cutoff", 1800)]), ("main", "output")],
    connections = [("a", "body.out", "tone.in", 1), ("b", "tone.out", "main.in", 1)]
);
score { timeline { part { @synth patch; 1/2 a4; }; }; };"#;
    let info = inspection(clean);
    assert_eq!(info["editable"], true);
    let patch = info["patch"].clone();
    assert_eq!(patch["graph"]["modules"][0]["x"], 0.0);
    assert_eq!(patch["graph"]["modules"][0]["y"], 0.0);
    let emitted = Patch::from_json(&patch.to_string()).unwrap().source();
    assert!(emitted.starts_with("spectra("), "{emitted}");
    assert!(!emitted.contains("layout ="), "{emitted}");
    let rewritten = write(clean, &patch);
    assert_eq!(inspection(&rewritten)["patch"], patch);

    let mut laid_out = patch;
    laid_out["graph"]["modules"][1]["x"] = json!(240.0);
    laid_out["graph"]["modules"][1]["y"] = json!(40.0);
    let with_layout = write(&rewritten, &laid_out);
    assert!(
        with_layout.contains("layout = [(\"body\", 0, 0), (\"tone\", 240, 40), (\"main\", 0, 0)]"),
        "{with_layout}"
    );
    assert_eq!(inspection(&with_layout)["patch"], laid_out);

    for bad in [
        "spectra([1])",
        "spectra(attack = 10)",
        "spectra(harmonics = [1], unknown = 2)",
        "spectra(harmonics = [1], harmonics = [0.5])",
        "spectra(harmonics = [1], layout = [(\"body\", 0, 0)])",
    ] {
        let src = format!("score {{ timeline {{ part {{ @synth {bad}; 1/4 c4; }}; }}; }};");
        assert!(run_with_source_trace(&src).is_err(), "{bad}");
    }
}

// Hard pan makes a wrong assignment (including a switched held note)
// observable as sound on the wrong channel, independent of waveform phase.
const SIDES: &str = r#"let patch = spectra(
    harmonics = [1, 0.3], attack = 0, decay = 0, sustain = 1, release = 10,
    modules = [("body", "spectra"), ("side", "alternate"), ("main", "output")],
    connections = [("sound", "body.out", "main.in", 1), ("turn", "side.out", "main.pan", 0.5)]
);
score { @tempo 120; timeline { @time_signature "free";
    part "Keys" { @synth patch;
        staff 0 { 1/8 c3 tie; 3/8 c3; 1/8 ~; 1/8 a3; };
        staff 1 { 1/4 ~; 1/8 (e4, g4); 1/8 d4; 1/4 ~; };
    };
    part "Other" { @synth patch; 1/4 ~; 1/2 f4; };
}; };"#;

fn sounds(samples: &[f32]) -> bool {
    samples.iter().any(|s| s.abs() > 0.00001)
}

#[test]
fn alternate_counts_distinct_attacks_per_part_before_free_meter_range_clipping() {
    let sc = score(SIDES);
    let perf = Performance::from_score(&sc).unwrap();
    let patch = inspection(SIDES)["patch"].to_string();
    let full = AudioRender::new(&sc, &perf, 0.0..0.75, |i| i == 0).unwrap();
    let n = full.frame_count();
    let eighth = SAMPLE_RATE as usize / 4;
    let (mut l, mut r) = (vec![0.0; n], vec![0.0; n]);
    full.fill(0, &mut l, &mut r);
    assert!(sounds(&l[..2 * eighth]) && !sounds(&r[..2 * eighth]));
    assert!(sounds(&r[2 * eighth..3 * eighth]));
    assert!(sounds(&l[3 * eighth..4 * eighth]) && !sounds(&r[3 * eighth..4 * eighth]));
    assert!(!sounds(&l[5 * eighth..]) && sounds(&r[5 * eighth..]));
    // No note of the second (chord) attack leaks left; the tied bass alone
    // must remain there, sample for sample, through the chord.
    let mut bass = Performance::from_score(&sc).unwrap();
    bass.tracks[0].notes.truncate(1);
    let mut only = LiveRender::new(&sc, &bass, 0.0..0.75, 0, &patch, 0.0).unwrap();
    assert_eq!(pull(&mut only, 0, 3 * eighth), l[..3 * eighth]);
    let other = AudioRender::new(&sc, &perf, 0.0..0.75, |i| i == 1).unwrap();
    let (mut a, mut b) = ([0.0; 512], [0.0; 512]);
    other.fill(2 * eighth + 1000, &mut a, &mut b);
    assert!(sounds(&a) && !sounds(&b));
    for (start, offset) in [(0.0, 0), (0.25, 2 * eighth), (0.5, 4 * eighth)] {
        let mut clip = LiveRender::new(&sc, &perf, start..0.75, 0, &patch, 0.0).unwrap();
        for at in [0, eighth + 200, 0] {
            if at != 0 {
                clip.seek(at).unwrap();
            }
            assert_eq!(clip.fill(at, &mut a, &mut b), a.len());
            let i = offset + at;
            // Each newly prepared range has its own 160-sample edge fade.
            assert_eq!(a[160..], l[i + 160..i + a.len()]);
            assert_eq!(b[160..], r[i + 160..i + b.len()]);
        }
    }
}

#[test]
fn alternate_contrast_and_effect_tails_survive_seeks_and_loop_restarts() {
    let source = SIDES
        .replace(
            "(\"body\", \"spectra\")",
            "(\"body\", \"spectra\"), (\"echo\", \"delay\", [(\"mix\", 0.75), (\"time\", 180)])",
        )
        .replace(
            "\"body.out\", \"main.in\"",
            "\"body.out\", \"echo.in\", 1), (\"delayOut\", \"echo.out\", \"main.in\"",
        )
        .replace(
            "modules =",
            "lanes = [(\"side.depth\", [(0, 1), (1/2, 1), (5/8, 0)])], modules =",
        );
    let sc = score(&source);
    let perf = Performance::from_score(&sc).unwrap();
    let patch = inspection(&source)["patch"].to_string();
    let offline = AudioRender::new(&sc, &perf, 0.0..0.75, |i| i == 0).unwrap();
    let offset = SAMPLE_RATE as usize;
    let (mut a, mut b) = ([0.0; 1024], [0.0; 1024]);
    offline.fill(offset, &mut a, &mut b);
    assert!(sounds(&a) && sounds(&b));
    let mut clip = LiveRender::new(&sc, &perf, 0.5..0.75, 0, &patch, 0.0).unwrap();
    let (mut l, mut r) = ([0.0; 1024], [0.0; 1024]);
    for _ in 0..2 {
        clip.fill(0, &mut l, &mut r);
        assert_eq!(l[160..], a[160..]);
        assert_eq!(r[160..], b[160..]);
    }
    // Zero depth centers all voices, including any existing tails.
    clip.seek(12000).unwrap();
    clip.fill(12000, &mut l, &mut r);
    assert!(sounds(&l) && sounds(&r));
    assert!(l.iter().zip(r).all(|(x, y)| (*x * 0.64 - y).abs() < 1e-6));
}

fn keys() -> KeyboardRender {
    KeyboardRender::new(&inspection(SIDES)["patch"].to_string()).unwrap()
}

fn play(keys: &mut KeyboardRender, frames: usize) -> (bool, bool) {
    let (mut l, mut r) = (vec![0.0; frames], vec![0.0; frames]);
    assert_eq!(keys.fill(&mut l, &mut r), frames);
    (sounds(&l), sounds(&r))
}

#[test]
fn keyboard_preserves_chords_fifo_key_pairs_pedal_and_channel_boundaries() {
    let mut k = keys();
    assert!(k.midi(0x90, 60, 96, 42));
    assert_eq!(play(&mut k, 500), (true, false));
    assert!(k.midi(0x91, 64, 96, 42)); // same chord across callback and channel
    assert_eq!(play(&mut k, 500), (true, false));
    assert!(k.midi(0x90, 60, 96, 43)); // reattack, still holding the first 60
    assert_eq!(play(&mut k, 500), (true, true));
    k.midi(0xb1, 64, 127, 0);
    k.midi(0x81, 64, 0, 0);
    k.midi(0x90, 60, 0, 0); // MIDI note-on with zero velocity releases the oldest
    play(&mut k, 500);
    assert_eq!(play(&mut k, 500), (true, true));
    k.midi(0xb1, 121, 0, 0); // release only the pedal-held channel
    assert_eq!(play(&mut k, 441), (true, true));
    assert_eq!(play(&mut k, 500), (false, true));
    k.midi(0xb0, 123, 0, 0);
    assert_eq!(play(&mut k, 441), (false, true));
    assert_eq!(play(&mut k, 500), (false, false));
    k.midi(0x90, 60, 96, 0);
    k.midi(0x91, 60, 96, 0); // unknown stamps are separate attacks
    assert_eq!(play(&mut k, 500), (true, true));
    k.midi(0xb1, 120, 0, 0);
    assert_eq!(play(&mut k, 500), (true, false));
    k.reset();
    assert_eq!(play(&mut k, 500), (false, false));
    k.midi(0x90, 60, 96, 0);
    assert_eq!(play(&mut k, 500), (true, false));
    k.controls().set("side.depth", 0.0).unwrap();
    assert_eq!(play(&mut k, 500), (true, true));
}

#[test]
fn keyboard_voice_stealing_does_not_release_the_newer_key_or_change_velocity() {
    let mut k = keys();
    for _ in 0..33 {
        k.midi(0x90, 60, 64, 0);
    }
    for _ in 0..32 {
        k.midi(0x80, 60, 0, 0);
    }
    play(&mut k, 500);
    let mut single = keys();
    single.midi(0x90, 60, 32, 0);
    play(&mut single, 500);
    let (mut low, mut high, mut r) = ([0.0; 512], [0.0; 512], [0.0; 512]);
    single.fill(&mut low, &mut r);
    k.fill(&mut high, &mut r);
    assert!(sounds(&high) && !sounds(&r));
    assert!(low.iter().zip(high).all(|(a, b)| a * 4.0 == b));
    k.midi(0x80, 60, 0, 0);
    play(&mut k, 441);
    assert_eq!(play(&mut k, 512), (false, false));
}

#[test]
fn keyboard_uses_the_test_note_dsp_but_keeps_playing_until_release() {
    for source in [ALTERNATE, CHORD] {
        let mut patch = inspection(source)["patch"].take();
        patch["lanes"] = json!([]);
        let expected = preview(&patch.to_string(), 68, 101, 1.0).unwrap();
        // The keyboard is independent of even a completely silent score lane.
        patch["lanes"] = json!([{"parameter":"gain","points":[{"time":"0/1","value":0}]}]);
        let mut k = KeyboardRender::new(&patch.to_string()).unwrap();
        k.midi(0x90, 68, 101, 42);
        let (mut l, mut r) = ([0.0; 4096], [0.0; 4096]);
        k.fill(&mut l, &mut r);
        assert_eq!(l[160..], expected[160..l.len()]);
        assert_eq!(l, r);
        play(&mut k, SAMPLE_RATE as usize);
        assert_eq!(play(&mut k, 512), (true, true));
        k.midi(0x80, 68, 0, 0);
        assert_eq!(play(&mut k, 512), (true, true));
        play(&mut k, SAMPLE_RATE as usize);
        assert_eq!(play(&mut k, 512), (false, false));
    }
}

fn splitmix64(state: &mut u64) -> u64 {
    *state = state.wrapping_add(0x9e37_79b9_7f4a_7c15);
    let mut z = *state;
    z = (z ^ (z >> 30)).wrapping_mul(0xbf58_476d_1ce4_e5b9);
    z = (z ^ (z >> 27)).wrapping_mul(0x94d0_49bb_1331_11eb);
    z ^ (z >> 31)
}

#[test]
fn modular_deterministic_simulation_preserves_parity_bounds_and_tails() {
    let sources = [
        "spectra",
        "sine",
        "saw",
        "square",
        "triangle",
        "noise",
        "wavetable",
        "granular",
        "pluck",
    ];
    let tail_fx = ["none", "delay", "chorus", "convolution", "reverb"];
    let notes = ["c3", "e3", "g3", "a3", "c4", "d4", "e4", "g4", "a4", "~"];

    for seed in 1u64..=24 {
        let mut rng = seed.wrapping_mul(0x9e37_79b9_7f4a_7c15);
        let kind = sources[splitmix64(&mut rng) as usize % sources.len()];
        let fx = tail_fx[splitmix64(&mut rng) as usize % tail_fx.len()];
        let use_filter = (splitmix64(&mut rng) & 1) == 0;
        let use_lfo = (splitmix64(&mut rng) & 1) == 0;
        let use_drive = (splitmix64(&mut rng) & 1) == 0;
        let use_macro = (splitmix64(&mut rng) & 1) == 0;
        let tempo = 72 + (splitmix64(&mut rng) % 88);

        let mut mods = vec![format!("(\"src\", \"{kind}\")")];
        let mut conns = Vec::new();
        let mut chain_end = "src";
        if use_filter {
            let cutoff = 400 + (splitmix64(&mut rng) % 4600);
            mods.push(format!("(\"flt\", \"filter\", [(\"cutoff\", {cutoff})])"));
            conns.push(format!("(\"c_flt\", \"{chain_end}.out\", \"flt.in\", 1)"));
            chain_end = "flt";
        }
        if use_lfo && use_filter {
            mods.push("(\"lfo\", \"lfo\", [(\"rate\", 3.5)])".to_string());
            conns.push("(\"c_lfo\", \"lfo.out\", \"flt.cutoff\", 0.25)".to_string());
        }
        if use_drive {
            mods.push("(\"drv\", \"drive\", [(\"drive\", 3.0), (\"mix\", 0.4)])".to_string());
            conns.push(format!("(\"c_drv\", \"{chain_end}.out\", \"drv.in\", 1)"));
            chain_end = "drv";
        }
        if fx != "none" {
            mods.push(format!("(\"fx\", \"{fx}\")"));
            conns.push(format!("(\"c_fx\", \"{chain_end}.out\", \"fx.in\", 1)"));
            chain_end = "fx";
        }
        mods.push("(\"main\", \"output\", [(\"level\", 0.85)])".to_string());
        conns.push(format!("(\"c_out\", \"{chain_end}.out\", \"main.in\", 1)"));
        if seed % 2 == 0 {
            mods.push("(\"turn\", \"alternate\")".to_string());
            conns.push("(\"sides\", \"turn.out\", \"main.pan\", 0.3)".to_string());
        }

        let macro_clause = if use_macro {
            ", macros = [(\"amt\", \"Amount\", 0.5, [(\"main.level\", 0.25)])]"
        } else {
            ""
        };
        let mut body = String::new();
        for _ in 0..4 {
            let n = notes[splitmix64(&mut rng) as usize % notes.len()];
            body.push_str(&format!("1/8 {n}; "));
        }
        body.push_str("1/4 c4; 1/2 ~;");

        let src = format!(
            "let patch = spectra(harmonics = [1, 0.35], attack = 5, decay = 80, sustain = 0.6, release = 25, modules = [{}], connections = [{}]{macro_clause});\nscore {{ @tempo {tempo}; timeline {{ part {{ @synth patch; {body} }}; }}; }};",
            mods.join(", "),
            conns.join(", ")
        );
        let sc = score(&src);
        let perf = Performance::from_score(&sc).unwrap();
        let patch = inspection(&src)["patch"].take();
        let offline = AudioRender::new(&sc, &perf, 0.0..perf.length.to_f64(), |_| true).unwrap();
        let mut stream = live(&sc, &perf, &patch);
        let total = stream.frame_count();
        assert_eq!(offline.frame_count(), total, "seed {seed}");

        let (mut ref_l, mut ref_r) = (vec![0.0; total], vec![0.0; total]);
        offline.fill(0, &mut ref_l, &mut ref_r);

        // 1. Uneven chunk sizes match offline AudioRender bit-for-bit.
        let (mut live_l, mut live_r) = (vec![0.0; total], vec![0.0; total]);
        let mut at = 0;
        while at < total {
            let n = ((splitmix64(&mut rng) as usize % 512) + 1).min(total - at);
            assert_eq!(
                stream.fill(at, &mut live_l[at..at + n], &mut live_r[at..at + n]),
                n,
                "seed {seed} at {at}"
            );
            at += n;
        }
        assert!(live_l
            .iter()
            .chain(&live_r)
            .all(|s| s.is_finite() && s.abs() <= 1.0));
        assert_eq!(live_l, ref_l, "seed {seed} left mismatch");
        assert_eq!(live_r, ref_r, "seed {seed} right mismatch");

        // 2. Random seeks (including inside note-off tails) match bit-for-bit.
        let (mut cl, mut cr) = ([0.0f32; 256], [0.0f32; 256]);
        for _ in 0..4 {
            let target = splitmix64(&mut rng) as usize % total.saturating_sub(256).max(1);
            stream.seek(target).unwrap();
            let got = stream.fill(target, &mut cl, &mut cr);
            assert_eq!(
                &cl[..got],
                &ref_l[target..target + got],
                "seed {seed} seek {target}"
            );
            assert_eq!(
                &cr[..got],
                &ref_r[target..target + got],
                "seed {seed} seek R {target}"
            );
        }

        // 3. Loop rewind matches opening frames bit-for-bit.
        let got = stream.fill(0, &mut cl, &mut cr);
        assert_eq!(&cl[..got], &ref_l[..got], "seed {seed} loop rewind L");
        assert_eq!(&cr[..got], &ref_r[..got], "seed {seed} loop rewind R");

        // 4. Random live control overrides and clears remain finite and bounded.
        let mut controlled = live(&sc, &perf, &patch);
        let controls = controlled.controls();
        let target_id = if use_macro { "macro.amt" } else { "main.level" };
        let mut pos = 0;
        for step in 0..16 {
            if step % 2 == 0 {
                let v = (splitmix64(&mut rng) as f64 / u64::MAX as f64).clamp(0.0, 1.0);
                controls.set(target_id, v).unwrap();
            } else {
                controls.clear(target_id).unwrap();
            }
            let n = 256.min(total - pos);
            if n == 0 {
                break;
            }
            controlled.fill(pos, &mut cl[..n], &mut cr[..n]);
            assert!(cl[..n]
                .iter()
                .chain(&cr[..n])
                .all(|s| s.is_finite() && s.abs() <= 1.0));
            pos += n;
        }
    }
}
