use carmen_lang::core::Score;
use carmen_lang::exporter::{musicxml::MusicXmlExporter, Exporter};
use carmen_lang::interpreter::Value;
use carmen_lang::run_with_source_trace;
use carmen_lang::spectra::{edit_json, inspect_json};
use serde_json::{json, Value as Json};
use std::collections::BTreeSet;

const GLASS: &str = r#"spectra(harmonics = [1, 0.3], notation = "performance")"#;
const DUO: &str = r#"// 🎹 Écho
let glass = spectra(harmonics = [1, 0.3], notation = "performance");
let alias = glass;
score { timeline {
    part "Lead" { @synth glass; @automation ("gain", [(0, 0.3), (1, 1)]); 1/1 d4; };
    part "Other" { @synth alias; (1/1 d3) |> automate("cutoff", [(0, 400), (1, 2600)]); };
}; };"#;

fn score(source: &str) -> Score {
    let Value::Score(score) = run_with_source_trace(source).unwrap() else {
        panic!("expected a score")
    };
    score
}

fn inspect(source: &str, track: usize) -> Json {
    serde_json::from_str(&inspect_json(source, &score(source), track).unwrap()).unwrap()
}

fn apply(source: &str, track: usize, view: &Json) -> Result<String, String> {
    edit_json(
        source,
        track,
        view["revision"].as_str().unwrap(),
        &view["patch"].to_string(),
    )
}

fn cue(parameter: &str, label: &str, hidden: bool) -> Json {
    json!({"parameter":parameter,"label":label,"role":"auto","words":[],"hidden":hidden})
}

fn printed(source: &str, player: usize) -> Vec<Json> {
    let part = score(source).player_part(1, player).unwrap();
    let mut xml = Vec::new();
    MusicXmlExporter.export(&part, &mut xml).unwrap();
    roxmltree::Document::parse(std::str::from_utf8(&xml).unwrap())
        .unwrap()
        .descendants()
        .filter(|node| node.has_tag_name("other-direction"))
        .filter_map(|node| node.text()?.strip_prefix("carmen:timbre "))
        .flat_map(|text| {
            let value: Json = serde_json::from_str(text).unwrap();
            value["lanes"].as_array().unwrap().clone()
        })
        .collect()
}

#[test]
fn first_cue_rename_through_either_binding_preserves_both_players() {
    let prefix = DUO.split_once(GLASS).unwrap().0;
    for track in 0..2 {
        let mut view = inspect(DUO, track);
        assert_eq!(view["editable"], true);
        assert_eq!(view["name"], "glass");
        assert_eq!(view["start"], prefix.encode_utf16().count());
        assert_eq!(view["length"], GLASS.encode_utf16().count());
        assert_eq!(view["local"]["shared_tracks"], json!([0, 1]));
        let other_parameter = ["cutoff", "gain"][track];
        assert_eq!(
            view["local"]["other_local_parameters"],
            json!([other_parameter])
        );
        let parameters: Vec<_> = view["local"]["lanes"]
            .as_array()
            .unwrap()
            .iter()
            .map(|lane| &lane["parameter"])
            .chain(view["local"]["other_local_parameters"].as_array().unwrap())
            .map(|parameter| {
                let id = parameter.as_str().unwrap();
                cue(id, if id == "gain" { "Breath" } else { "" }, false)
            })
            .collect();
        view["patch"]["notation"]["lanes"] = json!(parameters);
        let edited = apply(DUO, track, &view).unwrap();
        assert!(edited.contains("let alias = glass;"));
        assert!(edited.contains("@synth alias;"));
        assert_eq!(printed(&edited, 1)[0]["label"], "Breath");
        assert_eq!(printed(&edited, 2)[0]["parameter"], "cutoff");
        assert_eq!(inspect(&edited, 0)["patch"], inspect(&edited, 1)["patch"]);
        assert!(apply(&edited, track, &view).is_err());
        assert!(apply(DUO, 1 - track, &view).is_err());

        let mut other = inspect(&edited, 1);
        let cutoff = other["patch"]["notation"]["lanes"]
            .as_array_mut()
            .unwrap()
            .iter_mut()
            .find(|c| c["parameter"] == "cutoff")
            .unwrap();
        cutoff["label"] = json!("Light");
        cutoff["hidden"] = json!(true);
        let hidden = apply(&edited, 1, &other).unwrap();
        assert!(printed(&hidden, 2).is_empty());
        assert_eq!(printed(&hidden, 1)[0]["label"], "Breath");
        let mut lead = inspect(&hidden, 0);
        for cue in lead["patch"]["notation"]["lanes"].as_array_mut().unwrap() {
            cue["hidden"] = json!(false);
        }
        let shown = apply(&hidden, 0, &lead).unwrap();
        assert_eq!(printed(&shown, 2)[0]["label"], "Light");
        assert_eq!(printed(&shown, 1)[0]["label"], "Breath");
    }
}

#[test]
fn declaration_identity_not_name_or_patch_contents_determines_ownership() {
    let source = format!(
        r#"
        let glass = {GLASS}; let earlier = glass;
        let glass = {GLASS}; let later = glass;
        let duplicate = {GLASS};
        score {{ timeline {{
            part "First" {{ @synth earlier; @automation ("gain", [(0, 0.2)]); 1/4 d4; }};
            part "Second" {{ @synth later; @automation ("cutoff", [(0, 400)]); 1/4 d3; }};
            part "Third" {{ @synth duplicate; 1/4 f4; }};
            part "Fourth" {{ let local = earlier; @synth local; 1/4 a4; }};
        }}; }};"#
    );
    let mut view = inspect(&source, 3);
    assert_eq!(view["local"]["shared_tracks"], json!([0, 3]));
    assert_eq!(view["local"]["other_local_parameters"], json!(["gain"]));
    assert_eq!(inspect(&source, 1)["local"]["shared_tracks"], json!([1]));
    assert_eq!(inspect(&source, 2)["local"]["shared_tracks"], json!([2]));
    view["patch"]["attack_ms"] = json!(30);
    let edited = apply(&source, 3, &view).unwrap();
    for (track, attack) in [30.0, 0.0, 0.0, 30.0].into_iter().enumerate() {
        assert_eq!(inspect(&edited, track)["patch"]["attack_ms"], attack);
    }
}

#[test]
fn unused_material_and_shadowed_parameters_are_not_extra_players() {
    let source = DUO.replace(
        "score {",
        r#"
        let shelf = [alias, glass];
        def echo(glass) { glass; };
        score {"#,
    );
    let mut view = inspect(&source, 0);
    assert_eq!(view["editable"], true);
    assert_eq!(view["local"]["shared_tracks"], json!([0, 1]));
    view["patch"]["notation"]["lanes"] = json!([cue("cutoff", "", false)]);
    let hidden = apply(&source, 0, &view).unwrap();
    assert!(printed(&hidden, 1).is_empty());
    assert_eq!(printed(&hidden, 2)[0]["parameter"], "cutoff");
    let mut restored = inspect(&hidden, 1);
    restored["patch"]["notation"]["lanes"] = json!([]);
    let automatic = apply(&hidden, 1, &restored).unwrap();
    assert_eq!(printed(&automatic, 1)[0]["parameter"], "gain");
    assert_eq!(printed(&automatic, 2)[0]["parameter"], "cutoff");
}

#[test]
fn an_indirect_use_protects_only_its_own_patch() {
    for (binding, use_site) in [
        (
            "let choice = if (true) { alias; } else { other; };",
            "choice",
        ),
        (
            "let choice = if (true) { let nested = alias; } else { other; };",
            "choice",
        ),
        ("def choose_glass() { alias; };", "choose_glass()"),
        ("def passthrough(sound) { sound; };", "passthrough(alias)"),
        (
            "def spectra() { alias; }; let computed = spectra();",
            "computed",
        ),
        ("let choices = [alias];", "choices[0]"),
    ] {
        let source = format!(
            r#"
            let glass = {GLASS}; let alias = glass;
            let other = {GLASS}; let independent = {GLASS}; {binding}
            score {{ timeline {{
                part "Lead" {{ @synth glass; 1/4 d4; }};
                part "Indirect" {{ @synth {use_site}; @automation ("gain", [(0, 0.2)]); 1/4 d3; }};
                part "Unrelated" {{ @synth independent; 1/4 f4; }};
            }}; }};"#
        );
        for track in [0, 1] {
            let mut inspection = inspect(&source, track);
            assert_eq!(inspection["editable"], false, "{binding}");
            assert!(inspection["locked_reason"].is_string());
            inspection["patch"]["notation"]["lanes"] = json!([cue("cutoff", "Light", false)]);
            assert!(apply(&source, track, &inspection).is_err());
        }
        let mut distinct = inspect(&source, 2);
        assert_eq!(distinct["editable"], true);
        distinct["patch"]["attack_ms"] = json!(44);
        let checked = apply(&source, 2, &distinct).unwrap();
        assert_eq!(inspect(&checked, 0)["patch"]["attack_ms"], 0.0);
    }
}

#[test]
fn stale_user_sets_and_occupied_parameters_protect_patch_and_gesture_edits() {
    let mut reduced = score(DUO);
    reduced.timeline.as_mut().unwrap().parts.pop();
    let stale: Json = serde_json::from_str(&inspect_json(DUO, &reduced, 0).unwrap()).unwrap();
    let mut full = inspect(DUO, 0);
    assert_ne!(stale["revision"], full["revision"]);
    assert!(apply(DUO, 0, &stale).unwrap_err().contains("changed"));
    for target in ["player", "lanes"] {
        let old = &stale["local"][target];
        let old = if old.is_array() { &old[0] } else { old };
        let request = json!({"local":{"parameter":"gain","points":[{"time":"0","value":0.6}]}});
        let err = edit_json(
            DUO,
            0,
            old["revision"].as_str().unwrap(),
            &request.to_string(),
        )
        .unwrap_err();
        assert!(err.contains("changed"), "{err}");
    }
    full["patch"]["lanes"] = json!([{"parameter":"cutoff","points":[{"time":"0","value":500}]}]);
    assert!(apply(DUO, 0, &full)
        .unwrap_err()
        .contains("already automates"));
    let view = inspect(DUO, 1);
    let lane = &view["local"]["lanes"][0];
    assert!(lane["locked_reason"].is_null());
    let mut points = lane["points"].clone();
    points[1]["value"] = json!(500);
    let request = json!({"local":{"parameter":"cutoff","points":points}});
    let next = edit_json(
        DUO,
        1,
        lane["revision"].as_str().unwrap(),
        &request.to_string(),
    )
    .unwrap();
    assert_eq!(next, DUO.replace("(1, 2600)", "(1, 500)"));
    assert_eq!(inspect(&next, 0)["patch"], inspect(DUO, 0)["patch"]);
}

#[test]
fn unique_part_bindings_and_repeated_movements_keep_their_actual_owners() {
    let source = format!(
        r#"let glass = {GLASS}; let alias = glass;
        let echo = part "Echo" {{ @synth alias; @automation ("cutoff", [(0, 500)]); 1/4 d3; }};
        let work = score {{
            movement "A" {{ timeline {{ part "Lead" {{ @synth glass; 1/4 d4; }}; }}; }};
            movement "B" {{ timeline {{ echo; }}; }};
        }};
        arrange_movements(work, [1, 2, 1]);"#
    );
    let view = inspect(&source, 1);
    assert_eq!(view["local"]["shared_tracks"], json!([0, 1, 2]));
    assert_eq!(
        inspect(&source, 2)["local"]["other_local_parameters"],
        json!(["cutoff"])
    );
    let lane = &view["local"]["lanes"][0];
    assert!(lane["locked_reason"].is_null());
    let points = json!([{"time":"0","value":600}]);
    let request = json!({"local":{"parameter":"cutoff","points":points}});
    let edited = edit_json(
        &source,
        1,
        lane["revision"].as_str().unwrap(),
        &request.to_string(),
    )
    .unwrap();
    assert_eq!(edited, source.replace("(0, 500)", "(0, 600)"));
    assert!(inspect(&source, 0)["local"]["player"]["locked_reason"].is_string());
}

#[test]
fn a_sound_obtained_via_an_untraced_concatenation_cannot_be_changed_by_accident() {
    let source = format!(
        r#"let glass = {GLASS}; let alias = glass;
        let empty = part "Indirect" {{ @instrument "Piano"; }};
        let end = part {{ @synth alias; @automation ("gain", [(0, 0.4)]); 1/4 d4; }};
        score {{ timeline {{
            part "Lead" {{ @synth glass; 1/4 d4; }};
            empty + end;
        }}; }};"#
    );
    let mut lead = inspect(&source, 0);
    assert_eq!(lead["editable"], false);
    assert!(lead["locked_reason"].is_string());
    lead["patch"]["attack_ms"] = json!(33);
    assert!(apply(&source, 0, &lead).is_err());
    assert_eq!(inspect(&source, 1)["editable"], false);

    let indirect = source.replace("empty + end", "empty + [end][0]");
    let mut view = inspect(&indirect, 0);
    view["patch"]["attack_ms"] = json!(33);
    assert!(apply(&indirect, 0, &view).is_err());

    let reused = source.replace("empty + end", "end; empty + [end][0]");
    let mut view = inspect(&reused, 0);
    view["patch"]["attack_ms"] = json!(33);
    assert!(apply(&reused, 0, &view).is_err());
}

#[test]
fn seed_alias_chains_and_repeated_players_never_widen_a_local_edit() {
    for seed in 1u32..=12 {
        let count = if seed == 12 { 512 } else { seed as usize + 2 };
        let mut state = seed;
        let mut source = format!("let glass = {GLASS}; let twin = {GLASS}; let alias0 = glass;\n");
        for i in 1..=count {
            source.push_str(&format!("let alias{i} = alias{};\n", i - 1));
        }
        source.push_str(&format!(r#"let repeated = part "Echo" {{ @synth alias{count}; @automation ("cutoff", [(0, 800)]); 1/4 d4; }};
            score {{ timeline {{
                part "Lead" {{ @synth glass; @automation ("gain", [(0, 0.2)]); 1/4 f4; }};
                repeated;
        "#));
        let mut users = vec![0, 1];
        for i in 2..9 {
            state = state.wrapping_mul(1664525).wrapping_add(1013904223);
            let patch = if state & 1 == 0 {
                users.push(i);
                format!("alias{}", (state >> 8) as usize % count)
            } else {
                "twin".into()
            };
            source.push_str(&format!(
                r#"part "Player {i}" {{ @synth {patch}; 1/4 a4; }};"#
            ));
        }
        source.push_str("repeated; }; };");
        users.push(9);
        let view = inspect(&source, 1);
        assert_eq!(view["local"]["shared_tracks"], json!(users), "seed {seed}");
        assert_eq!(
            view["local"]["other_local_parameters"],
            json!(["cutoff", "gain"])
        );
        assert!(view["local"]["player"]["locked_reason"].is_string());
        let lead = inspect(&source, 0);
        let revision = lead["local"]["lanes"][0]["revision"].as_str().unwrap();
        let local =
            json!({"local":{"parameter":"gain","points":[{"time":"0","value":0.8}]}}).to_string();
        assert!(edit_json(&source, 1, revision, &local).is_err());
        let edited = edit_json(&source, 0, revision, &local).unwrap();
        assert_eq!(edited, source.replace("(0, 0.2)", "(0, 0.8)"));
        let mut patch = view.clone();
        patch["patch"]["release_ms"] = json!(32);
        let revised = apply(&source, 1, &patch).unwrap();
        let shared: BTreeSet<_> = users.iter().copied().collect();
        for (i, part) in score(&revised)
            .timeline
            .unwrap()
            .parts
            .into_iter()
            .enumerate()
        {
            let changed = part.context_changes.iter().any(|c| match &c.value {
                carmen_lang::core::MetadataValue::Spectra(p) => p.json()["release_ms"] == 32.0,
                _ => false,
            });
            assert_eq!(changed, shared.contains(&i), "seed {seed} track {i}");
        }
    }
}
