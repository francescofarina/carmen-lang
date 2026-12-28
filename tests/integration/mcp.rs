use serde_json::{json, Value};
use std::io::{BufRead, BufReader, Write};
use std::process::{Command, Stdio};

#[test]
fn local_mcp_validates_and_compares_the_first_piece_revision() {
    let original = include_str!("../../examples/countercurrent.carmen");
    let revised = original
        .replace(
            "let pulse",
            "let answer_revision = theme |> with_rhythm([1/16, 7/16, 1/16, 7/16]);\nlet pulse",
        )
        .replace(
            "answer; answer; answer; answer;",
            "answer_revision; answer_revision; answer; answer;",
        );
    for modern in [false, true] {
        let mut process = Command::new(env!("CARGO_BIN_EXE_carmen"))
            .arg("--mcp")
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .spawn()
            .unwrap();
        let mut input = process.stdin.take().unwrap();
        let mut output = BufReader::new(process.stdout.take().unwrap());
        let mut send = |id, method, mut params: Value| {
            if modern {
                params["_meta"] = json!({"io.modelcontextprotocol/protocolVersion":"2026-07-28"});
            }
            let request = json!({"jsonrpc":"2.0", "id":id, "method":method, "params":params});
            writeln!(input, "{request}").unwrap();
            let mut response = String::new();
            output.read_line(&mut response).unwrap();
            let response: Value = serde_json::from_str(&response).unwrap();
            assert_eq!(response["id"], id);
            response
        };
        if modern {
            let discovery = send(1, "server/discover", json!({}));
            assert_eq!(discovery["result"]["supportedVersions"][0], "2026-07-28");
        } else {
            let initialize = send(
                1,
                "initialize",
                json!({
                    "protocolVersion":"2025-11-25", "capabilities":{},
                    "clientInfo":{"name":"test", "version":"1"}
                }),
            );
            assert_eq!(initialize["result"]["protocolVersion"], "2025-11-25");
        }
        let tools = send(2, "tools/list", json!({}));
        assert_eq!(tools["result"]["tools"].as_array().unwrap().len(), 8);
        if modern {
            assert_eq!(tools["result"]["resultType"], "complete");
            assert_eq!(tools["result"]["cacheScope"], "public");
        }
        let help = send(
            3,
            "tools/call",
            json!({
                "name":"find_functions", "arguments":{"query":"with_rhythm"}
            }),
        );
        assert!(
            help["result"]["structuredContent"]["functions"][0]["signature"]
                .as_str()
                .unwrap()
                .starts_with("with_rhythm(")
        );
        let checked = send(
            4,
            "tools/call",
            json!({
                "name":"check_score", "arguments":{"source":revised}
            }),
        );
        assert_eq!(
            checked["result"]["structuredContent"]["tracks"],
            json!(["Flute", "Cello"])
        );
        let comparison = send(
            5,
            "tools/call",
            json!({
                "name":"compare_scores", "arguments":{"before":original, "after":revised}
            }),
        );
        let comparison = &comparison["result"]["structuredContent"];
        assert_eq!(comparison["status"], "comparable");
        let changes = comparison["changes"].as_array().unwrap();
        assert_eq!(changes.len(), 2);
        for (change, bar) in changes.iter().zip([5, 6]) {
            assert_eq!(change["bar"], bar);
            assert_eq!(change["part"], "Flute");
            assert_eq!(change["kinds"], json!(["rhythm"]));
        }
        let comparison_null_movement = send(
            8,
            "tools/call",
            json!({
                "name":"compare_scores", "arguments":{"before":original, "after":revised, "movement":null}
            }),
        );
        assert_eq!(
            comparison_null_movement["result"]["structuredContent"]["status"],
            "comparable"
        );
        let invalid = send(
            6,
            "tools/call",
            json!({
                "name":"check_score", "arguments":{"source":"unknown;"}
            }),
        );
        assert_eq!(invalid["result"]["isError"], true);
        let unknown = send(7, "tools/call", json!({"name":"write_file"}));
        assert_eq!(unknown["error"]["code"], -32602);
        drop(input);
        assert!(process.wait().unwrap().success());
    }
}

#[test]
fn mcp_exposes_eight_composition_and_theory_tools() {
    let temp = std::env::temp_dir().join(format!("carmen-mcp-ext-{}", std::process::id()));
    std::fs::create_dir_all(&temp).unwrap();
    let lib_file = temp.join("motif.carmen");
    let main_file = temp.join("score.carmen");
    std::fs::write(&lib_file, "let motif = 1/4 [c4, e4, g4, c5] mf;\n").unwrap();
    std::fs::write(
        &main_file,
        "include \"motif.carmen\";\nscore \"MCP Test\" {\n  @tempo 120;\n  @time_signature 4/4;\n  timeline {\n    part \"Flute\" { motif; };\n  };\n};\n",
    )
    .unwrap();

    let mut process = Command::new(env!("CARGO_BIN_EXE_carmen"))
        .arg("--mcp")
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .spawn()
        .unwrap();
    let mut input = std::io::BufWriter::new(process.stdin.take().unwrap());
    let mut output = std::io::BufReader::new(process.stdout.take().unwrap());
    let mut send = |id: u64, method: &str, params: Value| -> Value {
        use std::io::Write;
        writeln!(
            input,
            "{}",
            json!({"jsonrpc":"2.0", "id":id, "method":method, "params":params})
        )
        .unwrap();
        input.flush().unwrap();
        let mut line = String::new();
        std::io::BufRead::read_line(&mut output, &mut line).unwrap();
        serde_json::from_str(&line).unwrap()
    };

    let init = send(
        1,
        "initialize",
        json!({"protocolVersion":"2026-07-28", "capabilities":{}, "clientInfo":{"name":"test", "version":"1"}}),
    );
    assert!(init["error"].is_null());

    let catalog = send(
        2,
        "tools/call",
        json!({"name":"find_functions", "arguments":{"category":"Set Theory & Serial", "query":"forte"}}),
    );
    let funcs = catalog["result"]["structuredContent"]["functions"]
        .as_array()
        .unwrap();
    assert!(funcs.iter().any(|f| f["name"] == "forte_name"));

    let path_check = send(
        3,
        "tools/call",
        json!({"name":"check_score", "arguments":{"path":main_file.to_string_lossy()}}),
    );
    assert_eq!(path_check["result"]["structuredContent"]["valid"], true);
    assert_eq!(path_check["result"]["structuredContent"]["tempo"], 120);
    assert_eq!(path_check["result"]["structuredContent"]["seconds"], 2.0);
    assert_eq!(
        path_check["result"]["structuredContent"]["tracks"],
        json!(["Flute"])
    );

    let analysis = send(
        4,
        "tools/call",
        json!({"name":"analyze_score", "arguments":{"path":main_file.to_string_lossy()}}),
    );
    assert!(analysis["result"]["structuredContent"]["harmonicChanges"].is_array());
    assert!(analysis["result"]["structuredContent"]["romanNumerals"].is_array());

    let graph = send(
        5,
        "tools/call",
        json!({"name":"inspect_graph", "arguments":{"source":"let motif_a = [c4, e4];\nlet motif_b = transpose(motif_a, 5);\n"}}),
    );
    assert!(graph["result"]["structuredContent"]["nodes"].is_array());

    let rendered_mpe = send(
        6,
        "tools/call",
        json!({"name":"render_score", "arguments":{"path":main_file.to_string_lossy(), "format":"midi-mpe"}}),
    );
    assert_eq!(
        rendered_mpe["result"]["structuredContent"]["encoding"],
        "base64"
    );
    assert!(!rendered_mpe["result"]["structuredContent"]["content"]
        .as_str()
        .unwrap()
        .is_empty());

    let trial_src = "score \"Trial\" { timeline { part \"Violin\" { 1/4 [c4, d4, e4, f4]; }; }; };";
    let trial = send(
        7,
        "tools/call",
        json!({
            "name":"try_passage",
            "arguments":{"source":trial_src, "voice":"Violin", "first_bar":1, "last_bar":1, "expression":"transpose(phrase, 2)"}
        }),
    );
    assert_eq!(trial["result"]["structuredContent"]["valid"], true);
    assert!(trial["result"]["structuredContent"]["source"]
        .as_str()
        .unwrap()
        .contains("transform_passage"));
    assert_eq!(
        trial["result"]["structuredContent"]["comparison"]["status"],
        "comparable"
    );

    let suite = include_str!("../fixtures/score_fidelity/two_movements.carmen");
    let piano_trial = |movement: i32| {
        json!({"name":"try_passage", "arguments":{
            "source":suite, "voice":"Piano", "movement":movement, "first_bar":1, "last_bar":1,
            "expression":"transpose(phrase, 2)"
        }})
    };
    let trial = send(9, "tools/call", piano_trial(2));
    let comparison = &trial["result"]["structuredContent"]["comparison"];
    assert_eq!(comparison["status"], "comparable");
    assert_eq!(comparison["changes"][0]["kinds"], json!(["pitch"]));
    assert_eq!(comparison["changes"][0]["startWholeNotes"], "0/1");
    let invalid_trial = send(14, "tools/call", piano_trial(-1));
    assert_eq!(invalid_trial["result"]["isError"], true);

    for (id, source, written, seconds, bpm) in [
        (10, suite, "1/1", 2.333334, 120.0),
        (
            11,
            r#"score { @tempo 120; timeline { part "P" { 1/1 c4; @tempo 60; 1/2 d4 fermata; }; }; };"#,
            "3/2",
            5.5,
            120.0,
        ),
        (
            12,
            include_str!("../fixtures/workspace/gesture-study.carmen"),
            "2/1",
            10.0,
            96.0,
        ),
        (
            13,
            r#"score { @tempo 120; timeline { @tempo_ramp (0, 1/4, 60); part "P" { 1/2 c4; }; }; };"#,
            "1/2",
            1.634524,
            120.0,
        ),
        (
            15,
            r#"score { @tempo 84.5; timeline { part "P" { 1/1 c4; }; }; };"#,
            "1/1",
            2.840236,
            84.5,
        ),
    ] {
        let response = send(
            id,
            "tools/call",
            json!({"name":"check_score", "arguments":{"source":source}}),
        );
        let summary = &response["result"]["structuredContent"];
        assert_eq!(summary["wholeNotes"], written, "{response}");
        assert!((summary["seconds"].as_f64().unwrap() - seconds).abs() < 1e-6);
        assert!((summary["tempo"].as_f64().unwrap() - bpm).abs() < 1e-4);
    }

    let theory = send(
        8,
        "tools/call",
        json!({"name":"music_theory", "arguments":{"operation":"forte", "label":"4-Z15"}}),
    );
    assert!(theory["result"]["isError"].is_null());
    assert!(theory["result"]["structuredContent"]["display"]
        .as_str()
        .unwrap()
        .contains("4-Z15"));

    drop(input);
    assert!(process.wait().unwrap().success());
    std::fs::remove_dir_all(temp).unwrap();
}
