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
        assert_eq!(tools["result"]["tools"].as_array().unwrap().len(), 3);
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
