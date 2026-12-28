use carmen_lang::editor::{source_completions, source_hover};
use lsp_server::{Message, Notification, Request};
use serde_json::{json, Value};
use std::fs;
use std::io::Cursor;
use std::process::{Command, Stdio};

#[test]
fn draft_completion_resolves_loop_scopes_and_hover_respects_shadowing() {
    let candidates = |text: &str| {
        let cursor = text.find('§').unwrap();
        source_completions(&text.replace('§', ""), cursor, [])
            .unwrap()
            .1
    };
    assert_eq!(
        candidates("def make(pool) { for (loop_pitch in choose(pool, 7)) { loop_pi§"),
        ["loop_pitch"],
    );
    assert_eq!(
        candidates("for (loop_pitch in [c4]) 1/4 loop_pi§;"),
        ["loop_pitch"],
    );
    assert!(candidates("for (loop_pitch in loop_pi§) { c4; };").is_empty());
    assert!(candidates("for (loop_pitch in [c4]) { c4; }; loop_pi§").is_empty());
    assert!(candidates("if (true) for (loop_pitch in [c4]) c4 else loop_pi§;").is_empty());
    assert!(candidates("future_pi§; let future_pitch = c4;").is_empty());

    let text = r#"let title = "🎹"; c4 |> T(2);"#;
    let (_, help) = source_hover(text, text.find("T(").unwrap(), []).unwrap();
    assert_eq!(help.signature(), "T(object, semitones)");
    for text in ["// length(", r#""length(1)""#, "let length = 5; length;"] {
        assert!(source_hover(text, text.rfind("length").unwrap(), []).is_none());
    }
    assert!(source_hover("length(0);", 0, ["length".into()]).is_none());
}

fn base64_decode(input: &str) -> Vec<u8> {
    let val = |b: u8| match b {
        b'A'..=b'Z' => Some(b - b'A'),
        b'a'..=b'z' => Some(b - b'a' + 26),
        b'0'..=b'9' => Some(b - b'0' + 52),
        b'+' => Some(62),
        b'/' => Some(63),
        _ => None,
    };
    let mut out = Vec::with_capacity(input.len() * 3 / 4);
    for chunk in input.as_bytes().chunks(4) {
        let a = val(chunk[0]).unwrap();
        let b = val(chunk[1]).unwrap();
        out.push((a << 2) | (b >> 4));
        if chunk[2] != b'=' {
            let c = val(chunk[2]).unwrap();
            out.push((b << 4) | (c >> 2));
            if chunk[3] != b'=' {
                let d = val(chunk[3]).unwrap();
                out.push((c << 6) | d);
            }
        }
    }
    out
}

#[test]
fn stdio_lsp_completes_open_drafts_and_reports_utf16_diagnostics() {
    let temp = std::env::temp_dir().join(format!("carmen-lsp-{}", std::process::id()));
    fs::create_dir_all(&temp).unwrap();
    let entry = temp.join("Test Score.carmen");
    let included = temp.join("Motif.carmen");
    fs::write(&entry, "").unwrap();
    fs::write(&included, "let old_material = c4;").unwrap();
    let uri = format!("file://{}/Test%20Score.carmen", temp.display());
    let include_uri = format!("file://{}", included.display());
    let source = "include \"Motif.carmen\";\r\nlet title = \"🎹\"; let theme = range(0, 4);\r\n\
                  for (loop_pitch in [c4]) { loop_pi; };\r\nshared_mo;";
    let changed = "let title = \"🎹\"; let ?;";
    let partial = "include \"Motif.carmen\";\nlet solo = theme;\ninclude \"Missing.carmen\";\ndef echo(theme) { theme; };";

    let mut process = Command::new(env!("CARGO_BIN_EXE_carmen"))
        .arg("--lsp")
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .spawn()
        .unwrap();
    let mut stdin = process.stdin.take().unwrap();
    let request = |id: i32, method: &str, params: Value| {
        Message::from(Request::new(id.into(), method.into(), params))
    };
    let notify = |method: &str, params| Message::from(Notification::new(method.into(), params));
    let at = |line, character| json!({"textDocument": {"uri": uri}, "position": {"line": line, "character": character}});
    let theme_references = |id, include| {
        let mut params = at(1, 12);
        params["context"] = json!({"includeDeclaration":include});
        request(id, "textDocument/references", params)
    };
    for message in [
        request(1_i32, "initialize", json!({"capabilities": {}})),
        notify("initialized", json!({})),
        notify(
            "textDocument/didOpen",
            json!({"textDocument": {"uri":include_uri, "languageId":"carmen", "version":1, "text":"let shared_motif = c4;\nlet theme = c4;"}}),
        ),
        notify(
            "textDocument/didOpen",
            json!({"textDocument": {"uri":uri, "languageId":"carmen", "version":1, "text":source}}),
        ),
        request(2, "textDocument/hover", at(1, 31)),
        request(11, "textDocument/signatureHelp", at(1, 39)),
        request(3, "textDocument/completion", at(2, 34)),
        request(4, "textDocument/completion", at(3, 9)),
        request(
            6,
            "textDocument/semanticTokens/full",
            json!({"textDocument": {"uri": uri}}),
        ),
        request(7, "textDocument/completion", at(3, 999)),
        notify(
            "textDocument/didChange",
            json!({"textDocument":{"uri":uri,"version":2},"contentChanges":[{"text":changed}]}),
        ),
        notify(
            "textDocument/didChange",
            json!({"textDocument":{"uri":uri,"version":3},"contentChanges":[{"text":"include \"Motif.carmen\";"}]}),
        ),
        request(
            8,
            "workspace/executeCommand",
            json!({"command":"carmen.evaluate","arguments":[uri,"shared_motif |> transpose(2)"]}),
        ),
        request(
            9,
            "workspace/executeCommand",
            json!({"command":"carmen.audition","arguments":[uri,"1/4 shared_motif"]}),
        ),
        notify(
            "textDocument/didChange",
            json!({"textDocument":{"uri":uri,"version":4},"contentChanges":[{"text":"include \"Motif.carmen\";\nscore { timeline { part \"Lead\" { 1/4 shared_motif; }; }; };"}]}),
        ),
        request(
            10,
            "workspace/executeCommand",
            json!({"command":"carmen.tryPassage","arguments":[uri,{"voice":"Lead","movement":1,"first":1,"last":1,"expression":"phrase |> transpose(7)"}]}),
        ),
        notify(
            "textDocument/didChange",
            json!({"textDocument":{"uri":uri,"version":5},"contentChanges":[{"text":partial}]}),
        ),
        request(12, "textDocument/definition", at(1, 12)),
        theme_references(13, false),
        theme_references(14, true),
        notify("textDocument/didClose", json!({"textDocument":{"uri":uri}})),
        request(5, "shutdown", Value::Null),
        notify("exit", Value::Null),
    ] {
        message.write(&mut stdin).unwrap();
    }
    drop(stdin);
    let output = process.wait_with_output().unwrap();
    fs::remove_dir_all(temp).unwrap();
    assert!(
        output.status.success(),
        "Language server failed: {:?}",
        output.status
    );

    let mut stdout = Cursor::new(output.stdout);
    let mut responses = Vec::new();
    let mut diagnostics = Vec::new();
    while let Some(message) = Message::read(&mut stdout).unwrap() {
        match message {
            Message::Response(response) => {
                assert!(response.error.is_none(), "{response:?}");
                responses.push(response.result.unwrap_or(Value::Null));
            }
            Message::Notification(notification) if notification.params["uri"] == uri => {
                diagnostics.push(notification.params);
            }
            _ => {}
        }
    }
    assert_eq!(responses.len(), 14);
    let definition = &responses[10];
    assert_eq!(definition["uri"], include_uri);
    assert_eq!(
        definition["range"]["start"],
        json!({"line":1,"character":4})
    );
    let usage = json!({"uri":uri, "range":{"start":{"line":1,"character":11},"end":{"line":1,"character":16}}});
    assert_eq!(responses[11], json!([usage]));
    assert_eq!(responses[12], json!([definition, usage]));
    let missing = diagnostics
        .iter()
        .find(|params| params["version"] == 5)
        .unwrap();
    assert_eq!(missing["diagnostics"][0]["range"]["start"]["line"], 2);
    assert!(missing["diagnostics"][0]["message"]
        .as_str()
        .unwrap()
        .contains("Missing.carmen"));
    let trial = &responses[9];
    assert_eq!(trial["version"], 4);
    assert_ne!(trial["before"], trial["after"]);
    assert!(trial["source"]
        .as_str()
        .unwrap()
        .contains(r#"transform_passage(score"#));

    let audition = &responses[8];
    assert_eq!(audition["truncated"], false);
    let wav = base64_decode(audition["wav"].as_str().unwrap());
    let mut wav = hound::WavReader::new(Cursor::new(wav)).unwrap();
    assert_eq!(wav.duration(), wav.spec().sample_rate / 2);
    let samples = wav
        .samples::<i16>()
        .map(|sample| sample.unwrap())
        .collect::<Vec<_>>();
    let crossings = samples
        .windows(2)
        .filter(|samples| samples[0] < 0 && samples[1] >= 0)
        .count();
    assert!(
        (128..=131).contains(&crossings),
        "Expected unsaved C4, measured {crossings} cycles"
    );
    assert_eq!(responses[0]["capabilities"]["positionEncoding"], "utf-16");
    assert_eq!(
        responses[0]["capabilities"]["completionProvider"]["triggerCharacters"],
        json!(["@", "|", "("])
    );
    assert_eq!(
        responses[0]["capabilities"]["signatureHelpProvider"]["triggerCharacters"],
        json!(["(", ","])
    );
    assert!(responses[1]["contents"]["value"]
        .as_str()
        .unwrap()
        .starts_with("range(start, end)"));
    assert_eq!(responses[1]["range"]["start"]["character"], 30);
    assert_eq!(responses[2]["signatures"][0]["label"], "range(start, end)");
    assert_eq!(responses[2]["activeParameter"], 1);
    assert_eq!(responses[3][0]["label"], "loop_pitch");
    assert_eq!(responses[4][0]["label"], "shared_motif");
    assert_eq!(
        responses[4][0]["textEdit"]["range"]["start"]["character"],
        0
    );
    let semantic = &responses[0]["capabilities"]["semanticTokensProvider"]["legend"]["tokenTypes"];
    let mut tokens = Vec::new();
    let (data, remainder) = responses[5]["data"].as_array().unwrap().as_chunks::<5>();
    assert!(remainder.is_empty());
    let (mut line, mut column) = (0, 0);
    for chunk in data {
        let field = |index: usize| chunk[index].as_u64().unwrap() as usize;
        column = if field(0) == 0 {
            column + field(1)
        } else {
            field(1)
        };
        line += field(0);
        tokens.push((line, column, field(2), semantic[field(3)].as_str().unwrap()));
    }
    assert!(tokens.contains(&(1, 12, 4, "string")));
    assert!(tokens.contains(&(1, 30, 5, "function")));
    assert!(tokens.iter().any(|token| token.3 == "enumMember"));
    assert!(responses[6].is_null());
    assert_eq!(responses[7], "d4");
    let invalid = diagnostics
        .iter()
        .find(|params| params["version"] == 2)
        .unwrap();
    assert_eq!(invalid["diagnostics"][0]["range"]["start"]["character"], 22);
    assert_eq!(diagnostics.last().unwrap()["diagnostics"], json!([]));
}

#[test]
fn lsp_provides_definition_references_symbols_formatting_actions_and_inlay_hints() {
    use lsp_server::{Message, Notification, Request};
    use std::io::Cursor;

    let temp = std::env::temp_dir().join(format!("carmen-lsp-ide-{}", std::process::id()));
    std::fs::create_dir_all(&temp).unwrap();
    let inc_path = temp.join("defs.carmen");
    let main_path = temp.join("main.carmen");
    std::fs::write(&inc_path, "let shared_theme = 1/4 [c4, e4, g4];\n").unwrap();
    let main_text = concat!(
        "include \"defs.carmen\";\n",
        "control gain(2, 1, 4);\n",
        "def lift(phrase) { transpose(phrase, gain); };\n",
        "let local_pcs = {c4, e4, g4};\n",
        "let phrase_a = 1/4 [c4, e4];\n",
        "score \"LSP IDE\" {\n",
        "  timeline {\n",
        "    part \"Flute\" {\n",
        "      @rehearsal \"A\";\n",
        "      lift(shared_theme);\n",
        "    };\n",
        "  };\n",
        "};\n",
        "let theme = c4;\n",
        "def octave(theme) { transpose(theme, 12); };\n",
        "def echo(shared_theme) { shared_theme; };\n",
        "let label = \"🎹\"; octave(theme);\n",
    );
    std::fs::write(&main_path, main_text).unwrap();
    let main_uri = format!("file://{}", main_path.display());

    let mut process = Command::new(env!("CARGO_BIN_EXE_carmen"))
        .arg("--lsp")
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .spawn()
        .unwrap();
    let mut stdin = process.stdin.take().unwrap();

    for msg in [
        Message::Request(Request::new(
            1.into(),
            "initialize".into(),
            json!({"capabilities":{}}),
        )),
        Message::Notification(Notification::new("initialized".into(), json!({}))),
        Message::Notification(Notification::new(
            "textDocument/didOpen".into(),
            json!({"textDocument":{"uri":main_uri, "languageId":"carmen", "version":1, "text":main_text}}),
        )),
        // 2: definition on include path
        Message::Request(Request::new(
            2.into(),
            "textDocument/definition".into(),
            json!({"textDocument":{"uri":main_uri}, "position":{"line":0, "character":11}}),
        )),
        // 3: definition on included symbol `shared_theme` (line 9, col 13)
        Message::Request(Request::new(
            3.into(),
            "textDocument/definition".into(),
            json!({"textDocument":{"uri":main_uri}, "position":{"line":9, "character":13}}),
        )),
        // 4: references on `lift`
        Message::Request(Request::new(
            4.into(),
            "textDocument/references".into(),
            json!({"textDocument":{"uri":main_uri}, "position":{"line":9, "character":7}, "context":{"includeDeclaration":true}}),
        )),
        // 5: documentSymbol
        Message::Request(Request::new(
            5.into(),
            "textDocument/documentSymbol".into(),
            json!({"textDocument":{"uri":main_uri}}),
        )),
        // 6: formatting (should reindent 2-space lines to 4-space)
        Message::Request(Request::new(
            6.into(),
            "textDocument/formatting".into(),
            json!({"textDocument":{"uri":main_uri}, "options":{"tabSize":4, "insertSpaces":true}}),
        )),
        // 7: codeAction on `shared_theme`
        Message::Request(Request::new(
            7.into(),
            "textDocument/codeAction".into(),
            json!({
                "textDocument":{"uri":main_uri},
                "range":{"start":{"line":9, "character":11}, "end":{"line":9, "character":23}},
                "context":{"diagnostics":[]}
            }),
        )),
        // 8: inlayHint across whole file
        Message::Request(Request::new(
            8.into(),
            "textDocument/inlayHint".into(),
            json!({
                "textDocument":{"uri":main_uri},
                "range":{"start":{"line":0, "character":0}, "end":{"line":13, "character":0}}
            }),
        )),
        Message::Request(Request::new(
            10.into(),
            "textDocument/definition".into(),
            json!({"textDocument":{"uri":main_uri}, "position":{"line":14, "character":31}}),
        )),
        Message::Request(Request::new(
            11.into(),
            "textDocument/references".into(),
            json!({"textDocument":{"uri":main_uri}, "position":{"line":13, "character":6}, "context":{"includeDeclaration":false}}),
        )),
        Message::Request(Request::new(
            12.into(),
            "textDocument/references".into(),
            json!({"textDocument":{"uri":main_uri}, "position":{"line":14, "character":11}, "context":{"includeDeclaration":true}}),
        )),
        Message::Request(Request::new(
            13.into(),
            "textDocument/references".into(),
            json!({"textDocument":{"uri":main_uri}, "position":{"line":9, "character":13}, "context":{"includeDeclaration":false}}),
        )),
        Message::Request(Request::new(
            14.into(),
            "textDocument/references".into(),
            json!({"textDocument":{"uri":main_uri}, "position":{"line":9, "character":13}, "context":{"includeDeclaration":true}}),
        )),
        Message::Request(Request::new(9.into(), "shutdown".into(), Value::Null)),
        Message::Notification(Notification::new("exit".into(), Value::Null)),
    ] {
        msg.write(&mut stdin).unwrap();
    }
    drop(stdin);
    let output = process.wait_with_output().unwrap();
    fs::remove_dir_all(temp).unwrap();
    assert!(output.status.success());

    let mut stdout = Cursor::new(output.stdout);
    let mut by_id: std::collections::HashMap<i32, Value> = std::collections::HashMap::new();
    while let Some(msg) = Message::read(&mut stdout).unwrap() {
        if let Message::Response(resp) = msg {
            assert!(resp.error.is_none(), "{resp:?}");
            let id: i32 = resp.id.to_string().parse().unwrap();
            by_id.insert(id, resp.result.unwrap_or(Value::Null));
        }
    }

    let caps = &by_id[&1]["capabilities"];
    assert_eq!(caps["definitionProvider"], true);
    assert_eq!(caps["referencesProvider"], true);
    assert_eq!(caps["documentSymbolProvider"], true);
    assert_eq!(caps["documentFormattingProvider"], true);
    assert_eq!(caps["codeActionProvider"], true);
    assert_eq!(caps["inlayHintProvider"], true);

    assert!(by_id[&2]["uri"].as_str().unwrap().ends_with("defs.carmen"));
    assert!(by_id[&3]["uri"].as_str().unwrap().ends_with("defs.carmen"));
    assert_eq!(by_id[&3]["range"]["start"]["character"], 4);

    assert_eq!(by_id[&4].as_array().unwrap().len(), 2);
    assert_eq!(
        by_id[&10]["range"]["start"],
        json!({"line":14,"character":11})
    );
    let starts = |id| {
        by_id[&id]
            .as_array()
            .unwrap()
            .iter()
            .map(|loc| loc["range"]["start"].clone())
            .collect::<Vec<_>>()
    };
    assert_eq!(starts(11), [json!({"line":16,"character":25})]);
    assert_eq!(
        starts(12),
        [
            json!({"line":14,"character":11}),
            json!({"line":14,"character":30})
        ]
    );
    assert_eq!(starts(13), [json!({"line":9,"character":11})]);
    assert_eq!(starts(14).len(), 2);
    assert!(by_id[&14].as_array().unwrap().contains(&by_id[&3]));

    let symbols = by_id[&5].as_array().unwrap();
    assert!(symbols.iter().any(|s| s["name"] == "score \"LSP IDE\""));
    assert!(symbols.iter().any(|s| s["name"] == "lift"));

    let edits = by_id[&6].as_array().unwrap();
    assert_eq!(edits.len(), 1);
    assert!(edits[0]["newText"]
        .as_str()
        .unwrap()
        .contains("    timeline {"));

    let actions = by_id[&7].as_array().unwrap();
    assert!(actions
        .iter()
        .any(|a| a["title"] == "Wrap with transpose(..., 2)"));
    assert!(actions.iter().any(|a| a["title"] == "Format score"));

    let hints = by_id[&8].as_array().unwrap();
    assert!(hints.iter().any(|h| h["label"] == ": 3-11"));
    assert!(hints.iter().any(|h| h["label"] == ": 2 beats"));
}
