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
    for message in [
        request(1_i32, "initialize", json!({"capabilities": {}})),
        notify("initialized", json!({})),
        notify(
            "textDocument/didOpen",
            json!({"textDocument": {"uri":include_uri, "languageId":"carmen", "version":1, "text":"let shared_motif = c4;"}}),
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
    assert_eq!(responses.len(), 11);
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
