//! Local MCP transport for Carmen's function catalog and score engine.

use crate::analysis::{compare_movement_bars, ScoreAnalysis, ScoreChanges};
use crate::core::Score;
use crate::interpreter::builtins::search_functions;
use crate::interpreter::Value as CarmenValue;
use crate::performance::Performance;
use serde_json::{json, Value};
use std::io::{self, BufRead, Read, Write};

const MODERN: &str = "2026-07-28";
const LEGACY: [&str; 3] = ["2025-11-25", "2025-06-18", "2025-03-26"];
const VERSION_KEY: &str = "io.modelcontextprotocol/protocolVersion";
const MAX_MESSAGE: usize = 2 * 1024 * 1024;

pub(crate) fn run() -> io::Result<()> {
    let mut input = io::stdin().lock();
    let mut output = io::stdout().lock();
    let mut line = Vec::new();
    loop {
        line.clear();
        let length = (&mut input)
            .take(MAX_MESSAGE as u64 + 1)
            .read_until(b'\n', &mut line)?;
        if length == 0 {
            return Ok(());
        }
        if length > MAX_MESSAGE {
            return Err(io::Error::new(
                io::ErrorKind::InvalidData,
                "MCP message exceeds 2 MiB",
            ));
        }
        let response = match serde_json::from_slice::<Value>(&line) {
            Ok(message) => answer(&message),
            Err(_) => Some(error(&Value::Null, -32700, "Invalid JSON")),
        };
        if let Some(response) = response {
            writeln!(output, "{response}")?;
            output.flush()?;
        }
    }
}

fn error(id: &Value, code: i32, message: &str) -> Value {
    json!({"jsonrpc":"2.0", "id":id, "error":{"code":code, "message":message}})
}

fn answer(message: &Value) -> Option<Value> {
    let id = &message["id"];
    let method = message["method"]
        .as_str()
        .filter(|_| message["jsonrpc"] == "2.0");
    let Some(method) = method else {
        return Some(error(&Value::Null, -32600, "Invalid request"));
    };
    message.get("id")?;
    if !(id.is_string() || id.is_i64() || id.is_u64()) {
        return Some(error(&Value::Null, -32600, "Invalid request id"));
    }
    let params = &message["params"];
    let version = params["_meta"][VERSION_KEY].as_str();
    let server = json!({"name":"carmen", "title":"Carmen", "version": env!("CARGO_PKG_VERSION")});
    let capabilities = json!({"tools":{}});
    let versions = [MODERN, LEGACY[0], LEGACY[1], LEGACY[2]];
    if let Some(requested) = version.filter(|&requested| requested != MODERN) {
        return Some(json!({"jsonrpc":"2.0", "id":id, "error":{
            "code":-32022, "message":"Unsupported protocol version",
            "data":{"requested":requested, "supported":versions}
        }}));
    }
    let mut result = match method {
        "server/discover" => json!({"supportedVersions":versions, "capabilities":capabilities}),
        "initialize" => {
            let Some(requested) = params["protocolVersion"].as_str() else {
                return Some(error(id, -32602, "Expected a protocol version"));
            };
            let legacy = LEGACY
                .iter()
                .copied()
                .find(|&item| item == requested)
                .unwrap_or(LEGACY[0]);
            json!({"protocolVersion":legacy, "capabilities":capabilities, "serverInfo":server})
        }
        "ping" => json!({}),
        "tools/list" => json!({"tools": tools()}),
        "tools/call" => {
            let Some(name) = params["name"].as_str() else {
                return Some(error(id, -32602, "Expected a tool name"));
            };
            match call(name, &params["arguments"]) {
                Some(Ok(data)) => json!({
                    "content":[{"type":"text", "text":data.to_string()}],
                    "structuredContent":data
                }),
                Some(Err(message)) => {
                    json!({"isError":true, "content":[{"type":"text", "text":message}]})
                }
                None => return Some(error(id, -32602, "Unknown Carmen tool")),
            }
        }
        _ => return Some(error(id, -32601, "Method not found")),
    };
    if version == Some(MODERN) || method == "server/discover" {
        result["resultType"] = json!("complete");
        if matches!(method, "server/discover" | "tools/list") {
            result["ttlMs"] = json!(300_000);
            result["cacheScope"] = json!("public");
        }
        result["_meta"] = json!({
            (VERSION_KEY):MODERN,
            "io.modelcontextprotocol/serverInfo":server,
            "io.modelcontextprotocol/serverCapabilities":capabilities
        });
    }
    Some(json!({"jsonrpc":"2.0", "id":id, "result":result}))
}

fn tools() -> [Value; 3] {
    let tool = |name, description, properties, required: &[&str]| {
        json!({
            "name":name, "description":description,
            "inputSchema":{"type":"object", "properties":properties, "required":required},
            "annotations":{"readOnlyHint":true, "openWorldHint":false}
        })
    };
    [
        tool("find_functions", "Search Carmen functions by name or musical purpose.",
            json!({"query":{"type":"string"}}), &["query"]),
        tool("check_score", "Evaluate standalone Carmen source and check whether its score can play.",
            json!({"source":{"type":"string"}}), &["source"]),
        tool("compare_scores", "Compare written changes by bar and voice. Supply the movement name for multi-movement scores.",
            json!({"before":{"type":"string"}, "after":{"type":"string"}, "movement":{"type":"string"}}),
            &["before", "after"]),
    ]
}

fn score(source: &str) -> Result<Score, String> {
    match crate::run(source).map_err(|error| error.to_string())? {
        CarmenValue::Score(score) => Ok(score),
        value => Err(format!(
            "Expected standalone Carmen source that evaluates to a score, got {}",
            value.type_name()
        )),
    }
}

fn call(name: &str, args: &Value) -> Option<Result<Value, String>> {
    let argument = |key: &str| {
        args[key]
            .as_str()
            .ok_or_else(|| format!("Expected a string argument named '{key}'"))
    };
    Some(match name {
        "find_functions" => argument("query").map(|query| json!({"functions": search_functions(query)
            .iter().map(|help| json!({"signature":help.signature(), "summary":help.summary})).collect::<Vec<_>>()})),
        "check_score" => (|| {
            let score = score(argument("source")?)?;
            let (performance, movements) = Performance::from_score_with_movements(&score)
                .map_err(|error| error.to_string())?;
            Ok(json!({
                "valid":true, "wholeNotes":performance.length.to_string(),
                "movements":movements.iter().map(|movement| &movement.name).collect::<Vec<_>>(),
                "tracks":performance.tracks.iter().map(|track| &track.name).collect::<Vec<_>>(),
            }))
        })(),
        "compare_scores" => (|| compare(
            &score(argument("before")?).map_err(|error| format!("Before: {error}"))?,
            &score(argument("after")?).map_err(|error| format!("After: {error}"))?,
            args.get("movement")
                .filter(|value| !value.is_null())
                .map(|_| argument("movement"))
                .transpose()?,
        ))(),
        _ => return None,
    })
}

fn compare(before: &Score, after: &Score, movement: Option<&str>) -> Result<Value, String> {
    let result = if let Some(movement) = movement {
        compare_movement_bars(before, after, movement)
    } else {
        ScoreAnalysis::from_score(before)
            .and_then(|before| before.changed_bars(&ScoreAnalysis::from_score(after)?))
    }
    .map_err(|error| error.to_string())?;
    Ok(match result {
        ScoreChanges::Bars(bars) => {
            json!({"status":"comparable", "changes":bars.into_iter().map(|bar| json!({
            "bar":bar.bar, "part":bar.voice.name, "partNumber":bar.voice.part + 1,
            "staff":bar.voice.staff, "voice":bar.voice.voice + 1,
            "startWholeNotes":bar.range.start.to_string(), "endWholeNotes":bar.range.end.to_string(),
            "kinds":bar.kinds.into_iter().map(|kind| kind.label()).collect::<Vec<_>>()
        })).collect::<Vec<_>>() })
        }
        ScoreChanges::StructureMismatch => json!({"status":"structure_mismatch"}),
        ScoreChanges::MeterMismatch(at) => {
            json!({"status":"meter_mismatch", "atWholeNotes":at.to_string()})
        }
    })
}
