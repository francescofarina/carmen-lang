//! Portable module descriptions and off-thread validation. Ports and controls
//! in the editor are derived from exactly the same specifications as the DSP.

use crate::interpreter::Value;
use serde_json::{json, Value as Json};

pub(crate) const MAX_MODULES: usize = 24;
const MAX_CONNECTIONS: usize = 48;
const MAX_MACROS: usize = 8;
const MAX_TARGETS: usize = 8;
const MAX_DELAYS: usize = 2;

#[derive(Clone, Copy, Debug, PartialEq)]
pub(crate) struct Param {
    pub id: &'static str,
    label: &'static str,
    pub(super) unit: &'static str,
    pub min: f64,
    pub max: f64,
    default: f64,
}

const fn param(
    id: &'static str,
    label: &'static str,
    unit: &'static str,
    min: f64,
    max: f64,
    default: f64,
) -> Param {
    Param {
        id,
        label,
        unit,
        min,
        max,
        default,
    }
}

#[derive(Debug, PartialEq)]
pub(crate) struct Spec {
    pub kind: &'static str,
    label: &'static str,
    pub audio: &'static [&'static str],
    output: &'static str,
    pub params: &'static [Param],
}

const fn spec(
    kind: &'static str,
    label: &'static str,
    audio: &'static [&'static str],
    output: &'static str,
    params: &'static [Param],
) -> Spec {
    Spec {
        kind,
        label,
        audio,
        output,
        params,
    }
}

const LEVEL: Param = param("level", "Level", "", 0.0, 1.0, 1.0);
const MIX: Param = param("mix", "Wet mix", "", 0.0, 1.0, 0.35);
const POSITION: Param = param("position", "Table scan", "", 0.0, 1.0, 0.5);
const DAMPING: Param = param("damping", "Damping", "", 0.0, 1.0, 0.35);
const PITCH: Param = param("pitch", "Pitch", "st", -48.0, 48.0, 0.0);
const DETUNE: Param = param("detune", "Detune", "ct", -100.0, 100.0, 0.0);
const OSC: &[Param] = &[PITCH, DETUNE, LEVEL];
const DRIVE: &[Param] = &[param("drive", "Drive", "×", 1.0, 20.0, 3.0), MIX];
const SPECS: &[Spec] = &[
    spec("spectra", "Spectra", &[], "audio", &[LEVEL]),
    spec("sine", "Sine", &["fm"], "audio", OSC),
    spec("saw", "Saw", &["fm"], "audio", OSC),
    spec("square", "Square", &["fm"], "audio", OSC),
    spec("triangle", "Triangle", &["fm"], "audio", OSC),
    spec("noise", "Noise", &[], "audio", &[LEVEL]),
    spec(
        "wavetable",
        "Wavetable",
        &["fm"],
        "audio",
        &[PITCH, DETUNE, LEVEL, POSITION],
    ),
    spec(
        "granular",
        "Grains",
        &[],
        "audio",
        &[
            PITCH,
            DETUNE,
            LEVEL,
            param("size", "Grain length", "ms", 10.0, 100.0, 75.0),
            param("density", "Density", "grains/s", 2.0, 60.0, 32.0),
            param("spread", "Spread", "ct", 0.0, 100.0, 15.0),
            POSITION,
        ],
    ),
    spec(
        "pluck",
        "Plucked string",
        &[],
        "audio",
        &[
            PITCH,
            DETUNE,
            LEVEL,
            param("decay", "Decay", "s", 0.1, 8.0, 3.0),
            DAMPING,
        ],
    ),
    spec(
        "lfo",
        "LFO",
        &[],
        "control",
        &[param("rate", "Rate", "Hz", 0.1, 30.0, 2.0)],
    ),
    spec(
        "adsr",
        "Envelope",
        &[],
        "control",
        &[
            param("attack", "Attack", "ms", 0.0, 4000.0, 50.0),
            param("decay", "Decay", "ms", 0.0, 4000.0, 300.0),
            param("sustain", "Sustain", "", 0.0, 1.0, 0.5),
            param("release", "Release", "ms", 0.0, 4000.0, 80.0),
        ],
    ),
    spec(
        "alternate",
        "Alternate",
        &[],
        "control",
        &[param("depth", "Contrast", "", 0.0, 1.0, 1.0)],
    ),
    spec(
        "mix",
        "Mixer",
        &["a", "b"],
        "audio",
        &[param("balance", "Balance", "", 0.0, 1.0, 0.5)],
    ),
    spec(
        "gain",
        "Gain",
        &["in"],
        "audio",
        &[param("level", "Level", "×", 0.0, 2.0, 1.0)],
    ),
    spec(
        "filter",
        "Low-pass",
        &["in"],
        "audio",
        &[
            param("cutoff", "Cutoff", "Hz", 20.0, 20000.0, 2000.0),
            param("resonance", "Resonance", "", 0.0, 1.0, 0.2),
        ],
    ),
    spec("drive", "Distortion", &["in"], "audio", DRIVE),
    spec(
        "drive4x",
        "Distortion 4× (final insert)",
        &["in"],
        "audio",
        DRIVE,
    ),
    spec(
        "delay",
        "Delay",
        &["in"],
        "audio",
        &[
            param("time", "Time", "ms", 1.0, 500.0, 140.0),
            param("feedback", "Feedback", "", 0.0, 0.9, 0.35),
            MIX,
        ],
    ),
    spec(
        "chorus",
        "Chorus",
        &["in"],
        "audio",
        &[
            param("rate", "Rate", "Hz", 0.05, 5.0, 0.55),
            param("depth", "Depth", "ms", 0.0, 10.0, 3.0),
            MIX,
        ],
    ),
    spec(
        "reverb",
        "Reverb",
        &["in"],
        "audio",
        &[param("room", "Room", "", 0.0, 1.0, 0.68), DAMPING, MIX],
    ),
    spec(
        "convolution",
        "Convolution",
        &["in"],
        "audio",
        &[param("color", "Wood to metal", "", 0.0, 1.0, 0.3), MIX],
    ),
    spec(
        "output",
        "Output",
        &["in"],
        "",
        &[LEVEL, param("pan", "Pan", "", -1.0, 1.0, 0.0)],
    ),
];

pub fn module_catalog_json() -> String {
    let modules: Vec<_> = SPECS.iter().map(|spec| {
        let inputs: Vec<_> = spec.audio.iter().map(|port| json!({"id":port,"type":"audio"}))
            .chain(spec.params.iter().map(|p| json!({"id":p.id,"type":"control"}))).collect();
        let outputs: Vec<_> = (!spec.output.is_empty()).then(|| json!({"id":"out","type":spec.output})).into_iter().collect();
        let parameters: Vec<_> = spec.params.iter().map(|p| json!({
            "id":p.id,"label":p.label,"unit":p.unit,"minimum":p.min,"maximum":p.max,"value":p.default
        })).collect();
        json!({"kind":spec.kind,"label":spec.label,"inputs":inputs,"outputs":outputs,"parameters":parameters})
    }).collect();
    let starter = json!({
        "modules":[
            {"id":"body","kind":"spectra","x":20,"y":20,"params":{"level":1}},
            {"id":"air","kind":"saw","x":20,"y":200,"params":{"pitch":0,"detune":7,"level":0.3}},
            {"id":"blend","kind":"mix","x":260,"y":40,"params":{"balance":0.35}},
            {"id":"sweep","kind":"lfo","x":260,"y":220,"params":{"rate":2}},
            {"id":"tone","kind":"filter","x":500,"y":40,"params":{"cutoff":2000,"resonance":0.2}},
            {"id":"main","kind":"output","x":740,"y":40,"params":{"level":0.85,"pan":0}}
        ],
        "connections":[
            {"id":"c1","from":"body.out","to":"blend.a","amount":1},
            {"id":"c2","from":"air.out","to":"blend.b","amount":1},
            {"id":"c3","from":"blend.out","to":"tone.in","amount":1},
            {"id":"c4","from":"sweep.out","to":"tone.cutoff","amount":0.2},
            {"id":"c5","from":"tone.out","to":"main.in","amount":1}
        ],
        "macros":[{"id":"bright","label":"Brightness","value":0.5,
            "targets":[{"parameter":"tone.cutoff","amount":0.4}]}]
    });
    json!({"modules":modules,"starter":starter,"max_modules":MAX_MODULES,"max_connections":MAX_CONNECTIONS,
        "max_macros":MAX_MACROS,"max_targets":MAX_TARGETS,"max_delays":MAX_DELAYS}).to_string()
}

#[derive(Clone, Debug, PartialEq)]
pub(crate) struct Module {
    pub id: String,
    pub spec: &'static Spec,
    x: f64,
    y: f64,
    pub first: usize,
}

#[derive(Clone, Debug, PartialEq)]
pub(crate) struct Knob {
    pub id: String,
    pub param: Param,
    pub value: f64,
}

#[derive(Clone, Debug, PartialEq)]
pub(crate) struct Connection {
    id: String,
    pub from: usize,
    pub to: usize,
    pub port: String,
    pub amount: f64,
}

#[derive(Clone, Debug, PartialEq)]
pub(crate) struct Macro {
    id: String,
    pub(super) label: String,
    pub index: usize,
    pub targets: Vec<(usize, f64)>,
}

#[derive(Clone, Debug, PartialEq)]
pub(crate) struct Graph {
    pub modules: Vec<Module>,
    pub connections: Vec<Connection>,
    pub macros: Vec<Macro>,
    pub knobs: Vec<Knob>,
    pub order: Vec<usize>,
}

fn items<'a>(json: &'a Json, key: &str, max: usize) -> Result<&'a [Json], String> {
    json[key]
        .as_array()
        .filter(|list| list.len() <= max)
        .map(Vec::as_slice)
        .ok_or_else(|| format!("Use a list of at most {max} {key}"))
}

fn text<'a>(object: &'a Json, key: &str) -> Result<&'a str, String> {
    object[key]
        .as_str()
        .ok_or_else(|| format!("Missing graph field '{key}'"))
}

fn number(v: &Json, name: &str, min: f64, max: f64) -> Result<f64, String> {
    v.as_f64()
        .filter(|n| (min..=max).contains(n))
        .ok_or_else(|| format!("Set {name} between {min} and {max}"))
}

fn unique_id(item: &Json, used: &mut Vec<String>) -> Result<String, String> {
    let id = text(item, "id")?;
    if !(1..=48).contains(&id.len())
        || !id
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || matches!(b, b'_' | b'-'))
        || id == "macro"
        || used.iter().any(|s| s == id)
    {
        return Err(format!(
            "Use a unique graph ID (1–48 letters, digits, _ or -), not '{id}'"
        ));
    }
    used.push(id.to_string());
    Ok(id.to_string())
}

impl Graph {
    pub fn from_json(data: &Json) -> Result<Self, String> {
        let mut ids = Vec::new();
        let mut modules = Vec::new();
        let mut knobs = Vec::new();
        for raw in items(data, "modules", MAX_MODULES)? {
            let id = unique_id(raw, &mut ids)?;
            let kind = text(raw, "kind")?;
            let spec = SPECS
                .iter()
                .find(|s| s.kind == kind)
                .ok_or_else(|| format!("Unknown module '{kind}'"))?;
            let x = number(&raw["x"], "x", 0.0, 8192.0)?;
            let y = number(&raw["y"], "y", 0.0, 8192.0)?;
            let params = raw["params"]
                .as_object()
                .ok_or("Expected a params object")?;
            if let Some(key) = params
                .keys()
                .find(|key| !spec.params.iter().any(|p| p.id == key.as_str()))
            {
                return Err(format!("Unknown parameter {id}.{key}"));
            }
            let first = knobs.len();
            for &param in spec.params {
                let key = format!("{id}.{}", param.id);
                let value = match params.get(param.id) {
                    Some(v) => number(v, &key, param.min, param.max)?,
                    None => param.default,
                };
                knobs.push(Knob {
                    id: key,
                    param,
                    value,
                });
            }
            modules.push(Module {
                id,
                spec,
                x,
                y,
                first,
            });
        }
        if modules.iter().filter(|m| m.spec.kind == "delay").count() > MAX_DELAYS {
            return Err(format!("Use at most {MAX_DELAYS} delays per patch"));
        }
        if modules.iter().filter(|m| m.spec.kind == "output").count() != 1 {
            return Err("Use exactly one output module".into());
        }
        let resolve = |id: &str| {
            modules
                .iter()
                .position(|m| m.id == id)
                .ok_or_else(|| format!("No module named '{id}'"))
        };
        let mut connections: Vec<Connection> = vec![];
        for raw in items(data, "connections", MAX_CONNECTIONS)? {
            let id = unique_id(raw, &mut ids)?;
            let from = resolve(
                text(raw, "from")?
                    .strip_suffix(".out")
                    .ok_or("Connect from a module's .out port")?,
            )?;
            let (dest, port) = text(raw, "to")?
                .split_once('.')
                .ok_or("Connect to a module.port")?;
            let to = resolve(dest)?;
            let target = modules[to].spec;
            if modules[from].spec.kind == "drive4x" && (target.kind != "output" || port != "in") {
                return Err(format!(
                    "drive4x is a final insert. Connect {}.out directly to the output's .in port; \
                     put mixers and effects before it or use drive instead.",
                    modules[from].id
                ));
            }
            let ty = if target.audio.contains(&port) {
                "audio"
            } else if target.params.iter().any(|p| p.id == port) {
                "control"
            } else {
                return Err(format!("Unknown input {dest}.{port}"));
            };
            if modules[from].spec.output != ty {
                return Err(format!("{dest}.{port} requires a {ty} source"));
            }
            if connections.iter().any(|c| c.to == to && c.port == port) {
                return Err(format!("{dest}.{port} is already connected"));
            }
            connections.push(Connection {
                id,
                from,
                to,
                port: port.to_string(),
                amount: number(&raw["amount"], "cable amount", -1.0, 1.0)?,
            });
        }
        let mut order = Vec::new();
        let mut sounding = [false; MAX_MODULES];
        while order.len() < modules.len() {
            let index = (0..modules.len())
                .find(|i| {
                    !order.contains(i)
                        && connections
                            .iter()
                            .filter(|c| c.to == *i)
                            .all(|c| order.contains(&c.from))
                })
                .ok_or("Feedback loop: remove a cable to break the cycle")?;
            let spec = modules[index].spec;
            sounding[index] =
                (spec.output == "audio" && !spec.audio.contains(&"in") && spec.kind != "mix")
                    || connections.iter().any(|c| {
                        c.to == index && spec.audio.contains(&c.port.as_str()) && sounding[c.from]
                    });
            if spec.kind == "output" && !sounding[index] {
                return Err("Connect an audio source to the output".into());
            }
            order.push(index);
        }
        // Keep spare modules in the score, but do not allocate DSP state or
        // spend voice time on anything that cannot reach the output.
        let mut needed = [false; MAX_MODULES];
        for &index in order.iter().rev() {
            if needed[index] || modules[index].spec.kind == "output" {
                needed[index] = true;
                for wire in connections.iter().filter(|wire| wire.to == index) {
                    needed[wire.from] = true;
                }
            }
        }
        order.retain(|&index| needed[index]);
        let mut macros = Vec::new();
        let module_params = knobs.len();
        for raw in items(data, "macros", MAX_MACROS)? {
            let id = unique_id(raw, &mut ids)?;
            let label = text(raw, "label")?;
            if label.trim().is_empty()
                || label.chars().count() > 48
                || label.contains(['"', '\\'])
                || label.contains("//")
                || label.chars().any(char::is_control)
            {
                return Err(
                    "Use a short macro label without quotes, backslashes or comments".into(),
                );
            }
            let index = knobs.len();
            let value = number(&raw["value"], "macro value", 0.0, 1.0)?;
            knobs.push(Knob {
                id: format!("macro.{id}"),
                param: param("value", "Macro", "", 0.0, 1.0, 0.5),
                value,
            });
            let mut targets = vec![];
            for target in items(raw, "targets", MAX_TARGETS)? {
                let key = text(target, "parameter")?;
                let slot = knobs[..module_params]
                    .iter()
                    .position(|p| p.id == key)
                    .ok_or_else(|| format!("Unknown macro target {key}"))?;
                if targets.iter().any(|&(i, _)| i == slot) {
                    return Err(format!("Duplicate macro target {key}"));
                }
                targets.push((slot, number(&target["amount"], "macro depth", -1.0, 1.0)?));
            }
            macros.push(Macro {
                id,
                label: label.to_string(),
                index,
                targets,
            });
        }
        Ok(Self {
            modules,
            connections,
            macros,
            knobs,
            order,
        })
    }

    pub fn json(&self) -> Json {
        let modules: Vec<_> = self
            .modules
            .iter()
            .map(|m| {
                let params = self.knobs[m.first..m.first + m.spec.params.len()]
                    .iter()
                    .map(|k| (k.param.id.to_string(), json!(k.value)))
                    .collect::<serde_json::Map<_, _>>();
                json!({"id":m.id,"kind":m.spec.kind,"x":m.x,"y":m.y,"params":params})
            })
            .collect();
        let connections: Vec<_> = self
            .connections
            .iter()
            .map(|c| {
                json!({
                    "id":c.id,"from":format!("{}.out",self.modules[c.from].id),
                    "to":format!("{}.{}",self.modules[c.to].id,c.port),"amount":c.amount
                })
            })
            .collect();
        let macros:Vec<_> = self.macros.iter().map(|m| {
            let targets:Vec<_> = m.targets.iter().map(|&(i,v)| json!({"parameter":self.knobs[i].id,"amount":v})).collect();
            json!({"id":m.id,"label":m.label,"value":self.knobs[m.index].value,"targets":targets})
        }).collect();
        json!({"modules":modules,"connections":connections,"macros":macros})
    }

    pub fn source_fields(&self) -> Vec<String> {
        let rows = |values: Vec<String>| {
            if values.is_empty() {
                "[]".to_string()
            } else {
                format!("[\n        {}\n    ]", values.join(",\n        "))
            }
        };
        let modules = rows(
            self.modules
                .iter()
                .map(|m| {
                    let params = self.knobs[m.first..m.first + m.spec.params.len()]
                        .iter()
                        .filter(|k| k.value != k.param.default)
                        .map(|k| format!("(\"{}\", {})", k.param.id, k.value))
                        .collect::<Vec<_>>()
                        .join(", ");
                    if params.is_empty() {
                        format!("(\"{}\", \"{}\")", m.id, m.spec.kind)
                    } else {
                        format!("(\"{}\", \"{}\", [{params}])", m.id, m.spec.kind)
                    }
                })
                .collect(),
        );
        let connections = rows(
            self.connections
                .iter()
                .map(|c| {
                    format!(
                        "(\"{}\", \"{}.out\", \"{}.{}\", {})",
                        c.id, self.modules[c.from].id, self.modules[c.to].id, c.port, c.amount
                    )
                })
                .collect(),
        );
        let mut fields = vec![
            format!("modules = {modules}"),
            format!("connections = {connections}"),
        ];
        if !self.macros.is_empty() {
            let macros = rows(
                self.macros
                    .iter()
                    .map(|m| {
                        let targets = m
                            .targets
                            .iter()
                            .map(|&(i, v)| format!("(\"{}\", {v})", self.knobs[i].id))
                            .collect::<Vec<_>>()
                            .join(", ");
                        format!(
                            "(\"{}\", \"{}\", {}, [{targets}])",
                            m.id, m.label, self.knobs[m.index].value
                        )
                    })
                    .collect(),
            );
            fields.push(format!("macros = {macros}"));
        }
        if self.modules.iter().any(|m| m.x != 0.0 || m.y != 0.0) {
            let layout = self
                .modules
                .iter()
                .map(|m| format!("(\"{}\", {}, {})", m.id, m.x, m.y))
                .collect::<Vec<_>>()
                .join(", ");
            fields.push(format!("layout = [{layout}]"));
        }
        fields
    }

    pub fn from_value(value: &Value) -> Result<Self, String> {
        fn tuple(value: &Value) -> Result<&[Value], String> {
            match value {
                Value::Tuple(fields) => Ok(fields),
                _ => Err("Expected a graph tuple".into()),
            }
        }
        let (modules, connections, macros, layout) = match tuple(value)? {
            [Value::List(modules), Value::List(connections), Value::List(macros)] => {
                (modules, connections, macros, None)
            }
            [Value::List(modules), Value::List(connections), Value::List(macros), Value::List(layout)] => {
                (modules, connections, macros, Some(layout))
            }
            _ => {
                return Err(
                    "Use (modules, connections, macros) or (modules, connections, macros, layout) as the sixth Spectra field".into(),
                );
            }
        };
        if modules.len() > MAX_MODULES
            || connections.len() > MAX_CONNECTIONS
            || macros.len() > MAX_MACROS
        {
            return Err("Too many modules, cables or macros".into());
        }
        let mut nodes = vec![];
        for node in modules {
            let (id, kind, x, y, fields) = match tuple(node)? {
                [Value::String(id), Value::String(kind)] => (id, kind, 0.0, 0.0, [].as_slice()),
                [Value::String(id), Value::String(kind), Value::List(fields)] => {
                    (id, kind, 0.0, 0.0, fields.as_slice())
                }
                [Value::String(id), Value::String(kind), Value::Number(x), Value::Number(y), Value::List(fields)] => {
                    (id, kind, *x, *y, fields.as_slice())
                }
                _ => {
                    return Err(
                        "Use (id, kind), (id, kind, [(parameter, value), ...]), or (id, kind, x, y, [(parameter, value), ...])".into(),
                    );
                }
            };
            let mut params = serde_json::Map::new();
            for field in fields {
                let [Value::String(name), Value::Number(value)] = tuple(field)? else {
                    return Err("Expected (parameter, value)".into());
                };
                if params.insert(name.clone(), json!(value)).is_some() {
                    return Err(format!("Duplicate parameter {id}.{name}"));
                }
            }
            nodes.push(json!({"id":id,"kind":kind,"x":x,"y":y,"params":params}));
        }
        if let Some(layout) = layout {
            let mut seen = Vec::with_capacity(layout.len());
            for entry in layout {
                let [Value::String(id), Value::Number(x), Value::Number(y)] = tuple(entry)? else {
                    return Err("Use (module_id, x, y) in layout".into());
                };
                if seen.contains(&id.as_str()) {
                    return Err(format!("Duplicate layout entry for '{id}'"));
                }
                seen.push(id.as_str());
                let node = nodes
                    .iter_mut()
                    .find(|n| n["id"].as_str() == Some(id.as_str()))
                    .ok_or_else(|| format!("Unknown module '{id}' in layout"))?;
                node["x"] = json!(x);
                node["y"] = json!(y);
            }
        }
        let mut cables = vec![];
        for wire in connections {
            let [Value::String(id), Value::String(from), Value::String(to), Value::Number(amount)] =
                tuple(wire)?
            else {
                return Err("Use (cable_id, source.out, destination.port, amount)".into());
            };
            cables.push(json!({"id":id,"from":from,"to":to,"amount":amount}));
        }
        let mut controls = vec![];
        for knob in macros {
            let [Value::String(id), Value::String(label), Value::Number(value), Value::List(assignments)] =
                tuple(knob)?
            else {
                return Err("Use (macro_id, label, value, [(parameter, amount), ...])".into());
            };
            if assignments.len() > MAX_TARGETS {
                return Err("Too many macro targets".into());
            }
            let mut targets = vec![];
            for assignment in assignments {
                let [Value::String(parameter), Value::Number(amount)] = tuple(assignment)? else {
                    return Err("Expected (parameter, amount)".into());
                };
                targets.push(json!({"parameter":parameter,"amount":amount}));
            }
            controls.push(json!({"id":id,"label":label,"value":value,"targets":targets}));
        }
        Self::from_json(&json!({"modules":nodes,"connections":cables,"macros":controls}))
    }
}
