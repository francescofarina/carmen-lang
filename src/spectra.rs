//! A reusable additive voice. Carmen tuples, the Studio panel and modulation
//! cables all resolve to one validated patch before any audio is prepared.

pub(crate) mod automation;
mod editor;
pub(crate) mod graph;
pub(crate) mod notation;
pub use automation::{Automation, AutomationScope};
pub use editor::{edit_json, inspect_json};
pub use graph::module_catalog_json;

use crate::common::fraction::Fraction;
use crate::core::{MetadataValue, Part, SynthSettings};
use crate::interpreter::Value;
use serde_json::{json, Value as Json};

const SETTINGS: &str = "Use @synth (attack_ms, decay_ms, sustain, release_ms, target_harmonics, lowpass_hz). Times are 0 to 4000 ms, levels 0 to 1, and cutoff 20 to 22050 Hz or 0 to bypass.";
const HARMONICS: &str = "Supply 1 to 16 harmonic levels from 0 to 1, including an audible level";
const PATCH: &str = "Use @synth (\"spectra\", harmonics, (attack_ms, decay_ms, sustain, release_ms, target, lowpass_hz), routes, lanes)";
const ROUTE: &str = "Connect (\"lfo\", \"morph\", depth, rate_hz), or use \"envelope\" or \"velocity\" at rate 0. Destinations: morph, gain, cutoff.";
const LANE: &str = "Use (parameter, [(whole_note_offset, value), ...]) with 1 to 1024 strictly increasing positions";

#[derive(Clone, Copy, Debug, PartialEq)]
pub(crate) enum Parameter {
    Morph,
    Gain,
    Cutoff,
}

impl Parameter {
    pub(crate) fn parse(name: &str) -> Result<Self, String> {
        match name {
            "morph" => Ok(Self::Morph),
            "gain" => Ok(Self::Gain),
            "cutoff" => Ok(Self::Cutoff),
            _ => Err(format!("Expected morph, gain or cutoff, got '{name}'")),
        }
    }

    fn name(self) -> &'static str {
        match self {
            Self::Morph => "morph",
            Self::Gain => "gain",
            Self::Cutoff => "cutoff",
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq)]
pub(crate) enum Modulator {
    Lfo,
    Envelope,
    Velocity,
}

impl Modulator {
    fn name(self) -> &'static str {
        match self {
            Self::Lfo => "lfo",
            Self::Envelope => "envelope",
            Self::Velocity => "velocity",
        }
    }
}

#[derive(Clone, Debug, PartialEq)]
pub(crate) struct Route {
    pub source: Modulator,
    pub destination: Parameter,
    pub depth: f64,
    pub rate_hz: f64,
}

#[derive(Clone, Debug, PartialEq)]
pub(crate) struct Lane {
    pub parameter: String,
    pub points: Vec<(Fraction, f64)>,
}

/// Render context for a movement or stem, never part of the authored patch.
#[derive(Clone, Copy, Debug, PartialEq)]
pub(crate) struct Placement {
    pub written_offset: Fraction,
    pub authored_duration: Fraction,
    pub track: usize,
    pub player: usize,
    pub players: usize,
}

/// The portable value of `@synth ("spectra", …)`. Construct off the audio thread.
#[derive(Clone, Debug, PartialEq)]
pub struct Patch {
    pub(crate) harmonics: Vec<f64>,
    pub(crate) settings: SynthSettings,
    pub(crate) routes: Vec<Route>,
    pub(crate) lanes: automation::Lanes,
    pub(crate) graph: Option<Box<graph::Graph>>,
    pub(crate) placement: Option<Placement>,
    notation: Option<Box<notation::Settings>>,
}

fn validate_settings(settings: &SynthSettings) -> Result<(), String> {
    if [settings.attack_ms, settings.decay_ms, settings.release_ms]
        .into_iter()
        .any(|v| !(0.0..=4000.0).contains(&v))
        || !(0.0..=1.0).contains(&settings.sustain)
        || (settings.lowpass_hz != 0.0 && !(20.0..=22050.0).contains(&settings.lowpass_hz))
        || settings.target.len() > 16
        || settings.target.iter().any(|v| !(0.0..=1.0).contains(v))
    {
        return Err(SETTINGS.into());
    }
    Ok(())
}

fn levels(values: &[Value], error: &str) -> Result<Vec<f64>, String> {
    if values.len() > 16 {
        return Err(error.into());
    }
    values
        .iter()
        .map(|v| match v {
            Value::Number(n) => Ok(*n),
            _ => Err(error.into()),
        })
        .collect()
}

fn validate_harmonics(harmonics: &[f64]) -> Result<(), String> {
    if harmonics.len() > 16
        || !harmonics.iter().any(|v| *v > 0.0)
        || harmonics.iter().any(|v| !(0.0..=1.0).contains(v))
    {
        return Err(HARMONICS.into());
    }
    Ok(())
}

pub(crate) fn harmonics(value: &Value) -> Result<MetadataValue, String> {
    let Value::List(values) = value else {
        return Err(HARMONICS.into());
    };
    let initial = levels(values, HARMONICS)?;
    validate_harmonics(&initial)?;
    Ok(MetadataValue::Harmonics(initial))
}

fn settings(values: &[Value]) -> Result<SynthSettings, String> {
    let [Value::Number(attack_ms), Value::Number(decay_ms), Value::Number(sustain), Value::Number(release_ms), Value::List(target), Value::Number(lowpass_hz)] =
        values
    else {
        return Err(SETTINGS.into());
    };
    Ok(SynthSettings {
        attack_ms: *attack_ms,
        decay_ms: *decay_ms,
        sustain: *sustain,
        release_ms: *release_ms,
        target: levels(target, SETTINGS)?,
        lowpass_hz: *lowpass_hz,
    })
}

/// Build and validate a Spectra patch tuple from `spectra(...)` keyword arguments.
pub(crate) fn from_kwargs(kwargs: &[(String, Value)]) -> Result<Value, String> {
    let mut harmonics = None;
    let mut attack = None;
    let mut decay = None;
    let mut sustain = None;
    let mut release = None;
    let mut target = None;
    let mut cutoff = None;
    let mut routes = None;
    let mut lanes = None;
    let mut notation = None;
    let mut modules = None;
    let mut connections = None;
    let mut macros = None;
    let mut layout = None;
    for (key, value) in kwargs {
        let slot = match key.as_str() {
            "harmonics" => &mut harmonics,
            "attack" => &mut attack,
            "decay" => &mut decay,
            "sustain" => &mut sustain,
            "release" => &mut release,
            "target" => &mut target,
            "cutoff" => &mut cutoff,
            "routes" => &mut routes,
            "lanes" => &mut lanes,
            "notation" => &mut notation,
            "modules" => &mut modules,
            "connections" => &mut connections,
            "macros" => &mut macros,
            "layout" => &mut layout,
            _ => return Err(format!("Unknown spectra argument '{key}'")),
        };
        if slot.is_some() {
            return Err(format!("Duplicate spectra argument '{key}'"));
        }
        *slot = Some(value.clone());
    }
    let harmonics = harmonics.ok_or("spectra(...) requires harmonics = [...]")?;
    let envelope = Value::Tuple(vec![
        attack.unwrap_or(Value::Number(0.0)),
        decay.unwrap_or(Value::Number(0.0)),
        sustain.unwrap_or(Value::Number(1.0)),
        release.unwrap_or(Value::Number(0.0)),
        target.unwrap_or_else(|| Value::List(vec![])),
        cutoff.unwrap_or(Value::Number(0.0)),
    ]);
    let mut fields = vec![
        Value::String("spectra".into()),
        harmonics,
        envelope,
        routes.unwrap_or_else(|| Value::List(vec![])),
        lanes.unwrap_or_else(|| Value::List(vec![])),
    ];
    if let Some(modules) = modules {
        let mut graph = vec![
            modules,
            connections.unwrap_or_else(|| Value::List(vec![])),
            macros.unwrap_or_else(|| Value::List(vec![])),
        ];
        if let Some(layout) = layout {
            graph.push(layout);
        }
        fields.push(Value::Tuple(graph));
    } else if connections.is_some() || macros.is_some() || layout.is_some() {
        return Err("Provide modules when using connections, macros or layout".into());
    }
    if let Some(notation) = notation {
        fields.push(Value::Tuple(vec![
            Value::String("notation".into()),
            notation,
        ]));
    }
    let tuple = Value::Tuple(fields);
    synth(&tuple)?;
    Ok(tuple)
}

fn lane_time(time: &Value) -> Result<Fraction, String> {
    match time {
        Value::Duration(d) => Ok(d.fraction),
        Value::Number(n) if n.fract() == 0.0 && (0.0..=f64::from(u32::MAX)).contains(n) => {
            Ok(Fraction::new(*n as u32, 1))
        }
        Value::String(s) => Ok(s.parse::<Fraction>()?),
        _ => Err(LANE.into()),
    }
}

fn lane_points(
    points: &[Value],
) -> impl ExactSizeIterator<Item = Result<(Fraction, f64), String>> + '_ {
    points.iter().map(|point| {
        let Value::Tuple(pair) = point else {
            return Err(LANE.into());
        };
        let [time, Value::Number(level)] = pair.as_slice() else {
            return Err(LANE.into());
        };
        Ok((lane_time(time)?, *level))
    })
}

pub(crate) fn synth(value: &Value) -> Result<MetadataValue, String> {
    let Value::Tuple(values) = value else {
        return Err(SETTINGS.into());
    };
    if !matches!(values.first(), Some(Value::String(tag)) if tag == "spectra") {
        let settings = settings(values)?;
        validate_settings(&settings)?;
        return Ok(MetadataValue::Synth(settings));
    }
    let [_, Value::List(initial), Value::Tuple(envelope), Value::List(routes), Value::List(lanes), extra @ ..] =
        values.as_slice()
    else {
        return Err(PATCH.into());
    };
    let mut patch = Patch::new(levels(initial, HARMONICS)?, settings(envelope)?)?;
    let mut extra = extra;
    if let Some((Value::Tuple(field), rest)) = extra.split_last() {
        if let [Value::String(tag), value] = field.as_slice() {
            if tag == "notation" {
                patch.notation = Some(Box::new(notation::Settings::from_value(value)?));
                extra = rest;
            }
        }
    }
    patch.graph = match extra {
        [] => None,
        [value] => Some(Box::new(graph::Graph::from_value(value)?)),
        _ => return Err(PATCH.into()),
    };
    for route in routes {
        let Value::Tuple(fields) = route else {
            return Err(ROUTE.into());
        };
        let [Value::String(source), Value::String(destination), Value::Number(depth), Value::Number(rate)] =
            fields.as_slice()
        else {
            return Err(ROUTE.into());
        };
        patch.connect(source, destination, *depth, *rate)?;
    }
    for lane in lanes {
        let Value::Tuple(fields) = lane else {
            return Err(LANE.into());
        };
        let [Value::String(parameter), Value::List(points)] = fields.as_slice() else {
            return Err(LANE.into());
        };
        patch.automate(parameter, lane_points(points))?;
    }
    Ok(MetadataValue::Spectra(Box::new(patch.finish()?)))
}

impl Patch {
    /// Build a plain voice, for example from an analyzed pitched recording.
    pub fn new(harmonics: Vec<f64>, settings: SynthSettings) -> Result<Self, String> {
        validate_harmonics(&harmonics)?;
        validate_settings(&settings)?;
        Ok(Self {
            harmonics,
            settings,
            routes: vec![],
            lanes: automation::Lanes::default(),
            graph: None,
            placement: None,
            notation: None,
        })
    }

    pub(crate) fn for_part(part: &Part) -> Option<&Self> {
        part.context_changes
            .iter()
            .find_map(|change| match &change.value {
                MetadataValue::Spectra(patch) => Some(patch.as_ref()),
                _ => None,
            })
    }

    pub(crate) fn modulates(&self, parameter: Parameter) -> bool {
        self.routes.iter().any(|r| r.destination == parameter)
            || self
                .lanes
                .iter()
                .any(|lane| lane.parameter == parameter.name())
    }

    fn connect(
        &mut self,
        source: &str,
        destination: &str,
        depth: f64,
        rate_hz: f64,
    ) -> Result<(), String> {
        let source = match source {
            "lfo" if (0.1..=20.0).contains(&rate_hz) => Modulator::Lfo,
            "lfo" => return Err("Set LFO rate between 0.1 and 20 Hz".into()),
            "envelope" if rate_hz == 0.0 => Modulator::Envelope,
            "velocity" if rate_hz == 0.0 => Modulator::Velocity,
            _ => return Err(ROUTE.into()),
        };
        let destination = Parameter::parse(destination)?;
        if !(-1.0..=1.0).contains(&depth) {
            return Err("Set modulation depth between -1 and 1".into());
        }
        if self
            .routes
            .iter()
            .any(|r| r.source == source && r.destination == destination)
        {
            return Err(format!(
                "Duplicate connection: {} to {}",
                source.name(),
                destination.name()
            ));
        }
        self.routes.push(Route {
            source,
            destination,
            depth,
            rate_hz,
        });
        Ok(())
    }

    fn control(&self, parameter: &str) -> Option<(f64, f64, &'static str)> {
        match parameter {
            "cutoff" => Some((20.0, 22050.0, "Hz")),
            "gain" | "morph" => Some((0.0, 1.0, "")),
            _ => {
                let knob = self
                    .graph
                    .as_ref()?
                    .knobs
                    .iter()
                    .find(|k| k.id == parameter)?;
                Some((knob.param.min, knob.param.max, knob.param.unit))
            }
        }
    }

    fn automate(
        &mut self,
        parameter: &str,
        points: impl ExactSizeIterator<Item = Result<(Fraction, f64), String>>,
    ) -> Result<(), String> {
        if self.lanes.iter().any(|lane| lane.parameter == parameter) {
            return Err(format!("Duplicate {parameter} lane"));
        }
        if !(1..=1024).contains(&points.len()) {
            return Err(LANE.into());
        }
        let (min, max, _) = self
            .control(parameter)
            .ok_or_else(|| format!("Unknown automation parameter '{parameter}'"))?;
        let range = min..=max;
        let mut values = Vec::with_capacity(points.len());
        for point in points {
            let (time, value) = point?;
            if time.denominator == 0 || values.last().is_some_and(|&(prev, _)| prev >= time) {
                return Err(LANE.into());
            }
            if !range.contains(&value) {
                return Err(format!(
                    "Set {} between {} and {}",
                    parameter,
                    range.start(),
                    range.end()
                ));
            }
            values.push((time, value));
        }
        self.lanes.score.push(Lane {
            parameter: parameter.to_owned(),
            points: values,
        });
        Ok(())
    }

    fn finish(self) -> Result<Self, String> {
        if let Some(settings) = &self.notation {
            settings.validate(&self)?;
        }
        if self.settings.target.is_empty() && self.modulates(Parameter::Morph) {
            return Err("Draw a target spectrum before modulating or automating morph".into());
        }
        if self.settings.lowpass_hz == 0.0
            && self
                .routes
                .iter()
                .any(|r| r.destination == Parameter::Cutoff)
            && !self.lanes.iter().any(|lane| lane.parameter == "cutoff")
        {
            return Err(
                "Enable the lowpass filter or add a cutoff lane before modulating cutoff".into(),
            );
        }
        Ok(self)
    }

    /// Decode Studio's patch payload with the same bounds as a score.
    pub fn from_json(input: &str) -> Result<Self, String> {
        let data: Json = serde_json::from_str(input).map_err(|e| e.to_string())?;
        Self::from_payload(&data)
    }

    fn from_payload(data: &Json) -> Result<Self, String> {
        fn number(value: &Json) -> Result<f64, String> {
            value
                .as_f64()
                .ok_or_else(|| "Expected a number in the patch".into())
        }
        fn array(value: &Json) -> Result<&[Json], String> {
            value
                .as_array()
                .map(Vec::as_slice)
                .ok_or_else(|| "Expected a list in the patch".into())
        }
        fn spectrum(value: &Json) -> Result<Vec<f64>, String> {
            let items = array(value)?;
            if items.len() > 16 {
                return Err(HARMONICS.into());
            }
            items.iter().map(number).collect()
        }
        let mut patch = Patch::new(
            spectrum(&data["harmonics"])?,
            SynthSettings {
                attack_ms: number(&data["attack_ms"])?,
                decay_ms: number(&data["decay_ms"])?,
                sustain: number(&data["sustain"])?,
                release_ms: number(&data["release_ms"])?,
                target: spectrum(&data["target"])?,
                lowpass_hz: number(&data["lowpass_hz"])?,
            },
        )?;
        if !data["graph"].is_null() {
            patch.graph = Some(Box::new(graph::Graph::from_json(&data["graph"])?));
        }
        if !data["notation"].is_null() {
            patch.notation = Some(Box::new(notation::Settings::from_json(&data["notation"])?));
        }
        for route in array(&data["routes"])? {
            patch.connect(
                route["source"].as_str().ok_or(ROUTE)?,
                route["destination"].as_str().ok_or(ROUTE)?,
                number(&route["depth"])?,
                number(&route["rate_hz"])?,
            )?;
        }
        for lane in array(&data["lanes"])? {
            patch.automate(
                lane["parameter"].as_str().ok_or(LANE)?,
                array(&lane["points"])?.iter().map(|point| {
                    Ok((
                        point["time"].as_str().ok_or(LANE)?.parse::<Fraction>()?,
                        number(&point["value"])?,
                    ))
                }),
            )?;
        }
        patch.finish()
    }

    pub fn json(&self) -> Json {
        let s = &self.settings;
        let routes: Vec<_> = self.routes.iter().map(|r| json!({
            "source": r.source.name(), "destination": r.destination.name(), "depth": r.depth, "rate_hz": r.rate_hz
        })).collect();
        let lanes: Vec<_> = self
            .lanes
            .score
            .iter()
            .map(|lane| {
                let points: Vec<_> = lane
                    .points
                    .iter()
                    .map(|(t, v)| json!({"time":t.to_string(), "value":v}))
                    .collect();
                json!({"parameter":lane.parameter, "points":points})
            })
            .collect();
        let mut patch = json!({"harmonics":self.harmonics, "attack_ms":s.attack_ms, "decay_ms":s.decay_ms,
            "sustain":s.sustain, "release_ms":s.release_ms, "target":s.target, "lowpass_hz":s.lowpass_hz,
            "routes":routes, "lanes":lanes});
        if let Some(graph) = &self.graph {
            patch["graph"] = graph.json();
        }
        if let Some(settings) = &self.notation {
            patch["notation"] = settings.json();
        }
        patch
    }

    /// One Carmen expression, safe to use after `@synth` or `let name =`.
    pub fn source(&self) -> String {
        fn list(items: impl Iterator<Item = String>) -> String {
            format!("[{}]", items.collect::<Vec<_>>().join(", "))
        }
        let s = &self.settings;
        let initial = list(self.harmonics.iter().map(ToString::to_string));
        let target = list(s.target.iter().map(ToString::to_string));
        let routes = list(self.routes.iter().map(|r| {
            format!(
                "(\"{}\", \"{}\", {}, {})",
                r.source.name(),
                r.destination.name(),
                r.depth,
                r.rate_hz
            )
        }));
        let lanes = list(self.lanes.score.iter().map(|lane| {
            let points = list(lane.points.iter().map(|(t, v)| {
                // Long or high-resolution offsets would lex as floating-point division.
                let time = if t.denominator == 1 {
                    t.numerator.to_string()
                } else if t.denominator <= 128 && t.numerator <= 4 * t.denominator {
                    t.to_string()
                } else {
                    format!("\"{t}\"")
                };
                format!("({time}, {v})")
            }));
            format!("(\"{}\", {points})", lane.parameter)
        }));
        let mut fields = vec![
            format!("harmonics = {initial}"),
            format!("attack = {}", s.attack_ms),
            format!("decay = {}", s.decay_ms),
            format!("sustain = {}", s.sustain),
            format!("release = {}", s.release_ms),
        ];
        if !s.target.is_empty() {
            fields.push(format!("target = {target}"));
        }
        if s.lowpass_hz != 0.0 {
            fields.push(format!("cutoff = {}", s.lowpass_hz));
        }
        if !self.routes.is_empty() {
            fields.push(format!("routes = {routes}"));
        }
        if !self.lanes.score.is_empty() {
            fields.push(format!("lanes = {lanes}"));
        }
        if let Some(settings) = &self.notation {
            fields.push(format!("notation = {}", settings.source()));
        }
        match &self.graph {
            None => format!("spectra({})", fields.join(", ")),
            Some(graph) => {
                fields.extend(graph.source_fields());
                format!("spectra(\n    {}\n)", fields.join(",\n    "))
            }
        }
    }
}

/// Render an isolated note off the audio thread, using the score voice at 120 BPM.
pub fn preview(patch_json: &str, midi: u8, velocity: u8, seconds: f64) -> Result<Vec<f32>, String> {
    if midi > 127 || !(1..=127).contains(&velocity) || !(0.01..=12.0).contains(&seconds) {
        return Err("Use MIDI pitch 0–127, velocity 1–127 and 0.01–12 seconds".into());
    }
    let patch = Patch::from_json(patch_json)?;
    Ok(crate::audio::preview_patch(&patch, midi, velocity, seconds))
}
