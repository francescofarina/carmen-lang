//! A reading of the patch's written-time lanes, never a second automation track.
//! Both engravers ask for the same slice, including the state between landmarks.

use super::{lane_time, Fraction, Json, Lane, Part, Patch, Value};
use serde_json::json;
use std::collections::BTreeMap;

const FORMAT: &str = "Use notation = \"performance\", \"technical\", \"off\", or (mode, (code, name, description), [(parameter, label, role, [(time, word), ...]), ...])";

#[derive(Debug, Clone, Copy, Default, PartialEq)]
pub(crate) enum Mode {
    #[default]
    Off,
    Performance,
    Technical,
}

impl Mode {
    pub(crate) fn parse(mode: &str) -> Result<Self, String> {
        match mode {
            "off" => Ok(Self::Off),
            "performance" => Ok(Self::Performance),
            "technical" => Ok(Self::Technical),
            _ => Err("Choose off, performance or technical for timbre notation".into()),
        }
    }

    fn name(self) -> &'static str {
        match self {
            Self::Off => "off",
            Self::Performance => "performance",
            Self::Technical => "technical",
        }
    }

    /// A CLI print override affects only this export's evaluated copy.
    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) fn apply(self, score: &mut crate::core::Score) {
        let movements = score.movements.iter_mut().map(|m| &mut m.timeline);
        for part in score
            .timeline
            .iter_mut()
            .chain(movements)
            .flat_map(|t| &mut t.parts)
        {
            for change in &mut part.context_changes {
                if let crate::core::MetadataValue::Spectra(patch) = &mut change.value {
                    patch.notation.get_or_insert_default().mode = self;
                }
            }
        }
    }
}

#[derive(Debug, Clone, Default, PartialEq)]
pub(super) struct Settings {
    mode: Mode,
    registration: Vec<String>,
    lanes: Vec<Cue>,
}

#[derive(Debug, Clone, PartialEq)]
struct Cue {
    parameter: String,
    label: String,
    role: &'static str,
    words: BTreeMap<Fraction, String>,
    hidden: bool,
}

fn text(value: &Json, max: usize) -> Result<String, String> {
    let s = value.as_str().ok_or(FORMAT)?;
    if s.chars().count() > max
        || s.chars().any(char::is_control)
        || s.contains(['"', '\\'])
        || s.contains("//")
    {
        return Err(format!(
            "Use up to {max} characters of notation text without quotes, backslashes or comments"
        ));
    }
    Ok(s.to_owned())
}

impl Settings {
    pub(super) fn from_value(value: &Value) -> Result<Self, String> {
        let fields = match value {
            Value::String(mode) => {
                return Ok(Self {
                    mode: Mode::parse(mode)?,
                    ..Self::default()
                })
            }
            Value::Tuple(fields) => fields,
            _ => return Err(FORMAT.into()),
        };
        let (mode, registration, entries) = match fields.as_slice() {
            [Value::String(mode), Value::List(entries)] => (mode, vec![], entries),
            [Value::String(mode), Value::Tuple(reg), Value::List(entries)] => {
                let [Value::String(code), Value::String(name), Value::String(desc)] = &reg[..]
                else {
                    return Err(FORMAT.into());
                };
                (mode, vec![code, name, desc], entries)
            }
            _ => return Err(FORMAT.into()),
        };
        let mut lanes = Vec::new();
        for entry in entries {
            if let Value::String(parameter) = entry {
                lanes.push(json!({"parameter":parameter,"label":"","role":"auto","words":[]}));
                continue;
            }
            let Value::Tuple(cue) = entry else {
                return Err(FORMAT.into());
            };
            let [Value::String(parameter), Value::String(label), Value::String(role), Value::List(marks), flags @ ..] =
                &cue[..]
            else {
                return Err(FORMAT.into());
            };
            let hidden = match flags {
                [] => false,
                [Value::String(flag)] if flag == "hidden" => true,
                _ => return Err(FORMAT.into()),
            };
            let mut words = Vec::new();
            for mark in marks {
                let Value::Tuple(pair) = mark else {
                    return Err(FORMAT.into());
                };
                let [time, Value::String(word)] = &pair[..] else {
                    return Err(FORMAT.into());
                };
                words.push(json!({"time":lane_time(time)?.to_string(),"text":word}));
            }
            lanes.push(json!({"parameter":parameter,"label":label,"role":role,"words":words,"hidden":hidden}));
        }
        Self::from_json(&json!({"mode":mode, "registration":registration, "lanes":lanes}))
    }

    pub(super) fn from_json(data: &Json) -> Result<Self, String> {
        let mode = Mode::parse(data["mode"].as_str().ok_or(FORMAT)?)?;
        let registration = match data["registration"].as_array().map(Vec::as_slice) {
            Some([]) => vec![],
            Some([code, name, description]) => {
                vec![text(code, 12)?, text(name, 48)?, text(description, 120)?]
            }
            _ => return Err(FORMAT.into()),
        };
        let mut lanes: Vec<Cue> = Vec::new();
        for entry in data["lanes"].as_array().ok_or(FORMAT)? {
            let parameter = text(&entry["parameter"], 64)?;
            if parameter.is_empty() || lanes.iter().any(|lane| lane.parameter == parameter) {
                return Err("Select each notation lane once by its parameter ID".into());
            }
            let label = text(&entry["label"], 48)?;
            let role = match entry["role"].as_str() {
                Some("auto") => "auto",
                Some("pedal") => "pedal",
                Some("wheel") => "wheel",
                Some("manual") => "manual",
                _ => return Err("Use auto, pedal, wheel or manual for a notation cue".into()),
            };
            let mut words = BTreeMap::new();
            for mark in entry["words"].as_array().ok_or(FORMAT)? {
                let at = mark["time"].as_str().ok_or(FORMAT)?.parse::<Fraction>()?;
                if words.insert(at, text(&mark["text"], 48)?).is_some() {
                    return Err(format!("Duplicate notation word at {at} for {parameter}"));
                }
            }
            lanes.push(Cue {
                parameter,
                label,
                role,
                words,
                hidden: match entry.get("hidden") {
                    Some(value) => value.as_bool().ok_or(FORMAT)?,
                    None => false,
                },
            });
        }
        Ok(Self {
            mode,
            registration,
            lanes,
        })
    }

    pub(super) fn json(&self) -> Json {
        let lanes: Vec<_> = self
            .lanes
            .iter()
            .map(|cue| {
                let words: Vec<_> = cue
                    .words
                    .iter()
                    .map(|(at, text)| json!({"time":at.to_string(),"text":text}))
                    .collect();
                json!({"parameter":cue.parameter,"label":cue.label,"role":cue.role,"words":words,"hidden":cue.hidden})
            })
            .collect();
        json!({"mode":self.mode.name(),"registration":self.registration,"lanes":lanes})
    }

    pub(super) fn source(&self) -> String {
        if self.registration.is_empty() && self.lanes.is_empty() {
            return format!("\"{}\"", self.mode.name());
        }
        let registration = if self.registration.is_empty() {
            String::new()
        } else {
            format!("(\"{}\"), ", self.registration.join("\", \""))
        };
        let lanes = self
            .lanes
            .iter()
            .map(|cue| {
                let words = cue
                    .words
                    .iter()
                    .map(|(at, word)| format!("(\"{at}\", \"{word}\")"))
                    .collect::<Vec<_>>()
                    .join(", ");
                let visibility = if cue.hidden { ", \"hidden\"" } else { "" };
                format!(
                    "(\"{}\", \"{}\", \"{}\", [{words}]{visibility})",
                    cue.parameter, cue.label, cue.role
                )
            })
            .collect::<Vec<_>>()
            .join(", ");
        format!("(\"{}\", {registration}[{lanes}])", self.mode.name())
    }
}

pub(crate) struct Notation<'a> {
    settings: &'a Settings,
    offset: Fraction,
    controls: Vec<Control<'a>>,
}

struct Control<'a> {
    lane: &'a Lane,
    cue: Option<&'a Cue>,
    label: String,
    key: String,
    min: f64,
    max: f64,
    unit: &'static str,
}

pub(crate) struct Bar {
    pub technical: bool,
    pub registration: Vec<String>,
    pub lanes: Vec<Row>,
    pub courtesy: String,
}

pub(crate) struct Row {
    pub parameter: String,
    pub label: String,
    pub role: String,
    pub key: String,
    pub points: Vec<Point>,
}

pub(crate) struct Point {
    pub at: Fraction,
    pub level: f64,
    pub actual: bool,
    pub label: String,
}

fn figure(value: f64, unit: &str, min: f64) -> String {
    let (number, suffix) = if unit.is_empty() && min >= 0.0 {
        (value * 100.0, "%".to_owned())
    } else {
        (
            value,
            if unit.is_empty() {
                String::new()
            } else {
                format!(" {unit}")
            },
        )
    };
    let number = format!("{number:.4}");
    format!(
        "{}{suffix}",
        number.trim_end_matches('0').trim_end_matches('.')
    )
}

fn describe(patch: &Patch, id: &str) -> (String, String) {
    let label = match id {
        "gain" => "Gain",
        "morph" => "Morph",
        "cutoff" => "Cutoff",
        _ => id,
    };
    let mut key = id.to_owned();
    if let Some(graph) = &patch.graph {
        if let Some(mac) = graph.macros.iter().find(|m| graph.knobs[m.index].id == id) {
            let targets = mac
                .targets
                .iter()
                .map(|&(i, depth)| {
                    let amount = if (depth * 100.0).fract().abs() < 1e-9 {
                        format!("{depth:+.2}")
                    } else {
                        format!("{depth:+}")
                    };
                    format!("{} {amount}", graph.knobs[i].id)
                })
                .collect::<Vec<_>>();
            if !targets.is_empty() {
                key = format!("depths: {}", targets.join(" · "));
            }
            return (mac.label.clone(), key);
        }
        // Give a wet mix its time and feedback settings, but never imply that a
        // moving control has a single fixed value.
        if let Some(name) = id.strip_suffix(".mix") {
            if let Some(delay) = graph
                .modules
                .iter()
                .find(|m| m.id == name && m.spec.kind == "delay")
            {
                for i in delay.first..delay.first + delay.spec.params.len() {
                    let knob = &graph.knobs[i];
                    if knob.id != id
                        && !patch.lanes.iter().any(|l| l.parameter == knob.id)
                        && !graph
                            .macros
                            .iter()
                            .any(|m| m.targets.iter().any(|&(target, _)| target == i))
                        && !graph
                            .connections
                            .iter()
                            .any(|c| graph.modules[c.to].id == name && c.port == knob.param.id)
                    {
                        key.push_str(" · ");
                        key.push_str(&figure(knob.value, knob.param.unit, knob.param.min));
                        if knob.param.id == "feedback" {
                            key.push_str(" feedback");
                        }
                    }
                }
            }
        }
    }
    (label.to_owned(), key)
}

pub(crate) fn for_part(part: &Part, written_offset: Fraction) -> Option<Notation<'_>> {
    let patch = Patch::for_part(part)?;
    let settings = patch.notation.as_deref()?;
    if settings.mode == Mode::Off || part.soundfont().is_some() {
        return None;
    }
    let offset = patch.placement.map_or(written_offset, |p| p.written_offset);
    let mut controls = Vec::new();
    for lane in &patch.lanes {
        let cue = settings
            .lanes
            .iter()
            .find(|c| c.parameter == lane.parameter);
        if !settings.lanes.is_empty() && cue.is_none_or(|c| c.hidden) {
            continue;
        }
        let (min, max, unit) = patch.control(&lane.parameter)?;
        let (mut label, mut key) = describe(patch, &lane.parameter);
        if let Some(cue) = cue.filter(|c| !c.label.is_empty()) {
            label.clone_from(&cue.label);
        }
        if key.eq_ignore_ascii_case(&label) {
            key.clear();
        }
        controls.push(Control {
            lane,
            cue,
            label,
            key,
            min,
            max,
            unit,
        });
    }
    if !settings.lanes.is_empty() {
        controls.sort_by_key(|c| {
            settings
                .lanes
                .iter()
                .position(|s| s.parameter == c.lane.parameter)
        });
    }
    (!controls.is_empty()).then_some(Notation {
        settings,
        offset,
        controls,
    })
}

impl Control<'_> {
    // As in playback: hold the first/last value outside the written interval,
    // interpolate in whole notes (not elapsed seconds), never retime a point.
    fn state(&self, at: Fraction) -> (f64, &'static str, bool) {
        let points = &self.lane.points;
        let next = points.partition_point(|&(t, _)| t <= at);
        let (start, from) = points[next.saturating_sub(1)];
        if let Some(&(end, to)) = points.get(next) {
            let span = end.to_f64() - start.to_f64();
            if span > 0.0 {
                let value = from + (to - from) * ((at.to_f64() - start.to_f64()) / span);
                let direction = if to > from {
                    "rising"
                } else if to < from {
                    "falling"
                } else {
                    "steady"
                };
                return (value, direction, at == start);
            }
        }
        (from, "steady", at == start)
    }

    fn point(&self, at: Fraction, offset: Fraction, technical: bool) -> Point {
        let written = at + offset;
        let (value, _, actual) = self.state(written);
        let label = if !actual {
            String::new()
        } else if technical {
            figure(value, self.unit, self.min)
        } else {
            self.cue
                .and_then(|cue| cue.words.get(&written))
                .cloned()
                .unwrap_or_default()
        };
        Point {
            at,
            level: (value - self.min) / (self.max - self.min),
            actual,
            label,
        }
    }
}

// Keep endpoints and select the most salient bends of a dense take. A word
// wins over an unmarked bend. The recorded points and playback stay intact.
fn thin(points: &mut Vec<Point>, cue: Option<&Cue>, offset: Fraction) {
    const LIMIT: usize = 8;
    if points.len() <= LIMIT {
        return;
    }
    let mut keep = vec![0, points.len() - 1];
    while keep.len() < LIMIT {
        let mut best = (0.0, 0, 0);
        for (index, pair) in keep.windows(2).enumerate() {
            let a = &points[pair[0]];
            let b = &points[pair[1]];
            let span = b.at.to_f64() - a.at.to_f64();
            for (i, point) in points.iter().enumerate().take(pair[1]).skip(pair[0] + 1) {
                let x = (point.at.to_f64() - a.at.to_f64()) / span;
                let error = (point.level - (a.level + (b.level - a.level) * x)).abs();
                // Prefer equally prominent bends in the wider gaps, so a fast
                // tremor doesn't spend the entire reading on the first beat.
                let word = cue.is_some_and(|c| c.words.contains_key(&(point.at + offset)));
                let weight = if word { 2.0 } else { 0.0 };
                let score = weight + error * (0.5 + 2.0 * x * (1.0 - x)) * span.sqrt();
                if score > best.0 {
                    best = (score, index + 1, i);
                }
            }
        }
        if best.0 < 0.01 {
            break;
        }
        keep.insert(best.1, best.2);
    }
    let mut i = 0;
    points.retain(|_| {
        i += 1;
        keep.contains(&(i - 1))
    });
}

impl Notation<'_> {
    pub(crate) fn positions(&self) -> impl Iterator<Item = Fraction> + '_ {
        self.controls
            .iter()
            .flat_map(|control| &control.lane.points)
            .filter(|(at, _)| *at >= self.offset)
            .map(|(at, _)| *at - self.offset)
    }

    pub(crate) fn courtesy(&self, at: Fraction) -> String {
        let mut states = Vec::new();
        for control in &self.controls {
            let (value, direction, actual) = control.state(self.offset + at);
            if !actual {
                let number = if self.settings.mode == Mode::Technical {
                    format!(" {}", figure(value, control.unit, control.min))
                } else {
                    String::new()
                };
                states.push(format!("{}{number} {direction}", control.label));
            }
        }
        if states.is_empty() {
            return String::new();
        }
        let code = self
            .settings
            .registration
            .first()
            .filter(|id| !id.is_empty())
            .map(|id| format!("{id} · "))
            .unwrap_or_default();
        format!("({code}{})", states.join(", "))
    }

    pub(crate) fn bar(&self, start: Fraction, end: Fraction) -> Bar {
        let technical = self.settings.mode == Mode::Technical;
        let mut lanes = Vec::new();
        let from = self.offset + start;
        let to = self.offset + end;
        for control in &self.controls {
            let mut points = vec![control.point(start, self.offset, technical)];
            let knots = &control.lane.points;
            let first = knots.partition_point(|&(t, _)| t <= from);
            for &(t, _) in knots[first..].iter().take_while(|&&(t, _)| t < to) {
                let at = t - self.offset;
                if at.denominator != 0 {
                    points.push(control.point(at, self.offset, technical));
                }
            }
            points.push(control.point(end, self.offset, technical));
            thin(&mut points, control.cue, self.offset);
            lanes.push(Row {
                parameter: control.lane.parameter.clone(),
                label: control.label.clone(),
                role: control.cue.map_or("auto", |cue| cue.role).to_uppercase(),
                key: if technical {
                    control.key.clone()
                } else {
                    String::new()
                },
                points,
            });
        }
        Bar {
            technical,
            registration: self.settings.registration.clone(),
            lanes,
            courtesy: self.courtesy(start),
        }
    }
}
