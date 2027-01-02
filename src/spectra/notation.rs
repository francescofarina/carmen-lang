//! Written contours, independent of the audio curves' holds and resets.
//! A row identifies a parameter; its segments identify authored occurrences.

use super::{lane_time, Automation, AutomationScope, Fraction, Json, Part, Patch, Value};
use serde_json::json;
use std::cell::Cell;
use std::collections::BTreeMap;

const FORMAT: &str = "Use notation = \"performance\", \"technical\", \"off\", or (mode, (code, name, description), [(parameter, label, role, [(time, word), ...]), ...])";
const MAX_CUES: usize = 256;
const MAX_WORDS: usize = 8192;
const MAX_LANDMARKS: usize = 8;
const LIMITS: &str = "Use at most 256 notation cues and 8192 notation words per instrument";
const ZERO: Fraction = Fraction {
    numerator: 0,
    denominator: 1,
};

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
        if entries.len() > MAX_CUES {
            return Err(LIMITS.into());
        }
        let mut remaining = MAX_WORDS;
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
            remaining = remaining.checked_sub(marks.len()).ok_or(LIMITS)?;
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
        let entries = data["lanes"].as_array().ok_or(FORMAT)?;
        if entries.len() > MAX_CUES {
            return Err(LIMITS.into());
        }
        let mut remaining = MAX_WORDS;
        let mut lanes: Vec<Cue> = Vec::new();
        for entry in entries {
            let parameter = text(&entry["parameter"], 80)?;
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
            let marks = entry["words"].as_array().ok_or(FORMAT)?;
            remaining = remaining.checked_sub(marks.len()).ok_or(LIMITS)?;
            for mark in marks {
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
        debug_assert!(lanes.len() <= MAX_CUES && remaining <= MAX_WORDS);
        Ok(Self {
            mode,
            registration,
            lanes,
        })
    }

    pub(super) fn validate(&self, patch: &Patch) -> Result<(), String> {
        for cue in &self.lanes {
            if patch.control(&cue.parameter).is_none() {
                return Err(format!(
                    "Unknown notation parameter '{}' on this Spectra patch",
                    cue.parameter
                ));
            }
        }
        Ok(())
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
    player_end: Fraction,
    controls: Vec<Control<'a>>,
}

struct Control<'a> {
    parameter: &'a str,
    segments: Vec<Segment<'a>>,
    cue: Option<&'a Cue>,
    label: String,
    role: String,
    key: String,
    min: f64,
    max: f64,
    unit: &'static str,
}

enum Clock<'a> {
    Patch {
        movement: Fraction,
    },
    Local {
        ordinal: usize,
        origin: Fraction,
        gesture: &'a Automation,
    },
}

struct Segment<'a> {
    clock: Clock<'a>,
    start: Fraction,
    end: Fraction,
    points: &'a [(Fraction, f64)],
    projection: Cell<Option<ThinnedWindow>>,
}

#[derive(Clone, Copy)]
struct ThinnedWindow {
    start: Fraction,
    end: Fraction,
    retained: [Fraction; MAX_LANDMARKS],
}

pub(crate) struct Bar<'a> {
    pub technical: bool,
    pub registration: &'a [String],
    pub lanes: Vec<Row<'a>>,
    pub courtesy: String,
}

pub(crate) struct Row<'a> {
    pub index: usize,
    pub parameter: &'a str,
    pub label: &'a str,
    pub role: &'a str,
    pub key: &'a str,
    pub scope: &'static str,
    pub gesture: Option<usize>,
    pub origin: Fraction,
    pub start: Fraction,
    pub end: Fraction,
    pub first: bool,
    pub restore: bool,
    pub points: Vec<Point>,
}

pub(crate) struct Point {
    pub at: Fraction,
    pub offset: Fraction,
    pub word_offset: Fraction,
    pub level: f64,
    pub actual: bool,
    pub label: String,
    pub marked: bool,
    pub held: Option<String>,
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

fn describe(part: &Part, patch: &Patch, id: &str) -> (String, String) {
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
                        && !patch.lanes.score.iter().any(|l| l.parameter == knob.id)
                        && !part.automation().any(|(_, a)| a.parameter == knob.id)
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

pub(crate) fn for_part(
    part: &Part,
    written_offset: Fraction,
    length: Fraction,
) -> Option<Notation<'_>> {
    let patch = Patch::for_part(part)?;
    let settings = patch.notation.as_deref()?;
    if settings.mode == Mode::Off || part.soundfont().is_some() || length == ZERO {
        return None;
    }
    let movement = patch.placement.map_or(written_offset, |p| p.written_offset);
    let shared = patch.lanes.score.iter().map(|lane| {
        (
            lane.parameter.as_str(),
            Segment {
                clock: Clock::Patch { movement },
                start: ZERO,
                end: length,
                points: &lane.points,
                projection: Cell::new(None),
            },
        )
    });
    let authored = part.automation_duration();
    let local = part
        .automation()
        .enumerate()
        .map(|(ordinal, (at, gesture))| {
            let duration = match gesture.scope {
                AutomationScope::Part => authored,
                AutomationScope::Phrase { duration } => duration,
            };
            let start = part.offset + at;
            let end = start + duration;
            let origin = movement + start;
            (
                gesture.parameter.as_str(),
                Segment {
                    clock: Clock::Local {
                        ordinal,
                        origin,
                        gesture,
                    },
                    start,
                    end,
                    points: &gesture.points,
                    projection: Cell::new(None),
                },
            )
        });
    let mut controls: Vec<Control<'_>> = Vec::new();
    for (parameter, segment) in shared.chain(local) {
        if segment.points.is_empty() || segment.start >= segment.end || segment.end > length {
            continue;
        }
        let cue = settings.lanes.iter().find(|c| c.parameter == parameter);
        if !settings.lanes.is_empty() && cue.is_none_or(|c| c.hidden) {
            continue;
        }
        if let Some(control) = controls.iter_mut().find(|c| c.parameter == parameter) {
            control.segments.push(segment);
            continue;
        }
        let Some((min, max, unit)) = patch.control(parameter) else {
            continue;
        };
        debug_assert!(min < max && segment.points.len() <= 1024);
        let (mut label, mut key) = describe(part, patch, parameter);
        if let Some(cue) = cue.filter(|c| !c.label.is_empty()) {
            label.clone_from(&cue.label);
        }
        if key.eq_ignore_ascii_case(&label) {
            key.clear();
        }
        controls.push(Control {
            parameter,
            segments: vec![segment],
            cue,
            label,
            role: cue.map_or("auto", |cue| cue.role).to_ascii_uppercase(),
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
                .position(|s| s.parameter == c.parameter)
        });
    }
    for control in &mut controls {
        control.segments.sort_by_key(|s| s.start);
        debug_assert!(control.segments.windows(2).all(|s| s[0].end <= s[1].start));
    }
    (!controls.is_empty()).then_some(Notation {
        settings,
        player_end: part.offset + authored,
        controls,
    })
}

impl Segment<'_> {
    fn offset(&self, at: Fraction) -> Fraction {
        debug_assert!(self.start <= at && at <= self.end);
        match self.clock {
            Clock::Patch { movement } => movement + at,
            Clock::Local { .. } => at - self.start,
        }
    }

    fn position(&self, offset: Fraction) -> Option<Fraction> {
        let at = match self.clock {
            Clock::Patch { movement } if offset < movement => return None,
            Clock::Patch { movement } => offset - movement,
            Clock::Local { .. } => self.start + offset,
        };
        (at.denominator != 0 && at <= self.end).then_some(at)
    }

    fn state(&self, offset: Fraction) -> (f64, &'static str, Option<usize>) {
        let next = self.points.partition_point(|&(t, _)| t <= offset);
        let prior = next.saturating_sub(1);
        let (start, from) = self.points[prior];
        let actual = (offset == start).then_some(prior);
        if let Some(&(end, to)) = self.points.get(next) {
            let span = end.to_f64() - start.to_f64();
            if span > 0.0 {
                let value = from + (to - from) * ((offset.to_f64() - start.to_f64()) / span);
                let direction = if to > from {
                    "rising"
                } else if to < from {
                    "falling"
                } else {
                    "steady"
                };
                return (value, direction, actual);
            }
        }
        (from, "steady", actual)
    }

    fn direction_change(&self, i: usize) -> bool {
        debug_assert!(i < self.points.len() && !self.points.is_empty());
        if i == 0 || i + 1 == self.points.len() {
            return i == 0;
        }
        let value = self.points[i].1;
        self.points[i - 1].1.total_cmp(&value) != value.total_cmp(&self.points[i + 1].1)
    }

    fn point(&self, at: Fraction, control: &Control<'_>, technical: bool) -> Point {
        let offset = self.offset(at);
        let (value, direction, index) = self.state(offset);
        let word_offset = match (&self.clock, index) {
            (Clock::Local { gesture, .. }, Some(i)) => gesture
                .authored_offsets
                .as_ref()
                .and_then(|times| times.get(i))
                .copied()
                .unwrap_or(offset),
            _ => offset,
        };
        let word = control.cue.and_then(|cue| cue.words.get(&word_offset));
        let label = match (index, word) {
            (None, _) => String::new(),
            (Some(_), _) if technical => figure(value, control.unit, control.min),
            (Some(_), Some(word)) => word.clone(),
            (Some(i), None)
                if matches!(self.clock, Clock::Local { .. })
                    && control.cue.is_none_or(|c| c.words.is_empty())
                    && self.direction_change(i) =>
            {
                direction.to_owned()
            }
            _ => String::new(),
        };
        Point {
            at,
            offset,
            word_offset,
            level: ((value - control.min) / (control.max - control.min)).clamp(0.0, 1.0),
            actual: index.is_some(),
            label,
            marked: index.is_some() && word.is_some_and(|w| !w.is_empty()),
            held: (technical && at == self.start && offset < self.points[0].0)
                .then(|| figure(value, control.unit, control.min)),
        }
    }

    fn slice(
        &self,
        control: &Control<'_>,
        start: Fraction,
        end: Fraction,
        technical: bool,
    ) -> Vec<Point> {
        debug_assert!(start < end && start >= self.start && end <= self.end);
        let from = self.offset(start);
        let to = self.offset(end);
        let mut points = vec![self.point(start, control, technical)];
        let first = self.points.partition_point(|&(t, _)| t <= from);
        for &(t, _) in self.points[first..].iter().take_while(|&&(t, _)| t < to) {
            if let Some(at) = self.position(t).filter(|&at| start < at && at < end) {
                points.push(self.point(at, control, technical));
            }
        }
        let mut last = self.point(end, control, technical);
        if end < self.end {
            last.actual = false;
            last.label.clear();
        }
        points.push(last);
        self.projection.set((points.len() > MAX_LANDMARKS).then(|| {
            thin(&mut points);
            let mut retained = [start; MAX_LANDMARKS];
            for (slot, point) in retained.iter_mut().zip(&points) {
                *slot = point.at;
            }
            ThinnedWindow {
                start,
                end,
                retained,
            }
        }));
        debug_assert!(points.windows(2).all(|p| p[0].at < p[1].at));
        points
    }
}

// Keep endpoints and select the most salient bends of a dense take. A word
// wins over an unmarked bend. The recorded points and playback stay intact.
fn thin(points: &mut Vec<Point>) {
    debug_assert!(points.len() > MAX_LANDMARKS && points.len() <= 1026);
    let mut keep = vec![0];
    if !points[0].actual {
        keep.push(1);
    }
    if !points[points.len() - 1].actual {
        keep.push(points.len() - 2);
    }
    keep.push(points.len() - 1);
    while keep.len() < MAX_LANDMARKS {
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
                let weight = if point.marked { 2.0 } else { 0.0 };
                let score = weight + error * (0.5 + 2.0 * x * (1.0 - x)) * span.min(1.0).sqrt();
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
    debug_assert!((2..=MAX_LANDMARKS).contains(&points.len()));
}

impl Notation<'_> {
    pub(crate) fn local_ordinals(&self) -> impl Iterator<Item = usize> + '_ {
        self.controls
            .iter()
            .flat_map(|c| &c.segments)
            .filter_map(|s| match s.clock {
                Clock::Patch { .. } => None,
                Clock::Local { ordinal, .. } => Some(ordinal),
            })
    }

    pub(crate) fn positions(&self) -> impl Iterator<Item = Fraction> + '_ {
        self.controls
            .iter()
            .flat_map(|c| &c.segments)
            .flat_map(|s| {
                [s.start, s.end]
                    .into_iter()
                    .chain(s.points.iter().filter_map(move |&(t, _)| s.position(t)))
            })
    }

    /// Read a restart in the current bar. Only a retained knot replaces its courtesy.
    pub(crate) fn courtesy(&self, at: Fraction) -> String {
        self.restart_state(at, false)
    }

    pub(crate) fn words_courtesy(&self, at: Fraction) -> String {
        self.restart_state(at, true)
    }

    fn restart_state(&self, at: Fraction, opening_values_printed: bool) -> String {
        let mut states = Vec::new();
        for control in &self.controls {
            let first = control.segments.partition_point(|s| s.end <= at);
            let Some(segment) = control.segments.get(first).filter(|s| s.start <= at) else {
                continue;
            };
            let offset = segment.offset(at);
            if opening_values_printed
                && self.settings.mode == Mode::Technical
                && at == segment.start
                && offset < segment.points[0].0
            {
                continue;
            }
            let (value, direction, actual) = segment.state(offset);
            let omitted = segment.projection.get().is_some_and(|window| {
                window.start < at && at < window.end && !window.retained.contains(&at)
            });
            if actual.is_none() || omitted {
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

    pub(crate) fn bar(&self, start: Fraction, end: Fraction) -> Bar<'_> {
        debug_assert!(start < end && end.denominator != 0);
        let technical = self.settings.mode == Mode::Technical;
        let mut lanes = Vec::new();
        for (index, control) in self.controls.iter().enumerate() {
            let first = control.segments.partition_point(|s| s.end <= start);
            for (i, segment) in control.segments[first..]
                .iter()
                .take_while(|s| s.start < end)
                .enumerate()
            {
                let from = start.max(segment.start);
                let to = end.min(segment.end);
                let (scope, gesture, origin) = match segment.clock {
                    Clock::Patch { .. } => ("patch", None, ZERO),
                    Clock::Local {
                        ordinal,
                        origin,
                        gesture,
                    } => {
                        let name = match gesture.scope {
                            AutomationScope::Part => "player",
                            AutomationScope::Phrase { .. } => "phrase",
                        };
                        (name, Some(ordinal), origin)
                    }
                };
                lanes.push(Row {
                    index,
                    parameter: control.parameter,
                    label: &control.label,
                    role: &control.role,
                    key: if technical { &control.key } else { "" },
                    scope,
                    gesture,
                    origin,
                    start: segment.start,
                    end: segment.end,
                    first: from == control.segments[0].start,
                    restore: to == segment.end
                        && to < self.player_end
                        && control
                            .segments
                            .get(first + i + 1)
                            .is_none_or(|s| to < s.start),
                    points: segment.slice(control, from, to, technical),
                });
            }
        }
        Bar {
            technical,
            registration: &self.settings.registration,
            lanes,
            courtesy: self.courtesy(start),
        }
    }
}
