//! Local gestures stay in the score. Only the prepared render curves use score time.

use super::{lane_points, Lane, Patch, LANE};
use crate::common::fraction::Fraction;
use crate::core::{ContextChange, MetadataValue, Part, Score};
use crate::errors::{AddSpan, CarmenError, ErrorSource, Result, Span};
use crate::interpreter::Value;
use std::collections::BTreeMap;
use std::sync::Arc;

const MAX_GESTURES: usize = 256;
const MAX_POINTS: usize = 8192;
const MAX_SCORE_POINTS: usize = 1_000_000;
const ZERO: Fraction = Fraction {
    numerator: 0,
    denominator: 1,
};

/// A part lane holds its endpoints; a phrase gesture ends at its written boundary.
#[derive(Clone, Copy, Debug, PartialEq)]
pub enum AutomationScope {
    Part,
    Phrase { duration: Fraction },
}

/// Positions are relative to the declaration's part or phrase, not to the patch.
#[derive(Clone, Debug)]
pub struct Automation {
    pub parameter: String,
    pub points: Arc<[(Fraction, f64)]>,
    pub scope: AutomationScope,
    pub source: Span,
    pub occurrence: Option<Span>,
    /// Original word anchors, retained across successive rhythm changes.
    pub(super) authored_offsets: Option<Arc<[Fraction]>>,
}

impl PartialEq for Automation {
    fn eq(&self, other: &Self) -> bool {
        self.parameter == other.parameter
            && self.points == other.points
            && self.scope == other.scope
    }
}

impl std::fmt::Display for Automation {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "(\"{}\", [", self.parameter)?;
        for (i, (time, value)) in self.points.iter().enumerate() {
            if i != 0 {
                write!(f, ", ")?;
            }
            write!(f, "({time}, {value})")?;
        }
        write!(f, "])")
    }
}

impl Automation {
    fn missing_instrument(&self) -> CarmenError {
        ErrorSource::Music(format!(
            "Automation of '{}' requires a Spectra @synth at the start of the player part. Put the phrase or staff in that part.",
            self.parameter
        ))
        .with_span(self.source)
    }

    pub(crate) fn new(
        parameter: &str,
        points: &[Value],
        scope: AutomationScope,
        source: Span,
    ) -> Result<Self> {
        let invalid = |message: &str| ErrorSource::Music(message.into()).with_span(source);
        if !(1..=80).contains(&parameter.len())
            || !parameter
                .bytes()
                .all(|c| c.is_ascii_alphanumeric() || b"_.-".contains(&c))
        {
            return Err(invalid(
                "Use a Spectra parameter ID such as cutoff or macro.light",
            ));
        }
        if !(1..=1024).contains(&points.len()) {
            return Err(invalid(LANE));
        }
        let mut values = Vec::with_capacity(points.len());
        for point in lane_points(points) {
            let (time, value) = point.map_err(|message| invalid(&message))?;
            if !value.is_finite() || values.last().is_some_and(|&(prev, _)| prev >= time) {
                return Err(invalid(LANE));
            }
            if let AutomationScope::Phrase { duration } = scope {
                if duration == ZERO || time > duration {
                    return Err(invalid(&format!(
                        "The {parameter} point at {time} must fit the nonempty phrase ({duration} whole notes)."
                    )));
                }
            }
            values.push((time, value));
        }
        debug_assert_eq!(values.len(), points.len());
        Ok(Self {
            parameter: parameter.to_owned(),
            points: values.into(),
            scope,
            source,
            occurrence: None,
            authored_offsets: None,
        })
    }

    pub(crate) fn retime(&mut self, length: Fraction, span: Span) -> Result<()> {
        let AutomationScope::Phrase { duration } = self.scope else {
            return Err(
                ErrorSource::Music("Cannot retime a part lane as a phrase".into()).with_span(span),
            );
        };
        if duration != length {
            let scale = (length / duration).checked(span)?;
            let anchors = self
                .authored_offsets
                .get_or_insert_with(|| self.points.iter().map(|p| p.0).collect());
            debug_assert_eq!(anchors.len(), self.points.len());
            for point in Arc::make_mut(&mut self.points) {
                point.0 = (point.0 * scale).checked(span)?;
            }
            self.scope = AutomationScope::Phrase { duration: length };
        }
        Ok(())
    }
}

impl Part {
    /// Whole notes from this player's entrance, excluding extraction-only silence.
    pub fn automation_duration(&self) -> Fraction {
        Patch::for_part(self)
            .and_then(|patch| patch.placement)
            .map_or_else(
                || self.total_duration() - self.offset,
                |p| p.authored_duration,
            )
    }

    /// Each local gesture and its exact offset from this player's entrance.
    pub fn automation(&self) -> impl Iterator<Item = (Fraction, &Automation)> {
        self.context_changes
            .iter()
            .chain(self.staves.iter().flat_map(|staff| &staff.context_changes))
            .filter_map(|change| match &change.value {
                MetadataValue::Automation(gesture) => Some((change.time_offset, gesture.as_ref())),
                _ => None,
            })
    }
}

pub(crate) fn check_standalone(value: &Value) -> Result<()> {
    let check = |change: &ContextChange| match &change.value {
        MetadataValue::Automation(gesture) => Err(gesture.missing_instrument()),
        _ => Ok(()),
    };
    match value {
        Value::Staff(staff) => staff.context_changes.iter().try_for_each(check),
        Value::Scoped { changes, value } => {
            changes.iter().try_for_each(check)?;
            check_standalone(value)
        }
        Value::List(items) | Value::Tuple(items) => items.iter().try_for_each(check_standalone),
        Value::ContextChange(change) => check(change),
        _ => Ok(()),
    }
}

#[derive(Clone, Debug, Default)]
pub(crate) struct Lanes {
    pub(super) score: Vec<Lane>,
    local: Arc<[Lane]>,
}

// The local curves are a cache of Part::automation, never part of instrument identity.
impl PartialEq for Lanes {
    fn eq(&self, other: &Self) -> bool {
        self.score == other.score
    }
}

impl Lanes {
    pub(crate) fn iter(&self) -> impl Iterator<Item = &Lane> {
        self.score.iter().chain(self.local.iter())
    }

    pub(crate) fn is_empty(&self) -> bool {
        self.score.is_empty() && self.local.is_empty()
    }

    pub(crate) fn clear(&mut self) {
        self.score.clear();
        self.local = Arc::default();
    }
}

struct Window<'a> {
    start: Fraction,
    end: Fraction,
    gesture: &'a Automation,
}

fn local_control(patch: &Patch, gesture: &Automation) -> Result<(f64, f64)> {
    let parameter = gesture.parameter.as_str();
    let invalid = |message: String| ErrorSource::Music(message).with_span(gesture.source);
    if patch
        .lanes
        .score
        .iter()
        .any(|lane| lane.parameter == parameter)
    {
        return Err(invalid(format!(
            "The shared Spectra patch already automates '{parameter}'. Remove that lane or choose another target."
        )));
    }
    let (min, max, _) = patch.control(parameter).ok_or_else(|| {
        invalid(format!(
            "Unknown automation parameter '{parameter}' on this Spectra patch."
        ))
    })?;
    if parameter == "morph" && patch.settings.target.is_empty() {
        return Err(invalid(
            "Add a target spectrum before automating morph.".into(),
        ));
    }
    if let Some(graph) = &patch.graph {
        if matches!(parameter, "morph" | "cutoff")
            && !graph
                .order
                .iter()
                .any(|&i| graph.modules[i].spec.kind == "spectra")
        {
            return Err(invalid(format!(
                "The '{parameter}' control needs a connected Spectra module in this rack."
            )));
        }
        let connected = |index| {
            graph.order.iter().any(|&i| {
                let module = &graph.modules[i];
                (module.first..module.first + module.spec.params.len()).contains(&index)
            })
        };
        if let Some(slot) = graph.knobs.iter().position(|knob| knob.id == parameter) {
            let active = graph.macros.iter().find(|m| m.index == slot).map_or_else(
                || connected(slot),
                |m| {
                    m.targets
                        .iter()
                        .any(|&(i, depth)| depth != 0.0 && connected(i))
                },
            );
            if !active {
                return Err(invalid(format!(
                    "Connect '{parameter}' to an audible module before automating it."
                )));
            }
        }
    }
    Ok((min, max))
}

fn compile(part: &Part, movement: Fraction, patch: Option<&Patch>) -> Result<Vec<Lane>> {
    let mut gestures = part.automation().peekable();
    let Some(&(_, first)) = gestures.peek() else {
        return Ok(Vec::new());
    };
    let patch = patch.ok_or_else(|| first.missing_instrument())?;
    let origin = (movement + part.offset).checked(first.source)?;
    let length = part.automation_duration().checked(first.source)?;
    let mut grouped = BTreeMap::<&str, Vec<Window<'_>>>::new();
    let mut total = 0;
    for (index, (at, gesture)) in gestures.enumerate() {
        let parameter = gesture.parameter.as_str();
        let span = gesture.source;
        let invalid = |message: String| ErrorSource::Music(message).with_span(span);
        total += gesture.points.len();
        if index >= MAX_GESTURES || total > MAX_POINTS {
            return Err(invalid(format!(
                "Use at most {MAX_GESTURES} local gestures and {MAX_POINTS} automation points per part."
            )));
        }
        let (min, max) = local_control(patch, gesture)?;
        let duration = match gesture.scope {
            AutomationScope::Part => length,
            AutomationScope::Phrase { duration } => {
                if part.staves.len() + usize::from(!part.events.is_empty()) > 1 {
                    return Err(invalid(
                        "A phrase gesture would affect another staff. Put the phrase in a separate part or use @automation for the whole player.".into(),
                    ));
                }
                duration
            }
        };
        if duration == ZERO || (at + duration).checked(span)? > length {
            return Err(invalid(format!(
                "The '{parameter}' gesture must lie within a nonempty part ({length} whole notes)."
            )));
        }
        for &(time, value) in gesture.points.iter() {
            if time > duration {
                return Err(invalid(format!(
                    "The '{parameter}' point at {time} is beyond the written length {duration}."
                )));
            }
            if !(min..=max).contains(&value) {
                return Err(invalid(format!("Set {parameter} between {min} and {max}.")));
            }
        }
        let start = (origin + at).checked(span)?;
        let end = (start + duration).checked(span)?;
        grouped.entry(parameter).or_default().push(Window {
            start,
            end,
            gesture,
        });
    }
    debug_assert!(total <= MAX_POINTS);
    let mut lanes = Vec::with_capacity(grouped.len());
    for (parameter, mut windows) in grouped {
        windows.sort_by_key(|window| window.start);
        let end = (origin + length).checked(first.source)?;
        lanes.push(compile_lane(patch, parameter, &windows, origin, end)?);
    }
    Ok(lanes)
}

fn compile_lane(
    patch: &Patch,
    parameter: &str,
    windows: &[Window<'_>],
    origin: Fraction,
    end: Fraction,
) -> Result<Lane> {
    debug_assert!(!windows.is_empty() && windows.len() <= MAX_GESTURES);
    let base = match parameter {
        "gain" => Some(1.0),
        "cutoff" => Some(patch.settings.lowpass_hz),
        "morph" => None,
        _ => patch.graph.as_ref().and_then(|graph| {
            graph
                .knobs
                .iter()
                .find(|knob| knob.id == parameter)
                .map(|knob| knob.value)
        }),
    };
    let mut points = Vec::new();
    let mut previous_end = origin;
    for (index, window) in windows.iter().enumerate() {
        let span = window.gesture.source;
        if window.start < previous_end {
            return Err(ErrorSource::Music(format!(
                "Overlapping automation for '{parameter}' at {}. Use one part lane or non-overlapping phrases.",
                window.start
            ))
            .with_span(span));
        }
        let knots = &window.gesture.points;
        debug_assert!(!knots.is_empty());
        let phrase = matches!(window.gesture.scope, AutomationScope::Phrase { .. });
        if phrase {
            if base.is_none() && window.start != previous_end {
                return Err(morph_gap(span));
            }
            // Equal render times encode a hard boundary, not a ramp across a gap.
            if index == 0 || previous_end != window.start {
                if let Some(base) = base {
                    points.push((window.start, base));
                }
            }
            if knots[0].0 != ZERO {
                points.push((window.start, knots[0].1));
            }
        }
        for &(time, value) in knots.iter() {
            points.push(((window.start + time).checked(span)?, value));
        }
        if phrase {
            let &(last, value) = points.last().expect("nonempty gesture");
            if last < window.end {
                points.push((window.end, value));
            }
            if windows
                .get(index + 1)
                .is_none_or(|next| next.start != window.end)
            {
                if let Some(base) = base {
                    points.push((window.end, base));
                } else if window.end != end {
                    return Err(morph_gap(span));
                }
            }
        }
        previous_end = window.end;
    }
    debug_assert!(points.windows(2).all(|w| w[0].0 <= w[1].0));
    debug_assert!(points.len() <= MAX_POINTS + 4 * MAX_GESTURES);
    Ok(Lane {
        parameter: parameter.to_owned(),
        points,
    })
}

fn morph_gap(span: Span) -> crate::errors::CarmenError {
    ErrorSource::Music(
        "Automatic morph follows each note's age. Use @automation for morph or cover the entire part with adjacent morph phrases.".into(),
    )
    .with_span(span)
}

pub(crate) fn prepare_part(part: &mut Part, movement: Fraction) -> Result<()> {
    let local = compile(part, movement, Patch::for_part(part))?;
    for change in &mut part.context_changes {
        if let MetadataValue::Spectra(patch) = &mut change.value {
            if !local.is_empty() || !patch.lanes.local.is_empty() {
                patch.lanes.local = local.into();
            }
            return Ok(());
        }
    }
    debug_assert!(local.is_empty());
    Ok(())
}

pub(crate) fn prepare_score(score: &mut Score) -> Result<()> {
    let mut offset = ZERO;
    let mut remaining = MAX_SCORE_POINTS;
    let timelines = score
        .timeline
        .iter_mut()
        .chain(score.movements.iter_mut().map(|m| &mut m.timeline));
    for timeline in timelines {
        for part in &mut timeline.parts {
            for (_, gesture) in part.automation() {
                remaining = remaining.checked_sub(gesture.points.len()).ok_or_else(|| {
                    ErrorSource::Music("The score exceeds the local automation work limit.".into())
                        .with_span(gesture.source)
                })?;
            }
            prepare_part(part, offset)?;
        }
        offset += timeline.total_duration();
    }
    Ok(())
}

impl Patch {
    /// Validate an edited live instrument against the selected player's authored gestures.
    /// Track indices match the flattened performance. Call only before preparing audio.
    pub fn from_json_for_track(
        input: &str,
        score: &Score,
        mut track: usize,
    ) -> std::result::Result<Self, String> {
        let mut patch = Self::from_json(input)?;
        let mut offset = ZERO;
        for (timeline, _) in score.timelines() {
            if let Some(part) = timeline.parts.get(track) {
                let placement = Self::for_part(part).and_then(|p| p.placement);
                let origin = placement.map_or(offset, |p| p.written_offset);
                let lanes = compile(part, origin, Some(&patch)).map_err(|e| e.to_string())?;
                patch.lanes.local = lanes.into();
                patch.placement = placement;
                return Ok(patch);
            }
            track -= timeline.parts.len();
            offset += timeline.total_duration();
        }
        Err("Select an existing score track".into())
    }
}
