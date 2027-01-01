//! Compare authored points separately from their support on the written clock.

use super::{visit_written_notes, BarChange, ChangeKind, VoiceAnalysis, SPAN, ZERO};
use crate::common::fraction::Fraction;
use crate::core::context::{resolved_hairpins, Hairpin, Measure};
use crate::core::{MetadataValue, MidiEvent, Part};
use crate::errors::Result;
use crate::performance::{controller_default, invalid};
use crate::spectra::{AutomationScope, Patch};
use std::collections::{BTreeMap, BTreeSet};
use std::ops::Range;
use std::sync::Arc;

pub(super) const DETAIL_LIMIT: usize = 1_000_000;

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub enum ExpressionKind {
    Note,
    Hairpin,
    Cc11,
    PatchAutomation,
    PartAutomation,
    PhraseAutomation,
    InheritedDynamic,
}

#[derive(Debug, PartialEq, Eq)]
pub enum ExpressionImpact {
    /// Exact position of a changed marking or control point.
    Written(Fraction),
    /// A changed control or inherited level, not a claim of audible difference.
    Playback(Range<Fraction>),
}

#[derive(Debug, PartialEq, Eq)]
pub struct ExpressionChange {
    pub kind: ExpressionKind,
    pub parameter: Option<Arc<str>>,
    pub impact: ExpressionImpact,
}

impl ExpressionKind {
    pub fn label(self, written: bool) -> &'static str {
        match (self, written) {
            (Self::Note, _) => "markings",
            (Self::Hairpin, true) => "hairpin",
            (Self::Hairpin, false) => "hairpin playback",
            (Self::Cc11, true) => "CC11",
            (Self::Cc11, false) => "CC11 playback",
            (Self::PatchAutomation, true) => "patch automation",
            (Self::PatchAutomation, false) => "patch automation playback",
            (Self::PartAutomation, true) => "part automation",
            (Self::PartAutomation, false) => "part automation playback",
            (Self::PhraseAutomation, true) => "phrase automation",
            (Self::PhraseAutomation, false) => "phrase automation playback",
            (Self::InheritedDynamic, _) => "inherited dynamic playback",
        }
    }
}

impl BarChange {
    /// Specific labels for CSV and Studio. Existing clients can still match `kinds`.
    pub fn labels(&self) -> Vec<&'static str> {
        let mut labels = Vec::new();
        for &kind in &self.kinds {
            if kind != ChangeKind::Markings || self.expression.is_empty() {
                labels.push(kind.label());
                continue;
            }
            let mut flags = BTreeMap::new();
            for change in &self.expression {
                *flags.entry(change.kind).or_insert(false) |=
                    matches!(change.impact, ExpressionImpact::Written(_));
            }
            for (&kind, &written) in &flags {
                if kind != ExpressionKind::InheritedDynamic
                    || !flags.contains_key(&ExpressionKind::Note)
                {
                    labels.push(kind.label(written));
                }
            }
        }
        labels
    }
}

type Target = (ExpressionKind, Arc<str>, Fraction);
type Details = BTreeMap<usize, Vec<ExpressionChange>>;

#[derive(Default, PartialEq)]
pub(super) struct Context {
    pins: BTreeMap<Fraction, Hairpin>,
    cc11: BTreeMap<Fraction, Vec<Option<u8>>>,
    curves: BTreeMap<Target, Curve>,
}

#[derive(PartialEq)]
struct Curve {
    window: Range<Fraction>,
    /// A shared patch is sampled on the original whole-score clock after extraction.
    offset: Fraction,
    points: Arc<[(Fraction, f64)]>,
}

pub(super) fn collect_part(
    part: &Part,
    voices: &mut [VoiceAnalysis],
    length: Fraction,
    movement: Fraction,
) -> Result<()> {
    let Some(first) = voices.first_mut() else {
        return Ok(());
    };
    let owner = &mut first.expression;
    for change in &part.context_changes {
        if let MetadataValue::MidiEvent(at, MidiEvent::Control(cc @ (11 | 121), value)) =
            change.value
        {
            let time = (part.offset + at).checked(SPAN)?;
            owner
                .cc11
                .entry(time)
                .or_default()
                .push((cc == 11).then_some(value));
        }
    }
    let end = part.total_duration().checked(SPAN)?;
    let mut local = BTreeSet::new();
    for (at, gesture) in part.automation() {
        let start = (part.offset + at).checked(gesture.source)?;
        let (kind, finish) = match gesture.scope {
            AutomationScope::Part => (ExpressionKind::PartAutomation, end),
            AutomationScope::Phrase { duration } => (
                ExpressionKind::PhraseAutomation,
                (start + duration).checked(gesture.source)?,
            ),
        };
        local.insert(gesture.parameter.as_str());
        let points = gesture
            .points
            .iter()
            .map(|&(t, v)| Ok(((start + t).checked(gesture.source)?, v)))
            .collect::<Result<Vec<_>>>()?;
        owner.curves.insert(
            (kind, Arc::from(gesture.parameter.as_str()), start),
            Curve {
                window: start..finish,
                offset: ZERO,
                points: points.into(),
            },
        );
    }
    if let Some(patch) = Patch::for_part(part) {
        let offset = patch.placement.map_or(movement, |p| p.written_offset);
        for lane in patch.lanes.iter() {
            if local.contains(lane.parameter.as_str()) {
                continue;
            }
            owner.curves.insert(
                (
                    ExpressionKind::PatchAutomation,
                    Arc::from(lane.parameter.as_str()),
                    ZERO,
                ),
                Curve {
                    window: part.offset..end,
                    offset,
                    points: Arc::from(lane.points.as_slice()),
                },
            );
        }
    }
    let parent = part.context_changes.iter().map(|c| (c, part.offset));
    let mut cursor = 0;
    if !part.events.is_empty() || part.staves.is_empty() {
        for pin in resolved_hairpins(parent.clone(), length)? {
            owner.pins.insert(pin.range.start, pin);
        }
        cursor += 1;
    }
    for staff in &part.staves {
        let changes = parent
            .clone()
            .chain(staff.context_changes.iter().map(|c| (c, part.offset)));
        for pin in resolved_hairpins(changes, length)? {
            let index = pin.voice.unwrap_or_default();
            if index < staff.voices.len() {
                voices[cursor + index]
                    .expression
                    .pins
                    .insert(pin.range.start, pin);
            }
        }
        cursor += staff.voices.len();
    }
    debug_assert_eq!(cursor, voices.len());
    Ok(())
}

struct Comparison<'a> {
    bars: &'a [Measure],
    budget: &'a mut usize,
    details: Details,
}

impl Comparison<'_> {
    fn push(&mut self, bar: usize, change: ExpressionChange) -> Result<()> {
        *self.budget = self
            .budget
            .checked_sub(1)
            .ok_or_else(|| invalid("Expression comparison exceeds the work limit"))?;
        self.details.entry(bar).or_default().push(change);
        Ok(())
    }

    fn written(
        &mut self,
        kind: ExpressionKind,
        parameter: Option<&Arc<str>>,
        at: Fraction,
        closing: bool,
    ) -> Result<()> {
        let index = self
            .bars
            .partition_point(|bar| bar.end < at || (!closing && bar.end == at));
        if index < self.bars.len() {
            self.push(
                index,
                ExpressionChange {
                    kind,
                    parameter: parameter.cloned(),
                    impact: ExpressionImpact::Written(at),
                },
            )?;
        }
        Ok(())
    }

    fn affected(
        &mut self,
        kind: ExpressionKind,
        parameter: Option<&Arc<str>>,
        range: Range<Fraction>,
    ) -> Result<()> {
        let mut index = self.bars.partition_point(|bar| bar.end <= range.start);
        while let Some(bar) = self.bars.get(index).filter(|bar| bar.start < range.end) {
            let clipped = range.start.max(bar.start)..range.end.min(bar.end);
            if !clipped.is_empty() {
                self.push(
                    index,
                    ExpressionChange {
                        kind,
                        parameter: parameter.cloned(),
                        impact: ExpressionImpact::Playback(clipped),
                    },
                )?;
            }
            index += 1;
        }
        Ok(())
    }

    fn context(&mut self, a: &Context, b: &Context) -> Result<()> {
        for &at in a.pins.keys().chain(b.pins.keys()).collect::<BTreeSet<_>>() {
            let left = a.pins.get(&at);
            let right = b.pins.get(&at);
            if left != right {
                self.written(ExpressionKind::Hairpin, None, at, false)?;
                let end = left
                    .into_iter()
                    .chain(right)
                    .map(|p| p.range.end)
                    .max()
                    .expect("one changed wedge");
                self.affected(ExpressionKind::Hairpin, None, at..end)?;
            }
        }
        let end = self.bars.last().map_or(ZERO, |bar| bar.end);
        let times = a
            .cc11
            .keys()
            .chain(b.cc11.keys())
            .copied()
            .collect::<BTreeSet<_>>();
        let mut times = times.into_iter().peekable();
        let default = controller_default(11).expect("CC11 default");
        let mut levels = [default; 2];
        while let Some(at) = times.next() {
            let messages = |ctx: &Context| {
                ctx.cc11
                    .get(&at)
                    .is_some_and(|v| v.iter().any(Option::is_some))
            };
            if a.cc11.get(&at) != b.cc11.get(&at) && (messages(a) || messages(b)) {
                self.written(ExpressionKind::Cc11, None, at, at == end)?;
            }
            for (level, lane) in levels.iter_mut().zip([a, b]) {
                if let Some(&value) = lane.cc11.get(&at).and_then(|values| values.last()) {
                    *level = value.unwrap_or(default);
                }
            }
            if levels[0] != levels[1] {
                let next = times.peek().copied().unwrap_or(end);
                self.affected(ExpressionKind::Cc11, None, at..next)?;
            }
        }
        let keys = a
            .curves
            .keys()
            .chain(b.curves.keys())
            .collect::<BTreeSet<_>>();
        for target in keys {
            let curves = [a.curves.get(target), b.curves.get(target)];
            if curves[0] != curves[1] {
                self.curve(target, curves)?;
            }
        }
        Ok(())
    }

    fn curve(&mut self, target: &Target, curves: [Option<&Curve>; 2]) -> Result<()> {
        let kind = target.0;
        let parameter = Some(&target.1);
        let mut times = BTreeSet::new();
        let mut written = [BTreeMap::new(), BTreeMap::new()];
        for (curve, knots) in curves.into_iter().zip(&mut written) {
            let Some(curve) = curve else { continue };
            let start = (curve.window.start + curve.offset).checked(SPAN)?;
            let end = (curve.window.end + curve.offset).checked(SPAN)?;
            times.extend([curve.window.start, curve.window.end]);
            for &(at, value) in curve.points.iter() {
                if start <= at && at <= end {
                    let local = (at - curve.offset).checked(SPAN)?;
                    knots.insert(local, value);
                    times.insert(local);
                }
            }
        }
        let same_patch = kind == ExpressionKind::PatchAutomation
            && curves[0]
                .zip(curves[1])
                .is_some_and(|(a, b)| a.points == b.points);
        let mut times = times.into_iter().peekable();
        while let Some(at) = times.next() {
            if !same_patch && written[0].get(&at) != written[1].get(&at) {
                let closing = curves.iter().flatten().any(|curve| curve.window.end == at);
                self.written(kind, parameter, at, closing)?;
            }
            let Some(&next) = times.peek() else { break };
            let sample = |curve: Option<&Curve>| -> Result<Option<(f64, f64)>> {
                let Some(curve) = curve.filter(|c| c.window.contains(&at)) else {
                    return Ok(None);
                };
                Ok(Some((curve.value(at)?, curve.value(next)?)))
            };
            if sample(curves[0])? != sample(curves[1])? {
                self.affected(kind, parameter, at..next)?;
            }
        }
        Ok(())
    }
}

impl Curve {
    fn value(&self, time: Fraction) -> Result<f64> {
        let at = (time + self.offset).checked(SPAN)?;
        let next = self.points.partition_point(|&(t, _)| t <= at);
        let (start, from) = self.points[next.saturating_sub(1)];
        if let Some(&(end, to)) = self.points.get(next) {
            if end > start {
                let phase =
                    (at - start).checked(SPAN)?.to_f64() / (end - start).checked(SPAN)?.to_f64();
                return Ok(from + (to - from) * phase);
            }
        }
        Ok(from)
    }
}

fn levels(voice: &VoiceAnalysis) -> BTreeMap<Fraction, (Fraction, u8)> {
    let mut attacks = BTreeMap::new();
    visit_written_notes(&voice.address, &voice.events, |note| {
        let (end, _) = attacks
            .entry(note.time.start)
            .or_insert((note.time.end, note.velocity));
        *end = (*end).max(note.time.end);
    });
    attacks
}

pub(super) fn compare(
    a: &VoiceAnalysis,
    b: &VoiceAnalysis,
    bars: &[Measure],
    budget: &mut usize,
) -> Result<Details> {
    let mut comparison = Comparison {
        bars,
        budget,
        details: BTreeMap::new(),
    };
    if a.expression != b.expression {
        comparison.context(&a.expression, &b.expression)?;
    }
    let marked = |event: &super::WrittenEvent| event.dynamic.map(|d| (event.time.start, d));
    if !a
        .events
        .iter()
        .filter_map(marked)
        .eq(b.events.iter().filter_map(marked))
    {
        let after = levels(b);
        for (at, (end, level)) in levels(a) {
            if let Some(&(other_end, other_level)) = after.get(&at) {
                if level != other_level {
                    comparison.affected(
                        ExpressionKind::InheritedDynamic,
                        None,
                        at..end.min(other_end),
                    )?;
                }
            }
        }
    }
    Ok(comparison.details)
}
