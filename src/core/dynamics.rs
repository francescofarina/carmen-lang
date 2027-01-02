//! Resolve the two printed boundary marks once, on the selected written voice.

use super::context::{resolved_hairpins, Hairpin};
use super::{Attribute, ContextChange, Dynamic, EventContent, MetadataValue, MusicalEvent, Part};
use crate::common::fraction::Fraction;
use crate::errors::{AddSpan, ErrorSource, Result, Span};
use std::collections::BTreeMap;

const ZERO: Fraction = Fraction {
    numerator: 0,
    denominator: 1,
};
const MAX_GESTURES: usize = 4096;

/// A named dynamic span relative to its containing context change.
#[derive(Debug, Clone)]
pub struct DynamicGesture {
    pub from: Dynamic,
    pub to: Dynamic,
    pub duration: Fraction,
    pub voice: Option<usize>,
    pub source: Span,
    pub occurrence: Option<Span>,
}

impl PartialEq for DynamicGesture {
    fn eq(&self, other: &Self) -> bool {
        self.from == other.from
            && self.to == other.to
            && self.duration == other.duration
            && self.voice == other.voice
    }
}

impl DynamicGesture {
    pub(crate) fn validate_event(
        &self,
        event: &MusicalEvent,
        opening: bool,
        closing: bool,
    ) -> Result<()> {
        let invalid = |message: &str| ErrorSource::Music(message.into()).with_span(self.source);
        if let Some(dynamic) = event.dynamic {
            if !opening || dynamic != self.from {
                return Err(invalid(
                    "Conflicting dynamic inside a target hairpin. Keep only a matching opening level; place fp, sfp or other changes outside the phrase.",
                ));
            }
        }
        if event.attributes.iter().any(|attr| {
            matches!(
                attr,
                Attribute::Accent
                    | Attribute::Marcato
                    | Attribute::Harmonic
                    | Attribute::ConSord
                    | Attribute::Muted
            )
        }) {
            return Err(invalid(
                "A velocity-changing articulation conflicts with a target hairpin. Use a relative hairpin or separate the articulated note.",
            ));
        }
        if closing && event.attributes.contains(&Attribute::Tie) {
            return Err(invalid("Include the entire tie inside the target hairpin."));
        }
        Ok(())
    }
}

enum Phase {
    Waiting,
    Active,
    Carry(Dynamic),
}

struct BoundaryMarks<'a> {
    targets: Vec<&'a Hairpin>,
    next: usize,
    phase: Phase,
    tie_end: Option<Fraction>,
}

impl BoundaryMarks<'_> {
    fn visit(
        &mut self,
        events: &mut [MusicalEvent],
        base: Fraction,
        mut inherited: Option<Dynamic>,
        span: Span,
    ) -> Result<()> {
        for event in events {
            let at = (base + event.offset).checked(span)?;
            while let Some(pin) = self.targets.get(self.next).filter(|p| p.range.end <= at) {
                let target = pin.target.as_ref().expect("target");
                if !matches!(self.phase, Phase::Active) {
                    return Err(ErrorSource::Music(
                        "A target hairpin must start on a written event.".into(),
                    )
                    .with_span(target.source));
                }
                self.phase = Phase::Carry(target.to);
                self.next += 1;
            }
            let explicit = event.dynamic.or(inherited.take());
            let active = self
                .targets
                .get(self.next)
                .filter(|p| p.range.contains(&at));
            if let Some(pin) = active {
                let target = pin.target.as_ref().expect("target");
                let end = (at + event.total_duration()).checked(span)?;
                if end > pin.range.end {
                    return Err(ErrorSource::Music(
                        "A written event crosses a target hairpin boundary.".into(),
                    )
                    .with_span(target.source));
                }
                target.validate_event(event, at == pin.range.start, end == pin.range.end)?;
            }
            if let EventContent::Sequence(children) = &mut event.content {
                self.visit(children, at, explicit, span)?;
                continue;
            }
            let end = (at + event.duration.fraction).checked(span)?;
            if let Some(pin) = self.targets.get(self.next) {
                if at < pin.range.start && pin.range.start < end {
                    return Err(ErrorSource::Music(
                        "A written event crosses a target hairpin boundary.".into(),
                    )
                    .with_span(pin.target.as_ref().expect("target").source));
                }
            }
            if let Some(pin) = active {
                let target = pin.target.as_ref().expect("target");
                if at == pin.range.start {
                    if self.tie_end == Some(at) {
                        return Err(ErrorSource::Music(
                            "A tie enters the target hairpin. Include its attack in the phrase."
                                .into(),
                        )
                        .with_span(target.source));
                    }
                    if explicit.is_none() {
                        event.dynamic = Some(target.from);
                    }
                    self.phase = Phase::Active;
                }
            } else if let Phase::Carry(level) = self.phase {
                match explicit {
                    Some(Dynamic::Sfz | Dynamic::Sffz | Dynamic::Sfffz | Dynamic::Rfz) => {}
                    Some(_) => self.phase = Phase::Waiting,
                    None if !matches!(event.content, EventContent::Rest) => {
                        event.dynamic = Some(level);
                        self.phase = Phase::Waiting;
                    }
                    None => {}
                }
            }
            self.tie_end = event.attributes.contains(&Attribute::Tie).then_some(end);
        }
        Ok(())
    }
}

fn apply_voice(events: &mut [MusicalEvent], targets: Vec<&Hairpin>, span: Span) -> Result<()> {
    debug_assert!((1..=MAX_GESTURES).contains(&targets.len()));
    let mut marks = BoundaryMarks {
        targets,
        next: 0,
        phase: Phase::Waiting,
        tie_end: None,
    };
    marks.visit(events, ZERO, None, span)?;
    debug_assert!(marks.next <= marks.targets.len());
    Ok(())
}

pub(crate) fn prepare(part: &mut Part) -> Result<()> {
    let targets = |change: &ContextChange| matches!(change.value, MetadataValue::TargetHairpin(_));
    let mut count = 0;
    let mut source = None;
    for change in part
        .context_changes
        .iter()
        .chain(part.staves.iter().flat_map(|s| &s.context_changes))
    {
        if let MetadataValue::TargetHairpin(target) = &change.value {
            source.get_or_insert(target.source);
            count += 1;
            if count > MAX_GESTURES {
                return Err(ErrorSource::Music(format!(
                    "Use at most {MAX_GESTURES} target hairpins per part."
                ))
                .with_span(target.source));
            }
        }
    }
    let Some(span) = source else { return Ok(()) };
    let length = (part.total_duration() - part.offset).checked(span)?;
    let parent = part.context_changes.iter().map(|change| (change, ZERO));
    if part.context_changes.iter().any(targets) {
        if !part.staves.is_empty() {
            return Err(ErrorSource::Music(
                "Put a target hairpin inside the intended staff, not beside other staves.".into(),
            )
            .with_span(span));
        }
        let pins = resolved_hairpins(parent.clone(), length)
            .map_err(|error| error.source.with_span(span))?;
        let selected = pins.iter().filter(|pin| pin.target.is_some()).collect();
        apply_voice(&mut part.events, selected, span)?;
    }
    for staff in &mut part.staves {
        if !staff.context_changes.iter().any(targets) {
            continue;
        }
        let changes = parent
            .clone()
            .chain(staff.context_changes.iter().map(|c| (c, ZERO)));
        let pins =
            resolved_hairpins(changes, length).map_err(|error| error.source.with_span(span))?;
        let mut by_voice = BTreeMap::<usize, Vec<&Hairpin>>::new();
        for pin in pins.iter().filter(|pin| pin.target.is_some()) {
            by_voice
                .entry(pin.voice.unwrap_or(0))
                .or_default()
                .push(pin);
        }
        for (index, selected) in by_voice {
            let voice = staff.voices.get_mut(index).ok_or_else(|| {
                ErrorSource::Music("Missing voice for a target hairpin.".into()).with_span(span)
            })?;
            apply_voice(&mut voice.events, selected, span)?;
        }
    }
    Ok(())
}
