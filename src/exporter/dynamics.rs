use crate::common::fraction::Fraction;
use crate::core::{context::Hairpin, Dynamic, EventContent, MusicalEvent};
use crate::errors::Result;

#[derive(Clone, Copy, PartialEq)]
pub(super) enum Mark {
    Relative,
    Start(Dynamic),
    End(Dynamic),
    Turn(Dynamic),
    BeforeReset(Dynamic),
}

pub(super) struct Edge {
    pub at: Fraction,
    pub voice: Option<usize>,
    pub kind: &'static str,
    pub mark: Mark,
}

pub(super) fn voice(pin: &Hairpin) -> Option<usize> {
    pin.voice.or_else(|| pin.target.as_ref().map(|_| 0))
}

/// Move generated note dynamics onto their written boundaries in the engraving copy.
pub(super) fn append_edges(
    edges: &mut Vec<Edge>,
    pin: &Hairpin,
    events: &mut [MusicalEvent],
    offset: Fraction,
) -> Result<()> {
    let voice = voice(pin);
    let kind = if pin.crescendo {
        "crescendo"
    } else {
        "diminuendo"
    };
    let mut start = Edge {
        at: pin.range.start,
        voice,
        kind,
        mark: Mark::Relative,
    };
    let mut stop = Edge {
        at: pin.range.end,
        voice,
        kind: "stop",
        mark: Mark::Relative,
    };
    debug_assert!(start.at < stop.at);
    if let Some(target) = &pin.target {
        let from = (start.at - offset).checked(target.source)?;
        let to = (stop.at - offset).checked(target.source)?;
        let first = events.partition_point(|e| e.offset < from);
        if let Some(event) = events
            .get_mut(first)
            .filter(|e| e.offset == from && e.dynamic == Some(target.from))
        {
            event.dynamic = None;
        }
        start.mark = Mark::Start(target.from);
        if edges.last().is_some_and(|edge| {
            edge.at == start.at && edge.voice == voice && edge.mark == Mark::End(target.from)
        }) {
            edges.pop();
            start.mark = Mark::Turn(target.from);
        }
        stop.mark = Mark::End(target.to);
        let after = events.partition_point(|e| e.offset < to);
        debug_assert!(first <= after && after <= events.len());
        for event in &mut events[after..] {
            if event.offset == to && event.dynamic.is_some_and(|d| d != target.to) {
                stop.mark = Mark::BeforeReset(target.to);
            }
            match event.dynamic {
                Some(Dynamic::Sfz | Dynamic::Sffz | Dynamic::Sfffz | Dynamic::Rfz) => continue,
                Some(level) if level == target.to => event.dynamic = None,
                None if matches!(event.content, EventContent::Rest) => continue,
                _ => {}
            }
            break;
        }
    }
    edges.extend([start, stop]);
    Ok(())
}
