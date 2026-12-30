//! Serialize the shared written-time reading. LilyPond supplies the positions
//! after spacing and line breaking, so no extra rhythmic events are needed.

use super::{
    flatten_events, measure_boundary, quoted_text, Fraction, Notation, NotationMeter,
    RehearsalMarks, Result, TempoMap, TempoRamp, Timeline,
};
use std::collections::BTreeMap;
use std::fmt::Write as _;
use std::ops::Bound::Excluded;

// 2.24 takes a moment, 2.26 a rational. Keep enough space for the row headings
// after a break, and spread even a single short system across the available line.
pub(super) const LAYOUT: &str = r#"  \layout {
    ragged-right = ##f
    short-indent = 15\mm
    \context {
      \Score
      proportionalNotationDuration = #(if ((object-property 'proportionalNotationDuration 'translation-type?) 1/16)
                                          1/16 (ly:make-moment 1/16))
      \override SpacingSpanner.uniform-stretching = ##t
    }
  }
"#;

#[derive(Default)]
pub(super) struct Engravers {
    pub above: String,
    pub below: String,
}

fn quoted(text: &str) -> String {
    format!("\"{}\"", quoted_text(text))
}

// With no barlines LilyPond can start a system on any attack. Mark these
// candidates separately from explicit restarts, which always need a courtesy.
pub(super) fn restarts(
    timeline: &Timeline,
    meters: &NotationMeter,
    tempo: &TempoMap,
    marks: &RehearsalMarks,
    ramps: &[TempoRamp],
) -> BTreeMap<Fraction, bool> {
    let mut times = BTreeMap::new();
    if meters.changes.is_empty() && meters.pickup.is_none() && meters.free_spans.is_empty() {
        for part in &timeline.parts {
            let voices = part.staves.iter().flat_map(|staff| &staff.voices);
            for events in std::iter::once(&part.events).chain(voices.map(|voice| &voice.events)) {
                for event in flatten_events(events) {
                    times.insert(part.offset + event.offset, false);
                }
            }
        }
    }
    times.extend(tempo.keys().chain(marks.keys()).map(|&t| (t, true)));
    times.extend(ramps.iter().map(|r| (r.range.start, true)));
    times.extend(
        meters
            .barlines
            .keys()
            .chain(meters.repeat_bars.keys())
            .map(|&t| (t, true)),
    );
    times
}

pub(super) fn engravers(
    notation: Option<&Notation<'_>>,
    meters: &NotationMeter,
    restarts: &BTreeMap<Fraction, bool>,
) -> Result<Engravers> {
    let Some(notation) = notation.filter(|_| meters.length.numerator > 0) else {
        return Ok(Engravers::default());
    };
    let mut bars = String::new();
    let mut cues = String::new();
    let mut push_cue = |at, text: &str| {
        if !text.is_empty() {
            let always = if restarts.get(&at) == Some(&true) {
                "#t"
            } else {
                "#f"
            };
            write!(cues, "({at} {always} {})", quoted(text)).unwrap();
        }
    };
    let mut start = Fraction::new(0, 1);
    let mut end = measure_boundary(meters, start)?.min(meters.length);
    let mut bar = notation.bar(start, end);
    let technical = if bar.technical { "#t" } else { "#f" };
    let registration = bar
        .registration
        .iter()
        .map(|s| quoted(s))
        .collect::<Vec<_>>()
        .join(" ");
    let mut rows = Vec::new();
    let mut keys = String::new();
    for lane in &bar.lanes {
        let label = quoted(&lane.label);
        rows.push(format!("({label} {}", quoted(&lane.role)));
        if !lane.key.is_empty() {
            write!(keys, "({label} {})", quoted(&lane.key)).unwrap();
        }
    }
    for index in 0.. {
        let unit = if meters.free_spans.iter().any(|span| span.contains(&start)) {
            0
        } else {
            meters
                .changes
                .range(..=start)
                .next_back()
                .map_or(0, |(_, &(_, d))| d)
        };
        if unit > 0 || meters.barlines.contains_key(&start) {
            write!(bars, "({start} {end} {unit})").unwrap();
        }
        push_cue(start, &bar.courtesy);
        for (&at, _) in restarts.range((Excluded(start), Excluded(end))) {
            push_cue(at, &notation.courtesy(at));
        }
        for (row, lane) in rows.iter_mut().zip(bar.lanes) {
            for point in lane.points {
                // The next bar owns a shared point, including at a system break.
                if point.at == end && end != meters.length {
                    continue;
                }
                let label = if point.actual {
                    quoted(&point.label)
                } else {
                    "#f".into()
                };
                write!(row, " ({} {} {label})", point.at, point.level).unwrap();
            }
        }
        if end == meters.length {
            break;
        }
        start = end;
        // Bound the layout-only sampling grid without rejecting longer scores.
        // Beyond the MusicXML bar limit, read the remainder as one free span.
        end = if index >= 9_999 {
            meters.length
        } else {
            measure_boundary(meters, start)?.min(meters.length)
        };
        bar = notation.bar(start, end);
    }
    let rows = rows.join(")\n          ");
    let above = format!(
        "\\consists #(carmen-contours {technical} '({registration})\n        '({bars})\n        '({cues})\n        '({rows}))) "
    );
    let below = if keys.is_empty() {
        String::new()
    } else {
        format!("\\consists #(carmen-key '({keys})) ")
    };
    Ok(Engravers { above, below })
}

#[cfg(test)]
mod tests {
    use super::super::{LilyPondExporter, Score};
    use crate::{interpreter::Value, run};

    fn score(source: &str) -> Score {
        let Value::Score(score) = run(source).unwrap() else {
            panic!("expected a score")
        };
        score
    }

    fn export(score: &Score) -> String {
        LilyPondExporter {}.format_score(score, None).unwrap()
    }

    #[test]
    fn lanterns_shares_the_music_and_reserves_diamonds_for_authored_points() {
        let source = include_str!("../../../examples/spectra-lanterns.carmen");
        let performance = export(&score(source));
        let technical = export(&score(&source.replace("\"performance\"", "\"technical\"")));
        let off = export(&score(&source.replace("\"performance\"", "\"off\"")));
        assert!(!off.contains("carmen-contours"));
        assert!(performance.contains(r#"(3/4 0.68 "aglow")"#));
        assert!(performance.contains(r#"(1/1 #t "(S1 · Light falling, Echo rising)")"#));
        assert!(!performance.contains(r"\consists #(carmen-key"));
        assert!(technical.contains(r#"(3/4 0.68 "68%")"#));
        assert!(technical.contains("(S1 · Light 60% falling, Echo 58% rising)"));
        assert!(technical.contains("tone.cutoff +0.20"));
        assert!(technical.contains("190 ms"));
        let (top, bottom) = technical.split_once("p1_s2").unwrap();
        assert!(top.contains(r"\consists #(carmen-contours"));
        assert!(bottom.contains(r"\consists #(carmen-key"));
        let music = |text: &str| {
            text.split(r"\absolute {")
                .skip(1)
                .map(|part| part.split_once('}').unwrap().0.to_owned())
                .collect::<Vec<_>>()
        };
        for edition in [performance, technical] {
            assert_eq!(edition.matches(r"\consists #(carmen-contours").count(), 1);
            let data = edition
                .split_once(r"\consists #(carmen-contours")
                .unwrap()
                .1;
            assert_eq!(data.matches(" #f)").count(), 3); // two bar joins, one held end
            assert_eq!(music(&edition), music(&off));
        }
    }

    #[test]
    fn preserves_written_time_when_extracting_a_polyphonic_part_after_free_meter() {
        let full = score(
            r#"
            let patch = spectra(harmonics = [1], attack = 8, decay = 120, sustain = 0.6, release = 40,
                lanes = [("cutoff", [(0, 300), (1/2, 800), (3/2, 1800)])], notation = "technical");
            score {
                movement "First" { timeline {
                    @time_signature "free"; @barline ("||", 1/2); @time_signature ((3, 4), 1/2);
                    part { @synth patch; 1/4 e4; @rehearsal "Turn"; 1/4 a4; 3/4 b4; };
                }; };
                movement "Next" { timeline {
                    @time_signature 6/8;
                    part "Plain" { 3/4 g4; };
                    part "Keys" { @synth patch; staff 1 { (3/4 e5, 3/4 e4); }; };
                }; };
            };"#,
        );
        let ly = export(&full);
        assert_eq!(ly.matches(r#""800 Hz""#).count(), 1);
        assert!(ly.contains(r#"(1/4 #t "(Cutoff 550 Hz rising)")"#));
        assert!(ly.contains("(1/2 5/4 4)"));
        let keys = export(&full.player_part(2, 2).unwrap());
        assert!(keys.contains("(0/1 3/4 8)"));
        assert_eq!(keys.matches(r"\consists #(carmen-contours").count(), 1);
        let row = keys
            .lines()
            .find(|line| line.contains("\"1800 Hz\""))
            .unwrap();
        assert!(row.contains("(1/4 ") && ly.contains(row));
        assert!(!export(&full.player_part(2, 1).unwrap()).contains("carmen-contours"));
    }
}
