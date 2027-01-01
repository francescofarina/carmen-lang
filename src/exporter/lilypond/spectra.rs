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

#[derive(Default)]
pub(super) struct Preview {
    parts: usize,
    pub points: Vec<serde_json::Value>,
}

impl Preview {
    fn point(
        &mut self,
        lane: &crate::spectra::notation::Row<'_>,
        offset: Fraction,
    ) -> Result<usize> {
        use crate::errors::{AddSpan, ErrorSource, Position, Span};
        use serde_json::json;

        const LIMIT: usize = 65_536;
        let index = self.points.len();
        if index >= LIMIT {
            return Err(
                ErrorSource::Music("Too many interactive notation points".into())
                    .with_span(Span::single(Position::start())),
            );
        }
        debug_assert!(self.parts > 0 && index < LIMIT);
        let mut point = json!({
            "partIndex": self.parts - 1, "parameter": lane.parameter,
            "scope": lane.scope, "offset": offset.to_string(),
        });
        if let Some(ordinal) = lane.gesture {
            point["gesture"] = json!(ordinal);
            point["origin"] = json!(lane.origin.to_string());
            point["duration"] = json!((lane.end - lane.start).to_string());
        }
        self.points.push(point);
        debug_assert_eq!(self.points.len(), index + 1);
        Ok(index)
    }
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
            .chain(meters.voltas.keys())
            .map(|&t| (t, true)),
    );
    times
}

pub(super) fn engravers(
    notation: Option<&Notation<'_>>,
    meters: &NotationMeter,
    restarts: &BTreeMap<Fraction, bool>,
    mut preview: Option<&mut Preview>,
) -> Result<Engravers> {
    if let Some(map) = preview.as_deref_mut() {
        map.parts += 1;
    }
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
    let boundary = |start| -> Result<Fraction> {
        let end = measure_boundary(meters, start)?.min(meters.length);
        if meters.free_spans.iter().any(|span| span.contains(&start)) {
            return Ok(end.min(start + 4));
        }
        Ok(end)
    };
    let mut start = Fraction::new(0, 1);
    let mut end = boundary(start)?;
    let mut bar = notation.bar(start, end);
    let technical = if bar.technical { "#t" } else { "#f" };
    let registration = bar
        .registration
        .iter()
        .map(|s| quoted(s))
        .collect::<Vec<_>>()
        .join(" ");
    let mut rows = BTreeMap::new();
    let mut keys = BTreeMap::new();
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
        for lane in bar.lanes {
            let row = rows.entry(lane.index).or_insert_with(|| {
                let label = quoted(lane.label);
                if !lane.key.is_empty() {
                    keys.insert(
                        lane.index,
                        format!("({label} {} {})", quoted(lane.key), lane.start),
                    );
                }
                format!("({label} {}", quoted(lane.role))
            });
            if start <= lane.start {
                row.push_str(" (");
            }
            for point in &lane.points {
                if point.at == end && end < lane.end {
                    continue;
                }
                let label = if point.actual {
                    quoted(&point.label)
                } else {
                    "#f".into()
                };
                write!(row, " ({} {} {label}", point.at, point.level).unwrap();
                if let (true, Some(map)) = (point.actual, preview.as_deref_mut()) {
                    write!(row, " {}", map.point(&lane, point.offset)?).unwrap();
                }
                row.push(')');
            }
            if lane.end <= end {
                row.push(')');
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
            boundary(start)?
        };
        bar = notation.bar(start, end);
    }
    let rows = rows.into_values().collect::<Vec<_>>().join(")\n          ");
    let keys = keys.into_values().collect::<String>();
    let marker = if preview.is_some() {
        " carmen-preview-mark"
    } else {
        ""
    };
    let above = format!(
        "\\consists #(carmen-contours {technical} '({registration})\n        '({bars})\n        '({cues})\n        '({rows})){marker}) "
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

    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn preview_maps_only_authored_diamonds_and_never_modifies_delivery() {
        use serde_json::{json, Value};

        let full = score(
            r#"
            let glass = spectra(harmonics=[1], notation="technical");
            let cell = 1/2 d4;
            let arc = cell |> automate("gain", [(0, 0.3), ("1/7", 0.6), (1/2, 0.3)]);
            score {
                movement "Prelude" { timeline { part "Echo" { 3/4 a4; }; }; };
                movement "After" { timeline { @time_signature 2/4;
                    part "Echo" { @synth glass; 2/1 d4; };
                    part "Echo" { @synth glass; @offset 1/4; arc; arc; };
                }; };
            };"#,
        );
        let preview = |score: &Score| -> Value {
            serde_json::from_str(&LilyPondExporter {}.preview_json(score, None).unwrap()).unwrap()
        };
        let plain = export(&full);
        let data = preview(&full);
        let points = data["points"].as_array().unwrap();
        assert_eq!(points.len(), 6);
        assert_eq!(
            points[4],
            json!({"partIndex":2,"scope":"phrase","parameter":"gain","gesture":1,
                   "origin":"3/2","duration":"1/2","offset":"1/7"})
        );
        assert_eq!(points[2]["offset"], "1/2");
        assert_eq!(points[3]["offset"], "0/1");
        assert_eq!(points[2]["gesture"], 0);
        assert_eq!(points[3]["gesture"], 1);
        let part = preview(&full.player_part(2, 2).unwrap());
        let mut mapped = points.clone();
        for point in &mut mapped {
            point["partIndex"] = json!(0);
        }
        assert_eq!(part["points"], Value::Array(mapped));
        assert_eq!(
            preview(&full.movement_score(2).unwrap())["points"][4]["partIndex"],
            1
        );
        assert!(data["source"]
            .as_str()
            .unwrap()
            .contains("urn:carmen:timbre:1:"));
        assert!(!plain.contains("urn:carmen") && !plain.contains("url-link"));
        assert!(!plain.contains("carmen-preview") && plain == export(&full));
        let lanterns = score(include_str!("../../../examples/spectra-lanterns.carmen"));
        let old = preview(&lanterns);
        assert_eq!(old["points"].as_array().unwrap().len(), 8);
        assert!(old["points"]
            .as_array()
            .unwrap()
            .iter()
            .all(|point| { point["scope"] == "patch" && point.get("gesture").is_none() }));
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
