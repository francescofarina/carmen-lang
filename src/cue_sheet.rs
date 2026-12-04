//! Evaluated rehearsal marks and their position on the score and picture clocks.

use crate::common::fraction::Fraction;
use crate::core::{context::measures, Cue};
use crate::errors::{Position, Result, Span};
use crate::performance::{invalid, Performance, PerformanceMovement};
use std::collections::{btree_map, BTreeMap};
use std::fmt::Write;
use std::iter::Peekable;

const ZERO: Fraction = Fraction {
    numerator: 0,
    denominator: 1,
};

#[derive(Clone, Copy, Debug, Eq, PartialEq, Ord, PartialOrd)]
pub enum CuePointKind {
    CueStart,
    Rehearsal,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum CueTimingStatus {
    Unchanged,
    Shifted,
    Added,
    Removed,
    Ambiguous,
    FrameRateChanged,
}

impl CueTimingStatus {
    pub fn as_str(self) -> &'static str {
        match self {
            Self::Unchanged => "unchanged",
            Self::Shifted => "shifted",
            Self::Added => "added",
            Self::Removed => "removed",
            Self::Ambiguous => "ambiguous",
            Self::FrameRateChanged => "frame_rate_changed",
        }
    }
}

pub struct CueTimingChange<'a> {
    pub cue_id: &'a str,
    pub kind: CuePointKind,
    pub mark: &'a str,
    pub status: CueTimingStatus,
    pub before: Option<&'a PicturePosition>,
    pub after: Option<&'a PicturePosition>,
}

impl CueTimingChange<'_> {
    /// Signed change in absolute picture frames when the two rates match.
    pub fn frame_delta(&self) -> Option<i128> {
        let (before, after) = (self.before?, self.after?);
        (before.cue.rate == after.cue.rate)
            .then(|| i128::from(after.frame) - i128::from(before.frame))
    }
}

/// Match picture cue starts and rehearsal marks by cue ID, kind and exact label.
/// Repeated labels within either take are reported as ambiguous.
pub fn compare_cue_timing<'a>(
    before: &'a [CuePoint],
    after: &'a [CuePoint],
) -> Vec<CueTimingChange<'a>> {
    let mut keys = BTreeMap::new();
    for (points, side) in [(before, 0), (after, 1)] {
        for point in points {
            let Some(picture) = &point.picture else {
                continue;
            };
            let (pair, ambiguous) = keys
                .entry((picture.cue.id.as_str(), point.kind, point.label.as_str()))
                .or_insert(([None; 2], false));
            *ambiguous |= pair[side].replace(picture).is_some();
        }
    }
    let mut changes: Vec<_> = keys
        .into_iter()
        .map(|((cue_id, kind, mark), ([before, after], ambiguous))| {
            use CueTimingStatus::*;
            let (status, before, after) = if ambiguous {
                (Ambiguous, None, None)
            } else {
                let status = match (before, after) {
                    (Some(a), Some(b)) if a.cue.rate != b.cue.rate => FrameRateChanged,
                    (Some(a), Some(b)) if a.frame != b.frame => Shifted,
                    (Some(_), Some(_)) => Unchanged,
                    (None, Some(_)) => Added,
                    _ => Removed,
                };
                (status, before, after)
            };
            CueTimingChange {
                cue_id,
                kind,
                mark,
                status,
                before,
                after,
            }
        })
        .collect();
    changes.sort_by_key(|row| {
        let frame = row
            .after
            .or(row.before)
            .map_or(u64::MAX, |point| point.frame);
        (row.cue_id, frame, row.kind, row.mark)
    });
    changes
}

/// Serialize both comparison clocks and the signed frame delta as UTF-8 CSV.
pub fn cue_timing_csv(changes: &[CueTimingChange<'_>], takes: Option<[&str; 2]>) -> String {
    let mut output = String::from("take_a,take_b,cue_id,kind,mark,status,fps_a,frame_a,timecode_a,fps_b,frame_b,timecode_b,delta_frames\r\n");
    let [before, after] = takes.unwrap_or_default().map(csv_text);
    for change in changes {
        write!(
            output,
            "{before},{after},{},{},{},{},",
            csv_text(change.cue_id),
            change.kind.as_str(),
            csv_text(change.mark),
            change.status.as_str()
        )
        .unwrap();
        for picture in [change.before, change.after] {
            if let Some(picture) = picture {
                write!(
                    output,
                    "{},{},{},",
                    picture.cue.rate,
                    picture.frame,
                    picture.timecode()
                )
                .unwrap();
            } else {
                output.push_str(",,,");
            }
        }
        if let Some(delta) = change.frame_delta() {
            write!(output, "{delta}").unwrap();
        }
        output.push_str("\r\n");
    }
    output
}

impl CuePointKind {
    pub fn as_str(self) -> &'static str {
        match self {
            Self::CueStart => "cue_start",
            Self::Rehearsal => "rehearsal",
        }
    }
}

#[derive(Debug)]
pub struct CuePoint {
    pub movement: usize,
    pub movement_name: String,
    pub kind: CuePointKind,
    pub label: String,
    pub bar: usize,
    /// One-based beat in the local meter, including exact subdivisions.
    pub beat: Fraction,
    pub movement_offset: Fraction,
    pub score_offset: Fraction,
    pub movement_seconds: f64,
    pub score_seconds: f64,
    pub picture: Option<PicturePosition>,
}

#[derive(Debug)]
pub struct PicturePosition {
    pub cue: Cue,
    /// Absolute non-drop picture frame. A mark within a frame uses that frame.
    pub frame: u64,
}

impl PicturePosition {
    pub fn timecode(&self) -> String {
        let rate = u64::from(self.cue.rate);
        let seconds = self.frame / rate;
        format!(
            "{:02}:{:02}:{:02}:{:02}",
            seconds / 3600,
            seconds / 60 % 60,
            seconds % 60,
            self.frame % rate
        )
    }
}

/// Collect cue starts and rehearsal marks in score order from an evaluated performance.
///
/// # Errors
/// Reports a bar grid outside the supported range or unrepresentable musical positions.
pub fn cue_points(
    performance: &Performance,
    movements: &[PerformanceMovement],
    only_movement: Option<usize>,
) -> Result<Vec<CuePoint>> {
    if let Some(number) = only_movement {
        if number == 0 || number > movements.len() {
            return Err(invalid(format!("No movement numbered {number}")));
        }
    }
    let mut clock = TempoClock {
        changes: performance.tempos.iter().peekable(),
        origin: ZERO,
        seconds: 0.0,
        micros: 500_000,
    };
    let mut result = Vec::new();
    let span = Span::single(Position::start());
    for (index, movement) in movements.iter().enumerate() {
        if only_movement.is_some_and(|number| number != index + 1) {
            continue;
        }
        if movement.cue.is_none() && movement.rehearsal_marks.is_empty() {
            continue;
        }
        let origin = clock.seconds_at(movement.range.start);
        let grid = measures(
            movement.range.end - movement.range.start,
            &movement.meter,
            movement.pickup,
            "Cue sheets are limited to 10,000 bars per movement",
        )?;
        let opening = movement
            .cue
            .iter()
            .map(|_| (ZERO, CuePointKind::CueStart, "Cue start"));
        let marks = movement
            .rehearsal_marks
            .iter()
            .flat_map(|(&offset, labels)| {
                labels
                    .iter()
                    .map(move |label| (offset, CuePointKind::Rehearsal, label.as_str()))
            });
        for (offset, kind, label) in opening.chain(marks) {
            let bar = grid
                .partition_point(|measure| measure.start <= offset)
                .max(1);
            let start = grid.get(bar - 1).map_or(ZERO, |measure| measure.start);
            let meter = movement
                .meter
                .range(..=start)
                .next_back()
                .map_or(4, |(_, &(_, unit))| unit);
            let beat =
                (Fraction::new(1, 1) + (offset - start) * Fraction::new(meter, 1)).checked(span)?;
            let score_offset = (movement.range.start + offset).checked(span)?;
            let score_seconds = clock.seconds_at(score_offset);
            let movement_seconds = (score_seconds - origin).max(0.0);
            let picture = movement.cue.as_ref().map(|cue| {
                let [h, m, s, f] = cue.clock.map(u64::from);
                let rate = u64::from(cue.rate);
                let base = (h * 3600 + m * 60 + s) * rate + f;
                // Match Studio's transport rounding at a floating-point frame boundary.
                let after = (movement_seconds * f64::from(cue.rate) + 1e-8).floor() as u64;
                PicturePosition {
                    cue: cue.clone(),
                    frame: base + after,
                }
            });
            result.push(CuePoint {
                movement: index + 1,
                movement_name: movement.name.clone(),
                kind,
                label: label.into(),
                bar,
                beat,
                movement_offset: offset,
                score_offset,
                movement_seconds,
                score_seconds,
                picture,
            });
        }
    }
    Ok(result)
}

struct TempoClock<'a> {
    changes: Peekable<btree_map::Iter<'a, Fraction, u32>>,
    origin: Fraction,
    seconds: f64,
    micros: u32,
}

impl TempoClock<'_> {
    fn seconds_at(&mut self, time: Fraction) -> f64 {
        while let Some((&at, &micros)) = self.changes.peek().copied().filter(|(at, _)| **at <= time)
        {
            self.seconds += self.segment(at);
            self.origin = at;
            self.micros = micros;
            self.changes.next();
        }
        self.seconds + self.segment(time)
    }

    fn segment(&self, end: Fraction) -> f64 {
        let whole_notes = |at: Fraction| f64::from(at.numerator) / f64::from(at.denominator);
        (whole_notes(end) - whole_notes(self.origin)) * (f64::from(self.micros) / 1_000_000.0 * 4.0)
    }
}

/// Serialize evaluated rows as UTF-8 CSV.
pub fn cue_sheet_csv(points: &[CuePoint], score: &str, take: Option<&str>) -> String {
    let mut output = String::from(
        "score,take,movement_number,movement,kind,mark,bar,beat,movement_whole_notes,score_whole_notes,movement_seconds,score_seconds,cue_id,cue_revision,picture_file,fps,picture_frame,timecode\r\n",
    );
    let score = csv_text(score);
    let take = csv_text(take.unwrap_or_default());
    for point in points {
        write!(
            output,
            "{score},{take},{},{},{},{},{},{},{},{},{:.9},{:.9},",
            point.movement,
            csv_text(&point.movement_name),
            point.kind.as_str(),
            csv_text(&point.label),
            point.bar,
            point.beat,
            point.movement_offset,
            point.score_offset,
            point.movement_seconds,
            point.score_seconds,
        )
        .unwrap();
        if let Some(picture) = &point.picture {
            write!(
                output,
                "{},{},{},{},{},{}\r\n",
                csv_text(&picture.cue.id),
                csv_text(&picture.cue.revision),
                csv_text(&picture.cue.picture),
                picture.cue.rate,
                picture.frame,
                picture.timecode(),
            )
            .unwrap();
        } else {
            output.push_str(",,,,,\r\n");
        }
    }
    output
}

pub(crate) fn csv_text(value: &str) -> String {
    // Keep source labels inert when a collaborator opens the CSV in a spreadsheet.
    let prefix = if value.starts_with(['\t', '\r', '\n'])
        || value.trim_start().starts_with(['=', '+', '-', '@'])
    {
        "'"
    } else {
        ""
    };
    format!("\"{prefix}{}\"", value.replace('"', "\"\""))
}
