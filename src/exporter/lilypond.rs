//! LilyPond export functionality for converting Carmen scores to LilyPond notation files.
//!
//! This module provides a comprehensive exporter that converts musical scores into
//! LilyPond format, a powerful music typesetting system. The exporter handles complex
//! musical notation including tuplets, ties across measure boundaries, multiple voices,
//! and various musical attributes.
//!
//! # Features
//!
//! - **Multi-staff scores**: Supports parts with multiple staves (e.g., piano)
//! - **Tuplet handling**: Automatic grouping and formatting of tuplets
//! - **Measure-aware tying**: Automatically ties notes that cross measure boundaries
//! - **Dynamic markings**: Converts dynamics to LilyPond markup
//! - **Articulations**: Supports staccato, accent, and tenuto markings
//! - **Metadata**: Includes title, composer, tempo, and time signature information
//!
//! # LilyPond Output Structure
//!
//! The generated LilyPond files follow this structure:
//! ```lilypond
//! \version "2.24.3"
//!
//! \header {
//!   title = "Song Title"
//!   composer = "Composer Name"
//! }
//!
//! \score {
//!   % Musical content with proper staff grouping
//!   \layout { }
//!   \midi { }
//! }
//! ```

mod context;
mod spectra;

use super::{
    dynamics::{self, Edge, Mark},
    Exporter,
};
use crate::common::fraction::Fraction;
use crate::core::context::{rehearsal_marks, timeline_settings, Hairpin, RehearsalMarks};
use crate::core::{
    Attribute, Chord, ContextChange, Duration, EventContent, MetadataKey, MetadataValue,
    MusicalEvent, Part, Pitch, Score, Staff, Timeline, Voice,
};
use crate::errors::{AddSpan, ErrorSource, Position, Result, Span};
use crate::performance::{timeline_tempos, TempoRamp};
use crate::spectra::notation::{for_part, Notation};
use context::{staff_commands, MeterMap, TempoMap};
use std::collections::{BTreeMap, BTreeSet};
use std::fmt::Write as _;
use std::io::Write;

fn quoted_text(text: &str) -> String {
    text.replace('\\', "\\\\")
        .replace('"', "\\\"")
        .replace('\r', "\\r")
        .replace('\n', "\\n")
}

fn heading(text: &str, font: Option<&str>, bold: bool) -> String {
    let text = quoted_text(text);
    match font {
        Some(family) => {
            let family = quoted_text(family);
            let weight = if bold { " Bold" } else { "" };
            format!(r#"\markup \override #'(font-name . "{family},{weight}") "{text}""#)
        }
        None => format!(r#""{text}""#),
    }
}

fn note_name(letter: char, accidentals: i8) -> String {
    let sign = if accidentals < 0 { "es" } else { "is" };
    format!(
        "{letter}{}",
        sign.repeat(accidentals.unsigned_abs() as usize)
    )
}

fn cent_alteration(pitch: &Pitch) -> i16 {
    i16::from(pitch.written().1) * 100 + pitch.cents()
}

fn collect_cent_alterations(event: &MusicalEvent, alterations: &mut BTreeSet<i16>) {
    let mut collect = |pitch: &Pitch| {
        let cents = cent_alteration(pitch);
        if cents % 50 != 0 {
            alterations.insert(cents);
        }
    };
    match &event.content {
        EventContent::Note(pitch) => collect(pitch),
        EventContent::Chord(chord) => chord.pitches.iter().for_each(collect),
        EventContent::Sequence(events) => {
            for event in events {
                collect_cent_alterations(event, alterations);
            }
        }
        EventContent::Rest => {}
    }
}

type Conductor<'a> = (TempoMap, &'a RehearsalMarks, Vec<TempoRamp>);

struct NotationMeter {
    repeat_bars: BTreeMap<Fraction, (bool, Option<u8>)>,
    voltas: BTreeMap<Fraction, Vec<&'static str>>,
    changes: MeterMap,
    pickup: Option<Fraction>,
    free_spans: Vec<std::ops::Range<Fraction>>,
    barlines: BTreeMap<Fraction, String>,
    length: Fraction,
}

fn measure_boundary(meters: &NotationMeter, time: Fraction) -> Result<Fraction> {
    use std::ops::Bound::{Excluded, Unbounded};

    let span = Span::single(Position::start());
    if let Some(free) = meters
        .free_spans
        .iter()
        .find(|range| range.start <= time && time < range.end)
    {
        let next_bar = meters
            .barlines
            .range((Excluded(time), Excluded(free.end)))
            .next()
            .map(|(&at, _)| at);
        return Ok(next_bar.unwrap_or(free.end));
    }
    if let Some(pickup) = meters.pickup.filter(|&end| time < end) {
        return Ok(pickup);
    }
    let next_free = meters
        .free_spans
        .iter()
        .find(|range| range.start > time)
        .map(|range| range.start);
    let next_change = meters
        .changes
        .range((Excluded(time), Unbounded))
        .next()
        .map(|(&time, _)| time);
    let (start, (num, den)) = meters
        .changes
        .range(..=time)
        .next_back()
        .map_or((Fraction::new(0, 1), (4, 4)), |(&start, &meter)| {
            (start, meter)
        });
    let start = meters.pickup.map_or(start, |pickup| start.max(pickup));
    let measure = Fraction::new(num, den);
    let elapsed = (time - start).checked(span)?;
    let index = (elapsed / measure).checked(span)?;
    let completed_measures = Fraction::new(index.numerator / index.denominator, 1);
    let next_bar = (start + measure * (completed_measures + 1)).checked(span)?;
    let mut boundary = next_change.map_or(next_bar, |change| change.min(next_bar));
    if let Some(free_start) = next_free {
        boundary = boundary.min(free_start);
    }
    Ok(boundary)
}

fn skip_duration(duration: Fraction) -> String {
    format!("s1*{}/{}", duration.numerator, duration.denominator)
}

fn with_voice_hairpins(
    music: String,
    above: bool,
    edges: &[Edge],
    end: Fraction,
) -> Result<String> {
    if edges.is_empty() {
        return Ok(music);
    }
    let span = Span::single(Position::start());
    let mut cursor = Fraction::new(0, 1);
    let direction = if above { "Up" } else { "Down" };
    let mut line = format!(r"<< {{ {music} }} \new Voice {{ \dynamic{direction}");
    if edges.iter().any(|edge| edge.mark != Mark::Relative) {
        line.push_str(r" \override Hairpin.minimum-length = #6 \override Hairpin.springs-and-rods = #ly:spanner::set-spacing-rods");
    }
    for (index, edge) in edges.iter().enumerate() {
        debug_assert!(cursor <= edge.at);
        if cursor < edge.at {
            write!(
                line,
                " {}",
                skip_duration((edge.at - cursor).checked(span)?)
            )
            .unwrap();
            cursor = edge.at;
        }
        match edge.mark {
            Mark::End(level) if edge.at < end => {
                write!(line, r" s1*0\{}", format!("{level:?}").to_ascii_lowercase()).unwrap();
            }
            Mark::End(_) | Mark::BeforeReset(_) => line.push_str(r" s1*0\!"),
            Mark::Relative if edge.kind == "stop" => line.push_str(r" s1*0\!"),
            Mark::Start(_) | Mark::Turn(_) | Mark::Relative => {
                let next = &edges[index + 1];
                debug_assert!(edge.at < next.at && next.at <= end);
                write!(
                    line,
                    " {}",
                    skip_duration((next.at - edge.at).checked(span)?)
                )
                .unwrap();
                if let Mark::Start(level) | Mark::Turn(level) = edge.mark {
                    write!(line, r" \{} ", format!("{level:?}").to_ascii_lowercase()).unwrap();
                    let arrival = match next.mark {
                        Mark::End(level) if next.at == end => Some(level),
                        Mark::BeforeReset(level) => Some(level),
                        _ => None,
                    };
                    if let Some(level) = arrival {
                        let name = format!("{level:?}").to_ascii_lowercase();
                        let reserve = 2 * name.len() + 1;
                        write!(line, r#"-\tweak minimum-length #{} -\tweak shorten-pair #(cons 0 {reserve}) -\tweak stencil #(carmen-arrival "{name}") "#, reserve + 7).unwrap();
                    }
                }
                line.push_str(if edge.kind == "crescendo" {
                    r"\<"
                } else {
                    r"\>"
                });
                cursor = next.at;
            }
        }
    }
    line.push_str(" } >>");
    Ok(line)
}

fn is_single_lilypond_duration(f: Fraction) -> bool {
    if f.numerator == 0 {
        return false;
    }
    for dots in 0..=4 {
        let multiplier = (1 << (dots + 1)) - 1;
        let num = f.denominator as u64 * multiplier as u64;
        let den = f.numerator as u64 * (1 << dots) as u64;
        if num.checked_rem(den) == Some(0) {
            let d = num / den;
            if d > 0 && d.is_power_of_two() {
                return true;
            }
        }
    }
    false
}

fn decompose_lilypond_duration(total: Fraction, is_rest: bool) -> Option<Vec<Fraction>> {
    if total.numerator == 0 || !total.denominator.is_power_of_two() {
        return None;
    }
    let max_dots = if is_rest { 1 } else { 2 };
    let mut candidates = Vec::new();
    for power in 0..=8 {
        let base = Fraction::new(1, 1 << power);
        for dots in (0..=max_dots).rev() {
            let d = base.with_dots(dots);
            if d.denominator != 0 && d <= Fraction::new(1, 1) {
                candidates.push(d);
            }
        }
    }
    candidates.sort_by(|a, b| b.cmp(a));
    let mut rem = total;
    let mut out = Vec::new();
    while rem.numerator > 0 {
        let next = *candidates.iter().find(|&&c| c <= rem)?;
        out.push(next);
        rem -= next;
        if out.len() > 64 {
            return None;
        }
    }
    Some(out)
}

fn split_tail_attrs(event: &mut MusicalEvent, is_last: bool) {
    event.attributes.retain(|attr| match attr {
        Attribute::XNotehead | Attribute::StaffUp | Attribute::StaffDown => true,
        Attribute::PedalUp | Attribute::SlurEnd | Attribute::Fermata => is_last,
        _ => false,
    });
    event.dynamic = None;
}

/// Recursively flatten nested musical event sequences into a linear sequence.
///
/// This function takes a slice of musical events that may contain nested sequences
/// and flattens them into a single linear sequence. It properly handles timing
/// offsets and preserves musical attributes and dynamics from parent events.
///
/// # Arguments
///
/// * `events` - The events to flatten, which may contain nested sequences
///
/// # Returns
///
/// A vector of flattened musical events with properly calculated offsets
///
/// # Behavior
///
/// - Recursively processes `EventContent::Sequence` events
/// - Calculates cumulative offsets for nested events
/// - Preserves dynamics and attributes from parent sequence events
/// - Merges attributes without duplication
pub(super) fn flatten_events(events: &[MusicalEvent]) -> Vec<MusicalEvent> {
    events
        .iter()
        .flat_map(|event| {
            if let EventContent::Sequence(inner_events) = &event.content {
                if inner_events.is_empty() {
                    return Vec::new();
                }

                let mut flattened_inner = flatten_events(inner_events);
                if flattened_inner.is_empty() {
                    return Vec::new();
                }

                // Set cumulative offsets for the flattened inner events
                let mut current_offset = event.offset;
                for inner in &mut flattened_inner {
                    inner.offset = current_offset;
                    current_offset += inner.duration.fraction;
                }

                flattened_inner[0].dynamic = flattened_inner[0].dynamic.or(event.dynamic);
                if !event.attributes.is_empty() {
                    let mut new_attrs = event.attributes.clone();
                    for attr in &flattened_inner[0].attributes {
                        if !new_attrs.contains(attr) {
                            new_attrs.push(attr.clone());
                        }
                    }
                    flattened_inner[0].attributes = new_attrs;
                }
                flattened_inner
            } else {
                vec![event.clone()]
            }
        })
        .collect()
}

/// LilyPond format exporter for converting musical scores to LilyPond notation files.
///
/// This exporter generates LilyPond files (.ly) that can be processed by the LilyPond
/// typesetting system to create high-quality sheet music. It handles complex musical
/// notation including multiple staves, voices, tuplets, ties, and articulations.
pub struct LilyPondExporter {}

impl Exporter for LilyPondExporter {
    fn export(&self, score: &Score, writer: &mut dyn Write) -> Result<()> {
        self.export_with_heading_font(score, writer, None)
    }

    fn file_extension(&self) -> &'static str {
        "ly"
    }

    fn format_name(&self) -> &'static str {
        "LilyPond"
    }
}

impl LilyPondExporter {
    /// Export notation with an optional heading family for scores without a font declaration.
    ///
    /// An explicit `@heading_font` in the score takes precedence. Pass `None` to use LilyPond's
    /// default headings when the score leaves them unspecified.
    /// # Errors
    /// Returns an error if the score cannot be engraved or the writer fails.
    pub fn export_with_heading_font(
        &self,
        score: &Score,
        writer: &mut dyn Write,
        fallback: Option<&str>,
    ) -> Result<()> {
        score
            .total_duration()
            .checked(Span::single(Position::start()))?;
        let formatted_score = self.format_score(score, fallback)?;
        writer.write_all(formatted_score.as_bytes()).map_err(|e| {
            ErrorSource::Runtime(format!("Failed to write to output: {e}"))
                .with_span(Span::single(Position::start()))
        })?;
        Ok(())
    }

    /// Private engraving input and a side table keyed by numbered diamond stencils.
    /// Only for a local preview; use `export_with_heading_font` for all deliveries.
    ///
    /// # Errors
    /// Returns an error for invalid scores or an oversized preview map.
    #[cfg(not(target_arch = "wasm32"))]
    pub fn preview_json(&self, score: &Score, fallback: Option<&str>) -> Result<String> {
        score
            .total_duration()
            .checked(Span::single(Position::start()))?;
        let mut preview = spectra::Preview::default();
        let source = self.format_with_preview(score, fallback, Some(&mut preview))?;
        Ok(serde_json::json!({"source": source, "points": preview.points}).to_string())
    }

    /// Format a complete musical score as a LilyPond file.
    ///
    /// This is the main formatting method that converts a Carmen score into a complete
    /// LilyPond file with proper version header, metadata, and musical content.
    ///
    /// # Arguments
    ///
    /// * `score` - The musical score to format
    ///
    /// # Returns
    ///
    /// A formatted LilyPond file as a string, or an error if formatting fails
    fn format_score(&self, score: &Score, fallback: Option<&str>) -> Result<String> {
        self.format_with_preview(score, fallback, None)
    }

    fn format_with_preview(
        &self,
        score: &Score,
        fallback: Option<&str>,
        mut preview: Option<&mut spectra::Preview>,
    ) -> Result<String> {
        let mut output = String::new();

        // LilyPond version declaration
        output.push_str("\\version \"2.24.3\"\n\n");

        let mut alterations = BTreeSet::new();
        let mut targets = false;
        for (timeline, _) in score.timelines() {
            for part in &timeline.parts {
                targets |= part
                    .context_changes
                    .iter()
                    .chain(part.staves.iter().flat_map(|s| &s.context_changes))
                    .any(|change| matches!(change.value, MetadataValue::TargetHairpin(_)));
                let voices = part.staves.iter().flat_map(|staff| &staff.voices);
                let events = part
                    .events
                    .iter()
                    .chain(voices.flat_map(|voice| &voice.events));
                for event in events {
                    collect_cent_alterations(event, &mut alterations);
                }
            }
        }
        if targets {
            output.push_str(include_str!("lilypond/arrival.ly"));
        }
        if !alterations.is_empty() {
            output.push_str("#(define carmen-cent-alterations '(");
            for cents in &alterations {
                write!(output, "{cents} ").unwrap();
            }
            output.push_str("))\n");
            output.push_str(include_str!("lilypond/cent_accidentals.ly"));
            output.push_str(
                "\n% Use carmen --export midi for independent microtonal pitch bends.\n\n",
            );
        }

        if let Some(MetadataValue::Page(paper, landscape, points)) = score
            .context_changes
            .iter()
            .rev()
            .find(|change| change.key == MetadataKey::Page)
            .map(|change| &change.value)
        {
            let orientation = if *landscape { "landscape" } else { "" };
            writeln!(
                output,
                "#(set-default-paper-size \"{}{orientation}\")",
                paper.name()
            )
            .unwrap();
            writeln!(output, "#(set-global-staff-size {points})\n").unwrap();
        }

        let heading_font = score
            .context_changes
            .iter()
            .rev()
            .find_map(|change| match (&change.key, &change.value) {
                (MetadataKey::HeadingFont, MetadataValue::String(family)) => Some(family.as_str()),
                _ => None,
            })
            .or(fallback)
            .filter(|family| !family.eq_ignore_ascii_case("default"));

        // Header section with metadata
        output.push_str("\\header {\n");
        let title = score
            .context_changes
            .iter()
            .find_map(|change| match (&change.key, &change.value) {
                (crate::core::MetadataKey::Title, crate::core::MetadataValue::String(value)) => {
                    Some(value.as_str())
                }
                _ => None,
            })
            .or(score.name.as_deref());
        if let Some(title) = title {
            writeln!(output, "  title = {}", heading(title, heading_font, true)).unwrap();
        }
        if let Some(composer) = score
            .context_changes
            .iter()
            .find(|c| c.key == crate::core::MetadataKey::Composer)
        {
            if let crate::core::MetadataValue::String(s) = &composer.value {
                output.push_str(&format!("  composer = \"{}\"\n", quoted_text(s)));
            }
        }
        output.push_str("}\n\n");

        if score.timelines().next().is_none() {
            output.push_str(&self.format_score_block(
                None,
                &score.context_changes,
                None,
                heading_font,
                true,
                &[],
                None,
            )?);
        }
        let mut written_offset = Fraction::new(0, 1);
        let mut included_spectra = false;
        for (timeline, movement) in score.timelines() {
            let mut context = score.context_changes.clone();
            if let Some(movement) = movement {
                context.extend(movement.context_changes.iter().cloned());
            }
            let length = timeline.total_duration();
            let notation: Vec<_> = timeline
                .parts
                .iter()
                .map(|part| for_part(part, written_offset, length))
                .collect();
            if !included_spectra && notation.iter().any(Option::is_some) {
                output.push_str(include_str!("lilypond/spectra.ly"));
                if preview.is_some() {
                    output.push_str(include_str!("lilypond/preview.ly"));
                }
                included_spectra = true;
            }
            output.push_str(&self.format_score_block(
                Some(timeline),
                &context,
                movement.and_then(|m| m.name.as_deref()),
                heading_font,
                alterations.is_empty(),
                &notation,
                preview.as_deref_mut(),
            )?);
            written_offset += length;
        }

        Ok(output)
    }

    #[allow(clippy::too_many_arguments)]
    fn format_score_block(
        &self,
        timeline: Option<&Timeline>,
        context: &[ContextChange],
        name: Option<&str>,
        heading_font: Option<&str>,
        midi: bool,
        notation: &[Option<Notation<'_>>],
        preview: Option<&mut spectra::Preview>,
    ) -> Result<String> {
        let mut output = String::from("\\score {\n");
        if let Some(timeline) = timeline {
            output.push_str(&self.format_timeline(timeline, context, 1, notation, preview)?);
        }
        if let Some(name) = name {
            writeln!(
                output,
                "  \\header {{ piece = {} }}",
                heading(name, heading_font, false)
            )
            .unwrap();
        }

        // Staff names repeat on later systems, which otherwise have no indentation.
        if notation.iter().any(Option::is_some) {
            output.push_str(spectra::LAYOUT);
        } else if timeline.is_some_and(|timeline| timeline.parts.len() > 1) {
            output.push_str("  \\layout { short-indent = 15\\mm }\n");
        } else {
            output.push_str("  \\layout { }\n");
        }
        if midi {
            output.push_str("  \\midi { }\n");
        }
        output.push_str("}\n");

        Ok(output)
    }

    /// Format a timeline containing multiple musical parts.
    ///
    /// Generates LilyPond notation for a timeline, which may contain multiple parts
    /// that need to be grouped appropriately (using `<<` `>>` brackets for simultaneous parts).
    ///
    /// # Arguments
    ///
    /// * `timeline` - The timeline containing musical parts
    /// * `parent_context` - Context changes from parent scope
    /// * `indent_level` - Current indentation level for formatting
    ///
    /// # Returns
    ///
    /// Formatted LilyPond notation for the timeline
    fn format_timeline(
        &self,
        timeline: &Timeline,
        parent_context: &[ContextChange],
        indent_level: usize,
        notation: &[Option<Notation<'_>>],
        mut preview: Option<&mut spectra::Preview>,
    ) -> Result<String> {
        let indent = "  ".repeat(indent_level);
        let mut output = String::new();

        if timeline.parts.is_empty() {
            return Ok(output);
        }

        // Use double angle brackets for multiple simultaneous parts
        let use_double_angle = timeline.parts.len() > 1;
        if use_double_angle {
            output.push_str(&format!("{indent}<<\n"));
        }

        let context: Vec<_> = parent_context
            .iter()
            .chain(&timeline.context_changes)
            .cloned()
            .collect();
        let marks = rehearsal_marks(timeline, &context)?;
        let length = timeline
            .total_duration()
            .checked(Span::single(Position::start()))?;
        let (tempo, ramps) = timeline_tempos(timeline, &context, length)?;
        let meters = timeline_settings(timeline, &context, "time signatures", |change| {
            match (&change.key, &change.value) {
                (MetadataKey::TimeSignature, MetadataValue::TimeSignature(n, d)) => Some((*n, *d)),
                _ => None,
            }
        })?;
        if meters.values().any(|&(n, d)| n == 0 || d == 0) {
            return Err(
                ErrorSource::Music("Time signature must have positive terms".into())
                    .with_span(Span::single(Position::start())),
            );
        }
        let pickup = crate::core::context::timeline_pickup(timeline, &context, &meters)?;
        let mut repeat_bars = BTreeMap::<_, (bool, Option<u8>)>::new();
        let repeats = crate::core::context::repeat_ranges(&context, length, &meters, pickup)?;
        let endings =
            crate::core::context::volta_ranges(&context, &repeats, length, &meters, pickup)?;
        let mut voltas = BTreeMap::<_, Vec<_>>::new();
        for (middle, (start, end)) in endings {
            voltas.entry(start).or_default().push(r#"(volta "1.")"#);
            voltas
                .entry(middle)
                .or_default()
                .extend([r"(volta #f)", r#"(volta "2.")"#]);
            voltas.entry(end).or_default().push(r"(volta #f)");
        }
        for (range, plays) in repeats {
            repeat_bars.entry(range.start).or_default().0 = true;
            repeat_bars.entry(range.end).or_default().1 = Some(plays);
        }
        let free_spans = crate::core::context::free_meter_spans(timeline, &context, length);
        let barlines = crate::core::context::barlines(timeline, &context);
        let meters = NotationMeter {
            repeat_bars,
            voltas,

            changes: meters,
            pickup,
            free_spans,
            barlines,
            length,
        };
        let restarts = if notation.iter().any(Option::is_some) {
            spectra::restarts(timeline, &meters, &tempo, &marks, &ramps)
        } else {
            BTreeMap::new()
        };
        let mut conductor = Some((tempo, &marks, ramps));
        for (part_index, (part, notation)) in timeline.parts.iter().zip(notation).enumerate() {
            let engravers = spectra::engravers(
                notation.as_ref(),
                &meters,
                &restarts,
                preview.as_deref_mut(),
            )?;
            output.push_str(&self.format_part(
                part,
                part_index + 1,
                &context,
                &mut conductor,
                &meters,
                &engravers,
                indent_level + 1,
            )?);
        }

        if use_double_angle {
            output.push_str(&format!("{indent}>>\n"));
        }

        Ok(output)
    }

    /// Format a musical part, which may contain multiple staves.
    ///
    /// Handles the conversion of a musical part to LilyPond notation, including
    /// staff grouping (GrandStaff for multi-staff parts), instrument names,
    /// and context-specific settings like time signature engravers.
    ///
    /// # Arguments
    ///
    /// * `part` - The musical part to format
    /// * `parent_context` - Context changes from parent scope
    /// * `conductor` - Shared tempos and rehearsal marks consumed by the first staff
    /// * `indent_level` - Current indentation level for formatting
    ///
    /// # Returns
    ///
    /// Formatted LilyPond notation for the part
    #[allow(clippy::too_many_arguments)]
    fn format_part(
        &self,
        part: &Part,
        part_index: usize,
        parent_context: &[ContextChange],
        conductor: &mut Option<Conductor<'_>>,
        meters: &NotationMeter,
        spectra: &spectra::Engravers,
        indent_level: usize,
    ) -> Result<String> {
        let indent = "  ".repeat(indent_level);
        let mut output = String::new();

        // Add comment identifying the part
        output.push_str(&format!(
            "{}% Part: {}\n",
            indent,
            part.name
                .as_deref()
                .unwrap_or("Unnamed")
                .replace(['\n', '\r'], " ")
        ));

        // Choose appropriate staff container based on number of staves
        let direct_staff = (!part.events.is_empty()).then(|| {
            Staff::new(1).add_voice(Voice {
                events: part.events.clone(),
            })
        });
        let mut staves = direct_staff.iter().chain(&part.staves);
        let staff_count = part.staves.len() + usize::from(direct_staff.is_some());
        let multiple_staves = staff_count > 1;
        let staff_container = if multiple_staves {
            "GrandStaff" // For multi-staff instruments like piano
        } else {
            "Staff" // For single-staff instruments
        };
        let mut staff_line = format!("{indent} \\new {staff_container} ");

        let name_to_use = part.instrument.as_deref().or(part.name.as_deref());

        // Build the 'with' block content for staff customization
        let mut with_block_content = String::new();
        if let Some(instrument_name) = name_to_use {
            let short_name = instrument_name
                .split_whitespace()
                .next()
                .unwrap_or(instrument_name);
            with_block_content.push_str(&format!(
                "instrumentName = #\"{}\" shortInstrumentName = #\"{}\" ",
                quoted_text(instrument_name),
                quoted_text(short_name)
            ));
        }

        let staff_engravers = |staff_number, engravers: &mut String| {
            if meters.changes.is_empty() && meters.pickup.is_none() {
                engravers.push_str("\\remove \"Time_signature_engraver\" ");
            }
            if staff_number == 1 {
                engravers.push_str(&spectra.above);
            }
            if staff_number == staff_count {
                engravers.push_str(&spectra.below);
            }
        };
        if !multiple_staves {
            staff_engravers(1, &mut with_block_content);
        }

        if !with_block_content.is_empty() {
            staff_line.push_str(&format!("\\with {{ {with_block_content} }} "));
        }

        output.push_str(&staff_line);
        output.push_str("{\n");
        let transposition = part
            .instrument_transposition()
            .map(|(diatonic, chromatic)| {
                let step = diatonic.rem_euclid(7) as usize;
                let octave = diatonic.div_euclid(7);
                let natural = 12 * octave + [0, 2, 4, 5, 7, 9, 11][step];
                let pitch = Pitch::from_note_name(
                    ["c", "d", "e", "f", "g", "a", "b"][step],
                    i32::from(chromatic - natural),
                    4 + octave,
                )
                .map_err(|error| error.with_span(Span::single(Position::start())))?;
                Ok::<_, crate::errors::CarmenError>(format!(
                    "\\transposition {}",
                    self.format_pitch(&pitch)?
                ))
            })
            .transpose()?;

        let context: Vec<_> = parent_context
            .iter()
            .cloned()
            .chain(part.context_changes.iter().map(|change| ContextChange {
                time_offset: part.offset + change.time_offset,
                ..change.clone()
            }))
            .collect();

        if multiple_staves {
            output.push_str(&format!("{indent}  <<\n"));
            for (staff_idx, staff) in staves.enumerate() {
                let staff_number = staff_idx + 1;
                let mut engravers = String::new();
                staff_engravers(staff_number, &mut engravers);
                if !engravers.is_empty() {
                    engravers = format!("\\with {{ {engravers}}} ");
                }
                output.push_str(&format!(
                    "{} \\new Staff = \"p{part_index}_s{staff_number}\" {engravers}{{\n",
                    "  ".repeat(indent_level + 2)
                ));
                if let Some(command) = &transposition {
                    writeln!(output, "{indent}    {command}").unwrap();
                }
                output.push_str(&self.format_staff_internals(
                    staff,
                    &context,
                    conductor.take(),
                    meters,
                    part.offset..meters.length,
                    Some((part_index, staff_number, staff_count)),
                    indent_level + 3,
                )?);
                output.push_str(&format!("{} }}\n", "  ".repeat(indent_level + 2)));
            }
            output.push_str(&format!("{indent}  >>\n"));
        } else if let Some(staff) = staves.next() {
            if let Some(command) = &transposition {
                writeln!(output, "{indent}  {command}").unwrap();
            }
            output.push_str(&self.format_staff_internals(
                staff,
                &context,
                conductor.take(),
                meters,
                part.offset..meters.length,
                None,
                indent_level + 1,
            )?);
        }

        output.push_str(&format!("{indent}}}\n"));
        Ok(output)
    }

    /// Format the internal content of a musical staff.
    ///
    /// Handles the formatting of staff-specific content including clef, tempo,
    /// time signature, and voice content. Also manages multi-voice notation
    /// using LilyPond's voice separation syntax.
    ///
    /// # Arguments
    ///
    /// * `staff` - The staff to format
    /// * `parent_context` - Context changes from parent scope
    /// * `conductor` - Shared tempos and rehearsal marks when this is the first staff
    /// * `indent_level` - Current indentation level for formatting
    ///
    /// # Returns
    ///
    /// Formatted LilyPond notation for the staff internals
    #[allow(clippy::too_many_arguments)]
    fn format_staff_internals(
        &self,
        staff: &Staff,
        parent_context: &[ContextChange],
        conductor: Option<Conductor<'_>>,
        meters: &NotationMeter,
        bounds: std::ops::Range<Fraction>,
        cross_staff: Option<(usize, usize, usize)>,
        indent_level: usize,
    ) -> Result<String> {
        let indent = "  ".repeat(indent_level);
        let mut output = String::new();
        let offset = bounds.start;
        let context: Vec<_> = parent_context
            .iter()
            .cloned()
            .chain(staff.context_changes.iter().map(|change| ContextChange {
                time_offset: offset + change.time_offset,
                ..change.clone()
            }))
            .collect();
        let emit_meter = conductor.is_some().then_some(&meters.changes);
        if emit_meter.is_some()
            && meters.changes.is_empty()
            && meters.pickup.is_none()
            && meters.free_spans.is_empty()
        {
            writeln!(output, "{indent}  \\set Timing.measureBarType = #'()").unwrap();
            writeln!(
                output,
                "{indent}  \\set Timing.forbidBreakBetweenBarLines = ##f"
            )
            .unwrap();
        }
        let (tempos, rehearsal, tempo_ramps) = conductor.map_or(
            (TempoMap::new(), None, Vec::new()),
            |(tempos, marks, ramps)| (tempos, Some(marks), ramps),
        );
        let mut commands = staff_commands(&context, tempos, emit_meter)?;
        if emit_meter.is_some() {
            for (&at, marks) in &meters.voltas {
                commands.entry(at).or_default().push(format!(
                    r"\set Score.repeatCommands = #'({})",
                    marks.join(" ")
                ));
            }
            for (&at, &(opens, closes)) in &meters.repeat_bars {
                let bar = match (opens, closes) {
                    (true, Some(_)) => ":|.|:",
                    (false, Some(_)) => ":|.",
                    _ => ".|:",
                };
                let tokens = commands.entry(at).or_default();
                tokens.push(format!(r#"\bar "{bar}""#));
                if let Some(plays @ 3..=8) = closes {
                    tokens.push(format!(r#"s1*0^\markup \small "{plays} times""#));
                }
            }
            for free in &meters.free_spans {
                // Suppress any default \time emitted at the start of a free-meter span.
                if let Some(list) = commands.get_mut(&free.start) {
                    list.retain(|cmd| !cmd.starts_with("\\time "));
                }
                commands
                    .entry(free.start)
                    .or_default()
                    .push("\\cadenzaOn".to_string());
                if free.end < meters.length {
                    let tokens = commands.entry(free.end).or_default();
                    let off = if meters.barlines.contains_key(&free.end) {
                        "\\cadenzaOff"
                    } else {
                        "\\cadenzaOff \\bar \"|\""
                    };
                    tokens.insert(0, off.to_string());
                }
            }
            for (&at, kind) in &meters.barlines {
                let ly_bar = match kind.as_str() {
                    "|" => "|",
                    "||" => "||",
                    "|." => "|.",
                    "dashed" => "!",
                    "dotted" => ";",
                    _ => "|",
                };
                commands
                    .entry(at)
                    .or_default()
                    .push(format!(r#"\bar "{ly_bar}""#));
            }
        }

        if let Some(changes) = emit_meter {
            let zero = Fraction::new(0, 1);
            if let Some(pickup) = meters.pickup {
                commands
                    .entry(Fraction::new(0, 1))
                    .or_default()
                    .push(format!(
                        "\\partial 1*{}/{}",
                        pickup.numerator, pickup.denominator
                    ));
            }
            let span = Span::single(Position::start());
            let pickup = meters.pickup.unwrap_or(zero);
            let mut origin = pickup;
            let mut previous = Fraction::new(1, 1);
            for (&at, &(numerator, denominator)) in changes {
                let follows_free = meters
                    .free_spans
                    .iter()
                    .any(|r| r.start < at && at <= r.end);
                if at > origin && !follows_free {
                    let elapsed = (at - origin).checked(span)?;
                    let bars = (elapsed / previous).checked(span)?;
                    let start =
                        (origin + previous * (bars.numerator / bars.denominator)).checked(span)?;
                    let remainder = (at - start).checked(span)?;
                    if remainder != zero {
                        commands.entry(start).or_default().push(format!(
                            "\\partial 1*{}/{}",
                            remainder.numerator, remainder.denominator
                        ));
                    }
                }
                origin = at.max(pickup);
                previous = Fraction::new(numerator, denominator);
            }
        }
        for (&at, labels) in rehearsal.into_iter().flatten() {
            for label in labels {
                commands
                    .entry(at)
                    .or_default()
                    .push(format!("\\mark \\markup \\box \"{}\"", quoted_text(label)));
            }
        }
        let zero = Fraction::new(0, 1);
        if let Some(initial) = commands.remove(&zero) {
            for command in initial {
                output.push_str(&format!("{indent}  {command}\n"));
            }
        }
        let mut voice_pins = Vec::with_capacity(staff.voices.len());
        voice_pins.resize_with(staff.voices.len(), Vec::new);
        for pin in crate::core::context::resolved_hairpins(
            context.iter().map(|change| (change, zero)),
            bounds.end,
        )? {
            if let Some(index) = dynamics::voice(&pin) {
                let pins = voice_pins.get_mut(index).ok_or_else(|| {
                    crate::performance::invalid(format!(
                        "LilyPond hairpin at {} targets a missing voice",
                        pin.range.start
                    ))
                })?;
                pins.push(pin);
                continue;
            }
            commands
                .entry(pin.range.start)
                .or_default()
                .push(if pin.crescendo { r"s1*0\<" } else { r"s1*0\>" }.into());
            commands
                .entry(pin.range.end)
                .or_default()
                .push(r"s1*0\!".into());
        }
        for (range, octaves) in crate::core::context::ottavas(
            context.iter().map(|change| (change, Fraction::new(0, 1))),
            bounds.end,
        )? {
            commands
                .entry(range.start)
                .or_default()
                .push(format!("\\ottava #{octaves}"));
            commands
                .entry(range.end)
                .or_default()
                .push("\\ottava #0".into());
        }
        let has_ramps = !tempo_ramps.is_empty();
        let timed = !commands.is_empty() || has_ramps;
        let staff_end =
            (offset + staff.total_duration()).checked(Span::single(Position::start()))?;
        let elapsed = commands
            .last_key_value()
            .map_or(staff_end, |(&at, _)| at.max(staff_end));
        if timed {
            // A parallel stream can change context while a voice is resting or holding a note.
            output.push_str(&format!("{indent}  <<\n"));
            if !commands.is_empty() {
                output.push_str(&format!("{indent}    {{"));
                let mut cursor = zero;
                for (time, commands) in commands {
                    let skip =
                        skip_duration((time - cursor).checked(Span::single(Position::start()))?);
                    output.push_str(&format!(" {skip} {}", commands.join(" ")));
                    cursor = time;
                }
                output.push_str(" }\n");
            }
            if has_ramps {
                output.push_str(&format!("{indent}    {{"));
                let mut cursor = zero;
                let span = Span::single(Position::start());
                for ramp in tempo_ramps {
                    let range = ramp.range;
                    if range.start > cursor {
                        let skip = skip_duration((range.start - cursor).checked(span)?);
                        output.push_str(&format!(" {skip}"));
                    }
                    let dur = (range.end - range.start).checked(span)?;
                    let first = (dur * Fraction::new(3, 4)).checked(span)?;
                    let rest = (dur - first).checked(span)?;
                    if !ramp.label.is_empty() {
                        output.push_str(&format!(
                            " \\once \\override TextSpanner.bound-details.left.text = \\markup \\italic \"{} \"",
                            quoted_text(&ramp.label)
                        ));
                    }
                    output.push_str(&format!(
                        " {}\\startTextSpan {}\\stopTextSpan",
                        skip_duration(first),
                        skip_duration(rest)
                    ));
                    cursor = range.end;
                }
                output.push_str(" }\n");
            }
        }

        let music_indent = "  ".repeat(indent_level + 1 + usize::from(timed));
        // Begin absolute pitch notation block
        output.push_str(&format!("{music_indent}\\absolute {{\n"));
        let inner_indent = format!("{music_indent}  ");

        // Handle multiple voices with proper voice separation
        if staff.voices.len() > 1 {
            output.push_str(&format!("{inner_indent}<<\n"));
            for (i, voice) in staff.voices.iter().enumerate() {
                let music = self.format_musical_sequence(
                    &voice.events,
                    meters,
                    offset,
                    cross_staff,
                    &voice_pins[i],
                    i % 2 == 0,
                )?;
                output.push_str(&format!("{inner_indent}  {{ {music} }}\n"));
                // Add voice separator except after the last voice
                if i < staff.voices.len() - 1 {
                    output.push_str(&format!("{inner_indent}  \\\\\n"));
                }
            }
            output.push_str(&format!("{inner_indent}>>\n"));
        } else if let Some(voice) = staff.voices.first() {
            let music_string = self.format_musical_sequence(
                &voice.events,
                meters,
                offset,
                cross_staff,
                &voice_pins[0],
                false,
            )?;
            output.push_str(&format!("{}{}\n", inner_indent, music_string.trim()));
        }

        output.push_str(&format!("{music_indent}}}\n"));
        if timed {
            output.push_str(&format!("{indent}  >>\n"));
        }
        if elapsed < bounds.end {
            let tail = (bounds.end - elapsed).checked(Span::single(Position::start()))?;
            writeln!(output, "{indent}  {}", skip_duration(tail)).unwrap();
        }
        if bounds.end.numerator > 0
            && meters
                .repeat_bars
                .get(&bounds.end)
                .is_none_or(|(_, closes)| closes.is_none())
        {
            writeln!(output, "{indent}  \\bar \"|.\"").unwrap();
        }
        Ok(output)
    }

    /// Segment events into groups based on tuplet boundaries.
    ///
    /// This function groups musical events that should be formatted together,
    /// particularly for tuplet notation. Events are grouped when they share
    /// the same tuplet ratio and fit within tuplet duration boundaries.
    ///
    /// # Arguments
    ///
    /// * `events` - Events with tie information to segment
    ///
    /// # Returns
    ///
    /// A vector of event groups, where each group represents events that
    /// should be formatted together (e.g., within the same tuplet)
    fn segment_events<'a>(
        &self,
        events: &'a [(MusicalEvent, bool)],
    ) -> Vec<Vec<&'a (MusicalEvent, bool)>> {
        let mut groups: Vec<Vec<&'a (MusicalEvent, bool)>> = Vec::new();
        if events.is_empty() {
            return groups;
        }

        let mut current_group: Vec<&'a (MusicalEvent, bool)> = Vec::new();
        let mut current_tuplet_duration = Fraction::new(0, 1);
        let mut tuplet_total_duration = None;

        for event_tuple in events {
            let (event, _) = event_tuple;
            let event_tuplet_info = event.duration.to_tuplet_info();

            // Check if we need to start a new group
            if !current_group.is_empty() {
                let (last_event_in_group, _) = current_group.last().unwrap();
                let last_tuplet_info = last_event_in_group.duration.to_tuplet_info();

                let mut split = false;

                // Compare tuplet ratios to determine if this event belongs in the same group
                let last_ratio = last_tuplet_info
                    .as_ref()
                    .map(|i| (i.tuplet_number, i.normal_number));
                let current_ratio = event_tuplet_info
                    .as_ref()
                    .map(|i| (i.tuplet_number, i.normal_number));

                if current_ratio != last_ratio
                    || event.offset
                        > last_event_in_group.offset + last_event_in_group.duration.fraction
                {
                    split = true;
                } else if let Some(total_dur) = tuplet_total_duration {
                    // Split if we've exceeded the tuplet duration
                    if current_tuplet_duration >= total_dur {
                        split = true;
                    }
                }

                if split {
                    groups.push(std::mem::take(&mut current_group));
                    current_tuplet_duration = Fraction::new(0, 1);
                    tuplet_total_duration = None;
                }
            }

            // Initialize tuplet tracking for new groups
            if current_group.is_empty() {
                if let Some(info) = &event_tuplet_info {
                    let tuplet_unit_duration = info.tuplet_duration();
                    tuplet_total_duration = Some(tuplet_unit_duration * info.tuplet_number);
                }
            }

            // Track cumulative duration within tuplets
            if event_tuplet_info.is_some() {
                current_tuplet_duration += event.duration.fraction;
            }

            current_group.push(event_tuple);
        }

        if !current_group.is_empty() {
            groups.push(current_group);
        }

        groups
    }

    /// Process events to add ties where necessary.
    ///
    /// This function handles two types of tie insertion:
    /// 1. **Measure ties**: Notes that cross measure boundaries are split and tied
    /// 2. **Tuplet ties**: Notes that extend beyond tuplet boundaries are split and tied
    ///
    /// The function ensures that the resulting notation follows LilyPond conventions
    /// for proper measure organization and tuplet grouping.
    ///
    /// # Arguments
    ///
    /// * `events` - The musical events to process
    /// * `time_signature` - Optional time signature for measure boundary calculations
    ///
    /// # Returns
    ///
    /// A vector of events with tie information, where the boolean indicates
    /// whether the event should be tied to the next event
    fn tie_events(
        &self,
        events: Vec<MusicalEvent>,
        meters: &NotationMeter,
        offset: Fraction,
    ) -> Result<Vec<(MusicalEvent, bool)>> {
        let span = Span::single(Position::start());
        let mut processed_events = Vec::new();
        let mut splits = 0;
        for mut event in events {
            event.offset = (event.offset + offset).checked(span)?;
            event.duration.fraction.checked(span)?;
            let is_rest = matches!(event.content, EventContent::Rest);
            let explicit_tie = !is_rest && event.attributes.contains(&Attribute::Tie);
            let end = (event.offset + event.duration.fraction).checked(span)?;
            let mut raw_pieces: Vec<MusicalEvent> = Vec::new();
            if !meters.changes.is_empty()
                || meters.pickup.is_some()
                || !meters.free_spans.is_empty()
                || !meters.barlines.is_empty()
            {
                loop {
                    let boundary = measure_boundary(meters, event.offset)?;
                    if end <= boundary {
                        break;
                    }
                    splits += 1;
                    if splits > 1_000_000 {
                        return Err(ErrorSource::Music(
                            "Too many note splits at barlines in one voice".into(),
                        )
                        .with_span(span));
                    }
                    let mut fragment = event.clone();
                    fragment.duration.fraction = (boundary - event.offset).checked(span)?;
                    raw_pieces.push(fragment);
                    event.duration.fraction = (end - boundary).checked(span)?;
                    event.offset = boundary;
                }
            }
            raw_pieces.push(event);

            // Phase 1.5: split compound non-tuplet durations (e.g. 3/1, 5/16) into standard LilyPond pieces.
            let mut pieces: Vec<MusicalEvent> = Vec::new();
            for piece in raw_pieces {
                if piece.duration.to_tuplet_info().is_some()
                    || is_single_lilypond_duration(piece.duration.fraction)
                {
                    pieces.push(piece);
                } else if let Some(parts) =
                    decompose_lilypond_duration(piece.duration.fraction, is_rest)
                {
                    let mut cursor = piece.offset;
                    for dur in parts {
                        let mut frag = piece.clone();
                        frag.offset = cursor;
                        frag.duration = Duration::from_fraction(dur.numerator, dur.denominator);
                        cursor = (cursor + dur).checked(span)?;
                        pieces.push(frag);
                    }
                } else {
                    pieces.push(piece);
                }
            }

            let count = pieces.len();
            for (idx, mut frag) in pieces.into_iter().enumerate() {
                let is_first = idx == 0;
                let is_last = idx + 1 == count;
                if count > 1 {
                    if is_first {
                        frag.attributes.retain(|attr| {
                            !matches!(
                                attr,
                                Attribute::PedalUp
                                    | Attribute::SlurEnd
                                    | Attribute::Fermata
                                    | Attribute::Tie
                            )
                        });
                    } else {
                        split_tail_attrs(&mut frag, is_last);
                    }
                } else {
                    frag.attributes
                        .retain(|attr| !matches!(attr, Attribute::Tie));
                }
                let tied = (!is_rest && !is_last) || (is_last && explicit_tie);
                processed_events.push((frag, tied));
            }
        }

        // Phase 2: Handle tuplet boundary ties
        let mut i = 0;

        while i < processed_events.len() {
            let (event, _) = processed_events[i].clone();
            if let Some(tuplet_info) = event.duration.to_tuplet_info() {
                let tuplet_unit_duration = tuplet_info.tuplet_duration();
                let tuplet_total_duration =
                    (tuplet_unit_duration * tuplet_info.tuplet_number).checked(span)?;

                let mut current_tuplet_duration = Fraction::new(0, 1);
                let mut k = i;
                let mut tuplet_start_offset = event.offset;

                while k < processed_events.len() {
                    let (current_event, _) = &processed_events[k];

                    if let Some(current_tuplet_info) = current_event.duration.to_tuplet_info() {
                        if (
                            current_tuplet_info.tuplet_number,
                            current_tuplet_info.normal_number,
                        ) != (tuplet_info.tuplet_number, tuplet_info.normal_number)
                        {
                            break;
                        }
                    }

                    if current_tuplet_duration.numerator == 0 {
                        tuplet_start_offset = current_event.offset;
                    } else {
                        let expected_offset =
                            (tuplet_start_offset + current_tuplet_duration).checked(span)?;
                        if current_event.offset != expected_offset {
                            break;
                        }
                    }

                    let remaining_duration_in_tuplet =
                        tuplet_total_duration - current_tuplet_duration;

                    if remaining_duration_in_tuplet.numerator == 0 {
                        break;
                    }

                    if current_event.duration.fraction <= remaining_duration_in_tuplet {
                        current_tuplet_duration = (current_tuplet_duration
                            + current_event.duration.fraction)
                            .checked(span)?;
                        k += 1;
                    } else {
                        let duration_for_tuplet = remaining_duration_in_tuplet;
                        let leftover_duration = (current_event.duration.fraction
                            - duration_for_tuplet)
                            .checked(span)?;

                        let mut event1 = current_event.clone();
                        event1.duration = Duration::from_fraction(
                            duration_for_tuplet.numerator,
                            duration_for_tuplet.denominator,
                        );

                        let mut event2 = current_event.clone();
                        event2.duration = Duration::from_fraction(
                            leftover_duration.numerator,
                            leftover_duration.denominator,
                        );
                        event2.offset =
                            (current_event.offset + duration_for_tuplet).checked(span)?;
                        let tied_to_next = processed_events[k].1;
                        let tie = !matches!(event1.content, EventContent::Rest);
                        split_tail_attrs(&mut event2, true);
                        processed_events[k] = (event1, tie);
                        processed_events.insert(k + 1, (event2, tied_to_next));
                        k += 1;
                        break;
                    }
                }
                if i == k {
                    i += 1;
                } else {
                    i = k;
                }
            } else {
                i += 1;
            }
        }

        Ok(processed_events)
    }

    /// Format a sequence of musical events into LilyPond notation.
    ///
    /// This is the main method for converting a sequence of musical events into
    /// properly formatted LilyPond notation. It handles tie insertion, event
    /// segmentation for tuplets, and generates appropriate LilyPond syntax.
    ///
    /// # Arguments
    ///
    /// * `events` - The musical events to format
    /// * `time_signature` - Optional time signature for measure-aware formatting
    ///
    /// # Returns
    ///
    /// A formatted LilyPond string representing the musical sequence
    ///
    /// # Process
    ///
    /// 1. Insert ties where events cross boundaries
    /// 2. Segment events into logical groups (especially for tuplets)
    /// 3. Format each segment with appropriate LilyPond syntax
    /// 4. Combine segments into the final notation string
    fn format_musical_sequence(
        &self,
        events: &[MusicalEvent],
        meters: &NotationMeter,
        offset: Fraction,
        cross_staff: Option<(usize, usize, usize)>,
        pins: &[Hairpin],
        above: bool,
    ) -> Result<String> {
        let mut events = flatten_events(events);
        let mut edges = Vec::with_capacity(pins.len() * 2);
        for pin in pins {
            dynamics::append_edges(&mut edges, pin, &mut events, offset)?;
        }
        let tied_events = self.tie_events(events, meters, offset)?;
        let segments = self.segment_events(&tied_events);
        let mut music_parts = Vec::new();
        let mut cursor = Fraction::new(0, 1);
        let mut active_staff = cross_staff.map(|(_, home, _)| home);

        for segment in segments.iter() {
            if segment.is_empty() {
                continue;
            }

            let start = segment[0].0.offset;
            if start > cursor {
                let gap = (start - cursor).checked(Span::single(Position::start()))?;
                music_parts.push(skip_duration(gap));
                cursor = start;
            }

            // Format each event in the segment
            let mut segment_parts = Vec::new();
            for &(event, tied) in segment.iter() {
                let mut event_str = String::new();
                if let (Some((part_index, home_staff, staff_count)), Some(current)) =
                    (cross_staff, active_staff.as_mut())
                {
                    let target = if matches!(event.content, EventContent::Rest) {
                        home_staff
                    } else if event.attributes.contains(&Attribute::StaffUp) && home_staff > 1 {
                        home_staff - 1
                    } else if event.attributes.contains(&Attribute::StaffDown)
                        && home_staff < staff_count
                    {
                        home_staff + 1
                    } else {
                        home_staff
                    };
                    if target != *current {
                        event_str
                            .push_str(&format!("\\change Staff = \"p{part_index}_s{target}\" "));
                        *current = target;
                    }
                }
                event_str.push_str(&self.format_event(event)?);
                if *tied {
                    event_str.push('~'); // Add tie symbol
                }
                segment_parts.push(event_str);
                cursor =
                    (cursor + event.duration.fraction).checked(Span::single(Position::start()))?;
            }

            // Handle tuplet formatting if this segment contains tuplets
            if let Some(first_tuplet_info) = segment[0].0.duration.to_tuplet_info() {
                // Find the shortest note in the tuplet to determine base duration
                let min_duration_event = segment
                    .iter()
                    .min_by(|a, b| a.0.duration.fraction.cmp(&b.0.duration.fraction))
                    .unwrap();

                let representative_tuplet_info = min_duration_event
                    .0
                    .duration
                    .to_tuplet_info()
                    .unwrap_or(first_tuplet_info);

                let ratio = representative_tuplet_info;
                let span = ratio.base_duration / ratio.normal_number;
                let span =
                    if span.is_power_of_two() && ratio.base_duration % ratio.normal_number == 0 {
                        format!(" {span}")
                    } else {
                        String::new()
                    };
                music_parts.push(format!(
                    "\\tuplet {}/{}{span} {{ {} }}",
                    ratio.tuplet_number,
                    ratio.normal_number,
                    segment_parts.join(" ")
                ));
            } else {
                // Regular (non-tuplet) notation
                music_parts.push(segment_parts.join(" "));
            }
        }
        if let (Some((part_index, home_staff, _)), Some(current)) = (cross_staff, active_staff) {
            if current != home_staff {
                music_parts.push(format!("\\change Staff = \"p{part_index}_s{home_staff}\""));
            }
        }
        with_voice_hairpins(music_parts.join(" "), above, &edges, cursor)
    }

    /// Format a single musical event into LilyPond notation.
    ///
    /// Converts an individual musical event (note, chord, or rest) into the
    /// corresponding LilyPond notation, including duration, dynamics, and articulations.
    ///
    /// # Arguments
    ///
    /// * `event` - The musical event to format
    ///
    /// # Returns
    ///
    /// A formatted LilyPond string for the event
    ///
    /// # Errors
    ///
    /// Returns an error if the event contains unexpected sequence content or
    /// if duration formatting fails
    fn format_event(&self, event: &MusicalEvent) -> Result<String> {
        let content_str = match &event.content {
            EventContent::Note(pitch) => self.format_pitch(pitch)?,
            EventContent::Chord(chord) => self.format_chord(chord)?,
            EventContent::Rest => "r".to_string(),
            EventContent::Sequence(_) => {
                return Err(ErrorSource::Runtime(
                    "Unexpected sequence in format_event. Events should be flattened first."
                        .to_string(),
                )
                .with_span(Span::single(Position::start())));
            }
        };

        let duration_str = self.format_duration(&event.duration)?;
        let dynamic_str = self.format_dynamic(event);
        let attribute_str = self.format_attributes(event);

        let mut graces = String::new();
        let mut group = None;
        for attribute in &event.attributes {
            if let Attribute::Grace {
                pitch,
                duration,
                slashed,
            } = *attribute
            {
                if group != Some(slashed) {
                    if group.is_some() {
                        graces.push_str("} ");
                    }
                    graces.push_str(if slashed {
                        "\\slashedGrace { "
                    } else {
                        "\\grace { "
                    });
                    group = Some(slashed);
                }
                let (power, dots) = crate::core::grace_spelling(duration)
                    .ok_or_else(|| crate::performance::invalid("Invalid written grace duration"))?;
                graces.push_str(&format!(
                    "{}{}{} ",
                    self.format_pitch(&pitch)?,
                    1 << power,
                    ".".repeat(dots as usize)
                ));
            }
        }
        if group.is_some() {
            graces.push_str("} ");
        }
        let notehead = if !matches!(event.content, EventContent::Rest)
            && event.attributes.contains(&Attribute::XNotehead)
        {
            "\\xNote "
        } else {
            ""
        };
        Ok(format!(
            "{graces}{notehead}{content_str}{duration_str}{attribute_str}{dynamic_str}"
        ))
    }

    /// Format a musical pitch into LilyPond notation.
    ///
    /// Converts a pitch to LilyPond's absolute pitch notation, including
    /// octave marks and accidental handling.
    ///
    /// # Arguments
    ///
    /// * `pitch` - The pitch to format
    ///
    /// # Returns
    ///
    /// A LilyPond pitch string (e.g., "c'", "fis,", "bes''")
    fn format_pitch(&self, pitch: &Pitch) -> Result<String> {
        let (letter, accidentals, octave) = pitch.written();
        if !(-2..=2).contains(&accidentals) {
            return Err(ErrorSource::Music(format!(
                "Cannot export {} to LilyPond. Written notes support up to two accidentals",
                pitch.to_note_name()
            ))
            .with_span(Span::single(Position::start())));
        }
        let cents = cent_alteration(pitch);
        if !(-200..=200).contains(&cents) {
            return Err(ErrorSource::Music(format!(
                "LilyPond needs an alteration within a double accidental. Respell {} or export MusicXML.",
                pitch.source()
            ))
            .with_span(Span::single(Position::start())));
        }
        if cents % 50 != 0 {
            let step = (letter as i32 - 'c' as i32).rem_euclid(7);
            return Ok(format!(
                "$(ly:make-pitch {} {step} {cents}/200)",
                i16::from(octave) - 4
            ));
        }
        let note = if cents % 100 == 0 {
            note_name(letter, (cents / 100) as i8)
        } else {
            let suffix = match cents {
                -150 => "eseh",
                -50 => "eh",
                50 => "ih",
                150 => "isih",
                _ => unreachable!("Quarter-tone alteration already validated"),
            };
            format!("{letter}{suffix}")
        };
        let octave_marks = self.get_octave_marks(octave);
        Ok(format!("{note}{octave_marks}"))
    }

    /// Generate LilyPond octave marks for the given octave number.
    ///
    /// LilyPond uses apostrophes (') for higher octaves and commas (,) for lower octaves,
    /// relative to octave 3 as the reference.
    ///
    /// # Arguments
    ///
    /// * `octave` - The octave number (3 is the reference octave)
    ///
    /// # Returns
    ///
    /// A string containing the appropriate octave marks
    fn get_octave_marks(&self, octave: i8) -> String {
        let reference_octave = 3;
        let octave_diff = i16::from(octave) - reference_octave;
        if octave_diff > 0 {
            "'".repeat(octave_diff as usize)
        } else if octave_diff < 0 {
            ",".repeat(-octave_diff as usize)
        } else {
            "".to_string()
        }
    }

    /// Format a musical duration into LilyPond notation.
    ///
    /// Converts duration values to LilyPond's duration notation, handling both
    /// regular durations (with possible dots) and tuplet durations.
    ///
    /// # Arguments
    ///
    /// * `duration` - The duration to format
    ///
    /// # Returns
    ///
    /// A LilyPond duration string (e.g., "4", "2.", "8")
    ///
    /// # Errors
    ///
    /// Returns an error if the duration cannot be represented in standard
    /// LilyPond notation (e.g., complex fractional durations)
    fn format_duration(&self, duration: &Duration) -> Result<String> {
        if duration.fraction.numerator == 0 {
            return Err(
                ErrorSource::Music("Note and rest durations must be positive".into())
                    .with_span(Span::single(Position::start())),
            );
        }
        // Handle tuplet durations
        if let Some(info) = duration.to_tuplet_info() {
            return Ok(format!("{}", info.base_duration));
        }

        // Try to represent as standard duration with dots
        let f = duration.fraction;
        for dots in 0..=4 {
            let multiplier = (1 << (dots + 1)) - 1; // 1, 3, 7, 15, 31 for 0-4 dots
            let num = f.denominator as u64 * multiplier as u64;
            let den = f.numerator as u64 * (1 << dots) as u64;

            if num.checked_rem(den) == Some(0) {
                let d = num / den;
                // Check if d is a power of 2 (valid LilyPond duration)
                if d > 0 && (d & (d - 1)) == 0 {
                    return Ok(format!("{}{}", d, ".".repeat(dots)));
                }
            }
        }
        Err(ErrorSource::Runtime(format!(
            "Complex duration formatting for {} not supported.",
            duration.to_fractional_string()
        ))
        .with_span(Span::single(Position::start())))
    }

    /// Format a chord into LilyPond notation.
    ///
    /// Converts a chord to LilyPond's chord notation using angle brackets.
    ///
    /// # Arguments
    ///
    /// * `chord` - The chord to format
    ///
    /// # Returns
    ///
    /// A LilyPond chord string (e.g., "<c e g>")
    fn format_chord(&self, chord: &Chord) -> Result<String> {
        let pitch_strs: Result<Vec<_>> =
            chord.pitches.iter().map(|p| self.format_pitch(p)).collect();
        Ok(format!("<{}>", pitch_strs?.join(" ")))
    }

    /// Format dynamic markings for a musical event.
    ///
    /// Converts dynamic markings to LilyPond dynamic notation using backslash commands.
    ///
    /// # Arguments
    ///
    /// * `event` - The musical event containing dynamic information
    ///
    /// # Returns
    ///
    /// A LilyPond dynamic string (e.g., " \\f", " \\pp") or empty string if no dynamic
    fn format_dynamic(&self, event: &MusicalEvent) -> String {
        if let Some(d) = event.dynamic {
            format!(
                " \\{}",
                match d {
                    crate::core::Dynamic::Pppp => "pppp",
                    crate::core::Dynamic::Ppp => "ppp",
                    crate::core::Dynamic::Pp => "pp",
                    crate::core::Dynamic::P => "p",
                    crate::core::Dynamic::Mp => "mp",
                    crate::core::Dynamic::Mf => "mf",
                    crate::core::Dynamic::F => "f",
                    crate::core::Dynamic::Ff => "ff",
                    crate::core::Dynamic::Fff => "fff",
                    crate::core::Dynamic::Ffff => "ffff",
                    crate::core::Dynamic::Sfz => "sfz",
                    crate::core::Dynamic::Sffz => "sffz",
                    crate::core::Dynamic::Sfffz => {
                        return " -#(make-dynamic-script \"sfffz\")".to_string();
                    }
                    crate::core::Dynamic::Fp => "fp",
                    crate::core::Dynamic::Sfp => "sfp",
                    crate::core::Dynamic::Rfz => "rfz",
                    crate::core::Dynamic::Velocity(_) => return String::new(),
                }
            )
        } else {
            "".to_string()
        }
    }

    /// Format articulation attributes for a musical event.
    ///
    /// Converts articulation markings (staccato, accent, tenuto) to LilyPond notation.
    ///
    /// # Arguments
    ///
    /// * `event` - The musical event containing attribute information
    ///
    /// # Returns
    ///
    /// A LilyPond articulation string (e.g., " -.", " ->") or empty string if no attributes
    fn format_attributes(&self, event: &MusicalEvent) -> String {
        if event.attributes.is_empty() {
            return "".to_string();
        }
        let attrs: Vec<String> = event
            .attributes
            .iter()
            .filter_map(|a| {
                Some(match a {
                    Attribute::Staccato => "-.".to_string(),
                    Attribute::Accent => "->".to_string(),
                    Attribute::Tenuto => "--".to_string(),
                    Attribute::Fermata => "\\fermata".to_string(),
                    Attribute::SlurStart => "(".to_string(),
                    Attribute::SlurEnd => ")".to_string(),
                    Attribute::Pizzicato => r#"^\markup \italic "pizz.""#.to_string(),
                    Attribute::Arco => r#"^\markup \italic "arco""#.to_string(),
                    Attribute::Marcato => "-^".to_string(),
                    Attribute::Staccatissimo => "-!".to_string(),
                    Attribute::Portato => "-_".to_string(),
                    Attribute::Trill => "\\trill".to_string(),
                    Attribute::Mordent => "\\mordent".to_string(),
                    Attribute::Turn => "\\turn".to_string(),
                    Attribute::Tremolo => ":32".to_string(),
                    Attribute::Harmonic => "\\flageolet".to_string(),
                    Attribute::Glissando => "\\glissando".to_string(),
                    Attribute::SnapPizz => "\\snappizzicato".to_string(),
                    Attribute::ColLegno => r#"^\markup \italic "col legno""#.to_string(),
                    Attribute::SulPont => r#"^\markup \italic "sul pont.""#.to_string(),
                    Attribute::SulTasto => r#"^\markup \italic "sul tasto""#.to_string(),
                    Attribute::ConSord => r#"^\markup \italic "con sord.""#.to_string(),
                    Attribute::SenzaSord => r#"^\markup \italic "senza sord.""#.to_string(),
                    Attribute::PedalDown => "\\sustainOn".to_string(),
                    Attribute::PedalUp => "\\sustainOff".to_string(),
                    Attribute::Muted => "-+".to_string(),
                    Attribute::Text(label) => {
                        format!(r#"^\markup \italic "{}""#, label.replace('"', "\\\""))
                    }
                    Attribute::XNotehead
                    | Attribute::StaffUp
                    | Attribute::StaffDown
                    | Attribute::Tie
                    | Attribute::Grace { .. } => return None,
                })
            })
            .collect();
        if attrs.is_empty() {
            return String::new();
        }
        format!(" {}\n", attrs.join(" "))
    }
}
