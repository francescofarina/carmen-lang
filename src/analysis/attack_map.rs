//! Vector overview of exact written rhythm for each voice.

use super::{invalid, measures, Fraction, Result, Score, ScoreAnalysis, ZERO};
use crate::core::context::{free_meter_spans, Measure};
use crate::core::{MetadataKey, MetadataValue};
use crate::exporter::musicxml::escape;
use std::collections::BTreeMap;
use std::fmt::Write;

fn label(text: &str, mut ems: f64) -> String {
    // shortcut: reserve more space for wide glyphs, use measured fonts if the SVG embeds one.
    let mut short: String = text
        .chars()
        .take_while(|ch| {
            ems -= match ch {
                'i' | 'l' | ' ' | '.' => 0.35,
                'm' | 'w' => 0.9,
                'a'..='z' | '0'..='9' => 0.6,
                _ => 1.0,
            };
            ems >= 0.0
        })
        .collect();
    if short.len() < text.len() {
        short.push('…');
    }
    escape(&short)
}

/// Render a score or one numbered movement as an SVG. Positions reset at each movement.
///
/// # Errors
/// Returns an error for an invalid movement, empty timeline or invalid written timing.
pub fn attack_map_svg(score: &Score, movement: Option<usize>) -> Result<String> {
    let count = score.timelines().count();
    if let Some(n) = movement.filter(|n| !(1..=count).contains(n)) {
        return Err(invalid(format!("No movement numbered {n}")));
    }
    if count == 0 {
        return Err(invalid("Attack maps need a score with timed material"));
    }

    let mut chart = String::new();
    let mut y = 116;
    for n in movement.unwrap_or(1)..=movement.unwrap_or(count) {
        let selected;
        let piece = if count == 1 {
            score
        } else {
            selected = score.movement_score(n).unwrap();
            &selected
        };
        let analysis = ScoreAnalysis::from_score(piece)?;
        if analysis.voices.is_empty() || analysis.length == ZERO {
            return Err(invalid("Attack maps need a score with timed material"));
        }
        let (timeline, section) = piece.timelines().next().unwrap();
        if let Some(movement) = section {
            let name = movement.name.as_deref().unwrap_or("Movement");
            writeln!(
                chart,
                r#"<text x="40" y="{}" font-size="21">{n}. {}</text>"#,
                y + 18,
                label(name, 50.0)
            )
            .unwrap();
            y += 38;
        }
        let context: Vec<_> = piece
            .context_changes
            .iter()
            .chain(section.into_iter().flat_map(|m| &m.context_changes))
            .chain(&timeline.context_changes)
            .cloned()
            .collect();
        let free = !free_meter_spans(timeline, &context, analysis.length).is_empty();
        let pickup = analysis.pickups[0];
        let bars = measures(
            analysis.length,
            &analysis.meters,
            pickup,
            "Attack maps are limited to 10,000 bars per movement",
        )?;
        let mut number = usize::from(pickup.is_none());
        for row in bars.chunks(8) {
            y += draw_row(&mut chart, &analysis, row, y, (!free).then_some(number));
            number += row.len();
        }
    }
    let title = score
        .context_changes
        .iter()
        .rev()
        .find_map(|change| match (&change.key, &change.value) {
            (MetadataKey::Title, MetadataValue::String(title)) => Some(title.as_str()),
            _ => None,
        })
        .or(score.name.as_deref())
        .unwrap_or("Untitled score");
    Ok(format!(
        r##"<svg xmlns="http://www.w3.org/2000/svg" width="1200" height="{y}" viewBox="0 0 1200 {y}" font-family="Helvetica, Arial, sans-serif" font-size="16" fill="#201e1b" role="img">
<title>{} · Attack map</title>
<desc>Time runs from left to right. Each dot marks one voice starting a note or chord. Vertical lines connect simultaneous attacks.</desc>
<rect width="100%" height="100%" fill="#f9f7f0"/>
<text x="40" y="34" font-family="monospace" font-size="13" letter-spacing="2" fill="#b63717">CARMEN / ATTACK MAP</text>
<text x="40" y="80" font-family="Georgia, serif" font-size="36">{}</text>
<circle cx="865" cy="63" r="5"/><text x="880" y="68">Single voice</text>
<g fill="#cf421f"><path d="M1006 54V72" stroke="#cf421f" stroke-width="1.7"/><circle cx="1006" cy="54" r="5"/><circle cx="1006" cy="72" r="5"/></g>
<text x="1023" y="68">Shared attack</text>
<path d="M40 98H1160" stroke="#bfbcb3"/>
{chart}</svg>
"##,
        escape(title),
        label(title, 21.0)
    ))
}

fn draw_row(
    chart: &mut String,
    analysis: &ScoreAnalysis,
    row: &[Measure],
    y: usize,
    first_bar: Option<usize>,
) -> usize {
    let start = row[0].start;
    let end = row.last().unwrap().end;
    let x = |at: Fraction| {
        226.0 + 878.0 * (at.to_f64() - start.to_f64()) / (end.to_f64() - start.to_f64())
    };
    let bottom = 44 + 54 * analysis.voices.len();
    let axis = if first_bar.is_none() {
        "WHOLE NOTES"
    } else {
        "BAR"
    };
    writeln!(
        chart,
        r##"<g transform="translate(0 {y})">
<g font-family="monospace" font-size="13" fill="#63615b">
<text x="40" y="18" letter-spacing="2">{axis}</text>
<text x="1160" y="18" text-anchor="end">TOTAL</text>"##
    )
    .unwrap();
    let mut last_label = 0.;
    for (index, bar) in row.iter().enumerate() {
        let at = x(bar.start);
        if at - last_label > 44. {
            let tick = first_bar.map_or_else(
                || bar.start.to_string(),
                |number| (number + index).to_string(),
            );
            writeln!(chart, r#"<text x="{at:.2}" y="18">{tick}</text>"#).unwrap();
            last_label = at;
        }
        writeln!(
            chart,
            r##"<path d="M{at:.2} 30V{bottom}" stroke="#d2cfc6"/>"##
        )
        .unwrap();
    }
    chart.push_str("</g>\n");
    let mut attacks = BTreeMap::<Fraction, Vec<usize>>::new();
    for (lane, voice) in analysis.voices.iter().enumerate() {
        let a = &voice.address;
        let mut name = label(&a.name, if a.staff.is_some() { 7.0 } else { 10.0 });
        if let Some(staff) = a.staff {
            write!(name, " · {staff}.{}", a.voice + 1).unwrap();
        }
        let cy = 64 + lane * 54;
        let mut total = 0;
        for &at in voice.attacks.range(start..end) {
            attacks.entry(at).or_default().push(cy);
            total += 1;
        }
        writeln!(
            chart,
            r##"<path d="M226 {cy}H1104" stroke="#d2cfc6"/>
<text x="40" y="{}"><title>{}</title>{name}</text>
<text x="1160" y="{}" text-anchor="end" font-family="monospace" font-size="14">{total}</text>"##,
            cy + 5,
            escape(&a.name),
            cy + 5
        )
        .unwrap();
    }
    let radius = (330.0 / attacks.len().max(1) as f64).clamp(1.5, 5.0);
    for (at, lanes) in attacks {
        let cx = x(at);
        let ink = if lanes.len() > 1 {
            "#cf421f"
        } else {
            "#201e1b"
        };
        writeln!(chart, r#"<g transform="translate({cx:.2} 0)" fill="{ink}" data-position="{at}"><title>{at} whole notes</title>"#).unwrap();
        if lanes.len() > 1 {
            writeln!(
                chart,
                r#"<path d="M0 {}V{}" stroke="{ink}" stroke-width="1.7"/>"#,
                lanes[0],
                lanes.last().unwrap()
            )
            .unwrap();
        }
        for cy in lanes {
            writeln!(chart, r#"<circle cy="{cy}" r="{radius:.2}"/>"#).unwrap();
        }
        chart.push_str("</g>\n");
    }
    chart.push_str("</g>\n");
    bottom + 30
}
