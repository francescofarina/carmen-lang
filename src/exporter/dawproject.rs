//! Native Bitwig Studio / DAWproject (`.dawproject`) exporter.

use super::{DeliveryReport, Exporter};
use crate::common::fraction::Fraction;
use crate::core::{MetadataKey, MetadataValue, MidiEvent, Score};
use crate::errors::Result;
use crate::performance::{invalid, Performance, PerformanceMovement};
use std::collections::BTreeMap;
use std::fmt::Write as _;
use std::io::{Cursor, Write};
use zip::write::SimpleFileOptions;
use zip::{CompressionMethod, ZipWriter};

pub(super) const TRACKED_CONTROLLERS: [u8; 3] = [1, 11, 64];

/// Exports a Carmen score as a compressed `.dawproject` archive.
pub struct DawprojectExporter;

impl DawprojectExporter {
    /// Encode a score as `.dawproject` ZIP bytes containing `metadata.xml` and `project.xml`.
    pub fn export_bytes(score: &Score) -> Result<Vec<u8>> {
        let (performance, movements) = Performance::delivery_with_movements(score)?;
        Self::encode(score, &performance, &movements)
    }

    fn encode(
        score: &Score,
        performance: &Performance,
        movements: &[PerformanceMovement],
    ) -> Result<Vec<u8>> {
        let metadata_xml = build_metadata_xml(score);
        let project_xml = build_project_xml(performance, movements)?;

        let mut buffer = Cursor::new(Vec::new());
        {
            let mut zip = ZipWriter::new(&mut buffer);
            let options =
                SimpleFileOptions::default().compression_method(CompressionMethod::Deflated);
            zip.start_file("metadata.xml", options)
                .map_err(|e| invalid(format!("Failed to create metadata.xml entry: {e}")))?;
            zip.write_all(metadata_xml.as_bytes())
                .map_err(|e| invalid(format!("Failed to write metadata.xml: {e}")))?;
            zip.start_file("project.xml", options)
                .map_err(|e| invalid(format!("Failed to create project.xml entry: {e}")))?;
            zip.write_all(project_xml.as_bytes())
                .map_err(|e| invalid(format!("Failed to write project.xml: {e}")))?;
            zip.finish()
                .map_err(|e| invalid(format!("Failed to finalize DAWproject archive: {e}")))?;
        }
        Ok(buffer.into_inner())
    }
}

impl Exporter for DawprojectExporter {
    fn export(&self, score: &Score, writer: &mut dyn Write) -> Result<()> {
        self.export_with_report(score, writer).map(drop)
    }

    fn export_with_report(&self, score: &Score, writer: &mut dyn Write) -> Result<DeliveryReport> {
        let (performance, movements) = Performance::delivery_with_movements(score)?;
        let bytes = Self::encode(score, &performance, &movements)?;
        writer
            .write_all(&bytes)
            .map_err(|e| invalid(format!("Failed to write DAWproject: {e}")))?;
        Ok(DeliveryReport::from_performance(&performance).with_score_controls(score))
    }

    fn file_extension(&self) -> &'static str {
        "dawproject"
    }

    fn format_name(&self) -> &'static str {
        "DAWproject"
    }
}

fn escape_xml(text: &str) -> String {
    text.chars().fold(String::new(), |mut escaped, ch| {
        match ch {
            '&' => escaped.push_str("&amp;"),
            '<' => escaped.push_str("&lt;"),
            '>' => escaped.push_str("&gt;"),
            '"' => escaped.push_str("&quot;"),
            '\'' => escaped.push_str("&apos;"),
            c if c.is_control() && !matches!(c, '\r' | '\n' | '\t') => escaped.push('\u{FFFD}'),
            c => escaped.push(c),
        }
        escaped
    })
}

fn score_metadata(score: &Score, key: MetadataKey) -> Option<&str> {
    score
        .context_changes
        .iter()
        .rev()
        .find_map(|change| match (&change.key, &change.value) {
            (k, MetadataValue::String(value)) if *k == key && !value.is_empty() => {
                Some(value.as_str())
            }
            _ => None,
        })
}

fn beats(time: Fraction) -> f64 {
    time.to_f64() * 4.0
}

fn format_float(value: f64, decimals: usize) -> String {
    let clamped = if value == 0.0 { 0.0 } else { value };
    let formatted = format!("{clamped:.decimals$}");
    let trimmed = formatted.trim_end_matches('0').trim_end_matches('.');
    if trimmed.is_empty() || trimmed == "-0" {
        "0.0".to_string()
    } else if !trimmed.contains('.') {
        format!("{trimmed}.0")
    } else {
        trimmed.to_string()
    }
}

fn build_metadata_xml(score: &Score) -> String {
    let mut out = String::from("<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<MetaData>\n");
    if let Some(title) = score_metadata(score, MetadataKey::Title)
        .or_else(|| score.name.as_deref().filter(|s| !s.is_empty()))
    {
        writeln!(out, "  <Title>{}</Title>", escape_xml(title)).unwrap();
    }
    if let Some(composer) = score_metadata(score, MetadataKey::Composer) {
        writeln!(out, "  <Composer>{}</Composer>", escape_xml(composer)).unwrap();
    }
    out.push_str("  <Comment>Exported by Carmen</Comment>\n</MetaData>\n");
    out
}

fn build_project_xml(
    performance: &Performance,
    movements: &[PerformanceMovement],
) -> Result<String> {
    let mut out = String::from("<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n");
    out.push_str("<Project version=\"1.0\">\n");
    writeln!(
        out,
        "  <Application name=\"Carmen\" version=\"{}\"/>",
        escape_xml(env!("CARGO_PKG_VERSION"))
    )
    .unwrap();

    let initial_bpm = performance
        .tempos
        .first_key_value()
        .map_or(120.0, |(_, &micros)| 60_000_000.0 / f64::from(micros));
    let (initial_num, initial_den) = performance
        .meters
        .first_key_value()
        .map_or((4, 4), |(_, &meter)| meter);

    out.push_str("  <Transport>\n");
    writeln!(
        out,
        "    <Tempo id=\"p_tempo\" unit=\"bpm\" value=\"{}\"/>",
        format_float(initial_bpm, 2)
    )
    .unwrap();
    writeln!(
        out,
        "    <TimeSignature id=\"p_ts\" numerator=\"{initial_num}\" denominator=\"{initial_den}\"/>"
    )
    .unwrap();
    out.push_str("  </Transport>\n");

    // Channel child order per XSD: Devices, Mute, Pan, Sends, Volume.
    out.push_str("  <Structure>\n");
    out.push_str(
        "    <Track id=\"t_master\" name=\"Master\" contentType=\"tracks\" loaded=\"true\">\n",
    );
    out.push_str("      <Channel id=\"ch_master\" role=\"master\" audioChannels=\"2\">\n");
    out.push_str("        <Pan unit=\"normalized\" value=\"0.5\"/>\n");
    out.push_str("        <Volume unit=\"linear\" value=\"1.0\"/>\n");
    out.push_str("      </Channel>\n");
    out.push_str("    </Track>\n");
    for (index, track) in performance.tracks.iter().enumerate() {
        writeln!(
            out,
            "    <Track id=\"t_{index}\" name=\"{}\" contentType=\"notes\" loaded=\"true\">",
            escape_xml(&track.name)
        )
        .unwrap();
        writeln!(
            out,
            "      <Channel id=\"ch_{index}\" role=\"regular\" audioChannels=\"2\" destination=\"ch_master\">"
        )
        .unwrap();
        out.push_str("        <Pan unit=\"normalized\" value=\"0.5\"/>\n");
        out.push_str("        <Volume unit=\"linear\" value=\"1.0\"/>\n");
        out.push_str("      </Channel>\n");
        out.push_str("    </Track>\n");
    }
    out.push_str("  </Structure>\n");

    // Arrangement child order per XSD: Lanes, Markers, TempoAutomation, TimeSignatureAutomation.
    let score_length_beats = beats(performance.length);
    out.push_str("  <Arrangement id=\"arr\">\n");
    out.push_str("    <Lanes timeUnit=\"beats\">\n");
    for (index, track) in performance.tracks.iter().enumerate() {
        let channel = track.channel.map_or(0, |ch| ch.saturating_sub(1).min(15));
        let clip_duration = track
            .notes
            .iter()
            .map(|note| {
                let start = beats(note.start);
                let end = note.sounding_end.min(note.end);
                let duration = if end > note.start {
                    beats(end - note.start)
                } else {
                    0.0
                }
                .max(0.01);
                start + duration
            })
            .fold(score_length_beats, f64::max);

        writeln!(out, "      <Lanes track=\"t_{index}\" timeUnit=\"beats\">").unwrap();
        out.push_str("        <Clips timeUnit=\"beats\">\n");
        writeln!(
            out,
            "          <Clip time=\"0.0\" duration=\"{}\" contentTimeUnit=\"beats\" name=\"{}\">",
            format_float(clip_duration, 6),
            escape_xml(&track.name)
        )
        .unwrap();
        out.push_str("            <Notes timeUnit=\"beats\">\n");
        for note in &track.notes {
            let start = beats(note.start);
            let raw_end = note.sounding_end.min(note.end);
            let duration = if raw_end > note.start {
                beats(raw_end - note.start)
            } else {
                0.0
            }
            .max(0.01);
            let vel = (f64::from(note.velocity) / 127.0).clamp(0.0, 1.0);
            let cents = note.pitch.cents();
            let expression_points = note.expression_points();
            let has_cents = cents != 0;
            let has_gain = !expression_points.is_empty();
            if has_cents || has_gain {
                writeln!(
                    out,
                    "              <Note time=\"{}\" duration=\"{}\" channel=\"{channel}\" key=\"{}\" vel=\"{}\">",
                    format_float(start, 6),
                    duration,
                    note.midi,
                    format_float(vel, 4)
                )
                .unwrap();
                let both = has_cents && has_gain;
                let indent = if both {
                    "                  "
                } else {
                    "                "
                };
                if both {
                    out.push_str("                <Lanes>\n");
                }
                if has_cents {
                    writeln!(out, "{indent}<Points unit=\"semitones\">").unwrap();
                    writeln!(out, "{indent}  <Target expression=\"transpose\"/>").unwrap();
                    writeln!(
                        out,
                        "{indent}  <RealPoint time=\"0.0\" value=\"{:.4}\" interpolation=\"hold\"/>",
                        f64::from(cents) / 100.0
                    )
                    .unwrap();
                    writeln!(out, "{indent}</Points>").unwrap();
                }
                if has_gain {
                    writeln!(out, "{indent}<Points unit=\"linear\" timeUnit=\"beats\">").unwrap();
                    writeln!(out, "{indent}  <Target expression=\"gain\"/>").unwrap();
                    let mut previous = None;
                    for &(time, ratio) in expression_points {
                        if !(note.start..=raw_end).contains(&time)
                            || !ratio.is_finite()
                            || ratio < 0.0
                        {
                            return Err(invalid(format!(
                                "Invalid DAWproject gain at {time} whole notes in {}",
                                track.name
                            )));
                        }
                        let rel_time = beats(time - note.start);
                        if !rel_time.is_finite() || previous.is_some_and(|at| at >= rel_time) {
                            return Err(invalid(format!(
                                "DAWproject cannot order gain points at {time} whole notes in {}",
                                track.name
                            )));
                        }
                        debug_assert!((0.0..=duration).contains(&rel_time));
                        previous = Some(rel_time);
                        writeln!(
                            out,
                            "{indent}  <RealPoint time=\"{rel_time}\" value=\"{ratio}\" interpolation=\"linear\"/>"
                        )
                        .unwrap();
                    }
                    writeln!(out, "{indent}</Points>").unwrap();
                }
                if both {
                    out.push_str("                </Lanes>\n");
                }
                out.push_str("              </Note>\n");
            } else {
                writeln!(
                    out,
                    "              <Note time=\"{}\" duration=\"{}\" channel=\"{channel}\" key=\"{}\" vel=\"{}\"/>",
                    format_float(start, 6),
                    format_float(duration, 6),
                    note.midi,
                    format_float(vel, 4)
                )
                .unwrap();
            }
        }
        out.push_str("            </Notes>\n");
        out.push_str("          </Clip>\n");
        out.push_str("        </Clips>\n");

        // Collect CC 1 (modulation), CC 11 (expression), and CC 64 (sustain) automation lanes.
        let mut cc_lanes: BTreeMap<u8, BTreeMap<Fraction, f64>> = BTreeMap::new();
        for &(time, event) in &track.midi_events {
            if let MidiEvent::Control(controller, value) = event {
                if TRACKED_CONTROLLERS.contains(&controller) {
                    cc_lanes
                        .entry(controller)
                        .or_default()
                        .insert(time, (f64::from(value) / 127.0).clamp(0.0, 1.0));
                }
            }
        }
        for (controller, points) in cc_lanes {
            let interpolation = if controller == 64 { "hold" } else { "linear" };
            out.push_str("        <Points unit=\"normalized\" timeUnit=\"beats\">\n");
            writeln!(
                out,
                "          <Target expression=\"channelController\" channel=\"{channel}\" controller=\"{controller}\"/>"
            )
            .unwrap();
            for (time, value) in points {
                writeln!(
                    out,
                    "          <RealPoint time=\"{}\" value=\"{}\" interpolation=\"{interpolation}\"/>",
                    format_float(beats(time), 6),
                    format_float(value, 4)
                )
                .unwrap();
            }
            out.push_str("        </Points>\n");
        }

        out.push_str("      </Lanes>\n");
    }
    out.push_str("    </Lanes>\n");

    let mut markers: Vec<(Fraction, &str)> = Vec::new();
    for movement in movements {
        for (&offset, labels) in &movement.rehearsal_marks {
            let global = movement.range.start + offset;
            for label in labels {
                markers.push((global, label.as_str()));
            }
        }
    }
    markers.sort_by_key(|(time, _)| *time);
    if !markers.is_empty() {
        out.push_str("    <Markers timeUnit=\"beats\">\n");
        for (time, label) in markers {
            writeln!(
                out,
                "      <Marker time=\"{}\" name=\"{}\"/>",
                format_float(beats(time), 6),
                escape_xml(label)
            )
            .unwrap();
        }
        out.push_str("    </Markers>\n");
    }

    if performance.tempos.len() > 1 {
        out.push_str("    <TempoAutomation unit=\"bpm\" timeUnit=\"beats\">\n");
        out.push_str("      <Target parameter=\"p_tempo\"/>\n");
        for (&time, &micros) in &performance.tempos {
            let bpm = 60_000_000.0 / f64::from(micros);
            writeln!(
                out,
                "      <RealPoint time=\"{}\" value=\"{}\" interpolation=\"hold\"/>",
                format_float(beats(time), 6),
                format_float(bpm, 2)
            )
            .unwrap();
        }
        out.push_str("    </TempoAutomation>\n");
    }

    if performance.meters.len() > 1 {
        out.push_str("    <TimeSignatureAutomation timeUnit=\"beats\">\n");
        out.push_str("      <Target parameter=\"p_ts\"/>\n");
        for (&time, &(num, den)) in &performance.meters {
            writeln!(
                out,
                "      <TimeSignaturePoint time=\"{}\" numerator=\"{num}\" denominator=\"{den}\"/>",
                format_float(beats(time), 6)
            )
            .unwrap();
        }
        out.push_str("    </TimeSignatureAutomation>\n");
    }

    out.push_str("  </Arrangement>\n");
    out.push_str("</Project>\n");
    Ok(out)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{run, Value};
    use std::io::Read;
    use zip::ZipArchive;

    fn score_from(source: &str) -> Score {
        match run(source).expect("score should evaluate") {
            Value::Score(score) => score,
            other => panic!("expected Score, got {}", other.type_name()),
        }
    }

    fn unzip_entries(bytes: &[u8]) -> BTreeMap<String, String> {
        let mut archive = ZipArchive::new(Cursor::new(bytes)).expect("valid zip");
        let mut entries = BTreeMap::new();
        for index in 0..archive.len() {
            let mut file = archive.by_index(index).expect("entry");
            let mut content = String::new();
            file.read_to_string(&mut content).expect("utf-8 entry");
            entries.insert(file.name().to_string(), content);
        }
        entries
    }

    #[test]
    fn exports_zip_metadata_tracks_and_xml_escaping() {
        let score = score_from(
            r#"
            score "Suite <1> & \"A\"" {
                @title "Title <A> & 'B'";
                @composer "Ada & \"Grace\"";
                movement "Mvt 1" {
                    timeline {
                        part "Violin & Viola" {
                            1/4 c4;
                            1/4 e4;
                        };
                    };
                };
            };
            "#,
        );

        let bytes = DawprojectExporter::export_bytes(&score).expect("export");
        let entries = unzip_entries(&bytes);
        assert!(entries.contains_key("metadata.xml"));
        assert!(entries.contains_key("project.xml"));

        let metadata = &entries["metadata.xml"];
        assert!(metadata.contains("<Title>Title &lt;A&gt; &amp; &apos;B&apos;</Title>"));
        assert!(metadata.contains("<Composer>Ada &amp; &quot;Grace&quot;</Composer>"));
        assert!(metadata.contains("<Comment>Exported by Carmen</Comment>"));

        let project = &entries["project.xml"];
        assert!(project.contains("name=\"Violin &amp; Viola\""));
        assert!(project.contains("<Track id=\"t_master\""));
        assert!(project.contains("<Track id=\"t_0\""));
        assert!(project.contains("key=\"60\""));
        assert!(project.contains("key=\"64\""));
        assert!(!project.contains("<Markers"));
        assert!(!project.contains("<TempoAutomation"));
        assert!(!project.contains("<TimeSignatureAutomation"));

        // Ensure Pan precedes Volume inside Channel per XSD.
        let pan_pos = project.find("<Pan ").expect("Pan element");
        let vol_pos = project.find("<Volume ").expect("Volume element");
        assert!(pan_pos < vol_pos);
    }

    #[test]
    fn exports_microtonal_transpose_and_controllers() {
        let score = score_from(
            r#"
            score "Micro & CC" {
                movement "Mvt" {
                    timeline {
                        part "Synth" {
                            @channel 3;
                            @midi_event (0, "cc", 1, 64);
                            @midi_event (0, "cc", 11, 100);
                            @midi_event (0, "cc", 64, 127);
                            @midi_event (1/2, "cc", 64, 0);
                            1/4 c4;
                            1/4 tune(c4, 50);
                        };
                    };
                };
            };
            "#,
        );

        let bytes = DawprojectExporter::export_bytes(&score).expect("export");
        let entries = unzip_entries(&bytes);
        let project = &entries["project.xml"];
        let doc = roxmltree::Document::parse(project).expect("well-formed xml");

        // Microtonal pitch bend stored as nested semitones transpose expression point.
        assert!(project.contains("<Points unit=\"semitones\">"));
        assert!(project.contains("<Target expression=\"transpose\"/>"));
        assert!(project.contains("<RealPoint time=\"0.0\" value=\"0.5000\""));

        // Channel 3 in Carmen is channel 2 (0-indexed) in DAWproject.
        let controllers: Vec<_> = doc
            .descendants()
            .filter(|node| {
                node.has_tag_name("Target")
                    && node.attribute("expression") == Some("channelController")
            })
            .map(|node| (node.attribute("channel"), node.attribute("controller")))
            .collect();
        assert!(controllers.contains(&(Some("2"), Some("1"))));
        assert!(controllers.contains(&(Some("2"), Some("11"))));
        assert!(controllers.contains(&(Some("2"), Some("64"))));
    }

    #[test]
    fn hairpin_exports_per_note_gain_without_cc11_bleed() {
        let score = score_from(
            r#"
            score "Hairpin" {
                movement "Mvt" {
                    timeline {
                        part "Strings" {
                            @hairpin (0, 1/2, "diminuendo");
                            @hairpin (1, 3/2, "crescendo");
                            1/2 c4 mf;
                            1/2 d4 ff;
                            1/2 tune(e4, 25) mp;
                        };
                    };
                };
            };
            "#,
        );

        let bytes = DawprojectExporter::export_bytes(&score).expect("export");
        let entries = unzip_entries(&bytes);
        let project = &entries["project.xml"];
        let doc = roxmltree::Document::parse(project).expect("well-formed xml");

        assert!(
            !project.contains("expression=\"channelController\""),
            "hairpins must not bleed into track-level CC 11"
        );
        let notes: Vec<_> = doc
            .descendants()
            .filter(|node| node.has_tag_name("Note"))
            .collect();
        assert_eq!(notes.len(), 3);
        assert!(notes[0].descendants().any(
            |node| node.has_tag_name("Target") && node.attribute("expression") == Some("gain")
        ));
        assert!(
            notes[1].children().all(|node| !node.is_element()),
            "note after hairpin must remain unmodified"
        );
        let has_lanes = notes[2].children().any(|node| node.has_tag_name("Lanes"));
        assert!(
            has_lanes,
            "note with both transpose and gain must wrap Points in Lanes"
        );
    }

    #[test]
    fn repeat_remaps_rehearsal_markers() {
        let score = score_from(
            r#"
            score "Repeats" {
                movement "Mvt" {
                    @tempo 120;
                    @time_signature 4/4;
                    timeline {
                        @repeat (0, 2, 2);
                        part "Flute" {
                            @rehearsal "A";
                            1/1 c4;
                            1/1 d4;
                            @rehearsal "B";
                            1/1 e4;
                        };
                    };
                };
            };
            "#,
        );

        let bytes = DawprojectExporter::export_bytes(&score).expect("export");
        let entries = unzip_entries(&bytes);
        let project = &entries["project.xml"];
        assert!(project.contains("<Marker time=\"0.0\" name=\"A\"/>"));
        assert!(
            project.contains("<Marker time=\"16.0\" name=\"B\"/>"),
            "expected B at beat 16.0 after 2-bar repeat, got:\n{project}"
        );
    }

    #[test]
    fn exports_markers_tempo_and_meter_automation_in_xsd_order() {
        let score = score_from(
            r#"
            score "Form" {
                movement "Mvt" {
                    @tempo 96;
                    @time_signature 4/4;
                    timeline {
                        part "Piano" {
                            @rehearsal "A";
                            1/4 c4; 1/4 d4; 1/4 e4; 1/4 f4;
                            @tempo 132;
                            @time_signature 3/4;
                            @rehearsal "B & C";
                            1/4 g4; 1/4 a4; 1/4 b4;
                        };
                    };
                };
            };
            "#,
        );

        let bytes = DawprojectExporter::export_bytes(&score).expect("export");
        let entries = unzip_entries(&bytes);
        let project = &entries["project.xml"];
        let doc = roxmltree::Document::parse(project).expect("well-formed xml");

        let arrangement = doc
            .descendants()
            .find(|node| node.has_tag_name("Arrangement"))
            .expect("Arrangement");
        let children: Vec<_> = arrangement
            .children()
            .filter(|node| node.is_element())
            .map(|node| node.tag_name().name())
            .collect();
        assert_eq!(
            children,
            vec![
                "Lanes",
                "Markers",
                "TempoAutomation",
                "TimeSignatureAutomation"
            ]
        );
        assert!(project.contains("<Marker time=\"4.0\" name=\"B &amp; C\"/>"));
        assert!(project.contains("<RealPoint time=\"4.0\" value=\"132.0\""));
        assert!(project
            .contains("<TimeSignaturePoint time=\"4.0\" numerator=\"3\" denominator=\"4\"/>"));
    }
}
