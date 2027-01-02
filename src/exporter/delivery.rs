use super::ExportFormat;
use crate::common::fraction::Fraction;
use crate::core::{MidiEvent, Score};
use crate::errors::Result;
use crate::performance::Performance;
use crate::spectra::notation;
use std::collections::BTreeSet;

const MAX_PARAMETER_NAMES: usize = 4;

/// Expression delivery facts, independent of routing validation and byte output.
#[derive(Debug, Default, Clone, PartialEq, Eq)]
pub struct DeliveryReport {
    /// Performed notes with gain other than unity, including repeated notes.
    pub held_note_curves: usize,
    /// Performance CCs, excluding encoder-generated routing and pitch setup.
    pub controllers: BTreeSet<u8>,
    /// Written occurrences, not the patch's mapped notation lanes or unfolded repeats.
    pub local_gestures: usize,
    /// Up to four distinct parameter IDs from the selected score or clip.
    pub local_parameters: BTreeSet<String>,
    /// Written occurrences represented by timbre cues, not playback data.
    pub notated_gestures: usize,
    /// Up to four parameters with one or more missing cues.
    pub unnotated_parameters: BTreeSet<String>,
}

impl DeliveryReport {
    /// Inspect the unfolded full-file performance without encoding it.
    pub fn for_score(score: &Score) -> Result<Self> {
        Ok(Self::from_performance(&Performance::for_delivery(score)?).with_score_controls(score))
    }

    /// Inspect a selected score without unfolding notes for notation or audio.
    pub fn for_format(score: &Score, format: &ExportFormat) -> Result<Self> {
        match format {
            ExportFormat::MusicXml
            | ExportFormat::LilyPond
            | ExportFormat::Text
            | ExportFormat::Wav => Ok(Self::default().with_score_controls(score)),
            _ => Self::for_score(score),
        }
    }

    /// Inspect only performed notes and CCs. Add `with_score_controls` for Spectra.
    pub fn from_performance(performance: &Performance) -> Self {
        let mut report = Self::default();
        for track in &performance.tracks {
            report.held_note_curves += track
                .notes
                .iter()
                .filter(|note| {
                    note.expression_points()
                        .iter()
                        .any(|&(_, gain)| gain != 1.0)
                })
                .count();
            for &(_, event) in &track.midi_events {
                if let MidiEvent::Control(cc, _) = event {
                    debug_assert!(cc < 128);
                    report.controllers.insert(cc);
                }
            }
        }
        debug_assert!(report.controllers.len() <= 128);
        report
    }

    /// Include local playback controls from the same score selection as the performance.
    pub fn with_score_controls(mut self, score: &Score) -> Self {
        self.local_gestures = 0;
        self.local_parameters.clear();
        self.notated_gestures = 0;
        self.unnotated_parameters.clear();
        let mut movement = Fraction::new(0, 1);
        for (timeline, _) in score.timelines() {
            let length = timeline.total_duration();
            for part in &timeline.parts {
                if part.automation().next().is_none() {
                    continue;
                }
                let visible: BTreeSet<_> = notation::for_part(part, movement, length)
                    .iter()
                    .flat_map(|n| n.local_ordinals())
                    .collect();
                for (ordinal, (_, gesture)) in part.automation().enumerate() {
                    self.record_gesture(&gesture.parameter, visible.contains(&ordinal));
                }
            }
            movement += length;
        }
        debug_assert!(self.notated_gestures <= self.local_gestures);
        self
    }

    pub(super) fn include_gesture(&mut self, parameter: &str) {
        self.record_gesture(parameter, false);
    }

    fn record_gesture(&mut self, parameter: &str, notated: bool) {
        self.local_gestures += 1;
        if notated {
            self.notated_gestures += 1;
        } else if self.unnotated_parameters.len() < MAX_PARAMETER_NAMES
            && !self.unnotated_parameters.contains(parameter)
        {
            self.unnotated_parameters.insert(parameter.to_owned());
        }
        if self.local_parameters.len() < MAX_PARAMETER_NAMES
            && !self.local_parameters.contains(parameter)
        {
            self.local_parameters.insert(parameter.to_owned());
        }
        debug_assert!(self.local_parameters.len() <= MAX_PARAMETER_NAMES);
        debug_assert!(self.local_parameters.len() <= self.local_gestures);
    }

    /// Only known omissions for this target. Ordinary CC routing is not a loss.
    pub fn omissions(&self, format: &ExportFormat) -> Vec<String> {
        let mut warnings = Vec::new();
        let route = match format {
            ExportFormat::Midi => "MIDI",
            ExportFormat::MidiMpe => "MPE MIDI",
            ExportFormat::MusicXml => "MusicXML",
            ExportFormat::LilyPond => "LilyPond",
            #[cfg(not(target_arch = "wasm32"))]
            ExportFormat::Dawproject => {
                let omitted = controller_list(
                    self.controllers
                        .iter()
                        .filter(|cc| !super::dawproject::TRACKED_CONTROLLERS.contains(cc)),
                );
                if !omitted.is_empty() {
                    warnings.push(format!(
                        "DAWproject omits {omitted}. Only CC 1, 11 and 64 have automation lanes."
                    ));
                }
                "DAWproject"
            }
            ExportFormat::Text | ExportFormat::Wav => return warnings,
        };
        if self.held_note_curves > 0 && matches!(format, ExportFormat::Midi | ExportFormat::MidiMpe)
        {
            let count = self.held_note_curves;
            let noun = if count == 1 { "note" } else { "notes" };
            warnings.push(format!(
                "{route} keeps attack velocities but omits held-note gain on {count} {noun}. These curves are not converted to CC 11. Use DAWproject for per-note gain or WAV for audio."
            ));
        }
        let (missing, parameters) = match format {
            ExportFormat::MusicXml | ExportFormat::LilyPond => (
                self.local_gestures.saturating_sub(self.notated_gestures),
                &self.unnotated_parameters,
            ),
            _ => (self.local_gestures, &self.local_parameters),
        };
        if missing > 0 {
            let names = parameters
                .iter()
                .map(String::as_str)
                .collect::<Vec<_>>()
                .join(", ");
            let examples = if missing > parameters.len() {
                "including "
            } else {
                ""
            };
            let scope = if missing < self.local_gestures {
                format!(" for {missing} of {} gestures", self.local_gestures)
            } else {
                String::new()
            };
            warnings.push(format!(
                "{route} omits local Spectra automation ({examples}{names}){scope}. Export WAV to keep the sound."
            ));
        }
        warnings
    }

    /// Omissions plus informational routing and notation details for a delivery inspector.
    pub fn warnings(&self, format: &ExportFormat) -> Vec<String> {
        let mut warnings = self.omissions(format);
        let (route, controls) = match format {
            ExportFormat::MusicXml | ExportFormat::LilyPond if self.notated_gestures > 0 => {
                let route = if matches!(format, ExportFormat::MusicXml) {
                    "MusicXML"
                } else {
                    "LilyPond"
                };
                let count = self.notated_gestures;
                let noun = if count == 1 { "gesture" } else { "gestures" };
                warnings.push(format!("{route} prints {count} local Spectra {noun} as timbre cues, not playable automation. Export WAV to keep the sound."));
                return warnings;
            }
            ExportFormat::Midi => ("MIDI", "on the part's channels, shared by its voices"),
            ExportFormat::MidiMpe => (
                "MPE MIDI",
                "as part-wide state on active member channels, not a verbatim CC stream",
            ),
            _ => return warnings,
        };
        if !self.controllers.is_empty() {
            let ccs = controller_list(self.controllers.iter());
            warnings.push(format!("{route} sends {ccs} {controls}."));
        }
        warnings
    }
}

fn controller_list<'a>(controllers: impl Iterator<Item = &'a u8>) -> String {
    controllers
        .map(|cc| format!("CC {cc}"))
        .collect::<Vec<_>>()
        .join(", ")
}
