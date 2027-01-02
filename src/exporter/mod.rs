//! Score export functionality for converting Carmen files to various formats.
//!
//! This module provides a pluggable export system that can convert musical scores
//! into different formats like LilyPond notation files and plain text representations.
//!
//! # Architecture
//!
//! The export system is built around the [`Exporter`] trait, which defines a common
//! interface for all export formats. Specific exporters implement this trait to
//! handle format-specific conversion logic.
//!
//! # Available Formats
//!
//! - **LilyPond**: Exports scores as `.ly` files for professional music typesetting
//! - **Text**: Exports scores as human-readable text files for debugging and inspection

#[cfg(not(target_arch = "wasm32"))]
pub mod dawproject;
mod delivery;
mod dynamics;
pub mod lilypond;
pub mod midi;
pub mod musicxml;
pub mod text;

pub use delivery::DeliveryReport;

use crate::core::Score;
use crate::errors::{AddSpan, ErrorSource, Position, Result, Span};
use std::io::Write;
use std::sync::atomic::{AtomicU64, Ordering};

/// Core trait for score exporters that convert musical scores to specific output formats.
///
/// All export formats must implement this trait to provide a consistent interface
/// for score conversion. The trait handles both the conversion logic and metadata
/// about the export format.
pub trait Exporter {
    /// Export a score to the given writer.
    ///
    /// This is the main conversion method that takes a parsed musical score and
    /// writes it in the target format to the provided writer.
    ///
    /// # Arguments
    ///
    /// * `score` - The musical score to export
    /// * `writer` - The destination for the exported data
    ///
    /// # Errors
    ///
    /// Returns an error if the score cannot be converted to the target format
    /// or if writing to the output fails.
    fn export(&self, score: &Score, writer: &mut dyn Write) -> Result<()>;

    /// Write the same data and return delivery facts without re-rendering the score.
    fn export_with_report(&self, score: &Score, writer: &mut dyn Write) -> Result<DeliveryReport> {
        self.export(score, writer)?;
        Ok(DeliveryReport::default().with_score_controls(score))
    }

    /// Get the file extension for this export format.
    ///
    /// Returns the standard file extension (without the dot) that should be
    /// used for files in this format.
    fn file_extension(&self) -> &'static str;

    /// Get a human-readable name for this export format.
    ///
    /// Returns a descriptive name that can be displayed to users when
    /// selecting export formats.
    fn format_name(&self) -> &'static str;
}

/// Configuration for score export operations.
///
/// Specifies both the target format and the output destination for the exported score.
pub struct ExportConfig {
    pub format: ExportFormat,
    pub output: ExportOutput,
}

/// Available export formats for musical scores.
#[derive(Debug, Clone)]
pub enum ExportFormat {
    /// Plain text format for human-readable output and debugging
    Text,
    /// LilyPond format for professional music typesetting
    LilyPond,
    /// Standard MIDI File with named part tracks
    Midi,
    /// MPE (MIDI Polyphonic Expression) Standard MIDI File
    MidiMpe,
    #[cfg(not(target_arch = "wasm32"))]
    /// Bitwig Studio / DAWproject archive
    Dawproject,
    /// Editable MusicXML notation
    MusicXml,
    /// Stereo Float32 audio from the built-in renderer
    Wav,
}

/// Output destinations for exported scores.
#[derive(Debug, Clone)]
pub enum ExportOutput {
    /// Write to standard output
    Stdout,
    /// Write to a file at the specified path
    File(String),
}

/// Manager for coordinating score export operations.
///
/// The export manager provides a high-level interface for exporting scores
/// to different formats and destinations. It handles the creation of appropriate
/// exporters and manages the export process.
pub struct ExportManager;

impl ExportManager {
    /// Create a new export manager.
    pub fn new() -> Self {
        Self
    }

    /// Export a score according to the provided configuration.
    ///
    /// This is the main entry point for score export. It creates the appropriate
    /// exporter for the target format and handles writing to the specified output.
    ///
    /// # Arguments
    ///
    /// * `score` - The musical score to export
    /// * `config` - Export configuration specifying format and output destination
    pub fn export_score(&self, score: &Score, config: &ExportConfig) -> Result<()> {
        self.export_score_in_project(score, config, None).map(drop)
    }

    pub(crate) fn export_score_in_project(
        &self,
        score: &Score,
        config: &ExportConfig,
        project: Option<&std::path::Path>,
    ) -> Result<DeliveryReport> {
        let exporter = self.get_exporter(&config.format, project);

        match &config.output {
            ExportOutput::Stdout => {
                let mut stdout = std::io::stdout();
                exporter.export_with_report(score, &mut stdout)
            }
            ExportOutput::File(path) => {
                write_export_file(path, |file| exporter.export_with_report(score, file))
            }
        }
    }

    /// Get an exporter instance for the specified format.
    ///
    /// Creates and returns the appropriate exporter implementation based on
    /// the requested format.
    fn get_exporter<'a>(
        &self,
        format: &ExportFormat,
        project: Option<&'a std::path::Path>,
    ) -> Box<dyn Exporter + 'a> {
        match format {
            ExportFormat::Text => Box::new(text::TextExporter::new()),
            ExportFormat::LilyPond => Box::new(lilypond::LilyPondExporter {}),
            ExportFormat::Midi => Box::new(midi::MidiExporter),
            ExportFormat::MidiMpe => Box::new(midi::MidiMpeExporter),
            #[cfg(not(target_arch = "wasm32"))]
            ExportFormat::Dawproject => Box::new(dawproject::DawprojectExporter),
            ExportFormat::MusicXml => Box::new(musicxml::MusicXmlExporter),
            ExportFormat::Wav => Box::new(crate::audio::WavExporter { project }),
        }
    }

    /// Generate a default filename for the given export format.
    ///
    /// Creates a filename by combining the base name with the appropriate
    /// file extension for the export format.
    ///
    /// # Arguments
    ///
    /// * `format` - The export format to generate a filename for
    /// * `base_name` - Optional base name for the file (defaults to "score")
    ///
    /// # Returns
    ///
    /// A filename string with the appropriate extension for the format
    pub fn get_default_filename(&self, format: &ExportFormat, base_name: Option<&str>) -> String {
        let exporter = self.get_exporter(format, None);
        let base = base_name.unwrap_or("score");
        format!("{}.{}", base, exporter.file_extension())
    }
}

impl Default for ExportManager {
    fn default() -> Self {
        Self::new()
    }
}

pub(crate) fn write_export_file<T>(
    path: &str,
    write: impl FnOnce(&mut dyn Write) -> Result<T>,
) -> Result<T> {
    static NEXT_TEMP: AtomicU64 = AtomicU64::new(0);
    let io_error = |e| {
        ErrorSource::Runtime(format!("Failed to save output file '{path}': {e}"))
            .with_span(Span::single(Position::start()))
    };
    let destination = std::path::Path::new(path);
    let link_target;
    let destination = match std::fs::symlink_metadata(destination) {
        Ok(metadata) if metadata.is_symlink() => {
            link_target = destination.canonicalize().map_err(io_error)?;
            &link_target
        }
        _ => destination,
    };
    let permissions = match destination.metadata() {
        Ok(metadata) if metadata.permissions().readonly() => {
            return Err(io_error(std::io::Error::new(
                std::io::ErrorKind::PermissionDenied,
                "Output file is read-only",
            )));
        }
        Ok(metadata) if metadata.is_file() => Some(metadata.permissions()),
        Ok(_) => {
            return Err(io_error(std::io::Error::new(
                std::io::ErrorKind::InvalidInput,
                "Expected a regular output file",
            )));
        }
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => None,
        Err(e) => return Err(io_error(e)),
    };
    let mut options = std::fs::OpenOptions::new();
    options.write(true).create_new(true);
    #[cfg(unix)]
    if let Some(permissions) = &permissions {
        use std::os::unix::fs::{OpenOptionsExt, PermissionsExt};
        options.mode(permissions.mode() & 0o777);
    }
    let (temporary, mut file) = loop {
        let sequence = NEXT_TEMP.fetch_add(1, Ordering::Relaxed);
        let temporary = destination.with_file_name(format!(
            ".carmen-export-{}-{sequence}.tmp",
            std::process::id(),
        ));
        if temporary == destination {
            continue;
        }
        match options.open(&temporary) {
            Ok(file) => break (temporary, file),
            Err(e) if e.kind() == std::io::ErrorKind::AlreadyExists => continue,
            Err(e) => return Err(io_error(e)),
        }
    };
    let result = write(&mut file).and_then(|output| {
        if let Some(permissions) = permissions {
            #[cfg(unix)]
            let permissions = {
                use std::os::unix::fs::PermissionsExt;
                std::fs::Permissions::from_mode(permissions.mode() & 0o777)
            };
            file.set_permissions(permissions).map_err(io_error)?;
        }
        file.sync_all().map_err(io_error)?;
        Ok(output)
    });
    drop(file);
    let result = result.and_then(|output| {
        std::fs::rename(&temporary, destination).map_err(io_error)?;
        Ok(output)
    });
    if result.is_err() {
        let _ = std::fs::remove_file(&temporary);
    }
    result
}
