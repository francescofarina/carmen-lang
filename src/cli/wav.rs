use crate::audio::{RenderEnd, WavExporter, WavGain, WavReport, MAX_RING_OUT_FRAMES, SAMPLE_RATE};
use crate::core::Score;
use crate::errors::{ErrorSource, Result};
use crate::exporter::write_export_file;
use std::io::{self, Write};
use std::path::Path;

#[derive(Default)]
pub(super) struct Delivery {
    end: RenderEnd,
    gain: WavGain,
    meter: bool,
}

impl Delivery {
    pub(super) fn parse<'a>(
        &mut self,
        flag: &str,
        args: &'a [String],
    ) -> std::result::Result<&'a [String], ErrorSource> {
        let once = || ErrorSource::Cli(format!("Use {flag} once per export"));
        match flag {
            "--meter" => {
                if self.meter {
                    return Err(once());
                }
                self.meter = true;
                Ok(args)
            }
            "--ring-out-ms" => {
                if self.end != RenderEnd::Exact {
                    return Err(once());
                }
                let ms = args
                    .first()
                    .and_then(|s| s.parse::<u32>().ok())
                    .filter(|n| (1..=1500).contains(n))
                    .ok_or_else(|| {
                        ErrorSource::Cli("Use --ring-out-ms with an integer from 1 to 1500".into())
                    })?;
                let frames = ((ms * SAMPLE_RATE + 500) / 1000) as usize;
                debug_assert!((1..=MAX_RING_OUT_FRAMES).contains(&frames));
                self.end = RenderEnd::RingOut { frames };
                Ok(&args[1..])
            }
            "--safe-peak" | "--gain-db" if self.gain != WavGain::Unity => Err(ErrorSource::Cli(
                "Choose --safe-peak or --gain-db, once per WAV export".into(),
            )),
            "--safe-peak" => {
                self.gain = WavGain::SafePeak;
                Ok(args)
            }
            "--gain-db" => {
                let db = args
                    .first()
                    .and_then(|s| s.parse::<f64>().ok())
                    .filter(|db| (-96.0..=0.0).contains(db))
                    .ok_or_else(|| ErrorSource::Cli("Use --gain-db with -96 to 0 dB".into()))?;
                self.gain = WavGain::AttenuateDb(db as f32);
                Ok(&args[1..])
            }
            _ => unreachable!("validated WAV flag"),
        }
    }

    pub(super) fn write(
        &self,
        score: &Score,
        project: Option<&Path>,
        output: Option<&str>,
    ) -> Result<()> {
        let render = WavExporter { project }.render(score, self.end)?;
        let mut report = None;
        let mut write = |file: &mut dyn Write| {
            if self.meter || self.gain != WavGain::Unity {
                report = Some(render.write_wav_with_gain(file, self.gain)?);
                Ok(())
            } else {
                render.write_wav(file)
            }
        };
        match output {
            Some(path) => write_export_file(path, write)?,
            None => write(&mut io::stdout().lock())?,
        }
        if let Some(report) = report {
            print_meter(report);
        }
        Ok(())
    }
}

fn print_meter(report: WavReport) {
    let db = |amplitude: f32| 20.0 * amplitude.log10();
    eprintln!(
        "WAV: input sample peak {:+.2} dBFS; {} over-range channel samples before gain; gain {:+.4} dB; output sample peak {:+.2} dBFS.",
        db(report.input.peak),
        report.input.overloads,
        db(report.linear_gain),
        db(report.output_peak),
    );
    if report.input.peak * report.linear_gain > 1.0 {
        let trim = (-100.0 * (1.0 + db(report.input.peak))).floor() / 100.0;
        if trim >= -96.0 {
            eprintln!("WAV: mix overload. Re-export with --safe-peak or --gain-db {trim:.2}.");
        } else {
            eprintln!("WAV: mix overload. Re-export with --safe-peak.");
        }
    }
}
