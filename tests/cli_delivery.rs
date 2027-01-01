#![cfg(not(target_arch = "wasm32"))]

use carmen_lang::core::Score;
use carmen_lang::exporter::{
    dawproject::DawprojectExporter,
    midi::{MidiExporter, MidiMpeExporter},
    DeliveryReport, ExportFormat, Exporter,
};
use carmen_lang::interpreter::Value;
use carmen_lang::run;
use std::io::{Cursor, Read};
use std::path::PathBuf;
use std::process::{Command, Output};
use std::sync::atomic::{AtomicUsize, Ordering};

const CLI: &str = env!("CARGO_BIN_EXE_carmen");
const HELD: &str = r#"score { timeline { part "Horn" {
    @hairpin (1/2, 1, "crescendo");
    1/1 d4 p;
}; }; };"#;

struct Fixture(PathBuf);

impl Fixture {
    fn new(source: &str) -> Self {
        static NEXT: AtomicUsize = AtomicUsize::new(0);
        let dir = std::env::temp_dir().join(format!(
            "carmen-delivery-{}-{}",
            std::process::id(),
            NEXT.fetch_add(1, Ordering::Relaxed)
        ));
        std::fs::create_dir(&dir).unwrap();
        let input = dir.join("source.carmen");
        std::fs::write(&input, source).unwrap();
        Self(input)
    }

    fn run(&self, args: &[&str]) -> Output {
        let result = Command::new(CLI).args(args).arg(&self.0).output().unwrap();
        assert!(
            result.status.success(),
            "{args:?}: {}",
            String::from_utf8_lossy(&result.stderr)
        );
        result
    }
}

impl Drop for Fixture {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(self.0.parent().unwrap());
    }
}

fn score(source: &str) -> Score {
    let Value::Score(score) = run(source).unwrap() else {
        panic!("expected a score");
    };
    score
}

fn project(bytes: &[u8]) -> String {
    assert!(bytes.starts_with(b"PK\x03\x04"));
    let mut archive = zip::ZipArchive::new(Cursor::new(bytes)).unwrap();
    let mut text = String::new();
    archive
        .by_name("project.xml")
        .unwrap()
        .read_to_string(&mut text)
        .unwrap();
    roxmltree::Document::parse(&text).unwrap();
    text
}

#[test]
fn a_single_held_note_warns_only_on_lossy_routes_and_never_changes_stdout() {
    let source = Fixture::new(HELD);
    let plain = Fixture::new(&HELD.replace(r#"@hairpin (1/2, 1, "crescendo");"#, ""));
    for (format, label) in [("mid", "MIDI"), ("mpe", "MPE MIDI")] {
        let marked = source.run(&["--export", format]);
        let baseline = plain.run(&["--export", format]);
        assert!(baseline.stderr.is_empty());
        assert_eq!(marked.stdout, baseline.stdout);
        midly::Smf::parse(&marked.stdout).unwrap();
        let warning = String::from_utf8(marked.stderr).unwrap();
        assert!(warning.starts_with(&format!("Export warning: {label} ")));
        assert!(warning.contains("omits held-note gain on 1 note."));
        assert!(warning.contains("DAWproject") && warning.contains("WAV"));
        assert_eq!(warning.lines().count(), 1);
    }
    let daw = source.run(&["--export", "bitwig"]);
    assert!(daw.stderr.is_empty());
    assert!(project(&daw.stdout).contains(r#"expression="gain""#));
    for format in ["xml", "ly", "text", "wav"] {
        assert!(source.run(&["--export", format]).stderr.is_empty());
    }
}

const SELECTION: &str = r#"
    let patch = spectra(harmonics = [1, 0.4]);
    score {
        movement "First" { timeline {
            part "Horn" {
                @player "Solo";
                @hairpin (1/2, 3/4, "crescendo");
                1/1 d4 p;
            };
            part "Pad" {
                @midi_event (1/2, "cc", 11, 80);
                @midi_event (3/4, "cc", 74, 65);
                1/1 a3;
            };
        }; };
        movement "Second" { timeline {
            part "Echo" {
                @player "Solo";
                @synth patch;
                @offset 1/4;
                1/4 d4;
                (1/2 e4) |> automate("gain", [(0, 0.1), (1/2, 1)]);
                1/4 d4;
            };
            part "Pad" {
                @synth patch;
                @offset 1/4;
                @automation ("cutoff", [(0, 400), (1, 5000)]);
                1/1 a3;
            };
        }; };
    };
"#;

#[test]
fn movement_part_and_file_selection_report_only_actual_omissions_after_success() {
    let source = Fixture::new(SELECTION);
    let args = ["--export", "midi", "--movement", "1", "--part", "1"];
    let stdout = source.run(&args);
    let path = source.0.with_extension("mid");
    let file = Command::new(CLI)
        .args(args)
        .arg(&source.0)
        .arg(&path)
        .output()
        .unwrap();
    assert!(file.status.success());
    assert_eq!(file.stderr, stdout.stderr);
    assert_eq!(std::fs::read(&path).unwrap(), stdout.stdout);
    assert!(String::from_utf8_lossy(&file.stdout).starts_with("Successfully exported to:"));
    let first = source.run(&["--export", "midi", "--movement", "1"]);
    assert_eq!(first.stderr, stdout.stderr);
    assert!(String::from_utf8_lossy(&first.stderr).contains("1 note."));
    for route in ["midi", "midi-mpe"] {
        let pad = source.run(&["--export", route, "--movement", "1", "--part", "2"]);
        assert!(pad.stderr.is_empty());
    }
    let daw = source.run(&["--export", "dawproject", "--movement", "1", "--part", "2"]);
    assert!(String::from_utf8_lossy(&daw.stderr).contains("omits CC 74."));
    let text = project(&daw.stdout);
    assert!(text.contains(r#"controller="11""#));
    assert!(!text.contains(r#"controller="74""#));
    let second = source.run(&["--export", "mid", "--movement", "2", "--part", "1"]);
    let warning = String::from_utf8_lossy(&second.stderr);
    assert!(warning.contains("Spectra automation (gain)"));
    assert!(!warning.contains("cutoff") && !warning.contains("held-note"));
    let failure = Command::new(CLI)
        .args(args)
        .arg(&source.0)
        .arg(path.parent().unwrap())
        .output()
        .unwrap();
    assert!(!failure.status.success());
    assert!(failure.stdout.is_empty());
    assert!(!String::from_utf8_lossy(&failure.stderr).contains("Export warning:"));
}

#[test]
fn clips_respect_the_written_player_clock_and_the_gain_after_a_ramp() {
    let source = Fixture::new(SELECTION);
    let selected = score(SELECTION);
    for (player, start, end, warning) in [
        ("Solo", "0", "1/2", ""),
        ("Solo", "1/2", "3/4", "held-note gain"),
        ("Solo", "3/4", "1", "held-note gain"),
        ("Pad", "0", "1", ""),
        ("Solo", "1", "3/2", ""),
        ("Solo", "3/2", "2", "Spectra automation (gain)"),
        ("Solo", "2", "9/4", ""),
        ("Pad", "1", "5/4", ""),
        ("Pad", "5/4", "2", "Spectra automation (cutoff)"),
    ] {
        let result = source.run(&["--midi-clip", "--player", player, start, end]);
        let message = String::from_utf8(result.stderr).unwrap();
        assert_eq!(
            message.is_empty(),
            warning.is_empty(),
            "{player} {start}..{end}: {message}"
        );
        assert!(message.contains(warning), "{message}");
        let time = |t: &str| {
            t.parse::<carmen_lang::common::fraction::Fraction>()
                .unwrap()
                .to_f64()
        };
        let expected =
            MidiExporter::clip_player(&selected, time(start), time(end), player).unwrap();
        assert_eq!(result.stdout, expected);
    }
    let mix = source.run(&["--midi-clip", "3/2", "2"]);
    assert_eq!(
        mix.stdout,
        MidiExporter::clip_score(&selected, 1.5, 2.0).unwrap()
    );
    assert!(String::from_utf8_lossy(&mix.stderr).contains("cutoff, gain"));
}

#[test]
fn seeded_player_windows_report_the_same_intersections_as_the_written_score() {
    let written = score(SELECTION);
    let mut seed = 0x54a1_00f1_u32;
    for _ in 0..64 {
        seed = seed.wrapping_mul(1_664_525).wrapping_add(1_013_904_223);
        let first = seed % 18;
        let last = first + 1 + (seed >> 8) % (18 - first);
        let player = [None, Some("Solo"), Some("Pad")][(seed >> 16) as usize % 3];
        let (bytes, report) = MidiExporter::clip_with_report(
            &written,
            f64::from(first) / 8.0,
            f64::from(last) / 8.0,
            player,
        )
        .unwrap();
        midly::Smf::parse(&bytes).unwrap();
        let solo = player != Some("Pad");
        let pad = player != Some("Solo");
        let gain = solo && first < 16 && last > 12;
        let cutoff = pad && last > 10;
        assert_eq!(report.local_parameters.contains("gain"), gain);
        assert_eq!(report.local_parameters.contains("cutoff"), cutoff);
        assert_eq!(
            report.local_gestures,
            usize::from(gain) + usize::from(cutoff)
        );
        assert_eq!(
            report.held_note_curves,
            usize::from(solo && first < 8 && last > 4)
        );
        assert_eq!(report.controllers.contains(&11), pad && last > 4);
        assert_eq!(report.controllers.contains(&74), pad && last > 6);
    }
}

#[test]
fn notation_keeps_mapped_patch_controls_without_requiring_a_midi_performance() {
    let source = r#"
        let patch = spectra(harmonics = [1, 0.4], lanes = [("gain", [(0, 0.6), (1, 1)])]);
        score { @tempo 1; timeline { part "Bell" {
            @synth patch;
            @automation ("cutoff", [(0, 400), (1, 5000)]);
            1/1 d4;
        }; }; };
    "#;
    let fixture = Fixture::new(source);
    let written = score(source);
    assert!(DeliveryReport::for_score(&written).is_err());
    let report = DeliveryReport::for_format(&written, &ExportFormat::MusicXml).unwrap();
    assert_eq!(report.local_gestures, 1);
    assert_eq!(report.local_parameters, ["cutoff".to_owned()].into());
    for format in ["ly", "xml"] {
        let result = fixture.run(&["--export", format, "--timbre", "technical"]);
        let output = String::from_utf8(result.stdout).unwrap();
        assert!(output.contains("Gain") && output.contains("60%"));
        assert!(output.contains("Cutoff") && output.contains("5000 Hz"));
        assert!(result.stderr.is_empty());
        let off = fixture.run(&["--export", format, "--timbre", "off"]);
        let warning = String::from_utf8(off.stderr).unwrap();
        assert!(warning.contains("Spectra automation (cutoff)"));
        assert!(!warning.contains("gain"));
    }
}

#[test]
fn printed_controls_are_advice_but_hidden_occurrences_are_losses() {
    let source = r#"let patch = spectra(harmonics = [1], notation = ("performance", [
        ("gain", "Breath", "pedal", [(0, "arrive")]), ("cutoff", "", "auto", [], "hidden")]));
        score { timeline {
            part "Lit" { @synth patch; @automation ("cutoff", [(0, 800)]);
                repeat((1/4 d4) |> automate("gain", [(0, 1)]), 2); };
            part "Dark" { @synth spectra(harmonics = [1]); @automation ("gain", [(0, 0.5)]); 1/1 f4; };
        }; };"#;
    let written = score(source);
    let all = DeliveryReport::for_score(&written).unwrap();
    let part = written.player_part(1, 1).unwrap();
    let report = DeliveryReport::for_score(&part).unwrap();
    assert_eq!((all.local_gestures, all.notated_gestures), (4, 2));
    assert_eq!((report.local_gestures, report.notated_gestures), (3, 2));
    let fixture = Fixture::new(source);
    for (route, name) in [
        (ExportFormat::LilyPond, "ly"),
        (ExportFormat::MusicXml, "xml"),
    ] {
        assert!(all.omissions(&route)[0].contains("cutoff, gain"));
        assert!(report.omissions(&route)[0].contains("(cutoff)"));
        assert!(report.warnings(&route)[1].contains("timbre cues, not playable automation"));
        let args = ["--export", name, "--part", "1", "--timbre", "performance"];
        let result = fixture.run(&args);
        assert_eq!(
            result.stderr,
            format!("Export warning: {}\n", report.omissions(&route)[0]).as_bytes()
        );
        assert_eq!(fixture.run(&args).stdout, result.stdout);
        assert!(String::from_utf8(result.stdout).unwrap().contains("arrive"));
    }
    for route in [
        ExportFormat::Midi,
        ExportFormat::MidiMpe,
        ExportFormat::Dawproject,
    ] {
        assert!(report.omissions(&route)[0].contains("cutoff, gain"));
    }
    assert!(all.warnings(&ExportFormat::Wav).is_empty());
}

#[test]
fn timbre_overrides_replay_shipped_controls_in_both_notation_formats() {
    for (source, labels) in [
        (
            include_str!("../examples/independent-gestures.carmen"),
            ["5500 Hz", "90%"],
        ),
        (
            include_str!("../examples/tide-lines.carmen"),
            ["450 Hz", "3600 Hz"],
        ),
        (
            include_str!("../examples/spectra-lanterns.carmen"),
            ["68%", "190 ms"],
        ),
    ] {
        let fixture = Fixture::new(source);
        for format in ["xml", "ly"] {
            let args = ["--export", format, "--timbre", "technical"];
            let technical = fixture.run(&args);
            assert_eq!(fixture.run(&args).stdout, technical.stdout);
            assert!(technical.stderr.is_empty());
            let output = String::from_utf8(technical.stdout).unwrap();
            for label in labels {
                assert!(output.contains(label), "{format} lacks {label}");
            }
            let off = fixture.run(&["--export", format, "--timbre", "off"]);
            let output = String::from_utf8(off.stdout).unwrap();
            assert!(!output.contains("carmen:timbre") && !output.contains("carmen-contours"));
        }
    }
}

#[test]
fn one_pass_reports_match_selected_score_preflight_and_preserve_wav_controls() {
    let source = include_str!("../examples/independent-gestures.carmen");
    let written = score(source);
    let fixture = Fixture::new(source);
    let plain = DeliveryReport::for_score(&written).unwrap();
    assert_eq!(plain.local_gestures, 3);
    let targets: [(&str, &dyn Exporter, ExportFormat); 3] = [
        ("midi", &MidiExporter, ExportFormat::Midi),
        ("mpe", &MidiMpeExporter, ExportFormat::MidiMpe),
        ("bitwig", &DawprojectExporter, ExportFormat::Dawproject),
    ];
    for (format, exporter, route) in targets {
        let result = fixture.run(&["--export", format]);
        let mut bytes = Vec::new();
        let report = exporter.export_with_report(&written, &mut bytes).unwrap();
        assert_eq!(report, plain);
        assert_eq!(result.stdout, bytes);
        assert_eq!(
            result.stderr,
            format!("Export warning: {}\n", report.omissions(&route)[0]).as_bytes()
        );
    }
    let metered = fixture.run(&["--export", "wav", "--meter", "--part", "2"]);
    assert!(metered.stdout.starts_with(b"RIFF"));
    let stderr = String::from_utf8_lossy(&metered.stderr);
    assert!(stderr.contains("WAV: input sample peak"));
    assert!(!stderr.contains("Export warning:"));
}
