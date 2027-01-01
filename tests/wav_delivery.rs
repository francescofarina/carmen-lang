use carmen_lang::audio::{AudioRender, WavGain, SAMPLE_RATE};
use carmen_lang::interpreter::Value;
use carmen_lang::performance::Performance;
use std::path::{Path, PathBuf};
use std::process::{Command, Output};
use std::sync::atomic::{AtomicUsize, Ordering};

const CLI: &str = env!("CARGO_BIN_EXE_carmen");
const MOVEMENTS: &str = "tests/fixtures/workspace/spectra-movements.carmen";
const LOUD: &str = r#"
    score { @tempo 120; timeline { part {
        @synth spectra(harmonics=[1], attack=5, decay=100, sustain=1, release=5);
        1/1 (c3, e, g, b, d4, f, a, c5, e, g) ff;
    }; }; };
"#;
const ECHO: &str = r#"
    let echo = spectra(harmonics=[1], attack=5, decay=100, sustain=1, release=5,
        modules=[("osc","sine"), ("fx","delay",[("time",500),("mix",1)]), ("out","output")],
        connections=[("a","osc.out","fx.in",1), ("b","fx.out","out.in",1)]);
    score { @tempo 120; timeline { part {
        @synth echo; 1/4 (c3, e, g, b, d4, f, a, c5, e, g) ff;
    }; }; };
"#;

struct Fixture(PathBuf);

impl Fixture {
    fn new(source: &str) -> Self {
        static SERIAL: AtomicUsize = AtomicUsize::new(0);
        let dir = std::env::temp_dir().join(format!(
            "carmen-wav-{}-{}",
            std::process::id(),
            SERIAL.fetch_add(1, Ordering::Relaxed)
        ));
        std::fs::create_dir(&dir).unwrap();
        let input = dir.join("score.carmen");
        std::fs::write(&input, source).unwrap();
        Self(input)
    }
}

impl Drop for Fixture {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(self.0.parent().unwrap());
    }
}

fn export(input: &Path, flags: &[&str]) -> Output {
    let result = Command::new(CLI)
        .args(["--export", "wav"])
        .args(flags)
        .arg(input)
        .output()
        .unwrap();
    assert!(
        result.status.success(),
        "{flags:?}: {}",
        String::from_utf8_lossy(&result.stderr)
    );
    result
}

fn pcm(bytes: &[u8]) -> Vec<f32> {
    assert_eq!(&bytes[..4], b"RIFF");
    let size = u32::from_le_bytes(bytes[4..8].try_into().unwrap());
    assert_eq!(bytes.len(), size as usize + 8);
    let wav = hound::WavReader::new(bytes).unwrap();
    assert_eq!(wav.spec().channels, 2);
    assert_eq!(wav.spec().sample_rate, SAMPLE_RATE);
    wav.into_samples::<f32>()
        .collect::<Result<Vec<_>, _>>()
        .unwrap()
}

fn peak(pcm: &[f32]) -> f32 {
    pcm.iter().map(|v| v.abs()).fold(0.0, f32::max)
}

#[test]
fn meter_preserves_stdout_and_gain_precedes_the_clamp() {
    let input = Fixture::new(LOUD);
    let default = export(&input.0, &[]);
    let meter = export(&input.0, &["--meter"]);
    assert!(default.stderr.is_empty());
    assert!(meter.stdout == default.stdout);
    let info = String::from_utf8(meter.stderr).unwrap();
    assert!(info.contains("+4.18 dBFS"), "{info}");
    assert!(info.contains("1790 over-range"), "{info}");
    assert!(info.contains("--safe-peak") && info.contains("--gain-db -5.19"));
    let raw = pcm(&meter.stdout);
    let safe = export(&input.0, &["--meter", "--safe-peak"]);
    let trimmed = export(&input.0, &["--gain-db", "-6"]);
    let fixed = pcm(&trimmed.stdout);
    let protected = pcm(&safe.stdout);
    assert_eq!(raw.len(), 4 * SAMPLE_RATE as usize);
    assert_eq!(fixed.len(), raw.len());
    assert_eq!(protected.len(), raw.len());
    assert!((peak(&protected) - 10.0f32.powf(-0.05)).abs() < 1e-6);
    assert!((peak(&fixed) - 0.8111).abs() < 0.001);
    let ratio = peak(&protected) / peak(&fixed);
    for ((original, sample), other) in raw.iter().zip(&fixed).zip(&protected) {
        assert!((sample * ratio - other).abs() < 2e-7);
        if original.abs() < 1.0 {
            assert!((sample - original * 10.0f32.powf(-0.3)).abs() < 1e-7);
        }
    }
    assert!(String::from_utf8_lossy(&safe.stderr).contains("output sample peak -1.00 dBFS"));
    assert!(!String::from_utf8_lossy(&safe.stderr).contains("mix overload"));
    let insufficient = export(&input.0, &["--gain-db", "-1"]);
    assert!(String::from_utf8_lossy(&insufficient.stderr).contains("mix overload"));
    eprintln!("{info}{}", String::from_utf8_lossy(&safe.stderr));
}

#[test]
fn measured_ring_out_includes_the_only_audible_peak_and_writes_atomically() {
    let input = Fixture::new(ECHO);
    let plain = pcm(&export(&input.0, &[]).stdout);
    assert_eq!(plain.len(), SAMPLE_RATE as usize);
    assert_eq!(peak(&plain), 0.0);
    let flags = ["--ring-out-ms", "500", "--safe-peak"];
    let safe = export(&input.0, &flags);
    let samples = pcm(&safe.stdout);
    assert_eq!(samples.len(), 2 * plain.len());
    assert_eq!(peak(&samples[..plain.len()]), 0.0);
    assert!((peak(&samples[plain.len()..]) - 10.0f32.powf(-0.05)).abs() < 1e-6);
    let destination = input.0.with_extension("wav");
    let file = Command::new(CLI)
        .args(["--export", "wav"])
        .args(flags)
        .arg(&input.0)
        .arg(&destination)
        .output()
        .unwrap();
    assert!(file.status.success());
    assert!(std::fs::read(&destination).unwrap() == safe.stdout);
    assert_eq!(file.stderr, safe.stderr);
    let conflict = Command::new(CLI)
        .args(["--export", "wav", "--meter"])
        .arg(&input.0)
        .arg(&input.0)
        .output()
        .unwrap();
    assert!(!conflict.status.success());
    assert_eq!(std::fs::read_to_string(&input.0).unwrap(), ECHO);
}

#[test]
fn quiet_passes_are_not_boosted_and_stem_timing_survives_gain_and_tail() {
    let input = Path::new(MOVEMENTS);
    let original = export(input, &[]);
    assert!(original.stdout == export(input, &["--safe-peak"]).stdout);
    let full = pcm(&export(input, &["--gain-db", "-3", "--ring-out-ms", "1500"]).stdout);
    let movement = export(
        input,
        &[
            "--movement",
            "2",
            "--gain-db",
            "-3",
            "--ring-out-ms",
            "1500",
        ],
    );
    let stem = export(
        input,
        &[
            "--meter",
            "--part",
            "1",
            "--ring-out-ms",
            "1500",
            "--movement",
            "2",
            "--gain-db",
            "-3",
        ],
    );
    assert!(movement.stdout == stem.stdout);
    let part = pcm(&stem.stdout);
    assert_eq!(part.len(), 11 * SAMPLE_RATE as usize);
    assert!(part == full[4 * SAMPLE_RATE as usize..]);
    let shortest = export(input, &["--ring-out-ms", "1"]);
    assert_eq!(shortest.stdout.len(), original.stdout.len() + 44 * 8);
}

#[test]
fn two_active_stems_with_a_shared_trim_sum_to_the_full_mix() {
    let source = Fixture::new(
        r#"let pad = spectra(harmonics=[1, 0.5], attack=5, release=20);
        score { @tempo 120; timeline {
            part "Left" { @synth pad; 1/2 a4 f; };
            part "Right" { @synth pad; 1/8 ~; 1/4 d4 mp; 1/8 ~; };
        }; };"#,
    );
    let render = |part: Option<&str>| {
        let mut flags = vec!["--gain-db", "-6", "--ring-out-ms", "200"];
        if let Some(number) = part {
            flags.extend(["--part", number]);
        }
        pcm(&export(&source.0, &flags).stdout)
    };
    let full = render(None);
    let first = render(Some("1"));
    let second = render(Some("2"));
    assert_eq!(first.len(), full.len());
    assert_eq!(second.len(), full.len());
    assert!(peak(&first) > 0.01 && peak(&second) > 0.01);
    for ((a, b), mix) in first.iter().zip(&second).zip(&full) {
        assert!((a + b - mix).abs() < 1e-7);
    }
}

#[test]
fn two_pass_export_keeps_project_soundfonts_and_propagates_writer_errors() {
    let score = Fixture::new(
        r#"return score { timeline { part "Keys" { 1/2 a4 mf; }; }; };
        @soundfont (1, "Keys", "keys.sf2", 0, 2);"#,
    );
    std::fs::copy(
        "tests/fixtures/workspace/audition-test.sf2",
        score.0.with_file_name("keys.sf2"),
    )
    .unwrap();
    let exact = export(&score.0, &[]);
    assert!(peak(&pcm(&exact.stdout)) > 0.001);
    assert!(export(&score.0, &["--safe-peak"]).stdout == exact.stdout);
    let Value::Score(sc) = carmen_lang::run(LOUD).unwrap() else {
        panic!("expected a score")
    };
    let perf = Performance::for_delivery(&sc).unwrap();
    let render = AudioRender::new(&sc, &perf, 0.0..1.0, |_| true).unwrap();
    let mut too_short = [0u8; 60];
    let error = render
        .write_wav_with_gain(&mut &mut too_short[..], WavGain::SafePeak)
        .unwrap_err();
    assert!(error.to_string().contains("Could not write audio"));
}

#[test]
fn bad_flags_never_write_audio_or_treat_an_option_as_a_path() {
    let input = Fixture::new(LOUD);
    let destination = input.0.with_extension("wav");
    std::fs::write(&destination, b"keep").unwrap();
    for args in [
        &["midi", "--meter"][..],
        &["xml", "--gain-db", "-3"],
        &["wav", "--meter", "--meter"],
        &["wav", "--safe-peak", "--gain-db", "-6"],
        &["wav", "--gain-db", "0", "--safe-peak"],
        &["wav", "--safe-peak", "--safe-peak"],
        &["wav", "--gain-db", "-3", "--gain-db", "-4"],
        &["wav", "--gain-db", "NaN"],
        &["wav", "--gain-db", "-inf"],
        &["wav", "--gain-db", "1"],
        &["wav", "--gain-db", "-97"],
        &["wav", "--ring-out-ms", "0"],
        &["wav", "--ring-out-ms", "1501"],
        &["wav", "--ring-out-ms", "1.2"],
        &["wav", "--ring-out-ms", "1", "--ring-out-ms", "2"],
        &["wav", "--meter", "--timbre", "off"],
    ] {
        let result = Command::new(CLI)
            .arg("--export")
            .args(args)
            .arg(&input.0)
            .arg(&destination)
            .output()
            .unwrap();
        assert_eq!(result.status.code(), Some(1), "{args:?}");
        assert!(result.stdout.is_empty() && !result.stderr.is_empty());
        assert_eq!(std::fs::read(&destination).unwrap(), b"keep");
    }
    let misplaced = Command::new(CLI)
        .current_dir(input.0.parent().unwrap())
        .args(["--export", "wav", "score.carmen", "--meter"])
        .output()
        .unwrap();
    assert!(!misplaced.status.success());
    assert!(!input.0.with_file_name("--meter").exists());
}

#[test]
fn seeded_delivery_replays_fixed_gain_without_block_level_normalization() {
    let Value::Score(score) = carmen_lang::run(LOUD).unwrap() else {
        panic!("expected a score")
    };
    let perf = Performance::for_delivery(&score).unwrap();
    let render = AudioRender::new(&score, &perf, 0.0..1.0, |_| true).unwrap();
    let mut rng = 0x54fa_9231_fa6e_0097u64;
    let mut reference = Vec::new();
    for _ in 0..6 {
        rng = rng.wrapping_mul(6364136223846793005).wrapping_add(1);
        let db = -6.0 - ((rng >> 32) % 9000) as f32 / 100.0;
        let mut wav = Vec::new();
        let report = render
            .write_wav_with_gain(&mut wav, WavGain::AttenuateDb(db))
            .unwrap();
        let samples = pcm(&wav);
        assert_eq!(report.input.overloads, 1790);
        assert_eq!(report.output_peak, peak(&samples));
        let restored: Vec<_> = samples.iter().map(|v| v / report.linear_gain).collect();
        if reference.is_empty() {
            reference = restored;
        } else {
            assert_eq!(reference.len(), restored.len());
            assert!(reference
                .iter()
                .zip(restored)
                .all(|(a, b)| (a - b).abs() < 3e-7));
        }
    }
    for bad in [f32::NAN, f32::INFINITY, -97., 1.] {
        let mut wav = Vec::new();
        assert!(render
            .write_wav_with_gain(&mut wav, WavGain::AttenuateDb(bad))
            .is_err());
        assert!(wav.is_empty());
    }
}
