use super::midi::Midi;
use carmen_lang::common::fraction::Fraction;
use std::fs;
use std::path::{Path, PathBuf};
use std::process::Command;
use std::sync::atomic::{AtomicU64, Ordering};
use std::time::{SystemTime, UNIX_EPOCH};

struct RenderDirectory(PathBuf);

#[test]
#[ignore = "requires LilyPond 2.24.3 or later; run with --ignored"]
fn final_barlines_engrave_at_one_shared_position_in_scores_and_parts() {
    let output = RenderDirectory::new();
    let source = output.0.join("closes.carmen");
    for meter in ["", "@time_signature 3/4;"] {
        fs::write(
            &source,
            format!(
                r#"
            score "Ending" {{ {meter} timeline {{
                part "Short" {{ 1/4 c4; }};
                part "Long" {{ 1/1 [e4, d4]; 1/8 g4; }};
            }}; }};
        "#
            ),
        )
        .unwrap();
        for (name, parts) in [("score", 2), ("part", 1)] {
            let lily = output.0.join(name).with_extension("ly");
            let mut export = Command::new(env!("CARGO_BIN_EXE_carmen"));
            export.args(["--export", "lilypond"]);
            if name == "part" {
                export.args(["--part", "1"]);
            }
            run(export.arg(&source).arg(&lily));
            run(Command::new("lilypond")
                .args(["-dbackend=svg", "-dno-point-and-click"])
                .arg("-o")
                .arg(output.0.join(name))
                .arg(&lily));
            let svg = fs::read_to_string(output.0.join(name).with_extension("svg")).unwrap();
            let svg = roxmltree::Document::parse(&svg).unwrap();
            let bars: Vec<_> =
                svg.descendants()
                    .filter(|node| node.has_tag_name("rect"))
                    .filter_map(|node| {
                        let width = node.attribute("width")?.parse::<f64>().ok()?;
                        let height = node.attribute("height")?.parse::<f64>().ok()?;
                        let translate = node
                            .parent()?
                            .attribute("transform")?
                            .strip_prefix("translate(")?
                            .strip_suffix(')')?;
                        let (x, y) = translate.split_once(',')?;
                        ((3.99..=4.01).contains(&height) && (0.17..=1.0).contains(&width))
                            .then_some((x.trim().parse::<f64>().ok()?, y.trim(), width))
                    })
                    .collect();
            let end: Vec<_> = bars.iter().filter(|(_, _, width)| *width > 0.5).collect();
            assert_eq!(end.len(), parts, "{name} with meter {meter}");
            assert!(end.iter().all(|(x, y, _)| (*x - end[0].0).abs() < 0.01
                && bars.iter().any(|(thin_x, thin_y, thin_width)| y == thin_y
                    && *thin_width < 0.4
                    && (0.3..0.9).contains(&(x - thin_x)))));
            if meter.is_empty() {
                assert_eq!(bars.len(), 2 * parts, "Unexpected interior barline");
            }
        }
    }
}

impl RenderDirectory {
    fn new() -> Self {
        static NEXT_RENDER: AtomicU64 = AtomicU64::new(0);
        let now = SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .unwrap()
            .as_nanos();
        let index = NEXT_RENDER.fetch_add(1, Ordering::Relaxed);
        let path = std::env::temp_dir().join(format!(
            "carmen-render-{}-{now}-{index}",
            std::process::id()
        ));
        fs::create_dir(&path).unwrap();
        Self(path)
    }

    fn render(&self, source: &Path, name: &str) -> Midi {
        let lilypond = self.0.join(name).with_extension("ly");
        run(Command::new(env!("CARGO_BIN_EXE_carmen"))
            .args(["--export", "lilypond"])
            .arg(source)
            .arg(&lilypond));
        self.engrave(&lilypond, name);
        self.midi(name)
    }

    fn engrave(&self, lilypond: &Path, name: &str) {
        run(Command::new("lilypond")
            .arg("-o")
            .arg(self.0.join(name))
            .arg(lilypond));
        let pdf = fs::read(self.0.join(name).with_extension("pdf")).unwrap();
        assert!(pdf.starts_with(b"%PDF-"), "Invalid PDF from {name}");
    }

    fn midi(&self, name: &str) -> Midi {
        let path = self.0.join(name).with_extension("midi");
        Midi::parse(&fs::read(&path).unwrap_or_else(|error| panic!("{}: {error}", path.display())))
    }
}

impl Drop for RenderDirectory {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

fn run(command: &mut Command) {
    let output = command
        .output()
        .unwrap_or_else(|error| panic!("{command:?}: {error}"));
    assert!(
        output.status.success(),
        "{command:?}\n{}\n{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
}

#[test]
#[ignore = "requires LilyPond 2.24.3 or later; run with --ignored"]
fn timbre_engraves_two_independent_contours_without_changing_the_midi() {
    let directory = RenderDirectory::new();
    let mut original = None;
    for mode in ["off", "performance", "technical"] {
        let ly = directory.0.join(format!("{mode}.ly"));
        run(Command::new(env!("CARGO_BIN_EXE_carmen"))
            .args(["--export", "ly", "--timbre", mode, "--part", "1"])
            .arg("examples/spectra-lanterns.carmen")
            .arg(&ly));
        run(Command::new("lilypond")
            .args(["-dbackend=svg", "-dno-point-and-click", "-o"])
            .arg(directory.0.join(mode))
            .arg(&ly));
        let svg = fs::read_to_string(ly.with_extension("svg")).unwrap();
        let midi = directory.midi(mode);
        if let Some(reference) = &original {
            assert_eq!(&(midi.notes, midi.tempos), reference);
        } else {
            assert_eq!(midi.notes.len(), 12);
            original = Some((midi.notes, midi.tempos));
        }
        let document = roxmltree::Document::parse(&svg).unwrap();
        let diamonds = document
            .descendants()
            .filter(|n| {
                n.has_tag_name("path")
                    && n.attribute("d").is_some_and(|d| {
                        d.starts_with("M0 -") && d.ends_with('z') && d.matches('L').count() == 3
                    })
            })
            .count();
        assert_eq!(diamonds, if mode == "off" { 0 } else { 8 }, "{mode}");
        assert_eq!(svg.contains("aglow"), mode == "performance");
        assert_eq!(svg.contains("far away"), mode == "performance");
        assert_eq!(
            svg.contains("60% falling, Echo 58% rising"),
            mode == "technical"
        );
        assert_eq!(svg.contains("tone.cutoff +0.20"), mode == "technical");
    }
}

#[test]
#[ignore = "requires LilyPond 2.24.3 or later; run with --ignored"]
fn timbre_local_segments_engrave_real_points_through_silence_and_system_breaks() {
    let long = r#"
        let pulse = 1/4 [d4, f, a, g];
        let arch = repeat(pulse, 8) |> automate("gain", [(0, 0.2), (4, 1), (8, 0.2)]);
        score { timeline { @time_signature 4/4;
            part "Arc" {
                @synth spectra(harmonics = [1], notation = ("technical", [
                    ("gain", "Breath", "pedal", [])]));
                repeat(pulse, 7); arch; repeat(pulse, 7);
            };
        }; };
    "#;
    for (source, diamonds, labels) in [
        (
            include_str!("../../examples/independent-gestures.carmen"),
            9,
            ["5500 Hz", "90%"],
        ),
        (
            include_str!("../../examples/tide-lines.carmen"),
            2,
            ["450 Hz", "3600 Hz"],
        ),
        (
            include_str!("../../examples/spectra-drive4x.carmen"),
            7,
            ["8 ×", "100%"],
        ),
        (long, 3, ["20%", "100%"]),
    ] {
        let directory = RenderDirectory::new();
        let input = directory.0.join("piece.carmen");
        fs::write(&input, source).unwrap();
        let mut baseline = None;
        for mode in ["off", "technical"] {
            let ly = directory.0.join(format!("{mode}.ly"));
            run(Command::new(env!("CARGO_BIN_EXE_carmen"))
                .args(["--export", "ly", "--timbre", mode])
                .arg(&input)
                .arg(&ly));
            let out = Command::new("lilypond")
                .args(["-dbackend=svg", "-dno-point-and-click", "-o"])
                .arg(directory.0.join(mode))
                .arg(&ly)
                .output()
                .unwrap();
            let log = String::from_utf8_lossy(&out.stderr);
            assert!(
                out.status.success()
                    && !log.contains("error:")
                    && !log.contains("programming error"),
                "{log}"
            );
            let midi = directory.midi(mode);
            if mode == "off" {
                baseline = Some((midi.notes, midi.tempos));
                continue;
            }
            assert_eq!(baseline, Some((midi.notes, midi.tempos)));
            let mut count = 0;
            let mut text = String::new();
            for entry in fs::read_dir(&directory.0).unwrap() {
                let path = entry.unwrap().path();
                if !path
                    .file_name()
                    .unwrap()
                    .to_string_lossy()
                    .starts_with(mode)
                    || path.extension().is_none_or(|ext| ext != "svg")
                {
                    continue;
                }
                let svg = fs::read_to_string(&path).unwrap();
                let document = roxmltree::Document::parse(&svg).unwrap();
                for node in document.descendants() {
                    if node.has_tag_name("path")
                        && node.attribute("d").is_some_and(|d| {
                            d.starts_with("M0 -") && d.ends_with('z') && d.matches('L').count() == 3
                        })
                    {
                        count += 1;
                    }
                    if node.has_tag_name("tspan") {
                        text.push_str(node.text().unwrap_or_default());
                    }
                }
            }
            assert_eq!(count, diamonds, "{text}");
            for label in labels {
                assert!(text.contains(label), "Missing {label}: {text}");
            }
            if source == long {
                assert_eq!(text.matches("gain").count(), 1, "{text}");
                assert!(text.matches("PEDAL").count() >= 2, "{text}");
                assert!(
                    text.contains("falling") || text.contains("rising"),
                    "{text}"
                );
            }
        }
    }
}

#[test]
#[ignore = "requires LilyPond 2.24.3 or later; run with --ignored"]
fn timbre_skip_columns_and_dense_labels_survive_real_line_breaking() {
    const LATE: &str = r#"
        let glass = spectra(harmonics = [1, 0.3]);
        let crest = 1/4 [d4, a, g, f] mp |> automate("cutoff", [(1/4, 1500), (1/2, 14000), (3/4, 1300)]);
        let plain = 1/4 [e4, f, g, a] p;
        score "Delayed Arm" { @tempo 96; @time_signature 4/4; timeline {
            part "Keys" {
                @synth glass; @offset 1/4;
                @automation ("gain", [(1/2, 0.1), (1, 0.8), (4, 0.3)]);
                crest; plain; crest; plain;
            };
            part "Cello" { @clef "bass"; 1/1 [d3, f, g, a, d]; };
        }; };
    "#;
    let duet = include_str!("../../examples/independent-gestures.carmen");
    for (source, selected, mode, diamonds, mark) in [
        (duet, true, "performance", 6, "bloom"),
        (duet, true, "technical", 6, "90%"),
        (duet, false, "performance", 9, "Light"),
        (LATE, false, "technical", 9, "14000 Hz"),
        (super::timbre::RIPPLES, false, "technical", 42, "9000 Hz"),
    ] {
        let directory = RenderDirectory::new();
        let input = directory.0.join("piece.carmen");
        let ly = input.with_extension("ly");
        fs::write(&input, source).unwrap();
        let mut export = Command::new(env!("CARGO_BIN_EXE_carmen"));
        export.args(["--export", "ly", "--timbre", mode]);
        if selected {
            export.args(["--part", "2"]);
        }
        run(export.arg(&input).arg(&ly));
        let engraving = fs::read_to_string(&ly).unwrap();
        if selected {
            assert!(engraving.contains("(5/4 0.2 ") && engraving.contains("(3/1 0.2 "));
            assert!(!engraving.contains("Colour"));
        }
        if source == LATE {
            assert!(engraving.contains(r#"(17/4 0.3 "30%")"#));
        }
        run(Command::new("lilypond")
            .args(["-dbackend=svg", "-dno-point-and-click", "-o"])
            .arg(directory.0.join("piece"))
            .arg(&ly));
        let svg = fs::read_to_string(input.with_extension("svg")).unwrap();
        let document = roxmltree::Document::parse(&svg).unwrap();
        let count = document
            .descendants()
            .filter(|n| {
                n.has_tag_name("path")
                    && n.attribute("d").is_some_and(|d| {
                        d.starts_with("M0 -") && d.ends_with('z') && d.matches('L').count() == 3
                    })
            })
            .count();
        assert_eq!(count, diamonds, "{mark}");
        let captions: Vec<_> = document
            .descendants()
            .filter(|n| n.has_tag_name("tspan"))
            .collect();
        assert!(captions.iter().any(|n| n.text() == Some(mark)), "{mark}");
        if source == LATE {
            assert!(captions.iter().any(|n| n.text() == Some("30%")));
        }
        if source == super::timbre::RIPPLES {
            let hz: Vec<_> = captions
                .iter()
                .filter(|n| n.text().is_some_and(|s| s.ends_with(" Hz")))
                .collect();
            assert!((8..39).contains(&hz.len()));
            for label in hz {
                for transform in label.ancestors().filter_map(|n| n.attribute("transform")) {
                    if let Some(scale) = transform.strip_prefix("scale(") {
                        let scale = scale.split(',').next().unwrap().parse::<f64>().unwrap();
                        assert!(scale >= 0.88, "{transform}: {:?}", label.text());
                    }
                }
            }
        }
        if source == duet && !selected {
            let x = |node: roxmltree::Node<'_, '_>| {
                node.ancestors()
                    .filter_map(|n| n.attribute("transform"))
                    .find_map(|s| s.strip_prefix("translate("))
                    .unwrap()
                    .split(',')
                    .next()
                    .unwrap()
                    .parse::<f64>()
                    .unwrap()
            };
            let connector = document
                .descendants()
                .find(|n| {
                    n.has_tag_name("rect")
                        && n.attribute("height")
                            .and_then(|v| v.parse::<f64>().ok())
                            .is_some_and(|h| h > 10.0)
                })
                .unwrap();
            let light = captions.iter().find(|n| n.text() == Some("Light")).unwrap();
            assert!(x(*light) > x(connector) + 0.5);
            assert!(!svg.contains("fill=\"white\""));
        }
    }
}

#[test]
fn failed_export_preserves_the_existing_file() {
    let directory = RenderDirectory::new();
    let source = directory.0.join("score.carmen");
    let output = directory.0.join("score.ly");
    fs::write(&source, "score { timeline { part { 1/4 csss4; }; }; };").unwrap();
    fs::write(&output, "previous export").unwrap();
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        fs::set_permissions(&output, fs::Permissions::from_mode(0o600)).unwrap();
    }
    let result = Command::new(env!("CARGO_BIN_EXE_carmen"))
        .args(["--export", "ly"])
        .arg(&source)
        .arg(&output)
        .output()
        .unwrap();
    assert!(!result.status.success());
    assert_eq!(fs::read_to_string(&output).unwrap(), "previous export");
    assert_eq!(fs::read_dir(&directory.0).unwrap().count(), 2);

    fs::write(&source, "score { timeline { part { 1/4 c4; }; }; };").unwrap();
    run(Command::new(env!("CARGO_BIN_EXE_carmen"))
        .args(["--export", "ly"])
        .arg(source)
        .arg(&output));
    assert!(fs::read_to_string(&output)
        .unwrap()
        .starts_with("\\version"));
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        assert_eq!(
            fs::metadata(output).unwrap().permissions().mode() & 0o777,
            0o600
        );
    }
    assert_eq!(fs::read_dir(&directory.0).unwrap().count(), 2);
}

#[cfg(unix)]
#[test]
fn failed_rhythm_csv_write_preserves_the_existing_file() {
    let directory = RenderDirectory::new();
    let source =
        Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/return-project/Return.carmen");
    let output = directory.0.join("score.csv");
    fs::write(&output, "previous export").unwrap();

    let result = Command::new("sh")
        .args(["-c", "trap '' XFSZ && ulimit -f 1 && exec \"$@\"", "sh"])
        .arg(env!("CARGO_BIN_EXE_carmen"))
        .args(["--export", "rhythm-analysis"])
        .arg(&source)
        .arg(&output)
        .output()
        .unwrap();
    assert_eq!(result.status.code(), Some(1), "{result:?}");
    assert_eq!(fs::read_to_string(&output).unwrap(), "previous export");
    assert_eq!(fs::read_dir(&directory.0).unwrap().count(), 1);

    run(Command::new(env!("CARGO_BIN_EXE_carmen"))
        .args(["--export", "rhythm-analysis"])
        .arg(source)
        .arg(&output));
    assert!(fs::metadata(output).unwrap().len() > 1024);
}

#[test]
#[ignore = "requires LilyPond 2.24.3 or later; run with --ignored"]
fn imported_midi_renders_polyphony_and_the_clock() {
    let directory = RenderDirectory::new();
    let original = directory.0.join("original.carmen");
    let midi = directory.0.join("desk.mid");
    let source = directory.0.join("desk.carmen");
    fs::write(&original, "score { timeline { @time_signature 4/4; @time_signature ((3, 4), 1/8); @tempo (100, 1/8); part \"Keys\" { ([with_dynamics((1/4 c4), [93])], [1/16 ~, 1/16 d4]); }; }; };").unwrap();
    let cli = env!("CARGO_BIN_EXE_carmen");
    run(Command::new(cli)
        .args(["--export", "midi"])
        .arg(original)
        .arg(&midi));
    let imported = Command::new(cli)
        .args(["--import-midi", "--grid", "16"])
        .arg(midi)
        .output()
        .unwrap();
    assert!(
        imported.status.success(),
        "{}",
        String::from_utf8_lossy(&imported.stderr)
    );
    fs::write(&source, imported.stdout).unwrap();
    let rendered = directory.render(&source, "desk");
    let zero = Fraction::new(0, 1);
    let eighth = Fraction::new(1, 8);
    let sixteenth = Fraction::new(1, 16);
    assert_eq!(
        rendered.notes,
        [(60, zero, Fraction::new(1, 4)), (62, sixteenth, sixteenth)]
    );
    assert_eq!(rendered.tempos, [(zero, 500_000), (eighth, 600_000)]);
    assert_eq!(rendered.meters, [(zero, 4, 4), (eighth, 3, 4)]);
}

#[test]
#[ignore = "requires LilyPond 2.24.3 or later; run with --ignored"]
fn eighth_tones_render_in_the_written_octave() {
    let directory = RenderDirectory::new();
    let source = directory.0.join("eighth-tones.carmen");
    fs::write(&source, "score { timeline { part { 1/8 [tune(cbb4, 25), tune(cb4, -25), tune(cb4, 25), tune(c4, -25), tune(c4, 25), tune(cs4, -25), tune(cs4, 25), tune(css4, -25)]; }; }; };").unwrap();
    let lilypond = directory.0.join("eighth-tones.ly");
    run(Command::new(env!("CARGO_BIN_EXE_carmen"))
        .args(["--export", "lilypond"])
        .arg(source)
        .arg(&lilypond));
    directory.engrave(&lilypond, "eighth-tones");
    assert!(!directory.0.join("eighth-tones.midi").exists());
    let monophonic = fs::read_to_string(&lilypond)
        .unwrap()
        .replace("  \\layout { }", "  \\layout { }\n  \\midi { }");
    fs::write(&lilypond, monophonic).unwrap();
    directory.engrave(&lilypond, "eighth-tones");
    let rendered = directory.midi("eighth-tones");
    let eighth = Fraction::new(1, 8);
    assert_eq!(
        rendered.notes,
        [58, 59, 59, 60, 60, 61, 61, 62]
            .into_iter()
            .enumerate()
            .map(|(index, key)| (key, Fraction::new(index as u32, 8), eighth))
            .collect::<Vec<_>>()
    );
    for index in 0..8 {
        let expected = if index % 2 == 0 { 9216 } else { 7168 };
        assert!(rendered
            .bends
            .contains(&(Fraction::new(index, 8), 0, expected)));
    }
}

#[test]
#[ignore = "requires LilyPond 2.24.3 or later; run with --ignored"]
fn rendered_corpus_preserves_notes_and_context() {
    let directory = RenderDirectory::new();
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let render = |name: &str| {
        directory.render(
            &root
                .join("tests/fixtures/score_fidelity")
                .join(name)
                .with_extension("carmen"),
            name,
        )
    };
    let zero = Fraction::new(0, 1);
    let eighth = Fraction::new(1, 8);
    let quarter = Fraction::new(1, 4);
    let half = Fraction::new(1, 2);
    let whole = Fraction::new(1, 1);

    let opening = render("two_movements");
    let answer = directory.midi("two_movements-1");
    assert_eq!(opening.notes, [(60, zero, quarter), (62, quarter, quarter)]);
    assert_eq!(opening.tempos, [(zero, 500_000)]);
    assert_eq!(answer.notes, [(64, zero, quarter), (65, quarter, quarter)]);
    assert_eq!(answer.tempos, [(zero, 666_666)]);

    assert_eq!(
        render("staff_statements").notes,
        [
            (48, zero, quarter),
            (50, quarter, eighth),
            (52, quarter + eighth, eighth)
        ]
    );
    assert_eq!(
        render("mixed_staves").notes,
        [
            (52, zero, half),
            (72, zero, quarter),
            (74, quarter, quarter),
            (53, half, quarter)
        ]
    );

    let voices = render("staff_voices");
    assert_eq!(
        voices.notes,
        [
            (60, zero, quarter),
            (55, quarter, quarter),
            (62, quarter, eighth),
            (64, half, quarter),
            (57, half + quarter, quarter),
            (65, half + quarter, quarter)
        ]
    );
    assert_eq!(voices.keys, [(quarter, 2, false)]);

    let timed = render("timed_context");
    assert_eq!(timed.notes, [(62, zero, whole), (67, whole, whole)]);
    assert_eq!(timed.tempos, [(zero, 500_000), (whole, 666_666)]);
    assert_eq!(timed.keys, [(zero, 2, false), (whole, 1, false)]);

    let scoped = render("scoped_context");
    assert_eq!(
        scoped.notes,
        [(48, zero, half), (67, zero, whole), (50, half, half)]
    );
    // Before 2.25.23 LilyPond truncated 115.5 to 115 BPM when writing MIDI.
    let legacy = Command::new("lilypond")
        .args([
            "-e",
            "(begin (display (ly:version? < '(2 25 23))) (exit 0))",
        ])
        .output()
        .unwrap();
    assert!(legacy.status.success(), "{legacy:?}");
    let initial_tempo = match legacy.stdout.as_slice() {
        b"#t" => 521_739,
        b"#f" => 519_480,
        _ => panic!("Unexpected LilyPond version response: {legacy:?}"),
    };
    assert_eq!(scoped.tempos, [(zero, initial_tempo), (half, 666_666)]);
    assert_eq!(
        scoped.keys,
        [(zero, 2, false), (zero, 2, false), (half, -5, true)]
    );

    assert_eq!(
        render("written_pitch").notes,
        [
            (63, zero, quarter),
            (72, quarter, quarter),
            (62, half, quarter),
            (67, half + quarter, quarter)
        ]
    );
    let bach = directory.render(
        &root.join("tests/fixtures/score_fidelity/bwv_147_excerpt.carmen"),
        "bach",
    );
    assert_eq!(bach.notes.len(), 79);

    let opening = render("export_regressions");
    assert_eq!(
        opening.notes,
        [
            (67, quarter, Fraction::new(5, 8)),
            (69, Fraction::new(7, 8), Fraction::new(2, 1)),
        ]
    );
    let answer = directory.midi("export_regressions-1");
    let three_quarters = Fraction::new(3, 4);
    assert_eq!(
        answer.notes,
        [
            (60, zero, whole),
            (64, zero, quarter),
            (62, whole, three_quarters),
            (65, whole, three_quarters),
        ]
    );
    assert_eq!(answer.meters, [(zero, 4, 4), (whole, 3, 4)]);
    assert!(answer.tempos.contains(&(whole, 666_666)));
}

#[test]
fn cli_never_replaces_project_sources_with_output() {
    let dir = RenderDirectory::new();
    let entry = dir.0.join("score.carmen");
    let include = dir.0.join("theme.carmen");
    let score = "include \"theme.carmen\";\nscore { timeline { part { theme; }; }; };";
    let theme = "let theme = 1/4 c4;";
    fs::write(&entry, score).unwrap();
    fs::write(&include, theme).unwrap();
    let check = |args: &[&str], output: &Path| {
        let result = Command::new(env!("CARGO_BIN_EXE_carmen"))
            .current_dir(&dir.0)
            .args(args)
            .arg(output)
            .output()
            .unwrap();
        assert!(!result.status.success());
        assert!(
            String::from_utf8_lossy(&result.stderr).contains("overwrite project source"),
            "{result:?}"
        );
        assert_eq!(fs::read_to_string(&entry).unwrap(), score);
        assert_eq!(fs::read_to_string(&include).unwrap(), theme);
    };
    check(&["--export", "midi", "score.carmen"], &entry);
    check(&["--export", "rhythm-analysis", "score.carmen"], &include);
    check(&["--inspect", "score.carmen"], &entry);
    check(&["--midi-clip", "0", "1/4", "score.carmen"], &include);
    check(&["--audition", "score.carmen", "theme"], &entry);
    #[cfg(unix)]
    {
        let link = dir.0.join("alias.mid");
        std::os::unix::fs::symlink(&include, &link).unwrap();
        check(&["--export", "midi", "score.carmen"], &link);
        let hard = dir.0.join("alias.txt");
        fs::hard_link(&entry, &hard).unwrap();
        check(&["--inspect", "score.carmen"], &hard);
    }
    let previous = dir.0.join("previous.mid");
    fs::write(&previous, b"old").unwrap();
    let replacement = Command::new(env!("CARGO_BIN_EXE_carmen"))
        .current_dir(&dir.0)
        .args(["--export", "midi", "score.carmen"])
        .arg(&previous)
        .output()
        .unwrap();
    assert!(replacement.status.success(), "{replacement:?}");
    assert!(fs::read(previous).unwrap().starts_with(b"MThd"));
}
