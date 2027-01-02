# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

## [0.20.0](https://github.com/francescofarina/carmen-lang/compare/v0.19.3...v0.20.0) - 2027-01-02

### Added

- *(expression)* [**breaking**] scope gestures to players and phrases across playback and export ([#116](https://github.com/francescofarina/carmen-lang/pull/116))

### Other

- align countercurrent-comparison with octave inheritance ([#114](https://github.com/francescofarina/carmen-lang/pull/114))

### Added

- Shape one player or phrase with `@automation` and `automate` while sharing a Spectra patch. Try [Independent Gestures](examples/independent-gestures.carmen) and compare the written changes with the bars affected in playback.
- Give a crescendo or diminuendo a named arrival dynamic in [Tide Lines](examples/tide-lines.carmen). Use matching rehearsal marks to catch an early or late entrance.
- Compare acoustic and electronic parts in [After Rain](examples/after-rain/after-rain.carmen), or try the optional oversampled `drive4x` distortion in [Ember](examples/spectra-drive4x.carmen).
- Audition a stereo passage with `audition::render_source_window`. Export WAV with optional [ring-out, metering and peak protection](docs/language_manual.md#wav-export-tails-and-headroom). Other formats report omitted expression on stderr.

### Changed

- **Breaking Rust API:** update exhaustive matches on `core::MetadataKey` and `core::MetadataValue` for the new automation, rehearsal, offset and hairpin representations. Include `expression` when constructing `analysis::BarChange`, or use `..` when reading only the existing fields.

### Fixed

- Preserve held notes, sustain, controller state and effect tails when seeking within the supported render history. Keep exact-length, unity-gain WAV output as the default.

## [0.19.3](https://github.com/francescofarina/carmen-lang/compare/v0.19.2...v0.19.3) - 2026-12-31

### Fixed

- use octave inheritance across examples and manuals ([#112](https://github.com/francescofarina/carmen-lang/pull/112))

## [0.19.2](https://github.com/francescofarina/carmen-lang/compare/v0.19.1...v0.19.2) - 2026-12-30

### Added

- *(spectra)* add Alternate, MIDI keyboard audition and timbre notation ([#110](https://github.com/francescofarina/carmen-lang/pull/110))

### Added

- Switch sounds on successive attacks with [Alternate](docs/language_manual.md#alternate-between-two-sounds) in Spectra Modular. Chords take one turn, and Contrast can change while notes are held. Hear it in [Two Hands](examples/spectra-alternate.carmen).
- Audition Spectra patches from a MIDI keyboard in Carmen Studio.
- Show [Spectra timbre contours](docs/language_manual.md#timbre-notation) above a part in Studio and LilyPond. Choose performance words, technical values or notes alone, and click a line in Instant to edit its automation. Try [Lanterns](examples/spectra-lanterns.carmen) or use `--timbre` with LilyPond or MusicXML export.

## [0.19.1](https://github.com/francescofarina/carmen-lang/compare/v0.19.0...v0.19.1) - 2026-12-30

### Added

- *(spectra)* add note-off effect tails, named spectra() syntax, and modular DST ([#108](https://github.com/francescofarina/carmen-lang/pull/108))

## [0.19.0](https://github.com/francescofarina/carmen-lang/compare/v0.18.3...v0.19.0) - 2026-12-30

### Added

- *(synth)* add Spectra Modular and real-time score rendering ([#106](https://github.com/francescofarina/carmen-lang/pull/106))
- *(synth)* add score-native Spectra instruments, modulation and sound capture ([#105](https://github.com/francescofarina/carmen-lang/pull/105))

### Added

- Define a reusable [Spectra instrument](docs/language_manual.md#programmable-synthesis) with `@synth`. [Reflected Light](examples/spectra.carmen) combines per-note modulation with a filter sweep shared by two players in free meter.
- Connect sound sources, effects and controls in [Spectra Modular](docs/language_manual.md#spectra-modular). Try the [Lanterns](examples/spectra-modular.carmen) and [Prism](examples/spectra-prism.carmen) scores.
- [Play a part while editing its sound](docs/studio_guide.md#play-a-modular-instrument) in Studio, record slider or MIDI gestures as score automation, and reuse instruments as local presets or portable Carmen files.
- [Fit a pitched recording](docs/studio_guide.md#shape-a-sound-with-spectra) to editable harmonics and an envelope. The saved score plays in Studio and renders to WAV without the recording.
- [Explore variations](docs/studio_guide.md#explore-variations) in a passage, compare a Tonnetz move or a score-defined alternative, and keep a choice as an undoable source edit.

## [0.18.3](https://github.com/francescofarina/carmen-lang/compare/v0.18.2...v0.18.3) - 2026-12-28

### Fixed

- *(engine)* preserve score timing, MIDI routing and editor context ([#103](https://github.com/francescofarina/carmen-lang/pull/103))

### Added

- Expose an unambiguous integer seed and its editable range in [composition graph](docs/language_manual.md#inspect-a-composition-graph) JSON.
- Add Rust APIs to inspect written harmony without playback ornaments, reuse evaluated values for plots, and cancel audio imports, previews and inlay hints.

### Fixed

- Respect explicit tempos at ramp boundaries and use the preceding target for adjacent ramps in playback and notation.
- Preserve fractional tempos in MIDI rendered by LilyPond 2.26 while keeping scores compatible with LilyPond 2.24.
- Preserve Carmen tempo ramps, free meter, supported barlines and ties across tempo or meter changes on [MusicXML round trips](docs/language_manual.md#importing-musicxml). Keep free passages unnumbered in Studio’s Instant preview.
- Keep tuning channels consistent between single-player MIDI clips and the same passage exported for all players.
- Keep MPE bends, controllers and programs with their part, reserve sustained notes’ channels and order same-tick releases before new attacks.
- Show exact written lengths in whole notes in CLI summaries.
- Report initial BPM and playback seconds including repeats and fermatas in MCP `check_score`. Compare the selected movement in `try_passage`.
- Resolve definitions and references by scope across included drafts. Preserve multiline strings when formatting.
- Point `--eval` and `--audition` errors to the original file or the supplied expression.
- Return `[[]]` for `permutations([])` and check the work limit before copying large nested lists.

## [0.18.2](https://github.com/francescofarina/carmen-lang/compare/v0.18.1...v0.18.2) - 2026-12-27

### Fixed

- protect project sources, stabilize MPE channels and speed up previews

### Other

- *(audio)* speed up transcription and additive rendering

### Changed

- Speed up audio drafting by reusing each key’s Constant-Q window across the recording, with the same onset and overtone rules.
- Render additive timbres faster in WAV exports and custom Studio instruments, keeping dry playback independent of buffer size and seek order.

### Fixed

- Refuse CLI output paths that point to the score or its dependencies.
- Keep MPE bends stable across parts and report when more than 15 notes overlap.
- Reduce preview work by sharing performance timing and advancing each oscillator once per sample.

## [0.18.1](https://github.com/francescofarina/carmen-lang/compare/v0.18.0...v0.18.1) - 2026-12-26

### Added

- export SVG attack maps and expand ensemble and repertoire studies

### Added

- Add `--export attack-map` to draw an SVG of individual and simultaneous voice entrances.
- Use an original row for the four-part hocket in [Serial and Set Theory](examples/serial-and-sets.carmen).
- Add a mallet trio, string quartet and wind quintet to the example scores.
- Add [Instrument Study](examples/instrument-study.carmen) for MIDI program changes and [Harmonic Envelope](examples/harmonic-envelope.carmen) for comparing dry and filtered audio.
- Add listening prompts to the Scala duet and spectral trio, plus checks for ensemble timing and repertoire lengths.

### Fixed

- Exclude fully tied continuations from rhythm analysis. A chord still counts as one attack when a new pitch enters.
- Correct the Crab Canon, Invention No. 1, Prelude in E minor and the opening 39 bars of Gymnopédie No. 1 against the editions cited in each score.

## [0.18.0](https://github.com/francescofarina/carmen-lang/compare/v0.17.2...v0.18.0) - 2026-12-26

### Added

- harden MusicXML/MIDI/audio importers and refresh repertoire examples ([#99](https://github.com/francescofarina/carmen-lang/pull/99))

## [0.17.2](https://github.com/francescofarina/carmen-lang/compare/v0.17.1...v0.17.2) - 2026-12-26

### Fixed

- use squared velocity curve for dynamics and deduplicate MusicXML dynamic marks ([#97](https://github.com/francescofarina/carmen-lang/pull/97))

## [0.17.1](https://github.com/francescofarina/carmen-lang/compare/v0.17.0...v0.17.1) - 2026-12-26

### Fixed

- expand v0.17 manual examples and document Studio audio import ([#95](https://github.com/francescofarina/carmen-lang/pull/95))

## [0.17.0](https://github.com/francescofarina/carmen-lang/compare/v0.16.0...v0.17.0) - 2026-12-26

### Added

- composer ergonomics, expressive playback, free meter, ties, and audio import ([#93](https://github.com/francescofarina/carmen-lang/pull/93))

## [0.16.0](https://github.com/francescofarina/carmen-lang/compare/v0.15.5...v0.16.0) - 2026-12-25

### Added

- Bitwig / DAWproject export, VS Code grammar/commands, and Studio sync docs ([#91](https://github.com/francescofarina/carmen-lang/pull/91))

## [0.15.5](https://github.com/francescofarina/carmen-lang/compare/v0.15.4...v0.15.5) - 2026-12-25

### Added

- shared IDE engine, SoundFont/reverb audio, and expression export ([#89](https://github.com/francescofarina/carmen-lang/pull/89))

## [0.15.4](https://github.com/francescofarina/carmen-lang/compare/v0.15.3...v0.15.4) - 2026-12-19

### Fixed

- emit MusicXML accidentals, aggregate rests, and point tap to carmen-lang ([#87](https://github.com/francescofarina/carmen-lang/pull/87))

## [0.15.3](https://github.com/francescofarina/carmen-lang/compare/v0.15.2...v0.15.3) - 2026-12-19

### Fixed

- *(musicxml)* emit meter-aware automatic beams ([#85](https://github.com/francescofarina/carmen-lang/pull/85))

## [0.15.2](https://github.com/francescofarina/carmen-lang/compare/v0.15.1...v0.15.2) - 2026-12-19

### Fixed

- repair catalog examples and support keyword arguments on optional builtins ([#83](https://github.com/francescofarina/carmen-lang/pull/83))

## [0.15.1](https://github.com/francescofarina/carmen-lang/compare/v0.15.0...v0.15.1) - 2026-12-18

### Fixed

- align language manual quick-start transcript and function signatures ([#81](https://github.com/francescofarina/carmen-lang/pull/81))

## [0.15.0](https://github.com/francescofarina/carmen-lang/compare/v0.14.4...v0.15.0) - 2026-12-18

### Added

- expand composition engine, MPE/OSC, IDE LSP, MCP tools, and Studio bridge ([#80](https://github.com/francescofarina/carmen-lang/pull/80))

### Other

- sync carmen formula in homebrew-tap on release ([#78](https://github.com/francescofarina/carmen-lang/pull/78))

## [0.14.4](https://github.com/francescofarina/carmen-lang/compare/v0.14.3...v0.14.4) - 2026-12-10

### Other

- document 3D Harmonic Space and updated Studio toolbar/inspector ([#76](https://github.com/francescofarina/carmen-lang/pull/76))

## [0.14.3](https://github.com/francescofarina/carmen-lang/compare/v0.14.2...v0.14.3) - 2026-12-09

### Added

- add wasm32 target support and public audition::render_source API ([#74](https://github.com/francescofarina/carmen-lang/pull/74))

## [0.14.2](https://github.com/francescofarina/carmen-lang/compare/v0.14.1...v0.14.2) - 2026-12-09

### Fixed

- harden engine safety, fix passage trials and musical diffs, and improve CLI/REPL/LSP ([#72](https://github.com/francescofarina/carmen-lang/pull/72))

## [0.14.1](https://github.com/francescofarina/carmen-lang/compare/v0.14.0...v0.14.1) - 2026-12-08

### Added

- add orchestration, form and score analysis ([#70](https://github.com/francescofarina/carmen-lang/pull/70))

### Added

- Route attacks across players, orchestrate independently timed lines with register and density rules, and assemble forms by reordering or repeating movements.
- Inspect written register, voice density, pitch and rhythm distributions, and exact or transposed section returns.
- Find phrase spans, coordinated ensemble endings, and cadence candidates with evidence for declared and local keys.
- Assign a built-in General MIDI program to a named player from the top level of a score. Studio uses the same declaration for its instrument picker.
- Add the Texture and Form, Phrases and Cadences, and Overlapping Lines studies and update the language and Studio manuals.

## [0.14.0](https://github.com/francescofarina/carmen-lang/compare/v0.13.1...v0.14.0) - 2026-12-07

### Added

- Export the composition graph as Graphviz DOT and revise the expression of a named graph binding from the CLI.
- Illustrate held notes in a rhythm grid and the measured partials in the Resonant Trio.

## [0.13.1](https://github.com/francescofarina/carmen-lang/compare/v0.13.0...v0.13.1) - 2026-12-07

### Added

- Illustrate the language manual, Studio guide, and Countercurrent walkthrough with engraved scores and Studio views.

## [0.13.0](https://github.com/francescofarina/carmen-lang/compare/v0.12.0...v0.13.0) - 2026-12-07

### Added

- Preview and apply phrase functions to written bars in the CLI, Studio, VS Code, and Neovim.
- Inspect and edit a score's source-backed composition graph in Studio.
- Solve rhythms with attacks, rests, and holds. Fit measured partial tracks to an ensemble, and voice chords in cents.
- Carry first and second endings and bowed or plucked indications through MusicXML. Shape held notes in the built-in synthesizer.

## [0.12.0](https://github.com/francescofarina/carmen-lang/compare/v0.11.0...v0.12.0) - 2026-12-06

### Added

- Write pitched grace notes, staff hairpins, and simple repeats in Carmen.
  MusicXML import and export preserve these signs, and LilyPond engraves them.
- Perform grace notes and hairpin attacks in the shared engine. Full-file
  MIDI and WAV exports follow simple repeats.
- Try the Gesture Study and follow the example index for a listening or
  editing exercise with each published score.

## [0.11.0](https://github.com/francescofarina/carmen-lang/compare/v0.10.1...v0.11.0) - 2026-12-06

### Added

- Inspect attacks, holds, releases and rests in independently timed voices
  with `score_passage`.
- Use `solve_passage` to rank pitch realizations while preserving written
  rhythms, ties, expression and the rest of the score. Conflicting rules
  report the bar and beat where the search stopped.
- Try the four-part Suspension Study with `carmen --try solve_passage`.

## [0.10.1](https://github.com/francescofarina/carmen-lang/compare/v0.10.0...v0.10.1) - 2026-12-06

### Changed

- Rework the language manual and Studio guide around composing, auditioning,
  revising and delivering a score.
- Add a complete Countercurrent walkthrough and references for counterpoint,
  tuning and spectral analysis. Correct editor installation instructions.

## [0.10.0](https://github.com/francescofarina/carmen-lang/compare/v0.9.0...v0.10.0) - 2026-12-06

### Added

- add SoundFont audition and final barlines

## [0.9.0](https://github.com/francescofarina/carmen-lang/compare/v0.8.0...v0.9.0) - 2026-12-06

### Added

- distinguish audition instruments and add the Bach chorale

## [0.8.0](https://github.com/francescofarina/carmen-lang/compare/v0.7.0...v0.8.0) - 2026-12-06

### Added

- render programmable synthesis from Carmen scores ([#59](https://github.com/francescofarina/carmen-lang/pull/59))
- add weighted choices, rhythm sieves, and symbol rewrites ([#58](https://github.com/francescofarina/carmen-lang/pull/58))
- preserve channel expression in editable MIDI imports ([#57](https://github.com/francescofarina/carmen-lang/pull/57))
- audition musical expressions in editor projects ([#56](https://github.com/francescofarina/carmen-lang/pull/56))
- revise selected score voices with constraint grids ([#55](https://github.com/francescofarina/carmen-lang/pull/55))
- import Scala scales and engrave arbitrary cent offsets ([#54](https://github.com/francescofarina/carmen-lang/pull/54))

### Other

- Compose with measured spectral partial tracks ([#52](https://github.com/francescofarina/carmen-lang/pull/52))

## [0.7.0](https://github.com/francescofarina/carmen-lang/compare/v0.6.0...v0.7.0) - 2026-12-06

### Added

- add configurable LilyPond heading fonts ([#51](https://github.com/francescofarina/carmen-lang/pull/51))

### Other

- Trace computed pitches and document Studio listening views ([#49](https://github.com/francescofarina/carmen-lang/pull/49))

## [0.6.0](https://github.com/francescofarina/carmen-lang/compare/v0.5.2...v0.6.0) - 2026-12-05

### Added

- Define and rank composition rules across distant rhythmic and harmonic steps. The quartet and imitation studies demonstrate alternatives that keep selected material fixed.
- Try expressions against the current score and its includes through the CLI, editor integrations, and Studio’s Function Lab.
- Import Standard MIDI as editable music with original or quantized timing. Import compressed MusicXML and set separate page layouts for the full score and individual parts.
- Engrave eighth tones, track spectral partials over time, reuse tuning ratios and scales, and define additive harmonics for Studio playback.
- Explore motif recurrence, harmonic changes, register, and texture with the shared analysis tools.

The [language manual](https://github.com/francescofarina/carmen-lang/blob/v0.6.0/docs/language_manual.md) includes runnable examples. [Composition workflows PR](https://github.com/francescofarina/carmen-lang/pull/47)

### Rust API compatibility

- Update exhaustive matches on `MetadataKey` and `MetadataValue` to handle `Harmonics` and `Page`. The numeric discriminants for `MetadataKey::Cue` and `MetadataKey::ReplacePitch` changed.

## [0.5.2](https://github.com/francescofarina/carmen-lang/compare/v0.5.1...v0.5.2) - 2026-12-05

### Other

- Solve four-part harmony across a progression ([#45](https://github.com/francescofarina/carmen-lang/pull/45))

## [0.5.1](https://github.com/francescofarina/carmen-lang/compare/v0.5.0...v0.5.1) - 2026-12-05

### Added

- add constrained counterpoint, tuning and spectral studies

## [0.5.0](https://github.com/francescofarina/carmen-lang/compare/v0.4.1...v0.5.0) - 2026-12-05

### Added

- add voice leading, articulation and editor integrations

## [0.4.1](https://github.com/francescofarina/carmen-lang/compare/v0.4.0...v0.4.1) - 2026-12-04

### Added

- add score analysis and improve MusicXML exchange

## [0.4.0](https://github.com/francescofarina/carmen-lang/compare/v0.3.1...v0.4.0) - 2026-12-04

### Added

- [**breaking**] add score revision tools and editor integrations ([#37](https://github.com/francescofarina/carmen-lang/pull/37))

- Add list length, indexing, integer ranges, seeded draws, and timed phrase inversion and retrograde.
- Offer scope-aware completion, built-in hover help, and draft syntax diagnostics over the language server protocol.
- Add local MCP tools for function lookup, score validation, and written-score comparison.
- Anchor individual pitch corrections and reject ambiguous positional targets.
- Keep MusicXML pickups and scoped dynamics, and diagnose unsupported composite meters.
- Include key and clef in written-bar comparisons.
- Export explicitly routed MIDI player clips independently of the full-score channel budget.
- Print the CLI version with `--version`.
- Bound project expansion and account for string copies in the evaluation limit.
- Add Countercurrent and its saved two-take comparison as Studio examples.

### Compatibility

- Update exhaustive Rust matches on the public score metadata and analysis enums to cover the new variants.
- Add a pitch anchor to positional corrections when the written pitch repeats in the selected section.

## [0.3.1](https://github.com/francescofarina/carmen-lang/compare/v0.3.0...v0.3.1) - 2026-12-01

### Added

- trial score controls and export focused revisions ([#36](https://github.com/francescofarina/carmen-lang/pull/36))
- compare named movements and export exact rhythm ([#34](https://github.com/francescofarina/carmen-lang/pull/34))

### Other

- Add phrase variation, function discovery, and export fixes

## [0.3.0](https://github.com/francescofarina/carmen-lang/compare/v0.2.1...v0.3.0) - 2026-12-01

### Added

- support long-score movement workflows ([#22](https://github.com/francescofarina/carmen-lang/pull/22))
- add exact rhythm and written score analysis ([#21](https://github.com/francescofarina/carmen-lang/pull/21))
- [**breaking**] retain note source locations for Studio navigation ([#19](https://github.com/francescofarina/carmen-lang/pull/19))

### Other

- Refresh Carmen language reference and CLI examples ([#33](https://github.com/francescofarina/carmen-lang/pull/33))
- Add bounded named score controls and reusable recipe study ([#32](https://github.com/francescofarina/carmen-lang/pull/32))
- Export evaluated cue and rehearsal sheets ([#31](https://github.com/francescofarina/carmen-lang/pull/31))
- Add reproducible pitch shuffling for timed phrases ([#30](https://github.com/francescofarina/carmen-lang/pull/30))
- Expose nested project sources and evaluate unsaved include drafts ([#29](https://github.com/francescofarina/carmen-lang/pull/29))
- Add the 150-bar Return as a multi-file example ([#28](https://github.com/francescofarina/carmen-lang/pull/28))
- Retain sustained MusicXML notes through simple ties ([#27](https://github.com/francescofarina/carmen-lang/pull/27))
- Support structural revision, player parts, and timed cue delivery ([#26](https://github.com/francescofarina/carmen-lang/pull/26))
- Import editable MusicXML with written instrument transposition ([#25](https://github.com/francescofarina/carmen-lang/pull/25))
- Retain rehearsal marks and recurring MIDI players across movements ([#24](https://github.com/francescofarina/carmen-lang/pull/24))
- Support portable Carmen projects with shared source ([#23](https://github.com/francescofarina/carmen-lang/pull/23))

## [0.2.1](https://github.com/francescofarina/carmen-lang/compare/v0.2.0...v0.2.1) - 2026-11-29

### Added

- expose Carmen syntax spans and highlight REPL input ([#18](https://github.com/francescofarina/carmen-lang/pull/18))

### Other

- correct the Carmen 0.2.0 manual examples ([#16](https://github.com/francescofarina/carmen-lang/pull/16))

## [0.2.0](https://github.com/francescofarina/carmen-lang/compare/v0.1.2...v0.2.0) - 2026-11-29

### Added

- [**breaking**] preserve score fidelity and add MIDI and MusicXML exports

## [0.1.2](https://github.com/francescofarina/carmen-lang/compare/v0.1.1...v0.1.2) - 2025-07-31

### Added

- part concatenation ([#12](https://github.com/francescofarina/carmen-lang/pull/12))

### Other

- update project links ([#9](https://github.com/francescofarina/carmen-lang/pull/9))

## [0.1.1](https://github.com/francescofarina/carmen-lang/compare/v0.1.0...v0.1.1) - 2025-07-18

### Added

- support for inversion around pitch ([#8](https://github.com/francescofarina/carmen-lang/pull/8))
- add templates for issues and PRs ([#7](https://github.com/francescofarina/carmen-lang/pull/7))

### Fixed

- update crate repository url ([#3](https://github.com/francescofarina/carmen-lang/pull/3))

### Other

- release v0.1.0 ([#1](https://github.com/francescofarina/carmen-lang/pull/1))

## [0.1.0](https://github.com/francescofarina/carmen-lang/releases/tag/v0.1.0) - 2025-07-17

### Other

- init
