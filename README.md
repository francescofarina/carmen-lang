<p align="center">
  <img width="300" height="300" src="docs/assets/logo.svg">
</p>

# Carmen - Programmatic Music Composition

[![Crates.io](https://img.shields.io/crates/v/carmen-lang.svg)](https://crates.io/crates/carmen-lang)
[![Documentation](https://docs.rs/carmen-lang/badge.svg)](https://docs.rs/carmen-lang)
[![License](https://img.shields.io/badge/license-MIT%20OR%20Apache--2.0-blue.svg)](https://github.com/francescofarina/carmen-lang#license)

## Table of Contents

- [Features](#features)
- [Prerequisites](#prerequisites)
- [Installation](#installation)
- [Usage](#usage)
- [Examples](#examples)
- [Carmen Language Quick Start](#carmen-language-quick-start)
- [Development](#development)
- [Community](#community)
- [License](#license)

**Carmen** is a novel, programmatic language designed for music composition. It provides a flexible and expressive syntax to define musical structures, from simple melodies to complex multi-movement scores. It is built with a focus on clarity, modularity, and control, allowing composers and developers to create music through code.

## Features

- **Expressive Musical Notation:** Define pitches, durations, chords, rests, dynamics, and 18 performance articulations with a clear, concise syntax.
- **Hierarchical Structure:** Organize music into independent parameter streams, sequences, multi-voice parts, staves, timelines, movements, and scores.
- **Programmatic Control & Functional Library:** Use lexical closures (`fn(...) => expr`), negative-aware indexing, loops, and a 12-category library of 195 built-in functions across parameter streams (`make_phrase`, `extract_*`), math, strings, and list combinators.
- **Harmony, Counterpoint & Set Theory:** Work with 43 named scales, 25 chord qualities (`tonality_map`, `harmonic_path`), Fuxian species 1–5 counterpoint (`counterpoint_species`), 2–6 voice harmonization, Roman numeral harmonic analysis, and all 224 Allen Forte set classes (`forte_name`, `forte_set`, `z_mate`, `row_form`, `invariance_matrix`).
- **Stochastic, Chaos & Vector Engine:** Generate seeded distributions (`gaussian`, `exponential`, `poisson`, `cauchy`, `beta_dist`), variable-order Markov chains, Brownian bridges, 1D/2D cellular automata, and wave/noise curves mapped to music.
- **Context & Picture Sync:** Control tempo, time signatures, key signatures, clefs, and SMPTE cues (`23.976`–`60` and `"29.97df"` drop-frame) at any point in the score.
- **Score Export, MPE & OSC Streaming:** Write LilyPond, MusicXML, Type 1 MIDI, MPE microtonal MIDI (`--export midi-mpe`), SoundFont WAV renders, cue sheets, or stream real-time OSC 1.0 UDP (`--osc <host:port>`).
- **Score Import:** Turn MusicXML notation or a MIDI arrangement into editable Carmen. MIDI import offers exact timing or an optional grid. [MIDI import](docs/language_manual.md#importing-midi)
- **Developer Tools:** Includes AST inspection, a comment-preserving formatter, CLI catalog search (`--functions [query] [--category name]`), an IDE-grade LSP (`--lsp` with definitions, references, symbols, formatting, code actions, and inlay hints), and an 8-tool MCP server (`--mcp`).

## Prerequisites

- A current stable Rust toolchain. The locked dependencies require Rust 1.88 or later.
- LilyPond 2.24.3 or later for engraving and the rendered-score checks.

## Installation

### Using Cargo (Recommended)

The easiest way to install Carmen is through Cargo, Rust's package manager:

```bash
cargo install carmen-lang --locked
carmen --version
```

This will download, compile, and install the `carmen` executable from [crates.io](https://crates.io/). Use the manual for the version reported by the executable. If an older installation is on `PATH`, run the binary from your checkout as `./target/release/carmen` after building it.

### Building from Source

For development purposes or to use the latest unreleased features, you can build from source:

You will need to have the [Rust programming language](https://www.rust-lang.org/tools/install) toolchain installed on your system.

1.  **Clone the repository:**
    ```bash
    git clone https://github.com/francescofarina/carmen-lang.git
    cd carmen-lang
    ```
2.  **Build the project:**
    ```bash
    cargo build --release --locked
    ```
    The compiled binary will be located at `target/release/carmen`.

## Usage

The `carmen` executable can be used to run scripts, start an interactive REPL, or export compositions.

### Running a Script

To execute a script file, pass its path to the `carmen` executable:
```bash
carmen your_script.carmen
```

### Interactive REPL

Press **Tab** to complete names and **Tab** again to list matches with function
signatures. Use `\functions rhythm` in the REPL or `carmen --functions rhythm`
from the shell to search built-ins.

Run `carmen` without arguments to experiment in the interactive Read-Eval-Print Loop (REPL), with Carmen syntax highlighting in color terminals.

```bash
carmen
```
```
let theme = 1/8 [c4, d, e, f, g, a, b, c5];
theme |> transpose(2)
\quit
```

The first line defines a binding. The second prints its transposition. Press **Ctrl+D** or use `\quit` to exit.

### Exporting a Score

Use the `--export` flag to convert a `.carmen` file into other formats.

```bash
# Export to LilyPond format
carmen --export lilypond your_score.carmen score.ly

# Export editable notation, Type 1 MIDI, or MPE microtonal MIDI
carmen --export musicxml your_score.carmen score.musicxml
carmen --export midi your_score.carmen score.mid
carmen --export midi-mpe your_score.carmen score-mpe.mid

# Stream playback events in real time over OSC 1.0 UDP
carmen --osc 127.0.0.1:9000 your_score.carmen

# Search built-in functions across all 12 categories
carmen --functions --category "Set Theory & Serial"

# Export just the second movement, with its own meter, tempo, and part timing
carmen --export musicxml --movement 2 your_score.carmen movement-2.musicxml
carmen --export cue-sheet --movement 2 your_score.carmen movement-2.cues.csv

# Export to a plain text summary
carmen --export text your_score.carmen summary.txt
```

### Compare entrances

To see where the three players in [Seven Steps](examples/mallet-trio.carmen) enter together, export an attack map and open the SVG in a browser.

```bash
carmen --export attack-map examples/mallet-trio.carmen seven-steps.svg
```

Read each row from left to right. A dot marks one voice starting a note or chord. Red lines connect voices that enter at the same written instant. Rests and fully tied continuations leave a gap. In bar 5, follow the shift in the vibraphone pattern against the marimba’s steady eighth notes.

Hover over a dot for its exact position in whole notes from the movement start. For a single movement, use `--export attack-map --movement 2`. Use `--export rhythm-analysis` for the same attack positions in CSV.

### Debugging

Carmen provides flags to inspect the compilation process, which is useful for debugging.

- `--tokenize`: Shows the stream of tokens from the lexer.
- `--parse`: Displays the Abstract Syntax Tree (AST).
- `--inspect`: Provides a more detailed, human-readable view of the AST.
- `--graph`: Lists the top-level composition bindings and their connections. Use `--graph-edit` to print a revised binding for review. [Composition graph commands](docs/language_manual.md#inspect-a-composition-graph)
- `--lsp`: Provides completion, hover help, go-to-definition, find-references, document symbols, formatting, code actions, inlay hints, and syntax diagnostics to editors through the [language server](docs/language_manual.md#editor-integration).
- `--mcp`: Exposes 8 tools (catalog search, score checks, comparison, analysis, graph inspection, rendering including MPE, passage trials, and music theory) to a compatible local AI client. [MCP setup](docs/language_manual.md#llm-integration)

Open your project in [VS Code](editors/vscode/README.md) or [Neovim](editors/neovim/README.md) for in-editor highlighting, completion, help and diagnostics.

```bash
carmen --parse your_script.carmen
```

## Carmen Language Quick Start

Here is a small example of a multi-staff piano part written in Carmen.

```carmen
// File: example.carmen
score "Simple Piano Piece" {
    @composer "Jane Doe";
    @tempo 120;

    timeline {
        part "Piano" {
            staff 0 { // Right hand
                @clef "treble";
                [1/4 c5, 1/8 d5, 1/2 e5];
            };

            staff 1 { // Left hand
                @clef "bass";
                [1/4 c3, 1/8 g3, 1/2 e4];
            };
        };
    };
};
```

To compile this and generate a LilyPond file for sheet music:

```bash
carmen --export lilypond example.carmen example.ly
```

Once you have the `example.ly` file, you can generate a PDF of the sheet music using [LilyPond](http://lilypond.org/):
```bash
lilypond example.ly
```

For a complete guide to the language syntax and features, please see the [**Language Manual**](docs/language_manual.md).

For the native composition workflow, see the [Studio build README](https://github.com/francescofarina/carmen-mac), the [Studio User Guide](docs/studio_guide.md), and the [Countercurrent walkthrough](docs/studio_first_piece.md).

## Examples

Explore three chamber scores in the [example collection](examples/README.md).
Count the changing groups of seven in the [mallet trio](examples/mallet-trio.carmen),
trace the melody through the [string quartet](examples/string-quartet.carmen),
or compare the written and sounding pitches of the [wind quintet](examples/wind-quintet.carmen).

In [Independent Gestures](examples/independent-gestures.carmen), two players
share one Spectra sound. [Brighten just the answer](docs/language_manual.md#shape-one-player-or-phrase)
without changing the other player. In [After Rain](examples/after-rain/after-rain.carmen),
switch `electric` from `0` to `1` to hear the same piano, cello and flute lines
on three [reusable patches](examples/after-rain/palette.carmen).

In [Tide Lines](examples/tide-lines.carmen), `ascent |> crescendo("p", crest)`
sets a [named arrival dynamic](docs/language_manual.md#named-arrival-dynamics).
Change `stronger` to `1` to raise the crest without moving the cello pulse
or changing the instrument’s filter sweep.

[Texture and Form](tests/fixtures/workspace/texture-and-form.carmen) distributes a phrase between two players, assembles an ABA form, and measures section recurrence, voice density, register, pitch and rhythm. Try it in Studio’s Function Lab or follow the [language reference](docs/language_manual.md#building-and-inspecting-texture-and-form).

[Phrases and Cadences](tests/fixtures/workspace/phrases-and-cadences.carmen) demonstrates register and density rules for orchestration alongside automatic phrase and cadence candidates. Studio’s analysis charts let you select and audition each passage. [Language reference](docs/language_manual.md#orchestrating-phrases-and-finding-cadences)

[Overlapping Lines](tests/fixtures/workspace/overlapping-lines.carmen) adds independently timed material, local-key analysis, and coordinated ensemble endings. Compare revisions under **Analysis → Compare Phrase Analysis…**. [Language reference](docs/language_manual.md#independent-layers-and-local-keys)

Explore additional recent studies for [Parameter Streams](tests/fixtures/workspace/parameter-streams.carmen), [Tonality & Counterpoint](tests/fixtures/workspace/tonality-and-counterpoint.carmen), [Stochastic & Markov Study](examples/stochastic-study.carmen), and [Serial & Set Theory](examples/serial-and-sets.carmen), alongside public-domain repertoire including [Bach · Crab Canon](examples/bach-crab-canon.carmen), [Bach · Invention No. 1](examples/bach-invention-1.carmen), [Satie · Gymnopédie No. 1](examples/satie-gymnopedie-1.carmen), [Chopin · Prelude Op. 28 No. 4](examples/chopin-prelude-op28-no4.carmen), and the [Phase Study](examples/phase-study.carmen).

### Basic Melody
```carmen
// Simple melody with rests and dynamics
let melody = [
    1/4 c4 mf,
    1/8 d4,
    1/8 e4,
    1/2 f4 p,
    1/4 ~
];
```

### Bach chorale

[BWV 269, “Aus meines Herzens Grunde”](examples/bach-bwv-269.carmen) is a complete four-part example. Follow the inner voices to the first fermata, then mute the soprano in Studio and listen for the alto and tenor motion.

```sh
carmen --export lilypond examples/bach-bwv-269.carmen Bach.ly
```

### Musical Transformations
```carmen
// Define a theme and apply transformations
let theme = 1/4 [c4, d, e, f];

// Apply transformations
let transposed = theme |> transpose(7);      // Transpose up a perfect fifth

// Pitch class set analysis
let chord_set = {0, 4, 7};                       // C major triad as pitch classes
let normal = chord_set |> normal_form();         // Get normal form
let prime = chord_set |> prime_form();           // Get prime form
let ic_vec = chord_set |> ic_vector();           // Get interval class vector
let inverted = chord_set |> invert(2);           // Get inversions
```

### Multi-Staff Piano Score
```carmen
score "Piano Piece" {
    @composer "Carmen User";
    @tempo 120;
    @time_signature 4/4;

    timeline {
        part "Piano" {
            staff 0 {
                @clef "treble";
                [1/4 c5, 1/8 d5, 1/2 e5];
            };

            staff 1 {
                @clef "bass";
                [1/4 c3, 1/8 g3, 1/2 e4];
            };
        };
    };
};
```

For guided exercises, see the [example scores](examples/README.md).

## Development

Rust applications can use [`analysis::ScoreAnalysis`](src/analysis.rs) with an evaluated `Score` to inspect exact attack positions by voice, find shared attacks, and compare written events by bar. The comparison works on two single-movement scores with matching meter and voice structure.

Follow **Don't Repeat Yourself (DRY)**. Keep each musical rule in one place, reuse it across the interpreter and exporters, and keep modules small and readable. Add regression tests through the public interfaces for changed behavior.

If you want to contribute to Carmen or work on the project for development purposes:

1.  **Clone the repository:**
    ```bash
    git clone https://github.com/francescofarina/carmen-lang.git
    cd carmen-lang
    ```
2.  **Build in debug mode:**
    ```bash
    cargo build --locked
    ```
3.  **Run tests:**
    ```bash
    cargo test --locked --all-features --all-targets
    ```
4.  **Run with your changes:**
    ```bash
    cargo run -- your_script.carmen
    ```

Run the formatting, lint, and documentation checks. With LilyPond installed, also run the PDF and MIDI regression check.

```bash
cargo fmt --all -- --check
cargo clippy --locked --all-features --all-targets -- -D warnings
cargo test --locked --all-features --doc
cargo test --locked --test mod rendered_score_fidelity -- --ignored
```

See [native audio benchmarks](tests/perf/README.md) to measure transcription
and additive rendering in release mode, including an optional Mac-only
comparison of CPU and GPU frequency analysis.

The canon lineage example uses stable source note IDs to keep a cello pitch correction attached across theme edits. It exports an eight-bar piano and cello canon as LilyPond and reports the correction's origin or its unresolved source ID.

```bash
cargo test --locked --example canon_lineage
cargo run --example canon_lineage -- --save-correction correction.carmen 30 eb3
cargo run --example canon_lineage -- examples/canon_lineage/theme.carmen correction.carmen > canon.ly
```

We welcome contributions! Please see our [contributing guidelines](CONTRIBUTING.md) for more information.

## Community

- **Issues & Bug Reports**: [GitHub Issues](https://github.com/francescofarina/carmen-lang/issues)
- **Documentation**: [Language Manual](docs/language_manual.md)
- **Crate Documentation**: [docs.rs/carmen-lang](https://docs.rs/carmen-lang)

## License

This project is dual-licensed under the terms of the [MIT License](LICENSE.MIT) and the [Apache License 2.0](LICENSE.Apache). You may choose to use this software under the terms of either license.
