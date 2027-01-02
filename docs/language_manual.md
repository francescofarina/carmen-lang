# Carmen Language

Carmen is a programming language for composing music. A plain-text `.carmen`
file can hold a written score, a recipe for generating one, or an experiment
that returns a value. Run it in a terminal or open it in [Carmen Studio](studio_guide.md).

## Quick start

Install the CLI with `cargo install carmen-lang --locked`, then run
`carmen --version`. This uses the [Rust toolchain](https://rustup.rs/).
Studio bundles a CLI at `Carmen Studio.app/Contents/MacOS/carmen`.
Follow the [Countercurrent walkthrough](studio_first_piece.md) to start
in Studio.

### Run an expression

Save this in `pitches.carmen`. The pitch `c4` is middle C. The pipe `|>`
passes the pitch list to `transpose`, which raises it by seven semitones.

```carmen
let notes = [c4, e, g];
notes |> transpose(7);
```

```console
$ carmen pitches.carmen
[g4, b4, d5]
```

### Export a score

Save this as `phrase-fifth.carmen`. The theme fills two 4/4 bars. In the
Melody part the answer follows the theme. The Bass part starts at the same
time and repeats its two-bar accompaniment.

```carmen export
let theme = [
    1/8 [d4, f, g, a], 1/2 c5,
    1/4 bb4, 1/8 [a4, g], 1/2 f4,
];
let answer = theme |> transpose(7);
let bass = [1/2 (d3, a3), 1/2 (c3, g3), 1/2 (bb2, f3), 1/2 (a2, e3)];

score "Phrase and Answer" {
    @tempo 104;
    @time_signature 4/4;
    timeline {
        part "Melody" {
            @rehearsal "Theme";
            theme;
            @rehearsal "Answer";
            answer;
        };
        part "Bass" { @clef "bass"; bass; bass; };
    };
};
```

```console
$ carmen --export lilypond phrase-fifth.carmen phrase-fifth.ly
Successfully exported to: phrase-fifth.ly
```

Run `lilypond phrase-fifth.ly` with [LilyPond](https://lilypond.org/download.html)
to make `phrase-fifth.pdf`. The upper staff carries the theme and answer,
and the lower staff repeats its accompaniment.

```console
$ carmen --export midi phrase-fifth.carmen phrase-fifth.mid
Successfully exported to: phrase-fifth.mid
```

Open the MIDI file in your DAW, or run
`carmen --export wav phrase-fifth.carmen phrase-fifth.wav` for audio you
can hear in any WAV player. [Listen to the score](https://www.carmen-lang.org/examples/phrase-and-answer)

### Compare two scores

Copy `phrase-fifth.carmen` to `phrase-octave.carmen` and change
`transpose(7)` to `transpose(12)`. The written pitches in bars 3–4
change. Their rhythms and the bass stay the same.

```console
$ carmen --compare-bars phrase-fifth.carmen phrase-octave.carmen
movement,bar,part,part_name,staff,voice,bar_start_whole_notes,bar_end_whole_notes,change
"",3,1,"Melody",,1,2/1,3/1,pitch
"",4,1,"Melody",,1,3/1,4/1,pitch
```

### Look up a function

Use `--functions` to search names and descriptions. Use `--try` to print an
example you can save to a file and edit.

```console
$ carmen --functions with_rhythm
[Phrases & Parameters] with_rhythm(phrase, durations)  Change the rhythm of a phrase while keeping its notes, chords, rests and expression.
```

### Find a workflow

| To do this | Read |
| --- | --- |
| Write parts, staves, voices and movements | [Structuring music](#structuring-music) |
| Set meter, tempo, key and clef | [Musical context](#controlling-the-musical-context) |
| Make variations and test ideas | [Programming](#programming-constructs), [REPL](#repl) and [editor integration](#editor-integration) |
| Write and rank constrained realizations | [Counterpoint](#constraint-based-counterpoint), [four-part harmony](#four-part-harmony) and [composer-defined rules](#composer-defined-rules) |
| Use frequency ratios, equal divisions or imported scales | [Microtonal pitches](#microtonal-pitches) and [Scala scales](#scala-scales-and-reference-frequencies) |
| Turn a recording into notes or a playable instrument | [Analysing a recording](#analysing-a-recording) or [Carmen Spectra in Studio](studio_guide.md#shape-a-sound-with-spectra) |
| Import or deliver a score | [MusicXML import](#importing-musicxml), [MIDI import](#importing-midi) and [score export](#exporting-scores) |

## Syntax

### Basics
End each statement in a file with `;`. Comments start with `//` and run to
the end of the line. Use `[]` for lists, `()` for tuples and function calls,
and `{}` for blocks and pitch-class sets. A list of events sounds in sequence.
A tuple of pitches is a chord. A tuple of timed phrases starts those phrases
together.

#### Operations
Use `+`, `-`, `*`, `/` and `%` for arithmetic, and
`==`, `!=`, `<`, `>`, `<=` and `>=` for comparison. Use
`and`, `or` and `not` for logic. `and` skips its right operand when
the left is false, and `or` skips it when the left is true. Group an
expression in parentheses to make the order explicit.

- Use `+` to join lists and `*` to repeat a list a whole number of times.
- Add two durations or multiply a duration by a non-negative integer. A contiguous fraction such as `1/4` is a duration literal. Use spaces, as in `1 / 4`, for numeric division.

### Metadata
Use `@` statements for score metadata and musical settings. Put title,
composer and copyright inside the score you want to export. Musical
settings such as tempo and clef follow the [context hierarchy](#score-context-hierarchy).

```carmen
@title "My Composition";
@composer "John Doe";
@copyright "2026";
```

### Musical concepts

- **Pitch:** Standard musical notation using lowercase note names (a-g), accidentals (`s` or `#` for sharp, `b` for flat), and an (optional) octave number.
  - Middle C is `c4`. Case is ignored for parsing.
  - Examples: `c4`, `fs5` (F-sharp 5), `eb3` (E-flat 3), `a0`, `b#4` (B-sharp 4).
  - LilyPond export supports single and double accidentals, including `css4` (C double-sharp 4) and `bbb3` (B double-flat 3).
  - The octave belongs to the written note. `bs4` is written B-sharp 4 and sounds as C5. `cb4` is written C-flat 4 and sounds as B3. An omitted octave inherits the previous written octave in the phrase. Explicit spellings survive evaluation and export. Chromatic transposition and inversion use sounding pitches and spell newly calculated notes with sharps.

- **Pitch Class:** a group of pitches with the same or enharmonic name, regardless of octave. Can be specified using the note name without octave (e.g., `c`, `d#`, `eb`) or using the integer representation (0-11).

- **Pitch-class set**. An unordered collection of distinct pitch classes,
  such as `{0, 1, 4}`. [Open Music Theory, Pitch and Pitch Class](https://human.libretexts.org/Bookshelves/Music/Music_Theory/Open_Music_Theory_2e_%28Gotham_et_al.%29/08%3A_20th-_and_21st-Century_Techniques/8.02%3A_Pitch_and_Pitch_Class)

- **Chord:** A collection of pitches played simultaneously, represented as a tuple of pitches, e.g. `(c4, e4, g4)` for a C major chord.

- **Duration:** Specified using durations relative to a whole note.
  - Base durations:
    - `1`: Whole note
    - `1/2`: Half note
    - `1/4`: Quarter note
    - `1/8`: Eighth note
    - `1/16`: Sixteenth note
    - `1/32`: Thirty-second note
    - `1/64`: Sixty-fourth note
  - Dotted durations: Add one or more dots `.` after the base symbol. Each dot adds half the value of the preceding duration.
  - Non-standard durations: Use a fraction with a non-standard denominator, e.g. `1/7` for a septuplet.

- **Dynamics:** Specified using standard dynamic markings.
  - Dynamic symbols: `pppp`, `ppp`, `pp`, `p`, `mp` (default if unspecified), `mf`, `f`, `ff`, `fff`, `ffff`.
  - Dynamics persist across sequential notes and chords within the same sequence until a new dynamic is specified.

- **Attribute:** Written markings on a note or chord.
  - Carmen supports `staccato`, `accent`, `tenuto`, `fermata`, `slur_start`, and `slur_end`.
  - `fermata` marks a hold in LilyPond and MusicXML. Studio, MIDI and WAV automatically stretch the marked span to 1.75 times its normal playback duration across all parts. Overlapping holds do not multiply. The written duration stays the same.
  - Attributes apply only to the specific note/chord they follow and do not persist like dynamics.
  - LilyPond and MusicXML carry these markings. Studio and MIDI shorten
    staccato notes to half their written duration and add 12 velocity units
    to accented notes, with a maximum of 127.

- **Rest:** Represent silence in the music and are defined with `~`.



### Structuring music

#### Musical Events

Musical events are defined as `duration pitch/chord/list [dynamic] [attribute]... ;`.
Octaves can carry, but durations do not carry across statements. To give four
notes the same length, write `1/4 [d4, f, a, g];`. For example:

```carmen
1/4 c4; // Quarter note C4, default dynamic (mp)
1/4 ~; // Quarter rest
1/8. e5 f; // Dotted eighth E5, forte dynamic
1/2 gs3 pp staccato; // Half note G#3, pianissimo, staccato
1/4 (c4, e4, g4) mf; // Quarter note C major chord (C4 E4 G4), mezzo-forte
1/8 [c4, b3, c4, d4] f; // Sequential eighth notes C4, B3, C4, D4 with forte dynamic
1/8 [c4, b3, ~, d4] f; // Sequential eighth notes C4, B3, rest, D4 with forte dynamic
```

Use `slur_start` and `slur_end` on the first and last note of a simple
phrase in the same voice. LilyPond and MusicXML carry those slurs.

Lists and chords can be combined

```carmen
1/8 [c4, d, (e4, g), ~, (g4, b), c5, ~] p; // Sequence of 1/8 notes, chords and rests with piano dynamic
```

When defining a sequence of notes within a list or tuple, the octave of the last note with a specified octave is implicitly carried over to subsequent notes that lack an octave. This simplifies writing melodic lines.
```carmen
// This sequence...
1/8 [c4, d, e, f];
// ...is equivalent to:
1/8 [c4, d4, e4, f4];

// The octave can be changed mid-sequence:
1/8 [c4, d, e, e5, d, c, b4];
// ...is equivalent to:
1/8 [c4, d4, e4, e5, d5, c5, b4];
```

A dynamic on a sequence sets the starting level. An explicit dynamic on the first note or chord takes precedence.

Write tuplets with exact whole-note fractions. Three `1/12` notes fit
one quarter-note beat because `3 × 1/12 = 1/4`. Two `1/24`
notes fit in one of those triplet slots. In compound meter, the felt
beat can differ from the quarter-note unit used by Carmen’s tempo clock.
[Open Music Theory, Other Rhythmic Essentials](https://human.libretexts.org/Bookshelves/Music/Music_Theory/Open_Music_Theory_2e_%28Gotham_et_al.%29/01%3A_Fundamentals/1.11%3A_Other_Rhythmic_Essentials)

```carmen
1/12 [c3, d, e]; // Three eighth-note triplets in one quarter-note beat
[
    1/12 c3,
    1/24 [d3, e],
    1/12 f3,
];
1/7 [c3, d, e, f, g, a, b]; // Seven equal notes in one whole note
```

#### Sequences

A list of timed events plays in order. A rest advances the list’s time
cursor by its written duration. Store a sequence with `let` to reuse it in
several voices or movements.

```carmen
let theme = [
    1/4 c4 p staccato, // Quarter note C4, piano, staccato
    1/8 (d4, fs) mf, // Eighth note chord (D4 F#4), mezzo-forte
    1/2 e4 fff, // Half note E4, fff
]; // Total duration is 7/8 of a whole note (3.5 quarter-note beats)
```

Inside a part or staff, nested lists play in order. A loop can return a list of events on each iteration to build a longer phrase.


#### Multi-voice sequences
Multi-voice sequences allow for simultaneous musical expressions, useful for polyphonic music. They are defined using tuples.

```carmen
let violin_1 = [1/8 [c5, d, e] p];
let violin_2 = [1/8 [g4, a, b] f];
let violins = (violin_1, violin_2); // Both voices start together
```


#### Parts
A part collects musical expressions for an instrument or section. It can include sequences, staves, and context changes.

```carmen
let violin_1 = [1/4 c5, 1/4 d5];
let violin_2 = [1/4 g4, 1/4 a4];

let violins = part "Violins" {
    (violin_1, violin_2); // Both voices start together
};
```

Use `@offset 1/4;` to bring a player in one quarter note late. The exact
duration shifts the entire part, including its staves, MIDI events and
[local automation](#shape-one-player-or-phrase). A written rest instead
occupies time **inside** the part. MIDI channels run from 1 to 16. LilyPond
assigns its own MIDI channels when it renders the score.

In whole-score MIDI, a part with the same unique name in several movements
becomes one track. Set `@player "Wind 1";` inside the part to give it a stable
track name even when its visible name changes, for example from flute to
piccolo. Use the same `@player` ID and `@channel` when that player returns.
Set a 1-based General MIDI program with `@midi_program 74;` at the start of
a part. Whole-score MIDI can change programs when that player returns in a
new movement.

Studio's built-in instrument picker writes `@midi_program (1, "Flute", 74);`
at the top level. The number identifies the movement in score order, and
the player uses its `@player` ID when one is declared. An assignment targets
one player and sets its opening program. It does not remove a custom
`@synth`, later program changes or the part’s written material.

Studio normally plays General MIDI programs through its bundled SoundFont.
CLI WAV export uses synthesized timbres unless you assign a SoundFont.
A program change affects notes starting at or after that
offset. With no program yet in effect, playback looks for a common name such
as Piano, Cello, Clarinet or Flute in `@instrument`, or in the part name when
`@instrument` is absent. These name matches are for audio only. Write
`@midi_program` to assign the program in MIDI exports. The same phrase plays
four times with different sounds in [Instrument Study](../tests/fixtures/workspace/instrument-study.carmen).

Use [programmable synthesis](#programmable-synthesis) or [a sampled
SoundFont](#auditioning-with-soundfonts) to choose a more specific sound for audio.

For an instrument written at transposed pitch, put
`@transpose_instrument (-1, -2);` at the start of the part. The pair gives
the written-to-sounding interval in diatonic steps and semitones. This
example makes a written C4 sound as B-flat 3. MIDI and Studio audition use
sounding pitch. MusicXML and LilyPond retain the written notes and the
instrument's transposition.

```carmen
// Offset by a whole note, instrument name, and MIDI channel
let violins = part "Violins" {
    @instrument "Violin"; // Specify instrument name
    @channel 1; // Specify MIDI channel
    @offset 1; // Offset by a whole note

    1/4 c5;
};
```

Parts can also include context settings and changes. A tempo or key change takes effect at the current position in the part's direct note sequence. Inside a staff, the position advances after each musical statement. With only simultaneous staves, declare shared starting settings at the part level and later changes inside a staff.

Place `@rehearsal "Development";` at the start of a named section, at the
current position in a part or staff. A label names one position per movement.
MusicXML and LilyPond carry the mark, and Studio links to the section in its
form outline.

Repeat `@rehearsal "Return";` in two players to check that they arrive
together. Matching positions produce one mark. If a player is early or
late, evaluation reports both locations and the exact difference, including
any `@offset`. No rests are added. For independent entrances, use different
labels or put the mark in just one part. Free meter uses whole-note offsets.

Use an override in the containing timeline to revise one generated pitch
without changing the shared rule. Name the occurrence directly with `anchor`
and give its name as the third argument to `@replace_pitch`.

```carmen export
let answer = 1/4 g4;
score "Revision" {
    timeline {
        @replace_pitch ("Lead", "Coda", "last answer", g4, eb4);
        part "Clarinet" {
            @player "Lead";
            1/1 c4;
            @rehearsal "Coda";
            answer |> anchor("last answer");
        };
    };
};
```

The anchor belongs to one timed note or chord. It must occur once in the
selected player and rehearsal section, so inserting notes earlier in the
section preserves the intended edit. An existing duration or zero in the
third argument still selects a position. If that written pitch occurs more
than once in the section, add an anchor to identify the one you mean. Update
or remove an unresolved override before running the score again.

```carmen
let violins = part "Violins" {
    @tempo 120; // Set tempo
    @time_signature 4/4; // Set time signature

    1/4 c5;
    @tempo 90;
    @key_signature "D";
    1/4 d5;
};
```

##### Multi-staff parts
Parts can also be defined with multiple staves, allowing for complex arrangements with different instruments or voices. Each staff can have its own sequences and context changes.

Each staff starts at the beginning of the part. Musical statements inside a staff play in order. A note or list continues the first voice. A tuple starts its voices together, and the next statement starts after the longest voice finishes. Notes written directly in the part form a separate first staff in LilyPond, alongside any explicit staves.

```carmen
let piano = part "Piano" {

    staff 0 {
        @clef "treble";
        1/4 c5;
        [1/8 d5, 1/2 e5]; // Continue the right hand sequence
    }; // Treble clef for right hand

    staff 1 {
        @clef "bass";
        [1/4 c3, 1/8 g3, 1/2 e4]; // Left hand sequence
    }; // Bass clef for left hand;

};
```
##### Extending parts
Parts can be extended with additional sequences or context changes after their initial definition. This allows for modular composition and reusing parts in different contexts.

```carmen
let violins = part "Violins" {
    1/4 c5;
};

let answer = part "Violins" {
    @tempo 100;
    1/4 d5;
};

violins + answer;
```

#### Timeline
A timeline groups parts that start together, with any `@offset` applied to
each part. It also holds tempo and meter changes shared across those parts.
Put simultaneous parts in one timeline. Use at most one direct timeline per
score or named movement; use separate movements for successive timelines.

```carmen
let violin_1 = [1/4 c5, 1/4 d5];
let violin_2 = [1/4 g4, 1/4 a4];

let my_timeline = timeline {
    part "Violins" {
        @instrument "Violin";
        (violin_1, violin_2);
    };

    part "Cello" {
        @instrument "Cello";
        [1/4 c3, 1/8 g3, 1/2 e4];
    };
};
```

#### Score
A score is the top-level container for a composition. The export command expects the file to evaluate to a score.

```carmen
score "Symphony No. 1" {
    // Global metadata
    @composer "Jane Doe";
    @title "Symphony No. 1 in C Major";
    @copyright "2024";
    @tempo 120; // Default tempo for all movements

    // Single timeline for simple compositions
    timeline {
        part "Violins" {
            @instrument "Violin";
            [1/4 c5, 1/8 d5, 1/2 e5];
        };

        part "Cello" {
            @instrument "Cello";
            [1/4 c3, 1/8 g3, 1/2 e4];
        };
    };
};
```
##### Multi-movement scores
Scores can contain multiple movements or sections, each with their own timeline and context settings. LilyPond export writes each movement in score order with its name above the music.
```carmen
score "Sonata in D Major" {
    @composer "Jane Composer";
    @title "Sonata in D Major";
    @key_signature "D"; // Global key signature

    movement "Allegro" {
        @tempo 140;
        @time_signature 4/4;

        timeline {
            part "Piano" {
                staff 0 {
                    @clef "treble";
                    [1/4 d5, 1/4 e5, 1/2 fs5];
                };
                staff 1 {
                    @clef "bass";
                    [1/4 d3, 1/4 a3, 1/2 d4];
                };
            };
        };
    };

    movement "Adagio" {
        @tempo 60; // Override global tempo
        @key_signature "G"; // Change key for this movement

        timeline {
            part "Piano" {
                staff 0 {
                    [1/2 g4 p, 1/2 a4, 1/1 b4];
                };
                staff 1 {
                    [1/1 g2 p];
                };
            };
        };
    };
};
```

##### Cues for picture

Add cue placement to a movement with
`@cue ("M03", "v2", "01:00:12:08", 24, "Picture/Reel.mov");`. Use a stable
cue ID, a revision, a non-drop `HH:MM:SS:FF` start, a frame rate of 24, 25 or
30, and a project-relative picture path. Use an empty path for a cue without
a picture reference. The movement's MIDI file carries the SMPTE start, and
Studio includes the timecode and the WAV placement sample in the delivery
manifest. Whole-score MIDI follows the score's movement order.

Use `@rehearsal "Door closes";` at a musical position to give the event a name.
The cue sheet lists the cue start and each rehearsal mark. A movement with
rehearsal marks alone still produces a sheet with musical and elapsed timing.

##### A minimal score
Use an explicit score block for export.

```carmen export
score "Simple Song" {
    @title "Simple Song";
    @composer "John Doe";
    timeline {
        part "Piano" {
            [1/4 c4, 1/4 d4, 1/2 e4];
        };
    };
};
```

## Controlling the Musical Context

These `@` declarations change the musical context at their position in the score.

**1. `tempo`:**
Sets the tempo in quarter-note beats per minute. Playback and MIDI use 120 when the score supplies no tempo.
```carmen
@tempo 120; // Set initial tempo to 120 BPM
```

`@tempo_ramp (0, 1, 60);` slows from 120 toward 60 BPM over one whole
note. An explicit `@tempo` at the start sets the starting rate. A mark at
the end takes effect there without changing the preceding curve. For example,
`@tempo (90, 1/1);` starts the next bar at 90 BPM in 4/4. Adjacent ramps
start at the preceding target unless a mark overrides it. Ramps cannot
overlap or contain an `@tempo` strictly between their endpoints.

**2. `time_signature`:**
Sets the time signature as `@time_signature NUMERATOR/DENOMINATOR`. LilyPond export uses it for measure layout.

```carmen
@time_signature 4/4; // Common time (4 beats per measure, quarter note gets the beat)
@time_signature 3/4; // Waltz time (3 beats per measure, quarter note gets the beat)
```

Without a time signature, playback, bar navigation, MusicXML and Studio’s Instant preview use 4/4. LilyPond hides the time signature and automatic interior barlines when there is no pickup. To omit those barlines in both previews, use `@time_signature "free";`. The final barline remains.

To place a shared change at an exact position, use `@tempo (100, 3/8);` or `@time_signature ((3, 4), 3/8);` in the timeline. The position is a duration measured from its start. Use this form when a change falls inside a held note or between attacks in all voices.

Use `@pickup 1/4;` at the start of a timeline for a one-quarter opening
measure in a longer meter. LilyPond engraves the pickup, and MusicXML labels
it as measure 0. Studio and Changed Bars count it as the first navigable bar.

For unmeasured passages, use `@time_signature "free";` (or `@time_signature ("free", 1/1);` for a mid-score transition) and return to metered time with `@time_signature ((3, 4), 2/1);`. Place explicit barlines with `@barline "|";`, `"||"`, `"|."`, `"dashed"`, or `"dotted"` (optionally at an offset, e.g. `@barline ("||", 3/2);`). Use `tie` to connect consecutive identical pitches across attacks or barlines in both notation and playback:

```carmen export
score "Free Meter and Ties" {
    timeline {
        @time_signature "free";
        @barline ("||", 3/2);
        @time_signature ((3, 4), 3/2);
        part "Piano" {
            @instrument "piano";
            [1/2 c4 tie, 1/2 c4, 1/2 e4];
            [1/4 f4, 1/4 g4, 1/4 a4];
        };
    };
};
```

**3. `key_signature`:**
Sets the key signature from a quoted tonic and an optional mode. The mode defaults to major.

```carmen
@key_signature "C"; // C major, no sharps or flats
@key_signature "G"; // G major, one sharp (F#)
@key_signature "Bb minor"; // B-flat minor, five flats
```

> It defaults to `None` if not specified, meaning no key signature is applied. This is useful for free-form music or when the key signature is not relevant.

**4. `clef`:**
Sets the clef for the current part or staff. A clef changes how a pitch
appears on the staff while its sounding pitch stays the same.

```carmen
@clef "treble"; // Treble clef (G clef)
@clef "bass"; // Bass clef (F clef)
```

> It defaults to `treble` if not specified.

### Score context hierarchy

Tempo, meter, key, and clef changes take effect at their recorded positions. At the same position, the most specific setting wins. The order from broadest to most specific is score, movement, timeline, part, then staff. If a scope sets the same property twice at one position, its last declaration wins.

LilyPond uses a shared tempo and meter for all parts in a movement or standalone timeline. If equally specific parts or staves give different tempos or meters at the same position, export reports a conflict. Key signatures and clefs apply separately to each staff. Pitches without an accidental still name natural notes.

```carmen
score "Example" {
    @tempo 120; // Global tempo

    movement "Fast" {
        @tempo 160; // Overrides global tempo for this movement

        timeline {
            part "Violin" {
                @tempo 140; // Sets a shared tempo for the movement at its start

                [1/4 c5]; // Uses part tempo (140)
                @tempo 180; // Local tempo change
                [1/4 d5]; // Uses local tempo (180)
            };
        };
    };
};

```

### Time coordinates

| Where you enter a time | Unit and origin |
| --- | --- |
| Note durations, `@offset`, `duration(3, 16)` | Fractions of a whole note |
| Explicit timeline tempo and meter changes | Whole notes from the start of the timeline |
| `@midi_event`, `@automation` | Whole notes from the start of the part, after `@offset` |
| [`automate`](#shape-one-player-or-phrase) | Whole notes from each occurrence of the phrase, including rests |
| Spectra patch `lanes`, `--midi-clip` and score-wide CSV offsets | Whole notes from the start of the evaluated score |
| Studio **Range…** | Quarter-note positions starting at 1 |
| Studio **Go to Bars…** and score grid functions | Inclusive bar numbers starting at 1 in the selected movement |
| Spectrum start, window and step | Seconds from the start of the WAV for the start, seconds of elapsed time for window and step |

At `@tempo 120;`, a quarter note lasts half a second. In 6/8, a
dotted-quarter pulse at 80 per minute also has 120 quarter notes per
minute. For a passage starting at the second quarter note and ending
just before the fourth, use Studio range **2** to **4** or CLI clip
coordinates `1/4 3/4`. A tempo change alters the elapsed seconds and
leaves these written positions intact.
[Open Music Theory, Compound Meter and Time Signatures](https://human.libretexts.org/Bookshelves/Music/Music_Theory/Open_Music_Theory_2e_%28Gotham_et_al.%29/01%3A_Fundamentals/1.10%3A_Compound_Meter_and_Time_Signatures)

## Programming Constructs


### Variables

Variables are defined using the `let` keyword. They can hold any Carmen value, including numbers, strings, lists, timelines, and more. Variable names are case-sensitive and must start with a letter or underscore.

```carmen
let root = c4; // Middle C
```

### Functions

Declare reusable musical operations with `def`. Put parameters in
parentheses and the body in braces. A body without `return` gives the
value of its last statement. Use `return` to give a result early.

```carmen
def major_third(root) {
    return root + 4; // Returns the pitch 4 semitones above the root
};

// The pipe passes c4 as the first argument.
let x = c4 |> major_third(); // Calls major_third with c4 as the argument, resulting in e4
```
The pipe supplies the first argument. For example, `theme |> transpose(7)`
is `transpose(theme, 7)`. When a function expects a pair of pitches,
`(e4, c4) |> pi(ordered=true)` supplies both pitches and sets its named option.

After a dynamic or articulation, the pipe receives the whole timed group:
`1/4 [d4, f, a, g] p |> transpose(5)`. Without a marking, the pipe can
belong to the pitch expression. For a timed phrase, use parentheses:
`(1/4 [d4, f, a, g]) |> hairpin("crescendo")`.

### Named score controls

Declare a top-level integer control with its current value, minimum, and
maximum. The name is available as a number in following statements. The
bounds are inclusive, and the name must be unique among top-level bindings.

```carmen
control answer_interval(7, -12, 12);
let motif = [1/8 c4, 1/8 eb4, 1/4 g4];
let answer = motif |> transpose(answer_interval);
```

Carmen reads the value from source during each run and reports an
out-of-range value at its declaration. Studio can audition and edit controls
in the entry file or a nested include. Put the controls in one file and the
functions that use them in another to share a recipe across scores.

The runnable [Controls Study](../tests/fixtures/controls-study/Study.carmen) includes
pitch, pulse and call-and-response recipes. Change `answer_interval` from
`7` to `3` and listen for the same pulse under a lower answer. Change
`pulse_subdivision` from `2` to `3` and hear a different rhythm under the same
melody.

```sh
carmen --export midi tests/fixtures/controls-study/Study.carmen controls-study.mid
```

### Conditions

`if` selects one branch. Use its result to choose a phrase, a duration or
another value. An absent `else` produces an empty result when the condition
is false. `false`, zero, empty strings and empty lists count as false.

```carmen
let raised = true;
let upbeat = if (raised) {
    1/4 e4;
} else {
    1/4 c4;
};
```

### Loops

`for` reads a list and collects one result for each item. For example,
build three transpositions of one phrase and play them in sequence.

```carmen
let phrase = [1/8 c4, 1/8 e4, 1/4 g4];
for (shift in [0, 7, -5]) { phrase |> transpose(shift); };
```

`while` checks its condition before each iteration and collects the
results. Blocks have local bindings, so a `let` inside the body does not
update a binding in the condition. Carmen stops a `while` loop after
10,000 iterations. For a known number of repetitions, use a list
repetition such as `phrase * 4` or iterate over `range(0, 4)`.

## Built-in Functions

Run `carmen --functions` for the complete list, or add a query such as
`carmen --functions chord`. The [REPL](#repl), an editor and Studio’s
Function Lab let you test the same functions on your material.

### Lists and seeded choice

- `length(list)` returns the item count. `at(list, index)` retrieves an item by its zero-based index and reports an error for an index outside the list.
- `range(start, end)` produces ascending integers from `start` up to the exclusive `end`. It returns an empty list when `end` is at or below `start`.
- `permutations(list)` returns every arrangement of up to seven items. `permutations([])` returns `[[]]`. Large nested lists can exceed the evaluation work limit.
- `choose(list, seed)` draws one item from a nonempty list. `random_int(minimum, maximum, seed)` draws an integer with both bounds included. The bounds and seeds are signed 32-bit integers. Each call uses its own seed, so a later call with the same arguments repeats the result.

```carmen
control variation_seed(17, 0, 99);
let palette = [c4, eb, g];
let first_pitch = palette |> at(0);
let answer = for (index in range(0, 4)) {
    1/8 choose(palette, variation_seed + index);
};
let interval = random_int(-5, 5, variation_seed);
```

### Intervals

- `pitch_interval(pitch1, pitch2, ordered=false)` (`pi`) measures distance
  in semitones. It includes cent offsets for tuned pitches.

```carmen
(c4, e) |> pi(); // Returns 4 (C4 to E4 is a major third)
(c4, e5) |> pi(); // Returns 16
```

If the sign of the interval is important, one can pass the `ordered` parameter as `true` to get the signed interval:

```carmen
(e4, c) |> pi(ordered=true); // Returns -4
```

- `pitch_class_interval(class1, class2, ordered=false)` (`pci`) measures
  the shorter distance around the twelve semitone classes, from 0 to 6.

```carmen
(0, 4) |> pci(); // Returns 4 (C to E is a major third)
(c, e) |> pci(); // Returns 4
```

Pass `ordered=true` to measure the upward distance from the first pitch class to the second, from 0 to 11 semitones.

```carmen
(0, 8) |> pci(); // Returns 4
(0, 8) |> pci(ordered=true); // Returns 8
```

### Transformations

Pitch-class set analysis accepts note names and integers from 0 to 11 in the same set, such as `{c, 4, g}`.

- `transpose(object, semitones)` (`T(object, semitones)`) shifts pitches,
  pitch classes, sets, chords and phrases by a whole number of semitones.

```carmen
c4 |> transpose(4); // Transposes C4 up a major third to E4
c |> transpose(4); // Transposes pitch class C up a major third to E
{0, 4, 7} |> transpose(2); // Transposes pitch class set {C, E, G} up a whole step to {D, F#, A}
let theme = [1/4 c4, 1/8 d4, 1/2 e5]; // Sequence of musical events
theme |> transpose(2); // Transposes the sequence up a whole step to [1/4 d4, 1/8 e4, 1/2 fs5]
1/4 [c3, c4, (c3, c4), ~] |> transpose(3) mp; // transpose a sequence within an event
```

For single pitches and pitch classes, `+` and `-` are shorthand for transposition. The resulting shift must be a signed 32-bit integer number of semitones.

- `shuffle_pitches(phrase, seed)` permutes the sounding pitch groups of a timed phrase. Rests remain in place. A chord travels as one group, with its written spelling intact. Every slot keeps its duration, onset, dynamics and articulations. Supply a timed event or a list of timed events and a signed 32-bit integer seed. The same phrase and seed reproduce the same order, independently of other calls.

```carmen
let phrase = [1/8 c4 p staccato, 1/8 ~, 1/4 eb4 mf, 1/8 fs4, 1/8 a4, 1/4 (c5, g5)];
let answer = phrase |> shuffle_pitches(7);
```

The first sounding slot becomes the C5–G5 chord and keeps its piano staccato eighth note. Re-run with seed `11` to try another ordering. Different seeds can produce the same permutation, especially on a short phrase. See the [two-part example](../tests/fixtures/workspace/pitch-shuffle.carmen).

- `with_pitches(phrase, pitches)` puts a new pitch or chord into each sounding slot of a timed event or list of timed events. Give one pitch group per note or chord, in order. Rests, durations, dynamics, and articulations stay in place. Source navigation points to the original rhythmic slot and to the replacement call.

```carmen
let rhythm = [1/8 c4 p staccato, 1/8 ~, 1/4 (e4, g4) mf, 1/2 c5];
let revised = rhythm |> with_pitches([d4, (f4, ab), db5]);
```

Use the [Pitch Study](../tests/fixtures/workspace/pitch-study.carmen) to audition the two pitch lists with an independent pulse. Run these commands from the language checkout. The two MIDI files have different pitches, and the two rhythm CSVs are identical.

```sh
carmen --set colour=0 --export midi tests/fixtures/workspace/pitch-study.carmen original.mid
carmen --set colour=1 --export midi tests/fixtures/workspace/pitch-study.carmen revised.mid
carmen --set colour=0 --export rhythm-analysis tests/fixtures/workspace/pitch-study.carmen original.csv
carmen --set colour=1 --export rhythm-analysis tests/fixtures/workspace/pitch-study.carmen revised.csv
diff original.csv revised.csv
```

- `with_rhythm(phrase, durations)` changes the exact duration of each note, chord, or rest in order and recalculates the onsets. Give one positive duration per event, including rests. It keeps pitch spelling, dynamics, and articulations. See the [three-section Rhythm Study](../tests/fixtures/workspace/rhythm-study.carmen) for a variation against an unchanged pulse.
- `duration(numerator, denominator)` creates an exact fraction of a whole note from two positive integers. Use it in a `with_rhythm` duration list or as a position for a shared change. It can express fractions outside the literal notation, such as `duration(127, 1920)` from a MIDI performance.

```carmen
let theme = [1/4 c4 p, 1/4 (eb4, g4) accent, 1/4 ~, 1/4 f4];
let answer = theme |> with_rhythm([1/8, 3/8, 1/8, 3/8]);
```

- `with_dynamics(phrase, markings)` replaces a phrase’s dynamic markings while keeping its pitches, durations, rests and articulations. Supply one marking per note or chord. A chord shares one marking and rests consume none. Use quoted names such as `"p"`, `"mf"` and `"f"`, or integers from 1 to 127 for exact playback velocities. The last marking carries forward in the part until the next marking. See the [three-section Dynamics Study](../tests/fixtures/workspace/dynamics-study.carmen) for an answer that grows louder against an unchanged pulse.

```carmen
let theme = 1/4 [db4, (eb4, g), ~, f4] mp staccato;
let answer = theme |> with_dynamics(["p", "mf", "f"]);
```

`extract_dynamics(theme)` returns written markings, not a velocity for every
attack. A `nil` slot means no new marking. Passing that list back to
`with_dynamics` keeps the gaps and lets the previous level carry.

- `with_articulations(phrase, groups)` replaces the local staccato, accent, tenuto and fermata markings. Give one group for every note or chord. Rests take no group. Use a name, a list of names for combined markings, or `[]` to clear a slot. The phrase keeps its pitches, exact durations, dynamics and slurs. Studio and MIDI play staccato at half the written duration and accents with 12 added velocity units, capped at 127. Tenuto uses the full written duration.

```carmen
let phrase = [1/8 c4 p slur_start, 1/8 ~, 1/4 (db4, f4) mf slur_end, 1/2 g4];
let detached = phrase |> with_articulations(["staccato", ["accent", "tenuto"], []]);
```

- `voice_lead(from, target, low, high)` finds a voicing inside the inclusive register that moves the least in total sounding cents. Both chords must have the same size, from two to eight pitches. Source voices are ordered by sounding pitch. The target contributes its pitch classes, including doublings, written accidentals, and cent offsets. The result avoids crossings and unisons, and ties resolve deterministically. It reports an error if the register cannot fit every target pitch. This is a voicing operation. Rules such as avoiding parallel fifths belong in the composer's choice of progression.

```carmen
let opening = (c4, e, g);
let arrival = voice_lead(opening, (db5, fb5, ab5), c4, c5); // (db4, fb4, ab4)
let phrase = [1/2 opening mp, 1/2 arrival mf];
```

The [Voicing Study](../examples/voicing-study.carmen) has independent controls for spacing and articulation. Export both versions to MIDI to listen over the same pulse, or compare the written parts in MusicXML.

- `invert(object, axis)` (`I(object, axis)`) accepts a pitch-class or
  pitch axis. A pitch-class axis works on pitches, pitch classes,
  pitch-class sets, chords and phrases. A specific pitch axis reflects
  a pitch, chord or phrase around that sounding pitch.

  - For a pitch-class axis `n`, each class `x` becomes `(n − x) mod 12`.
    This is the post-tonal `Iₙ` convention.

  ```carmen
  0 |> invert(4); // Returns 4
  4 |> invert(9); // Returns 5
  {0, 4, 7} |> invert(7); // Returns {7, 3, 0}
  ```

  - Pitch Inversion (around specific pitch): Inverts pitches around a specific pitch, preserving octave relationships.

  ```carmen
  c4 |> invert(c3); // C4 around C3 returns C2
  e4 |> invert(c4); // E4 around C4 returns G-sharp 3
  g4 |> invert(c4); // G4 around C4 returns F3
  ```

Pitch-class inversion of a pitch uses the octave of the input's sounding note. Phrase inversion keeps the phrase's rhythm, rests, and markings. `retrograde(phrase)` reverses the order of timed events, moving each duration, rest, and written marking with its event. Slur endpoints reverse with the phrase.

```carmen
let theme = [1/4 c4 p, 1/8 ~, 3/8 (e4, g4) f];
let answer = theme |> invert(c4) |> retrograde();
```


### Constraint-based counterpoint

`counterpoint(cantus, domains, max_leap)` chooses one pitch per cantus note. A domain is a pitch or a list of possible pitches. Give a single pitch to fix an entrance, cadence or other note. The solver stays on one side of the cantus, excludes unisons and parallel fifths and octaves, and respects the maximum melodic leap. It minimizes the total semitone motion over the complete line. Supply `intervals=[...]` to change the permitted vertical interval classes. The default allows octaves, thirds, fifths and sixths. If no solution reaches a note, Carmen reports its one-based position.

```carmen
let cantus = [c4, d, e, d, c];
let choices = [g4, [f4, a, b], [g4, b, c5], [f4, a, b], e4];
let upper = counterpoint(cantus, choices, 5);
1/2 upper mp;
```

This works like a note-against-note exercise. The cantus firmus is the
fixed line. Each domain controls how much freedom the new line has at
that attack. Fix B4–C5 over D4–C4 to approach the closing octave by
contrary stepwise motion. This complete draft lets you hear the result
and inspect the vertical intervals.

```carmen export
let cantus = [c4, d, e, d, c];
let upper = counterpoint(cantus, [g4, [f4, a, b], [g4, b, c5], b4, c5], 5);
score "Contrary cadence" {
    @tempo 88;
    @time_signature 2/4;
    timeline {
        part "Cantus" { 1/2 cantus; };
        part "Counterpoint" { 1/2 upper; };
    };
};
```

Review direct fifths and octaves, repeated intervals and melodic contour
separately when following a first-species method. The built-in solver
enforces its stated rules and leaves those choices to the composer.
[Open Music Theory, First-Species Counterpoint](https://human.libretexts.org/Bookshelves/Music/Music_Theory/Open_Music_Theory_1e_%28Wharton_and_Shaffer_Eds%29/02%3A_Voice-Leading_and_Model_Composition/2.03%3A_Strict_Two-Voice_Composition_-_Composing_a_First-Species_Counterpoint)

### Four-part harmony

`harmonize(chords, ranges, fixed=...)` solves a four-voice progression across all its bars. Supply a triad or four-note chord for each bar. The chord's octave numbers do not fix the register. The result uses every pitch class and doubles one chord tone in a triad. The four ranges and output pitch lists are in bass, tenor, alto, soprano order. Each range is an inclusive pair `(low, high)`.

```carmen
let chords = [(c4, e, g), (f3, a, c4), (c4, e, g)];
let ranges = [(e2, c4), (c3, g4), (g3, d5), (c4, g5)];
let fixed = [[c3, ~, ~, g4], ~, [c3, ~, ~, c5]];
let voices = harmonize(chords, ranges, fixed=fixed);
1/1 at(voices, 3);
```

Use `~` to leave a voice or whole bar free. Set `max_leap` from 1 to 24 semitones, with 7 as the default. Set `spacing` to three maximum intervals in semitones between adjacent voices, with `[19, 12, 12]` as the default. Voices remain in strict pitch order and avoid parallel fifths and octaves between any pair of parts. The solver ranks complete solutions by total semitone motion across all four voices. Set `alternative` to 2, 3, or 4 to audition the next available solutions. The search supports up to 64 bars and reports the first blocked bar with the range, harmony, spacing, or movement rule involved. Narrow the ranges or add fixed notes if the search reaches its work limit.

Open [Harmony Study](../tests/fixtures/workspace/harmony-study.carmen) with `carmen --try harmonize` or choose `harmonize` in Studio’s **Function Lab**. In the Lab, change the first value in `control solution(1, 1, 4)` and run again. The eight-bar progression keeps its bass and cadence pitches locked in all four alternatives.

For tonal part writing, start by fixing the bass and the notes that
establish the cadence. Check leading-tone resolution and doubling by ear
and in the score. A solution with the smallest total motion can still
give an undesirable melodic line in one voice. Use a grid rule when you
want a resolution enforced at a specific step.
[Multimodal Musicianship, SATB Part Writing](https://pressbooks.macalester.digital/multimodalmusicianship/chapter/satb-part-writing/)

### Composer-defined rules

`solve_grid(grid, rules, prefer=[], alternative=1, across=[], prefer_across=[])` fills a sequence of steps. Each row contains one cell per voice or parameter. A cell can fix a pitch, rest, duration, boolean or number, or list the permitted choices. Index rows from 1 in rules and access cells with zero-based `at`.

```carmen
def avoid_unisons(step, previous, current) {
    pi(at(current, 0), at(current, 1)) > 0;
};
let grid = solve_grid([[c4, [c4, e]], [d4, [d4, f]]], [avoid_unisons]);
1/2 (for (step in grid) { at(step, 1); });
```

A rule takes `(step, previous, current)` and returns a boolean. `previous` is empty at step 1. A preference takes the same arguments and returns a nonnegative integer cost. Total cost is summed across the passage, and `alternative=2` through `8` request successively ranked realizations where available. `check_grid(written, rules)` applies the same rules to an already filled grid and returns `[step, rule_name]` for each failure. Use pure functions so rule results depend only on their inputs and the project bindings they read.

For a fixed bass and a flexible upper voice, a hard rule can encode
allowed vertical intervals while a preference rewards small upper-voice
movement. The step-one guard gives its entrance zero motion cost.

```carmen
def consonant(step, previous, current) {
    let distance = pi(at(current, 0), at(current, 1)) % 12;
    distance == 3 or distance == 4 or distance == 7 or distance == 8 or distance == 9;
};
def upper_motion(step, previous, current) {
    if (step == 1) { 0; } else { pi(at(previous, 1), at(current, 1)); };
};
let options = [[c4, g], [d4, [f4, a, b]], [e4, [g4, b, c5]]];
solve_grid(options, [consonant], prefer=[upper_motion]);
```

Use `cell == ~` to test for a rest. Pitch equality compares sounding pitch with tuning offsets. Durations compare exact fractions.

Use `profile_grid(written)` to derive starting ranges and movement limits from authored notes. Each column reports `[lowest_pitch, highest_pitch, largest_leap_in_semitones, sounded_cells]`. It measures leaps between consecutive sounding cells and skips rests. You can reuse those values in another rule or adjust them before solving.

Use [Quartet Revision](../tests/fixtures/workspace/quartet-revision.carmen) via `carmen --try solve_grid` or Studio’s **Function Lab**. Set `revision` to `0` to hear the written quartet. In alternatives `1` through `4`, only the inner parts in bars 5–12 may change. The rule asks for thirds and sixths above the bass on downbeats and the preference favours small inner-voice motion. `original_issues` shows the steps that fail the downbeat rule.

### Rules across a passage

Use `across` to relate distant steps, such as an opening and a return. Each entry is `[[step, ...], rule]`. Steps are in increasing order and use the same one-based numbering as local rules. The function gets one argument containing just those rows in order and returns a boolean. `prefer_across` takes entries of the same form and adds each function’s nonnegative integer cost once. Local and scoped costs contribute to the same ranking.

```carmen
def return_to_opening(rows) { at(at(rows, 0), 0) == at(at(rows, 1), 0); };
let form = [[[1, 4], return_to_opening]];
let line = solve_grid([[[c4, e]], [d4], [g4], [e4]], [], across=form);
1/4 (for (row in line) { at(row, 0); });
```

`check_grid(written, rules, across=form)` reports a scoped failure as `[last_step, rule_name, steps]`. Local failures still have two fields. `solve_grid` names the blocked rule and its steps if a passage has no reachable solution. With wide domains or many overlapping scopes the solver can reach its work limit. Fix more cells or reduce a scope to the steps its rule reads.

[Imitation and Return](../examples/imitation-and-return.carmen) uses an eighth-note grid shared by two voices. One voice answers the other a fifth higher after a bar, each voice can attack or rest on its own steps, and the opening pitch returns in the final bar. Use `carmen --try imitation` or open the study in Studio’s **Function Lab**. Change `realization` to hear four admissible combinations of opening pitch and flute upbeat.

### Solve attacks, holds, and rests

`solve_rhythm(grid, rules, beats_per_bar, steps_per_beat, first_bar=1)`
uses numeric cells for silence (`0`), attack (`1`), and hold (`2`).
Each column describes one player's choices. Keep a cell fixed to lock an
entry or cadence, or give it a list of choices. The solver disallows
holds after silence and reports the bar, beat, and rejected rule when
it cannot continue. It accepts the same `prefer`, `alternative`, and
scoped rules as `solve_grid`. Use a separate grid for each meter.

```carmen
let states = solve_rhythm([[1], [[0, 2]], [1], [2]], [], 2, 2);
rhythm_phrase([c4, e], (for (row in states) { at(row, 0); }), 1/8);
```

`rhythm_phrase(pitches, states, step)` consumes a pitch or chord at every
attack, extends the previous note on a hold, and writes silence as a
rest.

![Four eighth-note cells have the states attack, rest, attack, and hold. The written phrase is an eighth-note C4, an eighth rest, and a quarter-note E4.](figures/rhythm-grid.webp)

*The last two cells make one quarter-note E4. Only the attack consumes a pitch.*

The [Rhythm Constraints study](../tests/fixtures/workspace/rhythm-constraints.carmen)
locks the cello, requires three viola attacks, and fixes the last attack.
Change `realization` to compare alternatives over the same pulse.

### Apply rules to written parts

Use `score_pitch_grid(score, voices, first_bar, last_bar, movement_number=1)` to read the pitches of voices with shared written attacks. It produces one row per attack and one column per selected voice, in the order you supplied. Select a part by name or player ID. For a part with several voices, use `[player, staff_number, voice_number]`, with a one-based voice number. Bar numbers are inclusive and local to the chosen movement.

In [A Quartet Revision](../tests/fixtures/scoped-quartet/Revise.carmen), read bar 2, give only two notes new pitch options, and rank the solutions. `with_score_pitch_grid(score, voices, first_bar, last_bar, pitches, movement_number=1)` substitutes the result at those attacks. Each voice must have single notes at the selected attack positions, and the selection must contain the full duration of each selected note. Rests, written expression, and unselected music carry through to the revised score.

```sh
carmen --eval Revise.carmen 'original_issues;'
carmen --set realization=0 --export lilypond Revise.carmen Original.ly
carmen --set realization=2 --export lilypond Revise.carmen Revised.ly
```

To revise an imported work, save the output of `--import-musicxml` and bind its score with `let original = score …` as in [the quartet source](../tests/fixtures/scoped-quartet/Original.carmen). Run `check_grid` on the original rows to see which constraints they fail, then use `solve_grid` with the freedoms you choose. The cited step numbers count the selected attacks, starting at one.

### Revise independently timed voices

Use `score_passage(score, voices, first_bar, last_bar, movement_number=1)`
to read a written passage with staggered attacks, releases and sustained notes.
Select players or explicit staff voices as with `score_pitch_grid`. The
inclusive bar numbers are local to the chosen movement. Each row has
`[bar, beat, pitches, states]`. Carmen adds a row at each selected barline
and wherever a selected voice attacks or releases within the passage.
Beats start at 1 and use the current meter’s denominator.

| State | Meaning |
| --- | --- |
| `"attack"` | This voice begins a note at this point. |
| `"hold"` | A note that began earlier continues at the same pitch. |
| `"release"` | The note ends here and the voice has no new attack. |
| `"rest"` | The voice remains silent. |

The `pitches` list follows the requested voice order and uses `~` for
silence. It describes the written pitches and durations. For example,
a written staccato note can release earlier in audio than it does in
this grid.

Use `solve_passage(score, voices, first_bar, last_bar, domains, rules,
movement_number=1, prefer=[], alternative=1, across=[], prefer_across=[])`
to return the complete revised score. Give each voice a domain for its
notes that fit wholly inside the selection.

| Domain | What it allows |
| --- | --- |
| `~` | Keep every pitch in that voice as written. |
| `e4` or `[d4, e4, g4]` | Use a fixed pitch or an explicit palette. |
| `(g3, c4)` | Use the inclusive chromatic range. |
| A function taking `(bar, beat, written)` | Return a pitch or list for that attack. Use this to lock a cadence or change a palette by harmony. |

Rule functions still take `(step, previous, current)`. The last two
arguments are the lists of pitches, with an empty previous list at the
first step. Use `at(positions, step - 1)` to read the row’s bar, beat
and attack states from `score_passage`. Charge preferences at an attack
when you want a cost counted once for each changed note. Scoped rules
and costs use the same one-based rows. `alternative=2` through `8`
request ranked realizations where available.

```carmen export
let reading = score "Two moving lines" {
    @time_signature 4/4;
    timeline {
        part "Bass" { 1/2 [c3, d]; };
        part "Upper" { 3/4 e4; 1/4 f4; };
    };
};
def keep_above(step, previous, current) {
    pi(at(current, 0), at(current, 1), ordered=true) > 0;
};
solve_passage(reading, ["Bass", "Upper"], 1, 1, [~, (d4, g)], [keep_above]);
```

The upper voice has one pitch from beat 1 through beat 3, even when
the bass moves. Both voices keep their attacks, releases, durations and
expression. A note that crosses either end of the selected bars takes
part in the rules with its original pitch. Joined ties remain intact.
Select single-note voices and up to 256 time points. If a search is too
wide, reduce the pitch palettes or the number of bars.

In [Suspension Study](../examples/suspension-study.carmen), the alto
holds C4 as the bass moves from F to G and then resolves to B3. Lock the
bass and soprano and compare three realizations of the inner voices.

![Four staves of the Suspension Study. The clarinet ties C across a barline while the viola enters after a rest.](figures/suspension-score.webp)

*The written reading. Follow the clarinet tie as the lower parts move underneath it.*

```sh
carmen --try solve_passage > Suspension.carmen
carmen --eval Suspension.carmen 'positions;'
carmen --set realization=1 --export wav Suspension.carmen First.wav
carmen --set realization=2 --export wav Suspension.carmen Second.wav
carmen --set realization=3 --export musicxml Suspension.carmen Third.musicxml
```

To check a conflict, evaluate the following in the study. The rule asks
the held C4 to be absent on the first beat of bar 3. Carmen reports
`Bar 3, beat 1` and `no_suspension`.

```text
def no_suspension(step, previous, current) {
    let position = at(positions, step - 1);
    at(position, 0) != 3 or at(position, 1) != 1 or at(current, 2) != c4;
};
solve_passage(reading, voices, 2, 4, domains, [no_suspension]);
```

[Listen to the four readings](https://www.carmen-lang.org/examples/suspension-study)

### Transform a voice inside a score

`transform_passage(score, voice, first_bar, last_bar, transform, movement_number=1)`
passes one written voice's notes, chords, and rests to a function, then
returns the revised full score. Bar numbers are inclusive and movement-local.
Use a player name, its ID, or `[player, staff, voice]` to address a voice.
Keep the result the same total length. Choose selection edges that do
not cross a note or chord.

From the language repository, preview a change in Countercurrent using
`phrase` for the selected music. Write the trial beside the original
when it uses relative includes.

```sh
carmen --trial-source examples/countercurrent.carmen Flute 1 5 6 \
  'phrase |> transpose(7)' > examples/Countercurrent-trial.carmen
carmen --export midi examples/Countercurrent-trial.carmen Trial.mid
```

The generated source keeps the draft and adds a function and a scoped
transformation. Open it in Studio or compare it with the original
using `--compare-bars`. [Try Function in Score](studio_guide.md#try-a-function-in-score)
does the same in Studio. Editor clients audition both versions in the
chosen bars and can apply the generated source as an undoable edit.

### Composition material and analysis

- `euclidean(pulses, steps, rotation=0)` returns a list of booleans with evenly distributed attacks. Positive rotation moves attacks to the right.
- `random_walk(start, minimum, maximum, steps, length, seed)` returns integer values starting at `start`. Each choice must remain inside the bounds. Repeated steps in the list give those steps more weight. The same seed reproduces the walk.
- `tone_row_matrix(row)` returns twelve rows of twelve numeric pitch classes. Supply twelve distinct pitches, pitch classes, or integers from 0 to 11. The first row is your original row.
- `motif_matches(line, motif)` finds overlapping, transposed occurrences in a list of pitches. Each match is `[one_based_step, transposition_in_semitones]`. Intervals account for tuning offsets. `interval_histogram(line)` returns `[signed_semitones, count]` for adjacent notes.
- `harmonic_changes(score)` returns `[whole_note_fraction, pitch_classes]` at each change in the set of sounding pitches. The time is an exact fraction string and classes are semitones from C modulo twelve. Held and octave-doubled notes count once. A rest inside the score has an empty set.
- `weighted_choices(items, weights, length, seed)` draws repeatedly with replacement. Use one nonnegative integer weight per item. A weight of zero excludes an item and the same seed reproduces the draws.
- `sieve(classes, steps, intersect=false)` returns one boolean per step, starting at step zero. Each class is `[positive_period, phase]`. The default marks steps in any class. Set `intersect=true` to require every class.
- `rewrite_symbols(symbols, rules, passes)` repeatedly maps text symbols to lists of symbols. Each pass reads the previous list and replaces all matching symbols simultaneously. Symbols without a rule pass through unchanged.

For a twelve-tone sketch, choose a row and make the matrix. The supplied
row determines the order of pitch classes. The matrix provides related
rows, while you choose register, rhythm and how to group the line.

```carmen
let row = [0, 1, 4, 2, 9, 5, 6, 3, 8, 7, 10, 11];
let matrix = tone_row_matrix(row);
let first_row = at(matrix, 0);
1/8 (for (class in first_row) { transpose(c4, class); });
```

Split the row into three four-note phrases and use a different register
for each. Compare the sound of those changes while keeping the classes
and their order fixed.
[Open Music Theory, Basics of Twelve-Tone Theory](https://human.libretexts.org/Bookshelves/Music/Music_Theory/Open_Music_Theory_2e_%28Gotham_et_al.%29/09%3A_Twelve-Tone_Music/9.01%3A_Basics_of_Twelve-Tone_Theory)

Try [Recurrence Study](../tests/fixtures/workspace/recurrence-study.carmen) with `carmen --try recurrence` or in Studio’s Function Lab. A sieve places the flute attacks, a symbolic rewrite sets their register, and seeded weights select the pitches. Change the seed to hear different pitches over the same rhythm and cello line.

```carmen
let rhythm = euclidean(3, 8);
let degrees = random_walk(0, 0, 7, [1, -1, 2], 8, 47);
1/8 (for (step in range(0, 8)) {
    if (at(rhythm, step)) { edo(c4, at(degrees, step), 12); } else { ~; };
});
```

### Microtonal pitches

`tune(pitch, cents)` sets an offset from −99 to +99 cents while retaining the written base pitch. `edo(root, step, divisions)` finds a step in an equal division of the octave and rounds the result to the nearest cent. Steps can be negative or span octaves. Studio plays the tuned frequencies and places notes between semitone rows. Pitch intervals return fractional semitones where appropriate.

```carmen
let tuned = (tune(c4, 50), edo(c4, 6, 19), tune(g4, -14));
1/2 tuned mp;
```

Use `edo(root, step, 48)` or a multiple of 25 cents with `tune` to write eighth tones. LilyPond engraves 25-cent steps through double flats and double sharps. The eighth-tone accidental shows the nearest semitone sign with its signed cent adjustment. For example, `tune(d4, 75)` prints D-sharp with `−25¢`. Quarter-tone accidentals use their usual signs. Run `carmen --try eighth-tones` or choose **Between Semitones** in Studio’s **Function Lab** to hear and print a flute and viola study. [Study source](../examples/eighth-tones.carmen)

![Flute and viola notation with plus and minus 25-cent labels printed next to the affected accidentals.](figures/eighth-tone-score.webp)

*Between Semitones. The signed labels show how far each pitch lies from its written accidental.*

LilyPond engraves other cent offsets beside the nearest semitone accidental. MusicXML carries the offsets as decimal alterations, and the receiving editor determines their display. For independent bends, use `carmen --export midi` or Studio’s MIDI export. Carmen allocates separate pitch-bend channels for distinct offsets within a part and reports when the MIDI channel budget is insufficient. LilyPond shares a pitch bend across notes on the same channel, so Carmen’s `.ly` files with signed cent labels generate engraving output only. Twelve-tone pitch-class analysis and the two-voice counterpoint solver use the twelve-tone grid.

Use `ratio_cents(numerator, denominator)` to express a tuning ratio as a cent interval and reuse a list of offsets with `scale_pitch(root, degree, offsets, period=1200)`. Start the list with zero and keep offsets in increasing order below the period. Degree zero is the root. Negative degrees and degrees beyond the list repeat by the period. The result rounds to the nearest cent.

One cent is a hundredth of an equal-tempered semitone. A frequency
ratio `r` spans `1200 × log₂(r)` cents. A 5:4 major third is about
386 cents, so it sounds about 14 cents below the equal-tempered third.
Play both thirds over the same root and listen for how the beating changes.
[Huygens-Fokker, Scales and Temperaments](https://www.huygens-fokker.org/microtonality/scales.html)

```carmen
let just_scale = [0, ratio_cents(9, 8), ratio_cents(5, 4), ratio_cents(3, 2), ratio_cents(5, 3)];
1/8 (for (degree in range(-2, 8)) { scale_pitch(c4, degree, just_scale); });
```

```carmen export
score "Two thirds" {
    @tempo 60;
    @time_signature 2/4;
    timeline {
        part "Equal temperament" { 1/2 (c4, e4) p; 1/2 ~; };
        part "Five to four" { 1/2 ~; 1/2 (c4, tune(e4, -14)) p; };
    };
};
```

### Scala scales and reference frequencies

Convert a [Scala scale](https://www.huygens-fokker.org/scala/scl_format.html) to Carmen source with `carmen --import-scala 19-edo.scl > Tuning.carmen`. The exported `scala_steps` list keeps the scale’s written order and final period. Include it in a score and call `tuning_pitch(reference_hz, degree, scala_steps)`. Degree zero is the reference frequency. Positive and negative degrees repeat by the final period. Carmen rounds the final result to the nearest cent.

```carmen
let steps = [63.157894736842, 126.315789473684, 189.473684210526, 252.631578947368];
1/4 (for (degree in [-1, 0, 1, 2, 4]) { tuning_pitch(432, degree, steps); });
```

Assign a separate scale or reference to each part by constructing its pitches from those values. In [Nineteen Steps](../examples/scala-duet/Duet.carmen), the flute uses [19-EDO](../examples/scala-duet/19-edo.scl) with A at 432 Hz while the cello uses twelve-tone equal temperament with A at 440 Hz. The scale file supplies intervals. Carmen source supplies the pitch reference and degree sequence.

### Other constructs

Use pitch-class set analysis to compare harmonic colour across registers.

| Function | Result |
| --- | --- |
| `interval_class(class1, class2)` or `ic(class1, class2)` | The shortest interval between two classes |
| `interval_class_content(set)`, `interval_class_vector(set)` or `ic_vector(set)` | Six counts of unordered pairs, from interval class 1 to 6 |
| `normal_form(set)` | The most compact ordering, shifted so its first class is 0 |
| `prime_form(set)` | A shared representative for a set and its transpositions and inversions |
| `set_class(set)` | The distinct transpositions and inversions of the set |

In textbook exercises, normal order usually retains the original pitch
classes. Carmen’s `normal_form` also transposes that arrangement to zero.
An interval-class vector tells you which intervals are present and how
often. Use prime form to test transposition and inversion equivalence.
[Open Music Theory, Set Class and Prime Form](https://human.libretexts.org/Bookshelves/Music/Music_Theory/Open_Music_Theory_2e_%28Gotham_et_al.%29/08%3A_20th-_and_21st-Century_Techniques/8.05%3A_Set_Class_and_Prime_Form)

```carmen
normal_form({5, 8, 9, 1}); // {0, 3, 4, 8}
prime_form({2, 5, 6}); // {0, 1, 4}
interval_class_vector({0, 4, 7}); // [0, 0, 1, 1, 1, 0]
```

## Usage

This section explains how to use the `carmen` command-line tool to run scripts, export scores, and debug your code.

Run `carmen --version` to check which CLI build is active. In Studio, open **Carmen Studio → About Carmen Studio** to see the bundled engine version. [Studio User Guide](studio_guide.md)

### Editor integration

Start the language server with `carmen --lsp`. It communicates over standard input and output and provides name completion, built-in hover help, and syntax and include diagnostics. **Go to Definition** and **Find References** distinguish local bindings from outer names. The editor integrations provide syntax highlighting. Open project includes in the same editor session to use their unsaved contents.

Install the [VS Code extension](../editors/vscode/README.md) or the [Neovim runtime files](../editors/neovim/README.md). Point your editor at the `carmen` executable if it is outside your `PATH`. Hover over a built-in such as `range` to find its arguments and purpose. The CLI's `--functions` command searches the same catalog. The VS Code extension also bundles a TextMate grammar and commands for **Export Bitwig / DAWproject**, **Export Microtonal MPE MIDI**, and **Copy MCP Server Configuration**.

Run **Carmen: Try Expression in Project** in VS Code or `:CarmenEvaluate` in Neovim with the project entry open. The trial can use bindings defined in open, unsaved includes. It displays the result while leaving the score file available for editing. From a shell, `carmen --eval score.carmen 'my_motif |> transpose(7)'` evaluates against the saved entry and its dependencies.

For a musical expression, choose **Carmen: Audition Expression in Project** in VS Code or use `:CarmenAudition` in Neovim. In a shell, `carmen --audition score.carmen 'my_motif |> transpose(7)' preview.wav` writes the audible result. Longer previews use the first 12 seconds.

### LLM integration

Connect a compatible AI client to Carmen’s local MCP server.
Choose its standard input and output transport, set the command to the path to
your `carmen` executable, and pass `--mcp` as the only argument. Studio includes
the executable at `Contents/MacOS/carmen` inside its app bundle.

- `find_functions` searches Carmen’s function names, signatures, and descriptions.
- `check_score` evaluates a draft or project path. It reports written length
  (`wholeNotes`), initial playback tempo (`tempo`, in quarter notes per minute)
  and playback time (`seconds`), including tempo changes, ramps, fermatas and repeats.
- `compare_scores` reports written changes by bar and voice. Supply a movement
  name when comparing multi-movement scores.
- `try_passage` returns revised source and compares bars in the selected
  movement. Pass a one-based `movement` number (default `1`).

Give the tools standalone source text. They evaluate in memory and return
results to your AI client. To try a revision, provide the original Countercurrent
source and ask your client to change only the flute rhythm in bars 5–6, preserve
the pitches and exact cello part, then validate and compare the result.

In Studio, open **File → Open Example → Countercurrent Comparison**. Choose
**Takes → Edit Original as Draft**, paste the proposed standalone source into
the editor, and choose **Run Score**. Select **Draft** to hear the proposal or
**A** and **B** to hear the saved takes. The selected bars stay available for
comparison. [Studio guide](studio_guide.md#saved-takes-and-comparisons)

### Running Scripts

Run `carmen --help` for the available options. Save a built-in study
before editing its rules. In Studio, **Help → Function Lab…** opens editable
examples with playback, a piano roll and notation.

To execute a Carmen script file, pass the filename as an argument to the `carmen` command:

```bash
carmen --try counterpoint > counterpoint.carmen
carmen counterpoint.carmen
carmen --export wav counterpoint.carmen counterpoint.wav
```

Running a file prints its final value. Compact score and part summaries show
written duration in whole notes. Export commands expect the final value
to be a score. A file that ends in a list of pitches or a phrase can be
useful for inspection or audition, then wrapped in a `score` for export.

#### Projects with shared source

Use a top-level `include` statement on its own line to share material across
score files. The included definitions are visible from that point in the score.

```carmen project
include "material/theme.carmen";

score "Variations" {
    timeline { part "Violin" { theme; }; };
};
```

In `material/theme.carmen`, define `let theme = 1/4 c4;`, then run or
export the entry file as usual. Each path is relative to the file that includes
it. Keep the files under the entry file's directory, and move the entire folder
together. Includes require a file-backed entry and report errors against the
original included filename and line.

The [150-bar Return example](../tests/fixtures/return-project/Return.carmen) keeps
the form in its entry file. It includes a section file that in turn includes
the phrase definitions. Run `carmen tests/fixtures/return-project/Return.carmen`
from the repository to try it.

Carmen Studio's **Project Files** sidebar can display those links in include
order or show the physical folders. **Run Score** reads unsaved edits in
included files, and **Save** writes them to the project.

### REPL

Run `carmen` with no arguments to enter the interactive shell. It preserves
bindings between prompts. Enter a complete expression on one line and omit
its final `;` to display the result. Add `;` to evaluate quietly.

```text
let idea = 1/4 [c4, eb4, g4];
idea |> transpose(7)
\inspect idea
\view idea
```

Press **Tab** after typing part of a function or variable name. Press **Tab**
again to list ambiguous matches and see function signatures. **↑** and **↓**
browse older lines. The REPL writes command history to `carmen_history.txt`
in the directory where you started it.

| REPL command | What it does |
| --- | --- |
| `\functions [query]` | Search the built-in catalog |
| `\inspect name` | Show a binding’s contents and structure |
| `\view name` | Draw a terminal piano roll for a supported musical binding |
| `\help`, `\clear`, `\quit` | Get help, clear the screen or exit |

### Inspect a composition graph

Run `carmen --graph score.carmen` to print the entry's top-level nodes,
connections, and editable source ranges as JSON. Ranges use zero-based
UTF-16 offsets with an exclusive end. Connections follow references to
earlier bindings in the same file. When a node has one unambiguous built-in
seed argument written as an integer literal, `seed.value` gives the number
and `seed.range` covers just that literal. [Composition Graph in Studio](studio_guide.md#composition-graph)
lets you edit these expressions and audition a node from the same source.

Append `dot` to get a diagram source for Graphviz. Use `--graph-edit` to
replace the expression of one uniquely named `let` binding. The command
prints the revised Carmen source, which you can save beside the original
and compare before adopting the change. Keep the revision in the same
folder so any relative includes resolve.

```sh
carmen --graph Countercurrent.carmen dot > Countercurrent.dot
dot -Tsvg Countercurrent.dot -o Countercurrent.svg
carmen --graph-edit Countercurrent.carmen answer \
  'theme |> with_rhythm([3/8, 1/8, 3/8, 1/8])' > Revised.carmen
carmen --compare-bars Countercurrent.carmen Revised.carmen
```

### Analysing a recording

Select a window in a mono or stereo PCM or floating-point WAV. Specify a
nonnegative start, a window from 0.1 to 4 seconds, and 1–12 peaks. The
window must fit in the file. Carmen estimates frequencies and levels and
prints a standalone score with a chord you can audition or reuse.
By default it rounds pitches to the nearest cent. Append `eighth-tone`
or `quarter-tone` for a 25-cent or 50-cent engraving grid. The measured
frequencies and levels retain their original estimates.

```sh
carmen --spectrum bell.wav 0.25 0.5 6 eighth-tone > partials.carmen
carmen --export musicxml partials.carmen partials.musicxml
```

In **Function Lab**, select **Audio spectrum** to choose the WAV and see its detected peaks alongside the source. The analysis filters weak peaks and separates nearby peaks by the resolution of the window. Use a longer window when separating closely spaced partials.

For a bell or struck metal, try one window near the attack and another in
the decay. A short window localizes a transient in time. A longer window
separates closer steady peaks but can mix material across the attack and
decay. Peak levels are relative to digital full scale (dBFS). Partials can
fall between integer multiples of a fundamental. Treat the transcription
as measured material for orchestration and compare it with the source
recording.
[Julius O. Smith III, Additive Synthesis Analysis](https://www.dsprelated.com/freebooks/sasp/Additive_Synthesis_Analysis.html)

Run successive windows with `carmen --spectrum-sequence bell.wav 0 0.2 0.25 16 6 eighth-tone`.
The arguments after the file are the start, window length, step between
windows, frame count and maximum peaks per frame. Use a step of 0.025–4
seconds and 1–128 frames. A step shorter than the window makes the
successive windows overlap. The example needs at least 3.95 seconds of
audio because its final window starts at 3.75 seconds and lasts 0.2 seconds.

The output stores each frame’s time and its `[track ID, Hz, dBFS]` records.
A track continues when a nearby peak persists in the next frame. Chords
follow the selected pitch grid, dynamics follow peak level, and empty
frames become rests. The generated tempo approximates the frame spacing
as eighth-note durations. Use **Frames** in Studio’s Audio Spectrum to
plot the tracks and hear the original range beside the derived score.

### Compose from partial tracks

Pass `data` to export the measured frames without a score. Include the file in a composition and use `spectral_voice(frames, track, duration, cents=25)` to turn one track into a timed phrase. The duration is the written time for each frame. The track’s level sets its dynamics, and frames without that track become rests. Use 1, 25, or 50 for the cent grid. Transform the phrase with the usual pitch, rhythm, and dynamics functions.

```carmen
let frames = [[0, []], [0.1, [[1, 460.1, -13]]], [0.2, [[1, 461.0, -20]]]];
let voice = spectral_voice(frames, 1, 1/8);
voice |> with_rhythm([1/8, 1/16, 3/16]);
```

[A Resonant Trio](../examples/spectral-trio/Trio.carmen) assigns three tracks from the [metal strike recording](https://www.carmen-lang.org/demos/spectral-chord/metal-strike.wav) to flute, clarinet and cello. Save the recording beside `Trio.carmen`, then run these commands in that folder. The clarinet alone changes its rhythm across the two takes.

```sh
carmen --spectrum-sequence metal-strike.wav 0 0.1 0.1 16 3 data > Partials.carmen
carmen --export midi Trio.carmen Even.mid
carmen --set staggered=1 --export midi Trio.carmen Staggered.mid
```

![Measured peak levels at 16 window starts. The 236 Hz cello track falls from about −9 to −24 dBFS, the 583 Hz clarinet track from −14 to −39, and the 863 Hz flute track from −17 to −54.](figures/partial-decays.webp)

*Each dot marks a measured window. The trio assigns the fastest-decaying partial to the flute, so its derived phrase falls in level fastest.*

### Fit a spectrum to an ensemble

Use `spectral_voice(frames, track, duration, range=(low, high))` to fold
a partial into a player's register by octaves. With `pitches=[...]`,
Carmen selects the nearest supplied pitch within that range instead.
Use an EDO or Scala-derived list for a tuned result. The optional
`min_db` turns quieter frames into rests.

`arrange_spectrum(score, frames, first_bar, last_bar, assignments,
movement_number=1)` fits a group of tracks to existing voices over the
same written bars. An assignment is `[player, track, (low, high)]` or
`[player, track, (low, high), pitches]`. Give one assignment per player.
The exact written duration is divided by the number of frames. Other
players and bars keep their material.

```carmen export
let reading = score "An orchestration study" {
    timeline {
        part "Viola" { 1/1 g4; };
        part "Cello" { 1/1 c3; };
    };
};
let frames = [[0, [[1, 440, -10]]], [1, [[1, 480, -18]]]];
arrange_spectrum(reading, frames, 1, 1,
    [["Viola", 1, (g4, c5), [tune(a4, 17), b4]]]);
```

Use Function Lab's [Arrange in Project](studio_guide.md#arrange-spectral-tracks)
to preview measured tracks against the existing ensemble. Keep the
settings and measured frames in the project to regenerate the score.

### Grace notes, hairpins, and repeats

`with_grace(note_or_chord, grace, slashed = false)` puts a written grace
note before a timed note or chord. Call it again for a second grace. Each
grace uses a single standard note value, with up to three dots. Playback
takes a short window from the start of the main note without moving the
next written onset.

```carmen export
score "Gesture" {
    @time_signature 4/4;
    timeline {
        @repeat (0, 1, 3);
        part "Flute" {
            @hairpin (0, 1, "crescendo");
            with_grace(1/4 c4 p, 1/8 d4, slashed = true);
            1/4 [e4, f, g];
            1/1 c5 f;
        };
    };
};
```

The [Gesture Study](../tests/fixtures/workspace/gesture-study.carmen) repeats the first
bar three times. The grace precedes the C on each pass and the attacks
grow louder. `@hairpin (start, end, kind)` takes whole-note offsets and
`"crescendo"` or `"diminuendo"`. Put it in a part to shape every staff
or in a staff to shape that staff alone. Both offsets are measured from
the declaration. A hairpin raises or lowers the level by up to 24 velocity
units over the span. It shapes attacks and the gain of held notes in audio.
Mark the next dynamic explicitly to set the level beyond it.

To swell only the upper line, apply `hairpin` **inside** the tuple. In the
second bar the hairpin wraps the tuple, so both voices diminish.

```carmen export
let upper = 1/4 [d5, f, a, g] p;
let lower = 1/2 [d3, a] mp;
score { timeline {
    part "Keys" { staff 1 {
        (upper |> hairpin("crescendo"), lower);
        (upper, lower) |> hairpin("diminuendo");
    }; };
}; };
```

Overlapping hairpins on one staff are an error, even on different voices.
Use separate staves for simultaneous independent swells. In a multi-staff
part, put the scoped phrase inside its staff. An `ottava` must cover the
whole tuple, not just one voice.

On `fp` or `sfp`, the attack drops to 45% gain over the first quarter of
the sounding note. A simultaneous hairpin multiplies that contour rather
than replacing it. The next unmarked note returns to `p`.

#### Named arrival dynamics

Use `crescendo` or `diminuendo` when the phrase has a specific destination.
Here the first four attacks are 48, 56, 64 and 72. The next D arrives at
`mf` (80). The held chord then fades to `pp` (32).

```carmen export
let line = 1/4 [d4, f, a, g];
score { timeline { part "Reed" {
    line |> crescendo("p", "mf");
    1/1 d5;
    (1/1 (d4, f, a)) |> diminuendo("mf", "pp");
    1/1 d4;
}; }; };
```

The level changes linearly in written time, including rests and ties.
The ending level carries to the next unmarked attack in the same voice.
An explicit following dynamic wins. MusicXML and LilyPond show the wedge
and both markings, even when no note follows the arrival.
On MusicXML reimport, Carmen distinguishes a named `crescendo` or `diminuendo`
from a relative `hairpin` when each wedge endpoint shares a `<direction>` with
its dynamic; editors that split those directions can lose that distinction.
Use WAV to retain the continuous change on a held note.

Choose two sustained markings from `"pppp"` to `"ffff"` in the indicated
direction. Keep the entire tie inside the phrase. A matching opening mark
is fine; remove inner dynamics, `fp`, `sfp` and velocity-changing
articulations, or use the relative `hairpin` instead. Address one voice
inside a tuple. For a passage trial, select the whole gesture, including
its first attack.

In [Tide Lines](../examples/tide-lines.carmen), listen for Glass reaching
`mf` on the first beat of bar 2 (D5). Set `stronger=1` to arrive at `f`
instead. The filter sweep and all 16 cello attacks stay the same.
At **Ebb** (bar 3, 5 seconds in), the tied chord starts at that crest.
On beat 3 the tempo drops from 96 to 72 without a new attack. The fade
is halfway through in written time, so its second half takes longer.
Both takes arrive at `pp` on the D4 in bar 4.

```sh
carmen --export wav examples/tide-lines.carmen quiet.wav
carmen --set stronger=1 --export wav examples/tide-lines.carmen strong.wav
```

#### Written repeats

Put `@repeat (start, end, plays)` in a timeline or movement. Its offsets
must land on written barlines. The last argument is the total number of
plays, from 2 to 8. Plain repeat sections can follow each other.
Full-file Carmen MIDI and WAV exports play the repeats. Bar navigation,
Studio auditions, cue sheets, range exports, and Studio movement
deliveries use the written form.
LilyPond and MusicXML show the repeat signs.

Use `@volta (first_ending_start, second_ending_start, second_ending_end)`
for adjacent first and second endings. Set a two-pass `@repeat` that ends
where the second ending begins. On the last pass, Carmen plays the shared
material, skips the first ending, and plays the second. Apply both
declarations at the start of the timeline or movement.

![Cello staff with a crescendo on the opening C, a pizzicato first ending, and a bowed second ending.](figures/alternate-endings-score.webp)

*Two Endings. On the repeat, the opening bar leads directly to the ending marked 2.*

Mark a note or chord with `pizzicato` to switch the written voice to
plucked strings and `arco` to return to the bowed sound. These marks
persist until switched. LilyPond and MusicXML carry the indication.
Studio's built-in renderer changes its instrument at the marked attack.
Carmen's MIDI output switches to General MIDI pizzicato and restores the
written program on return. Use separate parts for simultaneous
independent techniques. SoundFont audition uses the chosen preset.

Open [Two Endings](../tests/fixtures/workspace/ensemble-expression.carmen) for a held
cello crescendo, a first ending played pizzicato, and a bowed second
ending. Export its PDF, MusicXML, MIDI and WAV to hear and see the
difference between the two passes.

### Importing MusicXML

```sh
carmen --import-musicxml ensemble.musicxml > ensemble.carmen
```

Import a UTF-8 partwise `.musicxml` or `.xml` file, or a compressed `.mxl` archive, to create editable Carmen
source. The importer retains written pitches, chords, rests, independent
voices, basic clefs and keys, regular meters, opening pickups, playback tempos,
constant part transposition and a single General MIDI program per part. Numeric
metronome marks supply the tempo when playback tempo is absent. Named dynamics
at a unique compatible event onset keep their scope. Carmen imports
`<senza-misura/>` as free meter, not a pickup, and retains supported explicit
barlines. It reports composite meters it can combine and rejects unsupported
ones. Tempo and meter changes use timeline offsets so matching tied notes
and chords can rejoin across a change. Import messages report partial or interrupted ties and other
unsupported notation. The importer retains pitched grace notes before a
note or chord, hairpins, pizzicato and arco, plain repeats, and paired
first and second endings. Other repeat patterns and complex jumps are
reported for review in the written form. Compare the
import messages and the engraved score against the source before delivery.

Carmen exports a tempo ramp as a label and dashed line with a hidden
`carmen:tempo-ramp` marker in a MusicXML `other-direction` element. Carmen
uses the marker and the end of the line to restore the curve. Other editors
may play only the tempo marks or discard the marker. Without it, Carmen
does not infer a ramp from text and dashes alone.

### Importing MIDI

```sh
carmen --import-midi sketch.mid > sketch.carmen
carmen --import-midi --grid 16 sketch.mid > sketch-sixteenths.carmen
```

Import a Type 0 or Type 1 Standard MIDI File with ticks per beat. Each sounding track and channel becomes an editable part. Import keeps note attacks, key releases, attack velocities, sustain and other MIDI controllers, bends, program changes, tempo and meter. Carmen infers chords and voices from overlapping notes. The first command keeps the original tick positions as exact fractions. `--grid 16` rounds attacks and releases to sixteenths and gives every note at least one grid step. Use `--grid 12` for eighth-note triplets or another number from 1 to 128 for that many steps per whole note. Controller, bend and program timings keep their original positions.

In Studio, choose **File → Import MIDI…** and pick **Original Timing** or a grid. Review the result in piano roll or notation and save the draft as `.carmen`. For engraving, choose a grid that matches the shortest notes you want to write. Hear the channel automation through Studio’s MIDI output or export to your DAW. Use MusicXML to bring in already engraved notation.

#### Edit MIDI expression

Edit `@midi_event` declarations at the start of a part. Each has a part-relative offset in whole notes, then a message. Use `"cc"` with a controller and value from 0 to 127, `"bend"` with a signed MIDI bend from −8192 to +8191, or `"program"` with a General MIDI program from 1 to 128. For example, `@midi_event (1/8, "cc", 11, 96);` sets expression at an eighth-note offset. Sustain works through CC 64 and written note durations still follow the key releases. [Pedal and Bend](../tests/fixtures/workspace/expressive-midi.carmen)

Attack velocity sets how a note starts. CC 11 controls expression on a
MIDI channel, not a Spectra parameter. To shape one voice independently,
use a hairpin and [check what survives export](#export-warnings).

Carmen applies channel messages before simultaneous note events on export. For standard MIDI, keep channel-wide pitch automation and independently tuned notes in separate parts. The importer reports pressure, system-exclusive messages and channel data it cannot associate unambiguously with a written part.

### Importing Audio (Draft)

```sh
carmen --import-audio take.wav > draft.carmen
carmen --import-audio --grid 16 --tempo 100 take.mp3 > draft.carmen
```

Draft an editable grand-staff piano score from a polyphonic audio recording. The 88-key Constant-Q detector analyzes the recording on the CPU at roughly 35 ms intervals before quantizing the notes to your grid. WAV files work on all desktop platforms; on macOS, MP3, M4A, AAC, AIFF, and FLAC are decoded via `afconvert`. In Studio, choose **File → Import Audio…**. Always review the draft for pitches, pedaling, and voicing.

### Auditioning with SoundFonts

Store a SoundFont 2 bank (`.sf2`) beside the Carmen file or in a folder inside
the project. Assign its sampled sound to a part with a top-level declaration.
Carmen applies these declarations to the result of the file, including scores
assembled with functions and includes.

```carmen
@soundfont (1, "Cello", "SoundFonts/Chamber.sf2", 0, 43);
score "Prelude" {
    timeline { part "Cello" { 1/4 c3; 1/4 g3; }; };
};
```

The arguments are the one-based movement number, the part’s `@player` ID or
name, the path relative to the entry file, the bank number (0–255), and the
one-based program (1–128). Set a unique `@player` ID when several parts have
the same name. Use `@soundfont (1, "Cello", "");` to return to built-in
synthesis. The last assignment for a player in a movement wins.

Studio and `carmen --export wav` use these presets and retain per-note cent
offsets. An assigned preset stays in effect for that player through the
movement. MIDI output still uses `@midi_program` and `@midi_event`, and the
printed instrument name follows `@instrument`. Editor expression previews
do not load SoundFonts. Keep the `.sf2` files with the score
when moving or sharing a project. Missing banks and programs report an error
when Carmen prepares the audio.

### Exporting Scores

Carmen can export your compositions to various formats. The `--export` flag is used for this purpose.

Use a separate output path for exports, clips, inspection and audition.
Carmen checks the destination against the entry and included files before writing.
Existing unrelated outputs can still be replaced.

MPE reserves channel 1 for the zone and channels 2–16 for sounding notes,
including notes held by sustain. If more than 15 notes overlap, reduce the
overlap or export separate groups of parts. A player can reuse a channel it
releases on the same tick. If a new attack must use a channel another player
releases on that tick, Carmen combines their tracks (for example, `A / B`).
MIDI files do not guarantee the order of simultaneous events across tracks.
One track keeps the release before the attack without shifting either note.

MPE sends a part’s controllers, programs and bends to its active member
channels. CC 64 takes effect before a simultaneous key release. CC 121 resets
the wheel and sustain but retains volume, pan, bank and parameter values.
Data entry applies to the selected registered or non-registered parameter
(RPN or NRPN). RPN 0 sets the source wheel range (default ±2 semitones).
Carmen combines that bend with each note’s tuning and sends the result at
the member’s fixed ±48-semitone range. Check your receiver’s support for
member-channel programs and device-specific controllers.

```bash
carmen --export <format> <input_file> [output_file]
```

| Format | What you get |
| --- | --- |
| `text` | A readable summary of the evaluated score |
| `lilypond` or `ly` | Engraving source for print or PDF |
| `midi` or `mid` | Standard MIDI with named part tracks and the shared clock |
| `midi-mpe` or `mpe` | Microtonal MPE MIDI with per-note pitch bend |
| `dawproject` or `bitwig` | Open DAWproject archive for Bitwig Studio with tracks, microtonal pitch, expression, tempo/meter, and markers |
| `musicxml` or `xml` | Editable MusicXML 4.0 notation for one movement |
| `wav` | Stereo 44.1 kHz Float32 audio using the score’s audition instruments |
| `cue-sheet` | CSV with cue starts, rehearsal marks, musical positions and picture timecode |
| `rhythm-analysis` | CSV of exact written [attacks](#comparing-written-bars-and-exporting-exact-attacks) |
| `texture-analysis` | CSV of [register and density](#analysing-register-and-texture) by section |

Pass the entry file as the input. When you omit the output path, the file
data goes to standard output. Give binary exports such as MIDI and WAV
an output path when working in a terminal.

**Examples:**

```bash
# Export a score to text format and print to the console
carmen --export text my_score.carmen

# Export a score to a LilyPond file
carmen --export lilypond my_score.carmen my_score.ly

# Export named part tracks and the shared clock
carmen --export midi my_score.carmen my_score.mid

# Export a Bitwig Studio / DAWproject archive
carmen --export dawproject my_score.carmen my_score.dawproject

# Export written pitches, voices, staves, and rhythms for a notation editor
carmen --export musicxml my_score.carmen my_score.musicxml

# Deliver one movement from a multi-movement score
carmen --export musicxml --movement 2 my_score.carmen movement-2.musicxml
carmen --export midi --movement 2 my_score.carmen movement-2.mid
carmen --export cue-sheet --movement 2 my_score.carmen movement-2.cues.csv
```

The cue sheet keeps the movement number and score-wide position when you
filter by movement. Bar and beat are one-based and use the movement's
evaluated meter. The beat and both whole-note offsets are exact fractions.
Elapsed seconds use the MIDI tempo clock. With a picture cue, each row also
contains its cue ID, revision, frame rate, absolute non-drop frame index and
timecode. A mark inside a frame uses its containing frame.

LilyPond scores and extracted parts end each movement with a thin–thick
barline at the shared end of the music. Unmetered scores keep the final
barline and omit automatic interior barlines.

MIDI uses 20,160 ticks per quarter note and rounds to the nearest tick.
Whole-score exports assign a recurring player one named track across movements.
MIDI has 16 channels. Carmen reserves channel 10 from automatic assignment,
and you can assign it explicitly with `@channel 10;`. Overlapping notes of
the same sounding pitch on one channel require separate parts and channels.
Export reports unsupported meters and conflicting channel assignments.

MusicXML preserves written spelling, chords, rests, clefs, standard key signatures, meter and tempo changes, parallel voices, tuplets, grace notes, hairpins, repeat signs, and ties created when a note crosses a barline. The exporter reports unsupported custom key signatures and rhythms outside its exact timing grid. MusicXML exports one movement per file. With `--movement N`, movements are numbered from 1 in score order, including a standalone timeline if it comes before the named movements. MusicXML and MIDI movement exports start at local time zero and retain inherited score settings. Cue sheets retain their position in the complete score. LilyPond can engrave the complete score in one file.

#### Export warnings

`Export warning:` means the file was written, but some expression did not
travel with it. The CLI reports omissions for the selected music on standard
error, separate from the file or piped output.

- MIDI, MPE and MIDI clips keep attack velocities but omit continuous
  held-note gain. Carmen does not turn those curves into CC 11.
- DAWproject carries per-note gain and automation for CC 1, 11 and 64.
  Other controllers trigger a warning.
- MIDI, MPE and DAWproject omit local Spectra automation. MusicXML and
  LilyPond can [show the gestures](#timbre-notation) and warn about local
  gestures left out of the notation. Printed cues do not recreate the
  sound. Send a WAV for listening and keep the `.carmen` source for editing.

Try exporting each player in [Tide Lines](../examples/tide-lines.carmen).
Only Glass warns about the held-note gain and the local cutoff sweep.

```sh
carmen --export midi --part 1 examples/tide-lines.carmen Glass.mid
carmen --export midi --part 2 examples/tide-lines.carmen Cello.mid
```

### WAV export: tails and headroom

By default, a WAV ends at the performed score length and keeps the original
mix gain. Put WAV options before the input file, alongside `--movement` or
`--part` when needed.

```sh
carmen --export wav --meter examples/spectra-modular.carmen Check.wav
carmen --export wav --ring-out-ms 1000 --safe-peak examples/spectra-modular.carmen Mix.wav
carmen --export wav --part 1 --gain-db -6 examples/countercurrent.carmen Flute.wav
```

- `--ring-out-ms N` adds 1–1500 whole milliseconds for echoes and releases,
  rounded to the nearest frame. It does not extend the written notes.
- `--meter` reports the mix sample peak and number of over-range channel
  samples before gain, the applied gain and the file sample peak on stderr.
  It leaves the WAV unchanged, including when piping binary output.
- `--safe-peak` measures the entire export, including its tail, then turns
  down both channels together if needed to keep sample peaks at or below
  −1 dBFS. It never boosts quiet music. This is not a true-peak measurement.
- Instead, `--gain-db D` applies a fixed −96 to 0 dB before the final mix
  clamp. Use the same gain and tail duration on every stem to preserve
  balance and alignment. Both gain options also print the meter.

### Programmable synthesis

Shape a part’s sound without changing its notes. The original `@harmonics`
and six-field `@synth` still work separately or together at the start of a part.
Here the second harmonic grows stronger as the note sounds.

```carmen export
score "Changing colour" {
    timeline {
        part "Resonance" {
            @harmonics [1, 0.1, 0];
            @synth (12, 100, 0.85, 140, [0.2, 1, 0.3], 420);
            1/1 a4 mp;
        };
    };
};
```

The settings are `(attack_ms, decay_ms, sustain, release_ms, target, lowpass_hz)`.
Attack, decay and release take 0–4000 ms each. Sustain is a level from 0 to 1.
Release fades **within** the sounding note; it adds no extra time. Set the
low-pass cutoff to 20–22050 Hz to soften upper harmonics, or `0` to bypass it.

Give 1–16 starting amplitudes from 0 to 1, at least one positive, beginning
with the fundamental, then twice its frequency, three times, and so on.
The target takes up to 16 levels in the same order. By default each note
blends from start to target over its sounding duration. Use `[]` for a
fixed spectrum. Compare the two takes of [Harmonic Envelope](../examples/harmonic-envelope.carmen):

```sh
carmen --export wav examples/harmonic-envelope.carmen Dry.wav
carmen --set filtered=1 --export wav examples/harmonic-envelope.carmen Filtered.wav
```

#### Reusable Spectra patches

Use `@synth ("spectra", harmonics, settings, routes, lanes);` to keep the
whole instrument in one value. Write it inline, name it with `let` or
return it from a function. Use just one `@synth` at the start of the part
and omit `@harmonics`: the patch supplies its own starting levels. The
settings are the same six fields as above. Use `[]` for no routes or no lanes.
Combining the explicit `@harmonics` and `@synth` values above into one
patch with both lists empty preserves the audio sample for sample.

```carmen export
let glass = (
    "spectra", [1, 0.3], (8, 120, 0.65, 40, [0.4, 1], 3200),
    [("lfo", "morph", 0.2, 4)],
    [("cutoff", [(0, 400), (1/2, 6000), (1, 400)])]
);
score {
    timeline {
        part "Glass" { @synth glass; 1/2 a4; 1/2 c5; };
    };
};
```

On C the 4 Hz oscillation starts again, but the filter sweep continues
from its peak at 6000 Hz back down to 400 Hz.

- **Routes** are `(source, destination, depth, rate_hz)` connections, one
  per pair, not arbitrary audio wiring. Use `"lfo"` (a sine wave restarting
  on each note, 0.1–20 Hz), `"envelope"` or `"velocity"` (both 0–1, rate `0`).
  Depth is −1 to 1. A cutoff route shifts up to four octaves and needs an
  active filter or cutoff lane. Positive envelope or velocity depth on gain
  opens toward the base level; negative depth reduces it as the source rises.
- **Lanes** are `(destination, [(time, value), ...])`, one per destination.
  Give 1–1024 strictly increasing, nonnegative positions in **whole notes
  from score start**, even in free meter. Use integers like `0` or durations
  like `3/4`. Quote fractions longer than four whole notes or with denominators
  over 128, such as `"17/3"` or `"1/960"`. Values interpolate linearly in
  written time and hold at either end. Tempo changes affect elapsed seconds,
  repeats replay the curve and seeking resumes it at the written position.
  An extracted movement or player still follows the lane at its original
  positions in the full score.

Matrix routes and lanes can target `"morph"` (0 = start, 1 = target;
requires a nonempty target), `"gain"` (0–1, default 1) or `"cutoff"`
(20–22050 Hz). A lane replaces the base value, then the note’s routes add
their changes. The result stays within the destination’s range.

In [Reflected Light](../examples/spectra.carmen), two players share `glass`
and its cutoff sweep. Listen for the second entrance a quarter note into
the sweep, or [edit the sound in Studio](studio_guide.md#shape-a-sound-with-spectra).

```sh
carmen --export wav examples/spectra.carmen Reflected-Light.wav
```

Studio Audio and CLI WAV export use the same synthesis engine for `@harmonics`
or `@synth`. It bypasses Studio’s default SoundFont, but an explicit
`@soundfont` wins. A hosted Audio Unit takes over that part in Studio. MIDI
uses the receiver’s instrument; neither MIDI nor notation carries the patch.
CLI `--audition` previews Spectra in mono for up to 12 seconds; use
`--export wav` for the full stereo score.

#### Shape one player or phrase

Share the instrument and write each player’s gestures beside the notes.
Here Beam’s filter closes over two bars. Echo opens its own filter for one
answer, then plays the same chord at the patch’s original 800 Hz cutoff.

```carmen export
let glass = spectra(harmonics = [1, 0.6, 0.3], cutoff = 800, notation = "technical");
let call = 1/4 [d4, f, a, g] mp;
let answer = [1/4 ~, 3/4 (d4, f, a) mp];
score "Opening the filter" {
    @tempo 96;
    @time_signature 4/4;
    timeline {
        part "Beam" {
            @synth glass;
            @automation ("cutoff", [(0, 4800), (2, 500)]);
            call; call;
        };
        part "Echo" {
            @synth glass;
            @offset 1/4;
            answer |> automate("cutoff", [(0, 120), (1, 1800)]);
            3/4 (d4, f, a) mp;
        };
    };
};
```

Choose where the clock starts. All positions are in whole notes.

- **Score:** a `lanes` entry in the patch follows score time for every player using it.
- **Part:** put `@automation` at the start of the part, before notes or
  staves. Zero is the part’s start **after** `@offset`. All its staves
  follow the curve.
- **Phrase:** `automate(phrase, parameter, points)` starts again each time
  the phrase occurs. Echo’s curve begins on beat 2, during its rest. The
  chord enters on beat 3, a quarter of the way through the sweep.
  Transposing preserves the curve. `with_rhythm` scales point times in
  proportion to the new phrase length, not to individual attacks.

Values interpolate linearly and hold at either end **within** the gesture.
At a phrase boundary the next gesture takes over or the patch setting
returns. Use `automate` in a single-staff part, on a whole tuple rather
than one simultaneous voice. For independent controls on different voices
or staves, split them into parts using the same patch.

Use `"gain"` or `"morph"` (0–1), `"cutoff"` (20–22050 Hz), or a connected
[modular](#spectra-modular) control such as `"tone.cutoff"` in its own
units or `"macro.light"` (0–1) by ID. Morph needs a target spectrum.
Normally it follows each note’s age, so there is no fixed value to restore
in gaps. Use a part lane or adjacent morph phrases covering the entire part.

For a given control, choose one patch lane, one part lane or non-overlapping
phrases. Use 1–1024 strictly increasing, nonnegative positions within each
nonempty span. A part allows 256 local gestures and 8192 points in total;
the score allows 1,000,000 local points. In this example, [timbre
notation](#timbre-notation) shows both sweeps above their respective
staves. Neither gesture adds MIDI controllers.

**Try it:** In [Independent Gestures](../examples/independent-gestures.carmen),
change `(3/4, 0.9)` to `(3/4, 0.25)` in `bloom`. Compare Echo’s two
answers, including the transposed return. Beam keeps its own sweep. Undo
that edit, then change `harmonics` in `glass` to `[1, 0.1]` to hear both
players change. To change just the first answer instead of editing the
shared `bloom` definition, [edit one occurrence in Studio](studio_guide.md#edit-one-answer).

```sh
carmen --export wav --part 1 examples/independent-gestures.carmen Beam.wav
carmen --export wav --part 2 examples/independent-gestures.carmen Echo.wav
```

#### Spectra Modular

Use `modules`, `connections` and optional `macros` in `spectra(...)` to
build a rack for each sounding note. In a tuple patch, supply the same
lists as a sixth field, `(modules, cables, macros)`. Omit the rack to
play the original sound. Here a slow oscillation moves the filter on
each note while one **Light** lane opens it across the chord.

```carmen export
let glow = (
    "spectra", [1, 0.6, 0.4, 0.3], (10, 80, 0.8, 90, [], 0), [],
    [("macro.light", [(0, 0.5), (1, 1)])],
    (
        [("body", "spectra", 20, 20, []),
         ("wave", "lfo", 20, 200, [("rate", 3)]),
         ("tone", "filter", 260, 20, [("cutoff", 600)]),
         ("main", "output", 500, 20, [])],
        [("send", "body.out", "tone.in", 1),
         ("pulse", "wave.out", "tone.cutoff", 0.01),
         ("hear", "tone.out", "main.in", 1)],
        [("light", "Light", 0.5, [("tone.cutoff", 0.2)])]
    )
);
score { timeline { part "Glow" { @synth glow; 1/1 (d3, a3, e4); }; }; };
```

- **Modules** use `(id, kind)` for defaults or `(id, kind, [(parameter, value), ...])`
  to change individual settings. You can also use `(id, kind, x, y, [(parameter, value), ...])`.
  Coordinates (0–8192) set the layout, not the signal order. Use up to 24
  modules, including at most two delays and exactly one `output` reachable
  from an audio source.
- **Cables** use `(id, "source.out", "destination.port", amount)`. Send
  audio to `.in`, mixer `.a` or `.b`, or oscillator `.fm` for audio-rate
  frequency modulation. `lfo`, `adsr` and `alternate` send control signals to
  parameter inputs such as `tone.cutoff`. Use up to 48 cables, one per
  input, with no cycles. One `.out` can feed several inputs.
- **Macros** use `(id, label, value, [("module.parameter", amount), ...])`.
  Use up to eight macros, each with up to eight distinct targets. Values
  run from 0 to 1; 0.5 leaves the targets unchanged. Use a nonblank label of up to
  48 printable characters without quotes, backslashes or `//`.

Quote IDs, kinds, ports, parameter names and labels. Give every module,
cable and macro a unique ID (1–48 ASCII letters, digits, `_` or `-`;
`macro` is reserved). Lanes can address a parameter like `"tone.cutoff"`
in its own units or a macro like `"macro.light"` by ID, not label.
The lane sets the base, then macros and control cables modify it within
range. Amounts run from −1 to 1: they scale audio or
set modulation depth as a fraction of the target’s range. An `adsr` cable
to `level` scales the level instead; depth 1 follows the full envelope.

| Module kind | Parameters and limits |
| --- | --- |
| `spectra`, `noise` | `level` 0–1. `spectra` uses the Panel harmonics, morph and cutoff. |
| `sine`, `saw`, `square`, `triangle`, `wavetable` | `pitch` −48…48 semitones from the played note, `detune` −100…100 cents, `level` 0–1. All accept `.fm`. `wavetable` adds `position` 0–1. |
| `granular` | Same pitch, detune, level and position; `size` 10–100 ms, `density` 2–60 grains/s, `spread` 0–100 cents. Grains use the built-in wavetables, not a recording. |
| `pluck` | Same pitch, detune and level; `decay` 0.1–8 seconds, `damping` 0–1. String frequency is limited to 12–8000 Hz. |
| `lfo`, `adsr` | Sine `rate` 0.1–30 Hz; envelope `attack`, `decay`, `release` 0–4000 ms, `sustain` 0–1. |
| `alternate` | `depth` (Contrast) 0–1, default 1. Sends `-depth`, then `+depth`, on successive attacks. |
| `mix`, `gain` | Mixer `balance` 0–1 (A to B); gain `level` 0–2×. |
| `filter` | Low-pass `cutoff` 20–20000 Hz, `resonance` 0–1. |
| `drive`, `drive4x` | Distortion `drive` 1–20×. `drive4x` must feed the output directly. |
| `delay` | `time` 1–500 ms, `feedback` 0–0.9. |
| `chorus`, `reverb` | Chorus `rate` 0.05–5 Hz, `depth` 0–10 ms; reverb `room` and `damping` 0–1. |
| `convolution` | `color` 0–1 blends two built-in impulse responses, wood to metal. |
| `output` | `level` 0–1, `pan` −1…1 (left to right; 0 preserves the player’s stereo position). |

Distortion, delay, chorus, reverb and convolution also take `mix` from
0 (dry) to 1 (wet). The Panel envelope and gain shape the whole rack.
Delay, chorus, reverb and convolution can ring out after note-off. A score
track allows up to 32 simultaneous notes and 64 slots including ringing
effects. If rendering or seeking exceeds the work limit, simplify the
effects or shorten held notes.

In [Lanterns](../examples/spectra-modular.carmen), follow the sine into
the saw’s FM input and the envelope into the filter. In
[Prism](../examples/spectra-prism.carmen), listen for the plucked string
giving way to grains an octave higher as the sound moves across the stereo
field. [Play and edit the rack in Studio](studio_guide.md#play-a-modular-instrument)
or render the saved patches and lanes directly. With the same notes,
settings and module IDs, even noise and grains repeat on each render.

```sh
carmen --export wav examples/spectra-modular.carmen Lanterns.wav
carmen --export wav examples/spectra-prism.carmen Prism.wav
```

##### Distortion on high notes

In [Ember](../examples/spectra-drive4x.carmen), listen to the high A6 one
second in, where the distortion is fully wet. In a copy, change only the
module kind `"drive4x"` to `"drive"` and compare. Leave the `drive`
parameter and the `heat.drive` and `heat.mix` lanes unchanged.

```sh
carmen --export wav examples/spectra-drive4x.carmen Ember.wav
```

`drive4x` oversamples the distortion to reduce aliasing. Put mixers and
effects before it: `heat.out` must connect directly to `main.in` on the
`output` module. Use `drive` if you need another effect after distortion.
Score playback and WAV export compensate for the four-frame delay. In
**Play Keyboard**, both dry and wet signals arrive four audio frames later
(about 0.09 ms at 44.1 kHz), in addition to device latency.

##### Alternate between two sounds

In [Two Hands](../examples/spectra-alternate.carmen), listen for a warm
low D under three higher notes: plucked A, warm F, plucked E. **Alternate**
counts distinct performed attacks separately for each part, across all
its voices and staves. Notes that start together take one turn, so both
notes of the D–F chord sound warm. Held notes keep their sign. Ties and
release tails don’t take another turn.

The patch connects `warm.out` to mixer input A and `string.out` to B.
With `blend.balance` at its default `0.5`, the module `("turn", "alternate")`
and cable `("switch", "turn.out", "blend.balance", 0.5)` move the balance
to `0` (A) on the first attack and `1` (B) on the next. Try `-0.5` as
the cable amount to start with the plucked string instead.

Automate **Contrast** with a lane or map a macro to `turn.depth`. It
changes the blend even on held notes. The lane in Two Hands reaches `0`
at `3/2`, so the last chord starts with equal amounts of both sounds,
then fades to the warm sound alone as Contrast returns to `1`.

```sh
carmen --export wav examples/spectra-alternate.carmen Two-Hands.wav
```

#### Timbre notation

To see a synth gesture above the staff, add `notation = "technical"` inside
`spectra(...)` and run the score. This works on existing patches too.
[Ember](../examples/spectra-drive4x.carmen) shows **Drive** at 8 × and
**Mix** at 100% on the high A6. In [Tide Lines](../examples/tide-lines.carmen),
read the 450–3600 Hz filter sweep above the staff and the crescendo below it.

Choose `"performance"` for contours with expressive words, `"technical"`
for written values and control mappings, or `"off"` (the default) for
notes alone. The setting changes neither audio nor MIDI. Only written
patch `lanes`, part `@automation` and phrase `automate` produce contours,
not static settings or per-note modulation. An explicit SoundFont
assignment suppresses the part’s Spectra cues.

```carmen export
let glass = spectra(
    harmonics = [1, 0.3],
    lanes = [("cutoff", [(0, 650), (3/4, 4200), (1, 1200)])],
    notation = ("performance", ("S1", "glass", "Bowed partials"), [
        ("cutoff", "Light", "wheel", [(0, "veiled"), (3/4, "clear")])
    ])
);
score { timeline { part "Glass" { @synth glass; 1/1 d4; }; }; };
```

- A mode alone follows all three kinds of automation. Each parameter gets
  one row, even if a macro moves several controls. For a selection in
  top-to-bottom order, use `(mode, ["macro.light", "echo.mix"])`.
  An empty list follows all lanes. Optionally put a registration
  `(code, name, description)` before the list. It identifies the sound;
  it doesn’t load or switch patches.
- Instead of a parameter ID, write `(id, label, role, words)`. An empty
  label uses the control name. `"auto"`, `"pedal"`, `"wheel"` and
  `"manual"` are printed cues, not MIDI assignments. Give short, single-line
  labels and words without quotes, backslashes or `//`. Append `"hidden"`
  as a fifth field to hide one row without deleting its words.
- Diamonds mark written points. A `(time, word)` uses whole notes from
  **score start** for a patch lane, **player entrance** after `@offset`
  for a part lane, or **each phrase start** for a phrase, including rests.
  A missing point leaves its word dormant. Without custom words, local
  contours can show directions such as *rising* and *falling*.
- In [Independent Gestures](../examples/independent-gestures.carmen), Beam’s
  **Colour** spans four bars. Each **Light** answer has its own segment.
  The word *bloom* at local `3/4` lands on bar 3 beat 1 and bar 4 beat 4.
  Move or reuse the phrase and its words follow. Halve its length with
  `with_rhythm` and *bloom* moves to `3/8` within it; keep `3/4` in the
  cue, the position **before** retiming.
- A line continues over a barline without adding an attack. A gap between
  phrases leaves the row blank: the sound returns to its patch setting
  without a drawn ramp. Dense takes show selected bends; playback keeps
  all the points.
- Parentheses give the state between points at a restart. In
  [Lanterns](../examples/spectra-lanterns.carmen), the tempo changes at
  bar 2 with **Light 60% falling** and **Echo 58% rising**. Light moves
  the filter and mixer; Echo controls the delay’s wet mix. Figures are
  written control values before per-note modulation, in the control’s
  units (for example Hz, ms or percent).

LilyPond and [Studio’s Instant view](studio_guide.md#print-a-timbre-gesture)
draw the contours. Other MusicXML readers get timed text directions,
not a playable synth patch or an editable automation lane.
If a recording exceeds the reader’s divisions grid, the text offset rounds
to the nearest tick; the graphical data keeps the written position.
Override the mode for a single export without editing the source.
An explicit lane selection and hidden rows still apply.

```sh
carmen --export ly examples/spectra-lanterns.carmen Lanterns.ly
carmen --export ly --timbre technical examples/independent-gestures.carmen Setup.ly
carmen --export xml --timbre performance examples/spectra-drive4x.carmen Ember.musicxml
carmen --export xml --part 1 --timbre off examples/spectra-lanterns.carmen Notes.musicxml
```

### Print layouts for scores and parts

Set `@page (paper, orientation, staff_size);` directly in a score for its LilyPond layout and PDFs. Paper can be `"a3"`, `"a4"`, `"b4"`, or `"letter"`. Orientation is `"portrait"` or `"landscape"`. The staff size is 10–40 points and can include a decimal. A declaration at the start of a part overrides all three settings for that player’s extracted part. Other parts inherit the score layout. A score without a declaration uses LilyPond’s defaults. The setting applies to engraving and leaves MIDI and MusicXML musical data unchanged.

```carmen
score "Reading Session" {
    @page ("a3", "landscape", 16);
    timeline {
        part "Flute" { 1/2 g4; };
        part "Cello" { @page ("letter", "portrait", 19.5); @clef "bass"; 1/2 c3; };
    };
};
```

For text, LilyPond, MIDI, MusicXML or WAV export, `--part N` selects a player by its one-based position in the movement. Supply `--movement M` when the score has multiple movements. The isolated part keeps the shared meter, tempo, rehearsal marks, and silence through the end of the movement. The [Reading Session example](../tests/fixtures/workspace/print-layout.carmen) has an A3 full score, an A4 flute part, and a Letter cello part.

```bash
carmen --export lilypond tests/fixtures/workspace/print-layout.carmen score.ly
carmen --export lilypond --part 2 tests/fixtures/workspace/print-layout.carmen cello.ly
```

### Heading fonts for scores and parts

Set `@heading_font "Space Grotesk";` directly in a score to use that font family for the score title and movement headings in LilyPond. Use `@heading_font "default";` to select LilyPond’s usual headings. Other text, music glyphs, and musical data keep their normal settings.

```carmen export
score "Fractures & returns" {
    @heading_font "Space Grotesk";
    movement "Étude II" {
        timeline {
            part "Flute" { 1/2 tune(d4, 25); };
            part "Cello" { @heading_font "default"; @clef "bass"; 1/2 d3; };
        };
    };
};
```

A declaration at the start of a part applies to the extracted part. The full score continues to use its score setting. The CLI uses LilyPond’s default headings when there is no declaration. Install the named font on any computer that engraves the exported LilyPond file. Studio includes [Space Grotesk](https://floriankarsten.github.io/space-grotesk/) for its own rendering.

### Comparing written bars and exporting exact attacks

```sh
carmen --compare-bars --movement "Return" before.carmen after.carmen > changes.csv
carmen --export rhythm-analysis --movement 3 after.carmen attacks.csv
```

`--compare-bars` matches a uniquely named movement in each score even when its
position changes. Both versions of that movement need matching parts, voices,
bar counts and meter maps. Omit `--movement` to compare two single-timeline
scores. The CSV has one row per change type and voice, with one-based bars,
parts and voices, the declared staff number when present, and exact bar bounds
in movement-local whole notes. A respelling such as B-sharp 4 to C5 is a
`spelling` change even when the two notes produce the same MIDI. Changes to
key or clef appear on the first voice of each affected staff.

The CLI’s `--compare-bars` distinguishes `hairpin`, `CC11`, `patch automation`,
`part automation` and `phrase automation`. A `playback` suffix means the
control or inherited dynamic differs in that bar even though the edit is
elsewhere. For instance, moving a filter point can change the ramp in the
preceding bar. These labels compare score instructions, not audio samples.
Player-wide controls appear once on the first voice.

`rhythm-analysis` emits one row per written attack in each voice. Chords count
as single attacks and rests and releases add no rows. Omit `--movement` to
analyse all movements. The CSV keeps the original score's movement numbers and
exact offsets in whole notes and quarter-note beats from score start. Studio
uses the same format for its selected lanes, with the take name, passage
bounds and shared-attack status. The CLI leaves those Studio-specific fields
empty.

### Analysing register and texture

```sh
carmen --export texture-analysis after.carmen texture.csv
carmen --export texture-analysis --movement 3 after.carmen return-texture.csv
```

Each rehearsal section has exact bounds in whole notes from the score start.
The CSV reports the ensemble’s peak simultaneous voices and each sounding
part’s peak and lowest and highest sounding MIDI pitches. An unmarked movement
is one section. A chord counts as one active voice, a note held across a
boundary contributes to both sections, and a release on the same beat as an
attack adds no overlap. Instrument transposition is applied to the reported
pitches. An entirely silent section has a row with empty part fields.

### Building and inspecting texture and form

Open **Texture and Form** in Studio’s **Function Lab** or run the
[example score](../tests/fixtures/workspace/texture-and-form.carmen). `hocket(phrase, routes, voices)`
splits a timed phrase into one list of events per voice. Supply one one-based
voice number per pitched attack. A chord stays together and a rest uses no
route. Every lane keeps the phrase’s duration, and each routed attack keeps its
pitch, local articulation and effective written dynamic. Use `at(lanes, 0)`
for the first lane. The input must be contiguous and free of spanning slurs and
pizzicato/arco switches. The voice count is limited to 32.

Use `distribute_texture(phrase, routes, voices)` on the same kind of phrase to
double or drop individual attacks. Give each pitched attack a list of distinct
voice numbers. Use `[]` to leave that attack silent in every lane.

```carmen export
let phrase = 1/4 [c4, d, ~, e] mp;
let layers = distribute_texture(phrase, [[1, 2], [], [2]], 2);
score { timeline {
    part "First" { at(layers, 0); };
    part "Second" { at(layers, 1); };
}; };
```

`arrange_movements(score, order)` takes a score built with explicit movement
blocks and a nonempty list of one-based movement numbers. Duplicate numbers
write out returns with the original movement’s parts and settings. For example,
`[1, 2, 1]` builds an ABA form. A repeated movement keeps its name. Refer to it
by number when selecting one occurrence. Picture cue IDs must stay unique.

In Function Lab, change the last line to `returns;` or `density;` and run.
On the CLI use
`carmen --eval tests/fixtures/workspace/texture-and-form.carmen 'returns;'`. These functions
return ordinary lists that you can use in further composition:

| Function | Each row |
| --- | --- |
| `form_sections(score)` | `[movement, name, rehearsal, start, end]` |
| `texture_profile(score)` | `[movement, name, rehearsal, start, end, peak_voices, parts]`, with parts shaped as `[part, name, low_midi, high_midi, peak_voices]` |
| `voice_density(score)` | `[start, end, active_voices]` for each span of constant density, including silence |
| `section_recurrence(score, transposed=false)` | `[first_section, later_section, shift_cents]`, with section numbers referring to rows from `form_sections` |
| `pitch_histogram(score)` | `[sounding_midi, noteheads]`, including instrumental transposition and cent offsets |
| `rhythm_histogram(score)` | `[duration, attacks, rests]`, with each chord counting as one attack |

Movement, part and section numbers start at one. Rehearsal labels are empty
strings for unmarked sections. Bounds and durations are exact whole-note
fractions such as `"1/8"`. Density counts simultaneous written voices, so a
chord counts as one voice. Texture registers use integer MIDI numbers. The
histograms count written events without expanding playback repeats.

Recurrence matches each later section to the first matching section. It compares
section lengths and written onsets, durations, rests and pitch cents in matching
parts, staves and voices. Use distinct part names within each movement. The
comparison ignores expression and notes that began before the section. With
`transposed=true`, all pitches in a match may shift by the same number of cents.

### Orchestrating phrases and finding cadences

`orchestrate(phrase, registers, densities)` distributes a contiguous timed
phrase across voices. Give each voice an inclusive `[low_pitch, high_pitch]`
register and each pitched attack a density from zero to the number of voices.
A density of zero omits that attack. Rests take no entry. The chosen voices
must fit every pitch in the attack, including cent offsets. Carmen favors the
eligible voices with the fewest prior assignments, breaking ties by register
list order. When an attack cannot meet the requested density, Carmen identifies
the attack and how many registers fit. Every lane keeps the original timing.
The same phrase and voice-count limits as `distribute_texture` apply.

```carmen export
let phrase = 1/4 [c4, g, ~, (e4, g)] mp;
let lanes = orchestrate(phrase, [[c4, g], [d4, c5]], [1, 1, 2]);
score { timeline {
    part "First" { at(lanes, 0); };
    part "Second" { at(lanes, 1); };
}; };
```

`phrase_spans(score, minimum_gap=1/8)` returns
`[movement, part, staff, voice, start, end, boundary]` rows. IDs start at one,
with staff `0` for a direct part. The pass works independently by written voice.
It marks a fermata, a gap at least as long as `minimum_gap`, a lengthened note
before a leap of at least five semitones, or the end of the voice. A lengthened
note must last at least twice as long as both neighboring notes. Bounds exclude
the silence after the final attack.

`cadence_candidates(score)` returns `[movement, start, arrival, end, kind]`
rows for adjacent stable harmonies. Declare the **concert** key with
`@key_signature` at score, movement, or timeline level. The analysis accounts
for instrumental transposition and requires each harmony to last at least an
eighth note. It looks for perfect and imperfect authentic, plagal, deceptive,
and half cadences. Half-cadence candidates end at silence or the movement’s
end. These are harmonic candidates for review, based on chord classes and
outer pitches. Undeclared keys and sonorities with cent offsets yield no
candidate for that transition. Both functions use written score time and
exact whole-note fractions.

In Studio, open the [Phrases and Cadences study](../tests/fixtures/workspace/phrases-and-cadences.carmen)
or choose **Analysis → Phrases and Cadences** on an evaluated score. On the CLI,
run `carmen --eval tests/fixtures/workspace/phrases-and-cadences.carmen 'cadences;'`.

### Independent layers and local keys

`orchestrate_layers(layers, registers, maximum_voices)` accepts a list of
`[phrase, densities]` pairs. Each phrase has its own durations and rests,
starting at zero. Supply a leading rest to delay a layer. Each density gives
the number of players for one pitched attack. A player stays occupied through
the written end, including when another layer enters. The maximum applies to
all simultaneous assignments. Carmen preserves the pitches, durations and
local expression, and can reconsider earlier assignments when a later attack
requires a particular register. It reports whether the density exceeds the
maximum, no assignment fits, or the bounded search runs out of work.

```carmen export
let held = 1/2 c4 p;
let answer = [1/4 ~, 1/4 a3 mf];
let players = orchestrate_layers([[held, [1]], [answer, [1]]],
    [[g3, d4], [b3, g4]], 2);
score { timeline {
    part "Cello" { at(players, 0); };
    part "Viola" { at(players, 1); };
}; };
```

`tonal_cadences(score)` adds `key` and `evidence` to each `cadence_candidates`
row. It follows agreed key changes declared in concert-pitch parts as well
as the score, movement, and timeline. Evidence is `"declared"`, `"key change"`
when harmony resolves into a newly declared key, or `"local"` when a
predominant–dominant–tonic pattern supports a different key. It can bridge
a sounding transition shorter than an eighth note, such as a suspension that
resolves after the other voices. It does not bridge silence. These are local
harmonic readings. Inferring a local key does not change the score’s key
signature or distinguish a brief tonicization from a longer modulation.

`ensemble_boundaries(score, tolerance=1/8)` returns
`[movement, start, earliest_ending, latest_ending, closing_voices, active_voices]`.
It groups written phrase endings within `tolerance` of the earliest one and
reports clusters where at least two voices and a majority of active voices
close. A voice that keeps sounding across the boundary counts as active even
when it does not close. The start marks the earliest beginning of the closing
phrases and can be used with the latest ending for audition.

The [Overlapping Lines study](../tests/fixtures/workspace/overlapping-lines.carmen) combines
all three operations. Evaluate `tonality;` or `endings;` to inspect its results.

### Trialling named controls and preparing a revised handoff

```sh
carmen --set answer_interval=3 --export midi tests/fixtures/controls-study/Study.carmen answer-3.mid
carmen --compare-cues approved.carmen revised.carmen > cue-comparison.csv
carmen --midi-clip --player "Flute" 3/16 9/16 revised.carmen flute.mid
```

Place each `--set name=integer` before the input file or export command.
Carmen evaluates the included control declaration with that value for this run,
prints the chosen value to stderr, and leaves the project files intact. Repeat
the flag for different controls. Each value must fit the declared range.

`--compare-cues` matches picture-anchored cue starts and rehearsal marks by
`@cue` ID and exact mark label, even when movements are reordered. It reports
both timecodes and the signed frame difference at the same frame rate. Added,
removed, and frame-rate changes have their own statuses.

`--midi-clip` measures start and exclusive end in whole notes from the
beginning of the evaluated score. Use integers or fractions. The clip starts
at zero, carries the shared clock, retriggers a held note at the clip boundary
and retains any trailing silence. `--player` selects one unique exported MIDI
track name, which uses its `@player` ID when declared. Omit the option to export
all players. A single-player clip stores the clock and notes in one Type 0
MIDI track. An explicit `@channel` remains fixed after part reordering and
lets that player export even if the full score exceeds the MIDI channel limit.
An automatically assigned channel comes from the equivalent all-player clip.

### Inspecting and Debugging

Carmen provides several tools to help you inspect your code and debug issues.

#### Tokenizing

To see how the lexer breaks your code into tokens, use the `--tokenize` flag:

```bash
carmen --tokenize your_script.carmen
```

This is useful for understanding the low-level lexical analysis of your script.

#### Parsing

To view the Abstract Syntax Tree (AST) generated by the parser, use the `--parse` flag:

```bash
carmen --parse your_script.carmen
```

This shows the structure of your code as the interpreter sees it, which can help diagnose syntax errors.

#### Inspecting the AST

For a more human-readable view of the AST, use the `--inspect` flag. This can help you understand how your code is structured and how different elements are related.

```bash
# Inspect the AST and print to the console
carmen --inspect your_script.carmen

# Inspect the AST and save the output to a file
carmen --inspect your_script.carmen inspection_output.txt
```

## Functional Programming, Lambdas, Indexing, and Set Algebra

Carmen supports first-class lexical closures (`fn(params) => expr` and `fn(params) { ... }`), negative-aware bracket indexing (`expr[index]`), structural equality across lists/tuples/chords, duration arithmetic (`+`, `-`, `*`, `/`), and set intersection (`&`):

```carmen
let scale_factor = 2;
let lifted = map([c4, e, g], fn(note_item) => transpose(note_item, scale_factor));
let second_last = lifted[-2];
let common_pcs = {0, 2, 4, 7} & {4, 7, 11};
let doubled_dur = 1/4 * 2;
[lifted, second_last, common_pcs, doubled_dur];
```

The functional standard library includes `map()`, `filter()`, `reduce()`, `flat_map()`, `zip_with()`, `any()`, `all()`, `sort_by()`, `reverse()`, `rotate()`, `slice()`, `flatten()`, `interleave()`, `partition()`, `zip()`, `unique()`, `sort()`, `permute()`, `permutations()`, `combinations()`, `repeat()`, `take()`, `drop()`, `enumerate()`, math (`abs()`, `min()`, `max()`, `clamp()`, `floor()`, `ceil()`, `round()`, `sin()`, `cos()`, `tan()`, `sqrt()`, `pow()`, `log()`, `exp()`, `mod_wrap()`), and string helpers (`split()`, `join()`, `contains()`, `replace()`, `to_string()`, `uppercase()`, `lowercase()`).

## Independent Parameter Streams

Phrases can be decomposed into separate duration, pitch, dynamic, and articulation streams, transformed independently, and reassembled with `make_phrase`:

```carmen
let line = [1/8 c4 staccato mp, 1/8 c4 mp, 1/8 e4 accent mf, 1/8 g4 mf, 1/4 ~];
let pitches = extract_pitches(line);
let rhythms = extract_rhythms(line);
let dynamics = extract_dynamics(line);
let arts = extract_articulations(line);
let poly = flatten(polyrhythm([[1, 1, 1], [1, 1]], 1/2));
let rebuilt = make_phrase(take(reverse(rhythms), 4), transpose(pitches, 5), dynamics, arts);
[filter_tie(line), filter_repeat(line), merge_rests(line), poly, rebuilt];
```

Additional phrase and stream transformations include `split_voices()`, `demix_chords()`, `merge_voices()`, `extract_durations()`, `augment()`, `diminish()`, `invert_rhythm()`, `subdivide()`, `metric_shift()`, `retrograde_rhythm()`, `retrograde_pitches()`, `with_text()`, `total_duration()`, `rest_for()`, `pedal()`, `ottava()`, and `hairpin()`.

## Scales, Chords, Tonality, Species Counterpoint, and Roman Numerals

Carmen includes 43 named scales/modes (`list_scales()`), 25 chord qualities (`list_chords()`), pitch-class filtering (`unique_pitches()`), inversion and drop voicings (`invert_chord()`, `drop_voicing()`, `arpeggiate()`), range constraint (`ambitus()`), tonality and harmonic-path projection (`tonality_map()`, `harmonic_path()`), Fuxian species counterpoint 1–5 (`counterpoint_species()`), 2–6 voice harmony (`harmonize()`), and score-wide Roman numeral analysis (`roman_numerals()` / `chord_analysis()`):

```carmen export
let dorian = scale(d4, "dorian");
let chord_seq = [chord(d4, "min7"), chord(g3, "dom7"), chord(c4, "maj7")];
let mapped = tonality_map(1/8 [c4, cs, eb, g, a, b], dorian);
let cantus = 1/1 [d4, f, e, d];
let cp = counterpoint_species(cantus, 2, a4, d6, scale_name="dorian");
let chorale = score "Harmony Preview" {
    @tempo 104;
    @time_signature 4/4;
    timeline {
        part "Oboe" { @clef "treble"; mapped; };
        part "Violin" { @clef "treble"; cp; };
        part "Cantus" { @clef "treble"; cantus; };
    };
};
let romans = roman_numerals(chorale);
chorale;
```

## Allen Forte Set Theory and Twelve-Tone Matrices

All 224 Allen Forte set classes, Z-relations, complements, row forms (`P`, `I`, `R`, `RI`), and 12x12 common-tone invariance matrices are built in:

```carmen
let tetrachord = {0, 1, 4, 6};
let label = forte_name(tetrachord);
let from_label = forte_set("4-Z15");
let partner = z_mate(tetrachord);
let comp = complement({0, 2, 4, 5, 7, 9, 11});
let row = [0, 1, 4, 2, 9, 5, 11, 3, 8, 10, 7, 6];
let ri5 = row_form(row, "RI", 5);
let inv = invariance_matrix(row);
[label, from_label, partner, comp, ri5];
```

## Stochastic Processes, Markov Chains, Cellular Automata, and Vectors

Algorithmic composition tools cover seeded distributions (`gaussian()`, `exponential()`, `poisson()`, `cauchy()`, `beta_dist()`), bounded walks (`brownian()`, `brownian_bridge()`), variable-order Markov chains (`markov_learn()`, `markov_generate()`, `markov_from_transitions()`), 1D/2D automata (`cellular_automaton()`, `game_of_life()`), envelopes/oscillators/noise/chaos (`gen_sine()`, `gen_envelope()`, `gen_tendency()`, `gen_noise()`, `logistic_map()`, `fibonacci()`, `prime_numbers()`), and vector-to-music mappers (`vector_scale()`, `vector_smooth()`, `vector_invert()`, `vector_to_pitch()`, `vector_to_rhythm()`, `vector_to_dynamic()`):

```carmen export
let contour = gen_sine(8, 2, 0, 1);
let pitches = vector_to_pitch(contour, c4, e5, scale(c4, "lydian"));
let durations = vector_to_rhythm(contour, [1/16, 1/8, 1/4]);
let dyns = vector_to_dynamic(contour, low="pp", high="ff");
let markov_line = markov_generate([c4, e, g, e, c, d, e], 8, seed=7, order=1);
let ca = cellular_automaton(30, [0, 0, 0, 1, 0, 0, 0], 4);
score "Algorithmic Preview" {
    timeline {
        part "Flute" { make_phrase(durations, pitches, dyns); };
        part "Clarinet" { 1/8 markov_line mp; };
    };
};
```

## Extended Articulations, Drop-Frame Cues, MPE, Bitwig, OSC, LSP, and MCP

Carmen supports orchestral articulations (`marcato`, `staccatissimo`, `portato`, `trill`, `mordent`, `turn`, `tremolo`, `harmonic`, `glissando`, `snap_pizz`, `col_legno`, `sul_pont`, `sul_tasto`, `con_sord`, `senza_sord`, `pedal_down`, `pedal_up`, `x_notehead`, `muted`, `staff_up`, `staff_down`, `tie`, and `with_text`), scoped spanners (`pedal()`, `ottava()`, `hairpin()`), phrase helpers (`total_duration()`, `rest_for()`), free meter (`@time_signature "free"`) and explicit barlines (`@barline`), sforzando/accent dynamics (`sfz`, `sffz`, `sfffz`, `fp`, `sfp`, `rfz`), ottava brackets (`@ottava (start, end, "8va"|"8vb"|"15ma"|"15mb")`), smooth tempo ramps (`@tempo_ramp (start, end, target_bpm, label?)`), [named arrival dynamics](#named-arrival-dynamics), drop-frame SMPTE cues (`"23.976"`, `"29.97"`, `"29.97df"`, `"50"`, `"60"`), microtonal MPE MIDI export (`--export midi-mpe`), Bitwig Studio / DAWproject export (`--export dawproject` / `bitwig`), real-time UDP OSC 1.0 streaming (`--osc host:port [--osc-prefix /path]`), audio-to-Carmen drafting (`--import-audio`), categorized CLI lookup (`--functions [query] [--category name]`), an IDE-grade LSP (definitions, references, document symbols, formatting, code actions, Forte/beat inlay hints, plus multi-staff and pedal warnings), and an 8-tool MCP server (`--mcp`).

```carmen export
score "Piano Ergonomics" {
    @time_signature 4/4;
    @tempo 84;
    @tempo_ramp (1/1, 2/1, 108, "accel.");
    timeline {
        part "Piano" {
            @instrument "piano";
            staff 1 {
                @clef "treble";
                let rh_run = [1/4 c5 mf, 1/4 e5, 1/4 g5, 1/4 c6 sfz];
                rh_run |> ottava("8va") |> hairpin("crescendo") |> pedal();
                [1/4 d5 fp, 1/4 c5 muted, 1/2 c4 x_notehead staff_down];
            };
            staff 2 {
                @clef "bass";
                let pad = 1/1 (c3, g3) mp;
                pad;
                [1/2 g2, 1/4 c3 staff_up, 1/4 ~];
            };
        };
    };
};
```

`total_duration(phrase)` returns a phrase's exact rational length and `rest_for(phrase)` produces a matching rest, making multi-staff alignment straightforward: e.g. `let len = total_duration(rh_run);` alongside `rest_for(rh_run);`.

