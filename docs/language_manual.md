# Carmen Language

Carmen is a programming language for composing music.

## Syntax

### Basics
Use `{}` for blocks and sets, `[]` for lists, and `()` for tuples and function calls.


Comments begin with `//` and continue to the end of the line.

```carmen
// This is a comment
```

Variables and functions are defined using `let` and `def` keywords respectively.

```carmen
let x = 10; // Variable assignment
def add(left, right) { // Function definition
    return left + right;
};
```

Semicolons are used to terminate statements. In the REPL, expressions without semicolons are evaluated and their results are displayed.

```
1 + 2     // Evaluates and displays: 3
1 + 2;    // Evaluates but doesn't display the result
```

#### Operations
Arithmetic operations use standard symbols: `+`, `-`, `*`, `/`, `%`. Comparisons use `==`, `!=`, `<`, `>`, `<=`, `>=`.
Logical operations use `and`, `or`, `not`. `and` skips its right operand when the left operand is `false`, and `or` skips it when the left operand is `true`.

- Use `+` to join lists and `*` to repeat a list a whole number of times.
- Add two durations or multiply a duration by a non-negative integer. A contiguous fraction such as `1/4` is a duration literal. Use spaces, as in `1 / 4`, for numeric division.

### Metadata
Metadata are specified as `@` statements. They provide additional information about the composition, such as title, composer, copyright, and other relevant details.

```carmen
@title "My Composition";
@composer "John Doe";
```

### Musical concepts

- **Pitch:** Standard musical notation using lowercase note names (a-g), accidentals (`s` or `#` for sharp, `b` for flat), and an (optional) octave number.
  - Middle C is `c4`. Case is ignored for parsing.
  - Examples: `c4`, `fs5` (F-sharp 5), `eb3` (E-flat 3), `a0`, `b#4` (B-sharp 4).
  - LilyPond export supports single and double accidentals, including `css4` (C double-sharp 4) and `bbb3` (B double-flat 3).
  - The octave belongs to the written note. `bs4` is written B-sharp 4 and sounds as C5. `cb4` is written C-flat 4 and sounds as B3. An omitted octave inherits the previous written octave in the phrase. Explicit spellings survive evaluation and export. Chromatic transposition and inversion use sounding pitches and spell newly calculated notes with sharps.

- **Pitch Class:** a group of pitches with the same or enharmonic name, regardless of octave. Can be specified using the note name without octave (e.g., `c`, `d#`, `eb`) or using the integer representation (0-11).

- **Pitch Class Set:** an unordered collection of pitch classes, represented as a set `{ PITCH_CLASS1, PITCH_CLASS2 ... }`, e.g. `{0, 1, 4}`.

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
  - `fermata` marks a written hold in LilyPond and MusicXML. Set explicit tempo changes when the hold should change the playback clock.
  - Attributes apply only to the specific note/chord they follow and do not persist like dynamics.
  - LilyPond and MusicXML carry these markings. Studio audition and MIDI use the written durations and dynamics.

- **Rest:** Represent silence in the music and are defined with `~`.



### Structuring music

#### Musical Events

Musical events are defined as `duration pitch/chord/list [dynamic] [attribute]... ;`. For example:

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
1/8 [c4, d4, (e4, g4), ~, (g4, b4), c5, ~] p; // Sequence of 1/8 notes, chords and rests with piano dynamic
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

Tuplets are supported natively as non-standard durations. E.g.
```carmen
1/3 [c3, c, c];
```
is a sequence of 3 notes, each of duration 1/3 of a whole - in classical notation, this will be a triplet of 3 over 2 half notes.

```carmen
1/12 [c3, c, c]; //triplet of 3 over 2 eights
[
  1/12 c3,
  1/24 [c3, c],
  1/12 c3,
]; //  triplet of 3 over 2 eights, with the second and third note being sixteenth
1/7 [c3, d, e, f, g, a, b]; // 7 over 4 quarters
```

#### Sequences

A sequence of musical events that are played in order. It is specified as a list and which manages its own internal time cursor. This allows for complex timing structures and nested sequences.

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
let violins = (violin_1, violin_2); // Multi-voice sequence with both voices starting at measure 0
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

Parts can set the printed instrument name and delay their entry by an offset in whole notes. MIDI channels from 1 to 16 are recorded in the score model. LilyPond assigns its own MIDI channels when it renders the score.

In whole-score MIDI, a part with the same unique name in several movements
becomes one track. Set `@player "Wind 1";` inside the part to give it a stable
track name even when its visible name changes, for example from flute to
piccolo. Use the same `@player` ID and `@channel` when that player returns.
Set a 1-based General MIDI program with `@midi_program 74;` at the start of
a part. Whole-score MIDI can change programs when that player returns in a
new movement.

Studio’s built-in audition and CLI WAV export use synthesized timbres for
General MIDI programs. A program change affects notes starting at or after that
offset. With no program yet in effect, playback looks for a common name such
as Piano, Cello, Clarinet or Flute in `@instrument`, or in the part name when
`@instrument` is absent. These name matches are for audio only. Write
`@midi_program` to assign the program in MIDI exports. The same phrase plays
four times with different sounds in [Instrument Study](../examples/instrument-study.carmen).

For Studio’s built-in audio and WAV exports, `@harmonics [1, 0.5, 0.2];` at the start of a part defines its additive sound. The first level is the fundamental, followed by ascending harmonics. Supply 1 to 16 levels from 0 to 1. Studio omits partials above its playback bandwidth. MIDI receivers use the assigned instrument and program.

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
current position in a part or staff. Labels are unique within a movement.
MusicXML and LilyPond carry the mark, and Studio links to the section in its
form outline.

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
A timeline is the top-level container for musical expressions, combining multiple parts and sequences into a single musical flow. It manages the overall time cursor and context changes that apply to all contained parts.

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

**2. `time_signature`:**
Sets the time signature as `@time_signature NUMERATOR/DENOMINATOR`. LilyPond export uses it for measure layout.

```carmen
@time_signature 4/4; // Common time (4 beats per measure, quarter note gets the beat)
@time_signature 3/4; // Waltz time (3 beats per measure, quarter note gets the beat)
```

Playback, bar navigation where available, and MusicXML use 4/4 when a score supplies no time signature. LilyPond can leave the default meter implicit.

To place a shared change at an exact position, use `@tempo (100, 3/8);` or `@time_signature ((3, 4), 3/8);` in the timeline. The position is a duration measured from its start. Use this form when a change falls inside a held note or between attacks in all voices.

Use `@pickup 1/4;` at the start of a timeline for a one-quarter opening
measure in a longer meter. LilyPond engraves the pickup, and MusicXML labels
it as measure 0. Studio and Changed Bars count it as the first navigable bar.

**3. `key_signature`:**
Sets the key signature from a quoted tonic and an optional mode. The mode defaults to major.

```carmen
@key_signature "C"; // C major, no sharps or flats
@key_signature "G"; // G major, one sharp (F#)
@key_signature "Bb minor"; // B-flat minor, five flats
```

> It defaults to `None` if not specified, meaning no key signature is applied. This is useful for free-form music or when the key signature is not relevant.

**4. `clef`:**
Sets the clef for the current part or staff. Clefs determine the pitch range and notation style for the music.

```carmen
@clef "treble"; // Treble clef (G clef)
@clef "bass"; // Bass clef (F clef)
```

> It defaults to `treble` if not specified.

#### Score context hierarchy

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
## Programming Constructs


**1. Variables:**

Variables are defined using the `let` keyword. They can hold any Carmen value, including numbers, strings, lists, timelines, and more. Variable names are case-sensitive and must start with a letter or underscore.

```carmen
let root = c4; // Middle C
```

**2. Functions (`def`):**
Define custom functions to encapsulate reusable logic or musical patterns. Function names are case-sensitive. They are defined using the `def` keyword, followed by the function name and its parameters in parentheses. The body of the function is enclosed in curly braces `{}`.

```carmen
def major_third(root) {
    return root + 4; // Returns the pitch 4 semitones above the root
};

// The pipe passes c4 as the first argument.
let x = c4 |> major_third(); // Calls major_third with c4 as the argument, resulting in e4
```
The piped-in value is taken as the first argument of the function. If the function has more than one argument, the remaining arguments can be passed in parentheses after the pipe operator.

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

The runnable [Controls Study](../examples/controls-study/Study.carmen) includes
pitch, pulse and call-and-response recipes. Change `answer_interval` from
`7` to `3` and listen for the same pulse under a lower answer. Change
`pulse_subdivision` from `2` to `3` and hear a different rhythm under the same
melody.

```sh
carmen --export midi examples/controls-study/Study.carmen controls-study.mid
```

**3. Conditional (`if`/`else`):**
Evaluate expressions based on conditions. The `if` statement checks a condition and executes the corresponding body if true. An optional `else` clause can be provided for the false case.

```carmen
let use_answer = true;
if (use_answer) {
    1/4 e4;
} else {
    1/4 c4;
};
```

**4. Looping:**
- `for`: Iterates over a sequence or list, executing the body for each element. The loop variable is defined in parentheses before the body.

```carmen
for (note in [c4, d4, e4]) {
    note + 2;
};
```

- `while`: Repeatedly executes the body as long as the condition is true. The condition is checked before each iteration.

```text
while (condition) {
    // Body executed as long as condition is true
};
```



### Built-in Functions

Carmen provides several built-in functions.

#### Lists and seeded choice

- `length(list)` returns the item count. `at(list, index)` retrieves an item by its zero-based index and reports an error for an index outside the list.
- `range(start, end)` produces ascending integers from `start` up to the exclusive `end`. It returns an empty list when `end` is at or below `start`.
- `choose(list, seed)` draws one item from a nonempty list. `random_int(minimum, maximum, seed)` draws an integer with both bounds included. The bounds and seeds are signed 32-bit integers. Each call uses its own seed, so a later call with the same arguments repeats the result.

```carmen
control variation_seed(17, 0, 99);
let palette = [c4, eb4, g4];
let first_pitch = palette |> at(0);
let answer = for (index in range(0, 4)) {
    1/8 choose(palette, variation_seed + index);
};
let interval = random_int(-5, 5, variation_seed);
```

#### Intervals

- `pitch_interval` or `pi`: Returns the pitch interval between two pitches in semitones in absolute value.

```carmen
(c4, e4) |> pi(); // Returns 4 (C4 to E4 is a major third)
(c4, e5) |> pi(); // Returns 16
```

If the sign of the interval is important, one can pass the `ordered` parameter as `true` to get the signed interval:

```carmen
(e4, c4) |> pi(ordered=true); // Returns -4
```

- `pitch_class_interval` or `pci`: Returns the pitch class interval between two pitch classes in semitones - given two pitches `x` and `y`, it returns whichever is smaller between `(y - x) % 12` and `(x - y) % 12`.

```carmen
(0, 4) |> pci(); // Returns 4 (C to E is a major third)
(c, e) |> pci(); // Returns 4
```

Pass `ordered=true` to measure the upward distance from the first pitch class to the second, from 0 to 11 semitones.

```carmen
(0, 8) |> pci(); // Returns 4
(0, 8) |> pci(ordered=true); // Returns 8
```

#### Transformations

Pitch-class set analysis accepts note names and integers from 0 to 11 in the same set, such as `{c, 4, g}`.

- `normal_form`: Finds the most compact ordering of a pitch class set and transposes it to start at 0.

```carmen
// F, Ab, A, C#
let pcs = {5, 8, 9, 1}; // Pitch class set
pcs |> normal_form(); // Returns {0, 3, 4, 8}
```

- `transpose` or `T`: transpose a pitch, pitch class, pitch class set, or sequence by a given interval in semitones. Let $T_n$ be the transposition operator by $n$ semitones, then if $y = T_n(x)$ it means that $y-x = n$.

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
let revised = rhythm |> with_pitches([d4, (f4, ab4), db5]);
```

Use the [Pitch Study](../examples/pitch-study.carmen) to audition the two pitch lists with an independent pulse. Run these commands from the language checkout with Carmen 0.3.1 or later. The two MIDI files have different pitches, and the two rhythm CSVs are identical.

```sh
carmen --set colour=0 --export midi examples/pitch-study.carmen original.mid
carmen --set colour=1 --export midi examples/pitch-study.carmen revised.mid
carmen --set colour=0 --export rhythm-analysis examples/pitch-study.carmen original.csv
carmen --set colour=1 --export rhythm-analysis examples/pitch-study.carmen revised.csv
diff original.csv revised.csv
```

- `with_rhythm(phrase, durations)` changes the exact duration of each note, chord, or rest in order and recalculates the onsets. Give one positive duration per event, including rests. It keeps pitch spelling, dynamics, and articulations. See the [three-section Rhythm Study](../examples/rhythm-study.carmen) for a variation against an unchanged pulse.
- `duration(numerator, denominator)` creates an exact fraction of a whole note from two positive integers. Use it in a `with_rhythm` duration list or as a position for a shared change. It can express fractions outside the literal notation, such as `duration(127, 1920)` from a MIDI performance.

```carmen
let theme = [1/4 c4 p, 1/4 (eb4, g4) accent, 1/4 ~, 1/4 f4];
let answer = theme |> with_rhythm([1/8, 3/8, 1/8, 3/8]);
```

- `with_dynamics(phrase, markings)` replaces a phrase’s dynamic markings while keeping its pitches, durations, rests and articulations. Supply one marking per note or chord. A chord shares one marking and rests consume none. Use quoted names such as `"p"`, `"mf"` and `"f"`, or integers from 1 to 127 for exact playback velocities. The last marking carries forward in the part until the next marking. See the [three-section Dynamics Study](../examples/dynamics-study.carmen) for an answer that grows louder against an unchanged pulse.

```carmen
let theme = 1/4 [db4, (eb4, g4), ~, f4] mp staccato;
let answer = theme |> with_dynamics(["p", "mf", "f"]);
```

- `with_articulations(phrase, groups)` replaces the local staccato, accent, tenuto and fermata markings. Give one group for every note or chord. Rests take no group. Use a name, a list of names for combined markings, or `[]` to clear a slot. The phrase keeps its pitches, exact durations, dynamics and slurs. Studio and MIDI play staccato at half the written duration and accents with 12 added velocity units, capped at 127. Tenuto uses the full written duration.

```carmen
let phrase = [1/8 c4 p slur_start, 1/8 ~, 1/4 (db4, f4) mf slur_end, 1/2 g4];
let detached = phrase |> with_articulations(["staccato", ["accent", "tenuto"], []]);
```

- `voice_lead(from, target, low, high)` finds a voicing inside the inclusive register that moves the least in total semitones. Both chords must have the same size, from two to eight pitches. Source voices are ordered by sounding pitch. The target contributes its pitch classes, including doublings and written accidentals. The result avoids crossings and unisons, and ties resolve deterministically. It reports an error if the register cannot fit every target pitch. This is a voicing operation. Rules such as avoiding parallel fifths belong in the composer's choice of progression.

```carmen
let opening = (c4, e4, g4);
let arrival = voice_lead(opening, (db5, fb5, ab5), c4, c5); // (db4, fb4, ab4)
let phrase = [1/2 opening mp, 1/2 arrival mf];
```

The [Voicing Study](../examples/voicing-study.carmen) has independent controls for spacing and articulation. Export both versions to MIDI to listen over the same pulse, or compare the written parts in MusicXML.

- `invert` or `I`: a pitch-class axis accepts pitches, pitch classes, pitch-class sets, chords and timed phrases. A specific pitch axis reflects the sounding pitches of a pitch, chord, or timed phrase around that axis.

  - Chromatic Inversion (around pitch class): Let $I_n$ be the inversion operator around pitch class $n$, then if $y = I_n(x)$ it means that $n - x = y \bmod 12$.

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


#### Constraint-based counterpoint

`counterpoint(cantus, domains, max_leap)` chooses one pitch per cantus note. A domain is a pitch or a list of possible pitches. Give a single pitch to fix an entrance, cadence or other note. The solver stays on one side of the cantus, excludes unisons and parallel fifths and octaves, and respects the maximum melodic leap. It minimizes the total semitone motion over the complete line. Supply `intervals=[...]` to change the permitted vertical interval classes. The default allows octaves, thirds, fifths and sixths. If no solution reaches a note, Carmen reports its one-based position.

```carmen
let cantus = [c4, d4, e4, d4, c4];
let choices = [g4, [f4, a4, b4], [g4, b4, c5], [f4, a4, b4], e4];
let upper = counterpoint(cantus, choices, 5);
1/2 upper mp;
```

#### Four-part harmony

`harmonize(chords, ranges, fixed=...)` solves a four-voice progression across all its bars. Supply a triad or four-note chord for each bar. The chord's octave numbers do not fix the register. The result uses every pitch class and doubles one chord tone in a triad. The four ranges and output pitch lists are in bass, tenor, alto, soprano order. Each range is an inclusive pair `(low, high)`.

```carmen
let chords = [(c4, e4, g4), (f3, a3, c4), (c4, e4, g4)];
let ranges = [(e2, c4), (c3, g4), (g3, d5), (c4, g5)];
let fixed = [[c3, ~, ~, g4], ~, [c3, ~, ~, c5]];
let voices = harmonize(chords, ranges, fixed=fixed);
1/1 at(voices, 3);
```

Use `~` to leave a voice or whole bar free. Set `max_leap` from 1 to 24 semitones, with 7 as the default. Set `spacing` to three maximum intervals in semitones between adjacent voices, with `[19, 12, 12]` as the default. Voices remain in strict pitch order and avoid parallel fifths and octaves between any pair of parts. The solver ranks complete solutions by total semitone motion across all four voices. Set `alternative` to 2, 3, or 4 to audition the next available solutions. The search supports up to 64 bars and reports the first blocked bar with the range, harmony, spacing, or movement rule involved. Narrow the ranges or add fixed notes if the search reaches its work limit.

Open [Harmony Study](../examples/harmony-study.carmen) with `carmen --try harmonize` or choose `harmonize` in Studio’s **Function Lab**. In the Lab, change the first value in `control solution(1, 1, 4)` and run again. The eight-bar progression keeps its bass and cadence pitches locked in all four alternatives.

#### Composer-defined rules

`solve_grid(grid, rules, prefer=[], alternative=1, across=[], prefer_across=[])` fills a sequence of steps. Each row contains one cell per voice or parameter. A cell can fix a pitch, rest, duration, boolean or number, or list the permitted choices. Index rows from 1 in rules and access cells with zero-based `at`.

```carmen
def avoid_unisons(step, previous, current) {
    pi(at(current, 0), at(current, 1)) > 0;
};
let grid = solve_grid([[c4, [c4, e4]], [d4, [d4, f4]]], [avoid_unisons]);
1/2 (for (step in grid) { at(step, 1); });
```

A rule takes `(step, previous, current)` and returns a boolean. `previous` is empty at step 1. A preference takes the same arguments and returns a nonnegative integer cost. Total cost is summed across the passage, and `alternative=2` through `8` request successively ranked realizations where available. `check_grid(written, rules)` applies the same rules to an already filled grid and returns `[step, rule_name]` for each failure. Use pure functions so rule results depend only on their inputs and the project bindings they read.

Use `cell == ~` to test for a rest. Pitch equality compares sounding pitch with tuning offsets. Durations compare exact fractions.

Use `profile_grid(written)` to derive starting ranges and movement limits from authored notes. Each column reports `[lowest_pitch, highest_pitch, largest_leap_in_semitones, sounded_cells]`. It measures leaps between consecutive sounding cells and skips rests. You can reuse those values in another rule or adjust them before solving.

Use [Quartet Revision](../examples/quartet-revision.carmen) via `carmen --try solve_grid` or Studio’s **Function Lab**. Set `revision` to `0` to hear the written quartet. In alternatives `1` through `4`, only the inner parts in bars 5–12 may change. The rule asks for thirds and sixths above the bass on downbeats and the preference favours small inner-voice motion. `original_issues` shows the steps that fail the downbeat rule.

#### Rules across a passage

Use `across` to relate distant steps, such as an opening and a return. Each entry is `[[step, ...], rule]`. Steps are in increasing order and use the same one-based numbering as local rules. The function gets one argument containing just those rows in order and returns a boolean. `prefer_across` takes entries of the same form and adds each function’s nonnegative integer cost once. Local and scoped costs contribute to the same ranking.

```carmen
def return_to_opening(rows) { at(at(rows, 0), 0) == at(at(rows, 1), 0); };
let form = [[[1, 4], return_to_opening]];
let line = solve_grid([[[c4, e4]], [d4], [g4], [e4]], [], across=form);
1/4 (for (row in line) { at(row, 0); });
```

`check_grid(written, rules, across=form)` reports a scoped failure as `[last_step, rule_name, steps]`. Local failures still have two fields. `solve_grid` names the blocked rule and its steps if a passage has no reachable solution. With wide domains or many overlapping scopes the solver can reach its work limit. Fix more cells or reduce a scope to the steps its rule reads.

[Imitation and Return](../examples/imitation-and-return.carmen) uses an eighth-note grid shared by two voices. One voice answers the other a fifth higher after a bar, each voice can attack or rest on its own steps, and the opening pitch returns in the final bar. Use `carmen --try imitation` or open the study in Studio’s **Function Lab**. Change `realization` to hear four admissible combinations of opening pitch and flute upbeat.

#### Apply rules to written parts

Use `score_pitch_grid(score, voices, first_bar, last_bar, movement_number=1)` to read the pitches of voices with shared written attacks. It produces one row per attack and one column per selected voice, in the order you supplied. Select a part by name or player ID. For a part with several voices, use `[player, staff_number, voice_number]`, with a one-based voice number. Bar numbers are inclusive and local to the chosen movement.

In [A Quartet Revision](../examples/scoped-quartet/Revise.carmen), read bar 2, give only two notes new pitch options, and rank the solutions. `with_score_pitch_grid(score, voices, first_bar, last_bar, pitches, movement_number=1)` substitutes the result at those attacks. Each voice must have single notes at the selected attack positions, and the selection must contain the full duration of each selected note. Rests, written expression, and unselected music carry through to the revised score.

```sh
carmen --eval Revise.carmen 'original_issues;'
carmen --set realization=0 --export lilypond Revise.carmen Original.ly
carmen --set realization=2 --export lilypond Revise.carmen Revised.ly
```

To revise an imported work, save the output of `--import-musicxml` and bind its score with `let original = score …` as in [the quartet source](../examples/scoped-quartet/Original.carmen). Run `check_grid` on the original rows to see which constraints they fail, then use `solve_grid` with the freedoms you choose. The cited step numbers count the selected attacks, starting at one.

#### Composition material and analysis

- `euclidean(pulses, steps, rotation=0)` returns a list of booleans with evenly distributed attacks. Positive rotation moves attacks to the right.
- `random_walk(start, minimum, maximum, steps, length, seed)` returns integer values starting at `start`. Each choice must remain inside the bounds. Repeated steps in the list give those steps more weight. The same seed reproduces the walk.
- `tone_row_matrix(row)` returns twelve rows of twelve numeric pitch classes. Supply twelve distinct pitches, pitch classes, or integers from 0 to 11. The first row is your original row.
- `motif_matches(line, motif)` finds overlapping, transposed occurrences in a list of pitches. Each match is `[one_based_step, transposition_in_semitones]`. Intervals account for tuning offsets. `interval_histogram(line)` returns `[signed_semitones, count]` for adjacent notes.
- `harmonic_changes(score)` returns `[whole_note_fraction, pitch_classes]` at each change in the set of sounding pitches. The time is an exact fraction string and classes are semitones from C modulo twelve. Held and octave-doubled notes count once. A rest inside the score has an empty set.
- `weighted_choices(items, weights, length, seed)` draws repeatedly with replacement. Use one nonnegative integer weight per item. A weight of zero excludes an item and the same seed reproduces the draws.
- `sieve(classes, steps, intersect=false)` returns one boolean per step, starting at step zero. Each class is `[positive_period, phase]`. The default marks steps in any class. Set `intersect=true` to require every class.
- `rewrite_symbols(symbols, rules, passes)` repeatedly maps text symbols to lists of symbols. Each pass reads the previous list and replaces all matching symbols simultaneously. Symbols without a rule pass through unchanged.

Try [Recurrence Study](../examples/recurrence-study.carmen) with `carmen --try recurrence` or in Studio’s Function Lab. A sieve places the flute attacks, a symbolic rewrite sets their register, and seeded weights select the pitches. Change the seed to hear different pitches over the same rhythm and cello line.

```carmen
let rhythm = euclidean(3, 8);
let degrees = random_walk(0, 0, 7, [1, -1, 2], 8, 47);
1/8 (for (step in range(0, 8)) {
    if (at(rhythm, step)) { edo(c4, at(degrees, step), 12); } else { ~; };
});
```

#### Microtonal pitches

`tune(pitch, cents)` sets an offset from −99 to +99 cents while retaining the written base pitch. `edo(root, step, divisions)` finds a step in an equal division of the octave and rounds the result to the nearest cent. Steps can be negative or span octaves. Studio plays the tuned frequencies and places notes between semitone rows. Pitch intervals return fractional semitones where appropriate.

```carmen
let tuned = (tune(c4, 50), edo(c4, 6, 19), tune(g4, -14));
1/2 tuned mp;
```

Use `edo(root, step, 48)` or a multiple of 25 cents with `tune` to write eighth tones. LilyPond engraves 25-cent steps through double flats and double sharps. The eighth-tone accidental shows the nearest semitone sign with its signed cent adjustment. For example, `tune(d4, 75)` prints D-sharp with `−25¢`. Quarter-tone accidentals use their usual signs. Run `carmen --try eighth-tones` or choose **Between Semitones** in Studio’s **Function Lab** to hear and print a flute and viola study. [Study source](../examples/eighth-tones.carmen)

LilyPond engraves other cent offsets beside the nearest semitone accidental. MusicXML carries the offsets as decimal alterations, and the receiving editor determines their display. For independent bends, use `carmen --export midi` or Studio’s MIDI export. Carmen allocates separate pitch-bend channels for distinct offsets within a part and reports when the MIDI channel budget is insufficient. LilyPond shares a pitch bend across notes on the same channel, so Carmen’s `.ly` files with signed cent labels generate engraving output only. Twelve-tone pitch-class analysis and the two-voice counterpoint solver use the twelve-tone grid.

Use `ratio_cents(numerator, denominator)` to express a tuning ratio as a cent interval and reuse a list of offsets with `scale_pitch(root, degree, offsets, period=1200)`. Start the list with zero and keep offsets in increasing order below the period. Degree zero is the root. Negative degrees and degrees beyond the list repeat by the period. The result rounds to the nearest cent.

```carmen
let just_scale = [0, ratio_cents(9, 8), ratio_cents(5, 4), ratio_cents(3, 2), ratio_cents(5, 3)];
1/8 (for (degree in range(-2, 8)) { scale_pitch(c4, degree, just_scale); });
```

#### Scala scales and reference frequencies

Convert a [Scala scale](https://www.huygens-fokker.org/scala/scl_format.html) to Carmen source with `carmen --import-scala 19-edo.scl > Tuning.carmen`. The exported `scala_steps` list keeps the scale’s written order and final period. Include it in a score and call `tuning_pitch(reference_hz, degree, scala_steps)`. Degree zero is the reference frequency. Positive and negative degrees repeat by the final period. Carmen rounds the final result to the nearest cent.

```carmen
let steps = [63.157894736842, 126.315789473684, 189.473684210526, 252.631578947368];
1/4 (for (degree in [-1, 0, 1, 2, 4]) { tuning_pitch(432, degree, steps); });
```

Assign a separate scale or reference to each part by constructing its pitches from those values. In [Nineteen Steps](../examples/scala-duet/Duet.carmen), the flute uses [19-EDO](../examples/scala-duet/19-edo.scl) with A at 432 Hz while the cello uses twelve-tone equal temperament with A at 440 Hz. The scale file supplies intervals. Carmen source supplies the pitch reference and degree sequence.

### Other constructs
- `interval_class` or `ic`: returns the interval class of a given interval
```carmen
(0, 7) |> ic(); // Returns 5
```
- `interval_class_content(set)` returns six pair counts ordered by interval class 1 through 6.

- `interval_class_vector` or `ic_vector`: return the interval class vector
```carmen
{0, 1, 2, 3} |> ic_vector(); // Returns [3, 2, 1, 0, 0, 0]
```
- `set_class`: Returns the list of pitch class sets that are in the set class of a pitch class set, which is the equivalence class of all pitch class sets that can be derived from it by transposition and inversion.

```carmen
{0, 3, 4} |> set_class(); // Returns [{0, 3, 4}, {1, 4, 5}, {2, 5, 6},...]
```
- `prime_form`: Returns the prime form of a pitch class set, which is the most compact representation of the set in ascending order, normalized to start with the lowest pitch class.

```carmen
{2, 5, 6} |> prime_form(); // Returns {0, 3, 4}
```

## Usage

This section explains how to use the `carmen` command-line tool to run scripts, export scores, and debug your code.

Run `carmen --version` to check which CLI build is active. In Studio, open **Carmen Studio → About Carmen Studio** to see the bundled engine version. [Studio User Guide](studio_guide.md)

### Editor integration

Start the language server with `carmen --lsp`. It communicates over standard input and output. The server provides syntax highlighting, name completion, built-in help on hover, and syntax and include diagnostics while editing. Open project includes in the same editor session to use their unsaved contents.

Install the [VS Code extension](../editors/vscode/README.md) or the [Neovim runtime files](../editors/neovim/README.md). Point your editor at the `carmen` executable if it is outside your `PATH`. Hover over a built-in such as `range` to find its arguments and purpose. The CLI's `--functions` command searches the same catalog.

Run **Carmen: Try Expression in Project** in VS Code or `:CarmenEvaluate` in Neovim with the project entry open. The trial can use bindings defined in open, unsaved includes. It displays the result while leaving the score file available for editing. From a shell, `carmen --eval score.carmen 'my_motif |> transpose(7)'` evaluates against the saved entry and its dependencies.

For a musical expression, choose **Carmen: Audition Expression in Project** in VS Code or use `:CarmenAudition` in Neovim. In a shell, `carmen --audition score.carmen 'my_motif |> transpose(7)' preview.wav` writes the audible result. Longer previews use the first 12 seconds.

### LLM integration

Connect a compatible AI client to Carmen’s local MCP server.
Choose its standard input and output transport, set the command to the path to
your `carmen` executable, and pass `--mcp` as the only argument. Studio includes
the executable at `Contents/MacOS/carmen` inside its app bundle.

- `find_functions` searches Carmen’s function names, signatures, and descriptions.
- `check_score` evaluates a draft and checks whether its score can play.
- `compare_scores` reports written changes by bar and voice. Supply a movement
  name when comparing multi-movement scores.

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

Use `carmen --try counterpoint` to print an executable example. Save it to a file to change the domains and render another solution. In Studio, **Help → Function Lab…** opens editable examples with playback, a piano roll and notation.

To execute a Carmen script file, pass the filename as an argument to the `carmen` command:

```bash
carmen your_script.carmen
```

This will run the script and print any output to the console.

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

The [150-bar Return example](../examples/return-project/Return.carmen) keeps
the form in its entry file. It includes a section file that in turn includes
the phrase definitions. Run `carmen examples/return-project/Return.carmen`
from the repository to try it.

Carmen Studio's **Project Files** sidebar can display those links in include
order or show the physical folders. **Run Score** reads unsaved edits in
included files, and **Save** writes them to the project.

### REPL

If you run `carmen` without any arguments, it will start an interactive REPL session. This is a great way to experiment with the language, test musical ideas, or quickly evaluate expressions.

```bash
carmen
```

You can type Carmen code directly into the REPL and see the results immediately.

Press **Tab** after typing part of a function or variable name. Press **Tab**
again to list ambiguous matches and see function signatures. Enter
`\functions` to browse built-ins or `\functions rhythm` to search by name or
description. From the shell, use `carmen --functions rhythm`.

### Analysing a recording

Select a window in a mono or stereo PCM or float WAV. Specify a start time and window length in seconds, then the number of peaks to keep. Carmen estimates frequencies and levels, and prints a standalone score with a chord you can audition or reuse. Append `eighth-tone` or `quarter-tone` to fit the generated pitches to a 25-cent or 50-cent grid for engraving. The reported frequencies and levels retain the measured values.

```sh
carmen --spectrum bell.wav 0.25 0.5 6 eighth-tone > partials.carmen
carmen --export musicxml partials.carmen partials.musicxml
```

In **Function Lab**, select **Audio spectrum** to choose the WAV and see its detected peaks alongside the source. The analysis filters weak peaks and separates nearby peaks by the resolution of the window. Use a longer window when separating closely spaced partials.

Run successive windows with `carmen --spectrum-sequence bell.wav 0 0.2 0.25 16 6 eighth-tone`. The arguments after the file are the start in seconds, window length, step between windows, frame count, and maximum peaks per frame. The output stores each frame’s time and its `[track ID, Hz, dBFS]` records. A track continues when a nearby peak persists in the next frame. Chords follow the detected frequencies and selected pitch grid, dynamics follow peak level, and empty frames become rests. The generated tempo approximates the frame spacing as eighth-note durations. Use **Frames** in Studio’s Audio Spectrum to plot the tracks and hear the original range beside the derived score.

#### Compose from partial tracks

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

### Importing MusicXML

```sh
carmen --import-musicxml ensemble.musicxml > ensemble.carmen
```

Import a UTF-8 partwise `.musicxml` or `.xml` file, or a compressed `.mxl` archive, to create editable Carmen
source. The importer retains written pitches, chords, rests, independent
voices, basic clefs and keys, regular meters, opening pickups, playback tempos,
constant part transposition and a single General MIDI program per part. Numeric
metronome marks supply the tempo when playback tempo is absent. Named dynamics
at a unique compatible event onset keep their scope. Unsupported composite or unmeasured meters stop the
import with the affected part and measure. It joins adjacent tied notes and chords when their written
pitches match. Shared changes use a staff that has room for the change at that beat, so a note held by another player can keep sounding. Import messages report partial or interrupted ties and other
unsupported notation. Review grace notes, repeats and section layout against
the original before using the imported score for delivery.

### Importing MIDI

```sh
carmen --import-midi sketch.mid > sketch.carmen
carmen --import-midi --grid 16 sketch.mid > sketch-sixteenths.carmen
```

Import a Type 0 or Type 1 Standard MIDI File with ticks per beat. Each sounding track and channel becomes an editable part. Import keeps note attacks, key releases, attack velocities, sustain and other MIDI controllers, bends, program changes, tempo and meter. Carmen infers chords and voices from overlapping notes. The first command keeps the original tick positions as exact fractions. `--grid 16` rounds attacks and releases to sixteenths and gives every note at least one grid step. Use `--grid 12` for eighth-note triplets or another number from 1 to 128 for that many steps per whole note. Controller, bend and program timings keep their original positions.

In Studio, choose **File → Import MIDI…** and pick **Original Timing** or a grid. Review the result in piano roll or notation and save the draft as `.carmen`. For engraving, choose a grid that matches the shortest notes you want to write. Hear the channel automation through Studio’s MIDI output or export to your DAW. Use MusicXML to bring in already engraved notation.

#### Edit MIDI expression

Edit `@midi_event` declarations at the start of a part. Each has a part-relative offset in whole notes, then a message. Use `"cc"` with a controller and value from 0 to 127, `"bend"` with a signed MIDI bend from −8192 to +8191, or `"program"` with a General MIDI program from 1 to 128. For example, `@midi_event (1/8, "cc", 11, 96);` sets expression at an eighth-note offset. Sustain works through CC 64 and written note durations still follow the key releases. [Pedal and Bend](../examples/expressive-midi.carmen)

Carmen applies channel messages before simultaneous note events on export. Keep channel-wide pitch automation and independently tuned notes in separate parts. The importer reports pressure, system-exclusive messages and channel data it cannot associate unambiguously with a written part.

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
use the lightweight built-in sound. Keep the `.sf2` files with the score
when moving or sharing a project. Missing banks and programs report an error
when Carmen prepares the audio.

### Exporting Scores

Carmen can export your compositions to various formats. The `--export` flag is used for this purpose.

The general syntax is:

```bash
carmen --export <format> <input_file> [output_file]
```

- `<format>`: The desired output format. Currently supported formats are:
    - `text`: A plain text representation of the score.
    - `lilypond` or `ly`: The LilyPond sheet music format.
    - `midi` or `mid`: A Type 1 MIDI file with named part tracks, tempo, and meter.
    - `musicxml` or `xml`: Editable MusicXML 4.0 notation for a single movement.
    - `wav`: Stereo Float32 audio at 44.1 kHz from the built-in renderer.
    - `cue-sheet`: CSV with cue starts, rehearsal marks, exact musical positions, elapsed time, and picture timecode where defined.
- `<input_file>`: The Carmen script that generates the score.
- `[output_file]`: (Optional) The path to save the exported file. If omitted, the output will be printed to the standard output.

**Examples:**

```bash
# Export a score to text format and print to the console
carmen --export text my_score.carmen

# Export a score to a LilyPond file
carmen --export lilypond my_score.carmen my_score.ly

# Export named part tracks and the shared clock
carmen --export midi my_score.carmen my_score.mid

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

MusicXML preserves written spelling, chords, rests, clefs, standard key signatures, meter and tempo changes, parallel voices, tuplets, and ties created when a note crosses a barline. The exporter reports unsupported custom key signatures and rhythms outside its exact timing grid. MusicXML exports one movement per file. With `--movement N`, movements are numbered from 1 in score order, including a standalone timeline if it comes before the named movements. MusicXML and MIDI movement exports start at local time zero and retain inherited score settings. Cue sheets retain their position in the complete score. LilyPond can engrave the complete score in one file.

#### Programmable synthesis

At the start of a part, use `@harmonics` to set the starting amplitudes and `@synth (attack_ms, decay_ms, sustain, release_ms, target_harmonics, lowpass_hz)` to shape an instrument. The target amplitudes are reached progressively over each note. Use an empty target to keep the original harmonic balance. The envelope runs within the note’s sounding duration. The low-pass setting attenuates harmonics above the cutoff. Use zero for the dry signal.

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

Render the dry and filtered takes of [Harmonic Envelope](../examples/harmonic-envelope.carmen) from the same score. Studio playback, Studio WAV delivery, and CLI WAV export use the same renderer. MIDI playback uses the receiving instrument.

```sh
carmen --export wav harmonic-envelope.carmen Dry.wav
carmen --set filtered=1 --export wav harmonic-envelope.carmen Filtered.wav
```

#### Print layouts for scores and parts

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

For text, LilyPond, MIDI, or MusicXML export, `--part N` selects a player by its one-based position in the movement. Supply `--movement M` when the score has multiple movements. The isolated part keeps the shared meter, tempo, rehearsal marks, and silence through the end of the movement. The [Reading Session example](../examples/print-layout.carmen) has an A3 full score, an A4 flute part, and a Letter cello part.

```bash
carmen --export lilypond examples/print-layout.carmen score.ly
carmen --export lilypond --part 2 examples/print-layout.carmen cello.ly
```

#### Heading fonts for scores and parts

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

These commands are available in Carmen 0.3.1 and later.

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

### Trialling named controls and preparing a revised handoff

These commands are available in Carmen 0.3.1 and later.

```sh
carmen --set answer_interval=3 --export midi examples/controls-study/Study.carmen answer-3.mid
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
