# Compose Countercurrent in Carmen Studio

Write a twelve-bar flute and cello duet. Save a first reading, change the
flute’s rhythm against a fixed cello pulse, and deliver the result.
The finished score is under **File → Open Example → Countercurrent**.
[Studio user guide](studio_guide.md)

## Write the first bar

Choose **File → New Score**. In the empty part, type `1/4 g4;` or choose
**Insert Notes** (⌥⌘N) to enter a quarter-note G4. Press **⌘Return** to run
the score and **⇧⌘P** to hear it.

Name the part **Flute**. Define the theme above the score and use
`theme;` in the part in place of the single G4. If you prefer to paste a
complete draft, replace the new score with this.

```carmen export
let theme = [1/4 g4 p, 1/4 a4, 1/4 c5, 1/4 b4];

score "Countercurrent" {
    @tempo 96;
    @time_signature 4/4;
    timeline {
        part "Flute" { theme; };
    };
};
```

Run and play. You should hear four even attacks in one bar. The pitches
spell G–A–C–B in rising then falling order.

To change the opening sound, use the piano-keys menu beside the player in
**Parts**. [Choosing an audition instrument](studio_guide.md#choosing-an-audition-instrument)

## Give the flute an answer

Below the theme, type `let answer = theme |> with_rh` and press **Tab**
to find `with_rhythm`. Complete the line as
`let answer = theme |> with_rhythm([1/8, 3/8, 1/8, 3/8]);`.
The four durations total one whole note, so the answer fills the same bar
as the theme. The pitches and dynamics stay the same while the longer
notes shift the rhythmic emphasis.

Build an **Opening**, **Answer** and **Return**, four bars each. Add a
**Cello** part in bass clef to play a steady pulse across all twelve bars.
Here is the complete draft.

```carmen export
let theme = [1/4 g4 p, 1/4 a4, 1/4 c5, 1/4 b4];
let answer = theme |> with_rhythm([1/8, 3/8, 1/8, 3/8]);
let pulse = 1/4 [c3, g3, c3, g3];

score "Countercurrent" {
    @tempo 96;
    @time_signature 4/4;
    timeline {
        part "Flute" {
            @rehearsal "Opening";
            theme; theme; theme; theme;
            @rehearsal "Answer";
            answer; answer; answer; answer;
            @rehearsal "Return";
            theme; theme; theme; theme;
        };
        part "Cello" {
            @clef "bass";
            pulse; pulse; pulse; pulse;
            pulse; pulse; pulse; pulse;
            pulse; pulse; pulse; pulse;
        };
    };
};
```

Run the draft, then choose **Score → Go to Bars… → Form Outline → Answer**
to select bars 5–8. Turn on **Loop** and solo the Cello in **Parts** to
hear the four quarter notes in each bar. Turn off solo and hear the
alternating short and long notes against that pulse. At 96 quarter notes
per minute the four-bar Answer lasts ten seconds.

## Compare two readings

1. Save the source as `Countercurrent.carmen`. With the Answer selected,
   choose **Pin Take A**.
2. Change the duration list to `[3/8, 1/8, 3/8, 1/8]` and run again.
   The answer still fills four bars. Switch A and B to hear which
   flute notes now line up with the cello.
3. Choose **Analysis → Changed Bars**. Only the flute rhythm in bars
   5–8 should appear. Choose **Takes → Name and Save Comparison…**,
   name the takes **Reading** and **Revised**, and save the pair.
4. Reopen the `.carmencomparison` file. Choose **Takes → Edit Revised
   as Draft** and try `[1/4, 1/8, 3/8, 1/4]`. Run and select **Draft** to
   listen. The saved takes remain available. Use **Replace Revised with
   Evaluated Draft** if you want to adopt the new reading.

The bundled **Countercurrent Comparison** is another study based on the
duet. It changes only bars 5–6, while this walkthrough changes all four
uses of the shared answer. [Saved takes and comparisons](studio_guide.md#saved-takes-and-comparisons)

![Studio piano roll with a cyan flute line above the cello's even blue quarter notes in bars 5 and 6.](figures/countercurrent-piano-roll.webp)

*The bundled two-bar comparison. The flute's note lengths change over the cello's steady pulse.*

## Deliver the duet

1. Select the take you want to deliver. Use **Clear Range** in the transport,
   then restore the full mix in **Parts**.
2. In **Notation**, choose **Instant (Built-in)** from the renderer menu.
   Once the duet appears, choose **File → Print…**, then **PDF → Save as PDF**.
   In **Full Score**, choose the movement, then **Flute**. Click the up-arrow
   button (**Export this player’s PDF**). Repeat for **Cello**. No LilyPond
   installation is needed.
3. Choose **Export → WAV · Current Audition…**. Listen for both players
   and all three sections.

For the engraved layout shown below, [install LilyPond separately](studio_guide.md#notation-and-export).
Choose **Export → PDF · Full Score…**, then **PDF · Player Part** for each player.
Check the player names, rehearsal marks and final thin–thick barline.

![Countercurrent flute part marked Opening, Answer and Return, with a final thin–thick double barline.](figures/countercurrent-flute-part.webp)

*The flute part has the same rehearsal labels as the source and ends with a final barline.*

With LilyPond installed, **Export → Deliver Movement…** packages the printed
parts, editable notation, MIDI, reference audio and aligned stems.
[Delivery reference](studio_guide.md#cue-sheets-and-delivery)
