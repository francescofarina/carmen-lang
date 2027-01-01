# Carmen Studio User Guide

Carmen Studio is a macOS workspace for writing a score, listening to
revisions and preparing parts. An installed preview can open all three
manuals from **Help** offline. **Carmen Studio → About Carmen Studio**
shows the bundled engine version.

## Start a score

1. Choose **File → New Score** and type `1/4 g4;` in the selected part.
2. Press **⌘Return** to run it and **⇧⌘P** to listen.
3. Press **⌘S**, choose a folder and save the source as a `.carmen` file.

The [Countercurrent walkthrough](studio_first_piece.md) builds that note
into a flute and cello duet. To explore an existing score, choose
**File → Open Example → Bach · BWV 269** and run *Aus meines Herzens Grunde*.
Solo a voice in **Parts** or use **Notation** to read the four lines with the
opening repeat written out. **Return (150 bars)** is a longer project for
twelve parts with shared source files.

## Settings

Choose **Carmen Studio → Settings…** (⌘,). Under **Appearance**, set the
**Color theme** to **System**, **Light**, or **Dark**, and choose the **Source
text size** used by the score editor and Function Lab. Studio remembers both.
Under **Audio**, configure **Default Sound** (bundled GeneralUser GS SoundFont
with 287 General MIDI presets, or built-in synthesis), **Concert Reverb**
(wet mix and room size), and **Stereo Stage Width**.
Under **Notation**, set the default heading font or choose a separately
installed [LilyPond executable](#notation-and-export).
Choose **Carmen Studio → Check for Updates…** to check for newer preview
releases on GitHub.

## Editing and playback

Double-click a `.carmen` source file in Finder or choose **File → Open…** (⌘O). You can keep multiple scores open at once: **File → New Score** (⌘N) and **File → Open…** open separate windows (or bring an already-open score forward), and the **Window** menu switches between them. The editor shows line numbers, highlights Carmen syntax with ligatures, bracket matching, auto-closing pairs, and inline inlay hints (Forte labels and phrase durations), and supports **Edit → Find** (⌘F), comment toggle (**⌘/**), and whole-UI zoom (**⌘+** / **⌘-** / **⌘0**). Live diagnostics highlight errors as you type; press **⌥⌘.** for Quick Actions (missing semicolons, typo replacements, refactors, and formatting) and **⌃⌘J** for Go to Definition (including jumping into `include`d files). Drag the dividers to resize the file browser, source, score or inspector. Use the window toolbar to switch between **Piano Roll** and **Notation**, toggle the **Inspector**, or run and open scores; the **View** menu also toggles panels and focuses the source editor.

Press **⌘K** to open the Command Palette. Type a command or an example name, use **↑** and **↓** to select a result, then press **Return**. Try `function lab` or `instrument study`. Press **Escape** to return to your previous focus. The same commands remain available in the menus.

Type part of a name, for example `with_pi`, then press **Tab**. One match completes the name and several matches open the completion popover. Inline signature help updates the active parameter as you type call arguments. Tab still indents when there’s no match. Use the **Complete Name** button above the editor or **Edit → Complete Name** (⌃⇧Space) to browse from an empty cursor position. Completion includes built-ins, your variables and functions, and declarations from the project’s includes. It works before running the score.

Rest the pointer on a built-in name such as `range` or `with_rhythm` to read its parameters and purpose. You can also place the cursor on the name and choose **Edit → Show Function Help** (⌃⇧K). Studio includes a `carmen` command inside the app bundle at `Contents/MacOS/carmen`. Point an external editor to that executable with `--lsp` for completion, hover help, and syntax diagnostics. [Language server setup](language_manual.md#editor-integration)

**Return** keeps the current line’s indentation and adds a level after an opening brace, bracket or parenthesis. Between matching delimiters it creates an indented line for you to type on. Typing a closing delimiter on its own line aligns it with the opener.

Use **Run Score** (⌘↵) to evaluate your edits and **Play** (⇧⌘P) to listen. In the entry file, **Run Selection** (⌥↵) evaluates the selected top-level expression with preceding definitions in scope. With nothing selected, it runs the current line, or the whole score on a blank line or one starting with `//`. A musical result plays as a temporary excerpt. **Return to Score** restores the earlier range, mix and zoom. Non-musical values appear beside the last playable result.

Use **Layout** above the score to switch tasks. **Compose** puts project
files and source beside notation. **Arrange** shows the piano roll, velocity
and Parts. **Sound** opens Spectra for the active player and shows score
automation below the roll. **Perform** brings up Parts and the Live Coding
Console. Each layout remembers its divider positions in this window.

With **Loop** off, **Play** normally starts at the playhead. If it is past
the range's last audible note, playback starts at the beginning of that range
when it contains audible music.

Place the source cursor at a musical statement and choose **Insert Notes** (⌥⌘N). Type pitches, select notes on the treble staff, or choose a connected MIDI input. With **Enter as a chord** off, try `(c4, e4, g4) d4 ~`. The chord, note and rest each last the selected duration. Remove rests before turning it on to combine all pitches into one chord. Choose **Insert** to make one undoable edit. **File → Open Example → Technique Exercises → Multi-movement Rehearsal** demonstrates recurring players and labeled form.

### Import an existing arrangement

Choose **File → Import MusicXML…** for an editable draft from a partwise
`.musicxml`, `.xml` or compressed `.mxl` file. Inspect the imported draft
in **Notation** and check any warnings against the original part and
measure. Pay particular attention to repeats, grace notes and ties within
chords. [MusicXML import reference](language_manual.md#importing-musicxml)

Choose **File → Import MIDI…** to edit a DAW clip or arrangement. Use **Original Timing** to preserve recorded attacks and releases or choose a grid under **Note Timing** for cleaner notation. Studio’s built-in audio follows program changes at note attacks. Use a MIDI output or a DAW to hear imported pedals, controllers and bends. You can edit them as `@midi_event` declarations in the Carmen source. [MIDI import reference](language_manual.md#importing-midi)

Choose **File → Import Audio…** to draft an editable grand-staff piano score from a polyphonic recording (WAV on all desktop platforms; MP3, M4A, AAC, AIFF, and FLAC on macOS via `afconvert`). Pick a quantization **Grid** (defaulting to sixteenth notes) and an estimated **Tempo** in BPM. Studio detects pitched onsets and opens the draft in the editor—always review pitches, pedaling, and voicing before engraving. [Audio import reference](language_manual.md#importing-audio-draft)

### Choosing an audition instrument

Use the **Audition output** menu in the transport to send playback to
**Studio Audio** or a connected MIDI destination. Studio Audio ships with the
bundled GeneralUser GS SoundFont (287 General MIDI presets) and applies the
**Default Sound**, **Concert Reverb** (wet/room), and **Stereo Stage Width**
settings from **Settings → Audio**. `@midi_program` selects a preset and common
names such as `@instrument "Cello";` select a fallback. Open **Instrument
Study** to compare the same phrase on piano, pizzicato strings, cello and flute.
Choose **Virtual MIDI · Carmen Studio Out** or a connected destination to
send program and controller data. Studio sends the program in effect at
the audition start, then each change before the end of the range.

Run the draft, then open **Parts** in the piano-roll inspector and click the
piano-keys button for a player. Pick a built-in instrument such as Cello or
Flute directly from the menu, even before the first Save. The choice updates
the part's opening General MIDI program and preserves its notes, transposition,
and later program changes. With Spectra or an Audio Unit, the menu says
**MIDI Program Only**. Remove any assigned SoundFont preset before changing
the program on those parts.

For a custom sampled sound, choose **SoundFont Preset…**, open a `.sf2` SoundFont,
pick a preset by name, and click **Apply**. If the score is untitled, Studio
first asks where to save it. It uses an existing bank inside the score folder
or copies an external bank into `SoundFonts` beside the entry file.

To host a third-party instrument, assign an **AUv3** plug-in to any part from
the same menu. Studio auto-opens the plug-in's native resizing window, defaults
to **MIDI Channel 1**, provides per-part **gain/pan** and **articulation
keyswitches**, and persists the rig in a `.carmen-studio.json` sidecar file
beside the score. Studio mixes hosted instruments with the other players’
sounds in WAV exports and aligned delivery stems.

Save the score to keep SoundFont or program choices in its Carmen source.
Choose **SoundFont Preset… → Remove SoundFont** to restore the part’s
underlying sound. An assigned Audio Unit takes precedence over the preset
in Studio Audio, WAV exports and delivery stems.
The preset stays with that player in the selected movement when you reorder the
parts. Keep SoundFonts in the project folder when moving the score. Save
comparisons alongside the score to share the same banks. [SoundFont declarations](language_manual.md#auditioning-with-soundfonts)

### Shape a sound with Spectra

Give two players the colour of one recorded note without changing their
pitches or rhythms. To try the example’s [Spectra patch](language_manual.md#programmable-synthesis)
without a recording, skip steps 2 and 3.

1. Open **File → Open Example → Technique Exercises → Carmen Spectra · Reflected Light**.
   Run it, listen with **Studio Audio**, then choose **Layout → Sound**.
2. In **From Audio → Choose Audio…**, open a local mono or stereo file
   (8–192 kHz). Set **Start** and **Duration** to isolate 0.2–4 seconds of
   one steady note, including its attack and fade. Click **Hear Segment**.
   To specify the fundamental (50–2000 Hz), turn off **Detect pitch**.
3. Click **Fit to Preview**. Compare the measured outlines with the fitted
   bars and check the warnings. **Harmonic energy** estimates the share of
   sound explained by harmonics, not the accuracy of the fit. You get two
   spectra and an envelope, keeping connections and lanes. Chords, noise
   and pitch bends won’t carry over.
4. Toggle **Play Note** (⌥Space) and vary pitch, length and velocity. This
   loops one mono note from score time zero at 120 BPM, independent of the
   playhead. In **Panel**, lengthen **Attack** and move the second **Target**
   bar to hear the octave fade in or out. Drag or focus the bars and use ←/→ to
   select and ↑/↓ to adjust. In **Matrix**, vary **LFO → Morph** depth and
   rate below the grid. Click a cell to connect or disconnect it.
5. Inspect the proposed expression in **Source**. **Cancel** discards the
   preview. Confirm **Apply to All Uses…** to change `glass` for both players.
6. Below the roll, choose **Cutoff** under **All uses · Instrument**.
   Select the point at `5/4`. Press **Return** or click the pencil,
   try `800` Hz, then **Audition** to hear
   that part near the point. **Apply** and confirm the shared edit. Play the
   score to hear both parts darken.
7. Save as `Light.carmen`. Reopen and run it or use
   `carmen --export wav Light.carmen Light.wav`. The score stores the
   instrument values, not the recording.

Click to add a point or drag on a 1/384 whole-note grid. Use **+** to
start at the playhead or the pencil to enter an exact fraction. **Source**
locates the definition; **Use**, when shown, takes you to the reference.

**Converting an existing sound?** If Spectra can represent the sound
exactly, conversion alone preserves every audio sample. If the part sets
only `@harmonics` or only the six-field `@synth`, the proposed patch may
approximate settings supplied by the instrument program. Try different
pitches and dynamics: tone and loudness can change. For an approximation,
automation stays locked until you confirm **Replace Sound** in Spectra.

**Preview only?** Run the current single-file draft, not a selection or a
saved take, then reopen Spectra. Edit formulas, expressions containing
comments, included files and generated parts in source or through their
[named controls](#trial-a-change-in-the-draft).

**Hear a different instrument?** Spectra overrides the default SoundFont,
but an explicit preset locks the patch. **Remove SoundFont** restores
Spectra without changing the patch. If an Audio Unit is still assigned,
use **Audio Unit (AUv3) → Remove Audio Unit** to hear the patch in Studio
Audio. External MIDI plays the receiver’s sound. The CLI uses the score,
not Studio’s plug-ins.

### Edit one answer

1. Open **File → Open Example → Technique Exercises → Independent Gestures**.
   Choose **Studio Audio**. Below the piano roll, select **Echo** and open
   the expression lane menu. Under **This phrase**, choose the first
   **Light** entry. The shaded phrase starts at bar 2, beat 2, with a rest.
   Or in the **Instant (Built-in)** or **LilyPond** preview under **Notation**,
   click the first *bloom* diamond above Echo at the start of bar 3.
2. If needed, use ←/→ to select the point at local time `3/4`.
   Press **Return** or click the **Edit Point** pencil, set
   **Value** to `0.25` instead of `0.9`, then choose **Audition**. This
   plays Echo near the point without changing the draft.
3. Choose **Apply** and confirm **Make this phrase independent?** Play
   from the beginning. Only the first answer changes. Its notes still
   come from `answer`; the second answer still uses `bloom`. One **Undo**
   in the source editor restores the link. Run the draft again.

To soften **all of Echo**, choose **Add player lane → Gain**. Use **+**,
enter local time `0` and value `0.6`, then **Apply**. The lane now appears
under **This player**. Its clock starts after Echo’s `@offset`, not at the
first note of each phrase. Delete its last point to remove `@automation`.
**All uses · Instrument** edits the shared patch in score time instead.
This example selects **Colour** and **Light** for print. To show the new
gain lane too, open [Notation → Timbre…](#print-a-timbre-gesture), select
Echo, check **Gain** and apply.

To create a phrase gesture, start in source. For example, replace the first
`bloom;` with `answer |> automate("macro.light", [(0, 0.2), (1, 0.8)]);`
and run the score. Keep at least one point or remove the wrapper in source.
The lane editor needs a current single-file draft with literal points.
Computed or commented points, indirect repeats, retimed gestures, included
files and frozen takes are read-only there.
[How local controls work](language_manual.md#shape-one-player-or-phrase)

### Play a modular instrument

1. Open **File → Open Example → Technique Exercises → Spectra Modular · Lanterns**.
   Run the draft, choose **Studio Audio** and open **Layout → Sound**.
   In **Panel**, select the saw (`air`) and find **Detune**.
2. Click **Play Score** (⌘Return) and move **Detune** while the opening
   chord sounds. Try **Loop** and move **Light** to change the blend and
   filter together. Choose **Return to Automation** (⌥⌘R) to hear the
   written Light lane again.
3. In **Modular**, follow the round audio jacks from `body` and `air`
   into `blend`. The diamond control jacks connect `breath` to the filter cutoff.
   Try **Add → LFO** and connect its output to `blend.balance`. Drag,
   click two matching jacks or use **Cable**. Connecting to an occupied
   input replaces its source. Click a cable to adjust depth or disconnect.
4. In the inspector, choose **Macros → Add Macro → Map Parameter…**.
   Map `echo.mix` and `echo.feedback`, then try the new control in **Panel**.
5. Choose **Source → Edit Expression** to edit the complete patch tuple,
   including lanes, without `@synth` or a trailing semicolon. Choose
   **Use in Preview** to validate the literal. Edit formulas in the score editor.

**Panel**, **Matrix** and **Modular** edit one instrument. Panel exposes
the rack’s macros and module controls. Matrix adds per-note modulation.
Connect a **Spectra** module to hear the Panel harmonics or a **From Audio**
fit. The **Spectra Modular · Prism** example in the same menu uses a
plucked string, wavetable and grains instead. Use **Play Score** to hear
its stereo pan. [Module ports, ranges and examples](language_manual.md#spectra-modular)

**Play Score** previews the selected part dry in the current passage.
Studio’s room effects and mix limiting may differ from normal playback.
Other parts using the same sound stay unchanged until you confirm
**Apply to All Uses…**. If the score is already playing, choose **Hear Live**.
The player must be audible and free of SoundFont and Audio Unit overrides.
If a patch switch misses its cue, stop and replay.

**Base** marks a control with a patch lane. Moving it during playback
latches a live override. Stop or use **Return to Automation** to release
it. Editing the base value alone leaves the lane in charge on replay.
MIDI Reset All Controllers (CC 121) releases overrides for controls
mapped to that channel.

#### Play the preview from a MIDI keyboard

1. In Spectra, choose your keyboard under **MIDI Input**. Use the refresh
   button if you just plugged it in. To play from a DAW, select **Carmen
   Studio In** and send notes there. This picker also sets the workspace’s
   **MIDI Control Input** for controllers and clock.
2. Click **Play Keyboard** and wait for **Live · all channels**. Play softly,
   then hold a chord and move a macro, module control or Panel cutoff.
   This stereo preview uses the current controls, not the score’s automation,
   playhead or instrument routing. It stops score, test-note and segment
   playback. It never enters notes in the score or records a take.
3. Use **Panic** to silence all channels and clear sustain while staying
   live. **Stop Keyboard**, changing or disconnecting the input, closing
   Spectra or starting another audition stops the keyboard.

Velocity and sustain (CC 64) work across up to 32 voices, fewer for
resource-intensive patches. Note-offs release repeated keys oldest first
on their channel. All Sound Off (CC 120), Reset All Controllers (121)
and All Notes Off (123) also act per channel. Rewiring a patch clears
held notes when the new sound is ready. An invalid edit leaves the
previous sound playing.

Try **File → Open Example → Technique Exercises → Spectra Modular · Two Hands**.
**Alternate** switches the mixer between two sounds on successive attacks.
Notes starting together in the score share a turn; on MIDI, only notes
with the same nonzero timestamp share one. Held notes keep their turn.
Lower **Contrast** toward zero to blend the sounds instead.

#### Record a control gesture

Recording writes instrument lanes. To change one player or one occurrence
without editing a shared instrument, [use the expression lane](#edit-one-answer).

1. To use a MIDI knob, choose a parameter under **MIDI Learn**, then send
   a 7-bit CC (0–119) to **Carmen Studio In** or use the **MIDI Control Input**
   selected in the Live Coding Console. Studio learns the channel and CC
   number for this preview only. Move the knob again to change the parameter.
2. To record the Panel cutoff, enable **Low-pass filter** first. Arm
   **Record**, start **Play Score** and move a macro, module parameter or
   cutoff. Stopping, seeking, muting or reaching the first loop boundary
   ends the pass. Muting keeps the take and MIDI assignments.
3. **Keep Take** updates each touched lane in the preview from its first
   change to the end of the pass. **Discard** drops the recorded points
   without resetting the controls. Finish the take before rewiring the rack.
4. Choose **Apply to Part** or confirm **Apply to All Uses…**. Inspect the
   resulting lanes below the roll or **Undo** the edit in source. Save
   the score to replay the same curves without the MIDI device. CLI WAV
   export renders the saved patch and lanes, not temporary overrides.

Recorded values hold between moves, with transitions of one grid tick
(1/384 of a whole note). Extra points preserve the curve on either side.
They count toward the 1,024-point limit per lane. If the take won’t fit,
discard it and record a shorter pass.

#### Print a timbre gesture

Open **File → Open Example → Technique Exercises → Ember · Distortion 4×
(drive4x)**. Switch from Piano Roll to **Notation**. In **Timbre…**, choose
**Performance** for expressive words or **Technical** for values. Ember
starts in **Technical**.
Above the high A6, **Drive** reaches 8 × and **Mix** reaches 100%.

In either Studio preview, **Instant (Built-in)** or **LilyPond**, click a
diamond above the staff to select that point in the lane below the score.
If points overlap or the printed contour omits a point, use **Timbre… →
Edit a gesture…** to choose the exact occurrence and time. Press **Return**
or click the **Edit Point** pencil to open the precision editor. Change the
time or value and choose **Apply**. For a [repeated phrase](#edit-one-answer),
confirm **Make this phrase independent?** to detach only the selected use.
One **Undo** in the source editor restores the original. Exported PDFs show
the contours without Studio’s editing links.

1. Open **File → Open Example → Technique Exercises → Timbre Notation ·
   Lanterns**. Run the draft and select **Notation → Instant (Built-in)**.
   Above the held chord, **Light** changes the filter and mixer together
   while **Echo** changes the delay independently. The parenthesis at bar
   2 tells you which way each control is moving, without adding an attack.
2. Click a diamond on either contour to open its automation lane.
   Edit the point and choose **Apply**. The page follows the new score; **Undo**
   in the editor reverses that edit. Click **Open Spectra**, or open
   **Layout → Sound**, then choose the **Notation** tab in Spectra.
3. Switch from **Performance** to **Technical** to see values and control
   mappings, or **Off** to hide both rows. Use the arrows to put Echo
   first. Try changing its printed name or role, or uncheck it to hide
   just that row. Choose **Apply to Part** or confirm **Apply to All
   Uses…** for a shared instrument. None of these settings changes the
   sound or assigns a MIDI controller.
4. In Instant, choose **File → Print… → PDF → Save as PDF**. You can
   also select one player and export that player’s PDF. Neither needs
   LilyPond. For an engraved edition, the same settings travel with
   **Export → LilyPond…**.

**Older score with no contours?** Run the draft. In **Notation**, choose
**Timbre…** beside the score selector and pick the player. Switch from
**Off** to **Performance** or **Technical**, check the rows you want and
choose **Apply**. Confirm **Apply to All Uses** for a shared patch.
You can also add `notation = "technical"` inside `spectra(...)` in source.
A static patch needs a written gesture before there is anything to draw.

With no fixed selection, notation follows instrument, player and phrase
lanes. **Performance words** label the original point times: from score
start for the instrument, player entrance for `@automation`, or each
phrase start for `automate`, before retiming. Words are shared by
parameter; editing one occurrence’s values does not change the words.
Hiding a row or choosing **Off** keeps its annotations and playback.
[How to read continuations and gaps](language_manual.md#timbre-notation)

#### Reuse a sound

- On this Mac, choose **Modular → Patches → Save Local Preset…**.
  Use **Recall Local Preset… → Recall into Preview** to try it in another
  score. **Manage** lets you rename, replace or delete a local preset.
- To share a sound, use the folder menu **Instrument File → Save Instrument…**
  and **Load Instrument…**. Load a UTF-8 `.carmen` file up to 1 MiB with
  one literal `let` definition and no lanes, not a playable score.

Both methods save the Panel, Matrix, rack and macros without score lanes or their notation.
Loading replaces unsaved sound edits in the preview and keeps the
destination’s automation. Studio refuses a sound if the lanes no longer
fit, for example if `macro.light` is missing. The built-in racks under
**Patches** change only the rack, keeping your Panel sound. Apply to
write the preview to the score or **Cancel** to leave the score alone.

## Passage navigation

The form ruler above the score shows movements, rehearsal sections, the audition range and the visible piano-roll window. Click a section or choose it from **Form** to select it. Drag across the ruler to scroll the piano roll. Orange ticks mark written changes when viewing one of the two compared takes.

Drag horizontally in the piano roll to choose an audition and analysis
range, or use **Range…** (⇧⌘R) for precise positions. The range fields count
quarter notes from the start of the entire score. Enter **1** to **2** for
the first quarter note. The end is exclusive. Choose **Clear Range** in
the transport to return to the complete audition.

Click the beat grid to seek. The transport shows the current bar and beat,
and the score header shows the active take and passage. Use **Fit**,
**32 beats**, **8 beats** or **2 beats** to change the visible window.
Use **Loop** and **Mute** or **Solo** in **Parts** to check how parts interact.

Use **Go to Bars…** (⇧⌘G) to choose a named movement and an inclusive bar range. Studio zooms the piano roll to the passage and shows its parts, using the movement’s meter. You can do this while editing a nested file or viewing notation. Re-running the score, switching takes or reopening a saved comparison resolves the same named movement and local bars again. **Run Score**, **Run Selection** and opening saved comparisons evaluate in the background. **Cancel Run** keeps the last valid take available for audition and export.

Place `@rehearsal "Development";` in a part or staff at a musical position. Choose **Go to Bars… → Form Outline** to select that section through the following mark or the end of its movement. Studio follows the movement and mark names through insertions, reordered movements and take changes.

## Saved takes and comparisons

Choose **File → Open Example → Countercurrent Comparison** to hear bars 5–6 of the
duet in two versions. Switch between **Original** and **Revised**. Only the
flute rhythm changes. The example opens as an editable copy. Choose **File →
Save** to keep your own comparison. If you downloaded the comparison from the
website, double-click the `.carmencomparison` file in Finder.

Choose **Pin Take A** to hold the evaluated score temporarily. Edit the
source and use **Run Score** to create Take B. Switch takes to audition the
same range and mix. Saving a `.carmen` file keeps only the draft. If the
status reads **Comparison unsaved · Source saved**, the pair is still
temporary.

Use **Takes → Name and Save Comparison…** to keep both evaluated sources
and the draft in a `.carmencomparison` file. With only A pinned, cancel
the close prompt and run a revision to make B. With both takes available,
you can also choose **Save Comparison…** when closing.

Reopening selects Take B unless only A contains the saved bars or section.
**Run Score** updates **Draft**. Use **Takes** to edit a checkpoint as a
draft or replace it with the evaluated draft. Save the comparison again
after replacing a take.

Matching players in the same order let both takes share the range, mix and analysis part. A shared range set in beats stops at the end of the shorter take. If Studio adjusts an older comparison’s range, save to keep the correction. **Go to Bars…** and named rehearsal sections resolve separately in each take, even across different part layouts.

Save comparisons that use project files beside the entry or in a folder that contains it. A self-contained comparison can go in another folder. Studio omits the original path in that case.

## Project files and recovery

Save a source entry before adding `include "Sources/theme.carmen";` on its own line. Studio reloads shared source on each Run, and a comparison embeds the exact source used by each evaluated take. Move the folder with relative paths intact to continue drafting there. An approved comparison can still be played and exported with its included files missing.

The **Project Files** sidebar has two views. **Includes** follows the order and nesting of each `include` statement and marks broken links. **Folders** shows Carmen source files where they live on disk. Click a file to edit it in the source pane. **Run Score** evaluates the entry with all current edits, and **Save** writes the edited project files.

With a comparison open, **Save** writes the draft to the comparison and saves edited includes in place. If an edited include changed on disk, choose **Save Project Copy…** outside the original project folder to keep both versions. Studio opens the copy with your nested edits, comparison and instrument setup. **Reload from Disk** discards your edits to that include.

If one file fails during a project save, Studio restores earlier writes from that save and keeps your edits open for retry. Studio names any file it could not restore. Check that path and **File → Show Saved Versions** before retrying.

In the multi-file *Return* example, `Return.carmen` includes `Material/Sections.carmen`, which includes `Phrases.carmen` from its own folder. Edit a phrase and run the score to update every part that uses it. The first **Save**, or **File → Copy Return Project…**, creates a writable project folder with your edits.

Studio keeps Audio Unit assignments, MIDI channels and mappings, mixer settings and scenes in a separate file next to the score. Save after changing them. Keep the file ending in `.carmen-studio.json` with the score when moving it. If Studio cannot read the settings or they changed on disk, use a new filename to keep both setups.

Give a part a stable ID such as `@player "Wind 1";` so its Audio Unit, channel, keyswitches, volume and pan follow it across renames, reordering and take changes. Without an ID, Studio matches by part name. Name movements to distinguish recurring players. If there’s no unique match, Studio retains the settings without assigning them by position.

After an interruption, Studio tries to recover each window’s draft, pin,
last valid run and audition settings. Recovery is local, not a saved
comparison. Closing normally clears it. If the original file changed
externally, save the recovered draft to a new file. **File → Show Saved
Versions** opens earlier versions for the active window.

## Analysis and note source

The score inspector offers quick-tabs (**Parts**, **Rhythm**, **Tuning**, and **3D Space**) alongside a categorized **More** menu grouped into **Score**, **Listening**, and **Structure**. Open **File → Open Example → Technique Exercises → Pitch-Class Analysis**, then run the final
line, `reflection |> ic_vector()`, with **Score → Run Selection**. The
result `[1, 1, 1, 1, 1, 1]` means each interval class occurs once.

For pitch classes taken from sounding music, open **Bach · BWV 269**,
choose a passage with **Go to Bars…**, and open **Pitch Classes**. Select
a voice to compare its pitch classes, prime form, and interval-class
vector with another passage or take.
[Pitch-class set reference](language_manual.md#other-constructs)

### Rhythm and tuning

Open **Analysis → Rhythm Alignment** to compare up to four voices over the current passage in the score inspector. Orange marks show exact coincidences between at least two selected voices. Click the plot to loop a beat, or open **Exact onsets** to read the fractions and loop a shared attack by keyboard. **Export CSV…** saves the displayed take, passage and lanes with exact score-relative onset fractions and shared-attack flags. If a selected voice disappears or becomes ambiguous across takes, choose the voice again before exporting.

Switch to **Beat Wheel** in Rhythm Alignment to read one beat clockwise from the top. The outer ring follows the first selected voice. A spoke joins voices that attack together. Step through beats, choose an attack to see notes from the selected parts, or choose **Loop Beat** to hear it repeatedly. **Show Notation** opens the player’s notation for that movement. **Show Source** reveals the expression that produced the note or opens the evaluated source in a preview.

Open **Analysis → Pitch Tuning** to see the current piano-roll viewport on a cent scale. Select a part. Each line starts at the written attack, lasts for the written duration, and sits above or below the nearest semitone. A pitch exactly between two semitones appears as −50¢ from the upper key. Use the note picker or click a line to inspect a note, then loop its beat or navigate to its notation and source.

![Pitch Tuning shows the flute's first four offsets at plus 25, minus 25, minus 50 and minus 25 cents.](figures/pitch-tuning.webp)

*The selected C4 sounds 25 cents sharp. Use Loop Beat to hear it against the other parts.*

### Written changes and source

Use **Analysis → Changed Bars** on an A/B pair to jump to a written pitch, spelling, rhythm, marking, key or clef change. Click an orange tick on the form ruler or a row in the inspector to open the changed bar. For long scores, the inspector groups results by movements with matching unique names. Switch takes to inspect the corresponding bar even after the movement has moved. The movement's parts, voices, bar count and meter grid must match across both takes.

Use **Analysis → Compare Form** after moving a movement, inserting a section or changing the players. Studio matches movement and rehearsal labels and reports which sections moved, changed, appeared or disappeared. It flags ambiguous labels. A saved comparison can retain different part layouts. Use `anchor` on a timed note or chord and `@replace_pitch` in the enclosing timeline to tie a correction to the specific occurrence, player and rehearsal section.

Open **File → Open Example → Technique Exercises → Generated Motif** and click a note in the piano roll or browse with **Note Source → Next Visible Note**. The note inspector can show the written note or chord, the transformation such as `transpose` or `shuffle_pitches`, and the statement that uses the transformed material. In a multi-file project, clicking a note or choosing **Show Source** switches directly to the defining included `.carmen` file in the editor. An older take opens in a read-only source view.

Select the notes in a phrase definition and choose **Analysis → Find Selected Phrase Uses**, or choose **Find Note Uses** on a traced note. Studio outlines the matching notes in the evaluated take and lists their written use sites. Click a result to select its passage. A use site inside a loop can produce multiple sounded occurrences.

### Register, harmony and motifs

Open **Analysis → Texture by Section** to see each part’s sounding register and its peak number of simultaneous voices. The upper graph shows the ensemble peak by section. Click it or use the Section picker to select the corresponding passage. A chord counts as one voice, and a held note contributes to each section it overlaps.

In **Analysis**, choose **Pitch Circle** or **Tonnetz** under **Harmonic Changes**. Both show pitch classes before instrument transposition for the current movement within the audition range. Octave doublings count once. The circle shows exact cent offsets; Tonnetz lists off-grid pitches without rounding them onto the lattice.

Use **Change** to step through different pitch-class sets or **Attack** to include repeated notes. A tied pitch sustains across the tie. Inspecting a point leaves playback alone. **Follow** returns to the playhead. **Show Passage** stops playback and selects the span up to the next change or, for a pinned attack, the next attack.

Use **Analysis → Phrases and Cadences** to inspect the current movement. **Voices** plots individual phrase spans, **Ensemble** shows coordinated endings, and **Cadences** shows tonal arrivals with their key and evidence. Choose a result on the chart or from the picker. **Show Passage** selects its span, **Audition** plays it, and **Open Movement Notation** opens the engraved movement with the passage still selected. Try the **Overlapping Lines** study in Function Lab. [Phrase and cadence reference](language_manual.md#independent-layers-and-local-keys)

With two takes available, choose **Analysis → Compare Phrase Analysis…** for side-by-side charts on the same movement-local time scale. A score with several movements pairs unique movement names, including reordered movements. Each column has its own result selection and can open or audition the selected passage in that take.

Mark a passage with at least two attacks and choose **Analysis → Find Transposed Motif**. Studio uses the soloed or analysed part, or the first visible part, as the source. It searches the directed sounding intervals in monophonic parts. Choose an occurrence to jump to it and audition its rhythm and register.

### 3D Harmonic Space

Open **Analysis → 3D Harmonic Space** (or the **3D Space** quick-tab) to inspect the score’s 3D voice beams in the inspector, or choose **Analysis → 3D Harmonic Stage…** (or click **Expand 3D…**) to open a dedicated 3D stage with built-in playback. Switch projections between **Arch**, **Helix**, and **Cathedral**, adjust **Spread** and **Relief**, and toggle **Full score** or contrapuntal **Links**.

Drag anywhere on the stage to orbit, use the zoom buttons to inspect close intervals, or choose a preset from **Camera** (**Isometric**, **Front**, **Top**). During playback, a live 3D playhead plane and floor resonance rings track active attacks. Click any note beam to inspect its pitch and jump to its notation or Carmen source, or click **Export PNG…** to save a high-resolution image.

## Auditioning variations

### Explore Variations

1. Run **Countercurrent** as a single-file draft. Choose bars 5–6 with
   **Go to Bars…**, then **Analysis → Explore Variations…** or right-click
   the roll. Use whole bars in one movement and a named player with no
   notes crossing the selection edges. Confirm the enclosing bars if
   you selected only part of a bar.
2. Select **Flute** and **Pitch**. Enable **Lock first & last attacks**,
   then click **Turn back** to reverse the middle pitches. Or try
   **Rhythm → Long–short**: pairs of durations, including rests, divide
   2:1 without changing pitch order or total time.
3. A valid card plays **B · Variation**. Compare **A · Original** (⌥A)
   and **B** (⌥B) against the cello, or use **Player only** and **Loop**.
   Only **Keep Variation** edits the draft. Use **Undo** to restore it.

For harmony, run `1/1 (e4, g3, c5);` in a named part. In **Analysis →
Tonnetz**, click **Explore neighbors…**. Use the arrows to find a written
major or minor triad. From C major, **P** lowers E to E♭, **R** raises G
to A and **L** lowers C to B. Each move holds the other two tones.
Studio doesn’t round offset pitches. A doubled tone, one held across the
selection edge or one belonging to another player can block a move.

For **Suspension Study**, select bars 2–4 and **All rule voices**. When
Studio detects a supported solver, **Score rules** replaces free transforms.
It offers up to three other in-range ranks from 1–4 through the first matching
`realization`, `revision`, `solution` or `alternative` control. Without a
supported control or a valid result that respects the passage and player
locks, there’s no variation to keep.

### Function Lab

Choose **Help → Function Lab…** to try a built-in on editable source.
Run after changing the example and play it. **Show Notation** in Function
Lab uses LilyPond. Use **Copy Source** to try the music in the main
window’s built-in notation view.

Choose **Between Semitones** in Function Lab to hear an eighth-tone flute and viola duet. Use **Show Notation** to see `+25¢` or `−25¢` beside the nearest semitone accidental. The same signs appear in player PDFs engraved with LilyPond. [Microtonal pitch reference](language_manual.md#microtonal-pitches)

Open the entry file of a [Scala tuning project](language_manual.md#scala-scales-and-reference-frequencies) and use **Analysis → Pitch Tuning** to compare parts that use different scales or reference frequencies. LilyPond previews and PDFs use signed cent labels for offsets outside the quarter-tone grid.

Select **harmonize** in Function Lab to try the eight-bar Harmony Study. Edit the default `solution` control to hear a different inner-voice realization, or change a fixed pitch or voice range and run the example again. See the [four-part harmony reference](language_manual.md#four-part-harmony) for the rules and diagnostics.

Choose **Current project** in Function Lab to try expressions with the score’s functions and unsaved includes. Use **Run in Project** to see a returned value or audition a musical result. **Pin as A**, edit the expression, and run again to compare the two results on the same passage. **Append to Score** makes one undoable edit after a successful full experiment. Open the entry file before applying. Try the **solve_grid** study for a 16-bar quartet revision using [composer-defined rules](language_manual.md#composer-defined-rules).

Choose **Imitation and Return** to hear how a rule can connect non-adjacent steps. Pin realization `1` as A, change the first value in `control realization(1, 1, 4)` to `2`, and run again. The flute’s upbeat shifts while the delayed answer and the return still satisfy their rules. For an impossible trial, change `+ 7` in `answer_at_the_fifth` to `+ 12`. The diagnostic names the rule and the two steps it connects. [Rules across a passage](language_manual.md#rules-across-a-passage)

Choose **Texture and Form** to hear a phrase split between two players, an overlapping middle, and a return. Change the routes or movement order and run again. To inspect the form numerically, replace the last line with `returns;` or `density;`. [Texture and form reference](language_manual.md#building-and-inspecting-texture-and-form)

Open **File → Open Example → Technique Exercises → A Quartet Revision** and choose bar 2. In **Controls**, audition realization `0` for the written quartet and `1` through `4` for different replacements. The tenor opening and alto answer can change while the other notes keep their pitches and timing. In **Function Lab → Current project**, run `original_issues;` to see the named rule each original attack failed. [Apply rules to written parts](language_manual.md#apply-rules-to-written-parts)

#### Revise a passage with a suspension

1. Open **File → Open Example → Suspension Study**. Choose bars 2–4
   with **Go to Bars…** and listen to the written reading.
2. Open **Controls → realization** and audition `1`, `2` and `3`.
   Listen for the alto’s C holding over the bass change in bar 3 and
   resolving on its second beat. The outer voices and written rhythms
   stay fixed.
3. Choose **Apply to Draft** when you want to keep a reading. Save the
   score, or use **Save Trial Source…** to keep a standalone alternative.
   Use **Notation** to check the tie across bars 2 and 3.

Open **Function Lab → Current project** and try `positions;` to see
the attacks, holds and releases that the rules inspect.
[Passage constraint reference](language_manual.md#revise-independently-timed-voices)

### Composition Graph

Choose **View → Composition Graph…** to work on the project entry. Studio
switches the source editor to the entry if you were editing an included file. Open
Countercurrent to see its theme, answer, pulse, and score. Select
`answer`, change the list of durations in its expression, and choose
**Apply Edit**. **Evaluate Node** previews the selected node in the graph.
**Run Score** evaluates the complete graph and updates the workspace's
score. Use **Play** or, with LilyPond installed, **Show Notation** in the graph to check the result.

![The theme node feeds the selected answer node. The inspector shows the answer's rhythm expression and its inputs.](figures/composition-graph.webp)

*Countercurrent in Composition Graph. Select the answer to see where its rhythm is defined.*

Drag a node's output circle onto a later node's input, or choose a
binding from that input's menu. **Add Node** creates a Carmen binding,
and **Use as Score Output** makes a named score the project result.
Disconnect a node's outputs before deleting it. Move nodes by dragging
their labels. Use **Arrange** to restore an automatic layout, or zoom
and scroll to work across a larger graph. Saved entries remember node
positions on this Mac.

Nodes are the entry file's top-level statements. The inspector edits
their source directly. Multiline blocks stay editable as expressions,
and project includes are evaluated in their normal context. Undo in the
source editor restores the last graph edit. Save the entry normally to
share the composition.

### From recording to score

In Function Lab, select **Audio spectrum** and choose a WAV. Set a start
time and window length in seconds. Choose **Eighth tones (25¢)** or
**Quarter tones (50¢)** under **Pitch grid** for a familiar notation grid.
**Nearest cent** gives finer resolution. Choose **Analyse** to see peaks
by frequency and level. **Play Recording** auditions the source range
and **Play** auditions the generated music.

Set **Frames** above one and choose the step between windows to follow
partials through time. Select a point on the plot to set a new start time,
then analyse again. Silent frames become rests.

Choose a partial and select **Preview Track** to hear it on its own. Select a note in the piano roll and choose **Play Source Window** to hear the segment of the recording that produced it. **Copy Track Data** copies the measurements as Carmen source. Save them in a separate `.carmen` file, include it in your score, and use `spectral_voice` to assign individual tracks to parts. [Compose from partial tracks](language_manual.md#compose-from-partial-tracks)

### Arrange spectral tracks

In Function Lab's **Audio Spectrum**, choose a WAV, select the start,
window and frame count, then analyse the recording. Choose
**Arrange in Project…** to assign partial tracks to players across bars.
Name the binding that holds your original score and use
`movement:first-last` for the range. For each player, specify a track and
an inclusive register. Add a list of pitches to constrain the tuning.

**Preview in Project** auditions the affected bars in the full score.
**Keep Arrangement** saves the measured frames and the arranging
expression as one source edit. The copied or kept expression records
the analysis settings used to produce those frames. Open **Analysis →
Texture by Section** after running it to examine the change in register
and simultaneous voices.

### Try a function in score

Choose bars 5–6 of **Countercurrent**, then open **Edit → Try Function in
Score…**. Select **Flute** and enter `phrase |> transpose(7)`. Compare
**Original** and **Trial** over the cello part. **Show Notation** uses
LilyPond to display the active version. **Keep Trial** writes the transformation into the
project as one undoable edit. Try a one-argument function from your own
project by calling it with `phrase` inside the trial expression.

Use the entry file and run the draft before previewing. Choose one
player and a bar range with whole events at its edges. Each trial keeps
the bar span, the rest of the ensemble, and the saved takes.

### Trial a change in the draft

For a quick edit, run **Harmonic Envelope** and put the caret on the first
`0` in `control filtered(0, 0, 1);`. Move the inline slider or stepper to
`1` and click the checkmark (**Apply Control**). Studio validates the
change and edits just that integer, leaving the cutoff formula intact.
This also works in an included file. **Undo** restores the old value.
[Named score controls](language_manual.md#named-score-controls)

Choose **Try Transposition** on a generated note in the evaluated draft to audition another integer interval over the current range and mix. **Apply to Draft** replaces the one literal argument as an undoable edit. Audition is private to the preview, and the named takes are available for comparison throughout.

Open **File → Open Example → Technique Exercises → Rhythm Study**, then go to bar 2. In the
**Theme** part, select the word `answer` on the line after
`@rehearsal "Variation";`. Choose **Edit → Try Rhythm in Score…** and
enter `1/4, 1/4, 1/4, 1/4`. Preview, then switch between **Original**
and **Trial** and play bar 2. Listen for the notes around the rest against
the steady bass pulse. **Keep Rhythm** wraps the selected occurrence in
`with_rhythm` and reruns the draft. Undo restores the original occurrence.

Select a complete timed expression in the project entry. Leave its
trailing semicolon outside the selection and enter a duration for every
note, chord, and rest. Use **Go to Bars…** first to compare the same
written bars, even when the trial changes the phrase’s length.

While looping, edit the draft and choose **Queue Draft at Next Bar** from
the transport clock menu. To change the default timing, set **Quantize**
in the **Live Coding Console**. **Next Beat** follows the meter. **2 Bars** and
**4 Bars** count groups from bar 1 of each movement. A continuous loop
needs the same players in order and a shared boundary within the same
audition range. Queue early enough for evaluation and audio buffering.
The clock menu shows the actual switch point and **Cancel Queued Draft**.

Open **File → Open Example → Technique Exercises → Seeded Pitch Shuffle**. In bar 2, select a note in the shuffled **Theme** part or browse via **Note Source** and choose **Try Pitch Shuffle…**. Pick a seed and use **Audition** over the current range and mix. **Apply to Draft** writes the new seed as one undoable source edit and runs the score in the background. Studio offers the control on an evaluated draft when the shuffle uses a literal piped seed in its source, such as `theme |> shuffle_pitches(7)`. The example keeps its exact rhythm and pulse in both takes.

Open **File → Open Example → Technique Exercises → Controls Study**, then use **Controls** in the score pane. Try `answer_interval` with the answer passage selected and choose **Audition**. **Apply to Draft** changes only its value in the nested `Material/Settings.carmen` source. Undo restores the previous value, and saved A/B takes stay available. Audition uses the current range and mix when the trial has the same part layout. Apply and run variants that change the parts to hear the new layout. Run an edited draft to refresh its controls. The first **Save** of the example creates a writable project copy.

After evaluating a named control with **Audition**, use **Save Trial Source…** to keep a standalone copy with the chosen value and expanded project includes. Save each trial under its own name, then reopen it in Studio or run it with the CLI to rebuild the full score. Saving a trial leaves the project and both checkpoints in place.

| Open Example | Try |
| --- | --- |
| **Pitch Study** | Set `colour` to `1`. Use **Rhythm Alignment** to verify that the new pitches keep the same attacks. |
| **Dynamics Study** | Edit the markings in `with_dynamics` to change the shape of the answer over the same pulse. |
| **Voicing Study** | Set `close_voicing` to `1` and compare chord spacing. Set `detached` to `1` and hear the shortened chords and accent. |
| **Rhythm Study** | Change the four durations in `with_rhythm`, keeping their total. Use **Form Outline** to compare the theme and answer. |

## Notation and export

Switch to **Notation** to see the displayed take beside the code. Studio uses **Instant (Built-in)** when LilyPond isn’t installed. Open the **Full Score** menu above the pages and choose a movement, then **All Players** or an individual player. Instant shows one movement at a time. Studio keeps an unambiguous selection by player ID or name after an edit or take change. If it cannot identify the selection, choose a score or player again. In the interactive **Instant** preview, click a note or measure to seek, follow the playhead during playback, or press **↑** / **↓** to nudge a selected literal note in the current draft.

To save a PDF without LilyPond, wait for the Instant preview, then choose **File → Print…** (⌘P) and **PDF → Save as PDF**. For an individual part, select the player and click the up-arrow button (**Export this player’s PDF**) above the pages.

The upper **Export** group uses the last successful full-score result of the
selected take. Choose **Run Score** after editing and check the displayed
take before exporting. For a multi-movement score, **MusicXML · Movement**
or **MIDI · Movement** produces a file with local timing and inherited
settings. MusicXML writes one movement per file.
[Export format reference](language_manual.md#exporting-scores)

Studio neither includes nor installs LilyPond. For optional engraving, run
`brew install lilypond` or [download LilyPond](https://lilypond.org/download.html).
Studio searches `PATH` and the usual Homebrew and MacPorts locations. If needed,
open **Carmen Studio → Settings… → Notation → Choose LilyPond…** and select
`bin/lilypond`. **Use Automatic** restores automatic detection.

In the **Export** menu, **PDF · Full Score…**, **PDF · Movement**, **PDF · Player Part** and **Deliver Movement…** require LilyPond. **LilyPond…** writes the `.ly` source without running the engraver. The engraved PDFs keep the movement’s inherited settings and rehearsal marks. Each engraved movement or player part closes with a thin–thick final barline, including unmetered music.

In **Notation**, open the renderer menu and choose **Carmen (Space Grotesk)** or **LilyPond** under **Headings** as the default for scores without a font declaration. The choice applies to previews, PDF export, movement deliveries, and exported LilyPond source. Set `@heading_font "Space Grotesk";` or another family in the score to take that choice with the source. Use `@heading_font "default";` to select LilyPond’s headings for a particular score or extracted part. Studio bundles Space Grotesk for local engraving. To engrave a standalone `.ly` file elsewhere, install the selected family there. [Heading font reference](language_manual.md#heading-fonts-for-scores-and-parts)

Use `@page ("a3", "landscape", 16);` in the score to set its paper, orientation, and staff size. Put `@page ("letter", "portrait", 19.5);` at the start of a player part to give it a different layout. Run the score, choose the **LilyPond** renderer in **Notation** and switch between **All Players** and that player to check both. **PDF · Player Part** and **Deliver Movement…** use the player’s setting when there is one. [Print layout reference](language_manual.md#print-layouts-for-scores-and-parts)

The lower **Export** group uses the displayed audition. **MIDI · Selected Passage…** exports all players from the explicit range. Use **MIDI · Player in Selected Passage…** to replace one lane, choosing the exported player name or `@player` ID. Both choices preserve the shared clock, clipped notes and trailing silence and start at zero. Set an explicit `@channel` to keep the player's routing stable and export the player independently of the full score’s channel budget.

### Export audio

Choose **WAV · Current Audition…** or **WAV · Selected Passage…**. Check
the take, range, audible players and instruments in the save panel.
**Temporary excerpt** means only the preview will be rendered; choose
**Return to Score** for the piece. WAV uses score tempo and Studio
instruments, not sound from an external MIDI receiver.

- **Exact length** and unchanged gain are the defaults. For an echo after
  the last chord, choose **Ring out** (+0.5, 1 or 1.5 seconds). Held notes
  release at the boundary; later notes do not start.
- **Safe peak** turns the whole file down only if needed to keep sample
  peaks at or below −1 dBFS, including the ending. **Export → Last WAV
  Report…** shows the input peak, overload count, gain and output peak.
  These are sample peaks, not true peaks.
- A mix with hosted Audio Units keeps exact length and unchanged gain,
  without the input meter. Wait for loading to finish and retry. If a
  plug-in is unavailable, cancel or choose **Use Score Instruments** for
  this export only. The saved setup stays unchanged.

Choose **WAV Stems (Per Part)…** or **WAV Stems · Selected Passage…** for
one aligned WAV per audible player. Each batch gets a new folder with
`Levels.txt`. Stems and movement deliveries keep exact length and unchanged
gain so the files line up and preserve their balance.

## Cue sheets and delivery

**Export → Deliver Movement…** packages the active take’s score PDF, individual player PDFs, MusicXML, MIDI, full-movement reference WAV and one aligned stereo WAV per part. Delivery includes every player regardless of mute or solo. The reference and stems use the same Audio Units, SoundFonts, channels and keyswitches as WAV export. The PDFs reuse the movement’s clock and rehearsal marks. Every stem starts at the first beat and has the same length. Check `Manifest.txt` for duration, stems, available levels and instrument substitutions. Repeating a delivery creates a new folder alongside the previous copy.

When a movement’s `@cue` names a video, choose **Open Picture Reference** from its timecode menu. Set **File starts at** if the video’s first frame uses a nonzero timecode. **Play Score** follows the score clock, including tempo changes. The cue’s ID and revision name its delivery. MIDI carries the cue offset. The Broadcast WAV reference and stems carry the same placement sample as the manifest, which also gives the timecode for manual placement.

Open **Analysis → Cue Sheet…** or choose it from the transport’s timecode menu. The sheet follows the active full-score take and lists cue starts and rehearsal marks with bar, beat, movement elapsed time, and picture timecode. Pick a movement or show the whole score. **Jump to Mark** auditions from the exact mark to the next mark or movement end on the next Play. **Export CSV…** preserves the current movement filter and named take. Movement deliveries include **Cue Sheet.csv** when the movement has cue points. Try **File → Open Example → Cue Sheet** with the bundled slate. Choose
**Opening**, then **Open Picture Reference**. Set **File starts at** to
`01:00:00:12`, then play the score. The slate changes at
`01:00:01:06`, the time listed for **Cut, camera β**. Change the tempo
before the meter change from 120 to 80 and rerun. The score’s cut now
lands at `01:00:01:12`. The first Save creates a writable copy with
the reel.

![Cue Sheet shows the camera cut at bar 2, beat 3, with timecode 01:00:01:06.](figures/cue-sheet.webp)

*The Opening cue. Camera cut and lighting change share a timecode, so both marks appear at the same score position.*

On an approved and revised pair, choose **Analysis → Compare Cue Timing…** to see both picture clocks. The comparison matches the cue ID and exact mark label and reports positive or negative frame drift at a shared frame rate. **Export CSV…** attaches that timing comparison to a review.

In the Ableton Live 12 Lite Arrangement test, both versions of the cue used the manual drop position at 5.1.1 and occupied the same two MIDI tracks. Choose **No** at Live’s tempo and time-signature prompt to retain the receiving Set’s clock.

The MIDI save panel shows the passage length in quarter-note beats. Set
the receiving clip’s loop length to that value for an excerpt that ends
partway through a bar. Some sequencers round the imported loop to a full bar.

## Troubleshooting

| What you see | What to check |
| --- | --- |
| The editor plays an older draft | Run the score. Fix the first reported error, choose **Draft** if a comparison is open and check the displayed take. |
| Studio Audio reports that playback stopped or there is no output device | Check the output in macOS **System Settings → Sound**, then try **Play** again. To hear the app through your Mac, choose **Studio Audio** from the transport's **Audition output** menu. |
| The excerpt or WAV ends early | Clear the audition range and turn off solo or mute as needed. Use **Return to Score** if the transport is playing a selection. |
| Save asks for a folder | Give an untitled score a `.carmen` filename, or choose a writable folder for a bundled project copy. With a comparison open, the save target is its `.carmencomparison` file. |
| An included file cannot be opened | In **Project Files → Includes**, check the path relative to the source that declares it. Copy the full project folder when moving a score. |
| LilyPond preview is unavailable | Choose **Use Instant Notation** to continue without LilyPond, or select your installed executable with **Choose LilyPond…** and **Retry**. |
| An instrument sounds wrong | Check **Audition output**, the selected player’s preset and any missing `.sf2` bank. A receiver may use a different patch from Studio Audio. |

## Keyboard shortcuts

| Action | Shortcut |
| --- | --- |
| New Score | ⌘N |
| Open | ⌘O |
| Save | ⌘S |
| Settings | ⌘, |
| Command Palette | ⌘K |
| Find in Source | ⌘F |
| Toggle Comment | ⌘/ |
| Go to Definition | ⌃⌘J |
| Quick Actions | ⌥⌘. |
| Zoom In / Out / Reset | ⌘+ / ⌘- / ⌘0 |
| Complete Name | ⌃⇧Space |
| Show Function Help | ⌃⇧K |
| Run Score | ⌘Return |
| Run Selection | ⌥Return |
| Insert Notes | ⌥⌘N |
| Play or Stop | ⇧⌘P |
| Go to Bars | ⇧⌘G |
| Set Audition Range | ⇧⌘R |
| Toggle Project Files | ⌥⌘1 |
| Focus Source Editor | ⌥⌘2 |
| Piano Roll | ⌥⌘3 |
| Notation | ⌥⌘4 |
| Toggle Score Inspector | ⌥⌘5 |
| Visual Composer | ⌥⌘B |
| Live Coding Console | ⌥⌘L |
| Composer Assistant | ⇧⌘A |
| New from Template | ⇧⌘N |
| Format Score | ⇧⌥F |

## Advanced Composition Tools

### Visual Composer (`⌥⌘B`)

Open **View → Visual Composer…** for a three-column visual builder: click bindings in **Score Variables** to populate parameter fields, browse all 12 categories in **Function Finder**, fill typed inputs in the **Parameter Form**, inspect live **Vector Curves**, **2D Matrix Heatmaps**, **Pitch-Class Clocks**, or **Mini Rolls**, audition results directly, and insert the generated statement into your score as a single undoable edit.

### Composition Graph Enhancements

**View → Composition Graph…** uses a searchable catalog picker for adding nodes, surfaces included `.carmen` project files along the top bar for one-click navigation, shows expression previews on cards, offers a die-face re-roll button for seeded stochastic expressions, and renders vector/matrix/set plots in the node inspector.

### Direct Piano Roll Editing, Expression Lane, and Algorithmic Plotters

- **Audition on Select** (`ear` toggle) previews the pitch with its cent offset. For example, `tune(c4, 75)` sounds 25 cents below C♯4.
- **Pitch Nudging**: Open the entry file, run the current draft and select a literal note in the Piano Roll. Press `↑`/`↓` (`±1` semitone) or `⇧↑`/`⇧↓` (`±12` semitones) to transpose it directly in source with full undo. For a pitch defined in an included file, use **Original Note** to locate it. Generated notes offer quick access to **Try Function in Score…** (`Quick Transform Passage…` in the Piano Roll context menu).
- **Expression lane** (`waveform` toggle) shows per-note velocity or [Spectra automation](#shape-a-sound-with-spectra) beneath the Piano Roll.
- **Pitch-Class Clock & Roman Numerals**: The **Pitch Classes** inspector shows a 12-point circular pitch-class polygon, Allen Forte set-class label, Z-mate, and active Roman numeral harmonic labels.

### Live Coding Console (`⌥⌘L`) and OSC Streaming

Open **View → Live Coding Console…** to adjust `control` bindings, tap or set the tempo, loop and queue edits. Use **Learn** beside a slider to map a MIDI controller and **Auto-commit** to apply changes as you move it. Studio saves mappings and four **Scene Slots** (A–D) in `.carmen-studio.json`.

Under **MIDI Sync**, choose **Off**, **Send Clock** or **Follow DAW**.

- **Send Clock** sends 24 pulses per quarter note to the selected MIDI destination, or **Carmen Studio Out** with Studio Audio. Studio sends Start at the beginning of the score or Song Position Pointer and Continue when starting later. It sends Stop when playback ends.
- **Follow DAW**: Send clock and transport messages to **Carmen Studio In** or select a **MIDI Control Input**. Start returns to the audition start. Continue resumes from the last position. Song Position Pointer counts sixteenth notes. Loops wrap within the audition range. Send Stop when stopping the external clock.

**Follow DAW** uses the score tempo until it can estimate the tempo from incoming pulses. The estimate affects audition, transport and picture cue readouts, not the source or exported timing. Studio re-cues on significant tempo changes or drift over 80 ms. This can retrigger held notes; synchronization is not sample-locked.

For Bitwig, use **Install Bitwig Controller Script…** for MPE note input and eight remote controls. Configure MIDI Clock separately in Bitwig’s **Settings → Synchronization**.

**Stream OSC on Playback** sends OSC 1.0 UDP messages (`/carmen/note`, `/carmen/bar`, `/carmen/tempo`, `/carmen/control/<name>`) alongside Studio Audio or CoreMIDI. The note’s fractional MIDI pitch already includes the cent offset.

### Composer Assistant (`⇧⌘A`), Templates (`⇧⌘N`), MPE, and Drop-Frame Sync

- **Composer Assistant** includes an interactive **Function Reference** playground, a **Theory Calculator** (Scale Explorer, Chord Builder, and clickable 12-tone **Forte Set Clock**), and an optional **AI Chat** tab configured under **Settings → AI Assistant**.
- In **Function Reference**, **Preview Excerpt** leaves the draft and full-score exports intact. Choose **Return to Score** to restore the previous passage and mix. To keep an idea, choose **Copy** and paste it into the intended part or binding.
- **File → New from Template…** opens an editable score such as **String Quartet** or **Live Coding Controls** in a separate window, leaving the current project untouched.
- **MIDI Input** groups notes struck within 60 ms into `(c4, e4, g4)` chord notation.
- **Picture Reference** supports `23.976`, `24`, `25`, `29.97`, `29.97df` (`;` drop-frame timecodes), `30`, `50`, and `60` fps.
- **Export → MIDI (MPE Microtonal)…** exports microtonal pitch-bend channels per note, **Export → Bitwig / DAWproject…** writes an open `.dawproject` archive (with **Open in Bitwig Studio** launching it directly when Bitwig is installed), **Format Score (`⇧⌥F`)** formats source cleanly while preserving comments, and **`⌘P`** prints the displayed notation once the preview is ready.

## Try the canon revision

From a local Studio build, launch the separate eight-bar canon example with `open 'build/Carmen Studio.app' --args --canon`.

1. Use **Play** to hear both parts. Click a bar number to start there. The Piano and Cello buttons mute their tracks, and Repeat loops from the chosen bar.
2. With the initial cello E3 selected, enter `eb3` and choose **Apply correction**. The inspector shows the original piano note, generated cello pitch, and correction. Both ends of a tied note select the same note.
3. Select the first piano C4. Change its duration from Half to Quarter and apply the edit. The cello E♭3 moves from bar 3 to bar 2, beat 4, with its correction intact. The arrow keys move through notes or to the corresponding note on the other staff after you click the score.
4. Use **Save** and **Open** to round-trip the project. **Export** opens the print dialog or saves a PDF or Standard MIDI File. The MIDI contains separate Piano and Cello tracks with a shared tempo and meter.

The project stores a numbered theme with up to 32 notes and one cello pitch correction. Deleting the corrected note leaves the correction visible as unresolved. Undo restores that note and its correction. You can also discard the correction or explicitly replace it on another cello note.
