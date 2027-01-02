# Example scores

Start with a complete score or pick a repertoire work or study to try. Run a
score in Studio to audition it, or use the CLI to export it. For multi-file
projects, open the linked entry file with its folder intact.

To read a synth gesture in Studio, switch from Piano Roll to **Notation**
and choose **Instant (Built-in)**. Click a contour above the staff to
[open its lane or print the score](../docs/studio_guide.md#print-a-timbre-gesture).

| Score | Try |
| --- | --- |
| [Seven Steps, mallet trio](mallet-trio.carmen) | Change the vibraphone grouping in `shifted` to `[1/4, 3/8, 1/4]`. The marimba keeps seven eighth notes to the bar. |
| [Threadwork, string quartet](string-quartet.carmen) | Follow `thread` from the cello to the first violin. Compare the bowed melody with the plucked accompaniment. |
| [Estuary, wind quintet](wind-quintet.carmen) | Follow the five staggered entries. Compare the written clarinet and horn parts with their concert pitches in MIDI. |
| [Countercurrent](countercurrent.carmen) | Change the answer rhythm in bars 5–6 and compare against the cello pulse. Follow the [Studio walkthrough](../docs/studio_first_piece.md). |
| [Instrument Study](instrument-study.carmen) | Follow the leap to E as the sound changes every 2.5 seconds from piano to plucked strings, cello and flute. |
| [Harmonic Envelope](harmonic-envelope.carmen) | Compare `filtered=0` (dry) with `filtered=1` (420 Hz low-pass filter). Listen for the octave above the opening A in each WAV. |
| [Reflected Light](spectra.carmen) | Change the cutoff at `5/4` from `5400` to `800` in `glass`. Listen for both players darkening together. |
| [Independent Gestures](independent-gestures.carmen) | Follow Beam’s **Colour** sweep and Echo’s two **Light** contours. [Edit one answer](../docs/studio_guide.md#edit-one-answer) without changing the other. |
| [Tide Lines](tide-lines.carmen) | Read the filter sweep above the staff and the crescendo below it. Set `stronger` to `1` to [raise the arrival from mf to f](../docs/language_manual.md#named-arrival-dynamics) without changing the sweep. |
| [After Rain](after-rain/after-rain.carmen) | Switch `electric` from `0` to `1`. Compare the three D4 attacks, the cello swell and the flute’s slurred reply before the trio joins in bar 7. |
| [Ember](spectra-drive4x.carmen) | Find **Drive** at 8 × and **Mix** at 100% over A6. Compare [two kinds of distortion](../docs/language_manual.md#distortion-on-high-notes) by changing `drive4x` to `drive`. |
| [Lanterns](spectra-modular.carmen) | Follow the Light macro through the opening chord. It moves both the mixer and the filter. [Try a live gesture in Studio](../docs/studio_guide.md#play-a-modular-instrument). |
| [Lanterns · Timbre notation](spectra-lanterns.carmen) | Read Light and Echo together. Change `notation` from `"performance"` to `"technical"` to see where both gestures stand at bar 2. [Print the contours](../docs/studio_guide.md#print-a-timbre-gesture). |
| [Prism](spectra-prism.carmen) | Listen in stereo as the plucked string gives way to grains. Set `wood`’s `mix` to `0` to hear the same phrase without convolution. |
| [Two Hands](spectra-alternate.carmen) | Listen for pluck, warm, pluck over the held bass. [Play it from a MIDI keyboard](../docs/studio_guide.md#play-the-preview-from-a-midi-keyboard) and lower Alternate’s Contrast to blend the sounds. |
| [Bach · BWV 269](bach-bwv-269.carmen) | Follow the inner voices through the first fermata. Compare the soprano and bass in the piano roll. |
| [Bach · Crab Canon (BWV 1079)](bach-crab-canon.carmen) | Compare the first violin’s opening with the second violin’s ending. The second violin plays the same 18 bars backwards. |
| [Bach · Invention No. 1 (BWV 772)](bach-invention-1.carmen) | Follow `head` and its lower answers across both staves. The source notes describe the omitted ornaments and the final chord. |
| [Satie · Gymnopédie No. 1, bars 1–39](satie-gymnopedie-1.carmen) | Compare the three-beat bass notes with the two inner voices that enter on beat two. |
| [Chopin · Prelude Op. 28 No. 4](chopin-prelude-op28-no4.carmen) | Trace the repeated left-hand chords under the opening melody. Change a tempo ramp to hear how the return accelerates. |
| [Phase Study](phase-study.carmen) | Follow the marimba motif shifting one eighth note per cycle over a 3:4 polyrhythmic and Euclidean cello pulse until phase lock returns. |
| [Voicing Study](voicing-study.carmen) | Toggle `close_voicing` and `detached` one at a time. Listen for chord spacing and articulation separately. |
| [Imitation and Return](imitation-and-return.carmen) | Switch `realization` from `1` to `2`. Listen for the fifth and the flute’s changing upbeat. |
| [Suspension Study](suspension-study.carmen) | Compare `realization = 0` with `1` in bars 2–4. Track the clarinet’s held C resolving to B. |
| [Between Semitones](eighth-tones.carmen) | Listen to the first eight notes and inspect their 25-cent steps in the tuning view. |
| [Nineteen Steps](scala-duet/Duet.carmen) | Change the flute reference from 432 to 440 Hz and compare the final beat. The flute uses the [19-step scale](scala-duet/Tuning.carmen) while the cello keeps 12 equal steps per octave. |
| [A Resonant Trio](spectral-trio/Trio.carmen) | Set `staggered` to `1` to move the clarinet’s second attack from beat 3 to beat 2. Follow the three [measured partials](spectral-trio/Partials.carmen) as they fade. |
| [Stochastic & Markov Study](stochastic-study.carmen) | Shape pitches and rhythms using Gaussian distributions, Markov transitions, Rule-30 cellular automata, and tendency contours. |
| [Serial & Set Theory](serial-and-sets.carmen) | Pass an original row between four players with `hocket`, then layer its retrograde and retrograde inversion. |
| [Canon lineage theme](canon_lineage/theme.carmen) | Read the theme alongside the [canon lineage walkthrough](../README.md#development). |

From the repository root, render both takes without editing the score.

```sh
carmen --set filtered=0 --export wav examples/harmonic-envelope.carmen dry.wav
carmen --set filtered=1 --export wav examples/harmonic-envelope.carmen filtered.wav
```

### Play the same trio on three new sounds

```sh
carmen --export wav examples/after-rain/after-rain.carmen Trio.wav
carmen --set electric=1 --export wav examples/after-rain/after-rain.carmen Electric.wav
```

To use the sounds in your own piece, copy [palette.carmen](after-rain/palette.carmen)
beside your score and write `include "palette.carmen";` at the top. Put
`@synth porcelain;`, `@synth rosin;` or `@synth nightjar;` at the start of
a part. Try `1/4 [d4, f, a, g] p;` and repeat it at `mf`. A stronger attack
opens the filter as well as raising the level.

Run `cargo test --locked --test mod integration::studies` to check the ensembles, repertoire and sound studies.
