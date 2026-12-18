# Example scores

Start with a complete score or pick one technique to try. Run a score in
Studio to audition it, or use the CLI to export it. For projects, open the
linked entry file with its folder intact.

| Score | Try |
| --- | --- |
| [Countercurrent](countercurrent.carmen) | Change the answer rhythm in bars 5–6 and compare against the cello pulse. Follow the [Studio walkthrough](../docs/studio_first_piece.md). |
| [Bach · BWV 269](bach-bwv-269.carmen) | Follow the inner voices through the first fermata. Compare the soprano and bass in the piano roll. |
| [Return](return-project/Return.carmen) | Jump from one return to the next. Follow the rehearsal marks back to the material files. |
| [Rhythm Study](rhythm-study.carmen) | Redistribute the four durations in the answer while keeping their total. Listen against the unedited pulse. |
| [Pitch Study](pitch-study.carmen) | Change `colour` from `0` to `1`. Compare the answer's pitches at the same attack times. |
| [Dynamics Study](dynamics-study.carmen) | Change the markings in `with_dynamics`. Compare the shape of the answer with the opening. |
| [Voicing Study](voicing-study.carmen) | Toggle `close_voicing` and `detached` one at a time. Listen for chord spacing and articulation separately. |
| [Rhythm Constraints](rhythm-constraints.carmen) | Compare ranked viola rhythms over a fixed cello. The viola has three attacks and a locked final entrance. |
| [Two Endings](ensemble-expression.carmen) | Compare engraving, MusicXML and playback. Listen for a held-note crescendo, pizzicato on the first pass and arco on the second. |
| [Gesture Study](gesture-study.carmen) | Export to MIDI and note the three plays of the first bar. In notation, find the slashed grace, crescendo, and repeat signs. |
| [Harmony Study](harmony-study.carmen) | Compare the solved voicing with the written constraints. Inspect the bass and upper voices separately. |
| [Counterpoint Study](counterpoint-study.carmen) | Follow the two lines to their cadence. Try changing the given melody and rerun the search. |
| [Imitation and Return](imitation-and-return.carmen) | Switch `realization` from `1` to `2`. Listen for the fifth and the flute’s changing upbeat. |
| [Suspension Study](suspension-study.carmen) | Compare `realization = 0` with `1` in bars 2–4. Track the clarinet’s held C resolving to B. |
| [Quartet Revision](quartet-revision.carmen) | Compare `revision = 0` with `1`. Listen to the new inner voice against the same outer parts. |
| [A Quartet Revision](scoped-quartet/Revise.carmen) | Open both `Original.carmen` and `Revise.carmen`. Compare realization 0 with 1. Check the revised inner voices in bar 2 against the original. |
| [Controls Study](controls-study/Study.carmen) | Audition `answer_interval` in Studio and keep the trial. Inspect the change in `Material/Settings.carmen`. |
| [Recurrence Study](recurrence-study.carmen) | Try a new `seed`. The rhythm sieve keeps the same attack grid as the pitch choices change. |
| [Texture and Form](texture-and-form.carmen) | Listen to the interlocking opening, overlapping middle, and return. Change the routes or movement order, then evaluate `density` or `returns`. |
| [Phrases and Cadences](phrases-and-cadences.carmen) | Audition four cadence candidates, then change how densely the two wind parts play the second movement. |
| [Overlapping Lines](overlapping-lines.carmen) | Follow the music from C through a local G cadence to D. In the second movement, inspect how a sustained note leaves a player free for the later entrance. |
| [Between Semitones](eighth-tones.carmen) | Listen to the first eight notes and inspect their 25-cent steps in the tuning view. |
| [Nineteen Steps](scala-duet/Duet.carmen) | Compare the two players’ degrees in the included 19-EDO scale. |
| [A Resonant Trio](spectral-trio/Trio.carmen) | Compare `staggered = 0` and `1`. Listen to the same measured partials enter together or separately. |
| [Harmonic Envelope](harmonic-envelope.carmen) | Switch `filtered` to `1` and listen for the change in brightness at the same pitches. |
| [Instrument Study](instrument-study.carmen) | Listen to the same line through its four program changes. Find the piano, pizzicato strings, cello, and flute. |
| [Pedal and Bend](expressive-midi.carmen) | Export MIDI to a DAW. Inspect the sustain pedal, expression, and bend lanes. |
| [Reading Session](print-layout.carmen) | Engrave the full score and export each part. Compare the paper size and orientation. |
| [Multi-part engraving exercise](example.carmen) | Engrave the score and trace its four staves through differently grouped subdivisions. |
| [Canon lineage theme](canon_lineage/theme.carmen) | Read the theme alongside the [canon lineage walkthrough](../README.md#development). |
| [Parameter Streams Study](parameter-streams.carmen) | Decompose a motif into independent duration, pitch, dynamic, and articulation streams and reassemble with `make_phrase`, `filter_tie`, and `polyrhythm`. |
| [Tonality & Counterpoint](tonality-and-counterpoint.carmen) | Map chromatic lines onto Dorian tonality, generate fifth-species Fuxian counterpoint, and harmonize over a chorale bass. |
| [Stochastic & Markov Study](stochastic-study.carmen) | Shape pitches and rhythms using Gaussian distributions, variable-order Markov transitions, Rule-30 cellular automata, and sine contours. |
| [Serial & Set Theory](serial-and-sets.carmen) | Transform a twelve-tone row across matrix forms, inspect Forte set classes and Z-mates, and map an invariance matrix onto three wind voices. |
