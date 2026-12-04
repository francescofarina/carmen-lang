# Compose Countercurrent in Carmen Studio

Write Countercurrent, a 12-bar flute and cello duet, save a reading take, and make two revisions. The Studio preview includes the finished score.

1. Open Carmen Studio and choose **File → New Score**. In the empty part, type `1/4 g4;` or use **Insert Notes** to enter a quarter-note G4. Run the score with ⌘ Return and listen with ⇧⌘P.
2. Above the score, define `let theme = [1/4 g4 p, 1/4 a4, 1/4 c5, 1/4 b4];`. Change the pitches if you like. Rename the first part **Flute** and replace its single note with `theme;`. Run and play again.
3. Below the theme, enter `let answer = theme |> with_rh` and use **Tab** or **Complete Name** to find `with_rhythm`. Rest the pointer on the completed name to see its arguments. Finish the line as `let answer = theme |> with_rhythm([1/8, 3/8, 1/8, 3/8]);`. Each version lasts one bar. Define `let pulse = 1/4 [c3, g3, c3, g3];` above the score.
4. Name the score **Countercurrent**. Set `@tempo 96;` and `@time_signature 4/4;` before the timeline. Inside the Flute part add `@rehearsal "Opening";` followed by four uses of `theme;`. Add `@rehearsal "Answer";` followed by four uses of `answer;`. Add `@rehearsal "Return";` followed by four uses of `theme;`. Add a second part named Cello inside the timeline, set `@clef "bass";`, and repeat `pulse;` twelve times. Run the score.
5. Open **Go to Bars… → Form Outline** to loop the Answer. Solo the Cello and verify the pulse, then restore both players. Save the source and use **Pin Take A**. Change the Answer durations to `[3/8, 1/8, 3/8, 1/8]`, run, and save a comparison with takes named **Reading** and **Revised**.
6. Close the comparison and reopen it. Edit **Revised** as the draft, change the order of the Answer durations again, and run. Switch back to **Reading** and verify its Answer, then return to the draft. The Cello and Return should still sound the same.
7. Clear the passage range and turn off solo before you deliver the full piece. In **Export**, choose the draft and export **PDF · Full Score**, **PDF · Player Part** for each player, and **WAV**. Open the PDFs to check the names and rehearsal marks. Listen to the WAV and check that it includes both players and all three sections.

Studio shows its engine version under **Carmen Studio → About Carmen Studio**. A preview with LilyPond bundled can engrave and export offline.
