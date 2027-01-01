# After Rain · offline listening study

Open [After Rain](../../examples/after-rain/after-rain.carmen) in Studio.
Keep [the palette](../../examples/after-rain/palette.carmen) beside it. The 12 bars in
3/4 last 22.5 s. Leave `electric` at 0 for piano, cello and flute, or try 1
in Controls for three Spectra voices playing the **same** notes. The CLI's
default instrument synthesis is not Studio's bundled SoundFont.

- **0:00 · Drops.** Three detached D4s grow from p to mf; a held chord answers.
  Does `porcelain` open up as well as get louder?
- **0:03.75 · Bow.** Listen for an unbroken cello line and the turn into E3.
  `rosin` has a slow attack and a gently moving spectrum.
- **0:07.50 · Call.** Flute attacks lead into a slur and a breath. Compare the
  joins with `nightjar`'s shifting odd harmonics. A written slur is not proof
  of sampled legato.
- **0:11.25 · Clearing.** Can you follow all three lines, the held cello
  diminuendo and the final release? The last beat is a rest.

To reuse a sound, copy `palette.carmen` beside a score, add
`include "palette.carmen";` at the top and put, for example,
`@synth rosin;` at the start of a part. No score-time lanes or defaults change.

## Make a pair

From `carmen-lang`, with Python 3.9+ and cached Rust dependencies:

```sh
cargo build --locked --offline --bin carmen
target=$(cargo metadata --locked --offline --no-deps --format-version=1 |
  python3 -c 'import json,sys; print(json.load(sys.stdin)["target_directory"])')
cli="$target/debug/carmen"
study=examples/after-rain
work=$(mktemp -d)
"$cli" --export wav "$study/after-rain.carmen" "$work/built-in.wav"
"$cli" --set electric=1 --export wav "$study/after-rain.carmen" "$work/electric.wav"
python3 tests/listening/prepare.py "$work/built-in.wav" "$work/electric.wav" "$work/demo"
```

This contrasts the two orchestrations to check the procedure. For an actual
comparison use **two acoustic** renders or **two electronic** renders, changing
one thing at a time. Substitute a rights-cleared local reference WAV as either
input. Match tempo, performance, routing, start, end and effects beforehand;
the script checks dimensions, not musical alignment. Keep the dry originals.

Use mono or stereo 44.1/48 kHz RIFF/WAVE, 16/24/32-bit PCM or float32,
0.4–30 s and at most 12 MiB each. Silence, non-finite values, samples at
either digital rail or higher, unequal lengths/rates/channels and existing
destinations are rejected. Re-render clipped sources with more headroom.

Share **only `demo/listen/`**: two metadata-free 24-bit WAVs. Keep
`demo/private.json` private; it records the input order, paths, randomized
mapping, seed, gain and measurements. Repeat with unchanged files in the
same order, a fresh destination and `--seed <recorded integer>` to reproduce
the pair. Omit the seed for a new randomized pair. Record preference or
“no difference” and a passage-specific reason before revealing the key.

The standard-library meter estimates BS.1770 integrated loudness with
K-weighting, summed channel power, complete 400 ms blocks at 100 ms hops,
the −70 LUFS absolute gate and a −10 LU relative gate. It applies one
constant gain per file, targeting −23 LUFS or a lower common target to
keep both **sample** peaks at or below −3 dBFS. It rechecks the quantized
samples and rejects pairs beyond 0.2 LU. No limiting, resampling, true-peak
measurement, certified meter or inference of listener preference.

## Verify

```sh
CARMEN_CLI="$cli" python3 -B tests/listening/test_prepare.py -v
```

Also set `CARMEN_SF2` to a local General MIDI bank, e.g.
`../carmen-mac/build/Carmen Studio.app/Contents/Resources/SoundFonts/GeneralUser-GS.sf2`,
to test an explicit temporary SoundFont assignment (bank 0; programs 1,
43 and 74). This checks the CLI's sampled path, not Studio's room or device.
Without `CARMEN_CLI` only the offline meter and file tests run.
