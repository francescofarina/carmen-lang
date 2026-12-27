# Native audio benchmarks

From the crate root, use the same Rust toolchain, machine and power settings for
each revision. The tests warm up once and report the median of five runs. They
do not enforce timing thresholds in CI.

```sh
export CARGO_TARGET_DIR="$PWD/target/audio-perf"
cargo test --locked --release --test mod benchmark_native_audio -- --ignored --nocapture
cargo test --locked --release --lib audio
```

The first command measures `import_audio_samples` on a repeating three-tone
attack at 44.1 kHz, including downsampling, drafting and validation but not
file decoding. Compare the draft and warning fingerprints within the same
toolchain. The second workload fills prepared stereo buffers in 8,192-frame
blocks. It excludes parsing, file I/O, SoundFonts and reverb. This is **not**
a benchmark of Studio's default sampled playback or the short mono preview.
The library tests check all 88 keys against the original per-window projection,
harmonics against direct sines, and out-of-order chunk reads against a dry render.

On an Apple M4 Max (arm64, Rust 1.100.1), the same benchmark run against
`9086515` and then the optimized engine gave these example medians:

- Import, 0.5 / 10 / 60 seconds: 2.21 / 61.0 / 369.6 ms → 0.90 / 14.6 / 85.7 ms.
  All three draft and warning fingerprints matched.
- Eight seconds of one sine, six-note piano and six-note ten-partial morph
  with `fp`: 2.49 / 46.7 / 74.4 ms → 2.16 / 20.2 / 27.7 ms.

## Optional Apple GPU probe

This is a standalone experiment, not an engine dependency. It requires an
Apple GPU with 32-lane SIMD groups, a Metal-capable session and `swiftc`.
Use the target directory above and run:

```sh
xcrun swiftc -O tests/perf/metal_cqt.swift -o target/audio-perf/metal_cqt
cargo test --locked --release --lib benchmark_metal_cqt -- --ignored --nocapture
```

Both paths receive identical 11,025 Hz mono samples and return 88 dB values
per hop. This measures only the Constant-Q stage. The warm Metal time includes
coefficient generation and packing, shared-buffer copies, dispatch, waiting
and reading results back as doubles. Setup (device, shader and pipeline) and
first dispatch are reported separately. Neither time includes process I/O.
The test compares bin errors and passes both outputs through the same Rust
detector to check pitches and unquantized start and end times.

Across two runs on that M4 Max the 60-second case took 81.7–82.4 ms on the CPU
and 3.94–4.34 ms warm with Metal (2.63–2.70 ms GPU execution). Its first
projection took 7.27–7.85 ms after 41–44 ms of setup. The 0.5-second case took
0.81–0.82 ms on CPU and 1.04–1.07 ms warm with Metal. Across all clip lengths,
setup alone ranged from 41 to 118 ms. The
single-precision GPU results differed by up to 0.059 dB overall and 0.000035 dB
for bins at or above −56 dB. Detected notes matched on these synthetic clips.
Before considering a backend, measure full imports on real recordings,
especially near decision thresholds, and check setup and peak memory on other
Macs. The production detector remains portable double-precision CPU code.
