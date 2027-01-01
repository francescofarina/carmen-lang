"""Prepare one anonymous, loudness-matched pair from two aligned WAV excerpts."""

import argparse
import json
import math
import random
import secrets
import struct
from array import array
from dataclasses import dataclass
from pathlib import Path


MAX_BYTES = 12 * 1024 * 1024
MAX_SECONDS = 30
MAX_CHUNKS = 128
TARGET_LUFS = -23.0
PEAK_DBFS = -3.0
MATCH_LU = 0.2

# BS.1770 K-weighting: shelf (b0, b1, b2, a1, a2), then RLB (1, -2, 1, a1, a2).
K_FILTERS = {
    44100: (1.530841230050348, -2.650979995154730, 1.169079079921587,
            -1.663655113256020, 0.712595428073225, -1.989169673629796, 0.989199035787039),
    48000: (1.535124859586970, -2.691696189406381, 1.198392810852850,
            -1.690659293182410, 0.732480774215850, -1.990047454833980, 0.990072250366210),
}


@dataclass
class Audio:
    rate: int
    channels: int
    samples: array

    @property
    def frames(self):
        return len(self.samples) // self.channels


def read_audio(path):
    if not path.is_file() or path.stat().st_size > MAX_BYTES:
        raise ValueError(f"{path}: expected a regular WAV file of at most 12 MiB")
    with path.open("rb") as src:
        raw = src.read(MAX_BYTES + 1)
    if not 12 <= len(raw) <= MAX_BYTES or raw[:4] != b"RIFF" or raw[8:12] != b"WAVE":
        raise ValueError(f"{path}: expected RIFF/WAVE")
    if struct.unpack_from("<I", raw, 4)[0] != len(raw) - 8:
        raise ValueError(f"{path}: incorrect RIFF length")

    chunks = {}
    pos = 12
    for _ in range(MAX_CHUNKS):
        if pos + 8 > len(raw):
            break
        name, size = struct.unpack_from("<4sI", raw, pos)
        pos += 8
        end = pos + size
        if end > len(raw):
            raise ValueError(f"{path}: truncated chunk")
        if name in (b"fmt ", b"data"):
            if name in chunks:
                raise ValueError(f"{path}: duplicate audio chunk")
            chunks[name] = memoryview(raw)[pos:end]
        pos = end if end == len(raw) else end + (size & 1)
    if pos != len(raw) or len(chunks) != 2 or len(chunks[b"fmt "]) < 16:
        raise ValueError(f"{path}: invalid WAV chunks")

    fmt, data = chunks[b"fmt "], chunks[b"data"]
    kind, channels, rate, speed, stride, bits = struct.unpack_from("<HHIIHH", fmt)
    if kind == 0xFFFE:
        if (len(fmt) != 40 or struct.unpack_from("<HH", fmt, 16) != (22, bits)
                or fmt[28:] != bytes.fromhex("00001000800000aa00389b71")):
            raise ValueError(f"{path}: unsupported extensible WAV format")
        kind = struct.unpack_from("<I", fmt, 24)[0]
    if channels not in (1, 2) or rate not in K_FILTERS:
        raise ValueError(f"{path}: expected mono or stereo at 44.1 or 48 kHz")
    if not ((kind == 1 and bits in (16, 24, 32)) or (kind == 3 and bits == 32)):
        raise ValueError(f"{path}: expected 16/24/32-bit PCM or 32-bit IEEE float")
    if stride != channels * (bits // 8) or speed != rate * stride or len(data) % stride:
        raise ValueError(f"{path}: malformed frame layout")
    if not 4 * (rate // 10) <= len(data) // stride <= rate * MAX_SECONDS:
        raise ValueError(f"{path}: use a 0.4–30 second excerpt")

    if bits == 24:
        values = (hi * 256 + lo for lo, hi in struct.iter_unpack("<Bh", data))
    else:
        code = "<f" if kind == 3 else ("<h" if bits == 16 else "<i")
        values = (v for (v,) in struct.iter_unpack(code, data))
    scale = 1 if kind == 3 else 1 << (bits - 1)
    ceiling = 1 if kind == 3 else scale - 1
    samples = array("d")
    for value in values:
        if not -scale < value < ceiling:
            raise ValueError(f"{path}: clipped, full-scale or non-finite sample")
        samples.append(value / scale)
    audio = Audio(rate, channels, samples)
    assert audio.frames * stride == len(data)
    return audio


def integrated_lufs(audio):
    b0, b1, b2, a1, a2, r1, r2 = K_FILTERS[audio.rate]
    hop = audio.rate // 10
    energy = [0.0] * (audio.frames // hop)
    assert 4 <= len(energy) <= MAX_SECONDS * 10
    for channel in range(audio.channels):
        z1 = z2 = z3 = z4 = 0.0
        start = channel
        for i in range(len(energy)):
            end = start + hop * audio.channels
            total = 0.0
            for j in range(start, end, audio.channels):
                x = audio.samples[j]
                y = b0 * x + z1
                z1 = b1 * x - a1 * y + z2
                z2 = b2 * x - a2 * y
                out = y + z3
                z3 = -2 * y - r1 * out + z4
                z4 = y - r2 * out
                total += out * out
            energy[i] += total / hop
            start = end
        assert start - channel <= len(audio.samples)

    blocks = [sum(energy[i:i + 4]) / 4 for i in range(len(energy) - 3)]
    absolute = 10 ** ((-70 + 0.691) / 10)
    audible = [power for power in blocks if power > absolute]
    if not audible:
        raise ValueError("silent or below the -70 LUFS absolute gate")
    relative = sum(audible) / len(audible) / 10
    gated = [power for power in audible if power > relative]
    return -0.691 + 10 * math.log10(sum(gated) / len(gated))


def levels(audio):
    loudness = integrated_lufs(audio)
    peak = max(map(abs, audio.samples))
    return loudness, 20 * math.log10(peak)


def encode_matched(audio, gain_db):
    scale = 1 << 23
    gain = 10 ** (gain_db / 20)
    pcm = bytearray()
    for i, sample in enumerate(audio.samples):
        value = round(sample * gain * scale)
        if not -scale < value < scale - 1:
            raise ValueError("normalization would clip")
        pcm.extend(value.to_bytes(3, "little", signed=True))
        audio.samples[i] = value / scale
    assert len(pcm) == audio.frames * audio.channels * 3
    size = len(pcm)
    if size & 1:
        pcm.append(0)
    stride = audio.channels * 3
    header = struct.pack(
        "<4sI4s4sIHHIIHH4sI",
        b"RIFF", 36 + len(pcm), b"WAVE", b"fmt ", 16, 1, audio.channels,
        audio.rate, stride * audio.rate, stride, 24, b"data", size,
    )
    return header + pcm


def prepare(left, right, destination, seed):
    if not 0 <= seed < 2**64:
        raise ValueError("seed must be an unsigned 64-bit integer")
    if destination.exists():
        raise FileExistsError(f"{destination} already exists; choose a new directory")

    sources = [(1, left), (2, right)]
    random.Random(seed).shuffle(sources)
    a, b = (read_audio(path) for _, path in sources)
    if (a.rate, a.channels, a.frames) != (b.rate, b.channels, b.frames):
        raise ValueError("align sample rates, channel counts and frame counts before comparing")
    before = [levels(a), levels(b)]
    target = min(TARGET_LUFS, *(lu + PEAK_DBFS - peak - 0.00001 for lu, peak in before))
    key = {"seed": seed, "rate": a.rate, "channels": a.channels, "frames": a.frames,
           "target_lufs": target, "candidates": {}}
    files = {}
    for label, (index, path), audio, (lu, peak) in zip("AB", sources, (a, b), before):
        gain = target - lu
        files[label] = encode_matched(audio, gain)
        matched, maximum = levels(audio)
        if abs(matched - target) > MATCH_LU / 2 or maximum > PEAK_DBFS:
            raise ValueError("could not match within 0.2 LU and peak limit; choose another excerpt")
        key["candidates"][label] = {
            "input": index, "source": str(path.resolve()),
            "input_lufs": lu, "input_peak_dbfs": peak,
            "gain_db": gain, "output_lufs": matched, "output_peak_dbfs": maximum,
        }

    destination.mkdir(mode=0o700)
    with (destination / "private.json").open("x", encoding="utf-8") as out:
        json.dump(key, out, indent=2, allow_nan=False)
        out.write("\n")
    listen = destination / "listen"
    listen.mkdir()
    for label, payload in files.items():
        with (listen / f"{label}.wav").open("xb") as out:
            out.write(payload)
    return key


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("left", type=Path)
    parser.add_argument("right", type=Path)
    parser.add_argument("destination", type=Path, help="a new directory (parent must exist)")
    parser.add_argument("--seed", type=int, default=secrets.randbits(64))
    args = parser.parse_args()
    try:
        result = prepare(args.left, args.right, args.destination, args.seed)
    except (OSError, ValueError) as error:
        parser.error(str(error))
    print(f"Matched to {result['target_lufs']:.2f} LUFS. Share only {args.destination / 'listen'}.")
