import json
import math
import os
import shutil
import struct
import subprocess
import tempfile
import unittest
import wave
from array import array
from pathlib import Path

import prepare


def tone(rate=48000, hz=1000, amplitude=0.1, frames=24000):
    return array("d", (amplitude * math.sin(2 * math.pi * hz * i / rate)
                       for i in range(frames)))


def write_float(path, samples, rate=48000):
    data = struct.pack(f"<{len(samples)}f", *samples)
    fmt = struct.pack("<HHIIHH", 3, 1, rate, rate * 4, 4, 32)
    body = (b"WAVEfmt " + struct.pack("<I", len(fmt)) + fmt
            + b"JUNK\x08\0\0\0identity" + b"data" + struct.pack("<I", len(data)) + data)
    path.write_bytes(b"RIFF" + struct.pack("<I", len(body)) + body)


class ListeningTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)
        self.left = self.root / "first.wav"
        self.right = self.root / "second.wav"
        self.dest = self.root / "comparison"

    def test_loudness_reference_and_gates(self):
        for rate in (44100, 48000):
            for hz, expected in [(100, -24.83), (1000, -23), (10000, -19.65)]:
                mono = tone(rate, hz, 10 ** (-23 / 20), rate)
                stereo = array("d", (s for sample in mono for s in (sample, sample)))
                lu, peak = prepare.levels(prepare.Audio(rate, 2, stereo))
                self.assertAlmostEqual(lu, expected, delta=0.04)
                self.assertAlmostEqual(peak, -23, delta=0.01)
                mono_lu = prepare.integrated_lufs(prepare.Audio(rate, 1, mono))
                self.assertAlmostEqual(lu - mono_lu, 10 * math.log10(2), places=6)
        quiet = tone(amplitude=0.001, frames=96000)
        gated = prepare.integrated_lufs(prepare.Audio(48000, 1, tone() + quiet))
        silence = array("d", [0]) * len(quiet)
        silent_tail = prepare.integrated_lufs(prepare.Audio(48000, 1, tone() + silence))
        self.assertAlmostEqual(gated, silent_tail, delta=0.01)

    def test_extensible_pcm32_and_clipped_integers(self):
        subtype = bytes.fromhex("0100000000001000800000aa00389b71")
        fmt = struct.pack("<HHIIHHHHI", 0xFFFE, 1, 48000, 192000, 4, 32, 22, 32, 4)
        for sample in (1 << 29, 2**31 - 1, -(2**31)):
            data = struct.pack("<i", sample) * 24000
            body = (b"WAVEfmt " + struct.pack("<I", 40) + fmt + subtype
                    + b"data" + struct.pack("<I", len(data)) + data)
            self.left.write_bytes(b"RIFF" + struct.pack("<I", len(body)) + body)
            if sample == 1 << 29:
                self.assertEqual(prepare.read_audio(self.left).samples[0], 0.25)
            else:
                with self.assertRaisesRegex(ValueError, "full-scale"):
                    prepare.read_audio(self.left)

    def test_anonymous_repeatable_pair(self):
        write_float(self.left, tone(frames=24001))
        with wave.open(str(self.right), "wb") as wav:
            wav.setparams((1, 2, 48000, 24001, "NONE", ""))
            wav.writeframes(b"".join(struct.pack("<h", round(s * 32768))
                                     for s in tone(hz=440, amplitude=0.5, frames=24001)))
        first = prepare.prepare(self.left, self.right, self.dest, 0)
        self.assertEqual(first, json.loads((self.dest / "private.json").read_text()))
        self.assertEqual(first["seed"], 0)
        self.assertEqual(first["target_lufs"], -23)
        public = self.dest / "listen"
        self.assertEqual(sorted(p.name for p in public.iterdir()), ["A.wav", "B.wav"])
        rerun = self.root / "rerun"
        self.assertEqual(prepare.prepare(self.left, self.right, rerun, 0), first)
        reversed_key = prepare.prepare(self.left, self.right, self.root / "other", 1)
        self.assertEqual(first["candidates"]["A"], reversed_key["candidates"]["B"])
        for name in ("A.wav", "B.wav"):
            path = public / name
            self.assertNotIn(b"identity", path.read_bytes())
            self.assertEqual(path.read_bytes(), (rerun / "listen" / name).read_bytes())
            with wave.open(str(path)) as wav:
                self.assertEqual((wav.getsampwidth(), wav.getnframes()), (3, 24001))
            lu, peak = prepare.levels(prepare.read_audio(path))
            self.assertAlmostEqual(lu, -23, delta=0.1)
            self.assertLessEqual(peak, -3)
        with self.assertRaises(FileExistsError):
            prepare.prepare(self.left, self.right, self.dest, 1)
        self.assertEqual(first, json.loads((self.dest / "private.json").read_text()))

    def test_high_crest_factor_lowers_both_not_just_one(self):
        samples = tone(amplitude=0.002)
        samples[600] = 0.95
        write_float(self.left, samples)
        write_float(self.right, tone())
        key = prepare.prepare(self.left, self.right, self.dest, 52)
        self.assertLess(key["target_lufs"], -23)
        a, b = key["candidates"].values()
        self.assertAlmostEqual(a["output_lufs"], b["output_lufs"], delta=0.2)
        self.assertLessEqual(max(a["output_peak_dbfs"], b["output_peak_dbfs"]), -3)

    def test_reject_before_writing(self):
        write_float(self.left, tone())

        def reject():
            with self.assertRaises(ValueError):
                prepare.prepare(self.left, self.right, self.dest, 7)
            self.assertFalse(self.dest.exists())

        for value in (1.0, -1.0, 1.1, math.nan, math.inf):
            samples = tone()
            samples[-1] = value
            write_float(self.right, samples)
            reject()
        for samples in (tone(amplitude=0), tone(amplitude=0.00001), tone(frames=4), tone(frames=24001)):
            write_float(self.right, samples)
            reject()
        write_float(self.right, tone(), rate=44100)
        reject()
        self.right.write_bytes(self.left.read_bytes()[:-1])
        reject()
        self.right.write_bytes(b"not a WAV")
        reject()
        with self.right.open("wb") as stream:
            stream.truncate(prepare.MAX_BYTES + 1)
        reject()

    @unittest.skipUnless(os.getenv("CARMEN_CLI"), "set CARMEN_CLI for the real render check")
    def test_after_rain(self):
        score = Path(__file__).resolve().parents[2] / "examples/after-rain/after-rain.carmen"

        def export(fmt, mode=0, source=score):
            return subprocess.check_output(
                [os.environ["CARMEN_CLI"], "--set", f"electric={mode}", "--export", fmt, source],
                timeout=60,
            )

        self.assertEqual(export("midi"), export("midi", 1))
        self.left.write_bytes(export("wav"))
        self.right.write_bytes(export("wav", 1))
        dry, electric = map(prepare.read_audio, (self.left, self.right))
        self.assertEqual((dry.rate, dry.channels, dry.frames), (44100, 2, 992250))
        self.assertEqual(electric.frames, dry.frames)
        solo_samples = dry.frames * dry.channels // 6
        for i in range(3):
            solo = slice(i * solo_samples, (i + 1) * solo_samples)
            self.assertGreater(max(map(abs, dry.samples[solo])), 0.001)
            self.assertGreater(max(map(abs, electric.samples[solo])), 0.001)
            self.assertNotEqual(dry.samples[solo], electric.samples[solo])
        brightness = []
        for i in range(3):
            start = round(i * (30 / 96) * electric.rate)
            note = electric.samples[(start + 400) * 2:(start + 4600) * 2:2]
            high = sum((a - b) ** 2 for a, b in zip(note, note[1:]))
            brightness.append(high / sum(x * x for x in note))
        self.assertLess(brightness[0], brightness[1])
        self.assertLess(brightness[1], brightness[2])
        prepare.prepare(self.left, self.right, self.dest, 2027)

        if os.getenv("CARMEN_SF2"):
            bank = Path(os.environ["CARMEN_SF2"])
            self.assertTrue(bank.is_file() and bank.stat().st_size <= 256 * 1024 * 1024)
            shutil.copyfile(bank, self.root / "bank.sf2")
            shutil.copyfile(score.with_name("palette.carmen"), self.root / "palette.carmen")
            sampled = self.root / "sampled.carmen"
            programs = [("Piano", 1), ("Cello", 43), ("Flute", 74)]
            routes = "".join(f'@soundfont (1, "{part}", "bank.sf2", 0, {program});\n'
                             for part, program in programs)
            sampled.write_text(routes + score.read_text())
            bank_wav = self.root / "bank.wav"
            bank_wav.write_bytes(export("wav", source=sampled))
            self.assertNotEqual(bank_wav.read_bytes(), self.left.read_bytes())
            prepare.prepare(self.left, bank_wav, self.root / "acoustic", 11)


if __name__ == "__main__":
    unittest.main()
