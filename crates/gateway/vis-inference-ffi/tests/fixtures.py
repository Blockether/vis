"""Make 16 kHz fixtures with the macOS Polish system voice. No microphone."""
import json
import struct
import subprocess
import sys
import wave
from pathlib import Path

root = Path(sys.argv[1])
root.mkdir(parents=True, exist_ok=True)
for model in json.loads(Path("target/vis-transcribe/models.json").read_text()):
    if model["id"].startswith("fireredvad"):
        bad = root / "bad" / model["install-dir"]
        bad.mkdir(parents=True, exist_ok=True)
        for file in model["files"]:
            (bad / file["path"]).write_bytes(bytes(file["bytes"]))


def voice(name, text):
    source = root / "voice.aiff"
    target = root / name
    subprocess.run(["say", "-v", "Zosia", "-o", source, text], check=True)
    subprocess.run(["afconvert", "-f", "WAVE", "-d", "LEI16@16000", "-c", "1",
                    source, target], check=True)
    return target


def write_float(name, samples):
    header = struct.pack("<4sI8sIHHIIHH4sI", b"RIFF", 36 + len(samples), b"WAVEfmt ",
                         16, 3, 1, 16000, 64000, 4, 32, b"data", len(samples))
    (root / name).write_bytes(header + samples)


phrase = voice("pl16.wav", "Dzień dobry. Dzisiaj jest piękna pogoda. Idziemy na spacer do parku.")
with wave.open(str(phrase)) as wav:
    raw = wav.readframes(wav.getnframes())
samples = b"".join(struct.pack("<f", x / 32768) for x, in struct.iter_unpack("<h", raw))
write_float("pl.wav", samples)
write_float("long.wav", (samples + bytes(32000)) * 6)
voice("tak.wav", "Tak.")
