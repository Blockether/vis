#!/usr/bin/env python3
"""Check local inference through a token-protected shadow gateway."""

import argparse
import base64
from contextlib import contextmanager, nullcontext
import hashlib
import io
import json
import os
from pathlib import Path
import re
import runpy
import select
import shutil
import socket
import struct
import subprocess
import sys
import tarfile
import tempfile
from threading import Event
import time
import urllib.error
import urllib.request
from urllib.parse import urlencode, urlsplit
import uuid
import wave
import zipfile

LIVE = runpy.run_path(str(Path(__file__).with_name("live-providers.py")))
ROOT = LIVE["ROOT"]
SPEECH = json.loads((ROOT / "crates/inference/vis-inference-native/speech-manifest.json").read_text())
ASR = "parakeet-local"
VIBE = "vibevoice-asr-local"
VIBE_TTS = "vibevoice-local"
VIBE_TTS_PACKS = ("vibevoice-realtime-0.5b-int8", "vibevoice-voice-samples")
QWEN = "qwen3-tts-local"
QWEN_PACKS = ("qwen3-tts-12hz-1.7b-customvoice-int4", "qwen3-tts-12hz-1.7b-base-int4",
              "qwen3-tts-12hz-1.7b-base-vis-export")
TTS = "piper-local"
POCKET = "pocket-tts-local"
LINE = "This is a local voice. A small bird sings in the morning."
LONG_LINE = "The local voice has a clear sound. " * 9
BASE_PACKS = ("parakeet-tdt-0.6b-v3-int8", "piper-en_US-kristin-medium", "voice-samples")
LIVE_PACKS = ("vibevoice-asr-streaming-1.5b-int8", "pocket-tts-int8", "pocket-voice-clips")


class AssetsUnavailable(Exception):
    """The network or offline cache cannot supply an asset."""


def verified(file, sha):
    if not file.is_file():
        return False
    with file.open("rb") as source:
        return hashlib.file_digest(source, "sha256").hexdigest() == sha


def download(root, spec, offline):
    target = root / spec["sha256"]
    if verified(target, spec["sha256"]):
        return target
    if target.exists():
        raise ValueError(f"Checksum mismatch: {target}")
    if offline:
        raise AssetsUnavailable(f"Not in the cache: {spec['url']}")
    with tempfile.TemporaryDirectory(dir=root) as tmp:
        part = Path(tmp) / "download"
        result = subprocess.run([
            "curl", "--fail", "--silent", "--show-error", "--location", "--proto", "=https",
            "--proto-redir", "=https", "--connect-timeout", "10", "--max-time", "900",
            "--output", str(part), spec["url"],
        ], check=False, capture_output=True, text=True)
        if result.returncode in {5, 6, 7, 18, 22, 28, 35, 52, 55, 56, 60}:
            raise AssetsUnavailable(f"{spec['url']}: {result.stderr.strip()}")
        result.check_returncode()
        if not verified(part, spec["sha256"]):
            raise ValueError(f"Checksum mismatch: {spec['url']}")
        part.replace(target)
    return target


def stage(cache, packs, offline):
    downloads, models = cache / "downloads", cache / "models"
    downloads.mkdir(parents=True, exist_ok=True)
    models.mkdir(exist_ok=True)
    for key in packs:
        asset, = (row for row in SPEECH if row["id"] == key)
        model = models / asset["install-dir"]
        if all((model / name).is_file() for name in asset["requires"]):
            continue
        messages = []
        for source in asset["sources"]:
            if source.get("is-token-required"):
                continue
            try:
                with tempfile.TemporaryDirectory(dir=models) as tmp:
                    stage = Path(tmp)
                    if source["kind"] == "archive":
                        archive = download(downloads, source, offline)
                        with tarfile.open(archive, "r:bz2") as packed:
                            packed.extractall(stage, filter="data")
                    else:
                        for file in source["files"]:
                            destination = stage / file["path"]
                            destination.parent.mkdir(parents=True, exist_ok=True)
                            destination.hardlink_to(download(downloads, file, offline))
                    tree = stage / asset["install-dir"]
                    if not tree.is_dir():
                        # Keep the temporary directory owner intact after publication.
                        tree = stage / "tree"
                        tree.mkdir()
                        for child in stage.iterdir():
                            if child != tree:
                                child.replace(tree / child.name)
                    for name in asset["requires"]:
                        if not (tree / name).is_file():
                            raise ValueError(f"The pinned archive has no {name}")
                    tree.replace(model)
            except AssetsUnavailable as error:
                messages.append(str(error))
            else:
                break
        else:
            raise AssetsUnavailable(f"Cannot stage {key}: " + "; ".join(messages))
    return models


def stage_laya(cache, offline):
    manifest = json.loads((ROOT / "crates/inference/vis-inference-native/decisions-manifest.json").read_text())
    model, = (row for row in manifest if row["id"] == "laya-typed-decisions")
    asset = model["artifacts"]["inference-int8"]
    base = cache / "decision-models"
    install = base / model["id"] / model["revision"] / "inference-int8"
    marker = install / ".vis-verified"
    if (marker.is_file() and marker.read_text().strip() == asset["sha256"]
            and all((install / name).is_file() for name in asset["requires"])):
        return base, model
    (cache / "downloads").mkdir(parents=True, exist_ok=True)
    archive = download(cache / "downloads", asset, offline)
    if archive.stat().st_size != asset["bytes"]:
        raise ValueError(f"Incorrect archive size: {asset['file']}")
    install.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(dir=install.parent) as tmp, zipfile.ZipFile(archive) as packed:
        tree = Path(tmp) / "model"
        if sorted(packed.namelist()) != sorted(asset["requires"]):
            raise ValueError(f"Incorrect entries: {asset['file']}")
        for name in asset["requires"]:
            if Path(name).is_absolute() or ".." in Path(name).parts:
                raise ValueError(f"Invalid entry path: {name}")
            path = tree / name
            path.parent.mkdir(parents=True, exist_ok=True)
            with packed.open(name) as source, path.open("wb") as target:
                shutil.copyfileobj(source, target)
        (tree / marker.name).write_text(asset["sha256"] + "\n")
        tree.replace(install)
    return base, model


@contextmanager
def request(host, path, body=None, *, method=None, content="application/json", expected=200, origin=None):
    token = (host.home / "gateway.token").read_text().strip()
    headers = {
        "Accept-Encoding": "identity", "Content-Type": content, "Authorization": f"Bearer {token}",
        "X-Vis-Client": "vis-tui", "X-Vis-Client-Version": "0.9.2",
        "X-Vis-Protocol": "24", "X-Vis-Min-Gateway-Protocol": "24",
    }
    if origin:
        headers["Origin"] = origin
    if body is not None and not isinstance(body, bytes):
        body = json.dumps(body).encode()
    opener = urllib.request.build_opener(urllib.request.ProxyHandler({}))
    req = urllib.request.Request(host.url + path, data=body, headers=headers, method=method)
    codes = (expected,) if isinstance(expected, int) else expected
    try:
        response = opener.open(req, timeout=90)
    except urllib.error.HTTPError as error:
        if error.code not in codes:
            raise RuntimeError(f"{path}: HTTP {error.code} {error.read().decode()}") from error
        response = error
    with response:
        if response.code not in codes:
            raise RuntimeError(f"{path}: expected HTTP {expected}, got {response.code}")
        yield response


def data(host, path, body=None, **options):
    with request(host, path, body, **options) as response:
        return json.load(response)


def check_laya(host, model):
    row = data(host, "/v1/systemone", {
        "model": model["id"], "precision": "int8", "state": "A clear blue sky.",
        "questions": {"weather": {
            "type": "choice", "instructions": "Describe the weather.", "criteria": ["sunny", "rainy"],
        }},
    })
    assert row["model"] == "laya-rl-agent", row
    routing = {"model": model["id"], "model_ref": model["id"],
               "revision": model["revision"], "precision": "int8"}
    assert row["routing"] == routing, row
    answer = row["answers"]["weather"]
    assert answer["choice"] == "sunny" and answer["probabilities"]["sunny"] > 0.8, row
    assert 0 < answer["action"]["act_probability"] <= 1 and row["usage"]["input_tokens"] > 0, row
    print("Laya INT8: the local decision included the choice, action and usage.", flush=True)


def read_wav(response):
    wav = response.read()
    assert response.headers.get_content_type() == "audio/wav", response.headers
    assert int(response.headers["Content-Length"]) == len(wav)
    assert wav[:4] == b"RIFF" and wav[8:12] == b"WAVE"
    with wave.open(io.BytesIO(wav), "rb") as audio:
        assert audio.getnchannels() == 1 and audio.getsampwidth() == 2
        assert audio.getframerate() in {16000, 22050, 24000} and audio.getnframes() > 0
    return wav


def job(host, area, row):
    assert row["phase"] == "queued", row
    path = f"/v1/{area}/jobs/{row['id']}"
    seen = []
    with request(host, path + "/events") as response:
        assert response.headers.get_content_type() == "text/event-stream", response.headers
        for line in response:
            if line.startswith(b"data: "):
                update = json.loads(line[6:])
                seen.append(update)
                if update["is_done"]:
                    break
    assert seen and seen[-1]["phase"] == "done", seen
    result = data(host, path)
    assert result["phase"] == "done" and result["id"] == row["id"], result
    return path, result


def transcript(host, wav, engine, expected):
    row = data(host, f"/v1/voice?engine={engine}", wav, expected=202, content="audio/wav")
    path, result = job(host, "voice", row)
    text = result["text"]
    words = " ".join(re.findall(r"[a-z0-9]+", text.lower()))
    assert expected.lower() in words, (engine, expected, text)
    assert data(host, path, method="DELETE")["is_forgotten"]
    return text


def batch(host, wav, expected):
    features = data(host, "/v1/capabilities")["features"]
    speech, voice = features["speech"], features["voice"]
    assert speech["is_enabled"] and voice["enabled"], features
    assert {ASR, VIBE} <= {engine["id"] for engine in voice["engines"]}, voice
    assert {TTS, POCKET} <= {engine["id"] for engine in speech["engines"]}, speech
    for area, engine in [("voice", ASR), ("speech", TTS)]:
        path = f"/v1/{area}/model?engine={engine}"
        assert data(host, path)["status"] == "ready", path
        assert data(host, path, method="POST")["status"] == "ready", path
    voices = data(host, f"/v1/speech/voices?engine={TTS}")["voices"]
    assert any(v["id"] == "kristin" for v in voices), voices
    with request(host, f"/v1/speech/voices/kristin/sample?engine={TTS}") as response:
        read_wav(response)
    print("Fixture:", transcript(host, wav, ASR, expected), flush=True)
    with request(host, f"/v1/speech?engine={TTS}", {"text": LINE, "voice": "kristin"}) as response:
        generated = read_wav(response)
    print("Round trip:", transcript(host, generated, ASR, "a small bird sings"), flush=True)
    row = data(host, f"/v1/speech?engine={TTS}", {"text": LONG_LINE}, expected=202)
    path, _ = job(host, "speech", row)
    with request(host, path + "/audio") as response:
        read_wav(response)
    assert data(host, path, method="DELETE")["is_forgotten"]



def check_vibe_tts(host):
    path = f"/v1/speech/model?engine={VIBE_TTS}"
    assert data(host, path)["status"] == "ready", path
    voices = data(host, f"/v1/speech/voices?engine={VIBE_TTS}")["voices"]
    assert len(voices) == 25 and voices[0]["id"] == "carter" and voices[0]["is_sample_ready"], voices
    with request(host, f"/v1/speech/voices/carter/sample?engine={VIBE_TTS}") as response:
        read_wav(response)
    body = {"text": LINE, "voice": "carter", "seed": 7}
    path = f"/v1/speech?engine={VIBE_TTS}"
    with request(host, path, body) as response:
        generated = read_wav(response)
    with request(host, path, body) as response:
        assert generated == read_wav(response), "The same seed produced different WAV data"
    print("VibeVoice TTS:", transcript(host, generated, ASR, "a small bird sings"), flush=True)


def check_qwen_tts(host, wav):
    model = f"/v1/speech/model?engine={QWEN}"
    assert data(host, model)["status"] == "ready", model
    voices = data(host, f"/v1/speech/voices?engine={QWEN}")["voices"]
    assert len(voices) == 9 and voices[0]["id"] == "ryan", voices
    speech = f"/v1/speech?engine={QWEN}"
    body = {"text": LINE, "voice": "ryan", "seed": 7}
    with request(host, speech, body) as response:
        generated = read_wav(response)
    with request(host, speech, body) as response:
        assert generated == read_wav(response)
    print("Qwen3-TTS speaker:", transcript(host, generated, ASR, "a small bird sings"), flush=True)
    clip = transcript(host, wav, ASR, "at an ordinary pace")
    query = urlencode({"engine": QWEN, "name": "Test clone", "lang": "en", "text": clip})
    voice = data(host, f"/v1/speech/voices?{query}", wav, expected=201, content="audio/wav")["voice"]
    assert voice["id"] == "test-clone", voice
    assert data(host, f"{model}&voice=test-clone")["status"] == "ready", voice
    with request(host, speech, {**body, "voice": "test-clone"}) as response:
        generated = read_wav(response)
    print("Qwen3-TTS clone:", transcript(host, generated, ASR, "a small bird sings"), flush=True)


ORIGIN = "http://127.0.0.1"
SPOKEN = "The small bird is ready."


def scripted_turn(body):
    messages = body["messages"]
    if not any("hands-free conversation" in json.dumps(row) for row in messages if row["role"] == "system"):
        return None
    reply = json.dumps({"type": "conversation", "text": SPOKEN, "phase": "answer"}) + "\n"
    return {"content": reply}, "stop"


class SteeringFixture:
    def __init__(self, expected):
        self.expected = expected.lower()
        self.started = Event()
        self.advance = Event()
        self.steered = Event()
        self.first_count = 0

    def reply(self, body):
        answer = scripted_turn(body)
        if answer is None:
            return None
        messages = body["messages"]
        users = [row["content"] for row in messages if row["role"] == "user"]
        if not self.started.is_set():
            assert any(row.get("function", {}).get("name") == "py3" for row in body["tools"])
            self.first_count = len(users)
            self.started.set()
            if not self.advance.wait(150):
                raise TimeoutError("The voice client did not queue its second utterance")
            return {"tool_calls": [{"index": 0, "id": "voice-fixture-tool", "type": "function",
                                    "function": {"name": "py3", "arguments": json.dumps({
                                        "code": "print(6 * 7)"})}}]}, "tool_calls"
        if not self.steered.is_set():
            assert len(users) == self.first_count + 1, messages
            words = " ".join(re.findall(r"[a-z0-9]+", json.dumps(users[-1]).lower()))
            assert self.expected in words, users[-1]
            assert any(row["role"] == "tool" and "42" in json.dumps(row["content"])
                       for row in messages), messages
            self.steered.set()
        return answer


class Media:
    def __init__(self, host, row, origin=ORIGIN, expected=101):
        url = urlsplit(host.url)
        self.socket = socket.create_connection((url.hostname, url.port), timeout=5)
        self.buffer = bytearray()
        self.heartbeat = time.monotonic() + 4
        key = base64.b64encode(os.urandom(16)).decode()
        send = f"GET {row['media_path']} HTTP/1.1\r\nHost: {url.netloc}\r\n"
        send += "Connection: Upgrade\r\nUpgrade: websocket\r\nSec-WebSocket-Version: 13\r\n"
        send += f"Origin: {origin}\r\nSec-WebSocket-Key: {key}\r\n"
        send += f"Sec-WebSocket-Protocol: vis-voice.v1, vis-ticket.{row['ticket']}\r\n\r\n"
        try:
            self.socket.sendall(send.encode())
            while b"\r\n\r\n" not in self.buffer:
                self.read_some(time.monotonic() + 10, heartbeat=False)
            head, tail = self.buffer.split(b"\r\n\r\n", 1)
            self.buffer = tail
            status = int(head.split(b" ")[1])
            assert status == expected, head
            if expected == 101:
                digest = hashlib.sha1((key + "258EAFA5-E914-47DA-95CA-C5AB0DC85B11").encode()).digest()
                values = {name.lower(): value for name, value in (
                    line.split(b": ", 1) for line in bytes(head).split(b"\r\n")[1:]
                )}
                assert values[b"sec-websocket-accept"] == base64.b64encode(digest), values
                assert values[b"sec-websocket-protocol"] == b"vis-voice.v1", values
        except BaseException:
            self.socket.close()
            raise

    def __enter__(self):
        return self

    def __exit__(self, *_):
        self.socket.close()

    def send(self, value):
        if isinstance(value, bytes):
            opcode = 2
        else:
            value = json.dumps(value).encode()
            opcode = 1
        size = len(value)
        header = bytes([0x80 | opcode, 0x80 | size]) if size < 126 else struct.pack(">BBH", 0x80 | opcode, 0xFE, size)
        mask = os.urandom(4)
        masked = bytes(n ^ mask[i % 4] for i, n in enumerate(value))
        self.socket.sendall(header + mask + masked)

    def read_some(self, deadline, *, heartbeat=True):
        while True:
            if heartbeat and time.monotonic() >= self.heartbeat:
                self.send({"type": "heartbeat"})
                self.heartbeat = time.monotonic() + 4
            if time.monotonic() > deadline:
                raise TimeoutError("Live voice did not reach its expected state")
            if select.select([self.socket], [], [], 0.1)[0]:
                chunk = self.socket.recv(4096)
                if not chunk:
                    raise EOFError("Live voice socket closed")
                self.buffer.extend(chunk)
                return

    def read(self, n, deadline):
        while n > len(self.buffer):
            self.read_some(deadline)
        data = bytes(self.buffer[:n])
        del self.buffer[:n]
        return data

    def event(self, deadline):
        opcode, size = self.read(2, deadline)
        assert opcode in {0x81, 0x82, 0x88} and size < 128, (opcode, size)
        if size == 126:
            size, = struct.unpack(">H", self.read(2, deadline))
        assert size < 65535
        data = self.read(size, deadline)
        if opcode == 0x81:
            value = json.loads(data)
            assert value["type"] != "error" or not value["fatal"], value
            return value
        if opcode == 0x88:
            raise EOFError(data)
        return data

    def wait(self, name, timeout=100):
        end = time.monotonic() + timeout
        while time.monotonic() < end:
            event = self.event(end)
            if isinstance(event, dict) and event["type"] == name:
                return event
        raise TimeoutError(name)


def pcm24(wav):
    with wave.open(io.BytesIO(wav), "rb") as audio:
        assert audio.getsampwidth() == 2 and audio.getnchannels() == 1
        rate = audio.getframerate()
        frames = audio.readframes(audio.getnframes())
    if rate == 24000:
        return frames
    pcm = tuple(sample for sample, in struct.iter_unpack("<h", frames))
    result = bytearray()
    for i in range(len(pcm) * 24000 // rate):
        pos = i * rate / 24000
        j = int(pos)
        delta = pos - j
        result.extend(struct.pack("<h", round(pcm[j] * (1 - delta) + pcm[min(j+1, len(pcm)-1)] * delta)))
    return bytes(result)


def check_pocket_voice(host, wav, transcript):
    query = urlencode({"engine": POCKET, "name": "Voice fixture", "lang": "en", "text": transcript})
    voice = data(host, f"/v1/speech/voices?{query}", wav, expected=201, content="audio/wav")["voice"]
    voice_id = voice["id"]
    path = f"/v1/speech/voices/{voice_id}"
    engine = f"engine={POCKET}"
    assert any(v["id"] == voice_id for v in data(host, f"/v1/speech/voices?{engine}")["voices"])
    with request(host, f"{path}/sample?{engine}") as response:
        read_wav(response)
    updated = data(host, f"{path}?{engine}", {"name": "Edited fixture"}, method="PATCH")["voice"]
    assert updated["label"] == "Edited fixture", updated
    with request(host, f"/v1/speech?{engine}", {"text": LINE, "voice": voice_id}) as response:
        read_wav(response)
    assert data(host, f"{path}?{engine}", method="DELETE")["is_forgotten"]
    assert data(host, f"{path}/sample?{engine}", expected=404)["error"]
    print("Pocket voice: import, sample, edit, synthesis and removal passed.", flush=True)


def send_utterance(stream, generation, ident, pcm):
    utterance = {"capture_generation": generation, "utterance_id": ident}
    stream.send({"type": "utterance.start", **utterance})
    for offset in range(0, len(pcm), 960):
        stream.send(struct.pack("<III", generation, ident, offset // 2) + pcm[offset:offset+960])
    return utterance


def check_stop(stream, generation, pcm):
    utterance = send_utterance(stream, generation, 3, pcm)
    stream.send({"type": "utterance.end", **utterance})
    end = time.monotonic() + 180
    while True:
        event = stream.event(end)
        if isinstance(event, bytes):
            epoch, _, offset = struct.unpack("<III", event[:12])
            assert offset == 0, event[:12]
            break
    start = time.monotonic()
    stream.send({"type": "output.interrupt", "output_epoch": epoch, "reason": "stop_speech"})
    requested = stream.wait("output.interrupted", timeout=30)
    assert requested["abort"] == "requested" and requested["output_epoch"] == epoch + 1, requested
    end = time.monotonic() + 30
    while True:
        event = stream.event(end)
        assert not isinstance(event, bytes), "PCM escaped the invalidated epoch"
        if event["type"] == "output.interrupted":
            assert event["abort"] == "acknowledged" and event["output_epoch"] == epoch + 1, event
            break
    print(f"Live speech stop: native worker returned in {time.monotonic() - start:.3f} s.", flush=True)


def check_live(host, project_dir, wav, expected, steering):
    path = f"/v1/voice/model?engine={VIBE}"
    assert data(host, path)["status"] == "ready", path
    assert data(host, "/v1/voice/live/capabilities")["available"]
    estimated = transcript(host, wav, VIBE, expected)
    print("VibeVoice batch:", estimated, flush=True)
    check_pocket_voice(host, wav, estimated)
    sid = data(host, "/v1/sessions", {"channel": "tui", "root": str(project_dir)}, expected=201)["id"]
    voice = f"/v1/sessions/{sid}/voice/live"
    request_body = {"schema": 1, "client_id": str(uuid.uuid4()), "language": "en",
                    "privacy": "local_speech", "muted": False}
    # The origin check is independent of ordinary HTTP token authentication.
    row = data(host, voice, request_body, expected=201, origin=ORIGIN)
    with Media(host, row, origin="http://localhost", expected=401):
        pass
    with Media(host, row) as stream:
        with Media(host, row, expected=401):
            pass
        assert data(host, voice, request_body, expected=409, origin=ORIGIN)["error"]["type"] == "voice_busy"
        ready = stream.wait("session.ready", timeout=120)
        generation = ready["state"]["capture_generation"]
        pcm = pcm24(wav)
        utterance = send_utterance(stream, generation, 1, pcm)
        # The pinned fixture has a full model window before capture ends.
        previous = 0
        if len(pcm) >= 24000 * 2 * 4:
            first = stream.wait("transcript", timeout=90)
            assert not first["final"] and first["utterance_id"] == 1, first
            previous = first["revision"]
            assert previous > 0 and first["text"].strip(), first
            print("Live voice: a partial transcript arrived before capture ended.", flush=True)
        stream.send({"type": "utterance.end", **utterance})
        end = time.monotonic() + 120
        while True:
            transcript_event = stream.event(end)
            if isinstance(transcript_event, dict) and transcript_event["type"] == "transcript":
                assert transcript_event["revision"] > previous and transcript_event["utterance_id"] == 1
                previous = transcript_event["revision"]
                if transcript_event["final"]:
                    assert expected.lower() in " ".join(re.findall(r"[a-z0-9]+", transcript_event["text"].lower()))
            if isinstance(transcript_event, dict) and transcript_event["type"] == "utterance.admitted":
                admitted = transcript_event
                break
        assert admitted["utterance_id"] == 1 and admitted["status"] == "running", admitted
        assert admitted["idempotency_key"] == f"voice/{row['voice_session_id']}/1", admitted
        turn = admitted["turn_id"]
        queued = None
        turns = f"/v1/sessions/{sid}/turns"
        try:
            assert steering.started.wait(10), "The loopback provider did not start the first step"
            utterance = send_utterance(stream, generation, 2, pcm)
            stream.send({"type": "utterance.end", **utterance})
            queued = stream.wait("utterance.admitted", timeout=110)
            assert queued["utterance_id"] == 2 and queued["status"] == "queued", queued
            active = data(host, f"{turns}/{turn}")
            assert active["status"] == "streaming", active
        finally:
            steering.advance.set()
        end = time.monotonic() + 180
        collected = bytearray()
        projected = False
        segment = None
        while time.monotonic() < end:
            event = stream.event(end)
            if isinstance(event, bytes):
                epoch, ident, offset = struct.unpack("<III", event[:12])
                assert offset * 2 == len(collected) and 12 < len(event) <= 972, (offset, len(event))
                assert (epoch, ident) == segment, (epoch, ident, segment)
                collected.extend(event[12:])
                stream.send({"type": "playback.receipt", "segment_id": ident,
                             "output_epoch": epoch, "played": len(collected) // 2})
            elif event["type"] == "speech.committed":
                assert event["turn_id"] == turn and event["text"] == SPOKEN, event
                segment = event["output_epoch"], event["segment_id"]
                projected = True
            elif event["type"] == "output.finished":
                assert turn and projected and len(collected) > 1024, event
                assert event["sample_count"] * 2 == len(collected), event
                break
        else:
            raise TimeoutError("The admitted voice turn did not finish playback")
        assert data(host, f"{turns}/{turn}")["status"] == "completed"
        sent = data(host, f"{turns}/{queued['turn_id']}")
        assert steering.steered.is_set(), "The provider did not receive the admitted input"
        assert sent["status"] == "sent" and sent["into_turn_id"] == turn, sent
        print("Live voice: the second utterance reached the running turn after a tool call.", flush=True)
        check_stop(stream, generation, pcm)
        stream.send({"type": "session.end"})
        stream.wait("session.closed")
    snapshot = data(host, voice + "/" + row["voice_session_id"])
    assert snapshot["state"]["capture"] == "off", snapshot
    assert any(receipt["turn_id"] == turn for receipt in snapshot["receipts"]), snapshot
    print("Live voice: final transcript, one turn and played PCM passed.", flush=True)
    return voice, row, snapshot["receipts"]


def check_restart(host, lease):
    voice, row, receipts = lease
    path = f"{voice}/{row['voice_session_id']}"
    assert data(host, path) == {
        "state": {"voice_session_id": row["voice_session_id"], "capture_generation": 0,
                  "output_epoch": 0, "capture": "off", "utterance": "admitted",
                  "agent": "idle", "output": "idle"},
        "receipts": receipts,
    }
    data(host, path, method="DELETE", expected=404)
    with Media(host, row, expected=401):
        pass
    print("Live voice: restart kept receipts without restoring the lease or ticket.", flush=True)

def check_tui(host, project_dir, wav, expected, binary, *, unavailable=False):
    """Use the unchanged TUI, with a WAV in place of its microphone."""
    import fcntl
    import pty
    import signal
    import termios

    helpers = runpy.run_path(str(Path(__file__).with_name("tui-managed.py")))
    sid = data(host, "/v1/sessions", {"channel": "tui", "root": str(project_dir)}, expected=201)["id"]
    fixture = project_dir / "tui-fixture"
    fixture.mkdir()
    recording = fixture / "input.wav"
    recording.write_bytes(wav)
    started = fixture / "started"
    # Keep the executable unchanged. Deny microphone access.
    tui = shutil.copy2(binary, fixture / "vis-tui")
    recorder = fixture / "sox"
    recorder.write_text("""#!/bin/sh
set -eu
for output do :; done
/bin/cp "$VIS_TEST_WAV" "$output"
: > "$VIS_TEST_STARTED"
exec /bin/sleep 45
""")
    recorder.chmod(0o755)
    token = (host.home / "gateway.token").read_text().strip()
    env = dict(host.env, TERM="xterm-256color", LANG="en_US.UTF-8", VIS_GATEWAY_URL=host.url,
               VIS_GATEWAY_TOKEN=token, PATH=f"{fixture}:/usr/bin:/bin",
               VIS_TEST_WAV=str(recording), VIS_TEST_STARTED=str(started))
    pid, fd = pty.fork()
    if pid == 0:
        try:
            os.chdir(project_dir)
            sandbox = "/usr/bin/sandbox-exec"
            os.execve(sandbox, [sandbox, "-p", "(version 1) (allow default) (deny device-microphone)",
                                tui, "--session-id", sid], env)
        finally:
            os._exit(127)
    terminal = helpers["Terminal"](fd)
    try:
        fcntl.ioctl(fd, termios.TIOCSWINSZ, struct.pack("4H", 34, 120, 0, 0))
        until = helpers["until"]
        session_label = f"#{sid[:8]}".encode()
        until("TUI opens the session", lambda: terminal.drain() or session_label in terminal.log)
        terminal.send(b"\x18vv")
        until("fixture recorder is running", lambda: terminal.drain() or started.is_file())
        time.sleep(0.9)
        terminal.send(b"\x18vv")
        label = "TUI shows edition refusal" if unavailable else "TUI inserted the transcript"
        until(label, lambda: terminal.drain()
              or expected.lower().encode() in terminal.log.lower())
    except BaseException:
        print(repr(terminal.log.replace(token.encode(), b"[token]")), file=sys.stderr)
        raise
    finally:
        try:
            os.killpg(pid, signal.SIGTERM)
        except ProcessLookupError:
            pass
        os.close(fd)
        deadline = time.monotonic() + 2
        while not os.waitpid(pid, os.WNOHANG)[0]:
            if time.monotonic() > deadline:
                os.killpg(pid, signal.SIGKILL)
                os.waitpid(pid, 0)
                break
            time.sleep(0.04)
    detail = "showed the edition refusal" if unavailable else "inserted the fixture transcript"
    print(f"TUI dictation: unchanged client {detail}.", flush=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--binary", type=Path, default=ROOT / "target/release/vis")
    parser.add_argument("--sidecars", type=Path, required=True)
    parser.add_argument("--cache", type=Path, required=True, help="Model cache outside the checkout")
    parser.add_argument("--wav", type=Path, help="A PCM WAV to test instead of the pinned Kristin sample")
    parser.add_argument("--expect", help="Expected words for --wav")
    parser.add_argument("--offline", action="store_true", help="Use only verified assets from the model cache")
    parser.add_argument("--packages", type=Path, help="Use these installed runtime packages.")
    parser.add_argument("--resources", type=Path, help="Path to the pinned gateway resources")
    parser.add_argument("--asr-only", action="store_true", help="Run only staged batch ASR.")
    parser.add_argument("--vibe-tts", action="store_true", help="Test pinned VibeVoice speech synthesis")
    parser.add_argument("--qwen-tts", action="store_true", help="Test pinned Qwen speaker and clone")
    parser.add_argument("--live", action="store_true", help="Also stage and test the pinned live models")
    parser.add_argument("--decisions", action="store_true", help="Also stage and test pinned Laya INT8")
    parser.add_argument("--tui", type=Path, help="Unchanged macOS TUI binary for a dictation check")
    args = parser.parse_args()
    if args.tui:
        if sys.platform != "darwin":
            parser.error("The TUI fixture needs the macOS microphone guard")
        args.tui = args.tui.resolve(strict=True)
    if bool(args.wav) != bool(args.expect):
        parser.error("--wav and --expect must be used together")
    args.binary = args.binary.resolve(strict=True)
    args.sidecars = args.sidecars.resolve(strict=True)
    args.cache = args.cache.resolve()
    if args.cache.is_relative_to(ROOT):
        parser.error("Use a model cache outside the checkout")
    for name in ("packages", "resources"):
        value = getattr(args, name)
        if value is not None:
            setattr(args, name, value.resolve(strict=True))
    args.config = "{}\n"
    try:
        packs = (BASE_PACKS[0], BASE_PACKS[2]) if args.asr_only else BASE_PACKS
        if args.live:
            packs += LIVE_PACKS
        if args.vibe_tts:
            packs += VIBE_TTS_PACKS
        if args.qwen_tts:
            packs += QWEN_PACKS
        models = stage(args.cache, packs, args.offline)
        decision_base, decision_model = stage_laya(args.cache, args.offline) if args.decisions else (None, None)
    except AssetsUnavailable as error:
        print(f"SKIP (models not available): {error}", file=sys.stderr)
        return 77
    fixture = args.wav or models / "voice-samples/kristin.wav"
    wav = fixture.read_bytes()
    steering = SteeringFixture(args.expect or "at an ordinary pace") if args.live else None
    provider = (LIVE["provider"](chat=steering.reply if steering else scripted_turn)
                if args.live or args.tui else nullcontext(None))
    with tempfile.TemporaryDirectory(prefix="vg-voice-") as temp, provider as port:
        root = Path(temp)
        project_dir = root / "work"
        project_dir.mkdir()
        if port:
            args.config = f"""providers:
  - id: script
    base_url: http://127.0.0.1:{port}/v1
    api_style: openai-compatible-chat
    api_key: loopback-fixture
    models:
      - name: script-chat
        is_tools_supported: true
"""
        env = {"VIS_INFERENCE_LIB_DIR": str(args.sidecars), "VIS_SPEECH_MODELS_DIR": str(models)}
        if decision_base:
            env["VIS_DECISION_MODELS_DIR"] = str(decision_base)
        with LIVE["gateway"](args, root / "state", root / "user", extra_env=env) as host:
            if args.asr_only:
                print("Fixture:", transcript(host, wav, ASR, args.expect or "at an ordinary pace"), flush=True)
                return 0
            batch(host, wav, args.expect or "at an ordinary pace")
            if decision_model:
                check_laya(host, decision_model)
            if args.vibe_tts:
                check_vibe_tts(host)
            if args.qwen_tts:
                check_qwen_tts(host, wav)
            if args.live:
                lease = check_live(host, project_dir, wav, args.expect or "at an ordinary pace", steering)
            if args.tui:
                check_tui(host, project_dir, wav, args.expect or "at an ordinary pace", args.tui)
        if args.live:
            with LIVE["gateway"](args, root / "state", root / "user", reuse=True,
                                 extra_env={**env, "VIS_INFERENCE_LIB_DIR": str(root / "no-sidecar")}) as host:
                check_restart(host, lease)
        corrupt = root / "corrupt-sidecar"
        corrupt.mkdir()
        for path in args.sidecars.iterdir():
            if path.suffix in {".dylib", ".so", ".dll"}:
                (corrupt / path.name).write_text("Not a library.\n")
        for case in ("no-sidecar", "corrupt-sidecar"):
            with LIVE["gateway"](args, root / f"{case}-state", root / f"{case}-user", reuse=True,
                                 extra_env={**env, "VIS_INFERENCE_LIB_DIR": str(root / case)}) as host:
                assert not data(host, "/v1/voice/live/capabilities")["available"]
                assert data(host, "/v1/voice", b"RIFF", expected=501, content="audio/wav")["error"]
                if decision_model:
                    refusal = data(host, "/v1/systemone", {"model": decision_model["id"]}, expected=409)
                    assert refusal["error"]["reason"] == "model-not-installed", refusal
    print("Local speech passed. Missing or corrupt sidecars left local speech unavailable.")
    return 0


if __name__ == "__main__":
    sys.exit(main())
