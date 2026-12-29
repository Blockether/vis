"""The Speech API: voices, synthesis and transcription over the canonical routes."""

import asyncio
import json
from urllib.parse import parse_qs, urlsplit

import pytest
from blockether.vis import AsyncClient, Client, Voice, aio, errors, speech
from sdk_paths import CONTRACT
from test_client import compatible, endpoint

ANSWERS = json.loads((CONTRACT / "fixtures/gateway-answers.json").read_text())
LISTED = ANSWERS["answers"]["GET /v1/speech/voices"]
WAV = b"RIFF\x24\x00\x00\x00WAVEfmt "


def respond(method, path, raw):
    if result := compatible(method, path, raw):
        return result
    url = urlsplit(path)
    query = {k: v[0] for k, v in parse_qs(url.query).items()}
    route = url.path
    if route == "/v1/speech/voices" and method == "GET":
        return 200, LISTED
    engine = LISTED["engine"] | {"id": query.get("engine", LISTED["engine"]["id"])}
    if route == "/v1/speech/voices" and method == "POST":
        assert raw == WAV
        return 201, {
            "engine": engine,
            "voice": {
                "id": "anna",
                "label": query["name"],
                "language": query.get("lang"),
                "clip_text": query.get("text"),
                "is_imported": True,
            },
        }
    if route == "/v1/speech/voices/anna" and method == "PATCH":
        body = json.loads(raw)
        return 200, {
            "engine": engine,
            "voice": {
                "id": "anna",
                "label": body.get("name", "Anna"),
                "is_imported": True,
            },
        }
    if route.startswith("/v1/speech/voices/") and method == "DELETE":
        if route.endswith("/anna"):
            return 200, {"is_forgotten": True}
        return 404, {"error": {"code": "voice-not-found", "message": "missing"}}
    if route == "/v1/speech" and method == "POST":
        body = json.loads(raw)
        if len(body["text"]) < 20:
            return 200, WAV, "audio/wav"
        return 202, {"id": "vj_1", "is_done": False, "phase": "queued"}
    if route in {"/v1/speech/jobs/vj_1/events", "/v1/voice/jobs/vj_2/events"}:
        job_id = route.split("/")[4]
        _, job = respond("GET", route.removesuffix("/events"), b"")
        name = "speech.job" if job_id == "vj_1" else "voice.job"
        return (
            200,
            f"event: {name}\ndata: {json.dumps(job)}\n\n".encode(),
            ("text/event-stream"),
        )
    if route == "/v1/speech/jobs/vj_1":
        return 200, {
            "id": "vj_1",
            "is_done": True,
            "phase": "done",
            "engine": "vibevoice-local",
        }
    if route == "/v1/speech/jobs/vj_1/audio":
        return 200, WAV + b"long", "audio/wav"
    if route == "/v1/voice" and method == "POST":
        return 202, {"id": "vj_2", "is_done": False, "phase": "queued"}
    if route == "/v1/voice/jobs/vj_2":
        return 200, {
            "id": "vj_2",
            "is_done": True,
            "phase": "done",
            "text": "Hello there.",
            "engine": "parakeet-local",
        }
    return 404, {"error": {"code": "missing", "message": "missing"}}


def test_voices_are_listed_with_their_engine():
    with endpoint(respond) as (url, calls), Client.gateway(url):
        listed = Voice.list()
        assert calls[-1][1] == "/v1/speech/voices"
        assert len(listed) == len(LISTED["voices"])
        for voice in (listed[0], Voice.get("savannah")):
            assert (voice.id, voice.label, voice.name) == (
                "savannah",
                "Savannah",
                "Savannah",
            )
            assert (voice.engine, voice.language) == ("pokka-local", "en-us")
            assert (voice.transcript, voice.is_imported) == (None, False)
        with pytest.raises(errors.GatewayError):
            Voice.get("missing")


def test_a_voice_keeps_the_engine_that_made_it():
    """A call without an engine named an engine that no gateway has."""
    with endpoint(respond) as (url, calls), Client.gateway(url):
        voice = Voice.create(WAV, "Anna", transcript="Hi, I am Anna.")
        assert calls[-1][1] == "/v1/speech/voices?name=Anna&text=Hi%2C+I+am+Anna."
        assert (voice.engine, voice.name) == ("pokka-local", "Anna")
        assert voice.transcript == "Hi, I am Anna."
        voice = Voice.create(WAV, "Anna", engine="other-local")
        assert voice.update(name="Anna B").engine == "other-local"
        assert calls[-1][1] == "/v1/speech/voices/anna?engine=other-local"
        with pytest.raises(errors.GatewayError):
            voice.sample()
        assert calls[-1][1] == "/v1/speech/voices/anna/sample?engine=other-local"
        assert voice.delete() is True
        assert calls[-1][1] == "/v1/speech/voices/anna?engine=other-local"
        voice.delete(engine="third-local")
        assert calls[-1][1] == "/v1/speech/voices/anna?engine=third-local"


def test_a_voice_is_added_updated_and_removed(tmp_path):
    clip = tmp_path / "anna.wav"
    clip.write_bytes(WAV)
    with endpoint(respond) as (url, calls), Client.gateway(url):
        voice = Voice.create(clip, "Anna", language="en", transcript="Hi, I am Anna.")
        assert (voice.id, voice.label, voice.clip_text) == (
            "anna",
            "Anna",
            "Hi, I am Anna.",
        )
        assert voice.update(name="Anna B").label == "Anna B"
        assert json.loads(calls[-1][3]) == {"name": "Anna B"}
        voice.update(language=None)
        assert json.loads(calls[-1][3]) == {"language": None}
        assert voice.delete() is True
        with pytest.raises(ValueError):
            voice.update()
        with pytest.raises(ValueError):
            Voice.create(WAV, " ")


def test_speak_returns_inline_audio_and_waits_for_a_job():
    with endpoint(respond) as (url, calls), Client.gateway(url):
        short = speech.speak("Hi.", voice="emma", engine="vibevoice-local", seed=7)
        assert (short.content, short.media_type, short.seed) == (WAV, "audio/wav", 7)
        assert json.loads(calls[-1][3]) == {"text": "Hi.", "voice": "emma", "seed": 7}
        long = speech.speak("A longer line that becomes a gateway job.", voice="emma")
        assert long.content == WAV + b"long"
        assert long.engine == "vibevoice-local"
        with pytest.raises(ValueError):
            speech.speak("Hi.", seed=-1)


def test_transcribe_waits_for_the_job(tmp_path):
    with endpoint(respond) as (url, calls), Client.gateway(url):
        heard = speech.transcribe(WAV, engine="parakeet-local")
        assert (heard.text, heard.engine) == ("Hello there.", "parakeet-local")
        assert any(call[1] == "/v1/voice?engine=parakeet-local" for call in calls)


@pytest.mark.parametrize("direction", ["speech", "voice"])
@pytest.mark.parametrize("flavor", ["sync", "async"])
def test_a_job_wait_follows_the_job_stream(direction, flavor):
    # Audit row 6: a job wait read the job every 250 ms until it was done.
    from blockether.vis._contracts import definition

    names = {
        b["x-vis-direction"]: b["const"]
        for b in definition("gateway", "job_event_type")["oneOf"]
    }
    name = names["synthesize" if direction == "speech" else "transcribe"]
    job = {"id": "vj_3", "engine": "vibevoice-local", "text": "Hi there."}

    def stream(method, path, raw):
        if result := compatible(method, path, raw):
            return result
        route = urlsplit(path).path
        if method == "POST":
            return 202, {**job, "is_done": False, "phase": "queued"}
        if route == f"/v1/{direction}/jobs/vj_3/events":
            frames = [
                {**job, "is_done": False, "phase": "running"},
                {**job, "is_done": True, "phase": "done"},
            ]
            body = b"".join(
                f"event: {name}\ndata: {json.dumps(f)}\n\n".encode() for f in frames
            )
            return 200, body, "text/event-stream"
        if route == "/v1/speech/jobs/vj_3/audio":
            return 200, WAV, "audio/wav"
        return 404, {"error": {"code": "missing", "message": "missing"}}

    async def arun(url):
        async with AsyncClient.gateway(url):
            if direction == "speech":
                assert (
                    await aio.speech.speak("A sentence long enough.")
                ).engine == "vibevoice-local"
            else:
                assert (await aio.speech.transcribe(WAV)).text == "Hi there."

    with endpoint(stream) as (url, calls):
        if flavor == "async":
            asyncio.run(arun(url))
        else:
            with Client.gateway(url):
                if direction == "speech":
                    assert (
                        speech.speak("A sentence long enough.").engine
                        == "vibevoice-local"
                    )
                else:
                    assert speech.transcribe(WAV).text == "Hi there."
        assert f"/v1/{direction}/jobs/vj_3" not in [c[1] for c in calls]


def test_saved_audio_creates_its_directory(tmp_path):
    with endpoint(respond) as (url, _), Client.gateway(url):
        audio = speech.speak("Hi.")
    target = audio.save(tmp_path / "out" / "hi.wav")
    assert target.read_bytes() == WAV


def test_gateway_refusals_keep_their_status():
    def refuse(method, path, raw):
        if result := compatible(method, path, raw):
            return result
        return 409, {"error": {"code": "voice-import-unsupported", "message": "no"}}

    with endpoint(refuse) as (url, _), Client.gateway(url):
        with pytest.raises(errors.GatewayError) as caught:
            Voice.create(WAV, "Anna", engine="piper-local")
    assert caught.value.status == 409
