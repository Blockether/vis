# Speech API

The Speech API turns text into audio, transcribes recordings, and manages voices on the gateway.
The examples use the [Python SDK](python-sdk.md). For other languages, use the
[OpenAPI document](index.md#build-in-any-language).

## When to use

- **A script must turn text into audio.** Read [Speak text](#speak-text).
- **A program must add a voice from a recording.** Read [Add a voice](#add-a-voice), then [List the
  voices](#list-the-voices).
- **A voice has a wrong name, language, or transcript.** Read [Change a voice](#change-a-voice).
- **A voice is no longer necessary.** Read [Remove a voice](#remove-a-voice).
- **A program must check what an audio file says.** Read [Transcribe audio](#transcribe-audio).
- **An extension tool must speak or manage voices.** Read [Use speech in an
  extension](#use-speech-in-an-extension).

To learn what each engine does and how to record a good voice, read [Speech and voices](speech.md).

## Before you start

Connect with `Client.gateway()` and run the calls inside the client context. See
[Connect to a gateway and run a task](python-sdk.md#connect-to-a-gateway-and-run-a-task) for setup.
On first use, the engine [downloads its model](speech.md#speech-engines). The gateway returns HTTP
425 for a valid synthesis or transcription request if the selected engine is not ready.

## Operations

Typed calls wait for gateway jobs and return typed records. Generated methods send one request
and return its response.

| Task | Typed call | Generated method |
|---|---|---|
| List the voices | `Voice.list()` | `client.routes.get_speech_voices(query=...)` |
| Add a voice | `Voice.create(recording, name, ...)` | `client.routes.post_speech_voices(content=..., query=...)` |
| Change a voice | `Voice.get(voice_id).update(...)` | `client.routes.patch_speech_voice(voice_id, body=...)` |
| Remove a voice | `Voice.get(voice_id).delete()` | `client.routes.delete_speech_voice(voice_id)` |
| Speak text | `speech.speak(text, ...)` | `client.routes.post_speech(body=...)`, `client.routes.get_speech_job(job_id)`, `client.routes.get_speech_job_audio(job_id)` |
| Transcribe audio | `speech.transcribe(audio, ...)` | `client.routes.post_voice(content=...)`, `client.routes.get_voice_job(job_id)` |
| Prepare an engine | `speech.model(engine, prepare=True)` | `client.routes.post_speech_model(query=...)` |

## Speak text

```python
from blockether.vis import Voice, speech

audio = speech.speak(
    "The Great Wall is not one wall.", voice="emma", engine="vibevoice-local", seed=7
)
audio.save("out/line.wav")
```

`SpeechAudio` has the audio `content` bytes and their `media_type`. Reuse `seed` to repeat a take.
The call raises `errors.VisTimeout` after `timeout` seconds.

## List the voices

```python
for voice in Voice.list():
    print(voice.id, voice.label, voice.language, voice.is_imported)
```

A `Voice` has an `id`, `label`, and `engine`. For voices you add, `is_imported` is true.

## Add a voice

```python
voice = Voice.create(
    "recordings/anna.wav", "Anna", language="en", transcript="Hello, this is Anna."
)
print(voice.id)
```

Pass a path or bytes. The call replaces the voice and recording if the ID already exists. If the
engine cannot use the recording, the call raises `errors.GatewayError` with status 400.

## Change a voice

```python
voice = Voice.get("anna").update(name="Anna (studio)")
```

Omit an argument to keep its value. Pass `None` or an empty string to clear the value. The ID does
not change. An attempt to change a voice you did not add raises `errors.GatewayError` with status 404.

## Remove a voice

```python
removed = Voice.get("anna").delete()
```

The call returns false if the engine has no voice with that ID.

## Transcribe audio

```python
transcript = speech.transcribe("out/line.wav", engine="parakeet-local")
print(transcript.text)
```

Pass a 16-bit PCM WAV file. `Transcript` has `text` and `segments`.

## Use speech in an extension

```python
from blockether.vis import speech


class Narrator:
    def say(self, text: str, path: str) -> str:
        """Speak `text` and save the audio at `path`."""
        return str(speech.speak(text, voice="emma").save(path))
```

The `speech` module works in both scripts and extensions. An extension can add, change, or remove
voices only during a tool call. Background work can list voices, speak, and transcribe. The host
refuses calls that speak, transcribe, prepare a model, or change a voice without a bound session.

## Follow a speech job

Use `speech.events(job_id)` for a speech job and `speech.transcription_events(job_id)` for a
transcription job. For async code, use `await aio.speech.speak(...)` or read `aio.speech.events(...)`
with `async for`.

Use `Voice.get` to find a voice by ID and `Voice.sample` to read its audio. The [operations table](#operations)
lists the other `Voice` methods.

## See also

- To choose an engine or record a voice, read [Speech and voices](speech.md).
- To declare a tool or call host operations, read [Extension API](extension-api.md).
- To install the SDK, connect, or handle gateway errors, read [Python SDK](python-sdk.md).
- To build a client in another language, read [Build in any language](index.md#build-in-any-language).
