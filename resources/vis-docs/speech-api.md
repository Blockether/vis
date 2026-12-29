# Speech API

Use the [Python SDK](python-sdk.md) or [OpenAPI](index.md#build-in-any-language) to speak,
transcribe, and manage voices on the gateway.

## Before you start

Run calls in the [`Client.gateway()` context](python-sdk.md#connect-to-a-gateway-and-run-a-task).
Valid speech and transcription requests return HTTP 425 while the [model prepares](speech.md#speech-engines).

## Operations

Typed calls wait for jobs and return records. Generated methods send one request and return its response.
`Voice.update` and `Voice.delete` change or remove the voice that `Voice.get` returns.

| Task | Typed call | Generated method |
|---|---|---|
| List voices | `Voice.list()` | `client.routes.get_speech_voices(query=...)` |
| Add voice | `Voice.create(recording, name, ...)` | `client.routes.post_speech_voices(content=..., query=...)` |
| Change voice | `Voice.get(voice_id).update(...)` | `client.routes.patch_speech_voice(voice_id, body=...)` |
| Remove voice | `Voice.get(voice_id).delete()` | `client.routes.delete_speech_voice(voice_id)` |
| Speak | `speech.speak(text, ...)` | `client.routes.post_speech(body=...)`, `client.routes.get_speech_job(job_id)`, `client.routes.get_speech_job_audio(job_id)` |
| Transcribe | `speech.transcribe(audio, ...)` | `client.routes.post_voice(content=...)`, `client.routes.get_voice_job(job_id)` |
| Prepare engine | `speech.model(engine, prepare=True)` | `client.routes.post_speech_model(query=...)` |

## Speak text

```python
from blockether.vis import Voice, speech

audio = speech.speak(
    "The Great Wall is not one wall.", voice="en-us-f", engine="pokka-local"
)
audio.save("out/line.wav")
```

`SpeechAudio` has `content` bytes and `media_type`. Reuse `seed` to repeat a take.
After `timeout` seconds, the call raises `errors.VisTimeout`.

## List the voices

```python
for voice in Voice.list():
    print(voice.id, voice.label, voice.language, voice.is_imported)
```

A `Voice` has `id`, `label`, and `engine`. Added voices set `is_imported` to true.
Use `Voice.get` by ID and `Voice.sample` for audio.
`sample`, `update` and `delete` use the engine of the voice. Set `engine` to use another one.

## Add a voice

The local engine `pokka-local` has fixed voices and refuses a clip. Use an engine whose entry has
`is_voice_import`.

```python
voice = Voice.create(
    "recordings/anna.wav", "Anna", language="en", transcript="Hello, this is Anna."
)
print(voice.id)
```

Pass a path or bytes. An existing ID replaces its voice and recording.
Unusable audio raises `errors.GatewayError` with status 400.

## Change a voice

```python
voice = Voice.get("anna").update(name="Anna (studio)")
```

Omit fields to keep them or pass `None` or an empty string to clear them. The ID stays.
Changing a built-in voice raises `errors.GatewayError` with status 404.

## Remove a voice

```python
removed = Voice.get("anna").delete()
```

An unknown ID returns false.

## Transcribe audio

```python
transcript = speech.transcribe("out/line.wav", engine="gigaam-local")
print(transcript.text)
```

Pass 16-bit PCM WAV. `Transcript` has `text` and `segments`.

## Use speech in an extension

```python
from blockether.vis import speech


class Narrator:
    def say(self, text: str, path: str) -> str:
        """Speak `text` and save the audio at `path`."""
        return str(speech.speak(text, voice="savannah").save(path))
```

Use `speech` in scripts and [extensions](extension-api.md). Extensions can add, edit, or remove
voices only during tool calls. Background work can list voices,
speak, and transcribe. Speaking, transcribing, preparing models, and editing voices need a bound session.

## Follow a speech job

Use `speech.events(job_id)` for speech or `speech.transcription_events(job_id)` for transcription.
In async code, use `await aio.speech.speak(...)` or `async for` with `aio.speech.events(...)`.
