# Speech API

Speak text, transcribe recordings, and add, change, or remove your own voices from a program or
from an extension. The gateway runs the speech engines.

The examples use the [Python SDK](python-sdk.md). To call the gateway from another language, use
the [OpenAPI document](index.md#build-in-any-language).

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

Connect with `Client.gateway()` as in [Connect to a gateway and run a
task](python-sdk.md#connect-to-a-gateway-and-run-a-task). Run the examples inside the client context.

The first use of an engine downloads its model. Until the model is ready, a request gets status
425.

## Operations

A typed call waits for its gateway job and returns a typed record. A generated method sends one
request and returns its answer.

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

The call returns a `SpeechAudio` record with the `content` bytes and their `media_type`. The same
`seed` gives the same take again. The call raises `errors.VisTimeout` after `timeout` seconds.

## List the voices

```python
for voice in Voice.list():
    print(voice.id, voice.label, voice.language, voice.is_imported)
```

Each `Voice` record has an `id`, a `label`, and its `engine`. A voice that you added has
`is_imported` set to true.

## Add a voice

```python
voice = Voice.create(
    "recordings/anna.wav", "Anna", language="en", transcript="Hello, this is Anna."
)
print(voice.id)
```

The recording is a path or bytes. A recording that the engine cannot use raises `errors.GatewayError` with
status 400. If a voice has the same ID, the call replaces the voice and its audio.

## Change a voice

```python
voice = Voice.get("anna").update(name="Anna (studio)")
```

An argument that you omit keeps its value. `None` or an empty string removes the value. The ID
stays the same. A voice that you did not add raises `errors.GatewayError` with status 404.

## Remove a voice

```python
removed = Voice.get("anna").delete()
```

The call returns false when the engine has no voice with this ID.

## Transcribe audio

```python
transcript = speech.transcribe("out/line.wav", engine="parakeet-local")
print(transcript.text)
```

The audio must be a 16-bit PCM WAV file. The `Transcript` record has the `text` and its `segments`.

## Use speech in an extension

```python
from blockether.vis import speech


class Narrator:
    def say(self, text: str, path: str) -> str:
        """Speak `text` and save the audio at `path`."""
        return str(speech.speak(text, voice="emma").save(path))
```

The `speech` module works in a script and in an extension. Add, change, or remove voices only while a
tool call runs. Background work of an extension can list voices, speak, and transcribe.
A call that speaks, transcribes, prepares a model, or changes a voice needs a bound session.
Without one, the host refuses it.

## Follow a speech job

Use `speech.events(job_id)` to track a speech job. Use `speech.transcription_events(job_id)`
for a transcription job. Use `Voice.sample` to read the audio of a voice. `Voice.get` looks up a voice by ID.
`Voice.list`, `Voice.create`, `Voice.update`, and `Voice.delete` manage voices.

For async code, use `await aio.speech.speak(...)` or read `aio.speech.events(...)` with `async for`.

## See also

- To choose an engine, record a good voice, and learn about voice IDs, read [Speech and
  voices](speech.md).
- For the declarations and host operations of extension tools, read [Extension
  API](extension-api.md).
- To install the SDK, connect a client, and handle gateway errors, read [Python
  SDK](python-sdk.md).
- To build a client in another language, read [Build in any language](index.md#build-in-any-language).
