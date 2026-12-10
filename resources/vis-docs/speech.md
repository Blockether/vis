# Speech and voices

Vis transcribes recordings and reads text aloud on your gateway. It can speak in voices you add from clips.
Use the [Speech API](speech-api.md) or `speech` in an [extension](extension-api.md).

## Speech engines

The first request downloads the model. Allow a few minutes. Set defaults in
Companion under [**General**](configuration.md#machine-settings).

| Engine | Use | Voices |
|---|---|---|
| `vibevoice-local` | Natural speech for long text | Built-ins such as `emma` and `carter` |
| `qwen3-tts-local` | Expressive speech in ten languages. The 3.7 GB model runs at about playback speed on a CPU. | Built-ins such as `ryan` and `serena`, plus added voices |
| `pocket-tts-local` | Fast speech | Built-in and added voices |
| `piper-local` | Small, fast speech | Built-in voices |
| `parakeet-local` | Default transcription for short and long recordings | None |
| `vibevoice-asr-local` | Alternative transcription | None |

## Memory use

Set these under **General** or in `config.yml`. Changes apply within 30 seconds.

| Setting | Default | Effect |
|---|---|---|
| **Voice model memory limit** | 4 GB | Unloads the least recently used model above the limit. Counts model files only. Total memory use is higher. |
| **Unload idle voice models** | 1 hour | Unloads an idle model. The next request reloads it, in about 0.7 seconds for Parakeet. |
| **Preload the voice model** | Off | Loads transcription at startup and keeps it loaded while idle. |

```yaml
speech_model_idle_unload: 1 hour   # 1 minute, 5 minutes, 15 minutes, 1 hour or never
speech_model_memory: 4 GB          # 2 GB, 4 GB, 8 GB, 16 GB or no limit
speech_preload_model: false
```

Vis keeps models in use and the last one used. When a client shows a voice control, it checks
transcription state, which starts loading installed Parakeet before recording.

| Memory pressure before swap | When Vis unloads models idle for 1 minute and skips preloads that would cause it |
|---|---|
| macOS | Critical memory pressure |
| Linux | Pressure stall (PSI) of at least 10% or available memory below 1 GB |

## Speak text

[Set a voice and engine](speech-api.md#speak-text) in one request. Omit either for its default.
Short text returns audio at once. For long text, the client waits for a job. Both return mono WAV,
usually at 24 kHz. `vibevoice-local` and `qwen3-tts-local` vary each take. Reuse `seed` to repeat one.

## Add your own voice

1. With consent, record 3 to 30 seconds of clear speech from one person without music or other voices.
2. [Add the clip with a name](speech-api.md#add-a-voice). A transcript improves the match.

`pocket-tts-local` learns from the clip. Vis derives the ID from the name for scripts and settings.
Any client of the gateway can use voices stored in `~/.vis/voices`.

For added voices, `qwen3-tts-local` downloads another model of about 1.8 GB on first use.
A CPU takes about 1 to 2 seconds per second of speech. For a closer match, record 5 to 10 seconds
of calm reading ending at a sentence boundary and give the exact transcript. Trim the clip again
if speech starts with its words. Languages outside the ten supported ones, such as Polish,
come out with an accent.

## Change or remove a voice

[Change its name, language, or transcript](speech-api.md#change-a-voice) and keep its ID.
Add audio under the same name to replace it. [Remove a voice](speech-api.md#remove-a-voice)
to delete its recording. Only added voices can be removed.

## Transcribe a recording

[Send 16-bit PCM WAV](speech-api.md#transcribe-audio) to `parakeet-local`. It decodes long
recordings in parts and returns text and time segments.

## Model licences

`THIRD_PARTY_MODELS.md` lists licences, authors, and sources. `resources/vis-models/manifest.json`
pins downloads.

| Model or sample | What Vis ships |
|---|---|
| Pocket TTS | An export of Kyutai's checkpoint. Vis omits the k2-fsa ONNX bundle because its README and licence differ. |
| Pocket reference clips | Kyutai clips except the noncommercial Jean and Cosette. `clip-text` gives the words. |
| Piper | A separate model for each quality level. Vis omits research-only Lessac and LibriTTS, which needs a speaker ID the engine omits. It downloads Ryan from its publisher on request and ships no Ryan sample. |
| Comparison samples | Separate from model files, with the same sentence for all samples. Pocket reference clips may use other sentences for cloning. |
