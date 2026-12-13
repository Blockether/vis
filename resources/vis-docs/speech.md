# Speech and voices

Vis transcribes recordings and reads text aloud on your gateway. It can speak in voices you add from clips.
Use the [Speech API](speech-api.md) or `speech` in an [extension](extension-api.md).

## Speech engines

Before downloading Supertonic (137 MB), read the [OpenRAIL-M license](https://huggingface.co/Supertone/supertonic-3/blob/main/LICENSE), including Attachment A. If you agree, run `vis speech models download --supertonic --accept-license`. Disclose that the audio is synthetic. Do not impersonate people without consent or give medical advice. Set defaults in
Companion under [**General**](configuration.md#machine-settings).

| Engine | Use | Voices |
|---|---|---|
| `supertonic-local` | Fast speech in 31 languages | Presets `M1`–`M5` and `F1`–`F5` |
| `zonos3-local` | Speech in 43 languages, Polish included, at 44.1 kHz. The 945 MB model runs several times faster than playback on a CPU. | 27 presets, plus added voices |
| `gigaam-local` | Transcription in 21 languages, for recordings and live voice. It also installs the FireRedVAD speech detector (1 MB) that live voice uses. | None |

For a smaller ZONOS3 download (837 MB), set `VIS_ZONOS_DECODER=q4` before starting the gateway.
The default is `q8`. Only the audio decoder changes. Keep the setting when you restart.
Each choice installs a separate copy of the pack.

## Memory use

Set these under **General** or in `config.yml`. Changes apply within 30 seconds.

| Setting | Default | Effect |
|---|---|---|
| **Voice model memory limit** | 4 GB | Unloads the least recently used model above the limit. Counts model files only. Total memory use is higher. |
| **Unload idle voice models** | 1 hour | Unloads an idle model. The next request reloads it, in under a second for GigaAM. |
| **Preload the voice model** | Off | Loads transcription at startup and keeps it loaded while idle. |

```yaml
speech_model_idle_unload: 1 hour   # 1 minute, 5 minutes, 15 minutes, 1 hour or never
speech_model_memory: 4 GB          # 2 GB, 4 GB, 8 GB, 16 GB or no limit
speech_preload_model: false
```

Vis keeps models in use and the last one used. When a client shows a voice control, it checks
transcription state, which starts loading installed GigaAM before recording.

| Memory pressure before swap | When Vis unloads models idle for 1 minute and skips preloads that would cause it |
|---|---|
| macOS | Critical memory pressure |
| Linux | Pressure stall (PSI) of at least 10% or available memory below 1 GB |

## Speak text

[Set a voice and engine](speech-api.md#speak-text) in one request. Omit either for its default.
Short text returns audio at once. For long text, the client waits for a job. Both return mono WAV,
usually at 24 kHz. `zonos3-local` varies each take. Reuse `seed` to repeat one.

## Add your own voice

1. With consent, record 3 to 30 seconds of clear speech from one person without music or other voices.
2. [Add the clip with a name](speech-api.md#add-a-voice). A transcript improves the match.

`zonos3-local` learns from the clip. Vis derives the ID from the name for scripts and settings.
Any client of the gateway can use voices stored in `~/.vis/voices`.

`zonos3-local` reads an added clip once and keeps its voice print, so later speech runs at full
speed. For a closer match, record 5 to 10 seconds of calm reading. The voice speaks every supported
language, whatever the language of the clip.

## Change or remove a voice

[Change its name, language, or transcript](speech-api.md#change-a-voice) and keep its ID.
Add audio under the same name to replace it. [Remove a voice](speech-api.md#remove-a-voice)
to delete its recording. Only added voices can be removed.

## Transcribe a recording

[Send 16-bit PCM WAV](speech-api.md#transcribe-audio) to `gigaam-local`. It decodes long
recordings in parts and returns text and time segments.

## Model licences

`THIRD_PARTY_MODELS.md` lists licences, authors, and sources. `resources/vis-models/manifest.json`
pins downloads.

| Model or sample | What Vis ships |
|---|---|
| Supertonic 3 | Supertone's ONNX graphs converted for the Vis C engine. OpenRAIL-M; the changed files are marked. |
| Comparison samples | Separate from model files, with the same sentence for all samples. |
