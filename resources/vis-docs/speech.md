# Speech and voices

Vis transcribes recordings and reads text aloud on your gateway.
Use the [Speech API](speech-api.md) or `speech` in an [extension](extension-api.md).

## Speech engines

Companion under [**Engines**](configuration.md#machine-settings).

| Engine | Use | Voices |
|---|---|---|
| `pokka-local` | Speech in 24 languages, Polish included, at 24 kHz. The 477 MB model runs on a CPU. | 38 voices |
| `gigaam-local` | Transcription in 21 languages, for recordings and live voice. It also installs the FireRedVAD speech detector (1 MB) that live voice uses. | None |

### Provider engines

A signed-in model provider adds its own speech engines to the list. Choose them under **Engines**
like local ones. The audio goes to that provider, and its prices apply. The gateway signs each
request, so no client sees the key.

| Engine | Use | Provider |
|---|---|---|
| `openai/gpt-4o-mini-transcribe` | Transcription | OpenAI API key |
| `openai/gpt-4o-mini-tts` | Speech | OpenAI API key |
| `openai-codex/transcribe` | Transcription, as ChatGPT dictation | ChatGPT sign-in |
| `alibaba-token-plan/qwen-audio-3.0-asr-flash` | Transcription | Alibaba Token Plan |
| `alibaba-token-plan/qwen-audio-3.0-tts-plus` | Speech | Alibaba Token Plan |

Provider engines have no added voices. Hands-free voice uses the chosen provider engines too. It still finds
speech locally and sends each finished utterance. If the provider fails, Vis uses the local engine when it is
installed, or asks you to say it again.

## Memory use

Set these under **Engines** or in `config.yml`. Changes apply within 30 seconds.

| Setting | Default | Effect |
|---|---|---|
| **Voice model memory limit** | 4 GB | Unloads the least recently used model above the limit. Counts model files only. Total memory use is higher. |
| **Idle timeout** per model | 1 hour | Unloads only that model. The next request reloads it, in under a second for GigaAM. |
| **Preload the voice model** | Off | Loads transcription at startup and keeps it loaded while idle. |

```yaml
# Choose 1 minute, 5 minutes, 15 minutes, 1 hour or never for each model.
engine_idle_gigaam_multilingual_v2_q8: 1 hour
engine_idle_fireredvad_stream_q8: 5 minutes
engine_idle_pokka_q8: 1 hour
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
at 24 kHz for `pokka-local`. Each take can vary. Reuse `seed` to repeat one.

## Languages and voices

Vis finds the language of the text and picks a voice of that language. An answer that changes its
language changes the voice too. A single foreign word or name does not.

A chosen voice reads text in its own language. Text in another language gets the first voice of that
language. Pass `language` to skip the detection.

`pokka-local` speaks Arabic, Bengali, Cantonese, Chinese, Czech, Dutch, English, French, German, Hindi,
Indonesian, Italian, Korean, Persian, Polish, Portuguese, Russian, Spanish, Swedish, Thai, Turkish,
Ukrainian, Urdu and Vietnamese. It cannot learn a new voice from a clip.

## Transcribe a recording

[Send 16-bit PCM WAV](speech-api.md#transcribe-audio) to `gigaam-local`. It decodes long
recordings in parts and returns text and time segments.

## Model licences

`THIRD_PARTY_MODELS.md` lists licences, authors, and sources. `resources/vis-models/manifest.json`
pins downloads.

| Model or sample | What Vis ships |
|---|---|
| Comparison samples | Separate from model files, with the same sentence for all samples. |
