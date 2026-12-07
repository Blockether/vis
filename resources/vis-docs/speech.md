# Speech and voices

Vis can read text aloud and turn recordings into transcripts. Both operations run on your gateway.
For example, Vis can read a summary in a voice you add from a short clip.

## When to use

- **You want spoken audio for a podcast, a summary, or a voice message.** Read [Speak
  text](#speak-text).
- **You want a voice that sounds like you or like a colleague.** Read [Add your own
  voice](#add-your-own-voice).
- **You want to change or remove a voice that you added.** Read [Change or remove a
  voice](#change-or-remove-a-voice).
- **You want to check what a recording says.** Read [Transcribe a
  recording](#transcribe-a-recording).
- **You want the voice models to use less memory.** Read [Memory use](#memory-use).

To make these calls from a program or an extension, read [Speech API](speech-api.md). To find the
settings in the Companion app, read [Machine settings](configuration.md#machine-settings).

## Speech engines

The first request for an engine downloads its model. Allow a few minutes. In the Companion app,
choose default engines under **General**. To find the setting, see
[Machine settings](configuration.md#machine-settings).

| Engine | Use | Voices |
|---|---|---|
| `vibevoice-local` | Natural speech for long text, with a seed for each take | Built-in voices, such as `emma` and `carter` |
| `qwen3-tts-local` | Expressive speech in ten languages | Built-in voices, such as `ryan` and `serena`, and voices that you add |
| `pocket-tts-local` | Fast speech with your own voices | Built-in voices and voices that you add |
| `piper-local` | Small and fast speech | Built-in voices |
| `parakeet-local` | Default transcription engine, for short and long recordings | None |
| `vibevoice-asr-local` | Alternative transcription engine | None |

`qwen3-tts-local` uses a 3.7 GB model. On a CPU, it generates speech at about playback speed.

## Memory use

The gateway keeps loaded models in memory. Change these settings under **General**:

| Setting | Default | Effect |
|---|---|---|
| **Voice model memory limit** | 4 GB | Unloads the least recently used model when the loaded models exceed the limit. |
| **Unload idle voice models** | 1 hour | Unloads a model after this much idle time. The next request loads it again, which takes about 0.7 seconds for Parakeet. |
| **Preload the voice model** | Off | Loads the transcription model at startup and keeps it loaded while it is idle. |

The gateway keeps models in use and the last model it used. The limit counts model file sizes,
not the gateway's total memory use, which is higher.

You can also set these values in `config.yml`. A changed value applies within 30 seconds:

```yaml
speech_model_idle_unload: 1 hour   # 1 minute, 5 minutes, 15 minutes, 1 hour or never
speech_model_memory: 4 GB          # 2 GB, 4 GB, 8 GB, 16 GB or no limit
speech_preload_model: false
```

When a client shows a voice control, it reads the transcription model state. The gateway then
starts to load an installed Parakeet model, so the first recording does not wait for the load.

The gateway unloads each model that is not in use when the machine is short of memory, before the
system swaps. On macOS, this is a memory pressure warning. On Linux, it is a pressure stall
(PSI) of 10% or more, or less than 1 GB of available memory. The gateway does not preload a model
when the load would cause this.

## Speak text

You can set a voice and an engine in the same request. Omit either to use its default. Short text
returns audio at once. For long text, the client waits for a job. Both return mono WAV audio, at 24 kHz
for most engines.

`vibevoice-local` and `qwen3-tts-local` produce a different take each time. Set `seed` to repeat
a take. For the calls, see [Speak text in the Speech API](speech-api.md#speak-text).

## Add your own voice

Record only someone who agrees to the use of their voice.

1. Record 3 to 30 seconds of clear speech from one person, with no music or other voices.
2. [Add the recording with a name](speech-api.md#add-a-voice).
3. Add a transcript so the generated voice sounds closer to the recording.

`pocket-tts-local` learns the voice from the recording. Vis derives the voice ID from the name.
Use that ID in scripts and settings. Vis saves added voices in `~/.vis/voices` on the gateway, where
any program that uses that gateway can use them.

On first use with an added voice, `qwen3-tts-local` downloads a second model of about 1.8 GB.
On a CPU, it takes about 1 to 2 seconds to generate one second of speech. For a closer match:

1. Record 5 to 10 seconds of calm reading that ends at a sentence boundary.
2. Supply the exact transcript. If the generated speech starts with words from the clip, trim the clip again.
3. Use one of the model's ten languages. Other languages, such as Polish, come out with an accent.

## Change or remove a voice

You can change a voice's name, language, or transcript without changing its ID. To replace the
audio, add a recording with the same name. To delete the recording, remove the voice. You cannot
remove built-in voices. See [Change a voice](speech-api.md#change-a-voice) and
[Remove a voice](speech-api.md#remove-a-voice).

## Transcribe a recording

Send a 16-bit PCM WAV file to `parakeet-local`. It decodes long recordings in parts and returns
text with time segments. See [Transcribe audio](speech-api.md#transcribe-audio).

## Model licences

`THIRD_PARTY_MODELS.md` lists each model's licence, author, and source. The manifest at
`resources/vis-models/manifest.json` pins the downloads.

| Model or sample | What Vis ships |
| --- | --- |
| Pocket TTS | Vis exports Kyutai's checkpoint. It does not ship the k2-fsa ONNX bundle because the README and licence give different terms. |
| Pocket reference clips | Vis uses Kyutai clips but omits Jean and Cosette because of their noncommercial terms. `clip-text` gives the words in a clip. |
| Piper | Each quality level is a separate model. Vis omits Lessac because its licence is for research only. It omits LibriTTS because the engine does not send a speaker ID. Vis downloads Ryan from its publisher on request and does not ship a Ryan sample. |
| Comparison samples | These are not part of the model files. Each comparison uses the same sentence for every sample. Pocket reference clips may use other sentences because they supply a voice for cloning. |

## See also

- To speak, transcribe, or manage voices from Python or HTTP, read [Speech API](speech-api.md).
- To call `speech` from an extension, read [Extension API](extension-api.md).
- To find the Companion app's speech settings, read [Configuration](configuration.md).
