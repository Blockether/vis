# @blockether/vis-speech

Offline speech to text for Expo and React Native. The audio stays on the device.
The package runs the Vis engine with GigaAM Multilingual v2 in 21 languages, with a time and a confidence for each word.

- Expo SDK 58 or later, in a development build. Expo Go cannot load the engine.
- iOS 16.4 or later, or 64-bit Android 7 or later. The iOS simulator needs an Apple Silicon Mac.
- 824 MB of storage for the models and about 0.9 GB of memory while they are open.

## Use

```sh
bunx expo install @blockether/vis-speech expo-file-system
```

```ts
import { Speech, SpeechError } from '@blockether/vis-speech';

if ((await Speech.status()) === 'missing') {
  await Speech.download({ onProgress: (part) => console.log(part) });
}

try {
  const { text, words } = await Speech.transcribe(uri, { language: 'pl', mode: 'clean' });
} catch (error) {
  if (error instanceof SpeechError && error.code === 'cancelled') return;
  throw error;
}
```

Live text from the microphone, here with `useAudioStream` of `expo-audio`:

```ts
const dictation = await Speech.dictate({
  language: 'pl',
  onUpdate: ({ text, preview, ended }) => {
    show(text, preview);
    if (ended) stop();
  },
});
// For each buffer of the microphone: mono, 16 kHz, float32.
dictation.feed(buffer.data);
// In stop(), after the microphone:
const { text, words } = await dictation.finish();
```

| Call | Effect |
| --- | --- |
| `status()` | `ready` when all model files are on the device, else `missing`. |
| `download({ onProgress, signal })` | Downloads the models from Hugging Face and checks them. Finished files stay for the next try. |
| `transcribe(uri, { language, mode, onProgress })` | Reads a 16 kHz WAV file, PCM16 or float32. The first call also loads the models. |
| `dictate({ language, mode, silence, onUpdate })` | Opens a dictation with `feed(audio)`, `finish()` and `cancel()`. The first call also loads the models. |
| `cancel()` | Stops `transcribe`. The current part of up to 20 s can finish first. |
| `unload()` | Releases the memory. Call it when the app goes to the background or gets a memory warning. |
| `remove()` | Deletes the models. |

One transcription or dictation runs at a time. A second call throws `busy`.
`language` is `auto` by default. Set it when you know it, above all for short replies.
`mode` is `verbatim` by default. `clean` removes fillers and corrects technical terms.

In a dictation, `preview` is the phrase that is spoken now, and it can change. A pause ends the phrase: the engine
reads it again as a whole and moves it to `text`, which stays. After `silence` seconds without speech, 1.5 by default,
`ended` is true. That never happens before the first words. `silence: 0` listens until you call `finish()`.
An error of the engine also sets `ended`, and `finish()` throws it.

`expo-audio` gives the correct format. See [the example](example/App.tsx).

Show `LICENSE` and `THIRD_PARTY_NOTICES.txt` in your app. The package adds both to the app resources.

## Develop

You need the tools of [vis-inference-ffi](../../crates/gateway/vis-inference-ffi/README.md#build).

```sh
bun install
bun run native ios      # or android, or all
bun run build
cd example
bun install
bun run ios             # or android
```

`bun run native` copies the engine from `target/vis-transcribe/` into this package. Git ignores these files.
`npm pack` refuses a package without the engine of both platforms.
