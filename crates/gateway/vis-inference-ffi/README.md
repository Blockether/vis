# Vis transcription C API

Use one `VisTranscriber` per app. Run it on a serial worker. Pass the path of a finished recording, or the audio of a microphone as it arrives. The app supplies the model files. The library calls the same `vis_inference::Transcriber` as the desktop CLI. It needs no network, external process, Vis profile or gateway.

## Build

Run these commands at the Vis workspace root. Use the repository Rust toolchain, Bash, CMake and Python 3. The iOS build needs Xcode with both iOS SDKs. The Android build needs the NDK on macOS or Linux.

1. Install the Rust targets for the platforms you need.

   ```sh
   rustup target add aarch64-apple-ios aarch64-apple-ios-sim
   rustup target add aarch64-linux-android x86_64-linux-android
   ```

2. Build either platform or run `crates/gateway/vis-inference-ffi/build-package all` on macOS.

   ```sh
   crates/gateway/vis-inference-ffi/build-package ios
   export ANDROID_HOME="$HOME/Library/Android/sdk"
   export ANDROID_NDK_HOME="$ANDROID_HOME/ndk/29.0.14206865"
   crates/gateway/vis-inference-ffi/build-package android
   ```

The [package script](build-package) runs `tools/build` with the workspace lockfile and the `ffi` profile. The profile keeps panic unwinding so the C boundary can catch Rust panics. The script creates the XCFramework, links JNI and generates `models.json` from the Vis pins.

Use the packaged artifacts below. A raw Cargo archive includes unrelated native objects. For every iOS and Android target, [the native build](../vis-inference-c/build.rs) omits Cohere, Supertonic and TDT from the shared speech loader. On iOS the package script links a static archive rooted at the C calls. On Android the linker drops unused sections. The package needs no ONNX Runtime, llama.cpp or gateway process.

| Output under `target/vis-transcribe/` | Integration |
| --- | --- |
| `VisTranscribe.xcframework` | Static arm64 libraries for iOS 15.1+ and the Apple Silicon simulator. Link without embedding. Set the pod's `vendored_frameworks` to this bundle. The headers include a module map for `import VisTranscribe`. |
| `jniLibs/arm64-v8a/libvis_transcribe.so`, `jniLibs/x86_64/libvis_transcribe.so` | Android API 24+, 16 KiB ELF alignment. Copy `jniLibs` into `android/src/main/`. |
| `models.json` | Both builds generate this manifest from [speech-manifest.json](../vis-inference/speech-manifest.json). |
| `LICENSE`, `THIRD_PARTY_NOTICES.txt` | Keep both with the manifest. Show them offline in the app’s license screen. |

Copy all three files into the iOS app’s main resources or Android’s `src/main/assets/`. Keep them on each update. Run `python3 crates/gateway/vis-inference-ffi/package_notices.py --check PATH` on the SDK directory and the final `.ipa` or `.aab`. This checks the resources, not the signature or linked code.

Copy [VisTranscribe.java](android/VisTranscribe.java) into `android/src/main/java/dev/vis/transcribe/`. Keep its package name and apply [consumer-rules.pro](android/consumer-rules.pro) with Gradle's `consumerProguardFiles`. JNI is already linked. The public [C header](include/vis_transcribe.h) works on both platforms.

## Model installation

The four files total 823,594,158 bytes. Each manifest entry has an `id`, a `version` equal to the full upstream revision, an `install-dir`, a license, attribution, a source URL and a list of files. Each file has a relative `path`, HTTPS `url`, `bytes` and lowercase `sha256`. Use the file digests to identify the exact converted weights.

1. Create a staging directory in private app storage. Keep downloadable models out of backups.
2. Use Expo FileSystem to download every file directly to disk under `<staging>/<install-dir>/<path>`. Follow redirects. Do not copy model bytes into JavaScript.
3. Check the sizes and call `open` on the staging directory. It streams SHA-256 over all four files before loading. On failure discard the bad download. On success use that directory as the active version. Publish its name atomically in app state.
4. Reuse the open handle. Close it before removing or overwriting any of its files. The engine maps the weights privately. Truncating a mapped file can crash the process.

```text
<directory>/
  gigaam-multilingual-v2-q8/
    gigaam-multilingual-v2.q8.tstt
    LICENSE.txt
  fireredvad-stream-q8/
    fireredvad-stream.q8.vvad
    LICENSE.txt
```

Keep each `LICENSE.txt` and the matching conversion credit with its weights, including on export. Remove the model files together. Keep the SDK notices in the app even after model removal. GigaAM Multilingual v2 INT8 uses MIT. FireRedVAD Stream uses Apache-2.0. Include the [Vis license](../../../LICENSE), the [tstt notice](../vis-inference-c/NOTICE) and [MIT license](../vis-inference-c/LICENSE-tstt). Vis embeds Facebook AI Research's unchanged [fastText lid.176.ftz](https://fasttext.cc/docs/en/language-identification.html) under [CC BY-SA 3.0](https://creativecommons.org/licenses/by-sa/3.0/). It identifies text for language rules and requires no download.

## Calls and ownership

Every operation is synchronous. Run opening, decoding and closing off the UI thread. Use absolute UTF-8 filesystem paths. Convert file URLs to paths and copy content-provider streams to local files before calling Vis.

| C call | Java method | Return or effect |
| --- | --- | --- |
| `vis_transcribe_status(dir)` | `VisTranscribe.status(dir)` | Checks names, sizes and license text without loading. Returns `{"event":"status","asr_model_installed":true,"vad_model_installed":true}`. Only `open` verifies the weight hashes. |
| `vis_transcribe_open(dir, &handle)` | `engine.open(dir)` | Verifies hashes, loads both models and warms the decoder. Returns `{"event":"ready"}` or an error with a null output handle. |
| `vis_transcribe_wav(handle, path, language, mode, progress, context)` | `engine.wav(path, language, mode, progress)` | Decodes one WAV by reading ranges. |
| `vis_transcribe_pcm(handle, samples, count, language, mode, progress, context)` | `engine.pcm(samples, language, mode, progress)` | Accepts 1 to 57,600,000 finite mono float32 samples at 16 kHz, normalized to ±1. The count is in samples. Java takes a `FloatArray`. |
| `vis_transcribe_live_start(handle, language, mode, silence_ms)` | `engine.startLive(language, mode, silenceMs)` | Opens a dictation and drops an open one. Returns `{"event":"ready"}`. |
| `vis_transcribe_live_feed(handle, samples, count)` | `engine.feedLive(samples)` | Takes the next samples, in the format of `pcm`. Returns a `dictation` event. |
| `vis_transcribe_live_finish(handle)` | `engine.finishLive()` | Reads the open phrase, closes the dictation and returns a `result` for all of it. |
| `vis_transcribe_live_cancel(handle)` | `engine.cancelLive()` | Closes the dictation without a result. |
| `vis_transcribe_cancel(handle)` | `engine.cancel()` | Requests cancellation of the current decode. Call on another thread or inside progress. |
| `vis_transcribe_close(handle)` | `engine.close()` | Releases both models. Wait for decode and cancel to return first. |
| `vis_transcribe_free(json)` | Automatic | Releases one C response string. |

C borrows all arguments until return. Keep the samples immutable and the callback context alive. Copy each returned UTF-8 JSON string and free it once, including errors. Each successful open transfers one opaque handle to the caller. Close once. Never use a closed pointer. Java copies the result to a string and frees the C allocation. Its wrapper rejects invalid lifetimes with `IllegalStateException` and embedded NULs with `IllegalArgumentException`.

Pass a null progress callback to skip updates. Otherwise Vis calls it on the worker with integer percentages in 0 through 100. Start is 0 and success ends at 100. Cancel after the first callback and before completion. Vis checks cancellation between reads and after decoding. A running C window of up to 20 seconds of audio and its retries can finish first. Cancel does not interrupt model loading. Wait for `cancelled` or completion before reuse. A Java callback exception cancels the work and propagates to the caller. Never throw across the C ABI.

Use `auto` or one of `az ba be de en es fr hy it ka kk ky nl pl pt ro ru tg tk tt uz`. Explicit selection applies to every window and retry. Prefer `pl` for short Polish replies. Use `verbatim` to keep recognized words or `clean` for the CLI's spelling and filler rules. Both use the CLI's default geometric confidence.

## Live text

Feed all audio of the microphone, silence too. The detector finds the phrases, so silence costs little.

```json
{"event":"dictation","text":"Dzień dobry.","preview":"Dzisiaj jest","speaking":true,"ended":false}
```

`preview` is the open phrase and can change. A phrase ends after a pause of 1.5 s, or after 0.3 s when it has at least 6 s, and at 20 s at the latest. Then the engine reads it as a whole and adds it to `text`, which stays. That one call takes longer. Collect the audio that arrives meanwhile and feed it at once.

`ended` is true after `silence_ms` without speech, but never before the first words. Then stop the microphone and call `finish`. 0 never ends the dictation. While a dictation is open, `wav` and `pcm` reply `busy`, and `feed` or `finish` without one reply `invalid_arguments`.

## Audio input

Vis reads 16 kHz WAV files with PCM16 or IEEE float32 samples. It averages stereo channels to mono. For raw PCM, pass mono float32 samples at 16 kHz without a WAV header.

## Result and errors

```json
{
  "event": "result",
  "text": "Tak.",
  "segments": [{"input_index": 0, "text": "Tak.", "start_ms": 280, "end_ms": 400}],
  "words": [{"input_index": 0, "text": "Tak.", "start_ms": 280, "end_ms": 400, "confidence": 0.99994}]
}
```

Times are integer milliseconds relative to this input. The index is always zero. Word confidence is an uncalibrated score in [0, 1]. It is absent when no token qualifies or a correction replaces or merges words. Silence returns an empty string and two empty arrays.

```json
{"event":"error","code":"cancelled","error":"Transcription cancelled"}
```

Branch on `code`. Treat `error` as diagnostic text. There is no partial result.

| Codes | Action |
| --- | --- |
| `models_missing`, `model_corrupt` | Repair missing or wrong-size files, or replace files whose hash differs. |
| `model_load_failed` | Check permissions and local model files. |
| `invalid_arguments`, `unsupported_language`, `unsupported_mode` | Correct the arguments. |
| `invalid_wav`, `invalid_pcm` | Check the path, format and sample count. |
| `busy`, `cancelled` | Serialize work or finish cancellation. |
| `transcription_failed`, `internal` | Report the failure. Close and reopen after an internal error. |

## Swift

Call this function on a background queue. Keep the handle on the worker across batches for repeated dictation. The native [Swift test](tests/main.swift) also shows PCM and cancellation.

```swift
import VisTranscribe

func copyJSON(_ pointer: UnsafeMutablePointer<CChar>?) -> String {
    defer { vis_transcribe_free(pointer) }
    return String(cString: pointer!)
}

func transcribe(directory: String, paths: [String]) -> [String] {
    var handle: OpaquePointer?
    let opened = copyJSON(vis_transcribe_open(directory, &handle))
    guard let handle else { return [opened] }
    defer { vis_transcribe_close(handle) }
    return paths.map { path in
        copyJSON(vis_transcribe_wav(handle, path, "pl", "verbatim", { _, percent in
            print(percent)
        }, nil))
    }
}
```

A C callback cannot capture Swift variables. Pass a retained object through `context` when you need state. Release it after the call. Protect the handle lifetime if a second queue calls `vis_transcribe_cancel`.

## Kotlin

Run this function on a worker. For a longer session, hold the object until the last recording finishes. A separate thread can call `engine.cancel()`.

```kotlin
import dev.vis.transcribe.VisTranscribe
import org.json.JSONObject

fun transcribe(directory: String, paths: List<String>): List<String> {
    return VisTranscribe().use { engine ->
        val opened = engine.open(directory)
        if (JSONObject(opened).getString("event") != "ready") {
            return@use listOf(opened)
        }
        paths.map { path ->
            engine.wav(path, "pl", "verbatim") { percent ->
                println(percent)
            }
        }
    }
}
```

## Native checks

Use absolute paths and an installed model directory. The fixture generator needs the Polish Zosia voice on macOS. The Android runner needs a JDK, SDK platform 36, Build Tools 36.0.0 and adb. It copies only test data, the two model directories and the native test to temporary device storage. The Swift runner links both XCFramework slices and runs the simulator executable.

```sh
models="$HOME/Library/Caches/vis-transcribe/models"
fixtures=$(mktemp -d)
python3 crates/gateway/vis-inference-ffi/tests/fixtures.py "$fixtures"
crates/gateway/vis-inference-ffi/tests/ios "$models" "$fixtures"
crates/gateway/vis-inference-ffi/tests/android "$models" "$fixtures"
```

Set `VIS_SIMULATOR` or `ANDROID_SERIAL` to select a running target. Both tests run without Expo, React Native or a microphone. The Android test uses ART and JNI. The iOS test uses the simulator process environment. Neither reproduces a full app's memory budget.

## Results on 2026-12-20

Rust 1.100.1, Xcode 27.3 and NDK 29.0.14206865 produced these files. Sizes exclude model downloads.

| Target | Bytes | Check |
| --- | ---: | --- |
| iOS arm64 | 2,150,568 | Linked Swift device executable |
| iOS arm64 simulator | 2,188,608 | Ran Swift on iOS 27.0 |
| Android arm64-v8a | 1,710,496 | Ran JNI on Android 16 |
| Android x86_64 | 1,885,848 | Linked with undefined symbols forbidden |

The iOS sizes are static archives. The linked device test executable was 1,987,664 bytes with dead code stripping. Both Android libraries exported the C and JNI entry points and had 16 KiB aligned load segments.

The first build with unmodified Vis crates produced a 13,944,728-byte iOS device archive. Dead stripping removed ZONOS3 and the llama.cpp adapters from the test executable, but retained the Supertonic loader. The first Android arm64 and x86_64 libraries were 1,801,544 and 2,013,528 bytes. The packaged builds above exclude the unused engines.

Both arm64 runs loaded the pinned models. They returned Polish text in `auto` and `pl`. The 623 ms clip yielded "Tak." and silence yielded no words. The 31.8 s test crossed a decoder window. Checks covered word and segment times, confidence ranges, progress, cancellation after a window, reuse after cancellation, missing files and a wrong digest at the correct size. Android cancelled on a second thread. PCM16 WAV, IEEE float32 WAV and raw float32 PCM gave identical JSON for the same Polish samples. Both tests used only synthetic audio.

| Process RSS in MiB | Start | After open | Peak | After close |
| --- | ---: | ---: | ---: | ---: |
| iOS simulator, Mach task info | 23.9 | 776.8 | 855.8 | 25.8 |
| Android emulator, /proc/self/status | 124.3 | 877.7 | 959.7 | 126.8 |

RSS includes the mapped model pages. Android anonymous RSS was 120.0 MiB after decoding. The OS can reclaim clean file pages. RSS alone cannot predict when the system will kill an app. The fastText model stays process-wide after first use. Neither test process was killed during the successful runs.

Use one decoder, prefer WAV for long recordings and release idle models on memory pressure. JNI may copy a float array. A one-hour PCM buffer alone takes about 220 MiB per copy. Keep large audio out of the JS heap.

Physical phones and an x86_64 emulator were unavailable. Before shipping, test the full app on low-memory phones with synthetic speech. Check the actual recorder output, peak memory during a long file, interruption and background behavior, and reopening after memory pressure. The simulator does not establish a safe iPhone memory limit.
