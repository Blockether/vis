# vis-inference dependencies

| Dependency | Use | Size cost |
| --- | --- | --- |
| `vis-gateway-core` | Inference port and typed refusals | Core has no inference dependency |
| `vis-codec` | Verify chunks of a model against its pin | Shared gateway SHA-256 |
| `vis-inference-c` | Built-in engines | [Size](vis-inference-c.md) |
| `pokka-core` (git, pinned commit) | Turn text into tokens for the Pokka model: numbers, readings and sentence cuts in 24 languages. `vis-inference-c` computes the speech. Pure Rust, Apache-2.0, no eSpeak and no GPL. It is not on crates.io. | Rust only, CPU build without the GPU backends; the 455 MB of model files download on request |
| `fasttext-pure-rs` | Read fastText labels for dictation, pronunciation and the voice of an answer | Rust inference code and 938,013 bytes of embedded weights |
| `symphonia` | Decode MP3 and AAC in M4A for local transcription | Adds two Rust codecs and the MP4 reader. No external tools or weights. |
| `vis-contract` | Speech, voice and model types of the gateway API | Already in `vis-gateway-core` |
| `serde`, `serde_json` | Read model records and voice changes | Already linked by the gateway |
| `futures-util` | Readable speech job updates | Already linked |
| `getrandom` | Private work IDs | Already linked by the gateway |
| `tokio` | Move C calls, asset installs and upload writes off the HTTP loop | Adds no Tokio networking feature |
| `mlx-swift-lm` 2.31.3 and `mlx-swift` 0.31.3 (optional, macOS arm64) | [Local MLX text generation](../../crates/gateway/vis-inference/mlx/) | 40,203,848 bytes for the release helper and 107,392,404 bytes for MLX 0.31.1 Metal shaders; no gateway bytes or weights |
| `libc` (macOS only) | Read memory pressure to unload idle voice models before swap | Already linked by Tokio and the gateway |

Vis includes the unchanged [fastText language identification model](https://fasttext.cc/docs/en/language-identification.html) by Facebook AI Research, [lid.176.ftz](https://dl.fbaipublicfiles.com/fasttext/supervised-models/lid.176.ftz), under [CC BY-SA 3.0](https://creativecommons.org/licenses/by-sa/3.0/). SHA-256: `8f3472cfe8738a7b6099e8e999c3cbfae0dcd15696aac7d7738a8039db603e83`.

The macOS build added 1,743,904 bytes on macOS arm64 for this crate, its dependencies and media commands together.

Downloads use host `curl` for model files and `tar` for speech archives. `vis-inference-c` builds the GGUF generation, D3 Edge and Liquid D1 adapters against headers from llama.cpp 1.1.1 (1579b0254) and loads `libllama` (plus `libmtmd` for D1 and D3 images) to run the model in process. The shared libraries and model weights add no bytes to the gateway binary.
