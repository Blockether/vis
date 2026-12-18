# Rust extension SDK

Build a dedicated Vis extension worker with `vis-extension`. External repos pin
this repo as a Git dependency; Vis does not ship their code.

```toml
[dependencies]
vis-extension = { git = "https://github.com/Blockether/vis", rev = "<commit>" }
serde = { version = "1", features = ["derive"] }
```

See [`greet.rs`](vis-extension/examples/greet.rs) for `#[tool]` and
`ExtensionArgs`. The worker deserializes a canonical argument object. Host
services use the current `CallContext`; permission comes from the host, not
from that object's metadata. Handlers must yield while waiting; CPU-bound work
blocks all handlers and the control loop. Use stderr, not stdout, for diagnostics.
Do not print or serialize plaintext returned by secret services.

The `manifest` feature adds declaration generation. Field types used in argument
structs and return types implement `schemars::JsonSchema`. Manifest parameter rows
keep types, aliases, defaults, and docs; deserialize in the handler for exact
validation. On a developer machine,
run the extension with `manifest` to write `vis-extension.json` or
`manifest --check` to compare it. Supply package metadata and implementation
selection from the matching Vis package contract. Use `default-features = false,
features = ["macros"]` for the worker build if it does not need to generate a
manifest. Keep the checked-in manifest with the package; never execute a worker
at install time to read its metadata. The greet manifest uses a placeholder
implementation entry; it is not an installable native package.

Host services on the call context: files, input, messaging, shell, and speech.
`cx.speech()` speaks and transcribes with the local engines and keeps cloned
voices; give an engine and a voice in the options, and pass `language` for the
spoken language.

`cx.generation_models().await?` lists installed models. `cx.generation_backends().await?`
reports devices and runtime availability without loading weights. In Companion, see
**Settings → Engines → Generation models**. A ready backend does not guarantee that
it supports every architecture or quantization.

Use a separate `models/generation/<id>/` directory under the gateway home for each
model. Use 1–64 ASCII letters, digits, hyphens or underscores for the ID. Do not mix
formats under one ID. The gateway chooses the backend from the installed files:

- **GGUF**: put `model.gguf` in the directory. Install `libllama` from llama.cpp
  1.1.1 and its GGML CPU backend. Vis tries GPU acceleration when available and
  retries on CPU if the accelerated model fails to open. Only media needs the
  matching `libmtmd` and the model's `mmproj.gguf`. Set `VIS_D1_LIB_DIR` to the
  absolute library directory or use `inference/` next to the executable. On macOS,
  Vis also checks Homebrew. A signed gateway may require libraries signed by the
  same team. Restart after replacing loaded libraries.
- **MLX**: on Apple Silicon, install the [optional helper](../gateway/vis-inference/mlx/)
  and its Metal shaders beside the gateway in `inference/`. Put `config.json`,
  `tokenizer.json`, `tokenizer_config.json` and the MLX `.safetensors` weights in
  the model directory. This backend generates text from text. It needs no llama.cpp.

To bypass chat formatting for a completion model such as Humanizer, add an empty
`raw` file beside the weights and supply the full prompt. Neither backend downloads
models. Install only trusted files.

```rust
use vis_extension::services::Generate;

let answer = cx.generate(Generate::new("vision")
    .prompt("Describe the screenshot.")
    .png(&screenshot)
    .max_tokens(128)).await?;
```

Send up to four PNG or JPEG images, or one WAV recording, with a prompt.
The projector must support the input. Image sides are limited to 8192 pixels,
with at most 16,777,216 pixels across the request. WAV accepts one or two channels,
8–192 kHz, integer PCM (8/16/24/32 bits) or 32-bit float, up to 60 seconds and
2,880,000 frames. The request limit is 8 MiB including
base64. `answer.text` holds the output. The default is 256 tokens at temperature 0.

`vis-lang` is what every language worker shares. `run` starts a project
toolchain in the session jail and reads its whole output from files in the
worker scratch, so a long test log is never clipped. `project_root` and
`source_files` find the project and its sources, and `line_changes` counts a
formatter's edit as `git diff --minimal --numstat` does. The types in
`vis_lang::results` give lint, format, test, coverage, build and REPL answers
the same keys in every language.

`vis-extension-test` runs a worker on in-memory pipes, scripts service replies,
and replays frames. Its `handshake` example measures spawn through Hello on
real stdio pipes, then checks Bind, Call and Stop. It does not launch a jail.

```sh
CARGO_PROFILE_RELEASE_LTO=thin cargo build --locked -j2 --release \
  -p vis-extension --no-default-features --features macros --example greet
cargo run --locked -j2 -p vis-extension-test --example handshake -- target/release/examples/greet
```

The SDK supports flat tools, a fixed prompt that goes into the manifest, a
`context` callback that adds text before each turn, and call-owned input
and bus handles. The pipe codec supports bulk chunks; extension RPC has no
operation opening a bulk stream yet. Named packages, input validators, Views,
and jail process wrappers are not part of this SDK surface.
