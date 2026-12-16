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

`cx.generation_models().await?` lists installed GGUF models. Put `model.gguf` in
`models/generation/<id>/` under the gateway home. Use 1–64 ASCII letters, digits,
hyphens or underscores for the ID. Add the matching `mmproj.gguf` for media.
The gateway uses the model's chat template when present. For a completion model
such as Humanizer, add an empty `raw` file beside the weights and supply the full
prompt. The gateway uses the same libllama and libmtmd as D1 (`VIS_D1_LIB_DIR`).

```rust
use vis_extension::services::Generate;

let answer = cx.generate(Generate::new("vision")
    .prompt("Describe the screenshot.")
    .png(&screenshot)
    .max_tokens(128)).await?;
```

Send up to four PNG or JPEG images, or one WAV recording, with a prompt.
The projector must support the input. The request limit is 8 MiB including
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

The SDK supports flat tools, static and dynamic prompts, and call-owned input
and bus handles. The pipe codec supports bulk chunks; extension RPC has no
operation opening a bulk stream yet. Named packages, input validators, Views,
and jail process wrappers are not part of this SDK surface.
