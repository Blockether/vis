# vis-inference dependencies

| Dependency | Use | Size cost |
| --- | --- | --- |
| `vis-gateway-core` | Inference port and typed refusals | Core has no inference dependency |
| `vis-codec` | Verify chunks of a model against its pin | Shared gateway SHA-256 |
| `vis-inference-c` | Built-in engines and ONNX Runtime bindings | [Size](vis-inference-c.md) |
| `fasttext-pure-rs` | Read fastText labels for live Supertonic speech | Rust inference code and 938,013 bytes of embedded weights |
| `serde_json` | Read model records and write route values | Already linked by the gateway |
| `futures-util` | Readable speech job updates | Already linked |
| `getrandom` | Private work IDs | Already linked by the gateway |
| `tokio` | Move C calls, asset installs and upload writes off the HTTP loop | Adds no Tokio networking feature |
| `libc` (macOS only) | Read memory pressure to unload idle voice models before swap | Already linked by Tokio and the gateway |
| `tokenizers` with `fancy-regex` | Use the exact Laya tokenizer without adding special tokens | Included in the inference size below |

Vis includes the unchanged [fastText language identification model](https://fasttext.cc/docs/en/language-identification.html) by Facebook AI Research, [lid.176.ftz](https://dl.fbaipublicfiles.com/fasttext/supervised-models/lid.176.ftz), under [CC BY-SA 3.0](https://creativecommons.org/licenses/by-sa/3.0/). SHA-256: `8f3472cfe8738a7b6099e8e999c3cbfae0dcd15696aac7d7738a8039db603e83`.

The macOS build added 1,743,904 bytes on macOS arm64 for this crate, its dependencies and media commands together.

Downloads use host `curl` and `tar` for speech models and `unzip` for decision archives. Downloads are public and pinned, without shell evaluation or credentials. Installed models run without these tools.
