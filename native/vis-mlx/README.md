# vis-mlx

Optional text generation for Apple Silicon. Build with Swift 6.4 and Xcode's
Metal Toolchain. From this directory:

```sh
swift build -c release --disable-automatic-resolution
out=$(swift build -c release --show-bin-path)
find "$out" -name default.metallib
```

Copy `vis-mlx` and the Cmlx bundle's `default.metallib` to `inference/`
beside the gateway. Rename the shader file to `mlx.metallib` there.
With a matching prebuilt `mlx.metallib`, use `--build-system native` on
both Swift commands to skip shader compilation. Do not mix MLX releases.

```sh
inference/vis-mlx --probe
swift Tests/Smoke.swift "$PWD/inference/vis-mlx"
```

The smoke test creates a tiny model with zero weights. It checks prompt
formatting, token counts, errors and two requests on one process.

Pass one absolute local model directory, not a Hub ID. It must contain
`config.json`, MLX safetensors, `tokenizer.json` and `tokenizer_config.json`.
The helper uses built-in model types only. It reads one JSON object per line:

```json
{"prompt":"Hello","raw":false,"max_tokens":32,"temperature":0.7}
```

Set `raw` to skip the chat template. Each reply has `text`, `prompt_tokens`
and `generated_tokens`, or `error`. Diagnostics go to stderr.
