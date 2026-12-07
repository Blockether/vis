# Browser inference probe dependencies

| Dependency | Use | Wasm | Size cost |
| --- | --- | --- | --- |
| `onnxruntime-web` 1.30.0 | Test exact native models with ORT Wasm and WebGPU | Official npm artifacts | 3,677,976 B Wasm profile or 6,616,651 B WebGPU profile, gzip |
| `tract-onnx` 0.23.11 | Compare a pure Rust engine on the same Piper graph | Yes, using `getrandom-js` | With its loader, 1,979,002 B gzip |
| `wasm-bindgen` 0.2.130 | Expose the Tract and shared Rust tokenizer probes to a Worker | Yes | Included in the Tract measurement; tokenizer probe adds a separate Wasm asset |

None of these probe assets enters a gateway release. See
[Inference](../subsystems/inference.md#browser-engine-probe) for the model results.
