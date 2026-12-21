# GigaAM latency lab

Local training only. No gateway or app bytes. Installed sizes on macOS
arm64 with Python 3.12, excluding transitive dependencies.

| Package | Use | MiB |
| --- | --- | ---: |
| numpy | Read PCM samples | 19.72 |
| omegaconf | Load model settings | 0.91 |
| safetensors | Read weights and save tuned tensors | 1.16 |
| sentencepiece | Encode labels and decode pieces | 3.29 |
| soundfile | Upstream audio reader | 3.02 |
| torch | Train and score the transducer | 323.32 |
| torchaudio | Upstream audio features | 2.57 |
| tqdm | Upstream progress display | 0.22 |
| transformers | Construct the upstream model | 49.76 |
| ai-sage/GigaAM-Multilingual-v2 | Base checkpoint weights | 1501.81 |

Optional streaming comparison only. The existing lab environment can
install these packages separately. Model files stay outside the workspace.

| Package | Use | MiB |
| --- | --- | ---: |
| librosa | Slaney mel filter bank for Nemotron | 1.10 |
| onnxruntime | CPU control for external streaming exports | 79.35 |
| pyarrow | Read LibriSpeech audio from Parquet | 124.07 |
| Soniqo Nemotron FP16 | External ONNX reference graphs and weights | 1246.77 |
| Soniqo Nemotron INT8 | Quantized ONNX comparison graphs and weights | 720.17 |
| scikit-learn | Fit language probes on frozen native features | 31.25 |
| openai-whisper 20250625 | Optional local offline control with timed words | 1.99 |
| tiktoken 0.14.0 | Whisper tokenizer | 3.12 |
| more-itertools 11.2.1 | Whisper alignment utilities | 0.26 |
| Whisper large-v3-turbo | Optional offline control weights | 1542.99 |
| mlx and mlx-metal 0.33.0 | Optional Apple GPU inference for offline comparison | 251.57 |
| mlx-whisper 0.4.3 | Local timed-word control on Apple GPU | 1.87 |
| Whisper large-v3-turbo MLX | Alternative local FP16 weights | 1539.21 |
| sherpa-onnx and sherpa-onnx-core 2.0.4 | Local offline TDT control and ONNX runtime | 42.38 |
| Parakeet TDT 0.6B v3 INT8 | Optional local encoder, predictor, joiner and vocabulary | 639.42 |
