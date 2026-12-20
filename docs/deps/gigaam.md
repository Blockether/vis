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
