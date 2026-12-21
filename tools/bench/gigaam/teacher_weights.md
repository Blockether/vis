# Can the two recognizers share weights?

Run from the lab with Python 3.12. Use the same local checkpoints as
[the offline control](parakeet_public.md). No inference, network access,
audio or third-party packages are needed.

```sh
"$P" -m unittest teacher_weights_test
"$P" teacher_weights.py "$PARA" "$MODEL"
```

The reader visits ONNX ModelProto metadata and top-level GraphProto
nodes and initializers. It skips raw tensor payloads using mmap.
Use trusted exports. This is not a general ONNX validator. ONNX type
IDs 1, 2, 3 and 7 denote float32, uint8, int8 and int64. TSTT type IDs
0, 1 and 3 denote float32, Q8 and bytes in this artifact. Initializer
counts include scales, zero points and constants. They are not parameter
counts. Read the native config in the order used by giga_load.

| Local export | Parakeet TDT v3 | GigaAM multilingual v2 Q8 |
| --- | --- | --- |
| Frontend | 128 bins, per-feature normalization | 64 bins, log power |
| Encoder step | 8 feature frames | 4 feature frames at output |
| Blocks | 24 at 1024 | 7 at 1024, 12 at 1280, 6 at 1024 |
| Convolution | 1024 × 1 × 9 depthwise | first layer 5 × 1024 |
| Predictor | 2 LSTMs, hidden 640 | 1 LSTM, hidden 320 per head |
| Joiner | 1024 → 640, 640 → 8198 | 1024 → 320, 320 → 4027 for e2e |
| File bytes | 652184281 + 11845275 + 6355277, excluding tokens | 822841448 including vocabularies |

Parakeet uses 217 MatMulInteger and 77 ConvInteger encoder nodes.
Large dense matrices include 120 unsigned 1024 × 1024 tensors.
Two DynamicQuantizeLSTM nodes use signed weights of shape
1 × 640 × 2560. The unsigned embedding has shape 8193 × 640.
All three joiner matrices are signed INT8. The native directory has
397 float32, 242 Q8 and three byte entries. Its predictor uses a
precomputed token-to-gate table of shape 4028 × 1280 for e2e, with
a separate 1280 × 320 recurrent matrix.

TDT exposes 8192 vocabulary items plus blank and five additional
outputs for duration. TSTT stores 4026 e2e and 2026 raw pieces with
one extra logit per head for blank. Comparing bytes against all 8193
Parakeet token file rows finds 1570 shared strings for e2e and 1002
for raw. Just one row has the same ID and string in each comparison.
Identical spelling does not establish equivalent tokenization.

## Transfer experiment

No direct weight copy is justified. Even where 1024 and 4096 FFN
dimensions coincide, hidden channels have independent learned bases,
quantization layouts differ and the middle stack changes width.
Do not slice the joiner, pair token IDs or average integer weights.

1. Keep the local teacher frozen. Start with reviewed transcript targets
   and boundary annotations. Retokenize with the student vocabulary.
   Separate disagreements from verified labels. Include clean multilingual
   replay. Use the teacher offline only.
2. Compare transcript-only training to an auxiliary representation loss.
   Align valid teacher and student frame times in audio samples, including
   frontend offsets. Pool student rows at teacher resolution and learn a
   projection on training sessions. Mask padding, compare normalized rows
   and drop the projection at export. Offline future context can delay
   streaming decisions. Keep causal sequence loss and test prefix latency.
3. Re-export a single native TSTT. Compare against identical seeds without
   transfer. Reject lost starts, endings, repeated words, new blank runs
   and any language regression. Measure the final artifact and live RAM.

The local files suffice for frozen hypotheses and encoder outputs.
For teacher fine-tuning or a floating-point reference, obtain the
original training checkpoint separately. INT8 exports cannot reconstruct
the pre-quantization weights. No such download is needed for this audit.
