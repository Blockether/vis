# Frozen encoder transfer probe

Use the [scale run](scale.md) with the original 128 distinct public
FLEURS references per language, the comparison Python and local
sherpa-onnx NeMo Parakeet TDT 0.6B v3 INT8 encoder. The probe reads
only public WAVs and the training feature cache. Use a new output file.

```sh
export VECLIB_MAXIMUM_THREADS=1 OMP_NUM_THREADS=1
"$P" -m unittest teacher_features_test
"$P" teacher_features.py "$D" "$D/scale01" "$ENCODER" "$D/feature-fit.npz"
```

Check reference, language and frame count against native Q8 TSTT
pre-fusion rows, AUTO with 320 ms chunks. Average consecutive 40 ms
rows and pair with the full-context 80 ms teacher grid. Drop incomplete
pairs and unmatched edge frames. This approximates the grid phase.
The teacher uses the lab's NeMo-style log mel features with per-bin
sample standardization. No decoding or teacher text is used.

Fit one 1024 by 1024 ridge projection on eight utterances per language.
Center both matrices on training means. Set the ridge coefficient to
one percent of the mean Gram diagonal. Evaluate the next four distinct
transcripts per language. Compare corresponding frames with a seeded
within-utterance permutation of teacher rows. Report median per-clip
mean cosine after subtracting the teacher training mean. These are
holdouts for this projection only. Speakers may overlap.

Teacher time includes feature extraction and CPU ONNX inference with
one thread. Projector time covers centering cached native pairs and
multiplication. Both are wall time on a busy machine. Neither measures
live display latency or native encoding. The offline teacher may see
future audio. The resulting NumPy adapter is for analysis only. Neither
encoder, the native TSTT file nor the decoder was updated. A positive
gap supports testing an auxiliary loss, not an ASR quality claim.

## Local pilot

Teacher SHA-256
`acfc2b4456377e15d04f0243af540b7fe7c992f8d898d751cf134c3a55fd2247`.
The fit used 1,673 pairs and saved 4,203,224 bytes.

| Holdout | Pairs | Matched | Shuffled | Teacher ms | Projection ms |
| --- | ---: | ---: | ---: | ---: | ---: |
| PL | 451 | 0.12687 | 0.02560 | 2088.05 | 1.04 |
| EN | 427 | 0.14638 | 0.02998 | 2079.90 | 0.40 |

Aligned rows beat the shuffled control in both group medians, but
absolute cosine remained low. Test other teacher layers and temporal
offsets on a separate development partition before changing any model.
