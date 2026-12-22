# One VoxCPM2 voice for Polish and English

Train one attention adapter in PyTorch. Keep the AudioVAE, tokenizer and
reference fixed. Export a separate TSTT candidate on a Mac. The gateway
does not load Python, MLX or an adapter.

## Prepare

Use [OpenBMB/VoxCPM](https://github.com/OpenBMB/VoxCPM/tree/300e4260b509066151d623dc9c0aa922cf82232b)
with its training packages and the original VoxCPM2 BF16 weights.
Keep the source audio, runs and checkpoints outside this repository.

Start every clip from the same frozen voice. Use material cleared for
training. Review transcripts, accent, identity, noise and clipping before
marking each clip approved. A hash records the declared source. It cannot
verify the speaker. Do not feed clones back as new references.

Supply a UTF-8 CSV with these columns.

```csv
text,audio,lang,split,group,anchor_sha256,approved
```

Use a path relative to the CSV for each mono 48 kHz PCM16 WAV. Use
`pl` or `en`, and `train` or `val`. Put related phrases, translations and
takes in one group. Set the anchor field to the SHA-256 of the reference
file and approved to `yes`. Keep counts equal within each split. Inspect
durations in audit.json for time imbalance. Hold out the benchmark entirely.

## Train and export

Set UPSTREAM to the VoxCPM checkout, BASE to the BF16 directory and
RUNTIME to the pristine Vis Q4 directory. RUN and CANDIDATE must be new
directories. Check the upstream defaults in train.yaml before training.

```sh
python tools/vox/prepare.py clips.csv anchor.wav "$BASE" "$UPSTREAM" "$RUN"
python "$UPSTREAM/scripts/train_voxcpm_finetune.py" --config_path "$RUN/train.yaml"
python tools/vox/export.py "$BASE" "$RUNTIME" "$RUN/weights/$STEP" "$CANDIDATE"
```

STEP names a checkpoint folder with lora_config.json and lora_weights.safetensors.
The exporter checks every target against a fresh Q4 packing of its base.
It merges in float32, rounds to BF16 and packs affine Q4 in groups of 64.
The candidate contains VOX2.header and VOX2.tstt. Copy the same vox-stream,
bpe.bin, baritone.f and baritone.pl.txt into the candidate for offline tests.

## Compare

Render the same unseen prompts once per variant with the same seed. Compare
the base, PyTorch adapter and TSTT candidate. Include names, dates, short
questions and language switches. Check WER per language and listen for accent
and artifacts. Use a held-out CSV with lang and audio columns for each run.

```sh
python tools/vox/identity.py heldout.csv speaker.onnx
python -m unittest discover -s tools/vox
```

Use the same 16 kHz Sherpa speaker encoder for every run. Compare median
within-language cosine similarity and cross-language median and tenth
percentile. Pairs share clips and are correlated. Reject changes that
improve similarity at the cost of pronunciation or stability.
