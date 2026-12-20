# GigaAM first speech experiment

[Experiment backlog, native benchmarks and upstream review](EXPERIMENTS.md)

See the [encoder profile](profile.md), [FFN exports](ffn.md) and
[English, Polish and mixed speech comparison](compare.md).
The [word confidence benchmark](confidence.md) compares four ways to
score a word and measures how many errors a reviewer can find.

Can a change in RNN-T training move the first correct word to 300–500 ms
after speech starts while preserving transcription quality?

## Local setup

Use Python 3.12 from this directory. The default root is
`~/.cache/vis-giga-lab`. Keep all clips, labels, weights and run output there.

```sh
D="$HOME/.cache/vis-giga-lab"
mkdir -p -m 700 "$D"
uv venv --python 3.12 "$D/env"
P="$D/env/bin/python"
uv pip install --python "$P" -r requirements.txt
"$P" lab.py fetch
```

Fetch pins [GigaAM Multilingual v2](https://huggingface.co/ai-sage/GigaAM-Multilingual-v2/tree/c21483b5e185ff32f6fb2e2c801f92f4e7fbfee8).
The loader checks SHA-256 before importing its Python code and loading FP32
weights. Inference and training run locally on CPU.

Create `$D/clips.jsonl` with one row per mono 16 kHz PCM16 WAV.

```json
{"audio":"clips/example.wav","split":"train","group":"session-a","onset_ms":280,"text":"Dzień dobry."}
```

Use train, dev and test. Preserve initial silence. Mark the first speech
sample in milliseconds and transcribe the whole clip including repeats.
Keep each session and all its overlapping cuts in one group and split.
The loader rejects groups, identical PCM and normalized transcripts shared
across splits. Review near duplicates separately.

```sh
"$P" lab.py pilot --run trial01
```

## Paired design

Compare the untouched base with three arms starting from the same weights.

- Control uses RNN-T negative log likelihood.
- [FastEmit](https://arxiv.org/abs/2010.11148) scales label gradients by 1.05.
- [Delay penalty](https://arxiv.org/abs/2211.00490) adds 0.01 × (T/2 − t)
  to each label transition score before marginalizing alignments.

Tune the last encoder block's convolution output projection and the E2E
joint encoder projection, including biases. Freeze all other weights.
Use Polish conditioning for this corpus, dropout off, AdamW at 1e-5,
no weight decay, gradient norm limit 1, one clip per update, seed 42.
Alternate 160 and 320 ms contexts by row and epoch. Add 0–319 ms random
leading silence. Each arm sees the same order and shifts.

Each run saves its data and script hashes, settings, per-case scores,
loss and gradient norm per update, and the four tuned tensors per arm.
Use a fresh run name for each trial. Compare by clip, context and shift.
The four shifts (0, 80, 160, 240 ms) are repeated measures.

Console columns in order are context in ms, cases, median first text ms,
median stable word ms, correct first words, matching initial prefixes,
word edits and reference words. Missing outputs count as infinite latency.
The first text can be a fragment. Stable time is when the first word
stops changing, even if wrong. Score correctness separately. Ignore case
and punctuation. Inspect early emissions before the annotated onset.

These are audio times from a masked full-clip forward pass and greedy
decoding, assuming 40 ms frames, chunk boundaries, 10 ms feature lookahead
and a final flush. They exclude inference, transport and rendering.

## Selection rule

```sh
"$P" report.py "$D/trial01" > "$D/trial01/report.csv"
```

For each context require a lower first-text median than both base and
control, no higher p90, more correct stable words within 500 ms, no lost
correct first words, and no increase in edits, early emissions or misses.
If neither penalty qualifies, stop before test. Otherwise pick the most
correct stable words within 500 ms, breaking ties by lower p90. Test one
winner once with the same code, data, epochs and shifts.

```sh
"$P" lab.py test --run trial01 --arm "$WINNER"
"$P" report.py "$D/trial01/test"
```

A small pilot only checks feasibility. Before rollout collect fresh sessions,
audit onset and full references, stratify by silence and noise, and estimate
paired confidence intervals by resampling sessions. Require median stable
correct word time at most 500 ms with no quality regression. Repeat after
Q8 export through the live gateway in Chromium and WebKit. Measure time
from actual speech to displayed text and check complete final transcripts.

## Native experiments

- [Language detection from the current utterance](lid.md)
- [Earlier token and character previews](early.md)
- [Structured FFN pruning and distillation](distill.md)
- [Attention masks and workspace measurements](profile.md#stream-workspace-and-masking)


## PL and EN training pilot

Prepare the [corpus](corpus.md) and [native archive](profile.md).
Use absolute paths. Run from this directory with the comparison Python
environment and PyTorch available.

```sh
P="$P" D="$D" MODEL="$MODEL" LIB="$LIB_DIR" bash pilot.sh
"$P" -m unittest corpus_test ctc_test student_test
```

The runner validates the full local pool, then each arm reads its own
subset from the original archives and manifest. Each run creates a private
CTC directory. Set LIMIT (distinct transcripts per language, default 12)
and EPOCHS (default 40) for the [CTC arm](ctc.md). The [496M student](student.md)
uses a separate fixed calibration split. Compare each to its paired native
control only. The pruned model is a diagnostic.

Exit 3 rejects one or both candidates. Per clip require no added edits,
no lost correct start, nonempty output and no slower or premature first
fragment. CTC also checks stable first word delay. Student starts use
the first word of the final hypothesis. These are screening checks.
Even a pass needs independent validation for the 300–500 ms goal.
No weights are installed.

## Continuous speech

Use the [long recording protocol](longform.md) for private local inference
and the 200 ms target. See [larger CTC training](scale.md),
[compact exports](compact.md) and [multilingual controls](poly.md).
