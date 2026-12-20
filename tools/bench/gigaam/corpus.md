# Local training index

Run from the lab directory using the [comparison environment](compare.md).
Use the FLEURS WAV archives and TSVs from [language](lid.md) and
[opening](early.md) in `$D/lid`, the pinned LibriSpeech sample in
`$D/nemo-probe/en.parquet`, and the reviewed [Vis manifest](README.md).
Keep the root private and outside the checkout.

```sh
D="$HOME/.cache/vis-giga-lab"
"$P" -m unittest corpus_test
"$P" corpus.py --root "$D"
```

The command verifies source hashes for both public corpora, checks WAV
lengths against FLEURS metadata and writes `corpus.jsonl` atomically
with owner-only permissions. Each row gives the source, relative path,
tar member name or LibriSpeech ID, language, split, group, text, label
status, sample count, optional onset in milliseconds and SHA-256 of
rounded, saturated mono 16 kHz PCM16LE. Read the original samples for
training. Vis rows refer to local WAVs with no archive member.

| Source | Language | Use | Clips | Seconds |
| --- | --- | --- | ---: | ---: |
| FLEURS dev | PL | Pilot training | 338 | 3041.28 |
| FLEURS dev | EN | Pilot training | 394 | 3765.18 |
| Vis | PL | Diagnostic | 21 | 63.71 |
| LibriSpeech | EN | Diagnostic | 73 | 481.03 |

This is the available pool. Each benchmark reports its own actual subset.
The original FLEURS dev split is training material for this pilot only.
No speaker IDs are available there, so all FLEURS data stays on one
side. There are 732 distinct recordings but only 293 distinct reference
strings. LibriSpeech here contains one speaker. All Vis groups stay
together in evaluation. Require reviewed labels and preserve the original
sealed test exclusions. Never import raw ASR hypotheses as references.
Vis labels are approximate. For students fitted on Vis training clips
use only original Vis dev groups for comparison.

Reject shared sample hashes, groups and normalized texts across splits.
These checks cannot establish identity across unrelated datasets or
detect arbitrary near duplicates. Do not infer population-level quality
or production rights from this pilot. Keep private audio and indexes local.
