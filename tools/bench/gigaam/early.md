# Opening prefix readout

The probe instruments a temporary C build. Before the first output,
capture the strongest nonblank piece, its logit gap below blank and its
lead over the runner-up. Keep the native predictor and all commits
unchanged. A hypothetical preview can use an earlier feed. Native output
wins ties. Stop at the first feed containing a word character.

Use the [native library build](ffn.md) and [comparison inputs](compare.md).
Use a new private output directory. Traces contain text from the recordings.

```sh
D="$HOME/.cache/vis-giga-lab"
P="$D/env/bin/python"
T=tools/bench/gigaam
for offset in 0 80; do
  "$P" "$T/early.py" "$LIB" "$MODEL" "$D" "$R/en.parquet" "$R/open-$offset" --shift "$offset"
  "$P" "$T/early_report.py" "$R/open-$offset"
done
```

For the linear readout, run [the language probe](lid.py) with
`--save-features "$D/lid/features.npz"`. Keep the audio archives in
the same folder. Download the matching FLEURS dev transcripts.

```sh
for lang in pl_pl en_us; do
  curl -fsSL "https://huggingface.co/datasets/google/fleurs/resolve/main/data/$lang/dev.tsv" -o "$D/lid/$lang.tsv"
done
"$P" "$T/early_head.py" "$D" "$R/en.parquet" "$D/lid" "$R/open-0"
"$P" "$T/early_head.py" "$D" "$R/en.parquet" "$D/lid" "$R/open-0" --gate
```

Fit four ridge classifiers on 320 FLEURS development clips alone. Each
uses an increasing number of AUTO encoder chunks before language fusion
(1–4 at 320 ms), mean pooled over normalized 1024-dimensional frames.
Each predicts one of 24 initial characters. A runner-up margin gates
the preview. Optional energy gating masks frames before estimated speech
and waits for 160 ms from detection. Only audio already consumed can
enable output. No reference onset or language hint enters the decision.

## M4 Max Q8 pilot

21 Vis train/dev and 21 English LibriSpeech clips. No sealed test data.
Subtract labeled Polish onset or estimated English onset (three of four
10 ms frames above RMS 200/32768). Report first fragment on the audio
clock. A match can be as short as one letter of the first word. Count
missing outputs as infinite latency. The hit count requires a matching
prefix from 0 through 500 ms. A loss replaces a previously correct prefix
with a wrong one. All 84 unshifted 320 ms baseline first pieces and times
matched the uninstrumented comparison after normalization.

| AUTO | Offset ms | Median ms | Correct / 42 | Hits / 42 | Losses | Before onset |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| 160 native | 0 | 910 | 37 | 1 | 0 | 0 |
| 160 gap ≤ 2 | 0 | 890 | 39 | 2 | 0 | 0 |
| 160 gap ≤ 10 | 0 | 425 | 17 | 7 | 22 | 2 |
| 160 native | 80 | 890 | 35 | 2 | 0 | 0 |
| 160 gap ≤ 2 | 80 | 805 | 35 | 2 | 1 | 0 |
| 160 gap ≤ 10 | 80 | 515 | 22 | 6 | 14 | 0 |
| 320 native | 0 | 970 | 34 | 2 | 0 | 0 |
| 320 ridge margin 0.05 | 0 | 300 | 14 | 3 | 21 | 10 |
| 320 gated ridge margin 0.05 | 0 | 495 | 17 | 4 | 18 | 0 |
| 320 gated ridge margin 0.2 | 0 | 895 | 33 | 3 | 1 | 0 |

Sweep 56 gap/lead/length combinations per context and prompt. The 80 ms
shift changes packet alignment on the same recordings. Do not count
these as independent examples. No tested policy reached the target
without losses. Reject both previews. The gated head removes pre-speech
guesses but lacks enough training diversity to justify deployment.

## Align training speech

Repeat the language probe with
`--speech-only --save-features "$D/lid/aligned.npz"`, preserving the
original features.npz for evaluation. Add `--aligned` to the opening head
command. The training cuts start 40 ms before the first 20 ms RMS frame
at or above 0.01. Drop examples with no crossing or less than 1290 ms
left. This retains 138 Polish and 51 English examples and covers only
22 initial letters. Energy filtering changes the training distribution.

Keep evaluation streams intact. Pool encoder frames overlapping the
detected speech window and require 200 ms from its start. Select a head
by rounding the consumed window up to the nearest 320 ms. The gate can
only fire once the triggering RMS frame is available. Reference onsets
are used only in scoring.

| Margin | Median ms | Correct / 42 | Hits / 42 | Losses | Before onset |
| --- | ---: | ---: | ---: | ---: | ---: |
| 0 | 415 | 8 | 6 | 27 | 0 |
| 0.025 | 430 | 12 | 4 | 24 | 0 |
| 0.05 | 645 | 24 | 3 | 13 | 0 |
| 0.1 | 820 | 29 | 2 | 5 | 0 |
| 0.2 | 970 | 34 | 2 | 0 | 0 |

The 0.2 head always abstained. A wrong first guess stays wrong even
if corrected within 500 ms. Run `python3 -m unittest tools.bench.gigaam.early_test`
from the repository root to verify the metric.

## Training gain control

Place gain.npz from the [gain-matched language run](lid.md) in the same folder as features.npz. Pass `--gain` to
early_head.py. Use gain.npz with all 320 training rows. Keep original
evaluation levels. At margin 0.025 the median was 435 ms with 15/42
correct prefixes, 7/42 correct by 500 ms and 20 lost starts. At margin
0.1 we saw 895 ms and 34/42 correct, but one previously correct prefix
was lost. Reject both.

Two further English files from the local Vis archive had correct native
starts. Score them separately. A fixed RMS threshold of 200/32768 put
onset at 820 ms on the quieter file, versus 270 ms at 50/32768.
The first AUTO output at 970 ms thus looks like either 150 or 700 ms
of delay. The other onset was 760 ms at both levels, with first output
at 2250 ms for the 320 ms context. Require independent onset annotations
before using these examples to judge latency.
