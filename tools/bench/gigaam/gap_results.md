# Continuous speech after long blank runs

See [diagnosis and reproduction](gaps.md). The Q8 TSTT weights, AUTO
mode, frontend, opening and offline decoder stay unchanged. No state
is reset at a storage boundary. The second predictor shares all
encoder rows and weights. Only this predictor discounts blank scores
after 50 consecutive blank-only rows following speech. Confidence
uses the original logits.

The original predictor has priority. After more than 24 quiet encoder
rows, the second predictor may supply words. Once selected it continues
until the original predictor starts a word. Both transitions require
a leading SentencePiece word marker. This avoids splicing suffixes
from different histories. A partial word can still be lost. There is
no text replacement or language rule in this change.

## Matched comparison

Use separate roots with identical PCM and index files. Run longform.py
with four threads in each arm. Use the same compiler flags. Changing
-O2 to -O3 alone changed four delivery events in one 28 s control.
Use the same 320 ms stream for all files, starting fresh for each file.
The two offline drafts use overlapping windows and midpoint ownership.

```sh
"$P" parakeet_long.py "$ROOT" "$PARA" --threads 2
"$P" parakeet_compare.py "$ROOT/index.jsonl" "$BASE_RESULTS" "$NEW_RESULTS" "$TIMED_RESULTS" "$PK_RESULTS"
"$P" gap_report.py "$ROOT/index.jsonl" "$BASE_RESULTS" "$NEW_RESULTS" "$TIMED_RESULTS" --edits
```

For a diagnostic replay only, supply the original and the single
discounted predictor logs to gap_pair.py with --guarded. Without
the flag it simulates an unguarded switch. Packet timestamps cannot
always recover multiple encoder chunks delivered at EOF. Use native
runs for all scores.

## Public controls

Three FLEURS clips each in PL, EN, DE, ES, FR and RU. Total 259 words.
Isolated edits were unchanged within each build. No correctly decoded
first or last word was lost in isolation. No words appeared in the
measured quiet tails. Spaced columns score concatenation with pauses.

| Context ms | -O2 isolated | -O2 spaced | -O3 isolated | -O3 spaced |
| ---: | ---: | ---: | ---: | ---: |
| 160 | 27 | 99 → 31 | 28 | 87 → 30 |
| 320 | 26 | 83 → 32 | 26 | 83 → 32 |
| 640 | 24 | 107 → 51 | 24 | 112 → 56 |

## Parakeet transfer

[Weight inspection](teacher_weights.md) found different predictor
widths, output inventories and subsampling. Matching tensor shapes
alone do not establish matching feature bases. The [projection
pilot](teacher_features.md) beat shuffled pairs in both languages.
The [sequence pilot](teacher_decoder.md) missed all eight first words.
Keep [Parakeet as a comparison](parakeet_public.md). Neither pilot
changes the shipped weights or adds runtime dependencies.

## Full local run

Matched -O2 builds processed all 3,995,326,754 samples at 16 kHz
(69.36 hours, 78 files, 8,955 intervals). Three files were used for
initial tuning. Later revisions also used failures from the other 75,
so these are regression checks. Two pairs overlap in audio content.
Do not treat these as independent observations.

| Arm | Whisper edits | Parakeet edits | Empty intervals | Newly empty |
| --- | ---: | ---: | ---: | ---: |
| Original | 287524 | 284204 | 1756 | — |
| Single discounted predictor | 193393 | 204694 | 7 | 2 |
| Two predictors with word boundaries | 188305 | 200557 | 6 | 0 |
| Plus acoustic activity check | 188331 | 200557 | 7 | 0 |

Edits use all files with alignment across interval boundaries within
each file. Both offline drafts had words in 8,690 intervals. Only
these count for the two empty columns. In 1,718 original gaps the
final decoder emitted at least one word shared with both drafts.
Scored separately, 6,619 intervals improved and 77 worsened against
both drafts. The drafts themselves differ by 114,683 word edits.
Agreement cannot establish WER or guarantee complete speech recovery.

On the 75 later files, Whisper edits fell from 278994 to 182557
and Parakeet edits from 276319 to 194682. Neither distance rose on
any whole file. Removing one file per overlapping pair gave reductions
of 34.59% and 29.60%, versus 34.57% and 29.54% on all 75.

The second path needs recent activity. After at least one second below
-50 dBFS in blocks of up to 100 ms it stops supplying extra words.
Both states keep advancing. Run gap_quiet.py with --skip 3 on these
same files. During sustained quiet the original had zero deliveries,
the single predictor 23, the two predictors 21 and the final version
zero. This test does not cover every background sound.

For a warm timing check use the first 56 seconds of the same pilot,
one warmup per arm then three ABBA cycles. Median elapsed time across
six runs per arm was 2555.5 vs 2583.5 ms (+1.1%). This measures total
processing, not time to first word. On an 84 s excerpt with a partial
tail, feeds of 160, 997, 5120 and 16000 samples produced identical
bytes within each of the three encoder contexts.
