# Missing turns in continuous GigaAM

## Reproduce

Use the [long recording setup](longform.md). Keep a private local
manifest with one row per recording. Use the same Q8 TSTT, AUTO, clean
head and 320 ms context. Build a library per revision as in the
[compact experiment](compact.md). The detector below requires a known
speech fixture with activity in both first 28 s intervals. Pass its row
number without copying text, paths or model weights into the checkout.

```sh
"$P" gap_test.py "$BASE" "$MODEL" "$ROOT" --index "$ROW"
"$P" gap_test.py "$CANDIDATE" "$MODEL" "$ROOT" --index "$ROW"
"$P" gap_bench.py "$D" "$MODEL" "$BASE" "$CANDIDATE" --count 3
"$P" -m unittest gap_report_test
```

Use a fresh output root for each native build. Retain the same input
hashes and sample counts. The long-form writer keys by model digest,
so reusing a root would reuse old transcripts. Run both arms to EOF.
Use the same independent timed transcript directory for both.

```sh
"$P" longform.py "$NEW_ROOT" native --threads 4 --lib "$CANDIDATE" --model "$MODEL"
"$P" gap_report.py "$ROOT/index.jsonl" "$BASE_RESULTS" "$NEW_RESULTS" "$TIMED_RESULTS"
```

Use --partial for a progress snapshot. The final check rejects missing
files, unequal window counts, gaps, duplicated IDs and incomplete tails.
The sample positions refer to delivery, not acoustic onset. The draft
uses midpoint ownership for overlapping offline windows. Counts of
matching words use ordered matching blocks from SequenceMatcher.
They are not WER. An unmatched token may be correct. Inspect differences
by ear before promoting any labels. No language hints or text repair.

## Diagnosis

On the opening 84 s of one continuous recording, changing 320 ms packets
to 10 ms left the text identical on all three storage intervals. The
middle interval had RMS 0.061 and peak 0.608. The model still emitted
nothing. The local original floating-point model in streaming AUTO gave
3, 0, 0 words with the formatted head and 5, 13, 12 with the raw head
on identical encoder outputs (boundaries 28.17, 56.01 and 83.85 s).

With Q8, hold the encoder outputs fixed and change only predictor
history for diagnosis. The second interval goes from 0 to 14 words
without opening bias. Changing only layer caches at the same boundary
also changes emission. The evidence localizes a failure of joint
scoring. Neither a broken transport nor a single corrupt cache is
required. It does not identify a particular faulty training example.

A greedy RNN-T blank advances acoustic time while keeping the same
prediction. Repeated blank wins can suppress a whole turn. Mixing the
predictor projection with its initial value hurt agreement in several
trials. A constant large blank penalty produced too many extra words.
Use a bounded correction after an emitted token and 50 complete
blank-only rows. Each row represents 40 ms. The discount approaches
three logit units with a one-second time constant. Saturate the counter
at 500 rows to avoid overflow. An emitted token ends the run. The
predictor and all encoder caches remain continuous. No correction
applies to the first token, repeated emissions on a frame, or offline
decoding. This is inference calibration, not retraining.

## Checks

The failing fixture originally gave 3 and 0 words. The candidate gave
15 and 18. This checks emission only. Use separate quality controls.
For the public runs below, both libraries used Clang `-O3` and four
threads. Match compiler flags, kernels and thread counts across arms.
Changing only the optimization level changed token emissions on the
same audio. Keep a separate output root for each build.

The public screen uses distinct FLEURS prompts per language. Compare
isolated clips and a single stream concatenating them with six seconds
of silence after each clip. Count deliveries during the final four
seconds of each pause. Exit 3 flags a regression. The sample is small.

| Language | Words | Isolated edits both | Spaced baseline | Spaced candidate |
| --- | ---: | ---: | ---: | ---: |
| PL | 42 | 1 | 8 | 7 |
| EN | 46 | 9 | 12 | 12 |
| DE | 37 | 3 | 11 | 3 |
| FR | 71 | 8 | 37 | 8 |
| ES | 29 | 3 | 12 | 3 |
| RU | 34 | 2 | 3 | 3 |

At 320 ms, both builds made 26 edits in 259 words on isolated clips.
The continuous streams with pauses went from 83 to 36 edits. Neither
build emitted words in the measured quiet tails. The public check used
three short clips per language. It cannot certify conversational WER.

| Context ms | Isolated baseline | Isolated candidate | Spaced baseline | Spaced candidate |
| ---: | ---: | ---: | ---: | ---: |
| 160 | 28 | 28 | 87 | 35 |
| 320 | 26 | 26 | 83 | 36 |
| 640 | 24 | 24 | 112 | 58 |

All three runs returned zero. No clip lost a correct first or last
word in isolation. No language regressed in total edit count on spaced
speech. There were no word deliveries in the measured quiet tails.

## Count word edits

Add `--edits` to the report command to count insertions, deletions and
substitutions against the offline draft. This measures agreement with
the draft. A human transcript is needed to assess accuracy.

Compare `base_edits` and `candidate_edits` over `continuous_reference_words`.
Each recording starts a fresh alignment. Partial runs use the common
prefix. Stream fragments join before tokenization so late words can
match across windows. The `*_window_edits` totals score windows separately.
`edit_improved` and `edit_worse` count windows with fewer or more edits.

## Check quiet audio

Run the quiet check on complete logs. Use the same feed sizes in both
arms. Set `--skip` to the number of tuning recordings at the start of
the index.

```sh
"$P" gap_quiet.py "$ROOT" "$BASE_RESULTS" "$NEW_RESULTS" "$TIMED_RESULTS" "$PARAKEET_RESULTS" --skip 3
```

Count each delivery containing a word fragment once. All 40 consecutive
100 ms blocks before delivery must have RMS below −50 dBFS. Exclude
deliveries if either offline draft has a word midpoint from four seconds
before through one second after delivery. This includes margin words.
The check flags possible speech during quiet audio. It can miss soft
speech or count late output. Exit 3 means at least one recording had
more such deliveries than the baseline.
