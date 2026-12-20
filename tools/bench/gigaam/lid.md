# Language probe

Use the [comparison environment](compare.md), the same Q8 TSTT and the
same train/dev, English and mixed samples. Add scikit-learn 1.10.0.
Set LIB to the native Cargo archive directory. Keep both archives and any
saved features private. Download the two [FLEURS](https://huggingface.co/datasets/google/fleurs)
development archives as pl_pl.tar.gz and en_us.tar.gz, e.g.

```sh
for lang in pl_pl en_us; do
  curl -fsSL "https://huggingface.co/datasets/google/fleurs/resolve/main/data/$lang/audio/dev.tar.gz" -o "$R/$lang.tar.gz"
done
probe() {
  "$P" tools/bench/gigaam/lid.py "$LIB" "$MODEL" "$R" "$D/clips.jsonl" "$R/en.parquet" "$@"
}
probe --save-features "$R/features.npz"
probe --speech-only
probe --speech-only --balanced
probe --speech-only --balanced --match-gain --save-features "$R/gain.npz"
probe --speech-only --balanced --match-gain --shift 80
```

The temporary C build captures pre-fusion encoder states. A 1024-weight
logistic probe pools normalized rows across up to four 320 ms chunks.
Train on the first 160 eligible recordings per language in archive order.
Keep all prefixes of each recording together. Check archive hashes and
reject duplicate training PCM or exact overlap with evaluation audio.
No Vis or LibriSpeech audio trains this head. The mixed clips reuse
evaluation material. Never count them as extra independent speakers.
The optional export stores training features, language codes and evaluation
features as arr_0, arr_1 and arr_2. Exclude the sealed test split.

Columns are corpus, policy, routes, wrong routes (monolingual only),
edits, words, correct starts, lost starts, clips with Cyrillic, misses
median first fragment ms and clips with more edits than AUTO. Only Polish subtracts estimated onset.
Policy 0 is AUTO. Policies 1 through 4 simulate restarting from buffered
PCM at one fixed boundary. Policy -1 chooses the first score of at least
0.8 before any text. Abstain otherwise. These replays charge audio time
to the decision boundary but omit redundant computation. Policy -2 runs
the actual head in C before late fusion with no restart. Its route counts
come from the native decision. The probe is serial,
resets on every utterance and stores nothing at the gateway.

| Policy | PL edits /112 | PL correct starts /21 | PL first ms | EN edits /192 | Mixed edits /182 |
| --- | ---: | ---: | ---: | ---: | ---: |
| AUTO | 43 | 14 | 1250 | 8 | 64 |
| Native switch | 39 | 15 | 1050 | 6 | 57 |
| Replay | 36 | 16 | 1030 | 7 | 56 |
| Speech replay | 43 | 17 | 1170 | 6 | 65 |
| Balanced speech replay | 48 | 15 | 1170 | 5 | 63 |

Reject all candidates. The native switch lost one previously correct Polish
start. Replay misrouted 18 of 20 routed English clips. Many early FLEURS
windows were almost silent. Speech replay trains from 40 ms before the
first 20 ms window with RMS at least 0.01 and skips evaluation chunks
below the same RMS for classification only. It retains 138 Polish and 51
English training clips with sufficient trailing audio. Wrong routes fell
to 6/12 for English and 1/13 for Polish. Balancing the classes gave 2/13
wrong English routes but 3/12 wrong Polish routes and a lost start.
The language scores are uncalibrated. Collect independent speakers, matched
noise floors and other languages before considering a runtime change.

## Match training levels

Set the 95th percentile of each training clip's 20 ms RMS levels to
0.06 before finding speech. This keeps 160 clips per language. Use the
original gain at evaluation. Compute the RMS gate per 320 ms chunk.
The C probe can read the corresponding gate bit only after that chunk.
The first confident decision applies to late fusion and following chunks.
This two-class experiment cannot replace detection across all Vis languages.

| Added silence ms | Policy | PL edits /112 | PL correct starts /21 | PL first ms | EN edits /192 | Mixed edits /182 |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| 0 | AUTO | 43 | 14 | 1250 | 8 | 64 |
| 0 | Native switch | 40 | 18 | 1120 | 7 | 69 |
| 0 | Replay | 33 | 19 | 1020 | 5 | 62 |
| 80 | AUTO | 49 | 14 | 1200 | 8 | 65 |
| 80 | Native switch | 37 | 16 | 1090 | 8 | 75 |
| 80 | Replay | 37 | 18 | 990 | 8 | 75 |

The shift repeats the same cases. Both policies lost quality on four
of ten shifted language switches. The unshifted native switch selected
the wrong language on two of 14 routed English examples and abstained
on two additional English recordings from the local Vis archive.
Keep the existing gateway policy. Compare against real session history
on independent multilingual sessions before considering removal.
