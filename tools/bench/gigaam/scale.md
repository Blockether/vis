# Larger bilingual CTC pilot

Run from this directory after the [corpus check](corpus.md) with the
[CTC environment](ctc.md). Use a new private output directory. It holds
text, hidden states and a trained head. Keep all files local.

```sh
umask 077
"$P" -m unittest ctc_test scale_test
"$P" scale.py "$LIB" "$MODEL" "$D" "$D/nemo-probe/en.parquet" "$D/scale01"
```

The first 128 eligible distinct FLEURS dev transcripts per language
supply 1,215.24 seconds of Polish and 1,213.44 seconds of English.
The earlier pilot used 12 per language. Train the same linear CTC
projection for 15 epochs, 480 updates, with the original seed and
optimizer. The alphabet comes only from training. No language tags or
text repairs. Four workers run native Q8 streams in AUTO mode, each
using two threads. Set `--workers` to change concurrency. Preserve
the original recording order in the feature cache.

Score the 21 Vis train/dev and 21 LibriSpeech clips from the original
pilot. Vis labels are approximate. LibriSpeech covers one speaker. Keep
the Vis test set sealed. Each feed provides both the native RNN-T text
and encoder states. Reload the head-only TSTT file in the lab reader
and run the projection on those states in PyTorch. The head needs
the frozen Q8 encoder. No production model is installed.

First and last count exact words in the flushed text. Character edits
include spaces. Time runs from annotated or estimated onset to the
end of the feed in audio milliseconds, excluding compute and display.
Read all characters from a single feed together. A matching prefix
requires the first visible word or fragment to begin the first reference
word. Stable requires that whole word to remain correct. Count missing
events at infinity. A 320 ms feed cadence limits opportunities for an
update by 200 ms.

Exit 3 rejects any clip with more word or character edits, a lost correct
first word, last word or initial prefix, empty output, a premature or
later first fragment, or later stable correct first word.

## Local result

The 49-character head used 205,678 bytes. Mean training loss fell from
2.313 to 0.889. All 42 evaluation files matched a two-worker replay,
including encoder states and native text.

Each row covers 21 clips. Delays are medians. CTC 12 and CTC 128 count
training examples per language. The earlier head used 40 epochs.
Rescore both heads with the same feed-level prefix rule.

| Language | Arm | Character edits | Word edits | First | Last | Prefix | First ms | Stable ms |
| --- | --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| PL | Native | 153/604 | 43/112 | 14 | 9 | 15 | 1250 | 1540 |
| PL | CTC 12 | 320/604 | 101/112 | 2 | 0 | 9 | 1030 | ∞ |
| PL | CTC 128 | 301/604 | 106/112 | 3 | 0 | 9 | 1120 | ∞ |
| EN | Native | 20/999 | 8/192 | 19 | 20 | 19 | 750 | 760 |
| EN | CTC 12 | 366/999 | 174/192 | 7 | 2 | 10 | 750 | ∞ |
| EN | CTC 128 | 266/999 | 145/192 | 11 | 6 | 15 | 750 | 1890 |

Only 11 PL and 18 EN clips had a feed boundary within 200 ms of onset.
No arm emitted a fragment by then. No output was empty or premature.
By 500 ms, native had two stable correct English starts and CTC 128
had one. All other counts were zero.

Reject the larger head on 19 PL and 21 EN clips. It lost 11 correct
Polish starts and nine endings, plus eight English starts and 14 endings.
The 130 ms earlier Polish fragment came with more than twice as many
word edits as native. Keep the native decoder.
