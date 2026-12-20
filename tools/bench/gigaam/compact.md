# Smaller GigaAM files

Keep Q8. A lossless zstd archive saves 88,577,463 bytes (10.8%) on the Q8
download. Unpacking restores the original file byte for byte. It still
takes 822,841,448 bytes on disk. A native export with both recurrent
predictor matrices quantized to INT8 saves 2,447,360 bytes (0.30%) on
disk. It keeps both heads, the full encoder and all languages, but
lost a correct start and a correct end in Polish streaming.

| Export | Native bytes | zstd bytes |
| --- | ---: | ---: |
| Original Q8 | 822,841,448 | 734,263,985 |
| Q8 with INT8 recurrent matrices | 820,394,088 | 731,965,405 |

Use [the comparison environment and audio](compare.md) and a trusted
GigaAM Q8 file. Set LIB to the native archive directory, MODEL to the
file and P to the Python executable. Run from this directory on Apple
Silicon. The archive check used zstd 1.5.7.

```sh
D="$HOME/.cache/vis-giga-lab"
R=$(mktemp -d /tmp/vis-compact.XXXXXX)
clang -dynamiclib -Wl,-force_load,"$LIB/libtstt.a" "$LIB"/libtstt_kernels*.a \
  -framework Accelerate -o "$R/lib.dylib"
"$P" -m unittest compact_test
"$P" compact_export.py "$MODEL" "$R/slim.tstt"
zstd -1 --single-thread -c < "$MODEL" > "$R/base.zst"
zstd -d -c "$R/base.zst" > "$R/base.tstt"
cmp "$MODEL" "$R/base.tstt"
zstd -1 --single-thread -c < "$R/slim.tstt" > "$R/slim.zst"
wc -c "$R"/*.zst
"$P" compact.py "$R/lib.dylib" "$D" "$MODEL" "$R/slim.tstt"
```

The exporter replaces raw.whh and e2e.whh only. For each row divide
its largest absolute value by 127 and round the scaled weights to the
nearest signed byte. Store one float scale per row. The native loader
reads these matrices directly.

## Paired replay

Replay 21 Polish train and dev cuts and 21 short LibriSpeech recordings
with automatic language selection, the formatted head and four threads.
Polish references are approximate. Alternate model order by clip. Compare
the whole recording with tstt_transcribe and separately feed 10 ms packets
until the final flush. Score the first and last words of each complete
hypothesis after case and punctuation folding. Compare every emitted
piece and sample position before normalization.

Measure first fragment on the audio timeline from marked Polish onset
or estimated English onset. For English use the first four-frame window
with three or more 10 ms frames above a standard deviation of 200/32768.
The 200 ms count includes fragments before the first full word. These
times exclude compute, transport and paint. Feed costs include native
work and call overhead under concurrent host load.

Columns are chunk ms (zero for offline), language, arm (zero for base),
clips, reference words, word edits, correct starts, correct ends, median
first fragment ms, fragments within 200 ms, median compute ms per clip and
empty outputs. Exit 3 rejects a file that fails to shrink or a clip with
added edits, a lost correct start or end, empty output, or premature or
later first text. Run offline, then 320 and 160 ms. Stop after the
first failing mode. The 200 ms goal is reported separately.

| Mode | Language | Edits / words | Correct starts | Correct ends | First ms | Within 200 ms |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| Offline, both | PL | 45 / 112 | 13 | 12 | — | — |
| Offline, both | EN | 4 / 192 | 20 | 20 | — | — |
| 320 ms, original | PL | 43 / 112 | 14 | 9 | 1250 | 0 |
| 320 ms, INT8 predictor | PL | 46 / 112 | 13 | 8 | 1250 | 0 |
| 320 ms, both | EN | 8 / 192 | 19 | 20 | 750 | 0 |

All 42 offline transcripts matched byte for byte. All 21 English streams
matched at every packet. Three Polish streams changed and two regressed.
Neither model emitted text within 200 ms on any clip. Reject the native
export at 320 ms and skip 160 ms. The raw head was packed but untested.
