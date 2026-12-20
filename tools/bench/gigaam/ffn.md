# Selective FFN quantization

Use the lab environment and two trusted TSTT exports from the same
snapshot. Keep the experiment in a private directory. The packer copies
only the selected FFN weight matrices and scales from Q4. It preserves
all remaining tensors from Q8. Matching shapes alone cannot verify model
identity. Generate both files together.

Run from the repository root on Apple Silicon. Set LIB to the build output
directory containing the native Vis libtstt.a and kernel archives.

```sh
D="$HOME/.cache/vis-giga-lab"
P="$D/env/bin/python"
R=$(mktemp -d /tmp/ffn.XXXXXX)
TOOLS=tools/bench/gigaam
CONVERT=crates/gateway/vis-inference-c/tools/convert_gigaam.py
clang -dynamiclib -Wl,-force_load,"$LIB/libtstt.a" "$LIB"/libtstt_kernels*.a \
  -framework Accelerate -o "$R/lib.dylib"
for q in q8 q4; do
  "$P" "$CONVERT" "$D/base" "$R/$q.tstt" --quant "$q"
done
for b in both 1 2; do
  "$P" "$TOOLS/ffn.py" "$R/q8.tstt" "$R/q4.tstt" "$R/$b.tstt" --branch "$b"
  "$P" "$TOOLS/ffn_bench.py" "$R/lib.dylib" "$D/clips.jsonl" "$R/q8.tstt" "$R/$b.tstt"
done
```

The benchmark reads train and dev only. It fixes Polish conditioning by
default for comparison with the lab. Pass `--language auto` to test detection.
Use two passes with alternating order per clip, four threads and 10 ms
packets flushed on the last feed. Compare normalized words once per clip.
Verify exact piece and sample position repeatability on the second pass.
Report the median paired ratio of candidate to baseline feed time, excluding
clip zero in each pass. This includes call overhead and excludes model load.
First text is measured from the annotated onset on the audio timeline.

Default TSTT loading converts grouped Q4 weights to per-channel INT8.
Record artifact size separately from memory and compute cost. Reject
lost correct starts even if the total word edit count improves.

## Local pilot

On an M4 Max, a native C loop applied the protocol above to 21 clips
(112 reference words). The Python runner reproduces the protocol with
additional call overhead. The test split stayed sealed. Ratios compare
40 matched timings. Concurrent work caused high variance, so these
numbers cannot establish small speed differences. Each second pass
matched the first exactly in returned pieces and sample positions.

| Q4 selection | Bytes | Chunk ms | Correct starts | Edits | Changed transcripts vs Q8 | Feed ratio |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| None | 822841448 | 160 | 18 | 19 | 0 | 1 |
| Both | 623177832 | 160 | 18 | 28 | 11 | 1.048 |
| None | 822841448 | 320 | 21 | 25 | 0 | 1 |
| Both | 623177832 | 320 | 20 | 21 | 8 | 1.105 |
| First | 723009640 | 320 | 20 | 24 | 7 | 1.064 |
| Second | 723009640 | 320 | 21 | 22 | 8 | 1.013 |
| Second | 723009640 | 160 | 19 | 20 | 6 | 1.043 |

Both branches at 160 dropped an entire clip and lost a previously correct
start. The first branch alone failed the 320 start check and was dropped
before testing 160. Quantizing only the second branch saved 12.1% and
preserved all correct starts. At 320 it reduced edits on three clips
with no increase on any clip. At 160 two clips gained edits and one
improved. Median first text stayed at 990 ms for 320 and 930 ms for 160
with the second branch. Keep Q8 until fresh evaluations demonstrate parity.

A follow-up at 320 ms with automatic language selection rejected the
second branch too. On the same 21 Polish cuts edits rose from 43 to 46.
One previously correct start was lost despite an unchanged total of 14.
English edits held at 8/192. On ten [mixed pairs](compare.md) edits fell
from 64 to 56 but clips containing Cyrillic rose from two to three.
