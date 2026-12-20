# GigaAM stream profile

On Apple Silicon, use Python 3.12 and the private WAV manifest described
in [the lab setup](README.md). From the repository root build the native
archive first. Use the matching output directory if there are several.

```sh
cargo build -p vis-inference-c
find target/debug/build -name libtstt.a
python3 tools/bench/gigaam/profile_encoder.py "$LIB_DIR" "$MODEL"
```

Set `LIB_DIR` to the directory containing the archive and its kernel
libraries and `MODEL` to the local GigaAM .tstt file. The default probe
uses four threads and Polish conditioning for comparability with the pilot.
Set `--language auto` to measure automatic conditioning.

The probe compiles plain and instrumented copies of model.c in a temporary
directory. Each build warms up on the first clip. It replays train and dev
only, using 10 ms packets, with a final flush on each last packet. Timed
runs repeat twice by default. Every emitted byte and packet boundary must
match the plain build. No transcript or PCM is written to the report.

Each JSON line gives chunk wall times and shares of total chunk time.
Stage percentages include all layers. Layer percentages use zero-based
indices and exclude shared work. Stack covers projections and transitions.
Frontend begins after mel extraction. Decode includes the predictor and
joint. Percentiles include short final chunks. This is a burst profile.
It excludes capture, mel extraction, stream setup, gateway work and paint.
Clock reads add some overhead. Repeat under low load before estimating
absolute speedups.

## Q8 pilot

M4 Max, 21 clips, two passes, four threads and Polish conditioning.
Both contexts matched the uninstrumented build byte for byte at every
feed. Other builds and benchmarks ran concurrently. These shares include
scheduling delays and are useful for choosing where to profile next.

| Chunk ms | Chunks | FFN % | Attention % | Convolution % | Decode % | Single layer range % |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| 160 | 810 | 43.11 | 29.87 | 16.05 | 1.49 | 2.95–4.80 |
| 320 | 416 | 43.57 | 27.97 | 16.64 | 2.15 | 2.37–5.13 |

The two feed-forward branches together took the largest share. Compare
small-row INT8 kernels across all 25 layers before changing a single block.
The low decoder compute share does not measure how much audio the model
needs before emitting a token.

## INT8 experiment

Apple M4 Max, four threads, native Q8, 21 training and development cuts.
Compile the baseline and candidate SDOT functions with the same clang
flags (-O3, armv8.2-a+dotprod). Link both into one probe, switch between
them before opening each stream and reverse order across clips and passes.
Feed 10 ms packets, flush on the last packet and compare bytes at each
sample position. Exclude the first clip per pass from timing. The metric
is the median of 40 paired candidate/baseline feed-time ratios per context.

| Change | 160 ms | 320 ms |
| --- | ---: | ---: |
| I8MM including weight packing, both arms built for armv8.6-a+i8mm | 1.121 | 1.110 |
| Prefetch only for K above 2048 | 0.999 | 0.970 |
| Prefetch only in small tiles | 0.915 | 0.970 |
| Prefetch four cache lines ahead, repeat | 0.935 | 0.970 |
| Final Apple SDOT build with both tile paths | 0.903 | 0.932 |

The full variant won 32/40 pairs at 160 and 25/40 at 320 in the final
run. Approximate 95% clip bootstrap intervals for the reduction were
7.0 to 12.5% and −2.3 to 8.7%. Resample clips with both passes together.
Concurrent workloads varied. The 320 ms gain is uncertain. Discard the
initial prefetch trial with an interrupted clip. Do not equate faster
feed calls with earlier emissions. The optimized kernel matched all
729 text events and sample positions across 94 additional prompt and
audio combinations in the [language comparison](compare.md).

## Stream workspace and masking

The frontend finishes before attention. Store key and value history
scratch in the frontend column and projection buffers, reserving the
larger size for each. After attention returns, convolution reuses the
query/key and value/gate buffers. No cache that survives a chunk shares
this storage. The valid attention interval starts at
`max(0, history + query - 32 / downsampling)` and ends just before
`history + valid_rows`. Skip masked keys in both attention and the
convolution mean. Preserve the order of every valid sum.

Native Q8 on M4 Max. Bytes count requested float storage in
`giga_salloc` per stream. They exclude mapped weights, allocator overhead,
the model state and dynamic audio buffers. They are not process RSS.

| Chunk ms | Before bytes | After bytes | Saved KiB | Text events |
| --- | ---: | ---: | ---: | ---: |
| 160 | 9,556,272 | 9,259,824 | 289.5 | 708 |
| 320 | 10,449,776 | 9,937,776 | 500 | 430 |
| 640 | 12,236,784 | 11,499,504 | 720 | 247 |

Replay each of the 52 [comparison inputs](compare.md) once per model
and context with automatic language, four threads and 10 ms packets.
All 1,385 emitted pieces and sample positions matched. Median paired
candidate/baseline feed ratios excluding the first clip were 1.002,
0.977 and 0.991 respectively. Single passes under concurrent host load
support no speed claim.

A separate check rotated all three contexts and 113/160/770/2200 sample
packets across 21 original Vis files from the same groups and two
English recordings from the local dictation archive. The 98 seconds
of audio produced 204 identical events. Fingerprints of valid encoder
rows before language fusion matched on all 23 inputs.

Run the reference mask test from the repository root with LIB_DIR set
as above. It covers both downsampling factors, every valid tail length
and history size and all three supported chunks.

```sh
SRC=crates/gateway/vis-inference-c/c/src
OUT=$(mktemp -d)
clang -O2 -fsanitize=address,undefined -fno-sanitize-recover=all \
  -DTSTT_COHERE -DTSTT_GIGAAM -DTSTT_SUPERTONIC -DTSTT_NO_SERVE \
  -DTSTT_DISPATCH_ARM64 -I"$SRC" -I"$SRC/../d3-headers" \
  tools/bench/gigaam/attention_test.c "$LIB_DIR"/libtstt*.a \
  -framework Accelerate -o "$OUT/attention"
"$OUT/attention"
```
