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
