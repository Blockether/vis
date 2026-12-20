# GigaAM word confidence

The benchmark scores one set of token emissions four ways. It measures
how well low scores identify transcription errors and how closely high
scores track word accuracy. It does not fit a calibration function.

## Reproduce the run

Use an Apple Silicon Mac with the pinned Vis speech models, Python 3.12,
uv, Cargo and FFmpeg. Run these commands at the workspace root. Store the
audio, cache and per-word alignments outside the checkout.

1. Build the native library and set up the benchmark environment.

```sh
umask 077
D="$HOME/.cache/vis-giga-lab/confidence"
mkdir -p "$D"
uv venv --python 3.12 "$D/env"
P="$D/env/bin/python"
uv pip install --python "$P" numpy==2.5.5 soundfile==0.14.0
MODEL="$HOME/Library/Caches/vis-transcribe/models/gigaam-multilingual-v2-q8/gigaam-multilingual-v2.q8.tstt"
cargo build --locked --release -p vis-inference --bin vis-transcribe --message-format=json > "$D/build.jsonl"
LIB=$("$P" -c 'import json,sys; print(next(r["out_dir"] for r in map(json.loads,sys.stdin) if r["reason"]=="build-script-executed" and "vis-inference-c#" in r["package_id"]))' < "$D/build.jsonl")
clang -dynamiclib -Wl,-all_load "$LIB"/libtstt*.a -framework Accelerate -o "$D/lib.dylib"
CLI="$PWD/target/release/vis-transcribe"
cd tools/bench/gigaam
```

2. Download the [FLEURS test sets](https://huggingface.co/datasets/google/fleurs/tree/70bb2e84b976b7e960aa89f1c648e09c59f894dd/data)
and [LibriSpeech test sets](https://www.openslr.org/12/).

```sh
rev=70bb2e84b976b7e960aa89f1c648e09c59f894dd
for lang in pl_pl en_us; do
  url="https://huggingface.co/datasets/google/fleurs/resolve/$rev/data/$lang"
  curl -fsSL "$url/test.tsv" -o "$D/$lang.test.tsv"
  curl -fsSL "$url/audio/test.tar.gz" -o "$D/$lang.test.tar.gz"
done
for split in test-clean test-other; do
  curl -fsSL "https://www.openslr.org/resources/12/$split.tar.gz" -o "$D/$split.tar.gz"
done
```

3. Run the tests and decode the audio. The reader checks SHA-256 digests
before it opens the model and each archive. The scorer can reuse the four
JSONL files without loading the model again.

```sh
"$P" -m unittest confidence_test
"$P" confidence_audio.py "$D" "$D/lib.dylib" "$MODEL" pl_pl en_us
"$P" confidence_audio.py "$D" "$D/lib.dylib" "$MODEL" test-clean test-other --threads 1
"$P" confidence.py "$D" > "$D/summary.json"
"$P" confidence_timing.py "$D" "$D/lib.dylib" "$MODEL" > "$D/timing.json"
```

4. For the separate Polish checks, download the public sample from
[PELCRA DiaBiz](https://www.pelcra.pl/doku.php?id=diabiz) as
`$D/diabiz-sample.tar.gz` and run the diagnostic script.

```sh
(cd "$D" && shasum -a 256 -c "$OLDPWD/confidence.sha256")
for track in agnt clnt; do
  tar -xOf "$D/diabiz-sample.tar.gz" "diabiz-sample/cbiz_tc_6642/cbiz_tc_6642.$track.wav" |
    ffmpeg -loglevel error -i - -ar 16000 -ac 1 -c:a pcm_f32le "$D/$track.wav"
done
for method in geometric arithmetic; do
  "$CLI" transcribe --models-dir "$(dirname "$(dirname "$MODEL")")" --language pl \
    --mode verbatim --confidence-method "$method" --input "$D/agnt.wav" --input "$D/clnt.wav" \
    > "$D/dialog-$method.jsonl"
done
"$P" confidence_diagnostics.py "$D" "$D/lib.dylib" "$MODEL" > "$D/diagnostics.json"
```

## Measurement

- Take the 500 lowest SHA-256 hashes of WAV filenames for each FLEURS
  language among clips up to 20 seconds long. Use the original reference
  text. Select 250 utterances by the same rule on utterance IDs in each
  LibriSpeech test set. Preserve repeated prompts and words.
- Run the native GigaAM Multilingual v2 Q8 full-context decoder once per
  recording with the known language. This isolates the decoder. The CLI
  also detects speech, splits recordings, repairs boundaries and retries
  some windows. Its scores may differ.
- Case-fold whitespace words and retain letters and digits. Ignore tags
  and punctuation. Count each emission once per word when it contributes
  at least one letter or digit. The two means follow Vis. Minimum and
  product are experimental. Round scores to float32 before ranking.
- Align by word edit distance. Resolve ties by fewer deletions, then
  prefer a diagonal step. In `words.jsonl`, C means correct, S substitution,
  I insertion and D deletion. Score order is geometric, arithmetic,
  minimum, product. WER includes deletions. Only substitutions and insertions
  can be flagged with a word score. A different spelling of a number can
  count as an error. The `no_digits` result excludes whole recordings with
  digits on either side.
- AP is the stepwise area under the precision-recall curve for errors.
  Rank low confidence first and pool tied scores. Review the lowest 1%,
  5% or 10% of emitted words, rounded up. Report the fraction of scored
  errors found, with random tie breaking in expectation at the cutoff.
- Brier score averages squared error against word correctness. ECE averages
  the absolute confidence gap in ten equal-width bins, weighted by bin
  size. The `near_90` group covers scores in [0.875, 0.925).
- The 95% intervals compare AP against geometric with 1,000 paired
  bootstrap draws per corpus, seed 42. Resample FLEURS prompt IDs or
  LibriSpeech speakers as groups. FLEURS speaker IDs are unavailable.
  The pooled summary weights each emitted word equally.

## Results on Apple M2

Vis `496060dea0`. The two FLEURS sets used four decoder threads. The
two LibriSpeech sets used one. All four scores use the same emissions
for a given word. Group counts refer to prompts or speakers within a set.

| Test set | Clips | Groups | Emitted words | Substitutions | Insertions | Deletions | WER |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| FLEURS PL | 500 | 290 | 9203 | 341 | 27 | 50 | 4.53% |
| FLEURS EN | 500 | 327 | 10841 | 440 | 73 | 101 | 5.65% |
| LibriSpeech clean | 250 | 40 | 5258 | 127 | 7 | 30 | 3.11% |
| LibriSpeech other | 250 | 32 | 4465 | 168 | 10 | 44 | 4.93% |
| Pooled | 1500 | 689 | 29767 | 1076 | 117 | 225 | 4.75% |
| Without digits | 1234 | 550 | 23917 | 698 | 73 | 148 | 3.83% |

Higher AP and recall are better. Lower Brier and ECE are better.
R1, R5 and R10 give error recall at each review budget.

| Test set | Method | AP | Brier | ECE | R1 | R5 | R10 |
| --- | --- | ---: | ---: | ---: | ---: | ---: | ---: |
| FLEURS PL | geometric | 0.2034 | 0.0364 | 1.92% | 8.4% | 32.1% | 48.4% |
| FLEURS PL | arithmetic | 0.2017 | 0.0357 | 1.46% | 8.2% | 32.9% | 50.3% |
| FLEURS PL | minimum | 0.1782 | 0.0576 | 8.62% | 8.2% | 26.9% | 40.5% |
| FLEURS PL | product | 0.2551 | 0.0699 | 10.97% | 13.0% | 31.8% | 48.1% |
| FLEURS EN | geometric | 0.1722 | 0.0475 | 3.92% | 7.2% | 24.0% | 39.0% |
| FLEURS EN | arithmetic | 0.1675 | 0.0465 | 3.39% | 6.2% | 23.6% | 39.6% |
| FLEURS EN | minimum | 0.1941 | 0.0646 | 8.86% | 7.4% | 26.7% | 39.0% |
| FLEURS EN | product | 0.2895 | 0.0742 | 10.89% | 12.5% | 35.1% | 45.0% |
| LibriSpeech clean | geometric | 0.0941 | 0.0341 | 5.08% | 6.7% | 23.1% | 40.3% |
| LibriSpeech clean | arithmetic | 0.0908 | 0.0331 | 4.68% | 6.0% | 20.9% | 38.8% |
| LibriSpeech clean | minimum | 0.1231 | 0.0512 | 9.54% | 9.7% | 28.4% | 43.3% |
| LibriSpeech clean | product | 0.1568 | 0.0626 | 11.29% | 11.2% | 28.4% | 44.8% |
| LibriSpeech other | geometric | 0.1954 | 0.0426 | 4.79% | 11.2% | 25.3% | 46.6% |
| LibriSpeech other | arithmetic | 0.1881 | 0.0416 | 4.35% | 9.0% | 27.0% | 46.6% |
| LibriSpeech other | minimum | 0.2217 | 0.0592 | 9.42% | 9.0% | 28.7% | 45.5% |
| LibriSpeech other | product | 0.2885 | 0.0700 | 11.52% | 12.9% | 34.3% | 51.7% |
| Pooled | geometric | 0.1632 | 0.0409 | 3.47% | 7.7% | 26.3% | 42.5% |
| Pooled | arithmetic | 0.1589 | 0.0401 | 3.02% | 7.1% | 25.6% | 42.5% |
| Pooled | minimum | 0.1813 | 0.0593 | 8.90% | 7.8% | 27.7% | 40.7% |
| Pooled | product | 0.2587 | 0.0702 | 11.02% | 13.2% | 34.1% | 47.1% |
| Without digits | geometric | 0.1314 | 0.0361 | 4.02% | 7.4% | 26.7% | 42.4% |
| Without digits | arithmetic | 0.1251 | 0.0352 | 3.58% | 6.2% | 26.5% | 42.2% |
| Without digits | minimum | 0.1734 | 0.0547 | 9.37% | 9.5% | 30.4% | 44.7% |
| Without digits | product | 0.2636 | 0.0656 | 11.41% | 15.7% | 38.3% | 52.4% |

Paired 95% intervals for differences in AP relative to geometric
follow. Values above zero favor the method in the column.

| Test set | Arithmetic | Minimum | Product |
| --- | ---: | ---: | ---: |
| FLEURS PL | -0.00677 to +0.00230 | -0.05384 to -0.00094 | +0.00914 to +0.08766 |
| FLEURS EN | -0.00874 to -0.00118 | +0.00192 to +0.04202 | +0.08522 to +0.15199 |
| LibriSpeech clean | -0.00939 to +0.00055 | +0.00318 to +0.05858 | +0.02149 to +0.10547 |
| LibriSpeech other | -0.01804 to -0.00004 | -0.01027 to +0.07178 | +0.05013 to +0.13943 |

Across 29,767 emitted words, 1,193 were wrong and 225 more were missing.
Reviewing 5% of the emitted words found 314 errors with the geometric mean,
306 with arithmetic, 331 with the minimum and 407 with the product.
The product ranked errors best by AP in every set, even after excluding
clips with digits in the pooled comparison. It also had the largest
calibration gap. Multiplying scores reduces the result with each
additional token below one.

In Polish FLEURS the same 461-word budget found 118 errors with geometric
and 121 with arithmetic. The AP interval for their difference crosses zero.
The product found 117 errors at 5% but 48 at 1%, compared with 31 for
geometric at 1%. Choose a ranking according to how much a reviewer
can check. The results do not justify changing the default for dialogue.

In the pooled geometric band near 0.90, the mean was 0.901 and 95.0% of
2,442 words were correct. In the single telephone dialogue, 84.6% of
65 words in that band were correct. These scores cannot give a reliable
probability of correctness across both settings.

## Polish stress checks

The dialogue and noise checks use different audio paths. Keep them out
of the pooled score.

- Use the public [DiaBiz sample](https://www.pelcra.pl/doku.php?id=diabiz)
  `cbiz_tc_6642` from PELCRA. It has separate telephone tracks for the
  agent and customer. Convert 8 kHz to 16 kHz and run both production
  means through `vis-transcribe` with `--language pl --mode verbatim`.
  Verify identical words, input indices and times. Exclude the first
  15 seconds of system prompts, which have no manual transcript.
  Align each full track with the manual word list in `fa_tokens`.
  The automatic reference times cut off short replies in this recording.
- Add white Gaussian noise at 10 dB signal-to-noise ratio to the 50
  lowest-hash Polish FLEURS clips. Use whole-clip power, seed 42 and
  common gain to prevent clipping. Compare with the same clean clips.

| Input | Scored words | Substitutions and insertions | Deletions | Geometric AP | Geometric recall at 5% |
| --- | ---: | ---: | ---: | ---: | ---: |
| DiaBiz conversation | 650 | 94 | 112 | 0.334 | 14.9% |
| FLEURS clean | 885 | 32 | 2 | 0.194 | 31.3% |
| FLEURS noisy | 885 | 57 | 4 | 0.371 | 33.3% |

The conversation has seven reference turns of up to three words. The
alignment matched every reference word in one of them. Of 26 adjacent
repeated word pairs within turns, none matched both words. This tests
exact spelling and order. The alignment alone cannot tell whether the
decoder dropped a word or transcribed it differently.

The CLI returned 36 words containing Cyrillic letters. Twelve scored at
least 0.90 under each mean. A low-confidence filter misses those errors.
A single call cannot establish error rates for other conversations.

Noise increased WER from 3.84% to 6.88%. The higher AP on noisy speech
does not show an accuracy gain. AP also depends on the share of errors.

## Timing

Use one thread and CPU time to limit interference from concurrent builds.
Warm up on the first Polish FLEURS clip in archive order. For the next
20 clips, alternate whether the decoder runs first with or without the
token callback. Both passes must return identical text.

On the M2, collecting scores via the Python callback added a median 1.34%
to CPU time. The middle half of paired differences ran from -3.72% to
+4.45%. The variation exceeds the median. This includes copying the
token output into Python and does not isolate a production CLI slowdown.

For cached token groups, the median of 11 passes took 404 ns per word
for geometric, 182 ns for arithmetic, 112 ns for minimum and 96 ns for
product. These numbers measure the Python reductions alone.
