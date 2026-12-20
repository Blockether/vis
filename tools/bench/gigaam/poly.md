# Native AUTO across four more languages

Use the [lab environment](README.md) with pyarrow from the
[comparison setup](compare.md). Set P to that Python, LIB to the
[native build directory](profile.md) and MODEL to GigaAM Multilingual
v2 Q8 TSTT. Run from this directory on Apple Silicon.

```sh
R="$HOME/.cache/vis-giga-lab/poly"
mkdir -p -m 700 "$R"
revision=70bb2e84b976b7e960aa89f1c648e09c59f894dd
for lang in de_de es_419 fr_fr ru_ru; do
  url="https://huggingface.co/datasets/google/fleurs/resolve/$revision/data/$lang"
  curl -fsSL "$url/dev.tsv" -o "$R/$lang.tsv"
  curl -fsSL "$url/audio/dev.tar.gz" -o "$R/$lang.tar.gz"
done
clang -dynamiclib -Wl,-all_load "$LIB"/libtstt*.a -framework Accelerate -o "$R/lib.dylib"
"$P" -m unittest poly_test
"$P" poly.py "$R/lib.dylib" "$MODEL" "$R"
```

The runner checks eight hashes in poly.sha256. For each language take
the first eight distinct normalized prompts in archive order with audio
at most eight seconds long. Set `--limit` to change the count.
Use [Google FLEURS](https://huggingface.co/datasets/google/fleurs)
development WAVs and normalized references. No private recordings, language
hints, session history, gain changes or trimming. No training.

Call `tstt_transcribe` once per clip. Open a new stream for each context,
send 10 ms packets and flush on the last one. Use AUTO and four threads
for every decode. Compare final words after case folding and splitting
on punctuation. Count word edits and the fewest deletions among tied
alignments. Starts and ends compare the first and last words to the
reference. Lost starts and ends count correct batch words that streaming
missed on that same clip. Worse counts clips with more word edits.

Estimate onset from the first 20 ms window with RMS at least one sixth
of the clip's 95th percentile RMS. This offline estimate can pick up
noise. Report median audio time since onset for the first fragment and
the first word that stays correct. A missing event costs infinite time.
Batch text arrives at end of input. Prefixes count first fragments that
begin the first reference word. Count first fragments, matching prefixes
and stable correct words by 200 ms and stable correct words by 500 ms.
Exclude premature fragments from deadline counts. These times omit
compute, transport and display. RTF is the median ratio of time spent
in batch or feed calls to clip duration. The host ran other jobs
during the single pass.

## Q8 sample

Apple M4 Max. Model SHA-256
`461f86b253b2636f970db0e0c5ff5ca2052d1226a478848531b1c08aa830c147`.

| Mode | Edits | Deletions | Starts | Ends | Lost starts | Lost ends | Worse | First ms | Stable ms | RTF |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| batch | 18 | 1 | 30 | 30 | 0 | 0 | 0 | 5740 | 5940 | 0.206 |
| 160 | 30 | 3 | 28 | 30 | 2 | 0 | 8 | 850 | 1100 | 0.549 |
| 320 | 29 | 2 | 29 | 30 | 1 | 0 | 6 | 960 | 1080 | 0.37 |
| 640 | 26 | 0 | 31 | 30 | 0 | 0 | 7 | 1110 | 1150 | 0.288 |

| Language | Words | Batch edits | 160 ms edits | 320 ms edits | 640 ms edits |
| --- | ---: | ---: | ---: | ---: | ---: |
| German | 100 | 7 | 11 | 10 | 8 |
| Spanish | 96 | 4 | 3 | 5 | 5 |
| French | 156 | 4 | 10 | 9 | 7 |
| Russian | 88 | 3 | 6 | 5 | 6 |

Across 32 clips (214.32 seconds, 440 words), no mode returned empty
text or emitted before estimated onset. No first fragment arrived by
200 ms. Stable correct first words by 500 ms occurred only in French,
twice at 160 and 320 ms each and once at 640 ms. The 160 ms stream
lost one German and one French start. At 320 ms only the German loss
remained. No streaming context preserved batch accuracy on every clip.
This small read-speech screen cannot establish performance in conversation.
