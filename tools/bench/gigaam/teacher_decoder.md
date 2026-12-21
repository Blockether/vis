# Sequence distillation from Parakeet TDT

Does changing the training targets alone improve a small causal readout?
Keep the GigaAM Q8 encoder frozen. Compare two CTC heads trained on
the same public audio. One uses FLEURS references. The other learns
the greedy transcript of an offline Parakeet TDT v3 INT8 teacher.
Neither sees teacher logits or timestamp supervision. Do not copy
predictor weights between architectures.

Use the [scale environment](scale.md), the existing 128-per-language
native feature cache and sherpa-onnx. Only the public train-* rows are
read. Run in this directory with a fresh output folder.

```sh
"$P" -m unittest teacher_decoder_test
"$P" teacher_decoder.py "$D" "$D/scale01" "$D/teacher-decoder" "$PARAKEET"
```

Verify the FLEURS tar and label checksums and require exact language and
normalized reference equality with the cache at each selected index.
Use the first 16 distinct utterances per language with nonempty,
CTC-alignable teacher labels. Score the next four per language against
human references. This diagnostic split is local to this pilot. It
does not establish speaker independence. Do not compare against older
heads trained on these same diagnostic utterances.

Use the same CTC optimizer, seed, batch size and 15 epochs for each arm.
Derive each alphabet from its own training labels. Reload the head-only
TSTT files with the lab reader. Replay 320 ms native chunk times and
score both heads alongside the original AUTO RNN-T. Estimate onset from
the first four 10 ms frames with at least three above the energy threshold.
First emission uses the audio clock and excludes compute. The offline
teacher receives complete utterances and has no comparable live delay.
Exit 3 rejects any per-clip regression under the scale checks.

## Local pilot

Three English clips had no threshold crossing. Use sample zero for
these, so the English delay includes unmeasured leading silence.
The diagnostic run resumed from saved training labels after fixing
this case. All eight diagnostic clips were rescored. The teacher and
reference heads each used 148,238 bytes. Neither is standalone ASR.

| Language | Arm | Word edits | First correct / 4 | Last correct / 4 | First ms |
| --- | --- | ---: | ---: | ---: | ---: |
| PL | GigaAM | 6/101 | 3 | 3 | 1010 |
| PL | Reference CTC | 75/101 | 0 | 1 | 770 |
| PL | Parakeet CTC student | 84/101 | 0 | 1 | 770 |
| EN | GigaAM | 4/77 | 4 | 3 | 1770 |
| EN | Reference CTC | 64/77 | 0 | 0 | 1610 |
| EN | Parakeet CTC student | 66/77 | 0 | 0 | 1610 |

The offline teacher itself made 13 PL and one EN word edit.
Neither student reached a stable correct first word on half the clips.
No arm emitted by 200 ms on the measured clock. Reject the transfer.
The teacher had access to future audio, and a tiny causal head trained
on its transcripts alone did not reproduce its accuracy.
