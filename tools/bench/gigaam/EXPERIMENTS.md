# Vis speech experiments

Keep the native C engine and the TSTT container for ASR and TTS.
Use external runtimes only as measurement controls. A candidate must round
trip via the Vis converter, loader and streaming API. Keep one upload and
one gateway finalization. No language-specific repair rules.

## What we measured

Vis inference history through `66b4029cd`, M4 Max, four threads. We ran
the installed GigaAM Q8 and a fresh export from the lab revision using
`convert_gigaam.py --quant q4`. Both files loaded as TSTT. Q4 keeps
the heads and frontend at higher precision. Actual sizes were 822,841,448
and 485,051,496 bytes. The two feed-forward branches across all layers take
456,081,408 and 256,417,792 bytes respectively, including scales and biases.
Removing the raw head would save only about 13 MB and break raw mode.

The native probe used the 21 train and dev WAVs, unshifted, with fixed
Polish conditioning to match the lab. Test stayed sealed. Start a fresh
stream per clip, feed 160 samples at a time, flush on the last feed and
concatenate returned pieces. Compare normalized words with rough labels.
No gateway postprocessing. Run each clip twice, swapping model order
between adjacent clips and between passes. Exclude clip zero from timing
on both passes. Count quality once per clip. Text repeated exactly after
normalization. First fragment time uses the audio clock minus labeled onset.
Compute is median summed wall time inside feed calls per clip, including
flush, with no pacing. These are separate clocks.

| Model | Chunk ms | First fragment p50 ms | Correct starts / 21 | Edits / 112 words | Compute ms |
| --- | ---: | ---: | ---: | ---: | ---: |
| Q8 | 160 | 930 | 18 | 19 | 232.8 |
| Q4 | 160 | 950 | 17 | 30 | 233.7 |
| Q8 | 320 | 990 | 21 | 25 | 167.7 |
| Q4 | 320 | 990 | 19 | 23 | 189.2 |

Q4 changed 11 transcripts at 160 and 9 at 320. At 320 aggregate edits
fell while two correct starts disappeared. Reject this export for live use.
An initial run grouped by precision exaggerated timing differences under
load. Use paired interleaving. The FP32 pilot used a different subset,
padding and decoder. Vis applies preview bias at 320 only. Do not attribute
the gap between those runs to quantization.

## Upstream audit

[Vis base and upstream main](https://github.com/spelabs-ai/tstt/commit/e4b3532156410f89113f1e747192b065ac9b84c3)
matched at review. No newer main commits. The Vis GigaAM and Supertonic
modules are local additions. Review shared kernels and scheduling separately.
Recheck open PR heads before porting.

- [PR 9](https://github.com/spelabs-ai/tstt/pull/9) at
  `f8ef5d85e8a3fce18c4a8d6e6f8390c09d2e316f` replaces 20,000 polls with
  a 150 microsecond budget. Tested in scratch builds with the same archive
  and a rebuilt threads object for each arm. The patch needed an include
  context adjustment for Vis Windows support. Preserve portable timing.
  Four passes in old/new/new/old order on Q8. Median paired feed cost fell
  8.0% at 160 and 13.5% at 320 across 40 pairs each. Every emitted piece
  and sample position matched. These are burst results. Test idle CPU,
  battery, simultaneous TTS and tail latency before adoption.
- [PR 10](https://github.com/spelabs-ai/tstt/pull/10) at
  `74da1ebfef03c0d9e2508dd6cfe08924edf9339f` adds Apple SME INT8.
  The host reports SME and SME_I8I32. The patch requires M > 16 plus
  shape and CPU checks. Short encoder sequences often have only 4 or 8
  rows. Count eligible GEMMs before porting. Prioritize full-context
  finalization and Supertonic. Require identical integer accumulators,
  output parity and fallback on machines without SME.
- [PR 11](https://github.com/spelabs-ai/tstt/pull/11) targets x86 F16C
  and row sums. Measure on x86. [PR 8](https://github.com/spelabs-ai/tstt/pull/8)
  suggests timestamp instrumentation. Verify head support before reuse.
  [PR 12](https://github.com/spelabs-ai/tstt/pull/12) targets Cohere.
  Test quiet boundaries separately with repeated words across pauses.

## Experiments in order

Run one change at a time against the same Q8 baseline. Combine winners only
after measuring their individual effects. Keep cold load, warm inference,
audio evidence and rendered latency separate.

| ID | Hypothesis and paired test | Decision metric |
| --- | --- | --- |
| A1 | Trace source sample indices through capture, resampling, WebSocket, encoder, decoder and paint. Replay identical 44.1/48 kHz audio in Chromium and WebKit. Include permission delay, immediate speech and stop during a partial frame. | Zero lost or duplicated samples after accounting for resampling. Red mic only after capture is armed. Compare hashes at each boundary. |
| A2 | Compare packets of 10/20/40/80 ms independent of encoder context. Include fragmented and coalesced feeds. Test cold load vs prewarm. | Same PCM, pieces and flush. Measure queue p95, CPU, wakeups and mic-to-paint. |
| A3 | Compare native 160/320/640, 160 then 320 with carried state, and fixed 320 with preview bias disabled. Run automatic language and fixed conditioning separately. | First divergent frame, blank margin, wrong script, lost starts and revisions. No reset or second upload. |
| A4 | Compare raw and E2E on shared encoder frames. Try two competing first-token paths, then greedy. Sweep generic blank penalties on dev only. | Correct stable first word by 500 ms, early false text on silence, doubled words and decoder cost. |
| A5 | Compare incremental display of uncertain pieces against waiting for word boundaries. Preserve committed text and highlight only the changing suffix. | Correct visible prefix, changed characters per second, time to stable word and final parity. |
| B1 | Reproduce FP32 and native Q8 on identical cuts. Compare layer outputs and logits with matched masks, conditioning and bias. Validate prefix equivalence at every chunk and flush. | Locate first token flip before training. Check recurrent state over 30 s, 5 min and 30 min. |
| B2 | Profile frontend, encoder by layer, predictor, joint, allocations and copies. Compare 1/2/4/8 threads, timed spin and current pool under concurrent TTS. | p50/p95/p99 per chunk, CPU seconds, energy and missed audio deadlines. |
| B3 | Profile small-row Q8 kernels. Try packed activations reused across projections, fused bias and fewer barriers. Compare Q4 unpack cost per layer. | Cycle and memory counters, bit parity for exact changes, RSS and real-time factor. |
| B4 | Quantize FFN only, then each stage separately. Restore sensitive projections to Q8. Compare calibrated channel scales and quantization-aware training. | Bytes, load time, encoder time and first-token flips per MB saved. |
| B5 | Remove 5/10/20% aligned FFN channels using activation salience. Slice corresponding output columns and retrain. Separately ablate whole blocks. | Validate loader dimensions first. Count actual serialized bytes and dense kernel time. Stop at first quality loss. |
| C1 | Check loss and gradients against k2. Sweep FastEmit 0.01/0.05/0.1/0.2 and delay 0.002/0.005/0.01/0.02 separately. Control for steps, seed and optimizer. | Track blank posterior, emission frame and wrong early pieces. Reject wins from premature guesses. |
| C2 | Compare 1/5/10 epochs and last 1/2/4 blocks. Randomize supported contexts and leading offsets, then try TrimTail during training only. | Validate every epoch on unseen sessions, long clips, trailing words and speech after silence. |
| C3 | Distill a shallower or narrower student using aligned encoder features and teacher distributions plus transcript loss. Compare streaming and full-context teachers. | Student must run through TSTT. Check teacher delay transfer, long-form WER and Q8 export parity. |
| C4 | Train a tiny causal CTC preview head on an intermediate block. Defer expensive layers only when confidence permits. | Count incorrect commitments, extra CPU, fallback latency and total artifact growth. |
| D1 | Test a separate command head on frozen features against phrase matching. Include quoted commands, negations, interruptions and ordinary dictation. | Shadow mode only. False triggers/hour, misses, latency after phrase end and extra CPU. |
| D2 | Evaluate optional prosody labels separately with consent and self-reported references. Compare a pitch/energy baseline and a learned head. | Calibration, abstentions, speaker and noise generalization. Never infer intent or trigger actions from tone. |
| D3 | Replay Supertonic Q8 and FP32 with fixed voice, text, seed and steps. Benchmark scheduler and SME separately. | Time to first audio, real-time factor, clipping, underruns, blind listening and ASR contention. |

## Paced check and release gates

For PR 9 we also paced 10 ms packets to monotonic deadlines with the first
five clips, two passes per build, 320 ms context, old/new/new/old. Across
both passes process user + system CPU rose from 7.38 to 9.43 seconds.
Median summed feed time per clip rose from 214 to 330 ms. All pieces and
sample positions matched. Host load varied substantially. Keep the current
pool until randomized, repeated real-time trials show a benefit.

Collect 500–2,000 reviewed training clips and a fresh evaluation set from
separate sessions. Include long Polish dictation, names, code switching,
natural repetitions, silence, background speech and clipped boundaries.
Annotate onset and first-word end separately. A long word may still be in
progress at 500 ms. Report correct prefixes and complete words separately.
Never count a wrong or absent word as a fast success.

Use offsets 0/40/80/120/160/240/319 ms and at least three training seeds.
Bootstrap paired differences by session. Report 95% intervals, misses,
insertions, deletions, substitutions and real-time factor (compute seconds
divided by audio seconds). Require p50 correct stable onset-to-paint within
500 ms and no p95 regression. Report delay from word end as well.
Reject lost starts, repeated-word deletions, new wrong-script errors and
higher final WER. Treat uncertain effects as inconclusive. A size-only
candidate must also preserve speed and quality. Freeze the winner before
testing fresh sessions once. No production change from these probes.

## Sources and controls

- [GigaAM](https://huggingface.co/ai-sage/GigaAM-Multilingual-v2)
  reports Polish WER 3.40 full and 5.25 at 640 ms. Remeasure shorter
  contexts locally. [audio.cpp](https://github.com/0xShug0/audio.cpp/blob/main/docs/models/gigaam_asr.md)
  is an independent implementation for parity checks.
- [Nemotron streaming](https://huggingface.co/nvidia/nemotron-3.5-asr-streaming-0.6b)
  offers an 80 ms chunk control with Polish coverage. Compare
  [Parakeet](https://huggingface.co/nvidia/parakeet-tdt-0.6b-v3)
  separately on final quality. Chunk length alone cannot establish latency.
- [ONNX INT8](https://huggingface.co/AigizK/GigaAM-Multilingual-v2-ONNX-INT8)
  motivates encoder-only quantization. Its offline Bashkir validation
  does not establish Polish streaming quality.
- [k2 loss](https://github.com/k2-fsa/k2/blob/master/k2/python/k2/rnnt_loss.py),
  [icefall](https://github.com/k2-fsa/icefall/blob/master/egs/gigaspeech/ASR/zipformer/train.py),
  [FastEmit](https://arxiv.org/abs/2010.11148),
  [delay penalty](https://arxiv.org/abs/2211.00490),
  [TrimTail](https://arxiv.org/abs/2211.00522) and
  [module pruning](https://www.isca-archive.org/interspeech_2023/jiang23d_interspeech.html)
  supply training controls. Pruning the loss lattice saves training memory
  without removing model weights.
- Public X coverage is incomplete. [Splash](https://x.com/jianchen1799/status/2134459684191097062)
  and [KV reuse](https://x.com/PIC_jpn/status/2134114222334456041)
  concern downstream language models. [Transport](https://x.com/can1357/status/2133988389640614338)
  motivates packet accounting. None establishes a GigaAM speedup.
  [Superwhisper](https://x.com/superwhisper/status/2133678820855062963)
  and [S2-Bonk](https://huggingface.co/superwhisper/s2-bonk) illustrate
  a shared encoder with a sound-event head. Commands need their own labels.
