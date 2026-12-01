# Third-party models

Vis uses third-party models for speech and decisions. This table lists
their licenses, authors and download sources.

This file is generated from `resources/vis-models/manifest.edn` and
`resources/vis-models/decisions.json`. Edit the manifests, then run
`vis-agent speech models licenses --markdown > THIRD_PARTY_MODELS.md`. Tests check that the document matches the manifest.

| Model | License | Commercial use | Source | Installation |
| --- | --- | --- | --- | --- |
| `parakeet-tdt-0.6b-v3-int8` | CC-BY-4.0 | yes | the Vis assets release | automatically |
| `pocket-tts-int8` | CC-BY-4.0 | yes | the Vis assets release | automatically |
| `pocket-voice-clips` | CC-BY-4.0 AND CC0-1.0 | yes | the Vis assets release | automatically |
| `pocket-voice-samples` | CC-BY-4.0 | yes | the Vis assets release | automatically |
| `vibevoice-realtime-0.5b-int8` | MIT AND Apache-2.0 | yes | the Vis assets release | automatically |
| `qwen3-tts-12hz-1.7b-customvoice-int4` | Apache-2.0 | yes | the Vis assets release | automatically |
| `qwen3-tts-12hz-1.7b-base-int4` | Apache-2.0 | yes | the Vis assets release | automatically |
| `qwen3-tts-12hz-1.7b-base-vis-export` | Apache-2.0 | yes | the Vis assets release | automatically |
| `vibevoice-voice-samples` | MIT | yes | the Vis assets release | automatically |
| `vibevoice-asr-streaming-1.5b-int8` | MIT | yes | the Vis assets release | automatically |
| `piper-en_US-kristin-medium` | LicenseRef-public-domain | yes | its publisher | automatically |
| `piper-en_GB-cori-high` | LicenseRef-public-domain | yes | its publisher | automatically |
| `piper-en_US-john-medium` | LicenseRef-public-domain | yes | its publisher | automatically |
| `piper-en_US-ljspeech-high` | LicenseRef-public-domain | yes | its publisher | automatically |
| `piper-en_US-ryan-high` | CC-BY-NC-SA-4.0 | no | its publisher | only when asked for by name |
| `voice-samples` | LicenseRef-public-domain | yes | the Vis assets release | automatically |
| `laya-typed-decisions` | Apache-2.0 | yes | the Vis assets release | only when asked for by name |
| `gliner2.5-base` | Apache-2.0 | yes | the Vis assets release | only when asked for by name |
| `gliner2.5-small` | Apache-2.0 | yes | the Vis assets release | only when asked for by name |
| `gliner2.5-multi` | Apache-2.0 | yes | the Vis assets release | only when asked for by name |
| `gliner2.5-decide` | Apache-2.0 | yes | the Vis assets release | only when asked for by name |
| `gliner2.5-decide-1b` | Apache-2.0 | yes | the Vis assets release | only when asked for by name |
| `gliner2.5-multi-decide` | Apache-2.0 | yes | the Vis assets release | only when asked for by name |
| `decision2.0-eos-0.8b` | Apache-2.0 | yes | the Vis assets release | only when asked for by name |
| `decision2.0-kai-0.6b` | Apache-2.0 | yes | the Vis assets release | only when asked for by name |
| `d3-edge` | Apache-2.0 | yes | the Vis assets release | only when asked for by name |
| `d3-lite` | Apache-2.0 | yes | the Vis assets release | only when asked for by name |

## `parakeet-tdt-0.6b-v3-int8`

Engine `:parakeet` - CC-BY-4.0 - commercial use permitted - hosted by Vis

Parakeet TDT 0.6B v3 by NVIDIA (https://huggingface.co/nvidia/parakeet-tdt-0.6b-v3), CC BY 4.0. ONNX export by k2-fsa/sherpa-onnx.

- Upstream: <https://huggingface.co/nvidia/parakeet-tdt-0.6b-v3>
- Installs into: `~/.vis/models/sherpa-onnx-nemo-parakeet-tdt-0.6b-v3-int8`
- Downloaded from, in order:
  - the Vis assets release, 487 MB - <https://github.com/Blockether/vis/releases/download/assets-pack/parakeet-asr-onnx.tar.bz2>
  - the publisher, 487 MB - <https://github.com/k2-fsa/sherpa-onnx/releases/download/asr-models/sherpa-onnx-nemo-parakeet-tdt-0.6b-v3-int8.tar.bz2>

## `pocket-tts-int8`

Engine `:pocket-tts` - CC-BY-4.0 - commercial use permitted - hosted by Vis

pocket-tts by Kyutai (https://huggingface.co/kyutai/pocket-tts), CC BY 4.0, checkpoint b6369a24. ONNX export by the Vis project (bin/export-pocket-tts), published under the same terms with attribution to Kyutai.

> Pocket speaks by cloning a reference clip. The clips of Kyutai's voice catalogue come in pocket-voice-clips, and any recording can become a voice: `vis-agent speech import <clip.wav> --name <name>`, or POST it to the gateway at /speech/voices. Imported clips stay on the machine that imported them.

- Upstream: <https://huggingface.co/kyutai/pocket-tts>
- Installs into: `~/.vis/models/sherpa-onnx-pocket-tts-int8`
- Downloaded from, in order:
  - the Vis assets release, 96 MB - <https://github.com/Blockether/vis/releases/download/assets-pack/pocket-tts-onnx.tar.bz2>

## `pocket-voice-clips`

Voice samples - CC-BY-4.0 AND CC0-1.0 - commercial use permitted - hosted by Vis

Reference clips from Kyutai's voice repository (https://huggingface.co/kyutai/tts-voices), resampled and levelled by the Vis project (bin/make-voice-clips). alba: Alba MacKenna, CC BY 4.0. fantine, eponine, azelma: CSTR VCTK Corpus speakers p244, p262 and p303 (University of Edinburgh), CC BY 4.0. marius, javert: Unmute Voice Donation Project, CC0.

- Upstream: <https://huggingface.co/kyutai/tts-voices>
- Voices: Alba (English), Marius (English), Javert (English), Fantine (English), Eponine (English), Azelma (English)
- Installs into: `~/.vis/models/pocket-voice-clips`
- Downloaded from, in order:
  - the Vis assets release, 2 MB - <https://github.com/Blockether/vis/releases/download/assets-pack/pocket-voice-clips.tar.bz2>

## `pocket-voice-samples`

Voice samples - CC-BY-4.0 - commercial use permitted - hosted by Vis

Voice samples spoken by the Vis project (bin/make-pocket-samples) with pocket-tts by Kyutai (https://huggingface.co/kyutai/pocket-tts), CC BY 4.0, cloning the pocket-voice-clips reference clips. Published under CC BY 4.0 with the credits of the model and the clips.

- Upstream: <https://github.com/Blockether/vis/releases/tag/assets-pack>
- Installs into: `~/.vis/models/pocket-voice-samples`
- Downloaded from, in order:
  - the Vis assets release, 1 MB - <https://github.com/Blockether/vis/releases/download/assets-pack/pocket-voice-samples.tar.bz2>

## `vibevoice-realtime-0.5b-int8`

Engine `:vibevoice-tts` - MIT AND Apache-2.0 - commercial use permitted - hosted by Vis

VibeVoice-Realtime-0.5B by Microsoft (https://huggingface.co/microsoft/VibeVoice-Realtime-0.5B), MIT, revision 6bce5f06, with the voice presets of https://github.com/microsoft/VibeVoice (MIT). Tokenizer from Qwen2.5-0.5B by Alibaba Cloud (https://huggingface.co/Qwen/Qwen2.5-0.5B), Apache-2.0. ONNX export and int8 quantization by the Vis project, published under the same terms.

> Microsoft publishes VibeVoice for research and development. Tell listeners that the audio is synthetic, and do not use it to imitate a real person without consent.

- Upstream: <https://huggingface.co/microsoft/VibeVoice-Realtime-0.5B>
- Voices: Carter (English), Emma (English), Davis (English), Frank (English), Grace (English), Mike (English), Samuel (Indian English), German man, German woman, Spanish man, Spanish woman, French man, French woman, Italian man, Italian woman, Japanese man, Japanese woman, Korean man, Korean woman, Dutch man, Dutch woman, Polish man, Polish woman, Portuguese man, Portuguese woman
- Installs into: `~/.vis/models/vibevoice-realtime-0.5b-int8`
- Downloaded from, in order:
  - the Vis assets release, 1228 MB, 8 files - <https://github.com/Blockether/vis>

## `qwen3-tts-12hz-1.7b-customvoice-int4`

Engine `:qwen-tts` - Apache-2.0 - commercial use permitted - hosted by Vis

Qwen3-TTS-12Hz-1.7B-CustomVoice by the Qwen team, Alibaba Cloud (https://huggingface.co/Qwen/Qwen3-TTS-12Hz-1.7B-CustomVoice), Apache-2.0. ONNX export by speed-brain-ai (https://huggingface.co/speed-brain-ai/Qwen3-TTS-12Hz-1.7B-CustomVoice-ONNX), Apache-2.0, revision 2e4a8340. Tokenizer from Qwen2.5-0.5B by Alibaba Cloud (https://huggingface.co/Qwen/Qwen2.5-0.5B), Apache-2.0.

> Tell listeners that the audio is synthetic, and do not use it to imitate a real person without consent.

- Upstream: <https://huggingface.co/Qwen/Qwen3-TTS-12Hz-1.7B-CustomVoice>
- Voices: Ryan (lively man, English), Aiden (American man), Serena (warm woman, Chinese), Vivian (bright woman, Chinese), Uncle Fu (deep man, Chinese), Dylan (Beijing man), Eric (Sichuan man), Ono Anna (Japanese woman), Sohee (Korean woman)
- Installs into: `~/.vis/models/qwen3-tts-12hz-1.7b-customvoice-int4`
- Downloaded from, in order:
  - the Vis assets release, 3669 MB, 8 files - <https://github.com/Blockether/vis>
  - the publisher, 3669 MB, 8 files - <https://huggingface.co/speed-brain-ai/Qwen3-TTS-12Hz-1.7B-CustomVoice-ONNX>

## `qwen3-tts-12hz-1.7b-base-int4`

Engine `:qwen-tts` - Apache-2.0 - commercial use permitted - hosted by Vis

Qwen3-TTS-12Hz-1.7B-Base by the Qwen team, Alibaba Cloud (https://huggingface.co/Qwen/Qwen3-TTS-12Hz-1.7B-Base), Apache-2.0. ONNX export by onnx-community (https://huggingface.co/onnx-community/Qwen3-TTS-12Hz-1.7B-Base), Apache-2.0, revision 16ec6f33. Speaks in voices that you import from a recording, with the talker and the code predictor of qwen3-tts-12hz-1.7b-base-vis-export.

> Tell listeners that the audio is synthetic, and clone only your own voice or a voice whose owner gave consent.

- Upstream: <https://huggingface.co/Qwen/Qwen3-TTS-12Hz-1.7B-Base>
- Installs into: `~/.vis/models/qwen3-tts-12hz-1.7b-base-int4`
- Downloaded from, in order:
  - the Vis assets release, 323 MB, 5 files - <https://github.com/Blockether/vis>
  - the publisher, 323 MB, 5 files - <https://huggingface.co/onnx-community/Qwen3-TTS-12Hz-1.7B-Base>

## `qwen3-tts-12hz-1.7b-base-vis-export`

Engine `:qwen-tts` - Apache-2.0 - commercial use permitted - hosted by Vis

Qwen3-TTS-12Hz-1.7B-Base by the Qwen team, Alibaba Cloud (https://huggingface.co/Qwen/Qwen3-TTS-12Hz-1.7B-Base), Apache-2.0, revision fd4b2543. Vis exports its code predictor with a KV cache and int8 weights. The talker and text embedding are the int4 graphs of onnx-community (https://huggingface.co/onnx-community/Qwen3-TTS-12Hz-1.7B-Base), Apache-2.0, revision 16ec6f33, with int8 activations (bin/export-qwen-base).

- Upstream: <https://huggingface.co/Qwen/Qwen3-TTS-12Hz-1.7B-Base>
- Installs into: `~/.vis/models/qwen3-tts-12hz-1.7b-base-vis-export`
- Downloaded from, in order:
  - the Vis assets release, 1459 MB, 4 files - <https://github.com/Blockether/vis>

## `vibevoice-voice-samples`

Voice samples - MIT - commercial use permitted - hosted by Vis

Voice samples generated by the Vis project (bin/make-vibevoice-samples) with Microsoft VibeVoice-Realtime-0.5B and its voice presets, MIT. Published under the same terms.

- Upstream: <https://github.com/Blockether/vis/releases/tag/assets-pack>
- Installs into: `~/.vis/models/vibevoice-voice-samples`
- Downloaded from, in order:
  - the Vis assets release, 5 MB - <https://github.com/Blockether/vis/releases/download/assets-pack/vibevoice-voice-samples.tar.bz2>

## `vibevoice-asr-streaming-1.5b-int8`

Engine `:vibevoice-asr` - MIT - commercial use permitted - hosted by Vis

VibeVoice-ASR-Streaming-1.5B by Microsoft (https://huggingface.co/microsoft/VibeVoice-ASR-Streaming-1.5B), MIT, revision 4262d23d. ONNX export and int8 quantization by the Vis project, published under the same terms.

- Upstream: <https://huggingface.co/microsoft/VibeVoice-ASR-Streaming-1.5B>
- Installs into: `~/.vis/models/vibevoice-asr-streaming-1.5b-int8`
- Downloaded from, in order:
  - the Vis assets release, 2742 MB, 4 files - <https://github.com/Blockether/vis>

## `piper-en_US-kristin-medium`

Engine `:piper` - LicenseRef-public-domain - commercial use permitted - downloaded from its publisher, never mirrored by Vis

Piper voice en_US-kristin-medium by Bryce Beattie (https://brycebeattie.com/files/tts/), released into the public domain. Trained from scratch on 11.5 hours of public-domain LibriVox recordings. VITS/ONNX export by k2-fsa/sherpa-onnx.

- Upstream: <https://huggingface.co/rhasspy/piper-voices/tree/main/en/en_US/kristin/medium>
- Voices: Kristin (en-US)
- Installs into: `~/.vis/models/vits-piper-en_US-kristin-medium`
- Includes eSpeak NG phoneme tables from the publisher archive (GPL-3.0-or-later).
- Downloaded from, in order:
  - the publisher, 67 MB - <https://github.com/k2-fsa/sherpa-onnx/releases/download/tts-models/vits-piper-en_US-kristin-medium.tar.bz2>

## `piper-en_GB-cori-high`

Engine `:piper` - LicenseRef-public-domain - commercial use permitted - downloaded from its publisher, never mirrored by Vis

Piper voice en_GB-cori-high by Bryce Beattie (https://brycebeattie.com/files/tts/), released into the public domain. Trained from scratch on 24 hours of public-domain LibriVox recordings. VITS/ONNX export by k2-fsa/sherpa-onnx.

- Upstream: <https://huggingface.co/rhasspy/piper-voices/tree/main/en/en_GB/cori/high>
- Voices: Cori (en-GB)
- Installs into: `~/.vis/models/vits-piper-en_GB-cori-high`
- Includes eSpeak NG phoneme tables from the publisher archive (GPL-3.0-or-later).
- Downloaded from, in order:
  - the publisher, 116 MB - <https://github.com/k2-fsa/sherpa-onnx/releases/download/tts-models/vits-piper-en_GB-cori-high.tar.bz2>

## `piper-en_US-john-medium`

Engine `:piper` - LicenseRef-public-domain - commercial use permitted - downloaded from its publisher, never mirrored by Vis

Piper voice en_US-john-medium by Bryce Beattie (https://brycebeattie.com/files/tts/), released into the public domain. Fine-tuned from Kristin on 12.5 hours of public-domain LibriVox recordings. VITS/ONNX export by k2-fsa/sherpa-onnx.

- Upstream: <https://huggingface.co/rhasspy/piper-voices/tree/main/en/en_US/john/medium>
- Voices: John (en-US)
- Installs into: `~/.vis/models/vits-piper-en_US-john-medium`
- Includes eSpeak NG phoneme tables from the publisher archive (GPL-3.0-or-later).
- Downloaded from, in order:
  - the publisher, 67 MB - <https://github.com/k2-fsa/sherpa-onnx/releases/download/tts-models/vits-piper-en_US-john-medium.tar.bz2>

## `piper-en_US-ljspeech-high`

Engine `:piper` - LicenseRef-public-domain - commercial use permitted - downloaded from its publisher, never mirrored by Vis

Piper voice en_US-ljspeech-high by Bryce Beattie (https://brycebeattie.com/files/tts/), released into the public domain. Trained from scratch on the LJ Speech dataset (https://keithito.com/LJ-Speech-Dataset/), itself public domain. VITS/ONNX export by k2-fsa/sherpa-onnx.

- Upstream: <https://huggingface.co/rhasspy/piper-voices/tree/main/en/en_US/ljspeech/high>
- Voices: LJ (en-US)
- Installs into: `~/.vis/models/vits-piper-en_US-ljspeech-high`
- Includes eSpeak NG phoneme tables from the publisher archive (GPL-3.0-or-later).
- Downloaded from, in order:
  - the publisher, 116 MB - <https://github.com/k2-fsa/sherpa-onnx/releases/download/tts-models/vits-piper-en_US-ljspeech-high.tar.bz2>

## `piper-en_US-ryan-high`

Engine `:piper` - CC-BY-NC-SA-4.0 - NOT for commercial use - downloaded from its publisher, never mirrored by Vis

Piper voice en_US-ryan-high by Michael Hansen (rhasspy/piper), trained from scratch on RyanSpeech (https://www.kaggle.com/datasets/roholazandie/ryanspeech), CC BY-NC-SA 4.0. VITS/ONNX export by k2-fsa/sherpa-onnx.

> RyanSpeech is CC BY-NC-SA 4.0: non-commercial use only, with attribution, and anything derived from it carries the same licence. Vis never mirrors this voice and never installs it on its own.

- Upstream: <https://huggingface.co/rhasspy/piper-voices/tree/main/en/en_US/ryan/high>
- Voices: Ryan (en-US, high)
- Installs into: `~/.vis/models/vits-piper-en_US-ryan-high`
- Includes eSpeak NG phoneme tables from the publisher archive (GPL-3.0-or-later).
- Opt-in: Vis never fetches this on its own; it is installed only when asked for by name.
- Downloaded from, in order:
  - the publisher, 116 MB - <https://github.com/k2-fsa/sherpa-onnx/releases/download/tts-models/vits-piper-en_US-ryan-high.tar.bz2>

## `voice-samples`

Voice samples - LicenseRef-public-domain - commercial use permitted - hosted by Vis

Voice samples generated by the Vis project (bin/make-voice-samples) with the public-domain Piper voices of Bryce Beattie (https://brycebeattie.com/files/tts/) and the public-domain LJSpeech voice. Audio a public-domain model speaks carries no licence forward, so these recordings are published under the same terms.

- Upstream: <https://github.com/Blockether/vis/releases/tag/assets-pack>
- Installs into: `~/.vis/models/voice-samples`
- Downloaded from, in order:
  - the Vis assets release, 1 MB - <https://github.com/Blockether/vis/releases/download/assets-pack/voice-samples.tar.bz2>

## eSpeak NG phoneme data

Piper uses eSpeak NG phoneme data under GPL-3.0-or-later. Each publisher archive includes
the data required by its voice. Vis downloads it to the model store without administrator
access and does not redistribute that data in Vis releases.

## Decision models

## `laya-typed-decisions`

Decision model - Apache-2.0 - commercial use permitted - hosted by Vis.

Laya typed decisions by ConvAI Innovations, Apache-2.0. Full ModernBERT encoder and both decision heads; FP32 ONNX export by Vis. Baseline act/escalate decisions are not approved for autonomous actions.

- Upstream: <https://huggingface.co/convaiinnovations/laya-typed-decisions/tree/dd079950600224fb459af2a0cb1d74e1e57ee9cf>
- Pinned revision: `dd079950600224fb459af2a0cb1d74e1e57ee9cf`
- Installs into: `~/.vis/models/decisions/laya-typed-decisions/dd079950600224fb459af2a0cb1d74e1e57ee9cf/`
- Downloaded from the shared Vis assets-pack release (verified by SHA-256):
  - inference: <https://github.com/Blockether/vis/releases/download/assets-pack/laya-typed-decisions-fp32.zip> (1057 MB, SHA-256 `0ce5be63e83b7f1373f85277a514765718391c2645c7b5ebff823527abff396d`)
  - inference-int8: <https://github.com/Blockether/vis/releases/download/assets-pack/laya-typed-decisions-int8.zip> (366 MB, SHA-256 `5ffe1ffb30ff03e6fba9d6aad3141b49529e6585d85231106a0d5199050b9d2b`)
  - training: <https://github.com/Blockether/vis/releases/download/assets-pack/laya-typed-decisions-training.zip> (781 MB, SHA-256 `2788bf3c2e99eb66a1a3e9338a3cbcdb20ae4316a493dbb8815ca9dec4c9e387`)
- Training checkpoints are installed only when explicitly requested.
- The vis-decisions extension supplies training dependencies.
- Model scores do not authorize autonomous actions; evaluate both decision
  heads on held-out examples before relying on them.

## `gliner2.5-base`

Decision model - Apache-2.0 - commercial use permitted - hosted by Vis.

GLiNER2.5 base by Fastino, Apache-2.0. Full boundary-head checkpoint and FP32 ONNX export by Vis. Classification and act/escalate only, not entity/JSON extraction; not approved for autonomous actions.

- Upstream: <https://huggingface.co/fastino/gliner2.5-base-v1/tree/7f1ae80f150e9d3e262ec1684d0d78208e2595d0>
- Pinned revision: `7f1ae80f150e9d3e262ec1684d0d78208e2595d0`
- Installs into: `~/.vis/models/decisions/gliner2.5-base/7f1ae80f150e9d3e262ec1684d0d78208e2595d0/`
- Downloaded from the shared Vis assets-pack release (verified by SHA-256):
  - inference: <https://github.com/Blockether/vis/releases/download/assets-pack/gliner2.5-base-fp32.zip> (749 MB, SHA-256 `fe7a5d0599522596abf6ab6ebb1035470b7588832963fc7e1d29eb48e84fcb80`)
  - training: <https://github.com/Blockether/vis/releases/download/assets-pack/gliner2.5-base-training.zip> (694 MB, SHA-256 `162cf2e5bba6553e6857a2b5b95dd478a6468581d777e94ebc966de98de057b9`)
- Training checkpoints are installed only when explicitly requested.
- The vis-decisions extension supplies training dependencies.
- Model scores do not authorize autonomous actions; evaluate both decision
  heads on held-out examples before relying on them.

## `gliner2.5-small`

Decision model - Apache-2.0 - commercial use permitted - hosted by Vis.

GLiNER2.5 small by Fastino, Apache-2.0. Full boundary-head checkpoint and FP32 ONNX export by Vis. Classification and act/escalate only, not entity/JSON extraction; not approved for autonomous actions.

- Upstream: <https://huggingface.co/fastino/gliner2.5-small-v1/tree/7132dc4561c3f94563c6147e75ffa8ef34c4964a>
- Pinned revision: `7132dc4561c3f94563c6147e75ffa8ef34c4964a`
- Installs into: `~/.vis/models/decisions/gliner2.5-small/7132dc4561c3f94563c6147e75ffa8ef34c4964a/`
- Downloaded from the shared Vis assets-pack release (verified by SHA-256):
  - inference: <https://github.com/Blockether/vis/releases/download/assets-pack/gliner2.5-small-fp32.zip> (293 MB, SHA-256 `2dadae0d021fd6bbc16e2529f1798233853a7fb0be65a9a2f60b5b57ea18a790`)
  - inference-int8: <https://github.com/Blockether/vis/releases/download/assets-pack/gliner2.5-small-int8.zip> (70 MB, SHA-256 `d4acc508f2e893344f36cc972f3e273445e00a98731a140649681ba83064cbc3`)
  - training: <https://github.com/Blockether/vis/releases/download/assets-pack/gliner2.5-small-training.zip> (263 MB, SHA-256 `e4d9b44afbba8ef91214b53f2675923bf769f49193c39d0fbeb113f0a0a717be`)
- Training checkpoints are installed only when explicitly requested.
- The vis-decisions extension supplies training dependencies.
- Model scores do not authorize autonomous actions; evaluate both decision
  heads on held-out examples before relying on them.

## `gliner2.5-multi`

Decision model - Apache-2.0 - commercial use permitted - hosted by Vis.

GLiNER2.5 multi by Fastino, Apache-2.0. Multilingual full boundary-head checkpoint and FP32 ONNX export by Vis. Classification and act/escalate only, not entity/JSON extraction; not approved for autonomous actions.

- Upstream: <https://huggingface.co/fastino/gliner2.5-multi-v1/tree/2ca71aafb3446d9014e1c55c7ff51c9bc7209c47>
- Pinned revision: `2ca71aafb3446d9014e1c55c7ff51c9bc7209c47`
- Installs into: `~/.vis/models/decisions/gliner2.5-multi/2ca71aafb3446d9014e1c55c7ff51c9bc7209c47/`
- Downloaded from the shared Vis assets-pack release (verified by SHA-256):
  - inference: <https://github.com/Blockether/vis/releases/download/assets-pack/gliner2.5-multi-fp32.zip> (1132 MB, SHA-256 `c446ae8e84e606febe06f27a341aee8c5bad566a740c21335df589a6fb1a8fee`)
  - training: <https://github.com/Blockether/vis/releases/download/assets-pack/gliner2.5-multi-training.zip> (960 MB, SHA-256 `206644eeb9b1ba76ca9588a077410bf678c484b8e949bb91e691e3ae04c59d29`)
- Training checkpoints are installed only when explicitly requested.
- The vis-decisions extension supplies training dependencies.
- Model scores do not authorize autonomous actions; evaluate both decision
  heads on held-out examples before relying on them.

## `gliner2.5-decide`

Decision model - Apache-2.0 - commercial use permitted - hosted by Vis.

GLiNER2.5 Decide by Fastino, Apache-2.0. Full span-head checkpoint and FP32 ONNX export by Vis. Classification and act/escalate only, not entity/JSON extraction; not approved for autonomous actions.

- Upstream: <https://huggingface.co/fastino/GLiNER2.5-Decide/tree/bbe10ff77ebb238777c17d3a8ac9260e30929057>
- Pinned revision: `bbe10ff77ebb238777c17d3a8ac9260e30929057`
- Installs into: `~/.vis/models/decisions/gliner2.5-decide/bbe10ff77ebb238777c17d3a8ac9260e30929057/`
- Downloaded from the shared Vis assets-pack release (verified by SHA-256):
  - inference: <https://github.com/Blockether/vis/releases/download/assets-pack/gliner2.5-decide-fp32.zip> (1754 MB, SHA-256 `36a64cde0ed30e0e26ce7d6a7a320f1c7de3b572d947c3077ef4e58c25518af2`)
  - training: <https://github.com/Blockether/vis/releases/download/assets-pack/gliner2.5-decide-training.zip> (1799 MB, SHA-256 `9efeb355eab7b386c74f13f1206504909d831283b538fda8fd25a2592cc49c2e`)
- Training checkpoints are installed only when explicitly requested.
- The vis-decisions extension supplies training dependencies.
- Model scores do not authorize autonomous actions; evaluate both decision
  heads on held-out examples before relying on them.

## `gliner2.5-decide-1b`

Decision model - Apache-2.0 - commercial use permitted - hosted by Vis.

GLiNER2.5 Decide 1B by Fastino, Apache-2.0. Full span-head checkpoint with encoder and tokenizer settings adapted for Transformers 4.57.6, and FP32 ONNX export by Vis. Classification and act/escalate only, not entity/JSON extraction; not approved for autonomous actions.

- Upstream: <https://huggingface.co/fastino/GLiNER2.5-Decide-1B/tree/688cd7ba8917a0855ad3ce929cba5a9998932e79>
- Pinned revision: `688cd7ba8917a0855ad3ce929cba5a9998932e79`
- Installs into: `~/.vis/models/decisions/gliner2.5-decide-1b/688cd7ba8917a0855ad3ce929cba5a9998932e79/`
- Downloaded from the shared Vis assets-pack release (verified by SHA-256):
  - inference: 3 parts, joined in order (4143 MB, SHA-256 `4f0c4233b5a769f6b1aa186152eb6abe38a8c69876baffd0f6daedef2848c0eb`)
    - <https://github.com/Blockether/vis/releases/download/assets-pack/gliner2.5-decide-1b-fp32.zip.001> (2000 MB, SHA-256 `90d420854ae10b802084b8e212164f16cc7dd2849b3ce3c8ffe56a4e3c78be12`)
    - <https://github.com/Blockether/vis/releases/download/assets-pack/gliner2.5-decide-1b-fp32.zip.002> (2000 MB, SHA-256 `0392d2747bd2187b2e16768a804c9566e168824b4157b3c59dc356d2ed0bd6f7`)
    - <https://github.com/Blockether/vis/releases/download/assets-pack/gliner2.5-decide-1b-fp32.zip.003> (143 MB, SHA-256 `b73fc746af5b61af92f992a30f40dcea5d01fcbe977f87dc36e24e2bf5b71da4`)
  - training: 3 parts, joined in order (4414 MB, SHA-256 `f91c5fd97651b861f50d4770089e911950901f2bf707818a3ae44a88a4c62583`)
    - <https://github.com/Blockether/vis/releases/download/assets-pack/gliner2.5-decide-1b-training.zip.001> (2000 MB, SHA-256 `f4871aecf22da2085b24e40a228216d7fc26650745753422e374a515bdb2919a`)
    - <https://github.com/Blockether/vis/releases/download/assets-pack/gliner2.5-decide-1b-training.zip.002> (2000 MB, SHA-256 `e52663bdcd5801659a395b3a901c58e9d016d7590e30f09344136240c04cd4cb`)
    - <https://github.com/Blockether/vis/releases/download/assets-pack/gliner2.5-decide-1b-training.zip.003> (414 MB, SHA-256 `713d44f86693c3c663a425d0a2633a1af691db114a33d457346ef0413d9dc10c`)
- Training checkpoints are installed only when explicitly requested.
- The vis-decisions extension supplies training dependencies.
- Model scores do not authorize autonomous actions; evaluate both decision
  heads on held-out examples before relying on them.

## `gliner2.5-multi-decide`

Decision model - Apache-2.0 - commercial use permitted - hosted by Vis.

GLiNER2.5 multi-Decide by Fastino, Apache-2.0. Multilingual full boundary-head checkpoint and FP32 ONNX export by Vis. Classification and act/escalate only, not entity/JSON extraction; not approved for autonomous actions.

- Upstream: <https://huggingface.co/fastino/GLiNER2.5-multi-Decide/tree/a35a0cd3b7a0f00f2effc576f454cd48fa98aa5f>
- Pinned revision: `a35a0cd3b7a0f00f2effc576f454cd48fa98aa5f`
- Installs into: `~/.vis/models/decisions/gliner2.5-multi-decide/a35a0cd3b7a0f00f2effc576f454cd48fa98aa5f/`
- Downloaded from the shared Vis assets-pack release (verified by SHA-256):
  - inference: <https://github.com/Blockether/vis/releases/download/assets-pack/gliner2.5-multi-decide-fp32.zip> (1132 MB, SHA-256 `93029029369386a5236e413087622a81139ab5cda7eaf81d4d4fbe3c9a2d62dc`)
  - training: <https://github.com/Blockether/vis/releases/download/assets-pack/gliner2.5-multi-decide-training.zip> (998 MB, SHA-256 `c2e5e0eaf9e141d6325dadf39f9f53b7c0ee7249ce1f3b394f97489f5c635c13`)
- Training checkpoints are installed only when explicitly requested.
- The vis-decisions extension supplies training dependencies.
- Model scores do not authorize autonomous actions; evaluate both decision
  heads on held-out examples before relying on them.

## `decision2.0-eos-0.8b`

Decision model - Apache-2.0 - commercial use permitted - hosted by Vis.

Decision 2.0 Eos 0.8B by vLLM Semantic Router, Apache-2.0, fine-tuned from Decision 1.0 Eos 0.8B and Qwen3.5 0.8B. Full Qwen3.5 backbone and decision-head checkpoint, and FP32 ONNX export by Vis. Choice, score and yes/no decisions without an action head; not approved for autonomous actions.

- Upstream: <https://huggingface.co/vllm-sr/Decision-2.0-Eos-0.8B/tree/3594047d69f476f1d01cf84c593e213fc3a4dfe0>
- Pinned revision: `3594047d69f476f1d01cf84c593e213fc3a4dfe0`
- Installs into: `~/.vis/models/decisions/decision2.0-eos-0.8b/3594047d69f476f1d01cf84c593e213fc3a4dfe0/`
- Downloaded from the shared Vis assets-pack release (verified by SHA-256):
  - inference: <https://github.com/Blockether/vis/releases/download/assets-pack/decision2.0-eos-0.8b-fp32-chunked.zip> (1763 MB, SHA-256 `4161c997a6f887df6986d92bfcdd64c2349405a5591d018efedadb8924d90108`)
  - training: <https://github.com/Blockether/vis/releases/download/assets-pack/decision2.0-eos-0.8b-training.zip> (1525 MB, SHA-256 `40cf3908b994a7244a25654ac0eb32f940b9bb94b095130907516c7cfbe5173f`)
- Training checkpoints are installed only when explicitly requested.
- The vis-decisions extension supplies training dependencies.
- Model scores do not authorize autonomous actions; evaluate the decision
  head on held-out examples before relying on it.

## `decision2.0-kai-0.6b`

Decision model - Apache-2.0 - commercial use permitted - hosted by Vis.

Decision 2.0 Kai 0.6B by vLLM Semantic Router, Apache-2.0, fine-tuned from Qwen3 0.6B Base. Full Qwen3 backbone and decision-head checkpoint, and FP32 ONNX export by Vis. Choice, score and yes/no decisions without an action head; not approved for autonomous actions.

- Upstream: <https://huggingface.co/vllm-sr/Decision-2.0-Kai-0.6B/tree/cd49ea3813fd8ba0928a9a23ef6c9a0f2f0cd764>
- Pinned revision: `cd49ea3813fd8ba0928a9a23ef6c9a0f2f0cd764`
- Installs into: `~/.vis/models/decisions/decision2.0-kai-0.6b/cd49ea3813fd8ba0928a9a23ef6c9a0f2f0cd764/`
- Downloaded from the shared Vis assets-pack release (verified by SHA-256):
  - inference: <https://github.com/Blockether/vis/releases/download/assets-pack/decision2.0-kai-0.6b-fp32-chunked.zip> (1437 MB, SHA-256 `e9e824176ae330d3c5b2bbe25d88e68961109d5cdf4bf4565214dbe9e2f3818b`)
  - inference-int8: <https://github.com/Blockether/vis/releases/download/assets-pack/decision2.0-kai-0.6b-int8.zip> (512 MB, SHA-256 `4a5bcbd2b83af773840c7251787fd188cfd8a8dab5885cde7f48fbc35ec50a75`)
  - training: <https://github.com/Blockether/vis/releases/download/assets-pack/decision2.0-kai-0.6b-training.zip> (1226 MB, SHA-256 `a243b0c4471866023d0758cb0145438d48e4caba6a0d346c3181b1e50c4116b4`)
- Training checkpoints are installed only when explicitly requested.
- The vis-decisions extension supplies training dependencies.
- Model scores do not authorize autonomous actions; evaluate the decision
  head on held-out examples before relying on it.

## `d3-edge`

Decision model - Apache-2.0 - commercial use permitted - hosted by Vis.

D3 Edge (Decision 3.0, 0.6B) by vLLM Semantic Router, Apache-2.0, built on Qwen3.5 0.8B. Text-only FP32 ONNX export by Vis, without the vision encoder; it reads the option codes in one noncausal pass. Choice, score and yes/no decisions without an action head; not approved for autonomous actions. The training checkpoint keeps the upstream text weights and the readout, without the vision encoder.

- Upstream: <https://huggingface.co/vllm-sr/d3-edge/tree/18d61df78684675463af9ae732872478845c5a79>
- Pinned revision: `18d61df78684675463af9ae732872478845c5a79`
- Installs into: `~/.vis/models/decisions/d3-edge/18d61df78684675463af9ae732872478845c5a79/`
- Downloaded from the shared Vis assets-pack release (verified by SHA-256):
  - inference: <https://github.com/Blockether/vis/releases/download/assets-pack/d3-edge-fp32-chunked.zip> (1034 MB, SHA-256 `07b9f13a0c07321a07ccfafa72609284028af6e0031951bdef28333779352335`)
  - training: <https://github.com/Blockether/vis/releases/download/assets-pack/d3-edge-training.zip> (798 MB, SHA-256 `f36ea31655f4078c2156c9c42e60e6fae17188e68c43b42e219d4e0aeee2a151`)
- Training checkpoints are installed only when explicitly requested.
- The vis-decisions extension supplies training dependencies.
- Model scores do not authorize autonomous actions; evaluate the decision
  head on held-out examples before relying on it.

## `d3-lite`

Decision model - Apache-2.0 - commercial use permitted - hosted by Vis.

D3 Lite (Decision 3.0, 0.8B) by vLLM Semantic Router, Apache-2.0, built on Qwen3.5 0.8B. Text-only FP32 ONNX export by Vis, without the vision encoder; it reads the option codes in one noncausal pass. Choice, score and yes/no decisions without an action head; not approved for autonomous actions. The training checkpoint keeps the upstream text weights and the readout, without the vision encoder.

- Upstream: <https://huggingface.co/vllm-sr/d3-lite/tree/a8d25a91ef75552803f7009d25b7bd435991abd9>
- Pinned revision: `a8d25a91ef75552803f7009d25b7bd435991abd9`
- Installs into: `~/.vis/models/decisions/d3-lite/a8d25a91ef75552803f7009d25b7bd435991abd9/`
- Downloaded from the shared Vis assets-pack release (verified by SHA-256):
  - inference: <https://github.com/Blockether/vis/releases/download/assets-pack/d3-lite-fp32-chunked.zip> (1561 MB, SHA-256 `0d50c95703ab101356d9eb342400f67e17e0481156f9094b4a1eb6229bba6025`)
  - training: <https://github.com/Blockether/vis/releases/download/assets-pack/d3-lite-training.zip> (1204 MB, SHA-256 `36e378c44453ce315c12bbf9178c97b970be891b374f79e0b2388669035696f3`)
- Training checkpoints are installed only when explicitly requested.
- The vis-decisions extension supplies training dependencies.
- Model scores do not authorize autonomous actions; evaluate the decision
  head on held-out examples before relying on it.
