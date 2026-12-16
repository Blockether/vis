# Third-party models

Vis uses third-party models for speech and decisions. This table lists
their licenses, authors and download sources.

The gateway includes the unchanged [fastText lid.176.ftz model](https://fasttext.cc/docs/en/language-identification.html) by Facebook AI Research under [CC BY-SA 3.0](https://creativecommons.org/licenses/by-sa/3.0/). It detects the language of spoken replies.

| Model | License | Commercial use | Source | Installation |
| --- | --- | --- | --- | --- |
| `gigaam-multilingual-v2-q8` | MIT | yes | the Vis assets release | automatically |
| `fireredvad-stream-q8` | Apache-2.0 | yes | the Vis assets release | only when asked for by name |
| `supertonic-3` | OpenRAIL-M | yes, subject to use restrictions | the Vis assets release | after license acceptance |
| `zonos3-mini` | Apache-2.0 | yes | the Vis assets release | automatically |
| `d3-edge` | Apache-2.0 | yes | ggml-org on Hugging Face | on request |
| `d1-omni-600M` | LFM Open License 1.0 | subject to revenue threshold | Liquid AI on Hugging Face | after license acceptance |
| `d1-3B` | LFM Open License 1.0 | subject to revenue threshold | Liquid AI on Hugging Face | after license acceptance |

## `gigaam-multilingual-v2-q8`

Engine `gigaam` - MIT - commercial use permitted - hosted by Vis

GigaAM Multilingual v2 by SberDevices (https://huggingface.co/ai-sage/GigaAM-Multilingual-v2), MIT, revision c21483b5 (RNN-T). int8 conversion for the Vis C engine by the Vis project, published under the same terms.

- Source: <https://huggingface.co/ai-sage/GigaAM-Multilingual-v2/tree/c21483b5e185ff32f6fb2e2c801f92f4e7fbfee8>
- Installs into: `~/.vis/models/gigaam-multilingual-v2-q8`
- Downloaded from, in order:
  - the Vis assets release, 823 MB, 2 files - <https://github.com/Blockether/vis>

## `fireredvad-stream-q8`

Engine `fireredvad` - Apache-2.0 - commercial use permitted - hosted by Vis

FireRedVAD Stream-VAD by FireRedTeam, Xiaohongshu (https://huggingface.co/FireRedTeam/FireRedVAD), Apache-2.0, revision 7990aacc. int8 conversion for the Vis C engine by the Vis project, published under the same terms.

- Source: <https://huggingface.co/FireRedTeam/FireRedVAD/tree/7990aaccc6b7aec1e527743bd30201f2c4a03b8c>
- Installs into: `~/.vis/models/fireredvad-stream-q8`
- Downloaded from, in order:
  - the Vis assets release, 1 MB, 2 files - <https://github.com/Blockether/vis>

## `supertonic-3`

Engine `supertonic` - OpenRAIL-M - commercial use permitted - hosted by Vis

Supertonic 3 by Supertone (https://huggingface.co/Supertone/supertonic-3), OpenRAIL-M. INT8 conversion for the Vis C engine by the Vis project; the converted file is marked as modified.

> Follow the OpenRAIL-M use restrictions, tell listeners that the audio is synthetic, and do not use it to imitate a real person without consent.

- Source: <https://huggingface.co/Supertone/supertonic-3>
- Voices: M1, M2, M3, M4, M5, F1, F2, F3, F4, F5
- Installs into: `~/.vis/models/supertonic-3-q8`
- Downloaded from, in order:
  - the Vis assets release, 137 MB, 2 files - <https://github.com/Blockether/vis>

## `zonos3-mini`

Engine `zonos3` - Apache-2.0 - commercial use permitted - hosted by Vis

ZONOS3-Mini by Zyphra (https://huggingface.co/Zyphra/ZONOS3-Mini), Apache-2.0 weights; GGUF files and preset speaker embeddings from the same repository. Runs in the Vis engine through the MIT ZONOS3 ggml runtime. Vis quantized the audio decoder and converted the 27 presets to raw float vectors.

> ZONOS3-Mini clones a voice from a short clip. Clone only voices you have consent to use.

- Source: <https://huggingface.co/Zyphra/ZONOS3-Mini/tree/2921b8821772b0bd10a04456863d21abf9d2f283>
- Voices: savannah, wyatt, imogen, rupert, cillian, jett, morgana, sakura, thaddeus, willow, gaspard, liesel, wolfgang, ananya, arjun, ginevra, lorenzo, minjun, seoyeon, haoran, meilin, leonor, thiago, rodrigo, ximena, chaitanya, sravya
- Installs into: `~/.vis/models/zonos3-mini-q8`
- Downloaded from, in order:
  - the Vis assets release, 945 MB (Q8), 31 files - <https://github.com/Blockether/vis>

## `d3-edge`

Decision 3.0 Edge by vLLM Semantic Router is licensed under [Apache-2.0](https://www.apache.org/licenses/LICENSE-2.0). Vis downloads the GGUF conversion by ggml-org directly from Hugging Face. The weights are not part of the Vis distribution.

- Source: [vllm-d3-edge-GGUF at revision `e59a4bd76e00c243e08f01182f55fd1893142d95`](https://huggingface.co/ggml-org/vllm-d3-edge-GGUF/tree/e59a4bd76e00c243e08f01182f55fd1893142d95)
- Download: one Q8_0 GGUF file (int8, 806,232,480 bytes). The optional Q8_0 image projector (115,923,744 bytes) is a separate download.
- Integrity: `crates/gateway/vis-inference/decisions-manifest.json` pins the SHA-256 digest.

## Liquid AI decision models

Liquid AI publishes both models under the LFM Open License 1.0. Vis requires license acceptance before downloading either model. Check the
commercial use terms. The license sets an annual revenue
threshold of USD 10 million. The weights are not part of the Vis distribution.

Each download includes a Q8_0 model and its Q8_0 multimodal projector.
`crates/gateway/vis-inference/decisions-manifest.json` pins their SHA-256 digests.

- [d1-omni-600M](https://huggingface.co/LiquidAI/d1-omni-600M-GGUF/tree/8eb2d2a1c5404bba8a34a88bd8e159c242197d51) ([license](https://huggingface.co/LiquidAI/d1-omni-600M-GGUF/blob/8eb2d2a1c5404bba8a34a88bd8e159c242197d51/LICENSE))
- [d1-3B](https://huggingface.co/LiquidAI/d1-3B-GGUF/tree/bb1e436ea78eb96a3f1acb6da865f70c2fbeb563) ([license](https://huggingface.co/LiquidAI/d1-3B-GGUF/blob/bb1e436ea78eb96a3f1acb6da865f70c2fbeb563/LICENSE))
