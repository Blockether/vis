# Speech asset notes

`manifest.json` lists the pinned downloads and their terms. `THIRD_PARTY_MODELS.md`
shows the terms and credits for each asset.

- Vis exports the Pocket TTS checkpoint from Kyutai. Vis does not mirror the
  k2-fsa ONNX bundle because its README and license give different terms.
- The Pocket voice clips come from Kyutai. The Jean and Cosette clips have
  noncommercial terms, so Vis does not ship them. The `clip-text` field gives
  the words in the reference clip.
- The VibeVoice exports come from `scripts/export_tts_onnx.py` and
  `scripts/export_asr_onnx.py` in `vis-podcaster`. A VibeVoice voice is a cached
  prompt state in `voices.bin`.
- Piper quality levels are separate models. Vis omits Lessac because its
  license permits research only. Vis omits LibriTTS because this engine does not
  send a speaker ID. Vis downloads Ryan from the publisher on request and does
  not ship a Ryan sample.
- The sample packs are separate from the model weights. All samples for a
  comparison use the same sentence. The Pocket reference clips can use
  different sentences because they supply a voice for cloning.
