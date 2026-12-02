package com.blockether.vis.inference.vibevoice;

import ai.onnxruntime.OnnxJavaType;
import ai.onnxruntime.OnnxTensor;
import ai.onnxruntime.OrtEnvironment;
import ai.onnxruntime.OrtException;
import ai.onnxruntime.OrtSession;
import com.blockether.vis.inference.Tensors;
import java.nio.FloatBuffer;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.LinkedHashSet;
import java.util.Map;
import java.util.Set;
import java.util.function.IntConsumer;

/** The shared VibeVoice TTS sessions. Generation state belongs to one request. */
public final class TtsModel {
  private static final int LATENT_WIDTH = 64;
  private final OrtEnvironment env;
  private final OrtSession base;
  private final OrtSession tts;
  private final OrtSession diffusion;
  private final OrtSession decoder;
  private final KvCache baseKv;
  private final KvCache ttsKv;
  private final int textWindow;
  private final int speechWindow;
  private final int maxPositions;
  private final float guidance;
  private final boolean pinLatent;
  private final Set<String> positiveOutputs, diffusionOutputs;

  /** A shared model, with the dimensions and limits of its installed graphs. */
  public TtsModel(OrtEnvironment env, OrtSession base, OrtSession tts, OrtSession diffusion,
      OrtSession decoder, int baseLayers, int ttsLayers, int textWindow, int speechWindow,
      int maxPositions, float guidance) throws OrtException {
    this.env = env;
    this.base = base;
    this.tts = tts;
    this.diffusion = diffusion;
    this.decoder = decoder;
    baseKv = new KvCache(baseLayers);
    ttsKv = new KvCache(ttsLayers);
    this.textWindow = textWindow;
    this.speechWindow = speechWindow;
    this.maxPositions = maxPositions;
    this.guidance = guidance;
    positiveOutputs = VoiceRuntime.hasOutput(tts, "eos", OnnxJavaType.FLOAT, 1)
        ? without(tts, "eos") : null;
    pinLatent = VoiceRuntime.hasOutput(diffusion, "latent", OnnxJavaType.FLOAT, 1, LATENT_WIDTH);
    diffusionOutputs = pinLatent ? without(diffusion, "latent") : diffusion.getOutputNames();
  }

  private static Set<String> without(OrtSession graph, String name) {
    var names = new LinkedHashSet<>(graph.getOutputNames());
    names.remove(name);
    return Collections.unmodifiableSet(names);
  }

  /** Generate the mono samples for this text, voice, and seed. */
  public float[] speak(long[] ids, Map<String, OnnxTensor> voice, long seed, IntConsumer report,
      OrtSession.RunOptions options) throws OrtException {
    var frames = new ArrayList<float[]>();
    var noise = Noise.state(seed);
    var eps = Tensors.floats(LATENT_WIDTH);
    var eos = positiveOutputs == null ? null : Tensors.floats(1);
    var latent = pinLatent ? Tensors.floats(LATENT_WIDTH) : null;
    try (var cfg = Tensors.of(env, new float[] {guidance}, 1);
         var speechType = Tensors.of(env, new long[] {0}, 1, 1);
         var epsTensor = Tensors.of(env, eps, 1, LATENT_WIDTH);
         var eosTensor = eos == null ? null : Tensors.of(env, eos, 1);
         var latentTensor = latent == null ? null : Tensors.of(env, latent, 1, LATENT_WIDTH);
         var state = new Generation(voice, options)) {
      state.generate(ids, frames, noise, eps, epsTensor, cfg, speechType, eos, eosTensor,
          latent, latentTensor, report);
    }
    var latents = Tensors.floats(Math.multiplyExact(frames.size(), LATENT_WIDTH));
    for (float[] frame : frames) {
      latents.put(frame);
    }
    try (var input = Tensors.of(env, latents, 1, frames.size(), LATENT_WIDTH);
         var result = Tensors.run(decoder, Map.of("latents", input), options)) {
      return VoiceRuntime.floats(VoiceRuntime.output(result, "audio"));
    }
  }

  private final class Generation implements AutoCloseable {
    private final Map<String, OnnxTensor> baseInputs = new HashMap<>();
    private final Map<String, OnnxTensor> positiveInputs = new HashMap<>();
    private final Map<String, OnnxTensor> negativeInputs = new HashMap<>();
    private final Map<String, OnnxTensor> diffusionInputs = new HashMap<>();
    private final OrtSession.RunOptions options;
    private Map<String, OnnxTensor> positivePinned;
    private OrtSession.Result baseState;
    private OrtSession.Result positiveState;
    private OrtSession.Result negativeState;

    Generation(Map<String, OnnxTensor> voice, OrtSession.RunOptions options) {
      this.options = options;
      baseKv.feedVoice(baseInputs, voice, "base");
      ttsKv.feedVoice(positiveInputs, voice, "tts");
      ttsKv.feedVoice(negativeInputs, voice, "neg_tts");
      diffusionInputs.put("negative", voice.get("neg_tts.hidden"));
    }

    private void text(long[] ids, int start, int count) throws OrtException {
      var values = Tensors.longs(count);
      values.put(ids, start, count);
      try (var input = Tensors.of(env, values, 1, count)) {
        if (baseState != null) {
          baseKv.feed(baseInputs, baseState);
        }
        baseInputs.put("input_ids", input);
        var old = baseState;
        baseState = Tensors.run(base, baseInputs, options);
        if (old != null) {
          old.close();
        }
        var hidden = VoiceRuntime.output(baseState, "hidden");
        int length = (int) VoiceRuntime.shape(hidden)[1];
        var types = Tensors.longs(length);
        for (int i = 0; i < length; i++) {
          types.put(i, 1L);
        }
        try (var type = Tensors.of(env, types, 1, length)) {
          positive(hidden, type);
        }
      }
    }

    private OrtSession.Result languageStep(Map<String, OnnxTensor> inputs,
        OrtSession.Result previous, OnnxTensor hidden, OnnxTensor type,
        boolean positive) throws OrtException {
      if (previous != null) {
        ttsKv.feed(inputs, previous);
      }
      inputs.put("hidden_in", hidden);
      inputs.put("type_ids", type);
      return positiveOutputs == null ? Tensors.run(tts, inputs, options)
          : Tensors.run(tts, inputs, positiveOutputs, positive ? positivePinned : Map.of(), options);
    }

    private void positive(OnnxTensor hidden, OnnxTensor type) throws OrtException {
      var old = positiveState;
      positiveState = languageStep(positiveInputs, old, hidden, type, true);
      if (old != null) {
        old.close();
      }
      diffusionInputs.put("positive", VoiceRuntime.output(positiveState, "hidden"));
    }

    private void acoustic(OnnxTensor embed, OnnxTensor type) throws OrtException {
      positive(embed, type);
      var old = negativeState;
      negativeState = languageStep(negativeInputs, old, embed, type, false);
      if (old != null) {
        old.close();
      }
      diffusionInputs.put("negative", VoiceRuntime.output(negativeState, "hidden"));
    }

    void generate(long[] ids, ArrayList<float[]> out, long[] noise, FloatBuffer eps,
        OnnxTensor epsTensor, OnnxTensor cfg, OnnxTensor speechType, FloatBuffer eos,
        OnnxTensor eosTensor, FloatBuffer latent, OnnxTensor latentTensor, IntConsumer report)
        throws OrtException {
      int windows = Math.max(1, (int) Math.ceil((double) ids.length / textWindow));
      diffusionInputs.put("noise", epsTensor);
      diffusionInputs.put("cfg_scale", cfg);
      positivePinned = eosTensor == null ? Map.of() : Map.of("eos", eosTensor);
      var diffusionPinned = latentTensor == null ? Map.<String, OnnxTensor>of()
          : Map.of("latent", latentTensor);
      int start = 0;
      for (int window = 0; ; window++) {
        int count = Math.min(textWindow, ids.length - start);
        if (count > 0) {
          text(ids, start, count);
          start += count;
        }
        report.accept((int) Math.min(99, (100L * (window + 1)) / windows));
        for (int k = 0; k < speechWindow; k++) {
          Noise.fill(noise, eps);
          try (var result = Tensors.run(diffusion, diffusionInputs, diffusionOutputs,
                   diffusionPinned, options)) {
            var embed = VoiceRuntime.output(result, "embed");
            int length = (int) VoiceRuntime.shape(embed)[1];
            if (length == 1) {
              acoustic(embed, speechType);
            } else {
              try (var type = Tensors.of(env, Tensors.longs(length), 1, length)) {
                acoustic(embed, type);
              }
            }
            if (latent == null) {
              out.add(VoiceRuntime.floats(VoiceRuntime.output(result, "latent")));
            } else {
              var frame = new float[LATENT_WIDTH];
              latent.get(0, frame);
              out.add(frame);
            }
            float end = (eos == null
                ? Tensors.readFloats(VoiceRuntime.output(positiveState, "eos")) : eos).get(0);
            if (end > 0.5
                || VoiceRuntime.shape(VoiceRuntime.output(positiveState, "present_key_0"))[2]
                    >= maxPositions) {
              return;
            }
          }
        }
      }
    }

    @Override
    @SuppressWarnings("try")
    public void close() {
      // A resource declaration gets reverse-order close and proper exception suppression.
      try (var base = baseState; var pos = positiveState; var neg = negativeState) {
        baseState = positiveState = negativeState = null;
      }
    }
  }
}
